// The lab's workbook (LOCAL_MODE with SEED_FILE) in a SQLite file instead of memory.
//
// A LocalSheets keeps every row of the snapshot as Google's cell objects: some 700 MB of heap in the lab's
// workbook, after a JSON.parse of the 370 MB snapshot at every start. FileSheets answers the same, with the rows
// in a file: the snapshot is read once, in a child process, into `<snapshot>.rows.sqlite` (made again when the
// snapshot changes), and each start works on its own copy of that file, so a restart still undoes everything.
//
// Each row is kept as `v8.serialize(cells)`: what v8.deserialize gives back is what structuredClone gives
// (empty cells stay empty, not null), and in the order LocalSheets' array has (a row written past the others
// goes last until the sheet is sorted again), so the rows read here are those LocalSheets would give. A write loads the
// rows it touches (liveRow), changes them with LocalSheets' own code and writes them back before it returns
// (commitRows), with no await in between, as LocalSheets does.
//
// Read only (`readOnly`, LOCAL_SHEETS=readonly): any number of instances share the one rows file, opened read only and
// never copied or written (442 MB each otherwise). What an instance writes lives in its own memory, in TEMP tables of
// its connection, until it closes: a sheet's first write lists its rows there (row, place, and which row of the file
// holds the cells), and from then on only changed rows carry cells of their own. The same SQL runs on both, so both
// modes answer alike. Nothing is written beside the snapshot either: a rows file there is used when it is fresh and
// left as it is when not, and the one made instead goes in a folder shared by the instances (rowsFolder).

import { spawn } from 'node:child_process';
import { chmodSync, constants, copyFileSync, existsSync, mkdirSync, readFileSync, readdirSync, renameSync, rmSync, statSync, accessSync } from 'node:fs';
import { createHash } from 'node:crypto';
import { homedir } from 'node:os';
import { basename, dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { DatabaseSync } from 'node:sqlite';
import { deserialize, serialize } from 'node:v8';
import { LocalSheets, moveRowRefs, rowKey, seedRows } from './sheets.mjs';

/** Changes when the file's layout does: a new version makes the file again. */
const LAYOUT = 3;
/** Rows readSheet reads between two turns of the others (as LocalSheets). */
const READ_ROWS = 500;

const hasFormula = cells => cells.some(cell => cell?.userEnteredValue?.formulaValue !== undefined);

/** The statements of a rows table: `rows` has each row's place, `cells` its cells too; `rows` is the one written. */
function rowStatements(db, { rows, cells = rows, write = true }) {
  const q = sql => db.prepare(sql);
  return {
    get: q(`SELECT cells FROM ${cells} WHERE sheet = ? AND row = ?`),
    maxSeq: q(`SELECT MAX(seq) AS n FROM ${rows} WHERE sheet = ?`),
    piece: q(`SELECT row, seq, cells FROM ${cells} WHERE sheet = ? AND seq > ? ORDER BY seq LIMIT ?`),
    all: q(`SELECT row, cells FROM ${cells} WHERE sheet = ? ORDER BY seq`),
    maxRow: q(`SELECT MAX(row) AS n FROM ${rows} WHERE sheet = ?`),
    maxColumns: q(`SELECT MAX(columns) AS n FROM ${cells} WHERE sheet = ?`),
    formulaRows: q(`SELECT row, cells FROM ${cells} WHERE sheet = ? AND formulas = 1`),
    ...(write && {
      put: q(`UPDATE ${rows} SET cells = ?, columns = ?, formulas = ? WHERE sheet = ? AND row = ?`),
      add: q(`INSERT INTO ${rows} (sheet, row, seq, cells, columns, formulas) VALUES (?, ?, ?, ?, 0, 0)`),
      // Rows in row order again (as LocalSheets sorts its array), in two steps so no place is taken twice.
      sortOut: q(`UPDATE ${rows} SET seq = -row WHERE sheet = ? AND seq != row`),
      sortBack: q(`UPDATE ${rows} SET seq = -seq WHERE sheet = ? AND seq < 0`),
      remove: q(`DELETE FROM ${rows} WHERE sheet = ? AND row = ?`),
      shiftOut: q(`UPDATE ${rows} SET row = -(row + ?) WHERE sheet = ? AND row >= ?`),
      shiftBack: q(`UPDATE ${rows} SET row = -row WHERE sheet = ? AND row < 0`),
      setCells: q(`UPDATE ${rows} SET cells = ? WHERE sheet = ? AND row = ?`),
    }),
  };
}

/** The writes of a read-only FileSheets, in its connection's memory. A row whose `cells` are NULL has those of the file's row `src`. */
const OVERLAY = `
  CREATE TEMP TABLE own_rows (
    sheet TEXT NOT NULL, row INTEGER NOT NULL, seq INTEGER NOT NULL, cells BLOB, columns INTEGER, formulas INTEGER, src INTEGER
  );
  CREATE UNIQUE INDEX temp.own_rows_at ON own_rows (sheet, row);
  CREATE UNIQUE INDEX temp.own_rows_order ON own_rows (sheet, seq);
  CREATE TEMP VIEW own_cells AS
    SELECT o.sheet, o.row, o.seq, COALESCE(o.cells, b.cells) AS cells, COALESCE(o.columns, b.columns) AS columns,
      COALESCE(o.formulas, b.formulas) AS formulas
    FROM temp.own_rows o LEFT JOIN main.rows b ON b.rowid = o.src;
`;

export class FileSheets extends LocalSheets {
  /**
   * `path`: a rows file of buildRowsFile, changed in place (open a copy of it); with `readOnly`, the shared file
   * itself, never changed: this instance's writes stay in its memory.
   */
  constructor(path, { readOnly = false, ...options } = {}) {
    super({}, options);
    // Nothing of LocalSheets may reach rows in memory: they are in the file.
    this.rows = undefined;
    this.path = path;
    this.readOnly = readOnly;
    this.db = new DatabaseSync(path, { readOnly });
    try {
      if (readOnly) {
        this.db.exec(`PRAGMA temp_store = MEMORY; PRAGMA cache_size = -8000; ${OVERLAY}`);
        this.shared = rowStatements(this.db, { rows: 'main.rows', write: false });
        this.q = rowStatements(this.db, { rows: 'temp.own_rows', cells: 'temp.own_cells' });
        this.takeSheet = this.db.prepare('INSERT INTO temp.own_rows (sheet, row, seq, src) SELECT sheet, row, seq, rowid FROM main.rows WHERE sheet = ?');
      } else {
        // A working copy, thrown away at the next start: no need to survive a crash.
        this.db.exec('PRAGMA journal_mode = MEMORY; PRAGMA synchronous = OFF; PRAGMA cache_size = -8000');
        this.q = rowStatements(this.db, { rows: 'rows' });
        this.addSheet = this.db.prepare('INSERT OR IGNORE INTO sheets (name, ord) VALUES (?, (SELECT COALESCE(MAX(ord), -1) + 1 FROM sheets))');
      }
      this.names = this.db.prepare('SELECT name FROM main.sheets ORDER BY ord').all().map(r => r.name);
    } catch (error) {
      this.db.close();
      throw error;
    }
    // Read only: the sheets this instance has written to, whose rows are listed in own_rows.
    this.owned = new Set();
    // The rows a write is changing, by rowKey: { sheet, target }.
    this.work = new Map();
  }
  /** The statements that read `sheet`: read only, the shared file's until this instance writes to the sheet. */
  read(sheet) {
    return this.readOnly && !this.owned.has(sheet) ? this.shared : this.q;
  }
  /** The statements that change `sheet`. Read only, its rows are listed in memory first; never inside a transaction (a rollback would undo it). */
  write(sheet) {
    if (this.readOnly && !this.owned.has(sheet)) {
      this.takeSheet.run(sheet);
      this.owned.add(sheet);
    }
    return this.q;
  }
  close() {
    this.work.clear();
    if (this.db.isOpen) this.db.close();
  }
  load(sheet, number) {
    const found = this.read(sheet).get.get(sheet, number);
    return found ? { row: number, cells: deserialize(found.cells) } : undefined;
  }
  sheetNames() {
    return [...this.names];
  }
  findRow(sheet, number) {
    return this.work.get(rowKey(sheet, number))?.target ?? this.load(sheet, number);
  }
  liveRow(sheet, number) {
    const key = rowKey(sheet, number);
    const held = this.work.get(key);
    if (held) return held.target;
    const target = this.load(sheet, number);
    if (target) this.work.set(key, { sheet, target });
    return target;
  }
  /**
   * As LocalSheets: the new row goes last (`seq`, a row's place in the sheet's order), and with `sorted` the
   * sheet is put in row order. Written at once, its cells by commitRows.
   */
  addRow(sheet, target, sorted) {
    if (!this.names.includes(sheet)) {
      this.names.push(sheet);
      this.addSheet?.run(sheet);
    }
    const q = this.write(sheet);
    const last = q.maxSeq.get(sheet)?.n ?? 0;
    // A sheet in row order keeps seq = row, so its rows need no new places when it is sorted again.
    q.add.run(sheet, target.row, target.row > last ? target.row : last + 1, serialize([]));
    if (sorted) this.sortRows(sheet);
    this.work.set(rowKey(sheet, target.row), { sheet, target });
    return target;
  }
  sortRows(sheet) {
    this.q.sortOut.run(sheet);
    this.q.sortBack.run(sheet);
  }
  commitRows() {
    if (!this.work.size) return;
    for (const { sheet } of this.work.values()) this.write(sheet);
    this.db.exec('BEGIN');
    try {
      for (const { sheet, target } of this.work.values())
        this.q.put.run(serialize(target.cells), target.cells.length, hasFormula(target.cells) ? 1 : 0, sheet, target.row);
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    } finally {
      this.work.clear();
    }
  }
  maxRow(sheet) {
    this.commitRows();
    return this.read(sheet).maxRow.get(sheet)?.n ?? 0;
  }
  maxColumns(sheet) {
    this.commitRows();
    return this.read(sheet).maxColumns.get(sheet)?.n ?? 0;
  }
  async readSheet(sheet) {
    await this.gate(true);
    this.commitRows();
    // As LocalSheets: a piece at a time with a turn for the others in between, started again when a write
    // came meanwhile; after a few, the whole sheet in one go.
    for (let attempt = 0; attempt < 3; attempt++) {
      const count = this.writeCount;
      const rows = [];
      const digest = createHash('sha256');
      let last = -Infinity;
      for (let first = true; ; first = false) {
        if (!first) await new Promise(resolve => setImmediate(resolve));
        if (this.writeCount !== count) break;
        const piece = this.read(sheet).piece.all(sheet, last, READ_ROWS);
        for (const found of piece) {
          const r = { row: found.row, cells: deserialize(found.cells) };
          digest.update(JSON.stringify(r));
          rows.push(r);
        }
        if (piece.length < READ_ROWS) break;
        last = piece.at(-1).seq;
      }
      if (this.writeCount === count) return withDigest(rows, digest.digest('base64'));
    }
    const rows = this.read(sheet).all.all(sheet).map(found => ({ row: found.row, cells: deserialize(found.cells) }));
    const digest = createHash('sha256');
    for (const r of rows) digest.update(JSON.stringify(r));
    return withDigest(rows, digest.digest('base64'));
  }
  /** As LocalSheets.moveRows: the rows below move, and the formulas of the sheet that refer to them. */
  moveRows({ sheetId, startIndex }, delta) {
    const sheet = this.sheetById(sheetId);
    const at = startIndex + 1;
    this.commitRows();
    this.write(sheet);
    this.db.exec('BEGIN');
    try {
      if (delta < 0) this.q.remove.run(sheet, at);
      // In two steps, so no row number is taken twice on the way.
      this.q.shiftOut.run(delta, sheet, at);
      this.q.shiftBack.run(sheet);
      this.sortRows(sheet);
      const changed = [];
      for (const found of this.q.formulaRows.all(sheet)) {
        const cells = deserialize(found.cells);
        let moved = false;
        for (const cell of cells) {
          const formula = cell?.userEnteredValue?.formulaValue;
          if (!formula) continue;
          const next = moveRowRefs(formula, at, delta, sheet);
          cell.userEnteredValue = { formulaValue: next };
          if (next !== formula) moved = true;
        }
        if (moved) changed.push([found.row, cells]);
      }
      for (const [row, cells] of changed) this.q.setCells.run(serialize(cells), sheet, row);
      this.db.exec('COMMIT');
    } catch (error) {
      this.db.exec('ROLLBACK');
      throw error;
    }
    if (this.gridRows.has(sheet)) this.gridRows.set(sheet, this.gridRows.get(sheet) + delta);
  }
}

function withDigest(rows, digest) {
  return Object.defineProperty(rows, 'digest', { value: digest });
}

function createLayout(db) {
  db.exec(`
    CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT) WITHOUT ROWID;
    CREATE TABLE sheets (name TEXT PRIMARY KEY, ord INTEGER NOT NULL) WITHOUT ROWID;
    -- A rowid table: rows of some kB each fill a WITHOUT ROWID table's pages badly (597 MB instead of 438 MB for
    -- the lab's 360 MB of cells).
    -- seq: the row's place in the sheet's order, as LocalSheets' array has it (seq = row while it is in row order).
    CREATE TABLE rows (
      sheet TEXT NOT NULL, row INTEGER NOT NULL, seq INTEGER NOT NULL, cells BLOB NOT NULL,
      columns INTEGER NOT NULL, formulas INTEGER NOT NULL
    );
    CREATE UNIQUE INDEX rows_at ON rows (sheet, row);
    CREATE UNIQUE INDEX rows_order ON rows (sheet, seq);
    CREATE INDEX rows_formulas ON rows (sheet, formulas);
  `);
}

/** The code that shapes the rows (seedRows and the sheets' fields): a change to it makes the file again. */
const CODE = ['./sheets.mjs', './schema.mjs', '../docs/workbook-schema.json', './file-sheets.mjs'].map(f => readFileSync(new URL(f, import.meta.url)));
const codeHash = createHash('sha256').update(Buffer.concat(CODE)).digest('hex').slice(0, 16);
/**
 * The rows file of `seedFile` beside it: one per version of the code that shapes the rows, so checkouts of two
 * branches started side by side do not make each other's file again.
 */
export const rowsFileName = seedFile => `${seedFile}.${codeHash}.rows.sqlite`;
/** Where read-only starts keep the rows files they make: LOCAL_ROWS_DIR, else `rows` in the lab's folder. */
export const rowsFolder = () => process.env.LOCAL_ROWS_DIR || join(process.env.ITHOMIINI_LAB_DIR || join(homedir(), '.cache', 'ithomiini-lab'), 'rows');
/** The rows file of `seedFile` in a folder other than its own. */
export const rowsFileIn = (dir, seedFile) =>
  join(dir, `${basename(seedFile)}-${createHash('sha256').update(resolve(seedFile)).digest('hex').slice(0, 8)}.${codeHash}.rows.sqlite`);
/** What the rows file was made from: the seed's size and time, the file's layout and the code. */
function seedStamp(seedFile) {
  const { size, mtimeMs } = statSync(seedFile);
  return JSON.stringify({ layout: LAYOUT, code: codeHash, size, mtimeMs });
}

/**
 * The rows of `seedFile` (the lab's snapshot JSON) into a new SQLite file `out`, as LocalSheets' constructor
 * keeps them. Throws, writing nothing, when a sheet has a row number twice (LocalSheets would keep both).
 */
export function buildRowsFile(seedFile, out) {
  const stamp = seedStamp(seedFile);
  let seed = JSON.parse(readFileSync(seedFile, 'utf8'));
  seed = seed.sheets || seed;
  const tmp = `${out}.${process.pid}.tmp`;
  rmSync(tmp, { force: true });
  const db = new DatabaseSync(tmp);
  try {
    db.exec('PRAGMA journal_mode = OFF; PRAGMA synchronous = OFF');
    createLayout(db);
    const addSheet = db.prepare('INSERT INTO sheets (name, ord) VALUES (?, ?)');
    const put = db.prepare('INSERT INTO rows (sheet, row, seq, cells, columns, formulas) VALUES (?, ?, ?, ?, ?, ?)');
    db.exec('BEGIN');
    let ord = 0;
    let count = 0;
    for (const [sheet, given] of Object.entries(seed)) {
      addSheet.run(sheet, ord++);
      const rows = seedRows(sheet, given);
      seed[sheet] = null;
      const inOrder = rows.every((r, i) => !i || rows[i - 1].row < r.row);
      for (const [i, r] of rows.entries()) {
        try {
          put.run(sheet, r.row, inOrder ? r.row : i, serialize(r.cells), r.cells.length, hasFormula(r.cells) ? 1 : 0);
        } catch (error) {
          if (/UNIQUE/.test(error.message)) throw new Error(`${sheet} has row ${r.row} twice in ${seedFile}`);
          throw error;
        }
        count++;
      }
    }
    db.prepare('INSERT INTO meta (key, value) VALUES (?, ?)').run('seed', stamp);
    db.exec('COMMIT');
    db.close();
    renameSync(tmp, out);
    return { rows: count, sheets: ord };
  } catch (error) {
    if (db.isOpen) db.close();
    rmSync(tmp, { force: true });
    throw error;
  }
}

/** True when the open rows file `db` was made from `seedFile` as it is now. */
const madeFrom = (db, seedFile) => db.prepare("SELECT value FROM meta WHERE key = 'seed'").get()?.value === seedStamp(seedFile);
/** True when `file` is a rows file made from `seedFile` as it is now. */
export function rowsFileFresh(file, seedFile) {
  if (!existsSync(file)) return false;
  try {
    const db = new DatabaseSync(file, { readOnly: true });
    try {
      return madeFrom(db, seedFile);
    } finally {
      db.close();
    }
  } catch {
    return false;
  }
}

const writable = (dir, { make = false } = {}) => {
  try {
    if (make) mkdirSync(dir, { recursive: true, mode: 0o700 });
    accessSync(dir, constants.W_OK);
    return true;
  } catch {
    return false;
  }
};

const alive = pid => {
  try {
    process.kill(pid, 0);
    return true;
  } catch (error) {
    return error.code === 'EPERM';
  }
};
/** How long a start waits for another one making the rows file (it takes 15–60 s). */
const LOCK_WAIT_MS = 10 * 60_000;
/**
 * `fn()` while holding `<file>.lock`, so copies starting together make the rows file once: the others wait, then
 * find it made. The lock is an exclusive transaction on that (empty) SQLite file: the system's file lock, let go
 * when the holder ends however it ends, so a lock is never left behind. The file itself stays (and a small
 * `-journal` beside it while held, or after a kill until the next one takes it). Only open `<file>.lock` through
 * SQLite: a plain open and close of it in this process would drop the lock (POSIX record locks).
 */
export async function withBuildLock(file, fn, { waitMs = LOCK_WAIT_MS } = {}) {
  const lock = new DatabaseSync(`${file}.lock`);
  try {
    const until = Date.now() + waitMs;
    // Asked again every 250 ms rather than with busy_timeout, which would block this thread (and a holder in it).
    for (;;) {
      try {
        lock.exec('BEGIN EXCLUSIVE');
        break;
      } catch (error) {
        if (!/locked|busy/i.test(error.message)) throw error;
        if (Date.now() > until) throw new Error(`waited ${Math.round(waitMs / 1000)} s for ${file}.lock`);
        await new Promise(resolve => setTimeout(resolve, 250));
      }
    }
    try {
      return await fn();
    } finally {
      lock.exec('ROLLBACK');
    }
  } finally {
    lock.close();
  }
}

/**
 * The rows file of `seedFile`, made (in a child process, so the snapshot's parse never sits in the app's
 * memory) when missing or out of date: beside the snapshot, else (a folder this user cannot write) in `workDir`. With
 * `rowsDir` (read only) never beside it, where a file may be somebody's: in `rowsDir`, or in `workDir` if that cannot be written.
 */
async function rowsFileOf(seedFile, workDir, log, rowsDir = null) {
  const beside = rowsFileName(seedFile);
  if (rowsFileFresh(beside, seedFile)) return beside;
  let file = rowsDir ? rowsFileIn(rowsDir, seedFile) : beside;
  if (rowsDir && rowsFileFresh(file, seedFile)) return file;
  if (rowsDir || !writable(dirname(seedFile))) {
    const dir = rowsDir && writable(rowsDir, { make: true }) ? rowsDir : workDir;
    if (!dir) throw new Error(`no folder to make the rows file of ${seedFile} in`);
    file = rowsFileIn(dir, seedFile);
    if (rowsFileFresh(file, seedFile)) return file;
  }
  return withBuildLock(file, async () => {
    // Made by another start while this one waited.
    if (rowsFileFresh(file, seedFile)) return file;
    return makeRowsFile(seedFile, file, log);
  });
}

async function makeRowsFile(seedFile, file, log) {
  const started = Date.now();
  const script = fileURLToPath(import.meta.url);
  await new Promise((resolve, reject) => {
    // Its own heap and no profiler: NODE_OPTIONS is the app's.
    const child = spawn(process.execPath, ['--max-old-space-size=4096', script, 'build', seedFile, file], {
      env: { ...process.env, NODE_OPTIONS: '' },
      stdio: ['ignore', 'ignore', 'pipe'],
    });
    const err = [];
    child.stderr.on('data', d => err.push(d));
    child.on('error', reject);
    child.on('exit', (code, signal) => {
      if (code === 0) return resolve();
      // Killed (out of memory): its half-made file is left over.
      rmSync(`${file}.${child.pid}.tmp`, { force: true });
      reject(new Error(Buffer.concat(err).toString().trim() || `exit ${code ?? signal}`));
    });
  });
  log?.(`Workbook rows file made from ${seedFile} in ${((Date.now() - started) / 1000).toFixed(1)} s: ${file}`);
  return file;
}

/**
 * A FileSheets on a fresh copy of the rows of `seedFile`, beside `databasePath`; with `readOnly`, on the shared rows
 * file itself, with no copy (this instance's writes stay in its memory), made in `rowsDir` when there is no fresh one
 * beside the snapshot. Null when the rows cannot be kept in a file
 * (no database file to put the copy beside, or it failed): the caller keeps them in memory.
 */
export async function openFileSheets({ seedFile, databasePath, health, readOnly = false, rowsDir = rowsFolder(), log = console.log } = {}) {
  const workDir = databasePath && databasePath !== ':memory:' ? dirname(databasePath) : null;
  if (!workDir && !readOnly) return null;
  try {
    const source = await rowsFileOf(seedFile, workDir, log, readOnly ? rowsDir : null);
    if (readOnly) {
      const sheets = new FileSheets(source, { health, readOnly });
      if (madeFrom(sheets.db, seedFile)) return sheets;
      sheets.close();
      throw new Error(`${source} changed while it was opened`);
    }
    const copy = join(workDir, 'workbook-rows.sqlite');
    for (const leftover of [copy, `${copy}-journal`]) rmSync(leftover, { force: true });
    // Copy-on-write where the disk can (btrfs, xfs): a start costs no copy of the rows.
    copyFileSync(source, copy, constants.COPYFILE_FICLONE);
    // The copy is this start's to write, even when the shared file is kept read-only (chmod 444).
    chmodSync(copy, 0o600);
    // Another checkout's start may have made the file again meanwhile, from its own code.
    if (!rowsFileFresh(copy, seedFile)) throw new Error(`${source} changed while it was copied`);
    return new FileSheets(copy, { health });
  } catch (error) {
    log?.(`Workbook rows kept in memory (${error.message})`);
    return null;
  }
}

// node server/file-sheets.mjs build <snapshot.json> <out.rows.sqlite>
// node server/file-sheets.mjs ensure <snapshot.json>   the rows file beside the snapshot (rowsFileName), made only when out of date
// node server/file-sheets.mjs ensure <snapshot.json> <folder>   for read-only starts: when that one is not fresh it is left as it is, and one is made in <folder>
if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const [command, seedFile, given] = process.argv.slice(2);
  const beside = command === 'ensure' && seedFile ? rowsFileName(seedFile) : null;
  const out = command !== 'ensure' ? given : beside && given && !rowsFileFresh(beside, seedFile) ? rowsFileIn(given, seedFile) : beside;
  if (!['build', 'ensure'].includes(command) || !seedFile || !out) {
    console.error('Usage: node server/file-sheets.mjs build <snapshot.json> <out.rows.sqlite> | ensure <snapshot.json> [<folder>]');
    process.exit(2);
  }
  if (command === 'ensure' && rowsFileFresh(out, seedFile)) process.exit(0);
  if (command === 'ensure' && given) mkdirSync(given, { recursive: true, mode: 0o700 });
  const build = () => {
    const started = Date.now();
    const done = buildRowsFile(seedFile, out);
    console.error(`${done.rows} rows of ${done.sheets} sheets in ${((Date.now() - started) / 1000).toFixed(1)} s: ${out}`);
  };
  try {
    // build: the caller holds the lock (rowsFileOf). ensure: under the lock, as an app's start would.
    if (command === 'build') build();
    else
      await withBuildLock(out, () => {
        if (rowsFileFresh(out, seedFile)) return;
        // Half-made files of builds killed here (out of memory under the start's ceiling): no child cleans them.
        const prefix = `${basename(out)}.`;
        for (const name of readdirSync(dirname(out))) {
          const pid = name.startsWith(prefix) && name.endsWith('.tmp') ? Number(name.slice(prefix.length, -4)) : 0;
          if (pid && !alive(pid)) rmSync(join(dirname(out), name), { force: true });
        }
        build();
      });
  } catch (error) {
    console.error(error.message);
    process.exit(1);
  }
}
