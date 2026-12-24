// Several app instances at once on one read-only snapshot: the workbook's rows shared with each instance's writes in
// its own memory (server/file-sheets.mjs `readOnly`), and the harness that boots them (tools/lab/multi-instance.mjs).
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { createHash } from 'node:crypto';
import { chmodSync, copyFileSync, existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { basename, join } from 'node:path';
import { LocalSheets } from '../server/sheets.mjs';
import { FileSheets, buildRowsFile, openFileSheets, rowsFileFresh, rowsFileIn, rowsFileName } from '../server/file-sheets.mjs';
import { moduleMap } from '../server/schema.mjs';
import { checkIsolation, groupAlive, startInstances, writeFixtureSnapshot } from '../tools/lab/multi-instance.mjs';

const SHEET = 'Insectary_data';
const OTHER = 'Collection_data';
const NAMES = [SHEET, OTHER, 'Unlisted_sheet', 'Photo_links'];
const sheetId = name => moduleMap.get(name).sheetId ?? 0;
const col = (sheet, key) => moduleMap.get(sheet).fields.find(f => f.key === key).column;
const ID = col(SHEET, 'Insectary_ID');
const SPECIES = col(SHEET, 'SPECIES');
const LET = r =>
  `=LET(p,LEFT(A${r},3),l,LEFT(p,1),n,VALUE(MID(p,2,1)),s,RIGHT(p,1),IF(n<9,l&(n+1)&s,IF(l<>"Z",CHAR(CODE(l)+1)&"0"&s,"A0"&CHAR(CODE(s)+1))))`;
const sha256 = file => createHash('sha256').update(readFileSync(file)).digest('hex');

/** Formulas, gaps, a sheet out of row order and one no module lists, as the lab's snapshot has them. */
function seed(count = 620) {
  const rows = [{ row: 1, cells: moduleMap.get(SHEET).fields.map(f => ({ userEnteredValue: { stringValue: f.key }, effectiveValue: { stringValue: f.key } })) }];
  for (let r = 2; r <= count; r++) {
    const cells = [];
    cells[ID] =
      r === 2
        ? { userEnteredValue: { stringValue: 'A1B' }, effectiveValue: { stringValue: 'A1B' } }
        : { userEnteredValue: { formulaValue: LET(r - 1) }, effectiveValue: { stringValue: `X${r}B` } };
    cells[SPECIES] = { userEnteredValue: { stringValue: r % 3 ? 'Mechanitis polymnia' : 'Oleria onega' } };
    rows.push({ row: r, cells });
  }
  return JSON.parse(JSON.stringify({
    [SHEET]: rows,
    [OTHER]: [
      { row: 3, values: { CAM_ID: 'CAM000002', Sex: 'female' } },
      { row: 2, values: { CAM_ID: 'CAM000001', Sex: 'male' } },
      { row: 5, values: { CAM_ID: 'CAM000005', Sex: 'male' } },
    ],
    Unlisted_sheet: [{ row: 1, cells: [{ userEnteredValue: { stringValue: 'x' } }] }],
  }));
}

function scratch(t, prefix) {
  const dir = mkdtempSync(join(tmpdir(), prefix));
  t.after(() => {
    // The folders a test made read-only.
    for (const d of readdirSync(dir, { withFileTypes: true })) if (d.isDirectory()) chmodSync(join(dir, d.name), 0o700);
    rmSync(dir, { recursive: true, force: true });
  });
  return dir;
}
/** The seed in memory, in a writable rows file and in a read-only (chmod 444) one. */
function trio(t, data = seed()) {
  const dir = scratch(t, 'readonly-sheets-');
  const seedFile = join(dir, 'snapshot.json');
  writeFileSync(seedFile, JSON.stringify({ sheets: data }));
  const shared = join(dir, 'shared.sqlite');
  buildRowsFile(seedFile, shared);
  buildRowsFile(seedFile, join(dir, 'own.sqlite'));
  chmodSync(shared, 0o444);
  const protectedRanges = { [OTHER]: [{ startRowIndex: 0, endRowIndex: 1, startColumnIndex: 0, endColumnIndex: 30 }] };
  const sheets = {
    memory: new LocalSheets(structuredClone(data), { protectedRanges }),
    file: new FileSheets(join(dir, 'own.sqlite'), { protectedRanges }),
    readOnly: new FileSheets(shared, { protectedRanges, readOnly: true }),
  };
  t.after(() => (sheets.file.close(), sheets.readOnly.close()));
  return { sheets, shared, dir, before: sha256(shared) };
}
async function state(sheets) {
  const out = { names: sheets.sheetNames() };
  for (const sheet of NAMES) {
    const rows = await sheets.readSheet(sheet);
    out[sheet] = { rows: [...rows], digest: rows.digest, info: await sheets.sheetInfo(sheet), count: sheets.rowCount(sheet) };
  }
  out.some = [...(await sheets.readRows([{ sheet: SHEET, rows: [1, 2, 3, 300, 619, 620, 621, 5000] }]))];
  return out;
}
/** Runs `step` on each and compares what it answered (or threw) and the whole workbook after it. */
async function same(sheets, step, what) {
  const run = async s => {
    try {
      return { ok: await step(s) };
    } catch (error) {
      return { error: error.message, status: error.status };
    }
  };
  const answer = await run(sheets.memory);
  const after = await state(sheets.memory);
  for (const name of ['file', 'readOnly']) {
    assert.deepStrictEqual(await run(sheets[name]), answer, `${name}: ${what ?? step}`);
    assert.deepStrictEqual(await state(sheets[name]), after, `${name} after ${what ?? step}`);
  }
}
const rows = (sheet, at, n = 1) => ({ range: { sheetId: sheetId(sheet), dimension: 'ROWS', startIndex: at - 1, endIndex: at - 1 + n } });
const rect = (sheet, r0, r1, c0, c1) => ({ sheetId: sheetId(sheet), startRowIndex: r0, endRowIndex: r1, startColumnIndex: c0, endColumnIndex: c1 });

test('read-only rows: every kind of read and write answers as the rows in memory and in a file of their own; the shared file keeps every byte', async t => {
  const { sheets, shared, before } = trio(t);
  await same(sheets, () => null, 'nothing written');
  assert.equal(sheets.readOnly.owned.size, 0, 'reading lists no rows in memory');
  await same(sheets, s => s.externalEdit(SHEET, 3, { SPECIES: 'Hypothyris anastasia' }));
  await same(sheets, s => s.externalEdit(SHEET, 640, { SPECIES: 'a new row past the end' }));
  await same(sheets, s => s.externalEdit(SHEET, 630, { SPECIES: 'a new row in the gap, listed last' }));
  await same(sheets, s => s.writeCells(OTHER, 2, { Sex: 'female' }, { Sex: 40 }));
  await same(sheets, s => s.writeCells('Photo_links', 4, { Name: 'IMG_1.JPG' }));
  await same(sheets, s => s.writeCells(SHEET, 5, { No_such_field: 1 }));
  await same(sheets, s => s.batchUpdate([{ insertDimension: rows(SHEET, 10) }]));
  await same(sheets, s => s.batchUpdate([{ deleteDimension: rows(SHEET, 3) }]));
  await same(sheets, s => s.batchUpdate([{ insertDimension: rows(OTHER, 3) }]));
  await same(sheets, s => s.batchUpdate([
    { appendDimension: { sheetId: sheetId(SHEET), dimension: 'ROWS', length: 5 } },
    { copyPaste: { source: rect(SHEET, 2, 3, 0, 40), destination: rect(SHEET, 645, 648, 0, 40), pasteType: 'PASTE_NORMAL' } },
    { updateCells: { range: rect(SHEET, 60, 62, 3, 4), rows: [{ values: [{ userEnteredValue: { formulaValue: '=ROW()' } }] }], fields: 'userEnteredValue' } },
  ]));
  // Refused (a protected range): nothing written.
  await same(sheets, s => s.batchUpdate([{ appendDimension: { sheetId: sheetId(OTHER), dimension: 'ROWS', length: 1 } }]));
  assert.deepEqual([...sheets.readOnly.owned].sort(), [SHEET, OTHER, 'Photo_links'].sort());
  assert.equal(sha256(shared), before);
  assert.throws(() => sheets.readOnly.db.exec('DELETE FROM main.rows'), /readonly/);
});

test('read-only rows: random edits, new rows, inserted, deleted and pasted rows, in any order, answer as the rows in memory', async t => {
  const { sheets, shared, before } = trio(t, seed(40));
  // mulberry32: the same steps every run.
  let a = 20261224;
  const rand = n => {
    a = (a + 0x6d2b79f5) | 0;
    let x = Math.imul(a ^ (a >>> 15), 1 | a);
    x = (x + Math.imul(x ^ (x >>> 7), 61 | x)) ^ x;
    return ((x ^ (x >>> 14)) >>> 0) % n;
  };
  for (let i = 0; i < 120; i++) {
    const sheet = rand(3) ? SHEET : OTHER;
    const row = 2 + rand(50);
    const [kind, step] = [
      ['edit', s => s.externalEdit(sheet, row, sheet === SHEET ? { SPECIES: `edit ${i}` } : { Sex: `edit ${i}` })],
      ['insert', s => s.batchUpdate([{ insertDimension: rows(sheet, row) }])],
      ['delete', s => s.batchUpdate([{ deleteDimension: rows(sheet, row) }])],
      ['paste', s => s.batchUpdate([{ copyPaste: { source: rect(sheet, row, row + 1, 0, 12), destination: rect(sheet, 2 + ((row * 7) % 50), 4 + ((row * 7) % 50), 0, 12), pasteType: 'PASTE_NORMAL' } }])],
      ['update', s => s.batchUpdate([{ updateCells: { range: rect(sheet, row, row + 1, 2, 4), rows: [{ values: [{ userEnteredValue: { formulaValue: `=A${row}` } }] }], fields: 'userEnteredValue' } }])],
    ][rand(5)];
    await same(sheets, step, `step ${i}: ${kind} ${sheet} ${row}`);
  }
  assert.equal(sha256(shared), before);
});

test('openFileSheets readOnly: instances share one rows file with no copy each, from a folder nobody can write; writes stay with their instance and go with it', async t => {
  const dir = scratch(t, 'readonly-open-');
  const snapshots = join(dir, 'snapshots');
  mkdirSync(snapshots);
  const seedFile = join(snapshots, 'snapshot.json');
  writeFileSync(seedFile, JSON.stringify(seed(30)));
  const rowsDir = join(dir, 'rows');
  const logs = [];
  const open = name => {
    mkdirSync(join(dir, name), { recursive: true });
    return openFileSheets({ seedFile, databasePath: join(dir, name, 'app.sqlite'), readOnly: true, rowsDir, log: line => logs.push(line) });
  };
  // Started together: the rows file is made once.
  const [a, b, c] = await Promise.all([open('a'), open('b'), open('c')]);
  assert.equal(logs.length, 1, logs.join('\n'));
  const shared = rowsFileIn(rowsDir, seedFile);
  for (const s of [a, b, c]) assert.equal(s.path, shared);
  assert.deepEqual(readdirSync(snapshots), ['snapshot.json'], 'nothing beside the snapshot');
  for (const f of [seedFile, shared]) chmodSync(f, 0o444);
  for (const d of [snapshots, rowsDir]) chmodSync(d, 0o555);
  const before = [sha256(seedFile), sha256(shared)];
  const speciesOf = async (s, row) => (await s.readRow(SHEET, row)).cells[SPECIES]?.userEnteredValue?.stringValue;
  await a.externalEdit(SHEET, 2, { SPECIES: 'only in a' });
  await b.batchUpdate([{ deleteDimension: rows(SHEET, 2) }]);
  assert.equal(await speciesOf(a, 2), 'only in a');
  assert.equal(await speciesOf(b, 2), 'Oleria onega');
  assert.equal(await speciesOf(c, 2), 'Mechanitis polymnia');
  for (const s of [a, b, c]) s.close();
  // A restart starts from the snapshot again, now with everything read-only.
  const again = await open('a');
  assert.equal(await speciesOf(again, 2), 'Mechanitis polymnia');
  again.close();
  assert.equal(logs.length, 1, logs.join('\n'));
  assert.deepEqual(['a', 'b', 'c'].flatMap(name => readdirSync(join(dir, name))), [], 'no copy of the rows');
  assert.deepEqual([sha256(seedFile), sha256(shared)], before);
  // A writable start from the same read-only file still gets a copy it can write.
  mkdirSync(join(dir, 'own'));
  const own = await openFileSheets({ seedFile, databasePath: join(dir, 'own', 'app.sqlite'), log: line => logs.push(line) });
  await own.externalEdit(SHEET, 2, { SPECIES: 'in its copy' });
  assert.equal(await speciesOf(own, 2), 'in its copy');
  own.close();
  assert.deepEqual([sha256(seedFile), sha256(shared)], before);
});

test('openFileSheets readOnly: a rows file given beside the snapshot is used when fresh and never made again when not', async t => {
  const dir = scratch(t, 'readonly-given-');
  const seedFile = join(dir, 'snapshot.json');
  const rowsDir = join(dir, 'rows');
  const given = rowsFileName(seedFile);
  mkdirSync(join(dir, 'app'));
  const open = more => openFileSheets({ seedFile, databasePath: join(dir, 'app/app.sqlite'), readOnly: true, rowsDir, log: () => {}, ...more });
  writeFileSync(seedFile, JSON.stringify(seed(10)));
  buildRowsFile(seedFile, given);
  chmodSync(given, 0o444);
  const fresh = await open();
  assert.equal(fresh.path, given);
  fresh.close();
  assert.equal(existsSync(rowsDir), false);
  // The snapshot changed since.
  writeFileSync(seedFile, JSON.stringify(seed(12)));
  const before = sha256(given);
  const other = await open();
  assert.equal(other.path, rowsFileIn(rowsDir, seedFile));
  assert.equal(other.maxRow(SHEET), 12);
  other.close();
  // No such folder can be made: in the instance's own.
  const own = await open({ rowsDir: join(seedFile, 'no-folder') });
  assert.equal(own.path, rowsFileIn(join(dir, 'app'), seedFile));
  own.close();
  assert.equal(sha256(given), before);
  assert.deepEqual(readdirSync(dir).sort(), ['app', 'rows', 'snapshot.json', basename(given)].sort());
});

// ------------------------------------------------------------------ the harness (tools/lab/multi-instance.mjs)

const HARNESS = join(import.meta.dirname, '..', 'tools/lab/multi-instance.mjs');
/** The harness as a command, its output so far, and its end. */
function harness(t, args) {
  const child = spawn(process.execPath, [HARNESS, ...args], { stdio: ['ignore', 'pipe', 'pipe'] });
  t.after(() => child.kill('SIGKILL'));
  const out = { text: '' };
  for (const s of [child.stdout, child.stderr]) s.on('data', d => (out.text += d));
  return { child, out, ended: new Promise(done => child.on('close', (code, signal) => done(code ?? signal))) };
}
async function until(what, found, ms = 90_000) {
  for (const end = Date.now() + ms; Date.now() < end; await new Promise(done => setTimeout(done, 50))) {
    const value = await found();
    if (value) return value;
  }
  throw new Error(`Waited in vain for ${what}`);
}

test('three instances start together on one read-only snapshot in a read-only folder: apart in everything, the snapshot unchanged, no process left', async t => {
  const dir = scratch(t, 'multi-instance-');
  const snapshots = join(dir, 'snapshots');
  mkdirSync(snapshots);
  const snapshot = writeFixtureSnapshot(join(snapshots, 'snapshot.json'));
  // A rows file of an older snapshot beside it (and one of other code): somebody's, not the run's to make again.
  const stale = [rowsFileName(snapshot), `${snapshot}.0123456789abcdef.rows.sqlite`];
  const older = writeFixtureSnapshot(join(dir, 'older.json'), 3);
  for (const file of stale) {
    buildRowsFile(older, file);
    chmodSync(file, 0o444);
  }
  assert.equal(rowsFileFresh(stale[0], snapshot), false);
  const given = [snapshot, ...stale];
  const before = given.map(sha256);
  const run = await startInstances({ count: 3, snapshot, dir: join(dir, 'runs') });
  let end;
  try {
    assert.equal(new Set(run.instances.map(i => i.port)).size, 3);
    // Together: the last was started before the first was ready.
    assert.ok(Math.max(...run.instances.map(i => i.spawned_ms)) < Math.min(...run.instances.map(i => i.ready_ms)), JSON.stringify(run.instances));
    for (const i of run.instances) {
      assert.ok(i.port > 0 && groupAlive(i.pid));
      assert.equal((await (await fetch(`${i.url}/health`)).json()).status, 'ok');
      assert.equal(i.sync, 'offline_seed', 'the whole snapshot is read');
      assert.ok(!existsSync(join(i.dir, 'workbook-rows.sqlite')), 'no copy of the rows');
    }
    // Hashed as they were given, and the one made for the run.
    assert.deepEqual(run.sources.slice(0, 3).map(s => s.path).sort(), [...given].sort());
    for (const [n, file] of given.entries()) assert.equal(run.sources.find(s => s.path === file).sha256, before[n]);
    assert.equal(run.sources.length, 4);
    const checks = await checkIsolation(run);
    assert.deepEqual(checks.filter(c => !c.ok), []);
    assert.equal(checks.length, 6);
  } finally {
    end = await run.stop();
  }
  assert.deepEqual(end, { survivors: [], forced: [], changed: [] });
  assert.ok(run.instances.every(i => !groupAlive(i.pid)));
  assert.deepEqual(given.map(sha256), before);
  assert.deepEqual(readdirSync(snapshots).sort(), given.map(file => basename(file)).sort());
  assert.deepEqual(readdirSync(join(dir, 'runs')), []);
});

test('--serve: the manifest names what runs once all answer; SIGTERM stops them all; killed outright, its instances end too', async t => {
  const dir = scratch(t, 'multi-serve-');
  const [manifestFile, pidFile] = [join(dir, 'manifest.json'), join(dir, 'pid')];
  // No port file: the port is read from the log.
  const args = ['--count', '2', '--serve', '--manifest', manifestFile, '--pid-file', pidFile, '--dir', join(dir, 'runs'), '--env', 'APP_PORT_FILE='];
  const manifestOf = h => until('the manifest', () => (h.child.exitCode === null ? existsSync(manifestFile) && JSON.parse(readFileSync(manifestFile, 'utf8')) : assert.fail(h.out.text)));
  const first = harness(t, args);
  const manifest = await manifestOf(first);
  assert.equal(manifest.instances.length, 2);
  assert.equal(readFileSync(pidFile, 'utf8').trim(), String(first.child.pid));
  assert.ok(!JSON.stringify(manifest).includes('token'));
  for (const i of manifest.instances) {
    const login = await fetch(`${i.url}/api/auth/login`, { method: 'POST', headers: { 'content-type': 'application/json' }, body: JSON.stringify({ username: 'lab', password: 'any' }) });
    assert.equal(login.status, 200);
  }
  first.child.kill('SIGTERM');
  assert.equal(await first.ended, 0, first.out.text);
  assert.ok(manifest.instances.every(i => !groupAlive(i.pid)));
  assert.deepEqual(readdirSync(dir), ['runs'], 'manifest and pid file gone');
  assert.deepEqual(readdirSync(join(dir, 'runs')), []);

  if (!['/usr/bin/setpriv', '/bin/setpriv'].some(existsSync)) return t.diagnostic('no setpriv here: an outright kill is not covered');
  const second = harness(t, args);
  const { instances } = await manifestOf(second);
  second.child.kill('SIGKILL');
  await second.ended;
  await until('the instances to end', () => instances.every(i => !groupAlive(i.pid)), 20_000);
});

test('an instance that cannot start: said with the end of its log, and none is left running', async t => {
  const dir = scratch(t, 'multi-fail-');
  // The open login refuses any address but loopback.
  await assert.rejects(startInstances({ count: 2, dir, env: { APP_HOST: '0.0.0.0' } }), error => /app-\d ended while starting/.test(error.message) && /not a loopback address/.test(error.message));
  assert.deepEqual(readdirSync(dir), []);
  await assert.rejects(startInstances({ count: 0, dir }), /--count is 1 to 16/);
  // Stopped before they answer: the same clean end.
  const early = harness(t, ['--count', '2', '--serve', '--dir', dir]);
  await until('the instances to be started', () => readdirSync(dir).some(run => existsSync(join(dir, run, 'app-2', 'app.log'))));
  early.child.kill('SIGINT');
  assert.equal(await early.ended, 1);
  assert.match(early.out.text, /Stopped while starting/);
  assert.deepEqual(readdirSync(dir), []);
  const bad = harness(t, ['--count', '2']);
  assert.equal(await bad.ended, 1);
  assert.match(bad.out.text, /Give --verify or --serve/);
});

// ------------------------------------------------------------------ one long-lived copy (tools/lab/dev-app.sh)

/**
 * dev-app.sh in a checkout and a lab of its own, with stand-ins for all it runs, so nothing is started and nothing is
 * asked over the network: systemd-run notes the unit (a file in units/ with its settings) and its port, systemctl
 * knows those, the health answer is DEV_TEST_SYNC, npm builds web/ slowly with index.html first, as vite does.
 */
function devApp(t) {
  const dir = scratch(t, 'dev-app-');
  const [bin, units, lab, repo] = ['bin', 'units', 'lab', 'repo'].map(name => join(dir, name));
  for (const d of [bin, units, lab, join(repo, 'tools/lab')]) mkdirSync(d, { recursive: true });
  const script = join(repo, 'tools/lab/dev-app.sh');
  copyFileSync(join(import.meta.dirname, '..', 'tools/lab/dev-app.sh'), script);
  writeFileSync(join(lab, 'snapshot.json'), '{}');
  writeFileSync(join(dir, 'calls'), '');
  const standIn = (name, ...lines) => writeFileSync(join(bin, name), ['#!/bin/bash', `calls=${dir}/calls units=${units} web=${repo}/web`, ...lines, ''].join('\n'), { mode: 0o755 });
  standIn(
    'systemd-run',
    '[[ " $* " != *" --scope "* ]] || exit 0',
    'for a in "$@"; do case "$a" in --unit=*) unit="${a#--unit=}" ;; APP_PORT_FILE=*) port="${a#*=}" ;; esac; done',
    '[ -f "$web/done" ] || echo "started without a whole web/" >>"$calls"',
    'if [ -n "$DEV_TEST_TAKEN" ]; then echo DEV_APP_START=another >"$units/$unit.service"; echo "$unit.service exists" >&2; exit 1; fi',
    `printf '%s\\n' "$@" | grep -E '^[A-Z_]+=' >"$units/$unit.service"`,
    'echo 45678 >"$port"',
  );
  standIn(
    'systemctl',
    'unit="${*: -1}"',
    'case "$*" in',
    '  *is-active*) [ -f "$units/$unit" ] ;;',
    `  *"show -p Environment"*) tr '\\n' ' ' <"$units/$unit" ;;`,
    '  *" stop "*) rm "$units/$unit" ;;',
    'esac',
  );
  standIn('curl', `printf '{"sync":"%s"}' "$DEV_TEST_SYNC"`);
  standIn('npm', 'echo "npm $*" >>"$calls"', 'mkdir -p "$web"; echo page >"$web/index.html"; sleep 1.5; echo >"$web/done"');
  // Enough memory, whatever this machine has left.
  standIn('awk', '[[ "$*" != *MemAvailable* ]] || { echo 8000; exit; }', 'exec /usr/bin/awk "$@"');
  const start = (name, { sync = 'offline_seed', account = true, ...env } = {}) => {
    const own = join(dir, name);
    mkdirSync(own);
    if (account) writeFileSync(join(own, 'credentials.json'), '{}');
    const child = spawn('bash', [script, '--readonly', '--port', '0', '--dir', own], {
      env: { PATH: `${bin}:${process.env.PATH}`, HOME: dir, ITHOMIINI_LAB_DIR: lab, DEV_TEST_SYNC: sync, ...env },
      stdio: ['ignore', 'pipe', 'pipe'],
    });
    t.after(() => child.kill('SIGKILL'));
    const out = { text: '' };
    for (const s of [child.stdout, child.stderr]) s.on('data', d => (out.text += d));
    return { child, out, ended: new Promise(done => child.on('close', (code, signal) => done(code ?? signal))) };
  };
  return { start, units: () => readdirSync(units), calls: () => readFileSync(join(dir, 'calls'), 'utf8').trim().split('\n').filter(Boolean) };
}

test('dev-app.sh: starts side by side build a missing web/ once, and none starts before it is whole', async t => {
  const f = devApp(t);
  const starts = ['a', 'b', 'c'].map(name => f.start(name));
  for (const s of starts) assert.equal(await s.ended, 0, s.out.text);
  assert.equal(f.calls().length, 1, f.calls().join('\n'));
  assert.match(f.calls()[0], /^npm .*run build$/);
  assert.equal(f.units().length, 3, 'all three stay up');
});

test('dev-app.sh: a start that fails or is stopped leaves no unit of its own running, and stops nobody else’s', async t => {
  const f = devApp(t);
  const ok = f.start('ok');
  assert.equal(await ok.ended, 0, ok.out.text);
  const [up] = f.units();
  // The second: no account can be made, as nothing listens there.
  for (const [name, more, says] of [['sync-error', { sync: 'error' }, /its first sync failed/], ['no-account', { account: false }, /Stopped ithomiini-dev-auto/]]) {
    const s = f.start(name, more);
    assert.equal(await s.ended, 1, s.out.text);
    assert.match(s.out.text, says);
    assert.deepEqual(f.units(), [up], name);
  }
  for (const [signal, code] of [['SIGTERM', 143], ['SIGINT', 130]]) {
    const s = f.start(signal, { sync: 'syncing' });
    await until('its unit', () => f.units().length === 2);
    s.child.kill(signal);
    assert.equal(await s.ended, code, s.out.text);
    assert.deepEqual(f.units(), [up], signal);
  }
  // A unit of that name that another start made.
  const taken = f.start('taken', { DEV_TEST_TAKEN: '1' });
  assert.equal(await taken.ended, 1, taken.out.text);
  assert.equal(f.units().length, 2);
});
