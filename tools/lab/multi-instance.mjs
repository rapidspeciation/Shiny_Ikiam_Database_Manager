#!/usr/bin/env node
// Several copies of the app at once, from this checkout, for agents that test side by side: each on a free port the
// system gives it, with its own folder (database, photos, log, HOME, temp files) and its own process group, all on one
// workbook snapshot that none of them can change (LOCAL_SHEETS=readonly: server/file-sheets.mjs). They start together:
// no port to agree on, no start lock, no systemd (tools/lab/dev-app.sh has all three, for one long-lived copy).
//
//   node tools/lab/multi-instance.mjs --count 3 --verify    boot, check that they are apart, stop; exit 0 when all holds
//   node tools/lab/multi-instance.mjs --count 3 --serve --manifest <file>    keep them up until Ctrl-C or SIGTERM
//
//   --snapshot <snapshot.json>  the workbook (tools/lab/snapshot.sh); a few made-up rows when not given
//   --db <app.sqlite>           (or --db-snapshot) the app's own database: each instance works on a copy of it
//   --dir <folder>              where the run's folder goes (default <lab>/multi, ITHOMIINI_LAB_DIR), and with it a rows file
//                               it had to make (else kept in <lab>/rows for the next runs)
//   --manifest <file>           with --serve: what runs where, as JSON, written once all of them answer
//   --pid-file <file>           this process's PID: `kill` it to stop them all
//   --env K=V                   (repeatable) one of the app's settings, for every instance
//   --timeout <seconds>         for all of them to answer (default 180)
//   --keep                      leave the run's folder (logs, databases) behind
//   --json                      the report or manifest on stdout as JSON, the progress on stderr
//
// Every instance logs in with any password (the lab's open login, loopback only); the username `lab` is its admin.
// None reaches Google, WhatsApp, T3 or an AI: LOCAL_MODE, and only the settings below are passed on.
// The files given (the snapshot, any rows file beside it, the database) are hashed before anything else is done and after
// the stop: a changed byte is a failure. A rows file beside the snapshot is used when fresh, never made again there.

import { spawn } from 'node:child_process';
import { createHash, randomBytes, randomUUID } from 'node:crypto';
import {
  chmodSync, closeSync, constants, copyFileSync, createReadStream, existsSync, mkdirSync, mkdtempSync, openSync,
  readFileSync, readdirSync, realpathSync, renameSync, rmSync, statSync, writeFileSync,
} from 'node:fs';
import { homedir } from 'node:os';
import { basename, delimiter, dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { rowsFileFresh, rowsFileIn, rowsFileName, rowsFolder } from '../../server/file-sheets.mjs';
import { moduleMap } from '../../server/schema.mjs';

const REPO = resolve(dirname(fileURLToPath(import.meta.url)), '../..');
const sleep = ms => new Promise(done => setTimeout(done, ms));
const oneLine = error => String(error?.message ?? error).split('\n')[0];

/** Passed on from the caller. Nothing else is: a credential or an address in the caller's shell must not reach a test copy. */
const PASSED_ON = /^(PATH|LANG|LC_\w+|TZ|NODE_OPTIONS|NODE_COMPILE_CACHE|UV_THREADPOOL_SIZE|NOAI_\w+)$/;

export function sha256File(path) {
  return new Promise((done, failed) => {
    const hash = createHash('sha256');
    createReadStream(path, { highWaterMark: 1 << 20 }).on('data', d => hash.update(d)).on('error', failed).on('end', () => done(hash.digest('hex')));
  });
}

/** A small workbook to boot on without the lab's snapshot: every sheet, all empty but for `rows` collected butterflies. */
export function writeFixtureSnapshot(file, rows = 40) {
  const species = ['Mechanitis polymnia', 'Oleria onega', 'Hypothyris anastasia', 'Ithomia salapia'];
  const collected = Array.from({ length: rows }, (_, i) => ({
    row: i + 2,
    values: { CAM_ID: `CAM${String(900001 + i)}`, SPECIES: species[i % species.length], Sex: i % 2 ? 'male' : 'female' },
  }));
  const sheets = Object.fromEntries([...moduleMap.keys()].map(sheet => [sheet, []]));
  writeFileSync(file, JSON.stringify({ sheets: { ...sheets, Collection_data: collected } }), { mode: 0o444 });
  return file;
}

function run(args, { env = process.env } = {}) {
  return new Promise((done, failed) => {
    const child = spawn(process.execPath, args, { cwd: REPO, env, stdio: ['ignore', 'ignore', 'pipe'] });
    let err = '';
    child.stderr.on('data', d => (err += d));
    child.on('error', failed);
    child.on('close', (code, signal) => (code === 0 ? done() : failed(new Error(err.trim() || `exit ${code ?? signal}`))));
  });
}

/** Whether any process of the group `pid` leads is left. */
export function groupAlive(pid) {
  try {
    process.kill(-pid, 0);
    return true;
  } catch (error) {
    return error.code === 'EPERM';
  }
}
function signalGroup(pid, signal) {
  try {
    process.kill(-pid, signal);
  } catch {
    // Gone already.
  }
}

/** The files given to a run, none of them ever its to change: the snapshot, what the lab keeps beside it, the database. */
function suppliedFiles(snapshot, db) {
  const beside = readdirSync(dirname(snapshot))
    .filter(name => (name.startsWith(`${basename(snapshot)}.`) && name.endsWith('.rows.sqlite')) || name === 'drive-listing.json')
    .map(name => join(dirname(snapshot), name));
  return [snapshot, ...beside, ...(db ? [db] : [])];
}
/** The rows file the instances share: the one beside the snapshot when it is fresh, else one in `rowsDir`, made now if needed. */
async function rowsFor(snapshot, rowsDir) {
  const beside = rowsFileName(snapshot);
  if (rowsFileFresh(beside, snapshot)) return beside;
  await run(['--max-old-space-size=4096', join(REPO, 'server/file-sheets.mjs'), 'ensure', snapshot, rowsDir]);
  return rowsFileIn(rowsDir, snapshot);
}

/** Where `file` is looked for on the PATH. */
const onPath = name => (process.env.PATH ?? '').split(delimiter).map(d => join(d, name)).find(f => existsSync(f));

/** Refuses to start more than the memory left can take (an in-parallel start peaks near 1.1 GB each on the lab's workbook). */
function checkMemory(count, snapshot) {
  let available;
  try {
    available = Number(/^MemAvailable:\s+(\d+)/m.exec(readFileSync('/proc/meminfo', 'utf8'))[1]) / 1024;
  } catch {
    return; // Not Linux: not known.
  }
  const needed = 512 + count * (statSync(snapshot).size > 50e6 ? 1100 : 300);
  if (available < needed) throw new Error(`Only ${Math.round(available)} MB of memory available, ${needed} MB needed for ${count} instances: not started`);
}

/**
 * Boots `count` instances together and waits until each answers with its first sync done. Returns the run:
 * { dir, instances: [{ name, url, port, pid, dir, log, sync, spawned_ms, ready_ms }], sources, stop() }
 * (both times from the same start). When one fails, all are
 * stopped and it throws, as when `signal` (an AbortSignal) says to give up. `stop()` ends every process and returns what is left to report: { survivors, changed }.
 */
export async function startInstances({ count = 3, snapshot = null, db = null, dir = null, env = {}, timeoutMs = 180_000, keep = false, signal = null, log = () => {} } = {}) {
  if (!Number.isInteger(count) || count < 1 || count > 16) throw new Error(`--count is 1 to 16, not ${count}`);
  const parent = resolve(dir ?? join(process.env.ITHOMIINI_LAB_DIR || join(homedir(), '.cache', 'ithomiini-lab'), 'multi'));
  mkdirSync(parent, { recursive: true });
  const root = mkdtempSync(join(parent, `${new Date().toISOString().replace(/[-:]|\.\d+/g, '')}-`));
  const instances = [];
  const sources = [];
  let stopped = null;
  // This process ending in any way it can still act on: no instance outlives it.
  const onExit = () => instances.forEach(i => signalGroup(i.pid, 'SIGKILL'));
  process.on('exit', onExit);
  const changedSources = async () => {
    const changed = [];
    for (const s of sources) if ((await sha256File(s.path).catch(oneLine)) !== s.sha256) changed.push(s.path);
    return changed;
  };
  const stop = () =>
    (stopped ??= (async () => {
      for (const i of instances) signalGroup(i.pid, 'SIGTERM');
      // The app finishes saves in progress first; then whatever is left of its group.
      const until = Date.now() + 10_000;
      while (Date.now() < until && instances.some(i => groupAlive(i.pid))) await sleep(50);
      const forced = instances.filter(i => groupAlive(i.pid));
      for (const i of forced) signalGroup(i.pid, 'SIGKILL');
      for (let n = 0; n < 40 && forced.some(i => groupAlive(i.pid)); n++) await sleep(50);
      process.off('exit', onExit);
      const survivors = instances.filter(i => groupAlive(i.pid)).map(i => i.pid);
      const changed = await changedSources();
      if (!keep) rmSync(root, { recursive: true, force: true });
      return { survivors, forced: forced.map(i => i.pid), changed };
    })());

  try {
    if (!snapshot) log('No --snapshot: a few made-up rows');
    const given = snapshot ? resolve(snapshot) : writeFixtureSnapshot(join(root, 'fixture-snapshot.json'));
    if (!statSync(given).isFile()) throw new Error(`Not a snapshot: ${given}`);
    checkMemory(count, given);
    if (db && existsSync(`${resolve(db)}-wal`) && statSync(`${resolve(db)}-wal`).size > 0)
      throw new Error(`${db} is in use (it has a -wal file with changes): give a finished copy (VACUUM INTO)`);
    const hashed = paths => Promise.all(paths.map(async path => ({ path, sha256: await sha256File(path) })));
    // Before anything is made from them.
    sources.push(...(await hashed(suppliedFiles(given, db && resolve(db)))));
    const rowsDir = dir || !snapshot ? join(root, 'rows') : rowsFolder();
    const rows = await rowsFor(given, rowsDir);
    if (!sources.some(s => s.path === rows)) sources.push(...(await hashed([rows])));

    if (signal?.aborted) throw new Error('Stopped while starting');
    const passed = Object.fromEntries(Object.entries(process.env).filter(([name]) => PASSED_ON.test(name)));
    const heap = statSync(given).size > 50e6 ? 1280 : 512;
    const listing = join(dirname(given), 'drive-listing.json');
    // The kernel stops an instance when this process is killed outright and cannot do it itself.
    const setpriv = onPath('setpriv');
    const started = performance.now();
    for (let n = 1; n <= count; n++) {
      const own = join(root, `app-${n}`);
      for (const d of ['', 'home', 'tmp', 'photos']) mkdirSync(join(own, d), { recursive: true, mode: 0o700 });
      const database = join(own, 'app.sqlite');
      if (db) {
        copyFileSync(resolve(db), database, constants.COPYFILE_FICLONE);
        chmodSync(database, 0o600);
      }
      const token = randomBytes(18).toString('base64url');
      const portFile = join(own, 'port');
      const logFile = join(own, 'app.log');
      const out = openSync(logFile, 'a', 0o600);
      const command = [process.execPath, 'server/index.mjs'];
      if (setpriv) command.unshift(setpriv, '--pdeathsig', 'TERM', '--');
      const child = spawn(command[0], command.slice(1), {
        cwd: REPO,
        // A process group of its own: a stop reaches its workers' children too.
        detached: true,
        stdio: ['ignore', out, out],
        env: {
          ...passed,
          HOME: join(own, 'home'),
          TMPDIR: join(own, 'tmp'),
          NODE_OPTIONS: `${passed.NODE_OPTIONS ?? ''} --max-old-space-size=${heap} --expose-gc`.trim(),
          LOCAL_MODE: '1', SEED_FILE: given, LOCAL_SHEETS: 'readonly', READ_ONLY_SNAPSHOT: '1', LOCAL_ROWS_DIR: rowsDir,
          DATABASE_PATH: database, PHOTO_CACHE_DIR: join(own, 'photos'),
          APP_HOST: '127.0.0.1', APP_PORT: '0', APP_PORT_FILE: portFile, APP_BASE_PATH: '/', SECURE_COOKIES: '0',
          ITHOMIINI_LAB_OPEN_LOGIN: '1', SETUP_TOKEN: token,
          ITHOMIINI_GOG_BIN: join(REPO, 'tools/lab/fake-gog.sh'), GOG_ACCOUNT: 'lab',
          SYNC_INTERVAL_MS: '0', READINGS: '0', ASSISTANT_TOOL_WORKERS: '1', SEARCH_WORKERS: '1', WORKER_IDLE_MINUTES: '5', IDENTIFIER_IDLE_MINUTES: '2',
          ...(existsSync(listing) ? { DRIVE_LISTING_FILE: listing } : {}),
          ...env,
        },
      });
      closeSync(out);
      const instance = { name: `app-${n}`, pid: child.pid, port: null, url: null, dir: own, log: logFile, sync: null, spawned_ms: Math.round(performance.now() - started), ready_ms: null };
      // Not in what is printed or written to the manifest.
      Object.defineProperty(instance, 'private', { value: { token, portFile, started, ended: null } });
      child.on('error', error => (instance.private.ended = oneLine(error)));
      child.on('exit', (code, signal) => (instance.private.ended ??= `exit ${code ?? signal}`));
      if (!child.pid) throw new Error(`${instance.name} did not start: ${command[0]}`);
      instances.push(instance);
    }
    const until = Date.now() + timeoutMs;
    await Promise.all(instances.map(i => ready(i, until, signal)));
    for (const i of instances) log(`${i.name}  ${i.url}  pid ${i.pid}  ready in ${i.ready_ms} ms (sync ${i.sync})`);
    return { dir: root, instances, sources, boot_ms: Math.round(performance.now() - started), changedSources, stop };
  } catch (error) {
    const logs = instances.filter(i => i.private.ended).map(i => `== ${i.name} (${i.private.ended}), the end of its log:\n${logEnd(i.log)}`);
    await stop();
    if (logs.length) error.message += `\n${logs.join('\n')}`;
    throw error;
  }
}

function logEnd(file) {
  try {
    return readFileSync(file, 'utf8').trimEnd().split('\n').slice(-15).join('\n');
  } catch {
    return '(none)';
  }
}

/** The port `i` listens on: from APP_PORT_FILE, else from the line it logs when it does. Null until then. */
function portOf(i) {
  let port = null;
  try {
    port = Number(readFileSync(i.private.portFile, 'utf8').trim());
  } catch {
    port = Number(/^Ithomiini app listening on \S*:(\d+)(?:\/|\s|$)/m.exec(readFileSync(i.log, 'utf8'))?.[1]);
  }
  return port > 0 ? port : null;
}

async function ready(i, until, signal) {
  let last = 'no port yet';
  while (Date.now() < until) {
    if (signal?.aborted) throw new Error('Stopped while starting');
    if (i.private.ended) throw new Error(`${i.name} ended while starting`);
    i.port ??= portOf(i);
    if (i.port) {
      i.url = `http://127.0.0.1:${i.port}`;
      const health = await fetch(`${i.url}/health`, { signal: AbortSignal.timeout(5000) }).then(r => r.json()).catch(error => (last = oneLine(error), null));
      if (health) last = `status ${health.status}, sync ${health.sync}`;
      if (health?.sync === 'error') throw new Error(`${i.name}: its first sync failed`);
      if (health?.status === 'ok' && health.sync !== 'syncing') {
        // offline_seed: the whole snapshot read; stale: a sheet of it is missing or could not be read.
        i.sync = health.sync;
        i.ready_ms = Math.round(performance.now() - i.private.started);
        return;
      }
    }
    await sleep(50);
  }
  throw new Error(`${i.name} was not ready in time (${last})`);
}

/** One person's session on an instance: its calls carry the cookie and the CSRF token. */
async function signIn(i) {
  const session = { cookie: '', csrf: '' };
  const call = async (method, path, body, { cookie = session.cookie } = {}) => {
    const r = await fetch(i.url + path, {
      method,
      headers: { cookie, ...(body ? { 'content-type': 'application/json', 'x-csrf-token': session.csrf } : {}) },
      ...(body ? { body: JSON.stringify({ requestId: randomUUID(), ...body }) } : {}),
      signal: AbortSignal.timeout(30_000),
    });
    const text = await r.text();
    return { status: r.status, text, body: /^[[{]/.test(text) ? JSON.parse(text) : null, cookie: r.headers.get('set-cookie')?.split(';')[0] };
  };
  // A new database has nobody yet; a copy of one with people has its admin already.
  let r = await call('POST', '/api/auth/setup', { token: i.private.token, username: 'lab', password: randomBytes(12).toString('base64url'), displayName: 'Lab' });
  if (r.status !== 201) r = await call('POST', '/api/auth/login', { username: 'lab', password: 'any' });
  if (![200, 201].includes(r.status)) throw new Error(`${i.name}: no sign-in (${r.status} ${r.text.slice(0, 200)})`);
  session.cookie = r.cookie;
  session.csrf = r.body.csrf;
  return { call, cookie: r.cookie };
}

/**
 * That the instances of `run` are apart: each its own port, process and session; a workbook edit and a new account made
 * in one, all at the same time, are in that one alone; the shared files keep every byte. Returns [{ check, ok, detail }].
 */
export async function checkIsolation(run) {
  const { instances } = run;
  const checks = [];
  const check = (name, bad) => checks.push({ check: name, ok: bad.length === 0, ...(bad.length ? { detail: bad.join('; ') } : {}) });
  const distinct = key => new Set(instances.map(i => i[key])).size === instances.length;
  check('each has a port, a process and a folder of its own', ['port', 'pid', 'dir'].filter(key => !distinct(key)));

  const people = await Promise.all(instances.map(signIn));
  const each = async fn => (await Promise.all(instances.map(async (i, n) => (await Promise.all(instances.map((j, m) => fn(n, m)))).filter(Boolean)))).flat();
  check('a session of one is unknown to the others', await each(async (n, m) => {
    const known = !!(await people[m].call('GET', '/api/auth/session', null, { cookie: people[n].cookie })).body?.user;
    return known === (n === m) ? null : `${instances[n].name}'s session in ${instances[m].name}: ${known ? 'known' : 'unknown'}`;
  }));

  // The same row in every one, at the same moment, each with its own text.
  const SHEET = 'Collection_data';
  const mark = randomBytes(6).toString('hex');
  const text = n => `edit-${mark}-${n}`;
  const failed = [];
  await Promise.all(people.map(async ({ call }, n) => {
    const edit = await call('POST', '/api/local/sheet-edit', { sheet: SHEET, row: 2, values: { SPECIES: text(n) } });
    if (edit.status !== 200) failed.push(`edit in ${instances[n].name}: ${edit.status} ${edit.text.slice(0, 200)}`);
    const user = await call('POST', '/api/admin/users', { username: `only-in-${n + 1}`, password: randomBytes(12).toString('base64url'), displayName: `Only in ${n + 1}`, role: 'observer' });
    if (![200, 201].includes(user.status)) failed.push(`account in ${instances[n].name}: ${user.status} ${user.text.slice(0, 200)}`);
  }));
  check('all of them take edits at the same time', failed);
  const tables = await Promise.all(people.map(({ call }) => call('GET', `/api/table?module=${SHEET}`)));
  check('an edit of the workbook is only in the one it was made in', await each(async (n, m) => {
    const there = tables[m].text.includes(text(n));
    return there === (n === m) ? null : `${instances[n].name}'s edit ${there ? 'is' : 'is not'} in ${instances[m].name}`;
  }));
  const users = await Promise.all(people.map(({ call }) => call('GET', '/api/admin/users')));
  check('a new account is only in the one it was made in', await each(async (n, m) => {
    const there = users[m].text.includes(`"only-in-${n + 1}"`);
    return there === (n === m) ? null : `${instances[n].name}'s account ${there ? 'is' : 'is not'} in ${instances[m].name}`;
  }));
  check('the snapshot’s files are byte for byte as before', await run.changedSources());
  return checks;
}

function parse(argv) {
  const opts = { count: 3, env: {} };
  const value = (name, i) => {
    if (argv[i + 1] === undefined) throw new Error(`${name} needs a value`);
    return argv[i + 1];
  };
  for (let i = 0; i < argv.length; i++) {
    const name = argv[i];
    if (['--verify', '--serve', '--json', '--keep'].includes(name)) opts[name.slice(2)] = true;
    else if (name === '--count') opts.count = Number(value(name, i++));
    else if (name === '--timeout') opts.timeoutMs = Number(value(name, i++)) * 1000;
    else if (['--snapshot', '--db', '--db-snapshot', '--dir', '--manifest', '--pid-file'].includes(name)) opts[{ '--db-snapshot': 'db', '--pid-file': 'pidFile' }[name] ?? name.slice(2)] = value(name, i++);
    else if (name === '--env') {
      const [, key, given] = /^([A-Z_][A-Z0-9_]*)=([\s\S]*)$/.exec(value(name, i++)) ?? [];
      if (!key) throw new Error('--env K=V');
      opts.env[key] = given;
    } else throw new Error(`Unknown option ${name} (see the top of ${basename(process.argv[1])})`);
  }
  if (!!opts.verify === !!opts.serve) throw new Error('Give --verify or --serve');
  if (opts.timeoutMs !== undefined && !(opts.timeoutMs > 0)) throw new Error('--timeout is a number of seconds');
  return opts;
}

async function main(argv) {
  const opts = parse(argv);
  const say = line => (opts.json ? console.error(line) : console.log(line));
  const stopping = new AbortController();
  const asked = new Promise(done => stopping.signal.addEventListener('abort', () => done(null)));
  for (const s of ['SIGINT', 'SIGTERM', 'SIGHUP']) process.on(s, () => stopping.abort(s));
  const writeWhole = (file, text) => {
    writeFileSync(`${file}.tmp`, text);
    renameSync(`${file}.tmp`, file);
  };
  if (opts.pidFile) writeWhole(opts.pidFile, `${process.pid}\n`);
  const written = [opts.pidFile, opts.serve && opts.manifest].filter(Boolean);
  let run = null;
  try {
    run = await startInstances({ ...opts, signal: stopping.signal, log: say });
    say(`${run.instances.length} instances ready together in ${run.boot_ms} ms (${run.dir})`);
    if (opts.serve) {
      const manifest = { pid: process.pid, startedAt: new Date().toISOString(), dir: run.dir, boot_ms: run.boot_ms, login: { username: 'lab', password: 'any' }, sources: run.sources, instances: run.instances };
      // The admin `lab` of each, so its login works from the first request.
      await Promise.all(run.instances.map(signIn));
      if (!existsSync(join(REPO, 'web/index.html'))) say('web/ is not built here (npm run build): only the API answers');
      if (opts.manifest) writeWhole(opts.manifest, `${JSON.stringify(manifest, null, 2)}\n`);
      if (opts.json) console.log(JSON.stringify(manifest));
      say('Ctrl-C or SIGTERM stops them all');
      // One that ends by itself is said, and the others go on.
      const watch = setInterval(() => {
        for (const i of run.instances)
          if (i.private.ended && !i.private.said) {
            i.private.said = true;
            say(`${i.name} ended (${i.private.ended}): ${i.log}`);
          }
      }, 1000);
      await asked;
      clearInterval(watch);
      const { survivors, changed } = await run.stop();
      say(`Stopped (${stopping.signal.reason})`);
      for (const pid of survivors) console.error(`Still running: process group ${pid}`);
      for (const file of changed) console.error(`Changed while they ran: ${file}`);
      return survivors.length || changed.length ? 1 : 0;
    }
    const t = performance.now();
    const checking = checkIsolation(run);
    // Asked to stop meanwhile: its calls fail once the instances are gone.
    checking.catch(() => {});
    const checks = await Promise.race([checking, asked]);
    if (!checks) return 130;
    const checks_ms = Math.round(performance.now() - t);
    const t2 = performance.now();
    const { survivors, forced, changed } = await run.stop();
    checks.push({ check: 'every process has ended, and the shared files are as before', ok: !survivors.length && !changed.length, ...(survivors.length || changed.length ? { detail: [...survivors, ...changed].join(', ') } : {}) });
    const ok = checks.every(c => c.ok);
    const report = { ok, count: run.instances.length, boot_ms: run.boot_ms, checks_ms, stop_ms: Math.round(performance.now() - t2), forced, instances: run.instances, sources: run.sources, checks };
    for (const c of checks) say(`${c.ok ? 'ok  ' : 'FAIL'}  ${c.check}${c.detail ? `: ${c.detail}` : ''}`);
    if (opts.json) console.log(JSON.stringify(report, null, 2));
    return ok ? 0 : 1;
  } finally {
    await run?.stop();
    for (const file of written) rmSync(file, { force: true });
  }
}

if (process.argv[1] && fileURLToPath(import.meta.url) === realpathSync(process.argv[1]))
  main(process.argv.slice(2)).then(
    code => process.exit(code),
    error => {
      console.error(error.message);
      process.exit(1);
    },
  );
