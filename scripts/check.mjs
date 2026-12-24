#!/usr/bin/env node
import { existsSync, mkdirSync, readdirSync, readFileSync, realpathSync, renameSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { spawn, spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { homedir } from 'node:os';
import { dirname, join, relative, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const REPO = join(dirname(fileURLToPath(import.meta.url)), '..');

function files(path) {
  return readdirSync(path, { withFileTypes: true }).flatMap(entry =>
    entry.isDirectory() ? files(`${path}/${entry.name}`) : [`${path}/${entry.name}`],
  );
}

const readJson = path => {
  try {
    return JSON.parse(readFileSync(path, 'utf8'));
  } catch {
    return null;
  }
};
const real = path => {
  try {
    return realpathSync(path);
  } catch {
    return path;
  }
};
/** When it was written; 0 when another run removed it meanwhile. */
const modified = path => statSync(path, { throwIfNoEntry: false })?.mtimeMs ?? 0;
const writeWhole = (path, text) => {
  const tmp = `${path}.${process.pid}.tmp`;
  writeFileSync(tmp, text);
  renameSync(tmp, path);
};

// ------------------------------------------------------------------ the frontend's type check

/** The folder of a checkout's frontend in its incremental file: every path in it is written from there. */
const OWN = /^(.*\/)?frontend\/vite\.config\.ts$/;
/**
 * The incremental file `info` of the checkout it was made in, as if that checkout were `frontend` (null when it is not
 * one of ours). Only the paths change. vue-tsc compares every file's hash with the file now there, and checks again
 * those that differ and whatever depends on them, as it does in one checkout from one run to the next.
 */
export function movedBuildInfo(info, dir, frontend) {
  const own = info?.fileNames?.find(name => OWN.test(name))?.replace(/vite\.config\.ts$/, '');
  if (!own) return null;
  // node_modules by its real path: a worktree's may be a link to another checkout's.
  const modules = info.fileNames.find(name => /\/node_modules\/typescript\/lib\//.test(name))?.replace(/\/node_modules\/typescript\/lib\/.*$/, '/node_modules/');
  const here = `${relative(dir, frontend)}/`;
  const hereModules = `${relative(dir, real(join(frontend, 'node_modules')))}/`;
  const root = own.replace(/frontend\/$/, '');
  const hereRoot = here.replace(/frontend\/$/, '');
  const move = name => {
    if (modules && name.startsWith(modules)) return hereModules + name.slice(modules.length);
    if (name.startsWith(own)) return here + name.slice(own.length);
    return name.startsWith(root) ? hereRoot + name.slice(root.length) : name;
  };
  return { ...info, fileNames: info.fileNames.map(move) };
}

/** A new checkout's first check starts from the newest incremental file of another checkout, instead of from nothing. */
export function seedBuildInfo(buildInfo, frontend) {
  if (existsSync(buildInfo)) return null;
  const dir = dirname(buildInfo);
  const others = readdirSync(dir)
    .filter(name => name.endsWith('.tsbuildinfo'))
    .map(name => join(dir, name))
    .map(path => [path, modified(path)])
    .sort((a, b) => b[1] - a[1])
    .map(([path]) => path);
  for (const other of others.slice(0, 5)) {
    const moved = movedBuildInfo(readJson(other), dir, frontend);
    if (!moved) continue;
    writeWhole(buildInfo, JSON.stringify(moved));
    return other;
  }
  return null;
}

/** Folders outside frontend/ the page's code imports from: read before a check whose incremental file does not say yet. */
const OUTSIDE = ['../server', '../tools/identifier'];
const hashOf = text => createHash('sha256').update(text).digest('hex');
/**
 * What `path` holds, as a hash. A folder (`path` ends in /) by the names an import can find in it: a new x.mts goes
 * before the x.d.mts that was read. All of src/, folders included: tsconfig.json takes in every file there.
 */
function contentHash(path) {
  try {
    if (!path.endsWith('/')) return hashOf(readFileSync(path));
    if (path.endsWith('/frontend/src/')) return hashOf(files(path.slice(0, -1)).map(file => relative(path, file)).sort().join('\0'));
    return hashOf(readdirSync(path).filter(name => /\.[cm]?tsx?$/.test(name)).sort().join('\0'));
  } catch {
    return 'missing';
  }
}
/**
 * Everything the result of a type check that read `names` (readFiles) depends on, as [name, path]: those files, the
 * names in src/ and in every folder up to the checkout's that one of them is in, the settings, and what is installed.
 */
function inputPaths(names, frontend) {
  const modules = real(join(frontend, 'node_modules'));
  const folders = new Set(['.', '..']);
  for (const name of names)
    if (!/^(node_modules|src)\//.test(name)) for (let folder = dirname(name); !folders.has(folder) && folder.length > 2; folder = dirname(folder)) folders.add(folder);
  return [
    ...names.map(name => [name, name.startsWith('node_modules/') ? join(modules, name.slice(13)) : resolve(frontend, name)]),
    ['src/', `${join(frontend, 'src')}/`],
    ...[...folders].sort().flatMap(folder => [[`${folder}/`, `${resolve(frontend, folder)}/`], [`${folder}/package.json`, resolve(frontend, folder, 'package.json')]]),
    ...['tsconfig.json', 'package-lock.json'].map(name => [name, join(frontend, name)]),
    ['installed', join(modules, '.package-lock.json')],
  ];
}
/** One hash of all that (inputPaths); `seen`, by path, has each one's own, and gets those it lacks. */
function inputsHash(names, frontend, seen = new Map()) {
  const h = createHash('sha256');
  for (const [name, path] of inputPaths(names, frontend)) {
    if (!seen.has(path)) seen.set(path, contentHash(path));
    h.update(`${name}\0${seen.get(path)}\0`);
  }
  return h.digest('hex');
}
/** The files of the incremental file `buildInfo`, named the same in every checkout. */
function readFiles(buildInfo, frontend) {
  const dir = dirname(buildInfo);
  const modules = real(join(frontend, 'node_modules'));
  return (readJson(buildInfo)?.fileNames ?? [])
    .map(name => resolve(dir, name))
    .map(path => (path.startsWith(`${modules}/`) ? `node_modules/${path.slice(modules.length + 1)}` : relative(frontend, path)));
}
/** Green checks kept (each 100 kB). */
const KEEP_GREEN = 10;
/**
 * Whether a type check passed on exactly these files, in any checkout on this machine: every file it read is byte for
 * byte the same here (as scripts/test-slow.mjs --if-changed).
 */
export function checkedBefore(greenDir, frontend) {
  if (!existsSync(greenDir)) return false;
  const seen = new Map();
  return readdirSync(greenDir)
    .filter(name => name.endsWith('.json'))
    .some(name => {
      const names = readJson(join(greenDir, name))?.files;
      return Array.isArray(names) && names.length > 0 && inputsHash(names, frontend, seen) === name.slice(0, -5);
    });
}
/** What a check about to start may read, by path (contentHash): for keepGreen, after it. */
export function inputsBefore(buildInfo, frontend) {
  const own = readFiles(buildInfo, frontend).filter(name => !name.startsWith('node_modules/'));
  const folders = new Set(['.', ...OUTSIDE, ...own.filter(name => !name.startsWith('src/')).map(name => dirname(name))]);
  const beside = [...folders].flatMap(folder => {
    const dir = resolve(frontend, folder);
    return existsSync(dir) ? readdirSync(dir, { withFileTypes: true }).filter(entry => entry.isFile()).map(entry => join(folder, entry.name)) : [];
  });
  const seen = new Map();
  inputsHash([...new Set([...own, ...beside, ...files(join(frontend, 'src')).map(path => relative(frontend, path))])], frontend, seen);
  return seen;
}
/**
 * Notes a check that passed (`buildInfo` just written by it), unless something it read is not now as it was `before`
 * (inputsBefore) or was not looked at then. By content: a clock set back, or a file put there with an old time, is no matter.
 */
export function keepGreen(greenDir, buildInfo, frontend, before) {
  const names = readFiles(buildInfo, frontend);
  if (!names.length) return;
  const now = new Map();
  const key = inputsHash(names, frontend, now);
  const modules = `${real(join(frontend, 'node_modules'))}/`;
  for (const [path, hash] of now) {
    // The packages' files go by what is installed.
    if (path.startsWith(modules) && !before.has(path)) continue;
    if ((before.get(path) ?? 'missing') !== hash) return;
  }
  mkdirSync(greenDir, { recursive: true });
  writeWhole(join(greenDir, `${key}.json`), JSON.stringify({ files: names }));
  const kept = readdirSync(greenDir).filter(name => name.endsWith('.json')).map(name => join(greenDir, name));
  const age = Object.fromEntries(kept.map(path => [path, modified(path)]));
  for (const old of kept.sort((a, b) => age[b] - age[a]).slice(KEEP_GREEN)) rmSync(old, { force: true });
}

// ------------------------------------------------------------------ the run

const run = (command, args, options = {}) =>
  new Promise(done => {
    const child = spawn(command, args, { stdio: ['ignore', 'inherit', 'pipe'], ...options });
    let stderr = '';
    child.stderr?.on('data', chunk => (stderr += chunk));
    child.on('close', (status, signal) => done({ status, signal, stderr }));
  });

/**
 * The frontend is TypeScript + Vue; its type check needs `npm --prefix frontend install` once. It is incremental (as
 * frontend/package.json's typecheck). Its incremental file is kept in the deploy cache (ITHOMIINI_DEPLOY_CACHE, as
 * scripts/deploy.sh), one per checkout: in frontend/node_modules it went with every `npm ci` (a new lockfile or node).
 * Even so vue-tsc reads and parses every file each time (some 20 s of CPU), so a check that already passed on exactly
 * these files is not run again.
 */
async function typecheck() {
  const cache = join(process.env.ITHOMIINI_DEPLOY_CACHE || join(homedir(), '.cache', 'ithomiini-deploy'), 'typecheck');
  const frontend = resolve(REPO, 'frontend');
  const green = join(cache, 'green');
  if (checkedBefore(green, frontend)) return { status: 0, note: ' (the same files as in a check that passed)' };
  const buildInfo = join(cache, `${createHash('sha256').update(frontend).digest('hex').slice(0, 16)}.tsbuildinfo`);
  mkdirSync(cache, { recursive: true });
  const seeded = seedBuildInfo(buildInfo, frontend);
  const before = inputsBefore(buildInfo, frontend);
  const result = await run(process.execPath, ['node_modules/vue-tsc/bin/vue-tsc.js', '--noEmit', '--incremental', '--tsBuildInfoFile', buildInfo], {
    cwd: frontend,
    stdio: ['ignore', 'inherit', 'inherit'],
  });
  if (result.status === 0) {
    try {
      keepGreen(green, buildInfo, frontend, before);
    } catch (error) {
      console.warn(`Type check not noted (${error.message})`);
    }
  }
  return { ...result, note: seeded ? ' (started from another checkout’s)' : '' };
}

async function main() {
  process.chdir(REPO);
  const targets = [
    ...['server', 'scripts', 'tests'].flatMap(files),
    ...readdirSync('tools/wikiloc').map(name => `tools/wikiloc/${name}`),
    ...readdirSync('tools/lab').map(name => `tools/lab/${name}`),
  ].filter(path => /\.(m?js)$/.test(path));
  // Beside the syntax check.
  const checking = typecheck();

  // Syntax: every file compiled as an ES module (both packages are "type": "module") in one process,
  // instead of a node start per file; a file that fails is checked again with `node --check`, which
  // says where.
const SYNTAX = `
import { readFileSync } from 'node:fs';
import { SourceTextModule } from 'node:vm';
for (const path of process.argv.slice(1)) {
  try { new SourceTextModule(readFileSync(path, 'utf8'), { identifier: path }); }
  catch { console.error(path); }
}`;
  const syntax = await run(process.execPath, ['--experimental-vm-modules', '--no-warnings', '--input-type=module', '-e', SYNTAX, ...targets]);
  const failing = syntax.status === 0 ? syntax.stderr.split('\n').filter(Boolean) : [];
  if (syntax.status !== 0 || failing.length) {
    if (syntax.status !== 0) {
      if (syntax.stderr) process.stderr.write(syntax.stderr);
      process.stderr.write(syntax.signal ? `The syntax check was killed (${syntax.signal})\n` : `The syntax check failed (exit ${syntax.status})\n`);
    } else {
      for (const path of failing) {
        const check = spawnSync(process.execPath, ['--check', path], { encoding: 'utf8' });
        process.stderr.write(check.status !== 0 && check.stderr ? check.stderr : `${path}\n`);
      }
    }
    const tc = await checking;
    if (tc.signal) process.stderr.write(`The frontend type check was killed (${tc.signal})\n`);
    return 1;
  }
  console.log(`Syntax checked ${targets.length} JavaScript files`);

  const tc = await checking;
  if (tc.status !== 0) {
    if (tc.signal) process.stderr.write(`The frontend type check was killed (${tc.signal})\n`);
    return 1;
  }
  console.log(`Type checked the frontend${tc.note}`);
  return 0;
}

if (process.argv[1] && fileURLToPath(import.meta.url) === realpathSync(process.argv[1])) process.exit(await main());
