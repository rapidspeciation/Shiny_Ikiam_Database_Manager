// What the build and the checks keep from one run to the next (the deploy cache, ITHOMIINI_DEPLOY_CACHE): it must give
// exactly what making it again would, and count as nothing when anything it depends on changed or it is damaged.
import test from 'node:test';
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { chmodSync, existsSync, mkdirSync, mkdtempSync, readFileSync, readdirSync, renameSync, rmSync, statSync, symlinkSync, utimesSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { dirname, join, relative } from 'node:path';
import { fileURLToPath } from 'node:url';
import { brotliCompressSync, constants } from 'node:zlib';
import { checkedBefore, inputsBefore, keepGreen, movedBuildInfo, seedBuildInfo } from '../scripts/check.mjs';
import { writeCachedHistory } from '../scripts/instructions-history.mjs';
import { gitHistory } from '../server/instructions.mjs';
import { deployFixture } from './helpers/deploy-fixture.mjs';

const ROOT = fileURLToPath(new URL('..', import.meta.url));
const scratch = t => {
  const dir = mkdtempSync(join(tmpdir(), 'build-cache-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  return dir;
};
const put = (dir, rel, text) => {
  mkdirSync(dirname(join(dir, rel)), { recursive: true });
  writeFileSync(join(dir, rel), text);
};

// ------------------------------------------------------------------ the brotli copies (frontend/vite.config.ts)

const packages = existsSync(join(ROOT, 'frontend/node_modules/vite')) ? false : 'the frontend’s packages are not installed';

test('brotli copies: the bytes of level 11 on a miss and on a hit; a damaged copy is made again; an unwritable cache costs nothing else', { skip: packages }, async t => {
  const { brotliCached } = await import('../frontend/vite.config.ts');
  const dir = join(scratch(t), 'brotli');
  const text = Buffer.from('const especie = "Mechanitis polymnia"; '.repeat(400) + Array.from({ length: 900 }, (_, i) => (i * 7919).toString(36)).join(' '));
  const wanted = brotliCompressSync(text, { params: { [constants.BROTLI_PARAM_QUALITY]: 11, [constants.BROTLI_PARAM_SIZE_HINT]: text.length } });
  const miss = await brotliCached(text, dir);
  assert.equal(miss.hit, false);
  assert.ok(miss.packed.equals(wanted));
  const hit = await brotliCached(text, dir);
  assert.equal(hit.hit, true);
  assert.ok(hit.packed.equals(wanted));
  // Other bytes, one letter apart: another copy.
  const other = Buffer.from(text);
  other[10] ^= 1;
  assert.equal((await brotliCached(other, dir)).hit, false);
  // Damaged (cut short, or with bytes after its end, which node's decoder passes over), or a good copy of something else under this name.
  const kept = readdirSync(dir).map(name => join(dir, name));
  assert.equal(kept.length, 2);
  for (const bad of [wanted.subarray(0, 50), Buffer.concat([wanted, Buffer.from('garbage')]), Buffer.concat([wanted, Buffer.alloc(100_000)]), brotliCompressSync(Buffer.from('something else'))]) {
    for (const path of kept) writeFileSync(path, bad);
    const again = await brotliCached(text, dir);
    assert.equal(again.hit, false);
    assert.ok(again.packed.equals(wanted));
    assert.equal((await brotliCached(text, dir)).hit, true, 'kept again');
  }
  t.mock.method(console, 'warn', () => {});
  // The same bytes at the same time (two built files alike): each writes a file of its own first.
  const twin = Buffer.from('the same text in two files '.repeat(200));
  const twins = await Promise.all(Array.from({ length: 6 }, () => brotliCached(twin, dir)));
  const [keptTwin, ...more] = readdirSync(dir).map(name => join(dir, name)).filter(path => !kept.includes(path));
  assert.deepEqual(more, []);
  for (const { packed } of twins) assert.ok(packed.equals(readFileSync(keptTwin)));
  assert.equal(console.warn.mock.callCount(), 0);
  const blocked = await brotliCached(text, join(kept[0], 'no-folder'));
  assert.ok(blocked.packed.equals(wanted));
  assert.equal(console.warn.mock.callCount(), 1);
});

test('brotli copies: those no build used for a month go, and nothing else in the folder; the threads come from the settings', { skip: packages }, async t => {
  const { brotliCached, buildThreads, pruneBrotliCache } = await import('../frontend/vite.config.ts');
  const dir = scratch(t);
  await brotliCached(Buffer.from('old '.repeat(500)), dir);
  const [old] = readdirSync(dir);
  await brotliCached(Buffer.from('new '.repeat(500)), dir);
  writeFileSync(join(dir, 'notes.txt'), 'not a copy');
  const longAgo = new Date(Date.now() - 40 * 24 * 3600_000);
  for (const name of [old, 'notes.txt']) utimesSync(join(dir, name), longAgo, longAgo);
  await pruneBrotliCache(dir);
  const left = readdirSync(dir);
  assert.equal(left.length, 2);
  assert.ok(left.includes('notes.txt') && !left.includes(old));
  assert.equal(buildThreads({ ITHOMIINI_BUILD_THREADS: '2', UV_THREADPOOL_SIZE: '8' }), 2);
  assert.equal(buildThreads({ UV_THREADPOOL_SIZE: '3' }), 3);
  for (const env of [{}, { ITHOMIINI_BUILD_THREADS: 'x', UV_THREADPOOL_SIZE: '0' }]) assert.ok(buildThreads(env) >= 1 && buildThreads(env) <= 4);
});

// ------------------------------------------------------------------ the instructions' history

test('instructions history: kept while no commit can have changed it, read again when one did or on a merge, always as git gives it', async t => {
  const dir = scratch(t);
  const root = join(dir, 'repo');
  const cache = join(dir, 'cache');
  const file = join(dir, 'history.json');
  mkdirSync(root);
  const env = { ...process.env, GIT_CONFIG_GLOBAL: '/dev/null', GIT_CONFIG_NOSYSTEM: '1', GIT_AUTHOR_NAME: 'test', GIT_AUTHOR_EMAIL: 'test@example.invalid', GIT_COMMITTER_NAME: 'test', GIT_COMMITTER_EMAIL: 'test@example.invalid' };
  const git = (...args) => execFileSync('git', ['-C', root, ...args], { env, encoding: 'utf8' }).trim();
  const commit = (rel, text) => {
    put(root, rel, text);
    git('add', '-A');
    git('commit', '-q', '-m', `${rel}: ${text}`);
  };
  /** The history written now, which must be git's own; whether it came from the cache. */
  const write = async () => {
    const { hit } = await writeCachedHistory({ root, file, cache });
    const written = JSON.parse(readFileSync(file, 'utf8'));
    const { head, entries } = await gitHistory(root);
    assert.deepEqual({ head: written.head, entries: written.entries }, { head, entries });
    assert.ok(Date.now() - Date.parse(written.generatedAt) < 60_000);
    return hit;
  };
  git('init', '-q', '-b', 'main');
  commit('assistant/AGENTS.md', 'the brief');
  commit('assistant/skills/maps/SKILL.md', 'one');
  assert.equal(await write(), false);
  assert.equal(await write(), true, 'the same commit');
  commit('server/other.mjs', 'no instruction');
  assert.equal(await write(), true, 'a commit of other files: kept, with the new HEAD');
  commit('assistant/skills/maps/SKILL.md', 'two');
  assert.equal(await write(), false, 'a skill changed');
  commit('assistant/skills/racks/SKILL.md', 'new');
  assert.equal(await write(), false, 'a new skill');
  // A file not committed yet is listed, with no history.
  put(root, 'assistant/agents/reader.md', 'draft');
  assert.equal(await write(), false, 'a new file in the checkout');
  rmSync(join(root, 'assistant/agents'), { recursive: true });
  assert.equal(await write(), true);
  // The two sides of a merge change the same skill; then a merge that brings only other files.
  git('checkout', '-q', '-b', 'side', 'HEAD~1');
  commit('assistant/AGENTS.md', 'the brief, on the side');
  git('checkout', '-q', 'main');
  commit('assistant/skills/maps/SKILL.md', 'three');
  assert.equal(await write(), false);
  git('merge', '-q', '--no-edit', 'side');
  assert.equal(await write(), false, 'after a merge');
  git('checkout', '-q', '-b', 'other');
  commit('server/other.mjs', 'on another branch');
  git('checkout', '-q', 'main');
  commit('docs/a.md', 'meanwhile');
  assert.equal(await write(), true);
  git('merge', '-q', '--no-edit', 'other');
  assert.equal(await write(), false, 'any merge is read again');
  assert.equal(await write(), true);
  // A damaged copy.
  const kept = readdirSync(cache).map(name => join(cache, name));
  assert.ok(kept.length <= 8);
  for (const path of kept) writeFileSync(path, readFileSync(path, 'utf8').replace('brief', 'BRIEF'));
  assert.equal(await write(), false, 'damaged');
  // Used again: not among the oldest, the first to go.
  const [used] = kept.filter(path => !readFileSync(path, 'utf8').includes('BRIEF'));
  const longAgo = new Date(Date.now() - 40 * 24 * 3600_000);
  utimesSync(used, longAgo, longAgo);
  assert.equal(await write(), true);
  assert.ok(statSync(used).mtimeMs > longAgo.getTime() + 24 * 3600_000);
});

// ------------------------------------------------------------------ the type check (scripts/check.mjs)

/** A frontend/ with the files a check of it reads, and its incremental file in `cache`. */
function checkout(dir, name, cache) {
  const frontend = join(dir, name, 'frontend');
  for (const [rel, text] of [['src/main.ts', 'export {}'], ['src/lib/a.ts', 'export const a = 1'], ['vite.config.ts', 'export default {}'], ['tsconfig.json', '{}'], ['package.json', '{}'], ['package-lock.json', '{}'], ['../tools/identifier/taxonomy.json', '{}'], ['../server/verifications.d.mts', 'export {}'], ['../server/index.mjs', ''], ['../package.json', '{}']]) put(frontend, rel, text);
  if (!existsSync(join(dir, 'packages'))) {
    put(dir, 'packages/typescript/lib/lib.es5.d.ts', 'interface Array {}');
    put(dir, 'packages/.package-lock.json', '{}');
  }
  mkdirSync(join(dir, 'modules'), { recursive: true });
  // Installed once, linked from each worktree.
  if (!existsSync(join(dir, 'modules/node_modules'))) execFileSync('mv', [join(dir, 'packages'), join(dir, 'modules/node_modules')]);
  symlinkSync(join(dir, 'modules/node_modules'), join(frontend, 'node_modules'));
  const paths = [join(dir, 'modules/node_modules/typescript/lib/lib.es5.d.ts'), ...['src/main.ts', 'src/lib/a.ts', '../tools/identifier/taxonomy.json', '../server/verifications.d.mts', 'vite.config.ts'].map(rel => join(frontend, rel))];
  return { frontend, info: { fileNames: paths.map(path => relative(cache, path)), root: [2, 3, 6], version: '5.9.3' } };
}

test('type check: not run again only for the same files, wherever the checkout is', t => {
  const dir = scratch(t);
  const cache = join(dir, 'cache/typecheck');
  const green = join(cache, 'green');
  mkdirSync(cache, { recursive: true });
  const a = checkout(dir, 'a', cache);
  const b = checkout(dir, 'b', cache);
  const buildInfo = join(cache, 'a.tsbuildinfo');
  writeFileSync(buildInfo, JSON.stringify(a.info));
  assert.equal(checkedBefore(green, a.frontend), false);
  // Something changed while the check ran, whatever its time says (a clock set back, a file put there with its old
  // time): not noted. The first check has no incremental file to say what it will read.
  const longAgo = new Date(Date.now() - 40 * 24 * 3600_000);
  for (const known of [buildInfo, join(cache, 'none.tsbuildinfo')]) {
    for (const rel of ['src/lib/a.ts', 'src/lib/during.ts', '../tools/identifier/taxonomy.json', '../server/verifications.d.mts', '../server/verifications.mts', 'tsconfig.json', '../package.json', 'node_modules/.package-lock.json']) {
      const path = join(a.frontend, rel);
      const was = existsSync(path) ? readFileSync(path) : null;
      const before = inputsBefore(known, a.frontend);
      put(a.frontend, rel, 'changed meanwhile');
      utimesSync(path, longAgo, longAgo);
      keepGreen(green, buildInfo, a.frontend, before);
      assert.equal(existsSync(green), false, `${rel} changed during the check`);
      if (was) writeFileSync(path, was);
      else rmSync(path);
    }
  }
  keepGreen(green, buildInfo, a.frontend, inputsBefore(join(cache, 'none.tsbuildinfo'), a.frontend));
  assert.equal(readdirSync(green).length, 1, 'noted after a first check too');
  assert.equal(checkedBefore(green, a.frontend), true);
  assert.equal(checkedBefore(green, b.frontend), true, 'another checkout with the same files');
  for (const [rel, text] of [['src/lib/a.ts', 'export const a = 2'], ['src/lib/new.ts', ''], ['../tools/identifier/taxonomy.json', '[]'], ['../server/verifications.mts', 'export {}'], ['../server/verifications.ts', ''], ['../tools/identifier.d.ts', ''], ['../server/package.json', '{}'], ['../package.json', '{ }'], ['package.json', '{ }'], ['tsconfig.json', '{ }'], ['package-lock.json', '{ }'], ['node_modules/.package-lock.json', '{ }'], ['node_modules/typescript/lib/lib.es5.d.ts', '']]) {
    const path = join(b.frontend, rel);
    const before = existsSync(path) ? readFileSync(path) : null;
    put(b.frontend, rel, text);
    assert.equal(checkedBefore(green, b.frontend), false, `${rel} changed`);
    if (before) writeFileSync(path, before);
    else rmSync(path);
    assert.equal(checkedBefore(green, b.frontend), true, `${rel} as before`);
  }
  // No import of the page can find these.
  put(b.frontend, '../server/new.mjs', '');
  put(b.frontend, '../server/instructions-history.json', '[]');
  assert.equal(checkedBefore(green, b.frontend), true);
  rmSync(join(b.frontend, 'src/lib/a.ts'));
  assert.equal(checkedBefore(green, b.frontend), false, 'a file gone');
});

test('type check: a new checkout starts from another one’s incremental file, its paths moved', t => {
  const dir = scratch(t);
  const cache = join(dir, 'cache/typecheck');
  mkdirSync(cache, { recursive: true });
  const a = checkout(dir, 'a', cache);
  const b = checkout(dir, 'b', cache);
  assert.deepEqual(movedBuildInfo(a.info, cache, b.frontend), b.info);
  assert.equal(movedBuildInfo({ fileNames: ['../elsewhere/x.ts'] }, cache, b.frontend), null);
  assert.equal(movedBuildInfo(null, cache, b.frontend), null);
  const own = join(cache, 'b.tsbuildinfo');
  assert.equal(seedBuildInfo(own, b.frontend), null, 'none yet');
  writeFileSync(join(cache, 'a.tsbuildinfo'), JSON.stringify(a.info));
  writeFileSync(join(cache, 'broken.tsbuildinfo'), '{');
  assert.equal(seedBuildInfo(own, b.frontend), join(cache, 'a.tsbuildinfo'));
  assert.deepEqual(JSON.parse(readFileSync(own, 'utf8')), b.info);
  assert.equal(seedBuildInfo(own, b.frontend), null, 'its own is left as it is');
});

// ------------------------------------------------------------------ the built web/ (scripts/deploy.sh, ITHOMIINI_BUILD_CACHE=1)

/** A deploy fixture whose frontend has the real vite (web_key asks it for the settings) and .env files git ignores, as here. */
function cacheFixture(t) {
  const f = deployFixture();
  t.after(() => f.close());
  symlinkSync(join(ROOT, 'frontend/node_modules/vite'), join(f.repo, 'frontend/node_modules/vite'));
  writeFileSync(join(f.repo, '.gitignore'), `${readFileSync(join(f.repo, '.gitignore'), 'utf8')}.env\n.env.*\n*.csv\n`);
  // node reads it to find vite.
  writeFileSync(join(f.repo, 'package.json'), '{}\n');
  f.sh('git commit -q -am ignore && git push -q team main && git push -q origin main');
  return f;
}
const built = run => run.calls.some(c => c.startsWith('npx vite build'));

test('deploy.sh with ITHOMIINI_BUILD_CACHE=1: web/ is taken from an earlier run only when the frontend is the same and the copy whole; DEPLOY_THREADS reaches the jobs; the times are printed', { skip: packages }, t => {
  const f = cacheFixture(t);
  const push = message => f.sh(`git add -A && git commit -q -m ${message} && git push -q team main && git push -q origin main`);
  const deploy = more => {
    const run = f.run([], { DEPLOY_TEST_BUILD: 'first', DEPLOY_THREADS: '1', ...more });
    assert.match(run.stdout, /Test record: [0-9a-f]{8}, check pass, server pass, frontend pass, build pass/, run.stderr);
    return run;
  };
  const web = () => readFileSync(join(f.repo, 'web/index.html'), 'utf8');
  const first = deploy({ ITHOMIINI_BUILD_CACHE: '1' });
  assert.ok(built(first));
  assert.ok(first.calls.includes('npm --prefix frontend test -- --maxWorkers=1'));
  // Only the server changed.
  put(f.repo, 'server/index.mjs', 'changed\n');
  push('server');
  rmSync(join(f.repo, 'web'), { recursive: true });
  const second = deploy({ ITHOMIINI_BUILD_CACHE: '1', DEPLOY_TEST_BUILD: 'second' });
  assert.ok(!built(second));
  assert.match(second.stdout, /Frontend not built again/);
  assert.equal(web(), '<p>first</p>\n');
  // Not asked for: built, as always.
  assert.ok(built(deploy({ DEPLOY_TEST_BUILD: 'second' })));
  assert.equal(web(), '<p>second</p>\n');
  // A damaged copy, another setting vite reads, a changed page.
  const kept = join(f.env.ITHOMIINI_DEPLOY_CACHE, 'web');
  for (const key of readdirSync(kept)) writeFileSync(join(kept, key, 'web/index.html'), 'damaged');
  assert.ok(built(deploy({ ITHOMIINI_BUILD_CACHE: '1' })));
  assert.ok(!built(deploy({ ITHOMIINI_BUILD_CACHE: '1' })));
  assert.ok(built(deploy({ ITHOMIINI_BUILD_CACHE: '1', VITE_CONFIRM_VISUAL_CARDS: '1' })));
  put(f.repo, 'frontend/src/lib/a.ts', 'changed\n');
  push('page');
  assert.ok(built(deploy({ ITHOMIINI_BUILD_CACHE: '1' })));
  const failed = f.run([], { DEPLOY_TEST_FAIL: 'server' });
  assert.match(failed.stdout, /Deploy times[^]*server +\d+ ms[^]*tests and build +\d+ ms[^]*total +\d+ ms/);
  assert.equal(f.run([], { DEPLOY_THREADS: 'many' }).status, 2);
});

test('deploy.sh with ITHOMIINI_BUILD_CACHE=1: a setting moved to another .env file is another build', { skip: packages }, t => {
  const f = cacheFixture(t);
  const deploy = () => {
    const run = f.run([], { DEPLOY_LOCAL: '1', DEPLOY_LOCAL_TESTS: '1', ITHOMIINI_BUILD_CACHE: '1' });
    assert.equal(run.status, 0, run.stderr);
    return built(run);
  };
  assert.equal(deploy(), true);
  assert.equal(deploy(), false);
  // The same bytes in one file after another, of which a build reads only the first.
  for (const name of ['.env.production.local', '.env.test', '.env.development']) {
    const file = join(f.repo, 'frontend', name);
    writeFileSync(file, 'VITE_CONFIRM_VISUAL_CARDS=1\n');
    assert.equal(deploy(), true, name);
    assert.equal(deploy(), false, `${name}, again`);
    rmSync(file);
  }
  // An ignored file under frontend/public/ (which Vite copies into web/): adding, changing and removing it all miss.
  const ignored = join(f.repo, 'frontend/public/field-data.csv');
  put(f.repo, 'frontend/public/field-data.csv', 'a,b\n1,2\n');
  assert.equal(deploy(), true, 'ignored public asset added');
  assert.equal(deploy(), false, 'ignored public asset cached');
  rmSync(ignored);
  assert.equal(deploy(), true, 'ignored public asset removed');
  assert.equal(deploy(), false, 'clean public cached again');
});

test('deploy.sh with ITHOMIINI_BUILD_CACHE=1: a build is kept only once the tests passed on the same files; one that goes away or is damaged is built; the copies other runs are making stay', { skip: packages }, t => {
  const f = cacheFixture(t);
  const kept = join(f.env.ITHOMIINI_DEPLOY_CACHE, 'web');
  const names = () => (existsSync(kept) ? readdirSync(kept).sort() : []);
  const run = more => f.run([], { DEPLOY_LOCAL: '1', DEPLOY_LOCAL_TESTS: '1', ITHOMIINI_BUILD_CACHE: '1', ...more });
  const passes = more => {
    const done = run(more);
    assert.equal(done.status, 0, done.stderr);
    return done;
  };
  /** `script` before the command `name` (the fixture's stand-in of it, else the system's). */
  const wrap = (name, script) => {
    const path = join(f.dir, 'bin', name);
    let next = `/bin/${name}`;
    if (existsSync(path)) {
      // In a folder of its own: a stand-in goes by its name.
      next = join(f.dir, 'wrapped', name);
      mkdirSync(dirname(next), { recursive: true });
      renameSync(path, next);
    }
    writeFileSync(path, `#!/bin/bash\n${script}\nexec ${next} "$@"\n`);
    chmodSync(path, 0o755);
  };
  assert.equal(run({ DEPLOY_TEST_FAIL: 'server' }).status, 1);
  assert.deepEqual(names(), [], 'a test failed');
  // Changed while the tests ran, in a file git ignores: a deploy, but nothing for later ones.
  const setting = join(f.repo, 'frontend/.env.production.local');
  wrap('npm', `if [ -n "$EDIT_MEANWHILE" ] && [[ "$*" == *"frontend test"* ]]; then until [ -f ${join(f.repo, 'web/index.html')} ]; do sleep 0.05; done; echo VITE_A=1 >${setting}; fi`);
  // Built anew: the edit waits for the build, which took its key before.
  rmSync(join(f.repo, 'web'), { recursive: true });
  assert.match(passes({ EDIT_MEANWHILE: '1' }).stdout, /The built frontend was not kept/);
  assert.deepEqual(names(), [], 'a setting changed meanwhile');
  rmSync(setting);
  // A file git does not know, which a deploy on the server allows.
  put(f.repo, 'frontend/public/draft.txt', 'draft');
  assert.match(passes().stdout, /The built frontend was not kept/);
  assert.deepEqual(names(), []);
  rmSync(join(f.repo, 'frontend/public'), { recursive: true });
  // Kept, beside what other runs are making; the oldest of more than 3 goes.
  const olds = ['a', 'b', 'c'].map(c => c.repeat(64));
  for (const [i, name] of [...olds, 'tmp.active', 'new.active'].entries()) {
    put(kept, `${name}/web/index.html`, 'x');
    const at = new Date(Date.now() - (10 - i) * 60_000);
    utimesSync(join(kept, name), at, at);
  }
  passes();
  const [key] = names().filter(name => /^[0-9a-f]{64}$/.test(name) && !olds.includes(name));
  assert.ok(key);
  assert.deepEqual(names(), [key, olds[1], olds[2], 'tmp.active', 'new.active'].sort());
  assert.ok(!built(passes()));
  // Its sum empty, its web/ gone, or taken away while it is copied: built, never a failed deploy, and kept again.
  writeFileSync(join(kept, key, 'sum'), '');
  assert.ok(built(passes()));
  rmSync(join(kept, key, 'web'), { recursive: true });
  assert.ok(built(passes()));
  wrap('cp', `if [ -n "$GONE" ] && [ "$*" = "-a ${kept}/${key}/web web" ]; then mkdir web; echo half >web/half.html; echo "cp: gone" >&2; exit 1; fi`);
  assert.ok(built(passes({ GONE: '1', DEPLOY_TEST_BUILD: 'again' })));
  assert.deepEqual(readdirSync(join(f.repo, 'web')), ['index.html']);
  assert.equal(readFileSync(join(kept, key, 'web/index.html'), 'utf8'), '<p>again</p>\n');
  assert.ok(!built(passes()));
});

test('the page is made only of what the key of its kept build covers: frontend/, tools/identifier/ and server/vendor/', () => {
  const sources = dir => readdirSync(dir, { withFileTypes: true }).flatMap(e => (e.name === 'node_modules' || e.name === '__tests__' ? [] : e.isDirectory() ? sources(join(dir, e.name)) : [join(dir, e.name)]));
  const frontend = join(ROOT, 'frontend');
  const outside = [];
  for (const file of [join(frontend, 'vite.config.ts'), ...sources(join(frontend, 'src'))]) {
    // Loaded by the tests alone.
    if (!/\.(ts|vue|css|mjs|js)$/.test(file) || file.endsWith('src/test-no-ai.mjs')) continue;
    for (const [, path] of readFileSync(file, 'utf8').matchAll(/['"`]((?:\.\.\/)+[\w@][^'"`\n]*)['"`]/g)) {
      const rel = relative(ROOT, join(dirname(file), path));
      if (!/^(frontend|tools\/identifier|server\/vendor)\//.test(rel) && existsSync(join(ROOT, rel.split('/')[0]))) outside.push(`${relative(ROOT, file)}: ${path}`);
    }
  }
  // vite.config.ts names the folders its dev server and its output use.
  assert.deepEqual(outside.filter(line => !line.endsWith(': ../web')), []);
});
