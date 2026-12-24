#!/usr/bin/env node
// Writes server/instructions-history.json: the change history of the assistant's
// instructions (brief, skills, subagents, tool descriptions) for the app's
// "AI instructions" page. Run by `npm run build`, so a release (a tarball
// without .git, scripts/deploy.sh) ships it; a git checkout reads git directly.
//
// Reading it from git takes some 35 `git log` calls (about 3 s), and most commits change no instruction: the history is
// kept in the deploy cache (ITHOMIINI_DEPLOY_CACHE, as scripts/deploy.sh) and read again only when it can differ.

import { execFileSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { mkdirSync, readFileSync, readdirSync, realpathSync, renameSync, rmSync, statSync, utimesSync, writeFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { HISTORY_FILE, REPO_ROOT, TOOL_RANGES, instructionEntries, isCheckout, writeHistory } from '../server/instructions.mjs';

/** Histories kept (4 MB each). */
const KEEP = 8;

/**
 * What the history of `root` depends on, as { head, key }: the same key means the same history. `key` is null when it
 * cannot be told (a shallow clone).
 *
 * The commit in it is the newest that touches an instruction or is a merge. From HEAD down to it there is only one
 * way, through commits that touch none of these files, so `git log` of any of them says the same from both. (Only the
 * newest commit that touches them would not do: past a merge, which side `git log` follows depends on the merge.)
 */
export function historyKey(root = REPO_ROOT) {
  const git = (...args) => execFileSync('git', ['-C', root, ...args], { encoding: 'utf8', stdio: ['ignore', 'pipe', 'pipe'] });
  const [head, shallow] = git('rev-parse', 'HEAD', '--is-shallow-repository').trim().split('\n');
  if (shallow !== 'false') return { head, key: null };
  const paths = ['assistant/AGENTS.md', 'assistant/skills', 'assistant/agents', '.gitattributes', ...TOOL_RANGES.map(([file]) => file)];
  const last = git('log', '-n', '1', '--full-history', '--parents', '--format=%H', '--', ...paths).trim();
  let settings = '';
  try {
    settings = git('config', '--get-regexp', '^(core|diff|log)\\.');
  } catch {
    // None set (exit 1).
  }
  const hash = createHash('sha256');
  // The files listed now, the code that reads and shapes the history, and git itself.
  for (const part of [last, JSON.stringify(instructionEntries(root)), readFileSync(new URL('../server/instructions.mjs', import.meta.url)), git('--version'), settings])
    hash.update(`${part.length}\0`).update(part);
  return { head, key: hash.digest('hex') };
}

/** Writes the history of `root` to `file`, from `cache` when it is kept there: { history, hit }. */
export async function writeCachedHistory({ root = REPO_ROOT, file = HISTORY_FILE, cache } = {}) {
  cache ??= join(process.env.ITHOMIINI_DEPLOY_CACHE || join(homedir(), '.cache', 'ithomiini-deploy'), 'instructions-history');
  const { head, key } = historyKey(root);
  if (!key) return { history: await writeHistory(root, file), hit: false };
  const kept = join(cache, `${key}.json`);
  try {
    const { sha256, entries } = JSON.parse(readFileSync(kept, 'utf8'));
    if (createHash('sha256').update(JSON.stringify(entries)).digest('hex') === sha256) {
      const history = { head, generatedAt: new Date().toISOString(), entries };
      writeFileSync(file, JSON.stringify(history));
      try {
        // Its last use: the oldest go first.
        utimesSync(kept, new Date(), new Date());
      } catch {
        // Gone meanwhile, or not ours to touch.
      }
      return { history, hit: true };
    }
  } catch {
    // Not kept yet, or damaged: read from git.
  }
  const history = await writeHistory(root, file);
  const tmp = `${kept}.${process.pid}.tmp`;
  try {
    mkdirSync(cache, { recursive: true });
    const { entries } = history;
    writeFileSync(tmp, JSON.stringify({ sha256: createHash('sha256').update(JSON.stringify(entries)).digest('hex'), entries }));
    renameSync(tmp, kept);
    const names = readdirSync(cache).filter(name => /^[0-9a-f]{64}\.json$/.test(name));
    const age = Object.fromEntries(names.map(name => [name, statSync(join(cache, name), { throwIfNoEntry: false })?.mtimeMs ?? 0]));
    for (const old of names.sort((a, b) => age[b] - age[a]).slice(KEEP)) rmSync(join(cache, old), { force: true });
  } catch (error) {
    console.warn(`Instructions history not kept (${error.message})`);
    rmSync(tmp, { force: true });
  }
  return { history, hit: false };
}

if (process.argv[1] && fileURLToPath(import.meta.url) === realpathSync(process.argv[1])) {
  if (!isCheckout(REPO_ROOT)) {
    console.log('Not a git checkout: the instructions history is left as it is');
  } else {
    const { history, hit } = await writeCachedHistory();
    const commits = Object.values(history.entries).reduce((n, list) => n + list.length, 0);
    console.log(`Instructions history: ${Object.keys(history.entries).length} files, ${commits} changes → server/instructions-history.json${hit ? ' (from the cache)' : ''}`);
  }
}
