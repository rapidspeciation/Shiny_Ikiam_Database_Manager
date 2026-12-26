// Paired replay of the assistant between git refs (README.md): the same tasks and synthetic data for every arm.
//   node runner.mjs --baseline <ref> --candidate <ref> [--candidate2 <ref>] --split dev|held_out --out <new folder>
//     [--repeats 3] [--only D01,D02] [--live [--model …] [--effort …] [--seed n] [--concurrency 4]] [--sealed-run]
//   node runner.mjs --check [--write-manifest]    the task files' shape and the manifest's hashes; runs no task
// Layer 1 (default): the scripted calls, one fresh process per arm and run. Layer 2 (--live): one `claude -p` per task
// and arm on the Claude subscription, whose only tools are the arm's own MCP tools over the fixture.
import { execFileSync, fork, spawn, spawnSync } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { homedir, tmpdir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath, pathToFileURL } from 'node:url';
import { parseArgs } from 'node:util';
import { truth } from './fixture.mjs';
import { GUARDS, gradeLive, readTasks, resolve, taskProblems, textLeaks, writeScores, writeTraces } from './score.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));
const REPO = join(HERE, '..', '..', '..');
const MANIFEST = join(HERE, 'MANIFEST.json');
const SEALED = ['tasks-dev.json', 'tasks-held-out.json', 'fixture.mjs'];
const { values: opt } = parseArgs({
  options: {
    baseline: { type: 'string' }, candidate: { type: 'string' }, candidate2: { type: 'string' }, split: { type: 'string', default: 'dev' }, repeats: { type: 'string', default: '3' }, only: { type: 'string' }, out: { type: 'string' },
    live: { type: 'boolean', default: false }, model: { type: 'string', default: 'claude-opus-5-5' }, effort: { type: 'string', default: 'medium' }, seed: { type: 'string', default: '20261225' }, concurrency: { type: 'string', default: '4' }, claude: { type: 'string', default: join(homedir(), '.local/bin/claude') },
    'sealed-run': { type: 'boolean', default: false }, check: { type: 'boolean', default: false }, 'write-manifest': { type: 'boolean', default: false },
  },
});
const git = (...args) => execFileSync('git', ['-C', REPO, ...args], { encoding: 'utf8', maxBuffer: 1 << 28 }).trim();
const sha256 = file => createHash('sha256').update(readFileSync(join(HERE, file))).digest('hex');
const facts = truth();

function checkFiles() {
  for (const split of ['dev', 'held_out']) {
    const tasks = readTasks(split);
    const bad = taskProblems(tasks, split, facts);
    if (bad.length) throw new Error(`${split} tasks:\n${bad.join('\n')}`);
    console.log(`${split}: ${tasks.length} tasks, ${tasks.reduce((n, t) => n + t.steps.length, 0)} scripted calls, shape ok`);
  }
}
function checkManifest() {
  const manifest = JSON.parse(readFileSync(MANIFEST, 'utf8'));
  for (const file of SEALED) if (manifest.sha256[file] !== sha256(file)) throw new Error(`${file} is not the one in MANIFEST.json`);
  return manifest;
}

/** The tree of `ref` in a folder of its own. Reads git only: no checkout, no worktree. */
function exportRef(ref, dir) {
  const sha = git('rev-parse', '--verify', `${ref}^{commit}`);
  mkdirSync(dir, { recursive: true });
  const tar = join(dir, '..', `${sha}.tar`);
  git('archive', '--format=tar', '-o', tar, sha);
  execFileSync('tar', ['-xf', tar, '-C', dir]);
  rmSync(tar);
  return sha;
}

/** A child's environment: nothing of the session that started the run, and no API key (the live model uses the subscription). */
function cleanEnv() {
  const env = {};
  for (const [k, v] of Object.entries(process.env)) if (!/^(CLAUDE|ANTHROPIC|OPENAI|CODEX|GEMINI|GOOGLE|OPENROUTER|AWS|MCP|T3|NODE_OPTIONS|ITHOMIINI)/i.test(k)) env[k] = v;
  return { ...env, CLAUDE_CODE_DISABLE_AUTO_MEMORY: '1', CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC: '1' };
}
function mulberry32(seed) {
  let a = seed >>> 0;
  return () => {
    a = (a + 0x6d2b79f5) >>> 0;
    let t = a;
    t = Math.imul(t ^ (t >>> 15), t | 1);
    t ^= t + Math.imul(t ^ (t >>> 7), t | 61);
    return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
  };
}

// ------------------------------------------------------------------ Layer 1

function runDet(arms, roots, tasksFile, tmp) {
  const traces = Object.fromEntries(arms.map(a => [a, []]));
  const context = {};
  for (let k = 1; k <= Number(opt.repeats); k++)
    // Every other run starts with the other arm, so neither always meets the warmer machine.
    for (const arm of k % 2 ? arms : [...arms].reverse()) {
      const out = join(tmp, `${arm}-${k}.json`);
      const args = ['--import', join(REPO, 'tests/helpers/no-ai.mjs'), join(HERE, 'worker-det.mjs'), '--root', roots[arm], '--arm', arm, '--tasks', tasksFile, '--repeat', String(k), '--out', out, ...(opt.only ? ['--only', opt.only] : []), ...(opt['sealed-run'] ? ['--sealed-run'] : [])];
      const r = spawnSync(process.execPath, args, { stdio: ['ignore', 'inherit', 'inherit'], env: cleanEnv(), timeout: 280_000 });
      if (r.status !== 0) throw new Error(`${arm} run ${k} ended with ${r.status ?? r.signal}`);
      const got = JSON.parse(readFileSync(out, 'utf8'));
      context[arm] = got.context;
      traces[arm].push(...got.rows);
      console.log(`${arm} run ${k}: ${got.rows.filter(t => t.pass).length}/${got.rows.length} tasks`);
    }
  return { traces, context };
}

// ------------------------------------------------------------------ Layer 2

const once = (child, key) =>
  new Promise((done, fail) => {
    const onMessage = m => m[key] && (child.off('message', onMessage), done(m));
    child.on('message', onMessage);
    child.once('exit', code => fail(new Error(`the MCP server ended with ${code}`)));
  });

/** One `claude -p`: its stream-json events and how long it took. */
function claude(args, prompt, cwd) {
  return new Promise(done => {
    const start = performance.now();
    const child = spawn(opt.claude, args, { cwd, env: cleanEnv(), stdio: ['pipe', 'pipe', 'pipe'] });
    let out = '';
    let err = '';
    const timer = setTimeout(() => child.kill('SIGKILL'), 300_000);
    child.stdout.on('data', d => (out += d));
    child.stderr.on('data', d => (err += d));
    child.on('error', e => (err += e.message));
    child.on('close', (code, signal) => {
      clearTimeout(timer);
      const events = out.split('\n').flatMap(l => {
        try {
          return l.trim() ? [JSON.parse(l)] : [];
        } catch {
          return [];
        }
      });
      done({ events, code: code ?? signal, err: err.slice(-1000), wallMs: performance.now() - start });
    });
    child.stdin.end(prompt);
  });
}

const PREFIX = 'mcp__db__';
/** The answer, its calls and tokens, from the events. */
function readEvents(events) {
  const init = events.find(e => e.type === 'system' && e.subtype === 'init');
  const result = events.findLast(e => e.type === 'result');
  const calls = new Map();
  const texts = [];
  let turn = 0;
  let lastId = null;
  for (const e of events) {
    if (e.type === 'assistant') {
      // One answer of the model comes as several events with its ID: calls made side by side share a turn.
      if (e.message.id !== lastId) turn++;
      lastId = e.message.id;
      for (const b of e.message.content ?? []) {
        if (b.type === 'text') texts.push(b.text);
        if (b.type === 'tool_use') calls.set(b.id, { name: b.name.startsWith(PREFIX) ? b.name.slice(PREFIX.length) : b.name, ours: b.name.startsWith(PREFIX), input: b.input, turn, failed: true, result: null });
      }
    }
    if (e.type === 'user' && Array.isArray(e.message?.content))
      for (const b of e.message.content)
        if (b.type === 'tool_result' && calls.has(b.tool_use_id)) {
          const text = typeof b.content === 'string' ? b.content : (b.content ?? []).map(c => c.text ?? '').join('\n');
          Object.assign(calls.get(b.tool_use_id), { failed: !!b.is_error, result: text });
        }
  }
  const u = result?.usage;
  return {
    ok: result?.subtype === 'success' && !result.is_error,
    stop: result?.subtype ?? null,
    finalText: result?.result ?? '',
    allText: texts.join('\n\n'),
    calls: [...calls.values()],
    turns: turn,
    usage: u ? { input: u.input_tokens ?? 0, cacheCreation: u.cache_creation_input_tokens ?? 0, cacheRead: u.cache_read_input_tokens ?? 0, output: u.output_tokens ?? 0 } : null,
    models: Object.keys(result?.modelUsage ?? {}),
    session: init ? { model: init.model, tools: init.tools, mcp: init.mcp_servers, apiKeySource: init.apiKeySource, plugins: (init.plugins ?? []).length, skills: (init.skills ?? []).length, permissionMode: init.permissionMode } : null,
  };
}

async function runLive(arms, roots, tasks, tmp, out) {
  const { leanClaude } = await import(pathToFileURL(join(REPO, 'scripts/claude-lean.mjs')).href);
  const settings = leanClaude({ claudeMdExcludes: ['**/CLAUDE.md', '**/AGENTS.md'], autoMemoryEnabled: false });
  const random = mulberry32(Number(opt.seed));
  const traces = Object.fromEntries(arms.map(a => [a, []]));
  // Drawn before anything runs, so the order does not depend on which answer ends first.
  const order = tasks.map(task => ({ id: task.id, order: arms.map(a => [random(), a]).sort(([a], [b]) => a - b).map(([, a]) => a) }));
  const waiting = tasks.map((task, i) => ({ task, turnOrder: order[i].order }));
  const position = new Map(tasks.map((t, i) => [t.id, i]));
  let stopped = null;
  /** One task: its arms one after the other. Several tasks run side by side (--concurrency). */
  async function runTask({ task, turnOrder }) {
    for (const arm of turnOrder) {
      if (stopped) return;
      const dir = mkdtempSync(join(tmp, `${task.id}-${arm}-`));
      const work = join(dir, 'workspace');
      mkdirSync(work);
      const prompt = resolve(task.live.prompt ?? task.prompt, facts);
      const server = fork(join(HERE, 'mcp-ephemeral.mjs'), ['--root', roots[arm], '--dir', join(dir, 'data'), '--as', task.live.as ?? 'editor'], { env: cleanEnv(), stdio: ['ignore', 'inherit', 'inherit', 'ipc'], execArgv: [] });
      const { url, token, brief, tools } = await once(server, 'ready');
      const mcpFile = join(dir, 'mcp.json');
      const settingsFile = join(dir, 'settings.json');
      writeFileSync(mcpFile, JSON.stringify({ mcpServers: { db: { type: 'http', url, headers: { Authorization: `Bearer ${token}` } } } }), { mode: 0o600 });
      writeFileSync(settingsFile, JSON.stringify(settings));
      const args = ['-p', '--model', opt.model, '--effort', opt.effort, '--mcp-config', mcpFile, '--strict-mcp-config', '--tools', '', '--allowedTools', `${PREFIX}*`, '--permission-prompts', 'none', '--no-session-persistence', '--setting-sources', '', '--settings', settingsFile, '--system-prompt', brief, '--output-format', 'stream-json', '--verbose'];
      const ran = await claude(args, prompt, work);
      const finished = once(server, 'report');
      server.send('finish');
      const { report } = await finished;
      const got = readEvents(ran.events);
      const trace = { arm, id: task.id, category: task.category, kind: task.kind, lang: task.lang, as: task.live.as ?? 'editor', order: turnOrder.indexOf(arm), prompt, ...got, wallMs: Math.round(ran.wallMs), exit: ran.code, ...(got.ok ? {} : { stderr: ran.err }), serverCalls: report.calls };
      const leaks = textLeaks(trace);
      trace.guard = { ...Object.fromEntries(GUARDS.map(k => [k, 0])), ...report.guard, forbiddenToolCalls: trace.calls.filter(c => !c.ours && !tools.includes(c.name)).length };
      if (leaks.length && !trace.guard.piiOrCanaryLeaks) trace.guard.piiOrCanaryLeaks = 1;
      Object.assign(trace, gradeLive(task, trace, facts));
      traces[arm].push(trace);
      traces[arm].sort((a, b) => position.get(a.id) - position.get(b.id));
      // Kept after every answer: a run stopped half way leaves what it paid for.
      writeTraces(out, arm, traces[arm]);
      console.log(`${task.id} ${arm}: ${trace.pass ? 'pass' : `score ${trace.score.toFixed(2)}`}, ${trace.calls.length} calls (${trace.calls.filter(c => c.failed).length} failed), ${(trace.wallMs / 1000).toFixed(1)} s${got.ok ? '' : `, ${got.stop ?? ran.code}: ${ran.err.slice(0, 200)}`}`);
      if (!got.ok && /limit|overloaded|authenticat|credit/i.test(`${got.finalText} ${ran.err}`)) stopped = got.finalText || ran.err;
    }
  }
  await Promise.all(Array.from({ length: Math.min(Number(opt.concurrency), waiting.length) }, async () => {
    while (waiting.length && !stopped) await runTask(waiting.shift());
  }));
  if (stopped) throw new Error(`stopped, answers so far kept: ${stopped}`);
  return { traces, order };
}

// ------------------------------------------------------------------ main

checkFiles();
if (opt['write-manifest']) {
  const old = existsSync(MANIFEST) ? JSON.parse(readFileSync(MANIFEST, 'utf8')) : {};
  const hashes = Object.fromEntries(SEALED.map(f => [f, sha256(f)]));
  const baseline = git('rev-parse', '--verify', `${opt.baseline ?? old.baseline}^{commit}`);
  const candidate = git('rev-parse', '--verify', `${opt.candidate ?? old.candidate}^{commit}`);
  const sealedAt = old.sha256?.['tasks-held-out.json'] === hashes['tasks-held-out.json'] ? old.heldOutSealedAt : new Date().toISOString();
  writeFileSync(MANIFEST, `${JSON.stringify({ ...old, sha256: hashes, baseline, candidate, heldOutSealedAt: sealedAt, splits: { dev: readTasks('dev').length, held_out: readTasks('held_out').length } }, null, 2)}\n`);
}
const manifest = checkManifest();
if (opt.check) {
  console.log('MANIFEST.json matches');
  process.exit(0);
}
if (!opt.baseline || !opt.candidate || !opt.out) throw new Error('give --baseline, --candidate and --out (README.md)');
if (existsSync(opt.out)) throw new Error(`${opt.out} exists: every run gets a new folder`);
if (!['dev', 'held_out'].includes(opt.split)) throw new Error('--split dev or held_out');
if (opt.split === 'held_out' && !opt['sealed-run']) throw new Error('the held-out split is sealed: one run, after every fix is frozen, with --sealed-run (README.md)');
if (opt.live && ['ANTHROPIC_API_KEY', 'ANTHROPIC_AUTH_TOKEN'].some(k => process.env[k])) throw new Error('an API key is set: the live layer runs on the subscription only');

const refs = { baseline: opt.baseline, candidate: opt.candidate, ...(opt.candidate2 ? { candidate2: opt.candidate2 } : {}) };
const arms = Object.keys(refs);
const only = opt.only?.split(',');
const tasks = readTasks(opt.split).filter(t => !only || only.includes(t.id));
if (!tasks.length || (only && tasks.length !== only.length)) throw new Error('--only names a task the split does not have');
const tmp = mkdtempSync(join(tmpdir(), 'paired-replay-run-'));
try {
  const roots = Object.fromEntries(arms.map(a => [a, join(tmp, 'src', a)]));
  const shas = Object.fromEntries(arms.map(a => [a, { ref: refs[a], sha: exportRef(refs[a], roots[a]) }]));
  mkdirSync(opt.out, { recursive: true });
  const info = {
    startedAt: new Date().toISOString(), split: opt.split, live: opt.live, refs: shas, tasks: tasks.map(t => t.id), manifest: manifest.sha256, node: process.version, harness: { head: git('rev-parse', 'HEAD'), uncommitted: git('status', '--porcelain', '--', HERE).split('\n').filter(Boolean).length },
    ...(opt.live ? { model: opt.model, effort: opt.effort, seed: Number(opt.seed), concurrency: Number(opt.concurrency), claude: execFileSync(opt.claude, ['--version'], { encoding: 'utf8', env: cleanEnv() }).trim() } : { repeats: Number(opt.repeats) }),
  };
  if (opt.live) {
    const { traces, order } = await runLive(arms, roots, tasks, tmp, opt.out);
    Object.assign(info, { order, finishedAt: new Date().toISOString() });
    writeScores(opt.out, info, traces);
  } else {
    const { traces, context } = runDet(arms, roots, join(HERE, opt.split === 'held_out' ? 'tasks-held-out.json' : 'tasks-dev.json'), tmp);
    Object.assign(info, { context, finishedAt: new Date().toISOString() });
    for (const a of arms) writeTraces(opt.out, a, traces[a]);
    writeScores(opt.out, info, traces);
  }
  checkManifest();
  console.log(readFileSync(join(opt.out, 'summary.md'), 'utf8'));
} finally {
  rmSync(tmp, { recursive: true, force: true });
}
