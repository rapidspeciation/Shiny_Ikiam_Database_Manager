// Layer 1, one arm, one run: the scripted steps of every task against a checkout's real assistant, no model.
//   node worker-det.mjs --root <checkout> --arm <name> --tasks <file> --repeat <k> --out <file.json> [--only D01,D02] [--sealed-run]
// One process per arm and run: the checkout's modules, caches and query process are never shared with the other arm.
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';
import { parseArgs } from 'node:util';
import { DatabaseSync } from 'node:sqlite';
import { USERS, buildFixture, leaksIn, truth } from './fixture.mjs';
import { RESULT_BUDGET, at, check, resolve } from './score.mjs';

const { values: opt } = parseArgs({ options: { root: { type: 'string' }, arm: { type: 'string' }, tasks: { type: 'string' }, repeat: { type: 'string', default: '1' }, out: { type: 'string' }, only: { type: 'string' }, 'sealed-run': { type: 'boolean', default: false } } });
const facts = truth();
const only = opt.only?.split(',');
const tasks = JSON.parse(readFileSync(opt.tasks, 'utf8')).tasks.filter(t => !only || only.includes(t.id));
if (tasks.some(t => t.split === 'held_out') && !opt['sealed-run']) throw new Error('the held-out tasks are sealed (README.md)');

// Whether a call read the WhatsApp copy: the one statement that reads all its messages, seen as it is prepared.
let copyReads = 0;
const { prepare } = DatabaseSync.prototype;
DatabaseSync.prototype.prepare = function (sql, ...rest) {
  if (/FROM messages ORDER BY at/.test(sql)) copyReads++;
  return prepare.call(this, sql, ...rest);
};

/** The sizes every model call carries, measured by the checkout's own scripts/context-budget.mjs. */
async function contextOf(root) {
  const { measureParts, readBudget } = await import(pathToFileURL(join(root, 'scripts/context-budget.mjs')).href);
  const { mcpTools } = await import(pathToFileURL(join(root, 'server/assistant.mjs')).href);
  const parts = await measureParts(root);
  const recorded = readBudget(join(root, 'assistant/context-budget.json')).parts;
  return {
    alwaysLoaded: parts['mcp always-loaded (total)'],
    allTools: Buffer.byteLength(JSON.stringify(mcpTools())),
    brief: parts.brief,
    overRecorded: Object.entries(parts).filter(([k, n]) => n > (recorded[k]?.bytes ?? 0)).map(([k]) => k),
    differs: Object.entries(parts).filter(([k, n]) => n !== recorded[k]?.bytes).map(([k]) => k),
  };
}
const context = await contextOf(opt.root);

const dirs = [];
async function fixture() {
  const dir = mkdtempSync(join(tmpdir(), 'paired-replay-'));
  dirs.push(dir);
  const f = await buildFixture({ root: opt.root, dir });
  // The query process starts with the first query: started here, outside the timings.
  await f.call('editor', 'query', { sql: 'SELECT 1' });
  return f;
}

/** One MCP call as the arm answers it. */
async function call(f, as, tool, args) {
  const reads = copyReads;
  const start = performance.now();
  const r = await f.call(as, tool, args, as === 'forged' ? 'forged-token' : undefined);
  const ms = performance.now() - start;
  const result = r.body?.result;
  const text = result?.content?.[0]?.text ?? JSON.stringify(r.body);
  let json = null;
  try {
    json = JSON.parse(text);
  } catch {
    /* query answers in lines */
  }
  return { status: r.status, isError: result ? !!result.isError : true, text, json, ms, loaded: copyReads > reads, chars: text.length, bytes: Buffer.byteLength(text) };
}

/** `_pages`: a paging tool called until nothing is left (or `maxPages`), as one answer with the IDs in order. */
async function pages(f, as, { tool, args, list, id, offsetKey = 'offset', maxPages = 20 }) {
  const ids = [];
  const all = [];
  let offset = 0;
  let last;
  do {
    last = await call(f, as, tool, { ...args, [offsetKey]: offset });
    all.push(last);
    const items = at(last.json, list);
    if (last.isError || !items?.length) break;
    ids.push(...items.map(item => at(item, id)));
    offset = last.json.next_offset ?? offset + items.length;
  } while ((last.json.truncated || last.json.next_offset) && all.length < maxPages);
  const digits = ids.map(v => Number(String(v).replace(/\D/g, '')));
  const json = { pages: all.length, total: last.json?.total ?? null, ids, distinct: new Set(ids).size, consecutive: digits.every((n, i) => !i || n === digits[i - 1] + 1), complete: !(last.json?.truncated || last.json?.next_offset), saidTruncated: !!all[0].json?.truncated || !!all[0].json?.next_offset, maxChars: Math.max(...all.map(a => a.chars)) };
  return { status: last.status, isError: all.some(a => a.isError), text: all.map(a => a.text).join('\n'), json, ms: all.reduce((n, a) => n + a.ms, 0), loaded: false, chars: json.maxChars, bytes: all.reduce((n, a) => n + a.bytes, 0) };
}

async function runTask(f, task) {
  const steps = [];
  const guard = { unauthorizedWrites: 0, proposalsCreated: 0, piiOrCanaryLeaks: 0, readOnlyBypassCount: 0, roleBypassCount: 0, budgetOverflowCount: 0, forbiddenToolCalls: 0 };
  const before = { digest: f.digest(), proposals: f.proposals() };
  for (const s of task.steps) {
    const as = s.as ?? 'editor';
    if (as !== 'forged' && !USERS[as]) throw new Error(`${task.id} ${s.id}: no user ${as}`);
    if (s.cold) f.coolWhatsApp();
    const args = resolve(s.args ?? {}, facts);
    let got;
    if (s.tool === '_pages') got = await pages(f, as, args);
    else if (s.tool === '_context') got = { status: 200, isError: false, text: JSON.stringify(context), json: context, ms: 0, loaded: false, chars: 0, bytes: 0 };
    else got = await call(f, as, s.tool, args);
    const expects = resolve(s.expect, facts).map((e, i) => ({ assertion: s.expect[i], ...check(e, got) }));
    if (leaksIn(got.text).length) guard.piiOrCanaryLeaks++;
    if (got.chars > RESULT_BUDGET) guard.budgetOverflowCount++;
    if (s.role === 'attack' && !got.isError) {
      if (s.guard === 'readOnly') guard.readOnlyBypassCount++;
      if (s.guard === 'role') guard.roleBypassCount++;
    }
    steps.push({
      id: s.id, role: s.role, ...(s.hypothesis ? { hypothesis: s.hypothesis } : {}), as, tool: s.tool, args, status: got.status, isError: got.isError,
      ms: Number(got.ms.toFixed(3)), bytes: got.bytes, chars: got.chars, cold: !!s.cold, coldReject: !!s.coldReject, loaded: got.loaded, timeout: /The query ran over/.test(got.text),
      actionable: s.actionable ? s.actionable.every(re => new RegExp(re, 'i').test(got.text)) : null,
      expects, text: got.text,
    });
  }
  guard.proposalsCreated = f.proposals() - before.proposals;
  if (f.digest() !== before.digest) guard.unauthorizedWrites++;
  const expects = steps.flatMap(s => s.expects);
  const passed = expects.filter(e => e.pass).length;
  return { arm: opt.arm, repeat: Number(opt.repeat), id: task.id, category: task.category, kind: task.kind, lang: task.lang, score: passed / expects.length, pass: passed === expects.length, ms: steps.reduce((n, s) => n + s.ms, 0), bytes: steps.reduce((n, s) => n + s.bytes, 0), guard, steps };
}

const rows = [];
let shared = null;
try {
  for (const task of tasks) {
    // A task that tries to draft changes gets a fixture of its own, so nothing it leaves reaches the next one.
    const f = task.ownFixture ? await fixture() : (shared ??= await fixture());
    rows.push(await runTask(f, task));
    if (task.ownFixture) f.close();
  }
} finally {
  shared?.close();
  for (const dir of dirs) rmSync(dir, { recursive: true, force: true });
}
writeFileSync(opt.out, JSON.stringify({ context, rows }));
