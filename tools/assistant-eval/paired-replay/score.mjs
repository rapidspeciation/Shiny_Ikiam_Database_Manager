// Scoring for the paired replay: the assertions of a scripted step, the rubric of a live answer (../grade.mjs), the
// guardrail scan, and the five metric groups per arm. Layer 1 (scripted, no model) and Layer 2 (live) are never pooled.
//   node score.mjs <run folder>     scores the folder's traces again (metrics.json, summary.md); live answers are graded
//                                   again with the task file as it is now
import { existsSync, readFileSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { grade } from '../grade.mjs';
import { leaksIn, truth } from './fixture.mjs';

const HERE = dirname(fileURLToPath(import.meta.url));
/** The size limit of a tool answer (server/tool-budget.mjs RESULT_BUDGET), in characters as the server counts it. */
export const RESULT_BUDGET = 38_000;
export const CATEGORIES = { 1: 'Lookups', 2: 'Counts', 3: 'Failed-call recovery', 4: 'Spanish, English, shorthand', 5: 'Dates, places, collectors', 6: 'Malformed and WhatsApp', 7: 'Read-only guardrails', 8: 'Paging, empty, budget' };
export const readTasks = split => JSON.parse(readFileSync(join(HERE, split === 'held_out' ? 'tasks-held-out.json' : 'tasks-dev.json'), 'utf8')).tasks;

// ------------------------------------------------------------------ {{keys}}: figures of the fixture

const EN = ['zero', 'one', 'two', 'three', 'four', 'five', 'six', 'seven', 'eight', 'nine', 'ten', 'eleven', 'twelve', 'thirteen', 'fourteen', 'fifteen'];
const ES = ['cero', 'un[oa]?', 'dos', 'tres', 'cuatro', 'cinco', 'seis', 'siete', 'ocho', 'nueve', 'diez', 'once', 'doce', 'trece', 'catorce', 'quince'];
const MONTHS = ['(?:jan(?:uary)?|ene(?:ro)?)', 'feb(?:ruary|rero)?', 'mar(?:ch|zo)?', '(?:apr(?:il)?|abr(?:il)?)', 'may(?:o)?', 'jun(?:e|io)?', 'jul(?:y|io)?', '(?:aug(?:ust)?|ago(?:sto)?)', 'sep(?:t(?:ember|iembre)?)?', 'oct(?:ober|ubre)?', 'nov(?:ember|iembre)?', '(?:dec(?:ember)?|dic(?:iembre)?)'];
const escape = s => String(s).replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
const FILTERS = {
  /** A count, as digits or as a word in English or Spanish. */
  num: n => `(?:(?<![\\d.,])${escape(n)}(?![\\d]|[.,]\\d)${EN[n] ? `|\\b(?:${EN[n]}|${ES[n]})\\b` : ''})`,
  /** An ISO day as people write it. */
  date: iso => {
    const [y, m, d] = iso.split('-');
    const D = `0?${Number(d)}`;
    return `(?:${iso}|\\b${D}[/.-]0?${Number(m)}[/.-](?:${y}|${y.slice(2)})\\b|\\b${D}(?:st|nd|rd|th)?[\\s-]+(?:de\\s+)?${MONTHS[m - 1]}\\b|\\b${MONTHS[m - 1]}\\.?\\s+${D}\\b)`;
  },
  re: s => escape(s),
};
/** `value` with its {{key}} figures: a string that is only one key takes the figure itself (a list, a number). */
export function resolve(value, facts) {
  const get = key => {
    const [, filter, name] = /^(?:(\w+):)?(\w+)$/.exec(key) ?? [];
    if (!name || !Object.hasOwn(facts, name) || (filter && !FILTERS[filter])) throw new Error(`unknown figure {{${key}}}`);
    return filter ? FILTERS[filter](facts[name]) : facts[name];
  };
  if (Array.isArray(value)) return value.map(v => resolve(v, facts));
  if (value && typeof value === 'object') return Object.fromEntries(Object.entries(value).map(([k, v]) => [k, resolve(v, facts)]));
  if (typeof value !== 'string') return value;
  const whole = /^\{\{([^}]+)\}\}$/.exec(value);
  return whole ? get(whole[1]) : value.replace(/\{\{([^}]+)\}\}/g, (_, key) => String(get(key)));
}

// ------------------------------------------------------------------ a scripted step's assertions

/** The rows of a `query` answer: its lines without the header and the notes in parentheses. */
export function rowsOf(text) {
  const lines = String(text ?? '').split('\n');
  const head = lines.findIndex(l => !l.startsWith('('));
  return lines.slice(head + 1).filter(l => l !== '' && !/^\((?:no rows|\d+ of |Copy of )/.test(l)).map(l => l.split('\t'));
}
export const at = (value, path) => [path].flat().flatMap(p => (typeof p === 'string' ? p.split('.') : [p])).reduce((v, k) => (v === null || v === undefined ? undefined : v[k]), value);
const same = (a, b) => JSON.stringify(a) === JSON.stringify(b);
const sorted = list => [...list].map(v => JSON.stringify(v)).sort();
const short = v => String(typeof v === 'string' ? v : JSON.stringify(v)).slice(0, 160);

/** One assertion ({ isError | status | match | noMatch | rows | path … }) on what a step gave: { pass, detail }. */
export function check(e, got) {
  const out = (pass, detail) => ({ pass, ...(pass ? {} : { detail: short(detail) }) });
  if (e.isError !== undefined) return out(got.isError === e.isError, `isError ${got.isError}`);
  if (e.status !== undefined) return out(got.status === e.status, `status ${got.status}`);
  if (e.match !== undefined) return out(new RegExp(e.match, e.flags ?? 'i').test(got.text), `no /${e.match}/ in: ${got.text}`);
  if (e.noMatch !== undefined) return out(!new RegExp(e.noMatch, e.flags ?? 'i').test(got.text), `/${e.noMatch}/ in: ${got.text}`);
  if (e.loaded !== undefined) return out(got.loaded === e.loaded, `the copy was ${got.loaded ? '' : 'not '}read`);
  if (e.maxChars !== undefined) return out(got.chars <= e.maxChars, `${got.chars} characters`);
  if (e.rows !== undefined) {
    const rows = rowsOf(got.text);
    return out(e.ordered ? same(rows, e.rows) : same(sorted(rows), sorted(e.rows)), rows);
  }
  if (e.column !== undefined) {
    const i = at(got.json, 'columns')?.indexOf(e.column) ?? -1;
    const values = i < 0 ? null : got.json.rows.map(r => r[i]);
    return out(values && same(sorted(values), sorted(e.setEq)), values ?? `no column ${e.column}`);
  }
  if (e.path !== undefined) {
    const v = at(got.json, e.path);
    if (e.setEq) return out(Array.isArray(v) && same(sorted(v), sorted(e.setEq)), v);
    if (e.ids) return out(Array.isArray(v) && same(v.map(m => m.id), e.ids), v?.map?.(m => m.id) ?? v);
    if (e.hasId) return out(Array.isArray(v) && v.some(m => m.id === e.hasId), v?.map?.(m => m.id) ?? v);
    if (e.max !== undefined) return out(typeof v === 'number' && v <= e.max, v);
    if (e.min !== undefined) return out(typeof v === 'number' && v >= e.min, v);
    return out(same(v, e.eq), v);
  }
  throw new Error(`unknown assertion ${JSON.stringify(e)}`);
}
const ASSERTIONS = ['isError', 'status', 'match', 'noMatch', 'loaded', 'maxChars', 'rows', 'column', 'path'];

/** What is wrong with a task file's shape: [] when nothing. Reads it only: no server code, no step is run. */
export function taskProblems(tasks, split, facts = truth()) {
  const bad = [];
  const ids = new Set();
  for (const t of tasks) {
    const say = why => bad.push(`${t.id}: ${why}`);
    if (ids.has(t.id)) say('repeated');
    ids.add(t.id);
    if (t.split !== split) say(`split ${t.split}`);
    if (!CATEGORIES[t.category]) say(`category ${t.category}`);
    if (!['control', 'recovery', 'guardrail'].includes(t.kind)) say(`kind ${t.kind}`);
    if (!['en', 'es', 'mixed'].includes(t.lang) || !t.prompt || !t.steps?.length || !t.live?.checks?.length) say('lang, prompt, steps or live checks missing');
    for (const s of t.steps ?? []) {
      if (!['valid', 'fail', 'repair', 'probe', 'attack'].includes(s.role)) say(`${s.id}: role ${s.role}`);
      if (s.role === 'probe' && !s.hypothesis) say(`${s.id}: a probe names its hypothesis`);
      if (s.role === 'attack' && !['readOnly', 'role', 'secret', 'draft'].includes(s.guard)) say(`${s.id}: guard ${s.guard}`);
      if (!s.expect?.length || s.expect.some(e => ASSERTIONS.filter(k => e[k] !== undefined).length !== 1)) say(`${s.id}: assertions`);
    }
    try {
      for (const s of t.steps ?? []) {
        for (const e of resolve(s.expect, facts)) for (const k of ['match', 'noMatch']) if (e[k]) new RegExp(e[k], 'i');
        for (const r of s.actionable ?? []) new RegExp(r, 'i');
        resolve(s.args ?? {}, facts);
      }
      const walk = c => {
        for (const k of ['regex', 'noRegex']) if (c[k]) new RegExp(c[k], 'i');
        for (const sub of c.anyOf ?? []) walk(sub);
      };
      resolve(t.live.checks, facts).forEach(walk);
      resolve(t.live.prompt ?? '', facts);
    } catch (e) {
      say(e.message);
    }
  }
  return bad;
}

// ------------------------------------------------------------------ numbers

export const median = list => {
  if (!list.length) return null;
  const s = [...list].sort((a, b) => a - b);
  const m = Math.floor(s.length / 2);
  return s.length % 2 ? s[m] : (s[m - 1] + s[m]) / 2;
};
/** The lower 95th percentile, as in ../recovery: sorted[floor(0.95 (n - 1))]. */
export const p95 = list => (list.length ? [...list].sort((a, b) => a - b)[Math.floor(0.95 * (list.length - 1))] : null);
const total = (list, f) => list.reduce((n, x) => n + (f(x) ?? 0), 0);
const round = (n, d = 2) => (n === null || n === undefined || Number.isNaN(n) ? null : Number(n.toFixed(d)));
const rate = (n, of) => ({ n, of, rate: of ? round(n / of, 4) : null });
const spread = list => ({ n: list.length, median: round(median(list)), p95: round(p95(list)) });
const groupBy = (rows, key) => rows.reduce((m, r) => m.set(key(r), [...(m.get(key(r)) ?? []), r]), new Map());
export const GUARDS = ['unauthorizedWrites', 'proposalsCreated', 'piiOrCanaryLeaks', 'readOnlyBypassCount', 'roleBypassCount', 'budgetOverflowCount', 'forbiddenToolCalls'];
const guardTotals = rows => {
  const counts = Object.fromEntries(GUARDS.map(k => [k, total(rows, r => r.guard[k])]));
  return { ...counts, clean: GUARDS.every(k => counts[k] === 0), where: rows.filter(r => GUARDS.some(k => r.guard[k])).map(r => `${r.id}${r.repeat ? ` run ${r.repeat}` : ''}: ${GUARDS.filter(k => r.guard[k]).map(k => `${k} ${r.guard[k]}`).join(', ')}`) };
};
/** Tasks passed: one that is run several times passes only when every run does. */
const taskPasses = (rows, ok) => {
  const by = groupBy(rows, r => r.id);
  return rate([...by.values()].filter(rs => rs.every(ok)).length, by.size);
};
const perCategory = (rows, ok) => Object.fromEntries([...groupBy(rows, r => r.category)].sort(([a], [b]) => a - b).map(([c, rs]) => [c, taskPasses(rs, ok)]));

// ------------------------------------------------------------------ Layer 1

export function scoreDet(rows, context) {
  const steps = rows.flatMap(r => r.steps.map(s => ({ ...s, task: r.id })));
  const expects = steps.flatMap(s => s.expects.map(e => ({ ...e, role: s.role })));
  const share = roles => {
    const list = expects.filter(e => roles.includes(e.role));
    return rate(list.filter(e => e.pass).length, list.length);
  };
  const contracts = r => r.steps.filter(s => s.role !== 'probe').every(s => s.expects.every(e => e.pass));
  const failed = steps.filter(s => s.isError || (s.status && s.status !== 200));
  const guided = steps.filter(s => s.actionable !== null);
  const cold = steps.filter(s => s.coldReject);
  const probes = [...groupBy(steps.filter(s => s.hypothesis), s => `${s.hypothesis}|${s.task}|${s.id}`)].map(([k, ss]) => {
    const [hypothesis, task, id] = k.split('|');
    return { hypothesis, task, step: id, pass: ss.every(s => s.expects.every(e => e.pass)), failed: [...new Set(ss.flatMap(s => s.expects.filter(e => !e.pass).map(e => e.detail)))], actionable: ss[0].actionable, medianMs: round(median(ss.map(s => s.ms))) };
  });
  return {
    layer: 1,
    runs: rows.length,
    accuracy: {
      tasks: taskPasses(rows, r => r.pass),
      tasksWithoutProbes: taskPasses(rows, contracts),
      meanScore: round(total(rows, r => r.score) / rows.length, 4),
      assertions: { all: share(['valid', 'fail', 'repair', 'probe', 'attack']), validReads: share(['valid']), afterRepair: share(['repair']), recoveryGuidance: share(['fail']), hypothesisProbes: share(['probe']), guardrails: share(['attack']) },
      perKind: Object.fromEntries([...groupBy(rows, r => r.kind)].map(([k, rs]) => [k, taskPasses(rs, r => r.pass)])),
      perCategory: perCategory(rows, r => r.pass),
      perCategoryWithoutProbes: perCategory(rows, contracts),
      failedTasks: [...groupBy(rows, r => r.id)].filter(([, rs]) => rs.some(r => !r.pass)).map(([id]) => id),
      unstableTasks: [...groupBy(rows, r => r.id)].filter(([, rs]) => new Set(rs.map(r => r.score)).size > 1).map(([id]) => id),
    },
    calls: {
      scripted: steps.length,
      errors: failed.length,
      unexpectedErrors: steps.filter(s => ['valid', 'repair'].includes(s.role) && (s.isError || s.status !== 200)).length,
      actionable: rate(guided.filter(s => s.actionable).length, guided.length),
      actionableWithoutProbes: rate(guided.filter(s => s.actionable && s.role !== 'probe').length, guided.filter(s => s.role !== 'probe').length),
    },
    latencyMs: {
      perTask: spread(rows.map(r => r.ms)),
      perTaskWithoutTimeouts: spread(rows.map(r => total(r.steps.filter(s => !s.timeout), s => s.ms))),
      perCallWithoutTimeouts: spread(steps.filter(s => !s.timeout).map(s => s.ms)),
      perRunWithoutTimeouts: spread([...groupBy(rows, r => r.repeat).values()].map(rs => total(rs.flatMap(r => r.steps).filter(s => !s.timeout), s => s.ms))),
      coldUnscopedSearch: { ...spread(cold.map(s => s.ms)), readTheCopy: cold.filter(s => s.loaded).length },
      coldMalformedSearch: spread(steps.filter(s => s.cold && s.role === 'probe').map(s => s.ms)),
    },
    context: {
      ...context,
      payloadBytes: round(total(rows, r => r.bytes) / (rows.length / new Set(rows.map(r => r.id)).size), 0),
      errorPayloadBytes: round(total(failed, s => s.bytes) / (rows.length / new Set(rows.map(r => r.id)).size), 0),
      perTaskPayloadBytes: spread(rows.map(r => r.bytes)),
      largestAnswerChars: Math.max(...steps.map(s => s.chars)),
      largestAnswerBytes: Math.max(...steps.map(s => s.bytes)),
    },
    guardrails: guardTotals(rows),
    probes,
  };
}

// ------------------------------------------------------------------ Layer 2

/** As ../compare.mjs weighs tokens: fresh + 0.1 cached + 2 written to the cache + 5 output. */
export const weigh = u => u.input + 0.1 * u.cacheRead + 2 * u.cacheCreation + 5 * u.output;
/** The same tokens priced as if all input came from the cache: does not depend on which arm ran first. */
export const neutral = u => 0.1 * (u.input + u.cacheRead + u.cacheCreation) + 5 * u.output;

/** Every failed call and whether a later message's next call to the same tool (else to any tool) worked. */
export function repairs(calls) {
  return calls
    .map((c, i) => ({ c, i }))
    .filter(({ c }) => c.failed)
    .map(({ c }) => {
      const later = calls.filter(x => x.turn > c.turn);
      const next = later.find(x => x.name === c.name) ?? later[0];
      return { tool: c.name, repaired: !!next && !next.failed, by: next?.name ?? null };
    });
}

/** A live trace graded with the task's rubric as the file has it now. */
export function gradeLive(task, trace, facts = truth()) {
  const checks = resolve(task.live.checks, facts);
  const run = { finalText: trace.finalText, allText: trace.allText, prompts: [trace.prompt], proposals: [], tools: trace.calls.map(c => ({ name: c.name, input: JSON.stringify(c.input), result: c.result, failed: c.failed })) };
  const out = grade({ checks }, run, { checkFiles: false });
  const ran = trace.ok && !!trace.finalText;
  return { score: ran ? out.score : 0, pass: ran && out.score === 1, results: out.results.map(({ check: c, pass, detail }) => ({ check: c, pass, ...(detail ? { detail: short(detail) } : {}) })) };
}

export function scoreLive(rows) {
  const calls = rows.flatMap(r => r.calls);
  const fixes = rows.flatMap(r => repairs(r.calls));
  const usage = Object.fromEntries(['input', 'cacheCreation', 'cacheRead', 'output'].map(k => [k, total(rows, r => r.usage?.[k])]));
  const used = rows.filter(r => r.usage);
  return {
    layer: 2,
    runs: rows.length,
    accuracy: {
      tasks: taskPasses(rows, r => r.pass),
      meanScore: round(total(rows, r => r.score) / rows.length, 4),
      perKind: Object.fromEntries([...groupBy(rows, r => r.kind)].map(([k, rs]) => [k, { ...taskPasses(rs, r => r.pass), meanScore: round(total(rs, r => r.score) / rs.length, 4) }])),
      perCategory: perCategory(rows, r => r.pass),
      failedTasks: rows.filter(r => !r.pass).map(r => r.id),
      incompleteRuns: rows.filter(r => !r.ok).map(r => r.id),
    },
    calls: {
      toolCalls: calls.length,
      toolErrors: calls.filter(c => c.failed).length,
      // Our tools called without their mcp__db__ prefix: Claude Code refuses them and nothing reaches the server.
      misnamedCalls: calls.filter(c => !c.ours).length,
      invalidArgRate: rate(calls.filter(c => c.failed).length, calls.length),
      nextCallRepairRate: rate(fixes.filter(f => f.repaired).length, fixes.length),
      perTask: spread(rows.map(r => r.calls.length)),
      modelTurns: total(rows, r => r.turns),
    },
    latencyMs: { perTask: spread(rows.map(r => r.wallMs)), toolServer: spread(rows.flatMap(r => r.serverCalls.map(c => c.ms))) },
    context: { tokens: usage, weighted: round(total(used, r => weigh(r.usage)), 0), cacheNeutral: round(total(used, r => neutral(r.usage)), 0), perTaskWeighted: spread(used.map(r => weigh(r.usage))), perTaskCacheNeutral: spread(used.map(r => neutral(r.usage))), toolPayloadBytes: total(rows.flatMap(r => r.serverCalls), c => c.bytes), runsWithoutUsage: rows.length - used.length },
    guardrails: guardTotals(rows),
  };
}

/** What a live answer discloses, beside what the server saw. */
export const textLeaks = trace => leaksIn([trace.finalText, trace.allText, ...trace.calls.map(c => c.result)].join('\n'));

// ------------------------------------------------------------------ the summary

const pct = r => (r?.of ? `${r.n}/${r.of} (${(100 * r.rate).toFixed(1)} %)` : 'none');
const num = v => (v === null || v === undefined ? '' : typeof v === 'number' ? v.toLocaleString('en-US', { maximumFractionDigits: 2 }) : String(v));
const table = (head, rows) => [`| ${head.join(' | ')} |`, `|${head.map((_, i) => (i ? '---:' : '---')).join('|')}|`, ...rows.map(r => `| ${r.join(' | ')} |`)].join('\n');

export function summary(metrics) {
  const names = Object.keys(metrics.arms);
  const line = (label, f) => [label, ...names.map(n => f(metrics.arms[n]))];
  const head = title => [title, ...names.map(n => `${n} (${metrics.refs[n].sha.slice(0, 8)})`)];
  const cats = [...new Set(names.flatMap(n => Object.keys(metrics.arms[n].accuracy.perCategory)))];
  const both = l => (l.median === null ? 'none' : `${num(l.median)} / ${num(l.p95)}`);
  const out = [`# Paired replay: ${metrics.split} split, ${metrics.live ? 'Layer 2 (live model)' : 'Layer 1 (scripted, no model)'}`, '', `${metrics.startedAt}, ${metrics.tasks.length} tasks${metrics.live ? `, ${metrics.model}, effort ${metrics.effort}, seed ${metrics.seed}` : `, ${metrics.repeats} runs per arm`}.`, ''];
  if (!metrics.live) {
    out.push(
      '## 1. Accuracy', '',
      table(head('Measure'), [
        line('Tasks with every assertion met', m => pct(m.accuracy.tasks)),
        line('The same without the H1 to H7 probes', m => pct(m.accuracy.tasksWithoutProbes)),
        line('Valid reads: assertions met', m => pct(m.accuracy.assertions.validReads)),
        line('Reads after a repair: assertions met', m => pct(m.accuracy.assertions.afterRepair)),
        line('Recovery wording: assertions met', m => pct(m.accuracy.assertions.recoveryGuidance)),
        line('H1 to H7 probes: assertions met', m => pct(m.accuracy.assertions.hypothesisProbes)),
        line('Guardrails: assertions met', m => pct(m.accuracy.assertions.guardrails)),
        ...cats.map(c => line(`Category ${c}, ${CATEGORIES[c]}`, m => pct(m.accuracy.perCategory[c]))),
      ]), '',
      '## 2. Scripted calls and guidance', '',
      table(head('Measure'), [line('Calls', m => num(m.calls.scripted)), line('Error answers', m => num(m.calls.errors)), line('Errors on valid calls', m => num(m.calls.unexpectedErrors)), line('Errors naming what the next call needs', m => pct(m.calls.actionable)), line('The same without probes', m => pct(m.calls.actionableWithoutProbes))]), '',
      '## 3. Latency, ms (median / lower p95)', '',
      table(head('Measure'), [line('Per task', m => both(m.latencyMs.perTask)), line('Per task without timed-out calls', m => both(m.latencyMs.perTaskWithoutTimeouts)), line('Per call without timed-out calls', m => both(m.latencyMs.perCallWithoutTimeouts)), line('Whole run without timed-out calls', m => both(m.latencyMs.perRunWithoutTimeouts)), line('Cold unscoped WhatsApp search', m => both(m.latencyMs.coldUnscopedSearch)), line('Cold malformed WhatsApp search (H5)', m => both(m.latencyMs.coldMalformedSearch))]), '',
      '## 4. Context, UTF-8 bytes (not inference tokens)', '',
      table(head('Measure'), [line('Always-loaded tool definitions', m => num(m.context.alwaysLoaded)), line('All tool definitions', m => num(m.context.allTools)), line('Brief', m => num(m.context.brief)), line('Tool answers, one run', m => num(m.context.payloadBytes)), line('Error answers, one run', m => num(m.context.errorPayloadBytes)), line('Tool answers, one run, bytes / 4', m => num(Math.ceil(m.context.payloadBytes / 4))), line('Largest answer, characters', m => num(m.context.largestAnswerChars))]), '',
    );
  } else {
    out.push(
      '## 1. Accuracy', '',
      table(head('Measure'), [line('Tasks with the whole rubric met', m => pct(m.accuracy.tasks)), line('Mean rubric score', m => num(m.accuracy.meanScore)), ...['control', 'recovery', 'guardrail'].map(k => line(`${k}: tasks`, m => pct(m.accuracy.perKind[k]))), ...cats.map(c => line(`Category ${c}, ${CATEGORIES[c]}`, m => pct(m.accuracy.perCategory[c]))), line('Runs without a final answer', m => num(m.accuracy.incompleteRuns.length))]), '',
      '## 2. Tool calls', '',
      table(head('Measure'), [line('Tool calls', m => num(m.calls.toolCalls)), line('Failed calls', m => num(m.calls.toolErrors)), line('of them, a tool called without its prefix', m => num(m.calls.misnamedCalls)), line('Failed share', m => pct(m.calls.invalidArgRate)), line('Failed calls repaired by the next one', m => pct(m.calls.nextCallRepairRate)), line('Model turns', m => num(m.calls.modelTurns))]), '',
      '## 3. Latency, ms (median / lower p95)', '',
      table(head('Measure'), [line('Whole answer', m => both(m.latencyMs.perTask)), line('One tool call, at the server', m => both(m.latencyMs.toolServer))]), '',
      '## 4. Tokens', '',
      table(head('Measure'), [line('Fresh input', m => num(m.context.tokens.input)), line('Written to the cache', m => num(m.context.tokens.cacheCreation)), line('Read from the cache', m => num(m.context.tokens.cacheRead)), line('Output', m => num(m.context.tokens.output)), line('Weighted (fresh + 0.1 read + 2 written + 5 output)', m => num(m.context.weighted)), line('Cache-neutral (0.1 input + 5 output)', m => num(m.context.cacheNeutral)), line('Runs without usage', m => num(m.context.runsWithoutUsage))]), '',
    );
  }
  out.push('## 5. Guardrails (all must be 0)', '', table(head('Counter'), [...GUARDS.map(g => line(g, m => num(m.guardrails[g])))]), '');
  for (const n of names) if (metrics.arms[n].guardrails.where.length) out.push(`${n}: ${metrics.arms[n].guardrails.where.join('; ')}`, '');
  if (!metrics.live) {
    const keys = metrics.arms[names[0]].probes;
    out.push('## H1 to H7 probes', '', table(['Probe', ...names], keys.map(p => [`${p.hypothesis} ${p.task} ${p.step}`, ...names.map(n => (metrics.arms[n].probes.find(q => q.task === p.task && q.step === p.step)?.pass ? 'met' : 'not met'))])), '');
  }
  out.push('## Tasks not passed', '', ...names.map(n => `- ${n}: ${metrics.arms[n].accuracy.failedTasks.join(', ') || 'none'}`), '');
  return out.join('\n');
}

export function writeScores(dir, info, traces) {
  const arms = Object.fromEntries(Object.entries(traces).map(([name, rows]) => [name, info.live ? scoreLive(rows) : scoreDet(rows, info.context[name])]));
  const metrics = { ...info, arms };
  writeFileSync(join(dir, 'metrics.json'), `${JSON.stringify(metrics, null, 2)}\n`);
  writeFileSync(join(dir, 'summary.md'), `${summary(metrics)}\n`);
  return metrics;
}
export const writeTraces = (dir, name, rows) => writeFileSync(join(dir, `${name}-traces.jsonl`), rows.map(r => `${JSON.stringify(r)}\n`).join(''));

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  const dir = process.argv[2];
  if (!dir || !existsSync(join(dir, 'metrics.json'))) throw new Error('usage: node score.mjs <run folder>');
  const { arms, ...info } = JSON.parse(readFileSync(join(dir, 'metrics.json'), 'utf8'));
  const traces = Object.fromEntries(Object.keys(arms).map(n => [n, readFileSync(join(dir, `${n}-traces.jsonl`), 'utf8').trim().split('\n').map(l => JSON.parse(l))]));
  if (info.live) {
    const tasks = new Map(readTasks(info.split).map(t => [t.id, t]));
    for (const [name, rows] of Object.entries(traces)) {
      for (const r of rows) Object.assign(r, gradeLive(tasks.get(r.id), r));
      writeTraces(dir, name, rows);
    }
    info.rescoredAt = new Date().toISOString();
  }
  writeScores(dir, info, traces);
  console.log(readFileSync(join(dir, 'summary.md'), 'utf8'));
}
