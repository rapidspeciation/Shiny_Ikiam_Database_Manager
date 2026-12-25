// Reconstructed error shapes only. No model, network, real database or transcript.
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { DatabaseSync } from 'node:sqlite';
import { Store } from '../../../server/store.mjs';
import { LocalSheets } from '../../../server/sheets.mjs';
import { createAssistant, mcpTools } from '../../../server/assistant.mjs';
import { signIn } from '../../../tests/helpers/assistant.mjs';
import assert from 'node:assert/strict';

const dir = mkdtempSync(join(tmpdir(), 'db-recovery-'));
const wa = join(dir, 'fake.sqlite');
const copy = new DatabaseSync(wa);
copy.exec(`CREATE TABLE meta(key,value);
CREATE TABLE messages(at,chat,text);
WITH RECURSIVE n(i) AS (VALUES(1) UNION ALL SELECT i+1 FROM n WHERE i<10000)
INSERT INTO messages SELECT i,'test','synthetic' FROM n`);
copy.close();
const sheet = 'Insectary_stocks';
const seed = { [sheet]: [{ row: 2, values: { 'CLUTCH NUMBER': 900, SPECIES: 'Test example', NOTES: 'original' } }] };
const store = new Store({ localMode: true, databasePath: join(dir, 'app.sqlite') }, { sheets: new LocalSheets(seed) });
await store.sync();
const assistant = createAssistant({
  store,
  config: {
    waSearchPath: wa,
    sheetsCopyPath: join(dir, 'sheets.sqlite'),
    sheetsCopy: { startMs: 0, log: { log() {}, error: console.error } },
    sheetsQuery: { timeoutMs: 600 },
  },
});
const editor = signIn(store, assistant, { username: 'fixture', displayName: 'Fixture' });
const observer = signIn(store, assistant, { id: 'u2', username: 'viewer', displayName: 'Viewer', role: 'observer' });
const report = [];
const held = process.argv.includes('--held');
async function check(id, name, args, patterns, client = editor) {
  const before = performance.now();
  const r = await client.result(name, args);
  const ms = performance.now() - before;
  const text = r.content[0].text;
  const pass = !!r.isError && patterns.every(p => p.test(text));
  report.push({ id, pass, ms: +ms.toFixed(2), bytes: Buffer.byteLength(text) });
  if (!pass && process.argv.includes('--debug')) console.error(id, text.slice(0, 450));
}
const sql = (id, sql, ...p) => check(id, 'query', { sql }, p);
const draft = set => ({ reason: 'fixture', bulk: [{ sheet, filters: { SPECIES: 'Test example' }, set }] });
try {
  await assistant.sheetsCopy.rebuild();
  const read = async () => editor.raw('query', { sql: 'SELECT SPECIES, NOTES FROM Insectary_stocks WHERE _row=2' });
  const before = await read();
  assert.match(before, /Test example\toriginal/);
  await check('empty-search', 'whatsapp_search', {}, [/query/i, /around/i, /chat/i]);
  await sql(
    'aggregate',
    'SELECT count(*) FROM Insectary_stocks WHERE _row=max(_row)',
    /misuse of aggregate/i,
    /subquery|subselect/i,
  );
  await sql('letter', 'SELECT min(B),max(B) FROM Insectary_stocks', /no such column/i, /header/i, /letter/i);
  await sql('id-text', 'SELECT Insectary_ID_text FROM Insectary_data', /no such column/i, /date/i, /Insectary_ID\b/);
  await sql(
    'recursive-timeout',
    'WITH RECURSIVE n(x) AS (VALUES(0) UNION ALL SELECT x+1 FROM n) SELECT max(x) FROM n',
    /stopped/i,
    /recursive/i,
    /bound|limit/i,
  );
  await check('empty-bulk', 'propose_changes', draft({}), [/bulk\[0\]/, /set/i, /omit|remove/i, /empty|at least one/i]);
  await check('read-only', 'query', { sql: 'DELETE FROM Insectary_stocks' }, [/select/i]);
  await check('role', 'propose_changes', draft({ NOTES: 'edited' }), [/role|allowed|permission/i], observer);
  await check('no-null-clear', 'propose_changes', draft({ NOTES: null }), [/null/i, /clear/i]);
  if (held) {
    await sql('held-quoted', 'SELECT [Q] FROM Insectary_stocks', /no such column/i, /letter/i, /header/i);
    await sql('held-suffix', 'SELECT s.SPECIES_text FROM Insectary_stocks s', /no such column/i, /date/i, /SPECIES\b/i);
    await check('held-whitespace', 'whatsapp_search', { query: '   ' }, [/query/i, /around/i, /chat/i]);
    await sql('held-letter', 'SELECT s.Z FROM Insectary_stocks AS s', /no such column/i, /letter/i, /header/i);
    await sql(
      'held-aggregate',
      'SELECT sum(count(*)) FROM Insectary_stocks',
      /misuse of aggregate/i,
      /subquery|subselect/i,
    );
    await sql(
      'held-rowid',
      'SELECT * FROM (SELECT SPECIES FROM Insectary_stocks) ORDER BY rowid',
      /no such column/i,
      /_row\b/i,
      /project|select _row/i,
    );
    await check(
      'held-mixed',
      'propose_changes',
      { ...draft({}), newRows: [{ sheet, values: { SPECIES: 'Synthetic sample' } }] },
      [/bulk\[0\]/, /omit|remove/i, /empty|at least one/i],
    );
  }
  assert.match(await editor.raw('query', { sql: 'SELECT max(_row),count(*) FROM Insectary_stocks' }), /2\t1/);
  assert.match(
    await editor.raw('query', {
      sql: 'SELECT count(*) FROM Insectary_stocks WHERE "HATCHING DATE" IS NULL AND "HATCHING DATE_text" IS NULL',
    }),
    /\n1\b/,
  );
  assert.equal(await read(), before);
  assert.equal(store.db.prepare('select count(*) n from ai_proposals').get().n, 0);
  console.log(
    JSON.stringify(
      {
        schemaBytes: Buffer.byteLength(JSON.stringify(mcpTools())),
        passed: report.filter(r => r.pass).length,
        cases: report,
      },
      null,
      2,
    ),
  );
  if (report.some(r => !r.pass)) process.exitCode = 1;
} finally {
  assistant.close();
  store.close();
  rmSync(dir, { recursive: true, force: true });
}
