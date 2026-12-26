import test from 'node:test';
import assert from 'node:assert/strict';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { DatabaseSync } from 'node:sqlite';
import { createQueryRunner, isRecursive, nearNames, runQuery } from '../server/query-tool.mjs';

// A query process whose start is held up `ms` before its own code loads, as under load.
const slowStart = ms => ['--import', `data:text/javascript,Atomics.wait(new Int32Array(new SharedArrayBuffer(4)), 0, 0, ${ms})`];

function copy() {
  const dir = mkdtempSync(join(tmpdir(), 'query-runner-'));
  const path = join(dir, 'sheets.sqlite');
  const db = new DatabaseSync(path);
  db.exec("CREATE TABLE _meta (key TEXT, value TEXT); INSERT INTO _meta VALUES ('built_at', '2026-11-07T00:00:00Z')");
  db.close();
  return { dir, path };
}

test('the query limit counts from when the process is ready, not from its start', async () => {
  const { dir, path } = copy();
  const runner = createQueryRunner({ path, timeoutMs: 600, execArgv: slowStart(1000) });
  try {
    const result = await runner.run('SELECT 1 AS x');
    assert.equal(result.error, undefined, `a quick query after a slow start: ${result.error}`);
    assert.deepEqual(result.rows, [[1]]);
    // A runaway is still stopped at the limit once the process is up.
    const started = Date.now();
    const runaway = await runner.run('WITH RECURSIVE c(x) AS (SELECT 1 UNION ALL SELECT x + 1 FROM c) SELECT count(*) FROM c');
    assert.match(runaway.error, /ran over 0.6 s and was stopped/);
    assert.equal(runaway.timeout, true);
    assert.ok(Date.now() - started < 10_000);
    // The next query gets a new process, slow to start again, and runs.
    assert.deepEqual((await runner.run('SELECT 2 AS x')).rows, [[2]]);
  } finally {
    runner.close();
    rmSync(dir, { recursive: true, force: true });
  }
});

test('a process that does not start in time is stopped with its own message', async () => {
  const { dir, path } = copy();
  const runner = createQueryRunner({ path, timeoutMs: 600, startTimeoutMs: 300, execArgv: slowStart(3000) });
  try {
    const result = await runner.run('SELECT 1 AS x');
    assert.match(result.error, /did not start within 0.3 s/);
    assert.equal(result.timeout, undefined);
  } finally {
    runner.close();
    rmSync(dir, { recursive: true, force: true });
  }
});

test('repair hints for quoted headers, aliases and aggregated expressions disclose no query literals', () => {
  const db = new DatabaseSync(':memory:');
  try {
    for (const [message, expected] of [
      ['no such column: "Q" - should this be a string literal in single-quotes?', /aliases.*header/],
      ['no such column: s.[CLUTCH NUMBER_text]', /date columns/],
      ['no such column: "Medición_text"', /date columns/],
      ['misuse of aliased aggregate y', /subquery/],
      ['misuse of window function row_number()', /subquery.*outer query/],
      ['misuse of aliased window function k', /subquery.*outer query/],
    ]) {
      const answer = nearNames(db, message, "SELECT 'private fixture'");
      assert.match(answer.hint, expected);
      assert.doesNotMatch(JSON.stringify(answer), /private fixture/);
    }
  } finally {
    db.close();
  }
});

test('repair hints: dotted headers, spreadsheet letters and _text of another sheet', () => {
  const db = new DatabaseSync(':memory:');
  try {
    db.exec(`CREATE TABLE _tables (name); INSERT INTO _tables VALUES ('Melinaea_eggs'), ('Collection_data'), ('Insectary_data');
      CREATE TABLE _columns (sheet, column, type);
      INSERT INTO _columns VALUES ('Collection_data', 'Collection_date', 'date'), ('Collection_data', 'DATE_OF_PRESERVATION', 'date'), ('Collection_data', 'Insectary_ID', 'text'), ('Insectary_data', 'Death_date', 'date'), ('Insectary_data', 'Intro2Insectary_date', 'date'), ('Insectary_data', 'Intro2Insectary_date_text', 'text'), ('Insectary_data', 'Insectary_ID', 'text'), ('Insectary_data', 'SPECIES', 'text'), ('Insectary_data', 'Sex', 'text');
      CREATE TABLE Melinaea_eggs ("Clutch_No.", SPECIES);
      CREATE TABLE Collection_data (Insectary_ID, Collection_date, Collection_date_text, DATE_OF_PRESERVATION, DATE_OF_PRESERVATION_text, Preserved_dead_alive, Location_Head);
      CREATE TABLE Insectary_data (Insectary_ID, SPECIES, Sex, Death_date, Death_date_text, Intro2Insectary_date, Intro2Insectary_date_text)`);
    const ask = sql => runQuery(db, sql);
    // A dot inside a quoted header is not a table's, however SQLite's message gives it.
    for (const sql of ['SELECT "Clutch_No.x" FROM Melinaea_eggs', 'SELECT e."Clutch_No.x" FROM Melinaea_eggs e', 'SELECT [Clutch_No.x] FROM Melinaea_eggs']) {
      const out = ask(sql);
      assert.deepEqual(out.near, ['Melinaea_eggs."Clutch_No."'], sql);
      assert.doesNotMatch(out.hint ?? '', /letter/, sql);
    }
    // One or two letters: give the spreadsheet-letter hint while keeping real near suggestions (SP, Sx, ID).
    for (const sql of ['SELECT B FROM Melinaea_eggs', 'SELECT min(AD) FROM Collection_data', 'SELECT c.ad FROM Collection_data c']) {
      const out = ask(sql);
      assert.match(out.hint, /spreadsheet letter/, sql);
    }
    assert.equal(ask('SELECT B FROM Melinaea_eggs').near, undefined);
    for (const [sql, col] of [
      ['SELECT SP FROM Insectary_data', 'Insectary_data.SPECIES'],
      ['SELECT Sx FROM Insectary_data', 'Insectary_data.Sex'],
      ['SELECT ID FROM Insectary_data', 'Insectary_data.Insectary_ID'],
    ]) {
      const out = ask(sql);
      assert.ok(out.near?.includes(col), `${sql}: ${JSON.stringify(out)}`);
    }
    // _text of a date column of another sheet preserves join keys when nearOnly found them, skips manifest-formula dates, and handles wrong-alias joins.
    const other = ask('SELECT Collection_date_text FROM Insectary_data');
    assert.deepEqual(other.near, ['Collection_data.Collection_date_text']);
    assert.match(other.hint, /another sheet/);
    const joined = ask('SELECT Intro2Insectary_date_text FROM Collection_data');
    assert.match(joined.near?.[0] ?? '', /Insectary_data\.Intro2Insectary_date_text.*shares Insectary_ID/);
    assert.match(joined.hint, /another sheet/);
    const aliased = ask('SELECT i.Collection_date_text FROM Insectary_data i JOIN Collection_data c ON 1=1');
    assert.match(aliased.near?.[0] ?? '', /Collection_data\.Collection_date_text \(not in Insectary_data\)/);
    assert.match(aliased.hint, /another table of this query/);
    const manifest = ask('SELECT DATE_OF_PRESERVATION_text FROM Insectary_data');
    assert.ok(!(manifest.near ?? []).includes('Collection_data.DATE_OF_PRESERVATION_text'));
    assert.match(ask('SELECT Insectary_ID_text FROM Insectary_data').hint, /Only date columns/);
    assert.ok(ask('SELECT Death_dat_text FROM Insectary_data').near.includes('Insectary_data.Death_date_text'));
  } finally {
    db.close();
  }
});

test('isRecursive: WITH RECURSIVE anywhere, or a WITH name that reads itself', () => {
  for (const sql of [
    '/* a */ WITH RECURSIVE n(x) AS (SELECT 1) SELECT x FROM n',
    'SELECT m FROM (WITH RECURSIVE n(x) AS (VALUES(0) UNION ALL SELECT x+1 FROM n) SELECT max(x) m FROM n)',
    'WITH n(x) AS (VALUES(0) UNION ALL SELECT x+1 FROM n) SELECT max(x) FROM n',
    'WITH a AS (SELECT 1), "my n"(x) AS MATERIALIZED (SELECT 1 UNION ALL SELECT (x+1) FROM a, "my n") SELECT * FROM "my n"',
    'WITH n AS (SELECT 1 x UNION ALL SELECT n.x+1 FROM Insectary_data i JOIN n) SELECT * FROM n',
  ])
    assert.equal(isRecursive(sql), true, sql);
  for (const sql of [
    "SELECT 'WITH RECURSIVE' FROM Insectary_data -- WITH RECURSIVE",
    'WITH n AS (SELECT count(*) n FROM Insectary_data) SELECT n FROM n',
    'WITH a AS (SELECT 1), b AS (SELECT * FROM a) SELECT * FROM a, b',
    'WITH a AS (SELECT * FROM a_all) SELECT * FROM a',
  ])
    assert.equal(isRecursive(sql), false, sql);
});
