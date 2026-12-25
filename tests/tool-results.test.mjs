import test from 'node:test';
import assert from 'node:assert/strict';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { columnOf } from '../server/schema.mjs';
import { createAssistant, mcpTools } from '../server/assistant.mjs';
import { applyBatch } from '../server/batch.mjs';
import { runHistoryTool } from '../server/history.mjs';
import { FILTERS_DOC, findRecords, rangesOf, resolveRows, tableOf } from '../server/records-tool.mjs';
import { RESULT_BUDGET, fitResult } from '../server/tool-budget.mjs';
import { signIn } from './helpers/assistant.mjs';

// Tool answers within one size, rows named by their ID in the sheet, and column names as people
// write them.

const editor = { id: 'u-franz', username: 'franz', displayName: 'Franz Chandi', role: 'editor' };

async function setup(seed) {
  const sheets = new LocalSheets(seed);
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: Object.keys(seed) });
  const assistant = createAssistant({ store, config: {} });
  const { mcp, raw, call } = signIn(store, assistant, editor);
  const row = (sheet, n) => store.getRecordBySheetRow(sheet, n);
  return { store, mcp, raw, call, row };
}

const INSECTARY = {
  Insectary_data: [
    { row: 2, values: { Insectary_ID: '4OO', SPECIES: 'Mechanitis lysimnia', Sex: 'female' } },
    { row: 3, values: { Insectary_ID: 'W2B', SPECIES: 'Mechanitis lysimnia', Sex: 'male' } },
    { row: 4, values: { Insectary_ID: 'X1X', SPECIES: 'Oleria onega' } },
    { row: 5, values: { Insectary_ID: 'X1X', SPECIES: 'Oleria onega' } },
    // The IDs come round again: an empty pre-made row with the ID of a filled one.
    { row: 6, values: { Insectary_ID: '4OO' } },
  ],
  // The same wild butterfly in Collection_data, with its Insectary_ID.
  Collection_data: [{ row: 2, values: { CAM_ID: 'CAM000001', Insectary_ID: 'W2B', SPECIES: 'Mechanitis lysimnia' } }],
  Insectary_stocks: [{ row: 2, values: { 'CLUTCH NUMBER': 1014, SPECIES: 'Mechanitis lysimnia' } }],
};

test('fitResult: an answer over the budget keeps the start of its longest lists and says what was left out', () => {
  const small = { a: 1, list: [1, 2, 3] };
  assert.equal(fitResult(small), small, 'an answer that fits is left as it is');
  const big = { total: 900, rows: Array.from({ length: 900 }, (_, i) => ({ i, text: 'x'.repeat(80) })), note: 'kept' };
  const out = fitResult(big, { narrow: 'page with offset' });
  assert.ok(JSON.stringify(out).length <= RESULT_BUDGET);
  assert.equal(out.truncated, true);
  assert.ok(out.rows.length > 100 && out.rows.length < 900);
  assert.equal(out.rows[0].i, 0, 'the first items stay');
  assert.equal(out.note, 'kept');
  assert.match(out.next, new RegExp(`^Shown: rows: the first ${out.rows.length} of 900\\. For the rest, page with offset\\.$`));
  // A list inside an object of the answer.
  const nested = fitResult({ group: { id: 'g', changes: big.rows } });
  assert.ok(JSON.stringify(nested).length <= RESULT_BUDGET);
  assert.match(nested.next, /group\.changes: the first \d+ of 900/);
  // Nothing to cut: an error that says how to ask for less.
  assert.match(fitResult({ text: 'x'.repeat(RESULT_BUDGET + 10) }, { narrow: 'ask for one field' }).error, /too long.*ask for one field/);
});

test('the tool list: the long texts once, the tools loaded with every chat kept small', () => {
  const tools = mcpTools();
  const text = JSON.stringify(tools);
  const times = part => text.split(part).length - 1;
  assert.equal(times(JSON.stringify(FILTERS_DOC).slice(1, -1)), 1, 'the filters explained once (find_records)');
  assert.equal(times('{\\"clear\\": true} empties the cell'), 1, 'the values explained once (propose_changes)');
  const always = tools.filter(t => t._meta?.['anthropic/alwaysLoad']);
  // Formulas in proposals (propose_changes: {"formula"}, bulk rows, missingFormulas) took some 750 of it;
  // match_notebook and get/apply/list_proposals some 7200; a row's `highlight` in proposals some 200.
  // These descriptions go into every chat: the limit keeps them from growing by accident (about 6,000
  // tokens), with room for a description to say clearly what it needs to. row_history, show_photos,
  // tubes_lookup and send_sheet_photos joined them (retro 16 Nov 2026: 75 calls made before their schema
  // was loaded, keys guessed): some 3,500.
  assert.ok(JSON.stringify(always).length < 27500, String(JSON.stringify(always).length));
  // The notebook procedure is in the digitalizar-cuaderno skill and the reading in the reader's
  // instructions; the tool keeps the columns.
  const notebook = tools.find(t => t.name === 'match_notebook').description;
  assert.ok(notebook.length < 2000, String(notebook.length));
});

test('an ID not in the sheet given: the error names the row that has it in another sheet (retro 8 Nov: get_record 3FE)', async () => {
  // 3FE is an Insectary_ID of F1/F2_MutationRate only; the chats asked for it in Insectary_data (8 calls, 8 Nov retro).
  const { store, call, row } = await setup({
    ...INSECTARY,
    'F1/F2_MutationRate': [{ row: 2, values: { Insectary_ID: '3FE', CAM_ID: 'CAM075255', SPECIES: 'Mechanitis polymnia proceriformis' } }],
  });
  try {
    const f1 = row('F1/F2_MutationRate', 2);
    const wrong = await call('get_record', { id: '3FE', sheet: 'Insectary_data' });
    assert.equal(
      wrong.error,
      `No row with ID 3FE in Insectary_data (ID columns: Insectary_ID, CAM_ID); it is the ID of F1/F2_MutationRate row 2 (3FE, recordId ${f1.id}): give that recordId`,
    );
    // Its recordId, as the error says, finds it.
    assert.equal((await call('get_record', { id: f1.id })).sheet, 'F1/F2_MutationRate');
    // A number is not taken for a row number (critic F3): on Insectary_stocks a missing clutch would point at another stock.
    for (const [sheet, id] of [['Insectary_data', '3'], ['Insectary_stocks', '2']]) {
      const byNumber = await call('get_record', { id, sheet });
      assert.match(byNumber.error, new RegExp(`^No row with ID ${id} in ${sheet} .*; no sheet has that ID\\.`), sheet);
      assert.doesNotMatch(byNumber.error, /recordId [0-9a-f]{8}-/, sheet);
    }
    const draft = await call('propose_changes', { reason: 'x', changes: [{ sheet: 'Insectary_stocks', id: '2', values: { SPECIES: 'Oleria onega' } }] });
    assert.match(draft.error, /No row with ID 2 in Insectary_stocks .*; no sheet has that ID/);
    // find_records by recordId, as the sheets' copy names it (_id; retro 8 Nov: "Unknown column _id", 2 calls).
    const w2b = row('Insectary_data', 3).id;
    for (const field of ['_id', 'recordId']) {
      const found = await call('find_records', { module: 'Insectary_data', field, values: [w2b, 'not-a-record'], fields: ['SPECIES'] });
      assert.deepEqual([found.rows.map(r => r[0]), found.missing], [[w2b], ['not-a-record']], field);
    }
    // In no sheet: how to look for it written otherwise.
    assert.match((await call('get_record', { id: '9ZZ', sheet: 'Insectary_data' })).error, /; no sheet has that ID\. find_records with filters \{column: \{"contains": part of it\}\} finds it written otherwise$/);
  } finally {
    store.close();
  }
});

test('column names as people write them: one column, or the nearest ones named', () => {
  assert.deepEqual(columnOf('Insectary_stocks', 'pupa date'), { key: 'PUPA DATE' });
  assert.deepEqual(columnOf('Insectary_data', 'insectary id'), { key: 'Insectary_ID' });
  assert.deepEqual(columnOf('Collection_data', 'collection dáte'), { key: 'Collection_date' });
  assert.match(columnOf('Insectary_data', 'Sexo').error, /^Unknown column Sexo in Insectary_data; did you mean Sex\b/);
  assert.match(columnOf('Insectary_data', 'zzzzzz').error, /describe_sheet lists its columns/);
});

test('rows by their ID: a bare ID, {sheet, id}, a key; the first ID column wins across sheets; repeated IDs are asked about', async () => {
  const { store, call, row } = await setup(INSECTARY);
  try {
    const w2b = row('Insectary_data', 3).id;
    // W2B is also the Insectary_ID of a Collection_data row: the Insectary_data row is the one whose ID it is.
    assert.deepEqual(resolveRows(store, ['W2B', { sheet: 'Collection_data', id: 'W2B' }, { sheet: 'Insectary_stocks', key: { 'clutch number': '1014' } }]).ids, [
      w2b,
      row('Collection_data', 2).id,
      row('Insectary_stocks', 2).id,
    ]);
    const { problems } = resolveRows(store, ['X1X', 'NOPE', { id: 'W2B', sheet: 'Nowhere' }]);
    assert.deepEqual(problems.map(p => p.kind), ['ambiguous', 'missing', 'invalid']);
    assert.match(problems[0].error, /^X1X is the ID of 2 rows: Insectary_data row 4 .*Insectary_data row 5 .*Give \{"sheet", "id"\} or the recordId/);
    assert.match(problems[1].error, /^No row with ID NOPE; no sheet has that ID\. find_records with filters \{column: \{"contains": part of it\}\}/);

    // The production mistake: an Insectary_ID given as recordId now names its row.
    const proposed = await call('propose_changes', { reason: 'x', changes: [{ recordId: '4OO', values: { sex: 'male' } }] });
    assert.ok(proposed.proposalId, JSON.stringify(proposed));
    assert.deepEqual(proposed.table.map(r => [r.label, r.row]), [['4OO', 2]], 'the filled row, not the empty pre-made one');
    // {sheet, id} and a values key named loosely; an ambiguous ID is refused with what to give.
    const more = await call('update_proposal', { proposalId: proposed.proposalId, changes: [{ sheet: 'Insectary_data', id: 'W2B', values: { SEX: 'female' } }] });
    assert.deepEqual(more.changed.map(r => [r.index, r.label, r.values]), [[1, 'W2B', { Sex: 'female' }]]);
    const twice = await call('propose_changes', { reason: 'x', changes: [{ recordId: 'X1X', values: { Sex: 'male' } }] });
    assert.match(twice.error, /^changes\[0\]: X1X is the ID of 2 rows/);
    // Rows of the proposal by their ID too.
    const byLabel = await call('update_proposal', { proposalId: proposed.proposalId, rows: [{ id: '4oo', values: { Sex: 'NA' } }], removeRows: ['W2B'] });
    assert.deepEqual(byLabel.changed.map(r => [r.index, r.set]), [[0, { Sex: 'NA' }]]);
    assert.deepEqual(byLabel.removed, [{ index: 1, label: 'W2B' }]);

    // bulk, show_rows and get_record take IDs too.
    const bulk = await call('propose_changes', { reason: 'y', bulk: [{ sheet: 'Insectary_data', recordIds: ['W2B', 'ZZZ'], set: { notes_insectary_data: 'checked' } }] });
    assert.deepEqual([bulk.rows, bulk.bulk[0].notInSheet], [1, ['ZZZ']]);
    const shown = await call('show_rows', { title: 't', sheet: 'Insectary_data', recordIds: ['W2B', '4OO'], notes: [{ id: 'W2B', field: 'sex', text: 'male?' }] });
    assert.equal(shown.rows, 2);
    assert.ok(!shown.notesNotShown, JSON.stringify(shown));
    assert.ok(shown.columns.includes('Sex'));
    assert.equal((await call('get_record', { id: 'W2B' })).id, w2b);
    assert.equal((await call('get_record', { id: '1014', sheet: 'Insectary_stocks' })).row, 2);
    assert.match((await call('get_record', { id: 'X1X' })).error, /2 rows/);
  } finally {
    store.close();
  }
});

test('find_records: identifiers in one pass, any case, missing in the order given; count_records groupBy named loosely', async () => {
  const rows = Array.from({ length: 300 }, (_, i) => ({ row: i + 2, values: { Insectary_ID: `A${i}`, SPECIES: i % 2 ? 'Oleria onega' : 'Mechanitis lysimnia' } }));
  const { store, call } = await setup({ Insectary_data: rows });
  try {
    const values = ['a5', 'Z9', ' A7 ', 'Q1', ...Array.from({ length: 200 }, (_, i) => `A${i + 50}`)];
    const out = findRecords(store, { module: 'Insectary_data', field: 'insectary_id', values, idsOnly: true });
    assert.deepEqual(out.missing, ['Z9', 'Q1']);
    assert.deepEqual(out.rows.slice(0, 2).map(r => r[2]), ['A5', 'A7']);
    assert.equal(out.total, 202);
    const counted = await call('count_records', { sheet: 'Insectary_data', groupBy: 'species' });
    assert.deepEqual(counted.groupBy, ['SPECIES']);
    assert.deepEqual(counted.groups.map(g => g.n), [150, 150]);
  } finally {
    store.close();
  }
});

test('review_issues, describe_sheet and long count groups stay within one answer and say how to go on', async () => {
  // 260 rows with the same tube: 260 "repeat" issues.
  const rows = Array.from({ length: 260 }, (_, i) => ({
    row: i + 2,
    values: { Insectary_ID: `B${i}`, SPECIES: 'Oleria onega', Tube_1_id: 'FS50000001', Notes_Insectary_data: `${i} ${'larva con hongos '.repeat(12)}` },
  }));
  const { store, raw, call } = await setup({ Insectary_data: rows });
  try {
    const text = await raw('review_issues', { kind: 'repeat', limit: 200 });
    assert.ok(text.length <= RESULT_BUDGET, String(text.length));
    const page = JSON.parse(text);
    assert.equal(page.truncated, true);
    // Many issues are a table: a list each, what they all share once; an id only when it is not kind:recordId:field.
    assert.ok(page.issues.length > 100 && page.issues.length <= 200);
    assert.deepEqual([page.same.kind, page.same.sheet, page.same.field], ['repeat', 'Insectary_data', 'Tube_1_id']);
    assert.equal(page.issues[0][page.columns.indexOf('row')], 261, 'the latest row first');
    assert.equal(page.issues[0][page.columns.indexOf('recordId')], store.getRecordBySheetRow('Insectary_data', 261).id);
    const first = await call('review_issues', { kind: 'repeat' });
    assert.equal(first.issues.length, 20);
    assert.match(first.next, /review_issues with offset: 20/);
    assert.match(page.next, new RegExp(`review_issues with offset: ${page.issues.length}`));
    assert.ok(!page.kinds, 'the kinds are explained only when no kind is asked');
    const notes = await raw('count_records', { sheet: 'Insectary_data', groupBy: 'Notes_Insectary_data' });
    assert.ok(notes.length <= RESULT_BUDGET);
    assert.equal(JSON.parse(notes).truncated, true);
    assert.ok((await call('describe_sheet', { module: 'Insectary_data' })).columns.length > 10);
  } finally {
    store.close();
  }
});

test('get_history_group and row_history: formulas as "(formula)" unless asked, saves without changes counted, pages within the budget', async () => {
  const species = row => ({ formula: `=XLOOKUP(C${row},Insectary_stocks!A:A,Insectary_stocks!C:C,"")` });
  const { store, row } = await setup({ Insectary_data: [{ row: 2, values: { Insectary_ID: 'A0A', SPECIES: species(2), Sex: 'female' } }] });
  try {
    const a0 = row('Insectary_data', 2).id;
    const out = await applyBatch(store, { requestId: 'history-budget-1', purpose: 'tablas', edits: [{ id: a0, values: { Sex: 'male' } }] }, editor);
    const action = out.action.id;
    // A sync that logged a whole row's lookup formulas, many times over, and a save with nothing left to show.
    const long = n => JSON.stringify({ formula: `=IFERROR(XLOOKUP(${n},Collection_data!A:A,Collection_data!B:B),"${'x'.repeat(900)}")` });
    const insert = store.db.prepare(
      'INSERT INTO changes (id, action_id, record_id, sheet, row_num, field, before_json, after_json) VALUES (?,?,?,?,?,?,?,?)',
    );
    for (let i = 0; i < 400; i++) insert.run(`c-${i}`, action, a0, 'Insectary_data', 2, `Lookup_${i}`, long(i), long(i + 1));
    store.db
      .prepare('INSERT INTO actions (id, actor, source, created_at, status, reason, purpose) SELECT ?, actor, source, created_at, status, reason, purpose FROM actions WHERE id = ?')
      .run('quiet-save', action);
    const tool = args => runHistoryTool(store, 'get_history_group', args, {}, {});
    const group = await tool({ id: action });
    assert.ok(JSON.stringify(group).length <= RESULT_BUDGET, String(JSON.stringify(group).length));
    assert.equal(group.cells, 401);
    assert.equal(group.savesWithoutChanges, 1);
    assert.ok(group.actions.every(a => a.changes.length));
    // Many changes are a table over the saves, their ids only when asked.
    const named = out => out.actions.flatMap(a => a.changes).map(row => ({ ...out.same, ...Object.fromEntries(out.columns.map((c, i) => [c, row[i]])) }));
    const lookups = named(group).filter(c => c.field.startsWith('Lookup_'));
    assert.equal(lookups[0].label, 'A0A');
    assert.ok(!group.columns.includes('id'));
    const withIds = named(await tool({ id: action, changeIds: true }));
    assert.equal(store.db.prepare('SELECT field FROM changes WHERE id = ?').get(withIds.at(-1).id).field, withIds.at(-1).field);
    assert.ok(lookups.length > 100);
    assert.deepEqual([lookups[0].before, lookups[0].after], ['(formula)', '(formula)']);
    assert.ok(group.next > 0 && group.next < 401);
    const texts = await tool({ id: action, formulas: true });
    assert.ok(JSON.stringify(texts).length <= RESULT_BUDGET);
    assert.equal(texts.truncated, true);
    assert.match(named(texts).find(c => c.field.startsWith('Lookup_')).before, /^fórmula =IFERROR/);
    const rest = await tool({ id: action, formulas: true, offset: texts.next });
    assert.ok(rest.actions[0].changes.length > 0);

    const history = await runHistoryTool(store, 'row_history', { recordId: a0 }, {}, {});
    assert.ok(JSON.stringify(history).length <= RESULT_BUDGET);
    assert.match(history.saves[0].cells.find(c => c.startsWith('Lookup_0')), /^Lookup_0: \(formula\) → \(formula\)$/);
    const withTexts = await runHistoryTool(store, 'row_history', { recordId: a0, formulas: true }, {}, {});
    assert.ok(JSON.stringify(withTexts).length <= RESULT_BUDGET);
    assert.match(withTexts.saves[0].moreCells, /more cells of this save not shown/);
  } finally {
    store.close();
  }
});

test('long lists: a table with what all items share said once, indexes and labels as ranges; short ones as they are', () => {
  const items = Array.from({ length: 6 }, (_, i) => ({ sheet: 'S', row: i + 2, note: i % 2 ? `n${i}` : null, ...(i === 3 ? { rare: { a: 1 } } : {}) }));
  assert.deepEqual(tableOf(items.slice(0, 5)), { rows: items.slice(0, 5) });
  assert.deepEqual(tableOf(items), {
    same: { sheet: 'S' },
    columns: ['row', 'note', 'more'],
    rows: [[2, null], [3, 'n1'], [4, null], [5, 'n3', { rare: { a: 1 } }], [6, null], [7, 'n5']],
  });
  // A field some items lack is no shared one, and `keep` stays a column.
  assert.deepEqual(tableOf(items.map(i => ({ sheet: i.sheet, row: i.row })), { keep: ['sheet'] }).columns, ['sheet', 'row']);

  const upTo = (n, name) => Array.from({ length: n }, (_, i) => name(i));
  assert.deepEqual(rangesOf(upTo(29, i => i)), upTo(29, i => i));
  assert.equal(rangesOf(upTo(40, i => i)), '0–39');
  assert.equal(rangesOf([...upTo(30, i => i), 32, 40, 41, 42]), '0–29, 32, 40–42');
  assert.equal(rangesOf(upTo(31, i => `CAM${String(79990 + i).padStart(6, '0')}`)), 'CAM079990–CAM080020');
  assert.equal(rangesOf([...upTo(30, () => ''), 'A0A', 'A1A', 'A2A', 'B7']), '(no label) ×30, A0A–A2A, B7');
});

test('an ID looked up without its sheet, and describe_sheet, follow each change of the sheets', async () => {
  const { store, call, row } = await setup(INSECTARY);
  try {
    assert.deepEqual(resolveRows(store, ['1014']).ids, [row('Insectary_stocks', 2).id]);
    assert.equal(resolveRows(store, ['Q9Q']).problems[0].kind, 'missing');
    const sexes = async () => (await call('describe_sheet', { module: 'Insectary_data', columns: ['Sex'] })).columns[0];
    assert.ok(!JSON.stringify(await sexes()).includes('unusual'));
    await applyBatch(store, { requestId: 'id-index-1', purpose: 'tablas', edits: [{ id: row('Insectary_data', 4).id, values: { Insectary_ID: 'Q9Q', Notes_Insectary_data: 'unusual' } }] }, editor);
    assert.deepEqual(resolveRows(store, ['q9q']).ids, [row('Insectary_data', 4).id]);
    assert.match(JSON.stringify((await call('describe_sheet', { module: 'Insectary_data', columns: ['Notes_Insectary_data'], latestRows: 5 })).columns), /unusual/);
  } finally {
    store.close();
  }
});
