import test from 'node:test';
import assert from 'node:assert/strict';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { idSuggestions, compactSpecimens, specimenAnswer, specimenChanges, specimenIndex, tablePayload, tableRevision, tableText, tableView } from '../server/grid.mjs';
import * as monitoring from '../frontend/src/lib/monitoring.ts';

test('tube suggestions follow each rack in use: by kind of work and medium', async () => {
  const ins = (row, id, purpose, medium, tube, date) => ({
    row,
    values: { Insectary_ID: id, SPECIES: 'Mechanitis polymnia', Research_purpose: purpose, Tube_1_id: tube, T1_Preservation_medium: medium, Preservation_date: date },
  });
  const col = (row, purpose, medium, tube, legs, date) => ({
    row,
    values: { CAM_ID: `CAM0799${row}`, SPECIES: 'Oleria onega', Purpose: purpose, Preservation_medium: medium, Tube_1_id: tube, Tube_4_id_LEGS: legs, Collection_date: date },
  });
  const sheets = new LocalSheets({
    Insectary_data: [
      ins(2, 'A0A', 'F1/F2 mutation rate', 'Flash frozen', 'FS50849033', 46280),
      ins(3, 'A1A', 'F1/F2 mutation rate', 'Flash frozen', 'FS50849034', 46281),
      ins(4, 'A2A', 'Stock', 'Ethanol', 'FF10000010', 46200),
    ],
    Collection_data: [
      col(10, 'Monitoring', 'Flash frozen', 'FS90415320', 'FF20000001', 46290),
      col(11, 'Monitoring', 'Flash frozen', 'FS90415321', 'FF20000002', 46291),
      // A tube used elsewhere is skipped by the suggestion.
      col(12, 'Collection', 'Flash frozen', 'FS90415322', 'NA', 46100),
    ],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Insectary_data', 'Collection_data'] });
  const { suggestions } = idSuggestions(store, { kind: 'tube' });
  const find = (context, medium) => suggestions.find(s => s.context === context && s.medium === medium)?.value;
  assert.equal(find('Cruces', 'Flash frozen'), 'FS50849035');
  assert.equal(find('Insectario', 'Ethanol'), 'FF10000011');
  assert.equal(find('Monitoreo', 'Flash frozen'), 'FS90415323');
  assert.equal(find('Monitoreo (patas)', 'Patas'), 'FF20000003');
  // Newest rack first.
  assert.equal(suggestions[0].context.startsWith('Monitoreo'), true);
  store.close();
});

test('ID suggestions are kept until a sheet they read changes', async () => {
  const sheets = new LocalSheets({
    Insectary_data: [
      {
        row: 2,
        values: { Insectary_ID: 'A0A', SPECIES: 'Mechanitis polymnia', CAM_ID: 'CAM000010', Tube_1_id: 'FS50849033', T1_Preservation_medium: 'Ethanol', Preservation_date: 46280 },
      },
    ],
    Collection_data: [],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Insectary_data', 'Collection_data'] });
  const first = idSuggestions(store, { kind: 'tube' });
  assert.equal(first.suggestions[0].value, 'FS50849034');
  // A caller changing its copy does not change the kept answer.
  first.suggestions[0].value = 'changed';
  assert.equal(idSuggestions(store, { kind: 'tube' }).suggestions[0].value, 'FS50849034');
  // (What a kept answer reads again after a save: the test below.)
  // A tube used in the sheet since: the next suggestion moves on.
  await sheets.externalEdit('Insectary_data', 3, {
    Insectary_ID: 'A1A',
    SPECIES: 'Mechanitis polymnia',
    Tube_1_id: 'FS50849034',
    T1_Preservation_medium: 'Ethanol',
    Preservation_date: 46281,
  });
  await store.sync({ sheets: ['Insectary_data'] });
  assert.equal(idSuggestions(store, { kind: 'tube' }).suggestions[0].value, 'FS50849035');
  store.close();
});

test('check says which typed CAMs and tubes are used already, and where', async () => {
  const sheets = new LocalSheets({
    Insectary_data: [
      { row: 2, values: { Insectary_ID: 'A0A', SPECIES: 'Mechanitis polymnia', CAM_ID: 'CAM078300', Tube_1_id: 'FS90415400' } },
    ],
    Collection_data: [{ row: 5, values: { CAM_ID: 'CAM079900', SPECIES: 'Oleria onega', Tube_1_id: 'FS90415401' } }],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Insectary_data', 'Collection_data'] });
  const tubes = idSuggestions(store, { kind: 'tube', check: 'fs90415400, FS90415401,FS90415402' });
  assert.deepEqual(Object.keys(tubes.used).sort(), ['FS90415400', 'FS90415401']);
  assert.equal(tubes.used.FS90415401.sheet, 'Collection_data');
  assert.equal(tubes.used.FS90415400.label, 'A0A');
  const cams = idSuggestions(store, { kind: 'cam', check: 'CAM079900,CAM078301' });
  assert.deepEqual(Object.keys(cams.used), ['CAM079900']);
  assert.deepEqual(idSuggestions(store, { kind: 'tube', check: '' }).used, {});
  store.close();
});

test("after a save only what it touched is read again: the grid's sheet and the IDs give what whole rows give", async () => {
  const sheets = new LocalSheets({
    Insectary_data: [
      { row: 2, values: { Insectary_ID: 'A0A', SPECIES: 'Mechanitis polymnia', CAM_ID: 'CAM000010', Tube_1_id: 'FS50849033', Sex: 'female' } },
      { row: 3, values: { Insectary_ID: 'A1A', SPECIES: 'Mechanitis polymnia', CAM_ID: 'CAM000011', Tube_1_id: 'FS50849034' } },
    ],
    Collection_data: [{ row: 2, values: { CAM_ID: 'CAM079900', SPECIES: 'Oleria onega', Tube_1_id: 'FS90415401' } }],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Insectary_data', 'Collection_data'] });
  const whole = module => JSON.stringify({ ...tablePayload(store, module), revision: tableRevision(store, module) });
  const text = module => tableText(store, module, tableRevision(store, module));
  assert.equal(text('Insectary_data'), whole('Insectary_data'));
  assert.equal(text('Collection_data'), whole('Collection_data'));
  const tube = () => idSuggestions(store, { kind: 'tube' }).suggestions.find(s => s.context === 'Insectario').value;
  assert.equal(tube(), 'FS50849035');

  // A save in Insectary_data: its changed row is read again, not the others nor Collection_data.
  await sheets.externalEdit('Insectary_data', 3, { Tube_1_id: 'FS50849035', Sex: 'male' });
  await store.sync({ sheets: ['Insectary_data'] });
  const expected = [whole('Insectary_data'), whole('Collection_data')];
  const reads = [];
  const prepare = store.db.prepare.bind(store.db);
  store.db.prepare = sql => {
    const statement = prepare(sql);
    if (!/values_json/.test(sql)) return statement;
    const run = key => (...args) => (reads.push([sql, args]), statement[key](...args));
    return { get: run('get'), all: run('all') };
  };
  assert.deepEqual([text('Insectary_data'), text('Collection_data')], expected);
  assert.equal(tube(), 'FS50849036');
  store.db.prepare = prepare;
  // The grid's text and the IDs' columns: each read the one row that changed, nothing of Collection_data.
  const changed = store.getRecordBySheetRow('Insectary_data', 3).id;
  assert.deepEqual(
    reads.map(([sql, args]) => [/json_extract/.test(sql) ? 'columns' : 'row', args.at(-1)]),
    [
      ['row', changed],
      ['columns', changed],
    ],
  );
  store.close();
});

test('the options of Lists and the clutches: each column’s distinct values, in sheet order', async () => {
  const sheets = new LocalSheets({
    Lists: [
      { row: 2, values: { Abbr_name: 'FC - Franz', Research_purpose: 'Stock' } },
      { row: 3, values: { Abbr_name: 'NA', Research_purpose: 'Monitoring' } },
      { row: 4, values: { Abbr_name: 'AA - Alex', Research_purpose: 'Stock' } },
    ],
    Insectary_stocks: [
      { row: 2, values: { 'CLUTCH NUMBER': 990, SPECIES: 'Oleria onega' } },
      { row: 3, values: { 'CLUTCH NUMBER': '991(2)', SPECIES: 'Oleria onega' } },
      { row: 4, values: { 'CLUTCH NUMBER': 990, SPECIES: 'Oleria onega' } },
    ],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Lists', 'Insectary_stocks'] });
  const lists = tableView(store, 'Lists', 'options');
  const { choices, revision } = JSON.parse(lists.text);
  assert.deepEqual(choices.Abbr_name, ['FC - Franz', 'AA - Alex']);
  assert.deepEqual(choices.Research_purpose, ['Stock', 'Monitoring']);
  assert.equal(revision, lists.revision);
  assert.deepEqual(JSON.parse(tableView(store, 'Insectary_stocks', 'options').text).choices, { 'CLUTCH NUMBER': ['990', '991(2)'] });
  // Kept while the sheet is the same, and the same answer when a change adds no choice; another once one is added.
  assert.equal(tableView(store, 'Lists', 'options'), lists);
  const touch = (id, values) =>
    store.db.prepare("UPDATE records SET values_json=?, version=version+1, updated_at='2027-01-01T00:00:00.000Z' WHERE id=?").run(JSON.stringify(values), id);
  const row = store.db.prepare("SELECT id, values_json FROM records WHERE sheet='Lists' AND row_num=4").get();
  touch(row.id, JSON.parse(row.values_json));
  assert.equal(tableView(store, 'Lists', 'options'), lists);
  touch(row.id, { ...JSON.parse(row.values_json), Abbr_name: 'MJS - Maria' });
  const later = tableView(store, 'Lists', 'options');
  assert.notEqual(later.etag, lists.etag);
  assert.deepEqual(JSON.parse(later.text).choices.Abbr_name, ['FC - Franz', 'MJS - Maria']);
  assert.throws(() => tableView(store, 'Location_data', 'options'), e => e.status === 404);
  assert.throws(() => tableView(store, 'Lists', 'monitoring'), e => e.status === 404);
  store.close();
});

test('the monitoring part of Collection_data gives what the page computes from the whole sheet', async () => {
  const row = (n, values) => ({ row: n, values: { SPECIES: 'Oleria onega', Collection_location: 'Ikiam', Collector: 'AA - Alex', Collection_date: 46284, ...values } });
  const sheets = new LocalSheets({
    Collection_data: [
      row(2, { Purpose: 'Monitoring Ikiam', Release_Collect: 'Mark_Released', FieldMark_ID: 'B1', Subspecies_Form: 'janarilla' }),
      // No purpose: of the monitoring only on a day SamplingDay_data says so, which the page looks up.
      row(3, { Purpose: 'NA', Release_Collect: 'Collected_Preserved' }),
      row(4, { Purpose: 'Collection', Release_Collect: 'Collected_Preserved', CAM_ID: 'CAM1', Subspecies_Form: 'lentita' }),
      row(5, { Purpose: 'Collection', Release_Collect: 'Collected_Preserved', Collection_location: 'Casa de Lin', Subspecies_Form: 'lentita' }),
      row(6, { Purpose: 'Collection', Release_Collect: 'Collected_Sent2Insectary', Collection_location: 'Mindo', SPECIES: 'Ithomia salapia', Tribe: 'Ithomiini' }),
    ],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Collection_data'] });
  const part = JSON.parse(tableView(store, 'Collection_data', 'monitoring').text);
  const whole = tablePayload(store, 'Collection_data');
  const read = r => ({ id: r.id, row: r.row, observed: r.observed, formulas: [], values: Object.fromEntries(whole.columns.map((c, i) => [c.key, r.v[i]])) });
  const all = whole.rows.map(read);
  const own = part.rows.map(read);
  const rule = part.rule.rows.map(([n, ...v]) => ({ id: `rule:${n}`, row: n, observed: true, formulas: [], values: Object.fromEntries(part.rule.columns.map((k, i) => [k, v[i]])) }));
  assert.deepEqual(own.map(r => r.row), [2, 3]);
  assert.deepEqual(rule.map(r => r.row), [4, 5]);
  assert.deepEqual(part.columns, whole.columns);
  for (const days of [new Set(), new Set(['46284|AA'])]) {
    const ids = rows => rows.filter(r => monitoring.isMonitoringRow(r, days)).map(r => r.id);
    assert.deepEqual(ids([...own, ...rule]), ids(all));
  }
  assert.deepEqual([...monitoring.preservedForRule([...own, ...rule])], [...monitoring.preservedForRule(all)]);
  assert.deepEqual(part.taxa, [...monitoring.taxaFrom(all)]);
  assert.deepEqual(part.localTaxa, [...monitoring.taxaFrom(all.filter(r => r.values.Collection_location === 'Ikiam'))]);
  assert.deepEqual(part.tribes, [...monitoring.tribesFrom(all)]);
  store.close();
});

test('the names a save changes: its rows, and the butterflies linked to them by CAM', async () => {
  const sheets = new LocalSheets({
    Collection_data: [
      { row: 2, values: { CAM_ID: 'CAM1', SPECIES: 'Oleria onega', Sex: 'female' } },
      { row: 3, values: { CAM_ID: 'CAM2', SPECIES: 'Ithomia salapia', Sex: 'male' } },
    ],
    Insectary_data: [
      { row: 2, values: { Insectary_ID: 'A0A', CAM_ID_CollData: 'CAM1' } },
      { row: 3, values: { Insectary_ID: 'A1A', SPECIES: 'Mechanitis polymnia', Sex: 'male' } },
    ],
  });
  const store = new Store({ localMode: true }, { sheets });
  await store.sync({ sheets: ['Collection_data', 'Insectary_data'] });
  const before = specimenAnswer(store);
  assert.deepEqual(JSON.parse(before.text), specimenIndex(store));
  assert.equal(specimenAnswer(store), before);
  // By columns, with only the start of each id: the same entries, and no two records share a start.
  const c = JSON.parse(compactSpecimens(store).text);
  assert.deepEqual(
    c.ids.map((id, i) => [id, c.labels[i], c.texts[c.name[i]], c.texts[c.sex[i]], c.texts[c.kind[i]]]),
    specimenIndex(store).map(([id, ...rest]) => [id.slice(0, c.idLength), ...rest]),
  );
  const all = store.db.prepare('SELECT id FROM records').all().map(r => r.id.slice(0, c.idLength));
  assert.equal(new Set(all).size, all.length);
  const cam1 = store.db.prepare("SELECT id, values_json FROM records WHERE sheet='Collection_data' AND row_num=2").get();
  const a0a = store.db.prepare("SELECT id FROM records WHERE sheet='Insectary_data' AND row_num=2").get().id;
  // Renamed, and its CAM changed: the butterfly linked by the old CAM (sent by the page) loses its name.
  store.db
    .prepare("UPDATE records SET values_json=?, version=version+1, updated_at='2027-01-01T00:00:00.000Z' WHERE id=?")
    .run(JSON.stringify({ ...JSON.parse(cam1.values_json), SPECIES: 'Oleria gunilla', CAM_ID: 'CAM9' }), cam1.id);
  const change = specimenChanges(store, { ids: cam1.id, cams: 'CAM1' });
  assert.deepEqual(new Set(change.ids), new Set([cam1.id, a0a]));
  assert.deepEqual(change.rows, [[cam1.id, 'CAM9', 'Oleria gunilla', 'female', 'cam']]);
  // The page's index with the change put in is the server's.
  const touched = new Set(change.ids);
  const sorted = rows => rows.map(r => JSON.stringify(r)).sort();
  assert.deepEqual(sorted([...JSON.parse(before.text).filter(r => !touched.has(r[0])), ...change.rows]), sorted(specimenIndex(store)));
  assert.notEqual(specimenAnswer(store).etag, before.etag);
  store.close();
});
