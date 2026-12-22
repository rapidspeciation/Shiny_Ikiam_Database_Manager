// The Escáner tab on the server (server/scans.mjs): saved scans, the workbook's tubes, a scan's .xlsx, its racks as a
// deposit proposal, and the assistant's scan_get and rack_from_scan.
import test from 'node:test';
import assert from 'node:assert/strict';
import { randomUUID } from 'node:crypto';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { inflateRawSync } from 'node:zlib';
import { createApp } from '../server/index.mjs';
import { createAssistantHost } from '../server/assistant-host.mjs';
import { mcpTools } from '../server/assistant.mjs';
import { setPasswordHashCost } from '../server/auth.mjs';
import { depositState, lookupTubes, tubeSheet, turnWells } from '../server/rack-deposit.mjs';
import { WELLS, fillOrder } from '../server/rack-reader.mjs';
import { createRackTools, reportFile } from '../server/rack-tools.mjs';
import { SCAN_ID, SCAN_TOOL_NAMES, cleanDoc, findScan, lookupBatch, putScanRacks, scanGet, scanToReading, tubeIndex } from '../server/scans.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { Store } from '../server/store.mjs';
import { addToken, addUser, mcpClient } from './helpers/assistant.mjs';
import { RACK_PHOTO, rackReading } from './helpers/rack-reading.mjs';

setPasswordHashCost(16);

const SHEET = tubeSheet();
const RACK = 'FK00274230';
const tubeAt = well => `FS${50849233 + fillOrder(well)}`;
const SPECIES = 'Ithomia <salapia> & "derasa"';
const seed = () => ({
  Collection_data: [{ row: 2, values: { CAM_ID: 'CAM079877', SPECIES, Sex: 'male', Tube_1_id: 'FS50849233', Tube_1_tissue: 'THORAX' } }],
  Insectary_data: [
    { row: 2, values: { Insectary_ID: 'A0A', CAM_ID: 'CAM000002', SPECIES: 'Oleria onega', Sex: 'female', Tube_1_id: tubeAt('B1') } },
    // One tube on two animals: neither is picked.
    { row: 3, values: { Insectary_ID: 'A1A', SPECIES: 'Oleria onega', Sex: 'female', Tube_1_id: 'FS70000001' } },
    { row: 4, values: { Insectary_ID: 'A2A', SPECIES: 'Oleria onega', Sex: 'male', Tube_1_id: 'fs70000001' } },
  ],
  [SHEET]: [
    { row: 2, values: { Sort: 10, Tube_ID: tubeAt('B1'), Rack_ID: RACK, Tube_location: 'B1' } },
    { row: 3, values: { Sort: 11, Tube_ID: tubeAt('C1'), Rack_ID: 'FK00999999', Tube_location: 'E5' } },
    { row: 4, values: { Sort: 12, Tube_ID: 'FS80000001', Rack_ID: 'FK00999999', Tube_location: 'A1' } },
    { row: 5, values: { Sort: 13, Tube_ID: 'FS80000001', Rack_ID: 'FK00888888', Tube_location: 'B2' } },
  ],
});
const makeStore = async (config = { localMode: true }) => {
  const store = new Store(config, { sheets: new LocalSheets(seed()) });
  await store.sync({ sheets: Object.keys(seed()) });
  return store;
};

/** A confirmed rack: `wells` read, the rest said empty (`open`: neither). */
const rackSection = (wells, { open = [], ...more } = {}) => ({
  kind: 'rack',
  rackId: RACK,
  order: 'columns',
  orientation: 'confirmed',
  codeSeen: true,
  cells: Object.fromEntries(WELLS.filter(w => !open.includes(w)).map(w => [w, wells.includes(w) ? { id: tubeAt(w), by: 'rack' } : { empty: true, by: 'typed' }])),
  ...more,
});
const FIELDS = { estanteria: '2', fila_de_rack: '1', caja: '3' };
const list = (n, from = 60000000) => ({ kind: 'list', name: 'Sueltos', items: Array.from({ length: n }, (_, k) => ({ id: `FS${from + k}`, by: 'side' })) });

/** The files of an .xlsx, by name. */
function unzip(buf) {
  const out = {};
  for (let at = 0; buf.readUInt32LE(at) === 0x04034b50; ) {
    const size = buf.readUInt32LE(at + 18);
    const name = buf.readUInt16LE(at + 26);
    const from = at + 30 + name + buf.readUInt16LE(at + 28);
    out[buf.subarray(at + 30, at + 30 + name).toString()] = inflateRawSync(buf.subarray(from, from + size)).toString('utf8');
    at = from + size;
  }
  return out;
}
/** A sheet's rows as { A: value … }. */
const cellsOf = xml =>
  [...xml.matchAll(/<row [^>]*>(.*?)<\/row>/gs)].map(([, row]) =>
    Object.fromEntries([...row.matchAll(/<c r="([A-Z]+)\d+"[^>]*>(?:<is><t[^>]*>(.*?)<\/t><\/is>|<v>(.*?)<\/v>)<\/c>/gs)].map(m => [m[1], m[2] ?? Number(m[3])])),
  );

/** The app with an admin, two editors (ana, beto) and an observer: `as.ana(method, path, body)`. */
async function app(t) {
  const store = await makeStore();
  const rackReportsDir = mkdtempSync(join(tmpdir(), 'scans-reports-'));
  const server = await createApp(
    { localMode: true, secureCookies: false, setupToken: 'test-setup-secret', syncIntervalMs: 0, rackReportsDir, publicUrl: 'https://app.test' },
    { store, skipInitialSync: true },
  );
  t.after(() => server.close());
  const { port } = await server.listen(0, '127.0.0.1');
  const call = async (session, method, path, body, headers = {}) => {
    const response = await fetch(`http://127.0.0.1:${port}/ithomiini/api${path}`, {
      method,
      headers: { 'content-type': 'application/json', ...(session ? { cookie: session.cookie, 'x-csrf-token': session.csrf } : {}), ...headers },
      body: method === 'GET' ? undefined : JSON.stringify(body ?? {}),
    });
    const raw = Buffer.from(await response.arrayBuffer());
    const isJson = (response.headers.get('content-type') ?? '').startsWith('application/json');
    return { status: response.status, headers: response.headers, raw, body: isJson && raw.length ? JSON.parse(raw) : null };
  };
  const session = answer => ({ cookie: answer.headers.get('set-cookie').split(';')[0], csrf: answer.body.csrf });
  const boss = session(await call(null, 'POST', '/auth/setup', { requestId: randomUUID(), token: 'test-setup-secret', username: 'boss', password: 'secret1', displayName: 'Boss' }));
  const as = { visitor: (...a) => call(null, ...a), boss: (...a) => call(boss, ...a) };
  const ids = {};
  for (const [name, role] of [['ana', 'editor'], ['beto', 'editor'], ['olga', 'observer']]) {
    ids[name] = (await as.boss('POST', '/admin/users', { requestId: randomUUID(), username: name, password: 'secret1', role, displayName: `${name} P.` })).body.user.id;
    const signed = session(await call(null, 'POST', '/auth/login', { username: name, password: 'secret1' }));
    as[name] = (...a) => call(signed, ...a);
    if (name === 'ana') as.noCsrf = (...a) => call({ cookie: signed.cookie, csrf: 'no' }, ...a);
  }
  return { store, as, ids, rackReportsDir };
}

test('lookupTubes: the Insectary ID, and every place of a tube on two rows; the older fields as they were', async () => {
  const store = await makeStore();
  const out = lookupTubes(store, [tubeAt('B1').toLowerCase(), 'FS80000001', 'FS70000001', 'FS99999999']);
  const by = Object.fromEntries(out.tubes.map(t => [t.tube_id, t]));
  const [row] = by[tubeAt('B1')].rows;
  assert.deepEqual([row.sheet, row.row, row.field, row.cam_id, row.insectary_id, row.species, row.sex], ['Insectary_data', 2, 'Tube_1_id', 'CAM000002', 'A0A', 'Oleria onega', 'female']);
  assert.deepEqual(by[tubeAt('B1')].location, { rack: RACK, well: 'B1', sheet: SHEET });
  assert.deepEqual(by.FS80000001.locations, [
    { rack: 'FK00999999', well: 'A1', sheet: SHEET, row: 4 },
    { rack: 'FK00888888', well: 'B2', sheet: SHEET, row: 5 },
  ]);
  assert.deepEqual(by.FS80000001.location, { rack: 'FK00999999', well: 'A1', sheet: SHEET }, 'the first row');
  assert.deepEqual(by.FS70000001.rows.map(r => r.insectary_id).sort(), ['A1A', 'A2A']);
  assert.deepEqual(by.FS70000001.locations, []);
  assert.equal('location' in by.FS70000001, false);
  assert.deepEqual([out.asked, out.found, out.not_found], [4, 2, ['FS80000001', 'FS99999999']]);
  store.close();
});

test('turnWells: the wells said empty turn with the rack, as set and moves do', () => {
  const entry = { set: { A1: 'FS50849233' }, moves: [{ tube: 'FS1', from: 'A12', to: 'B2' }], empty: ['A1', 'C4'] };
  turnWells(entry);
  assert.deepEqual(entry, { set: { H12: 'FS50849233' }, moves: [{ tube: 'FS1', from: 'H1', to: 'G11' }], empty: ['H12', 'F9'] });
  const none = { set: { A1: null } };
  turnWells(none);
  assert.equal('empty' in none, false);
});

test('a scan as a reading: every well back where it was, the code at 0,0, and turned with the rack', async () => {
  const store = await makeStore();
  const section = cleanDoc({ sections: [rackSection(['A1', 'B1', 'H12'])] }).sections[0];
  const reading = scanToReading(section);
  assert.equal(reading.mapping, 'm1');
  assert.deepEqual(reading.code_corner, [0, 0]);
  assert.deepEqual(reading.frame_cells, { '11,0': tubeAt('A1'), '11,1': tubeAt('B1'), '0,7': tubeAt('H12') });
  assert.deepEqual([reading.conflicts, reading.photos, reading.orientation.assumed], [[], [], false]);
  const entry = { reading: 'x', confirmed: true, empty: WELLS.filter(w => !reading.wells[w]) };
  const [rack] = depositState(store, { racks: [entry] }, () => reading).deposit.racks;
  assert.deepEqual(rack.code_options, ['A12', 'H1']);
  assert.equal(rack.code_beside, 'A12');
  assert.deepEqual([rack.missing, rack.wells.A1.t, rack.wells.H12.t], [[], tubeAt('A1'), tubeAt('H12')]);
  const turned = structuredClone(entry);
  turnWells(turned);
  const [other] = depositState(store, { racks: [{ ...turned, code_beside: 'H1' }] }, () => reading).deposit.racks;
  assert.deepEqual([other.missing, other.wells.H12.t, other.wells.A1.t], [[], tubeAt('A1'), tubeAt('H12')], 'no tube lost, no well open');
  // The code confirmed beside H1: said so, the wells still as the person confirmed them.
  const h1 = scanToReading({ ...section, codeBeside: 'H1' });
  const [beside] = depositState(store, { racks: [entry] }, () => h1).deposit.racks;
  assert.deepEqual([beside.code_beside, beside.wells.A1.t], ['H1', tubeAt('A1')]);
  assert.equal(scanToReading({ ...section, codeSeen: false }).code_corner, null);
  for (const orientation of ['assumed', 'relative']) assert.equal(scanToReading({ ...section, orientation }), null);
  // Read two ways and not settled: left open, never guessed.
  const rival = scanToReading({ ...section, cells: { ...section.cells, A1: { id: tubeAt('A1'), rivals: ['FS11111111'] } } });
  assert.equal(rival.wells.A1, undefined);
  store.close();
});

test('a FluidX rack confirmed by its code at H12: kept so, its proposal and its Anexo1 with every tube on its well', async t => {
  const { as, rackReportsDir } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  const saved = await as.ana('PUT', url, { doc: { sections: [rackSection(['A1', 'H12'], { ...FIELDS, codeBeside: 'H12', byCode: true })] } });
  const [kept] = saved.body.scan.doc.sections;
  assert.deepEqual([kept.orientation, kept.codeBeside, kept.byCode], ['confirmed', 'H12', true]);
  assert.equal('byCode' in cleanDoc({ sections: [{ ...kept, orientation: 'assumed' }] }).sections[0], false);
  const reading = scanToReading(kept);
  assert.deepEqual([reading.code_corner, reading.orientation.rack_code_beside], [[0, 7], 'H12']);

  const made = await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q', responsable: 'Ana P.' });
  assert.equal(made.status, 201, JSON.stringify(made.body));
  const [rack] = made.body.deposit.racks;
  assert.deepEqual([rack.code_beside, rack.code_options, rack.assumed, rack.problems], ['H12', ['H12', 'A1'], false, []]);
  assert.deepEqual([rack.wells.A1.t, rack.wells.H12.t], [tubeAt('A1'), tubeAt('H12')]);
  const turned = await as.ana('POST', `/chat/proposals/${made.body.proposal_id}/rack`, { racks: [{ rack: '1', code_beside: 'A1' }] });
  assert.equal(turned.body.proposal.deposit.racks[0].wells.H12.t, tubeAt('A1'));

  const sheet = await as.ana('POST', `${url}/xlsx`, { kind: 'anexo1', responsable: 'Ana P.' });
  assert.equal(sheet.status, 200, JSON.stringify(sheet.body));
  const [, token, file] = /rack-reports\/([a-f0-9]{24})\/(.+?)$/.exec(sheet.body.download);
  const rows = cellsOf(unzip(readFileSync(join(rackReportsDir, token, file)))['xl/worksheets/sheet1.xml']);
  assert.deepEqual([rows[2].G, rows[9].R], [tubeAt('A1'), tubeAt('H12')]);
});

test('a scan document: IDs tidied, unknown keys left out, what is wrong refused', () => {
  const doc = cleanDoc({ junk: 1, sections: [{ kind: 'rack', rackId: 'fk00274230', orientation: 'confirmed', codeSeen: true, wells: { a1: ' fs50849233 ' }, empty: ['B01'], photo: 'x' }, { kind: 'list', items: ['fs60000010', { divider: 'FK00000001' }] }] });
  assert.deepEqual(doc.sections[0], { kind: 'rack', rackId: RACK, order: 'columns', orientation: 'confirmed', codeSeen: true, cells: { A1: { id: 'FS50849233' }, B1: { id: null, empty: true } } });
  assert.deepEqual(doc.sections[1].items, [{ id: 'FS60000010' }, { divider: 'FK00000001' }]);
  assert.deepEqual(cleanDoc(doc), doc, 'saved again as it is');
  const rack = more => ({ sections: [{ kind: 'rack', orientation: 'confirmed', ...more }] });
  const refused = [
    [null, /formato/],
    [{ sections: [{ kind: 'other' }] }, /kind/],
    [rack({ cells: { A1: { id: 'FS50849233', empty: true } } }), /A1 no puede tener un tubo y estar vacío/],
    [rack({ wells: { A1: 'FS50849233' }, empty: ['a1'] }), /A1 no puede tener un tubo y estar vacío/],
    [rack({ cells: { J1: { id: 'FS50849233' } } }), /J1/],
    [rack({ cells: { A1: 'FS50849233', a01: 'FS50849234' } }), /A1/],
    [rack({ cells: { A1: 'hello' } }), /hello no es un ID de tubo/],
    [rack({ orientation: 'relative', cells: { '12,0': 'FS50849233' } }), /12,0/],
    [{ sections: Array.from({ length: 21 }, () => ({ kind: 'rack' })) }, /20 racks/],
    [{ sections: [list(1500), list(501, 61000000)] }, /2000 tubos/],
    [{ sections: [{ kind: 'list', items: [], name: 'x'.repeat(520 * 1024) }] }, /512 KB/],
  ];
  for (const [bad, why] of refused) assert.throws(() => cleanDoc(bad), e => why.test(e.message) && [400, 413].includes(e.status) && !!e.messageMsg, String(why));
  for (const id of ['ESC-7K3M9Q', 'ESC-ZZZZZZ']) assert.ok(SCAN_ID.test(id));
  for (const id of ['ESC-7K3M9', 'ESC-7K3M9O', 'ESC-7K3M9I', 'ESC-0K3M9Q', 'ESC-1K3M9Q', 'esc-7k3m9q']) assert.ok(!SCAN_ID.test(id), id);
});

test('saved scans over HTTP: made, read by the team, changed by their owner or an admin, a stale revision refused', async t => {
  const { as, ids } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  const doc = { sections: [rackSection(['A1', 'B1']), list(3)] };
  assert.equal((await as.visitor('GET', '/scans')).status, 401);
  assert.equal((await as.noCsrf('PUT', url, { doc })).status, 403);
  assert.equal((await as.ana('GET', url)).status, 404);
  assert.equal((await as.ana('PUT', '/scans/ESC-7K3M9O', { doc })).status, 400);
  assert.equal((await as.ana('PUT', url, { doc: { sections: 'x' } })).body.error.code, 'INVALID_SCAN');

  const made = await as.ana('PUT', url, { doc });
  assert.equal(made.status, 201, JSON.stringify(made.body));
  assert.deepEqual([made.body.scan.rev, made.body.scan.owner_id, made.body.scan.owner_name, made.body.scan.name], [1, ids.ana, 'ana P.', `${RACK}, Sueltos`]);
  // The same save sent again (its answer lost) makes nothing new.
  assert.equal((await as.ana('PUT', url, { doc })).body.scan.rev, 1);
  const second = await as.ana('PUT', url, { rev: 1, name: 'Rack de Ana', doc: { sections: [rackSection(['A1'])] } });
  assert.deepEqual([second.status, second.body.scan.rev, second.body.scan.name], [200, 2, 'Rack de Ana']);
  const stale = await as.ana('PUT', url, { rev: 1, doc });
  assert.equal(stale.status, 409);
  assert.deepEqual([stale.body.error.code, stale.body.server.rev, stale.body.error.details.server.rev], ['CONFLICT', 2, 2]);
  assert.equal((await as.ana('PUT', url, { doc })).status, 409, 'without a revision an existing scan is not replaced');

  const read = await as.olga('GET', url);
  assert.equal(read.status, 200);
  assert.equal(read.headers.get('cache-control'), 'private, no-store');
  assert.equal(read.body.scan.doc.sections[0].cells.A1.id, tubeAt('A1'));
  assert.equal((await as.beto('PUT', url, { rev: 2, doc })).status, 403);
  assert.equal((await as.beto('DELETE', url)).status, 403);
  const admin = await as.boss('PUT', url, { rev: 2, doc });
  assert.deepEqual([admin.status, admin.body.scan.rev, admin.body.scan.owner_id, admin.body.scan.name], [200, 3, ids.ana, 'Rack de Ana'], 'still Ana’s');

  assert.equal((await as.olga('PUT', '/scans/ESC-222222', { doc: { sections: [list(2)] } })).status, 201, 'anyone signed in scans');
  await as.ana('PUT', '/scans/ESC-333333', { doc: { sections: [list(2)] } });
  const mine = (await as.ana('GET', '/scans')).body.scans;
  assert.deepEqual(mine.map(s => [s.id, s.kind, s.rev]), [['ESC-333333', 'list', 1], ['ESC-7K3M9Q', 'mixed', 3]]);
  assert.deepEqual(mine[1].counts, { racks: 1, lists: 1, tubes: 5, empty: 94 });
  assert.equal('doc' in mine[0], false);
  assert.deepEqual((await as.ana('DELETE', url)).body, { ok: true });
  assert.equal((await as.ana('GET', url)).status, 404);
});

test('the tubes: all of them with an ETag, and some looked up, those without a row too', async t => {
  const { as, store } = await app(t);
  const all = await as.olga('GET', '/scans/tubes');
  assert.equal(all.status, 200);
  assert.ok(all.body.workbook_revision && all.body.synced_at);
  assert.deepEqual(all.body.tubes[tubeAt('B1')], { cam: 'CAM000002', ins: 'A0A', sp: 'Oleria onega', sex: 'female', tissue: null, medium: null, rack: RACK, well: 'B1' });
  assert.equal(all.body.tubes['FS50849233'].tissue, 'THORAX');
  // On two rows: what they agree on, how many they are; on two places: said.
  assert.deepEqual(all.body.tubes.FS70000001, { cam: null, ins: null, sp: 'Oleria onega', sex: null, tissue: null, medium: null, rack: null, well: null, multi: 2 });
  assert.equal(all.body.tubes.FS80000001.loc_conflict, true);
  assert.equal(Object.keys(all.body.tubes).length, 5);
  const etag = all.headers.get('etag');
  assert.equal((await as.olga('GET', '/scans/tubes', null, { 'if-none-match': etag })).status, 304);
  // A row changed: the index follows.
  store.db.prepare("UPDATE records SET values_json = json_set(values_json, '$.Sex', 'male'), version = version + 1 WHERE sheet = 'Insectary_data' AND row_num = 2").run();
  assert.equal(tubeIndex(store).tubes[tubeAt('B1')].sex, 'male');
  assert.equal((await as.olga('GET', '/scans/tubes', null, { 'if-none-match': etag })).status, 200);

  const some = await as.olga('POST', '/scans/lookup', { ids: ['fs50849233', 'FS80000001', 'FS99999999'] });
  assert.equal(some.status, 200);
  assert.deepEqual(Object.keys(some.body.results), ['FS50849233', 'FS80000001', 'FS99999999']);
  assert.equal(some.body.results.FS50849233.rows[0].cam_id, 'CAM079877');
  assert.equal(some.body.results.FS80000001.locations.length, 2);
  assert.deepEqual(some.body.results.FS99999999, { tube_id: 'FS99999999', found: false, rows: [], locations: [] });
  for (const ids of [undefined, [], Array.from({ length: 501 }, (_, k) => `FS${60000000 + k}`)]) assert.equal((await as.olga('POST', '/scans/lookup', { ids })).status, 400);
  assert.equal(Object.keys(lookupBatch(store, Array.from({ length: 500 }, (_, k) => `FS${60000000 + k}`)).results).length, 500);
});

test('the list .xlsx: 336 tubes in order with what the workbook has of them, special characters kept, for its maker', async t => {
  const { as, rackReportsDir, ids } = await app(t);
  const items = [{ divider: 'FK00000007' }, { id: 'FS50849233' }, { id: 'FS70000001' }, { id: 'FS80000001' }, ...list(333).items];
  await as.ana('PUT', '/scans/ESC-7K3M9Q', { name: 'Ñandú <1> & "2"', doc: { sections: [{ kind: 'list', items }] } });
  const made = await as.olga('POST', '/scans/ESC-7K3M9Q/xlsx', { kind: 'list' });
  assert.equal(made.status, 200, JSON.stringify(made.body));
  assert.match(made.body.file, /^Lista-tubos-\d{4}-\d\d-\d\d-ESC-7K3M9Q\.xlsx$/);
  assert.equal(made.body.markdown, `[${made.body.file}](${made.body.download})`);
  const path = new URL(made.body.download).pathname.replace(/^.*\/api/, '');
  assert.ok(reportFile(rackReportsDir, path.split('/')[2], made.body.file, { id: ids.olga }));
  assert.equal((await as.beto('GET', path)).status, 404, 'only its maker or an admin');
  const file = await as.olga('GET', path);
  assert.equal(file.status, 200);
  const parts = unzip(file.raw);
  assert.match(parts['xl/workbook.xml'], /name="Lista".*name="Léeme"/s);
  assert.ok(parts['xl/worksheets/sheet2.xml'].includes('Ñandú &lt;1&gt; &amp; &quot;2&quot;'));
  const [header, ...rows] = cellsOf(parts['xl/worksheets/sheet1.xml']);
  assert.deepEqual(Object.values(header), ['Orden', 'Rack', 'Pocillo', 'Tubo', 'CAM', 'Insectario', 'Especie', 'Sexo', 'Tejido', 'Medio', 'Ubicación actual', 'Estado', 'Consultado']);
  assert.equal(rows.length, 336);
  assert.deepEqual(rows.map(r => r.A), Array.from({ length: 336 }, (_, k) => k + 1));
  assert.deepEqual([rows[0].B, rows[0].D, rows[0].E, rows[0].G, rows[0].L], ['FK00000007', 'FS50849233', 'CAM079877', 'Ithomia &lt;salapia&gt; &amp; &quot;derasa&quot;', 'En el libro']);
  assert.ok(rows[0].M, 'when it was looked up');
  assert.deepEqual([rows[1].F, rows[1].L], ['A1A | A2A', 'En 2 filas del libro']);
  assert.deepEqual([rows[2].K, rows[2].L], ['FK00999999 A1 | FK00888888 B2', 'Solo en la hoja de tubos; varias ubicaciones en la hoja']);
  assert.deepEqual([rows[335].D, rows[335].L], ['FS60000332', 'Sin fila en el libro']);
  assert.equal((await as.olga('POST', '/scans/ESC-7K3M9Q/xlsx', { kind: 'other' })).status, 400);
  assert.equal((await as.olga('POST', '/scans/ESC-7K3M9Q/xlsx', { kind: 'list', sectionIndex: 4 })).status, 400);
  assert.equal((await as.olga('POST', '/scans/ESC-7K3M9Q/xlsx', { kind: 'anexo1' })).status, 400, 'no rack in it');
});

test('the Anexo1 .xlsx: refused while a well, a field or the orientation is missing; then the tubes on their wells', async t => {
  const { as } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  let rev = 0;
  const put = async section => assert.ok((rev = (await as.ana('PUT', url, { rev, doc: { sections: [list(2), section] } })).body.scan.rev));
  const make = body => as.ana('POST', `${url}/xlsx`, { kind: 'anexo1', ...body });
  await put(rackSection(['A1', 'B1'], { open: ['C1'] }));
  const open = await make({ fields: FIELDS });
  assert.equal(open.status, 400);
  assert.equal(open.body.error.code, 'NOT_READY');
  assert.ok(open.body.problems.some(p => /no tube for C1/.test(p)), open.body.problems.join());
  assert.ok(open.body.error.details.issues.some(i => i.section === 1 && i.message === `${RACK}: sin tubo ni marcados como vacíos: C1` && i.messageMsg));
  await put(rackSection(['A1', 'B1']));
  assert.ok((await make({})).body.problems.some(p => /estanteria, fila_de_rack, caja not given/.test(p)));
  const made = await make({ sectionIndex: 1, fields: { ...FIELDS, responsable: 'José & <Ana>' } });
  assert.equal(made.status, 200, JSON.stringify(made.body));
  assert.match(made.body.file, new RegExp(`^Anexo1-deposito-.*-${RACK}\\.xlsx$`));
  const file = await as.ana('GET', new URL(made.body.download).pathname.replace(/^.*\/api/, ''));
  const parts = unzip(file.raw);
  assert.ok(parts['xl/workbook.xml'].includes(`Caja ${RACK} (8x12)`));
  const rows = cellsOf(parts['xl/worksheets/sheet1.xml']);
  assert.equal(rows[0].A, 'Responsable: José &amp; &lt;Ana&gt;');
  assert.deepEqual([rows[2].A, rows[2].B, rows[2].C, rows[2].E, rows[2].G, rows[3].G, rows[4].G], ['LBI062', '2', RACK, 3, tubeAt('A1'), tubeAt('B1'), undefined]);
  // Not confirmed, or a well read two ways: never put on paper.
  await put(rackSection(['A1', 'B1'], { orientation: 'assumed', ...FIELDS }));
  assert.match((await make({})).body.problems.join(), /falta confirmar la orientación/);
  const rival = rackSection(['A1', 'B1'], FIELDS);
  rival.cells.A1.rivals = ['FS11111111'];
  await put(rival);
  assert.match((await make({})).body.problems.join(), /A1: se leyeron varios tubos/);
  // Set by the person, or marked empty, and the camera read another tube there: still to settle.
  rival.cells.A1.locked = true;
  await put(rival);
  assert.match((await make({})).body.problems.join(), /A1: se leyeron varios tubos/);
  delete rival.cells.A1.rivals;
  rival.cells.C1 = { empty: true, locked: true, rivals: ['FS77779999'] };
  await put(rival);
  const empty = await make({});
  assert.equal(empty.status, 400);
  assert.match(empty.body.problems.join(), /C1: está marcado vacío pero se leyó FS77779999/);
  delete rival.cells.C1.rivals;
  await put(rival);
  assert.equal((await make({})).status, 200, 'settled by the person');
});

test('a well in conflict: no proposal until it is settled, and said in the list .xlsx and to the assistant', async t => {
  const { as, store } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  const section = rackSection(['A1', 'B1'], FIELDS);
  section.cells.A1 = { id: tubeAt('A1'), locked: true, rivals: ['FS11111111'] };
  section.cells.C1 = { empty: true, locked: true, rivals: ['FS77779999'] };
  await as.ana('PUT', url, { doc: { sections: [section] } });
  const refused = await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' });
  assert.equal(refused.status, 409);
  assert.match(refused.body.error.message, /pocillos en conflicto/);
  assert.deepEqual(refused.body.error.details.issues.map(i => i.message), [
    `${RACK} A1: se leyeron varios tubos (${tubeAt('A1')}, FS11111111), elige cuál es`,
    `${RACK} C1: está marcado vacío pero se leyó FS77779999, elige cuál es`,
  ]);
  assert.equal(store.db.prepare('SELECT count(*) n FROM ai_proposals').get().n, 0);
  const made = await as.ana('POST', `${url}/xlsx`, { kind: 'list' });
  const file = await as.ana('GET', new URL(made.body.download).pathname.replace(/^.*\/api/, ''));
  const [, ...rows] = cellsOf(unzip(file.raw)['xl/worksheets/sheet1.xml']);
  assert.deepEqual(rows.map(r => [r.C, r.D]), [['A1', tubeAt('A1')], ['B1', tubeAt('B1')], ['C1', 'FS77779999']]);
  assert.match(rows[0].L, /conflicto: también se leyó FS11111111/);
  assert.doesNotMatch(rows[1].L, /conflicto/);
  assert.match(rows[2].L, /conflicto: marcado vacío, pero se leyó este tubo/);
  assert.deepEqual(scanGet(store, { scan: 'ESC-7K3M9Q' }).sections[0].to_settle, { A1: [tubeAt('A1'), 'FS11111111'], C1: ['FS77779999'] });
  section.cells.A1 = { id: tubeAt('A1'), locked: true };
  section.cells.C1 = { empty: true, locked: true };
  await as.ana('PUT', url, { rev: 1, doc: { sections: [section] } });
  assert.equal((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' })).status, 201);
});

test('a scan proposed again: its racks as it has them now, the others of the proposal as they were', async t => {
  const { as } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  const [A, B, C, OTHER] = ['FK00000001', 'FK00000002', 'FK00000003', 'FK00000009'];
  const rack = (rackId, n, more = {}) => ({ kind: 'rack', rackId, orientation: 'confirmed', codeSeen: true, wells: { A1: `FS6100000${n}` }, ...more });
  let rev = 0;
  const propose = async sections => {
    const saved = await as.ana('PUT', url, { rev, doc: { sections } });
    rev = saved.body.scan.rev;
    const out = await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q', expected_rev: rev });
    assert.ok([200, 201].includes(out.status), JSON.stringify(out.body));
    return out.body;
  };
  const shown = body => body.deposit.racks.map(r => [r.rack_id, r.wells.A1.t]);

  const first = await propose([rack(A, 1, { estanteria: '1', caja: '4' }), rack(B, 2)]);
  assert.deepEqual(shown(first), [[A, 'FS61000001'], [B, 'FS61000002']]);
  // A teammate's scan adds its rack to the same proposal.
  await as.beto('PUT', '/scans/ESC-222222', { doc: { sections: [rack(OTHER, 9, { estanteria: '7' })] } });
  await as.beto('POST', '/chat/proposals/from-scan', { scan: 'ESC-222222', proposalId: first.proposal_id });

  // B deleted in the scan: gone from the proposal, and said.
  const without = await propose([rack(A, 1, { estanteria: '1' })]);
  assert.equal(without.proposal_id, first.proposal_id);
  assert.deepEqual(shown(without), [[A, 'FS61000001'], [OTHER, 'FS61000009']]);
  assert.ok(without.issues.some(i => i.message === `${B} ya no está en el escaneo: se quitó de la propuesta`));

  // The shelf corrected; what the scan leaves blank stays.
  const moved = await propose([rack(A, 1, { estanteria: '9' })]);
  assert.deepEqual([moved.deposit.racks[0].estanteria, moved.deposit.racks[0].caja], ['9', '4']);

  // Its code corrected: the same rack, not one more.
  const renamed = await propose([rack(C, 1, { estanteria: '9' })]);
  assert.deepEqual(shown(renamed), [[C, 'FS61000001'], [OTHER, 'FS61000009']]);
  assert.deepEqual([renamed.deposit.racks[0].caja, renamed.deposit.racks[1].estanteria], ['4', '7']);

  // Not confirmed any more: what the proposal had stays, and it says why.
  const open = await propose([rack(C, 5, { orientation: 'assumed' }), rack(B, 2)]);
  assert.deepEqual(shown(open), [[C, 'FS61000001'], [OTHER, 'FS61000009'], [B, 'FS61000002']]);
  assert.ok(open.issues.some(i => i.message === `${C}: falta confirmar la orientación`));
});

test('putScanRacks: by its key a section is the same one whatever its place or code; a rack from photos is not doubled', () => {
  const doc = sections => ({ id: 'ESC-7K3M9Q', doc_json: JSON.stringify(cleanDoc({ sections })) });
  const section = (key, rackId) => ({ kind: 'rack', key, rackId, orientation: 'confirmed', cells: {} });
  const entry = (n, key, rack_id, more) => ({ reading: `r${n}`, rack_id, scan: { id: 'ESC-7K3M9Q', section: n, key }, ...more });
  assert.equal(cleanDoc({ sections: [section('AAAA2222', 'FK1')] }).sections[0].key, 'AAAA2222');
  assert.equal('key' in cleanDoc({ sections: [section('<b>', 'FK1')] }).sections[0], false);
  const there = [entry(0, 'AAAA2222', 'FK1', { set: { A1: 'FS1' } }), entry(1, 'BBBB2222', 'FK2', { set: { B1: 'FS2' }, estanteria: '3' })];
  // The first removed, the second now first and with another code: its own changes, not the removed one's.
  const one = putScanRacks(there, doc([section('BBBB2222', 'FK5')]), [entry(0, 'BBBB2222', 'FK5')]);
  assert.deepEqual(one.racks, [entry(0, 'BBBB2222', 'FK5', { set: { B1: 'FS2' }, estanteria: '3' })]);
  assert.deepEqual(one.gone, [there[0]]);
  // Its code corrected to that of a rack already there from photos: one rack.
  const photos = { reading: 'p', rack_id: 'FK5', photos: ['a.jpg'], caja: '8' };
  const two = putScanRacks([there[0], photos], doc([section('AAAA2222', 'FK5')]), [entry(0, 'AAAA2222', 'FK5')]);
  assert.deepEqual(two.racks, [entry(0, 'AAAA2222', 'FK5', { caja: '8' })]);
});

test('an .xlsx or a proposal of a revision that is not the saved one any more: refused with the saved one, nothing made', async t => {
  const { as, store } = await app(t);
  const url = '/scans/ESC-7K3M9Q';
  await as.ana('PUT', url, { doc: { sections: [rackSection(['A1'], FIELDS)] } });
  await as.ana('PUT', url, { rev: 1, doc: { sections: [rackSection(['A1', 'B1'], FIELDS)] } });
  for (const [path, body] of [[`${url}/xlsx`, { kind: 'list' }], [`${url}/xlsx`, { kind: 'anexo1' }], ['/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' }]]) {
    const stale = await as.ana('POST', path, { ...body, expected_rev: 1 });
    assert.equal(stale.status, 409, path);
    assert.deepEqual([stale.body.error.code, stale.body.server.rev, stale.body.error.details.server.doc.sections[0].cells.B1.id], ['CONFLICT', 2, tubeAt('B1')]);
  }
  assert.equal(store.db.prepare('SELECT count(*) n FROM ai_proposals').get().n, 0);
  assert.equal((await as.ana('POST', `${url}/xlsx`, { kind: 'list', expected_rev: 2 })).status, 200);
  assert.equal((await as.ana('POST', `${url}/xlsx`, { kind: 'list' })).status, 200, 'optional');
  assert.equal((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q', expected_rev: 2 })).status, 201);
});

test('from-scan: the same deposit as the photo of that rack, the person’s own proposal, once per scan, editors only', async t => {
  const { as, store, ids } = await app(t);
  // The rack read from Franz's photo, through rack_read_photos.
  const home = mkdtempSync(join(tmpdir(), 'scans-t3-'));
  mkdirSync(join(home, 'userdata', 'attachments'), { recursive: true });
  copyFileSync(RACK_PHOTO, join(home, 'userdata', 'attachments', 'thread-1-rack.jpg'));
  const tools = createRackTools({ store, config: { t3: { home }, rackReportsDir: mkdtempSync(join(tmpdir(), 'scans-photo-')) }, readPhoto: () => rackReading() });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, { id: 'u' });
  const photo = tools.state({ racks: [{ reading: read.reading, confirmed: true }] }, { id: 'u' });

  const url = '/scans/ESC-7K3M9Q';
  const section = { kind: 'rack', rackId: RACK, orientation: 'confirmed', codeSeen: true, cells: Object.fromEntries(Object.entries(read.wells).map(([w, id]) => [w, { id, by: 'rack' }])) };
  await as.ana('PUT', url, { doc: { sections: [section, list(2), { ...section, rackId: 'FK00000002', orientation: 'assumed', cells: {} }] } });
  assert.equal((await as.olga('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' })).status, 403);
  assert.equal((await as.visitor('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' })).status, 401);
  assert.equal((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-222222' })).status, 404);
  const before = store.db.prepare('SELECT count(*) n FROM actions').get().n;

  const made = await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q', responsable: 'Ana P.', batch: 'B7' });
  assert.equal(made.status, 201, JSON.stringify(made.body));
  const [rack] = made.body.deposit.racks;
  const [want] = photo.deposit.racks;
  for (const key of ['rack_id', 'code_beside', 'code_options', 'wells', 'missing', 'counts', 'elsewhere', 'duplicates', 'problems', 'sheet_here']) assert.deepEqual(rack[key], want[key], key);
  assert.deepEqual(rack.need_rows.toSorted(), want.need_rows.toSorted());
  assert.equal(made.body.link, `https://app.test/#/propuestas/${made.body.proposal_id}`);
  assert.equal(made.body.deposit.responsable, 'Ana P.');
  assert.ok(made.body.issues.some(i => i.section === 2 && /FK00000002: falta confirmar la orientación/.test(i.message)));
  assert.ok(made.body.issues.some(i => i.section === 0 && /sin tubo ni marcados como vacíos/.test(i.message)));

  const row = store.db.prepare('SELECT p.*, t.title FROM ai_proposals p JOIN ai_threads t ON t.id = p.thread_id WHERE p.id = ?').get(made.body.proposal_id);
  assert.deepEqual([row.owner_id, row.title, row.last_by, row.status], [ids.ana, 'Escáner', 'person', 'pending']);
  const changes = JSON.parse(row.changes_json);
  assert.deepEqual(changes.filter(c => c.create).map(c => c.values.Tube_ID).sort(), photo.newRows.map(r => r.values.Tube_ID).sort());
  assert.ok(changes.every(c => c.note.includes('Escáner ESC-7K3M9Q') && !/fotos/.test(c.note)), changes[0].note);
  assert.equal(store.db.prepare('SELECT count(*) n FROM actions').get().n, before, 'the workbook is not written');

  // Pressed again after the scan changed: the same proposal, its fields kept.
  const edited = await as.ana('POST', `/chat/proposals/${made.body.proposal_id}/rack`, { racks: [{ rack: '1', ...FIELDS }] });
  assert.equal(edited.status, 200, JSON.stringify(edited.body));
  const [well] = read.missing.map(m => m.well);
  section.cells[well] = { empty: true };
  await as.ana('PUT', url, { rev: 1, doc: { sections: [section] } });
  const again = await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q' });
  assert.deepEqual([again.status, again.body.proposal_id, again.body.deposit.racks.length], [200, made.body.proposal_id, 1]);
  assert.deepEqual([again.body.deposit.racks[0].caja, again.body.deposit.responsable], ['3', 'Ana P.']);
  assert.ok(!again.body.deposit.racks[0].missing.includes(well));
  assert.ok(again.body.issues.some(i => /ya estaba en la propuesta/.test(i.message)));

  // A teammate puts their own scan into that proposal: read as its owner's, the first rack still there.
  await as.beto('PUT', '/scans/ESC-222222', { doc: { sections: [{ kind: 'rack', rackId: 'FK00000009', orientation: 'confirmed', codeSeen: false, wells: { A1: 'FS61000000' } }] } });
  const both = await as.beto('POST', '/chat/proposals/from-scan', { scan: 'ESC-222222', proposalId: made.body.proposal_id });
  assert.equal(both.status, 200, JSON.stringify(both.body));
  assert.deepEqual(both.body.deposit.racks.map(r => [r.rack_id, r.wells.A1?.t ?? null, r.problems]), [[RACK, read.wells.A1 ?? null, []], ['FK00000009', 'FS61000000', []]]);

  await as.ana('PUT', '/scans/ESC-333333', { doc: { sections: [list(2)] } });
  assert.equal((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-333333' })).status, 409);
  await as.ana('PUT', '/scans/ESC-444444', { doc: { sections: [section, section] } });
  assert.match((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-444444' })).body.error.message, /dos secciones/);
  store.db.prepare("UPDATE ai_proposals SET status = 'discarded'").run();
  assert.equal((await as.ana('POST', '/chat/proposals/from-scan', { scan: 'ESC-7K3M9Q', proposalId: made.body.proposal_id })).status, 409);
});

test('scan_get and rack_from_scan, in the assistant’s worker as in the app', async t => {
  const dir = mkdtempSync(join(tmpdir(), 'scans-worker-'));
  const config = { localMode: true, databasePath: join(dir, 'app.sqlite'), publicUrl: 'https://app.test' };
  const store = await makeStore(config);
  const host = createAssistantHost({ store, config });
  t.after(() => {
    host.close();
    store.close();
  });
  assert.equal(host.mode, 'worker');
  const people = { ana: addUser(store, { id: 'u-ana', username: 'ana', displayName: 'Ana' }), olga: addUser(store, { id: 'u-olga', username: 'olga', displayName: 'Olga', role: 'observer' }) };
  for (const p of Object.values(people)) addToken(store, p.id, `${p.username}-token`);
  const ana = mcpClient(host, 'ana-token');
  const olga = mcpClient(host, 'olga-token');
  const save = (id, sections) => store.saveScan({ id, owner_id: 'u-ana', owner_name: 'Ana', name: 'Prueba', doc_json: JSON.stringify(cleanDoc({ sections })) });
  save('ESC-7K3M9Q', [rackSection(['A1', 'B1', 'C1'], { open: ['D1'] }), list(336)]);
  assert.equal(findScan(store, 'Escaneo esc-7k3m9q (FK00274230, 96 tubos)')?.id, 'ESC-7K3M9Q');

  const first = await olga.call('scan_get', { scan: 'Escaneo ESC-7K3M9Q (FK00274230)' });
  assert.deepEqual([first.scan, first.total, first.offset, first.tubes.length, first.next_offset], ['ESC-7K3M9Q', 339, 0, 100, 100]);
  assert.deepEqual([first.sections[0].rack_id, first.sections[0].missing, first.sections[0].empty.length, first.sections[0].code_beside], [RACK, ['D1'], 92, 'A12']);
  assert.deepEqual(first.sections[1], { section: 2, kind: 'list', name: 'Sueltos', tubes: 336 });
  assert.deepEqual(first.tubes[1], { n: 2, section: 1, rack: RACK, well: 'B1', tube: tubeAt('B1'), cam: 'CAM000002', insectary_id: 'A0A', species: 'Oleria onega', sex: 'female', in_sheet_at: `${RACK} B1` });
  assert.deepEqual([first.lookup.tubes, first.lookup.with_row, first.lookup.without_row.count], [339, 2, 337]);
  // Page after page, every tube once and in order.
  const seen = [];
  for (let offset = 0; offset !== undefined; ) {
    const page = await ana.call('scan_get', { scan: 'ESC-7K3M9Q', offset, limit: 200 });
    seen.push(...page.tubes.map(x => x.n));
    offset = page.next_offset;
  }
  assert.deepEqual(seen, Array.from({ length: 339 }, (_, k) => k + 1));
  assert.match((await ana.call('scan_get', { scan: 'ESC-222222' })).error, /No scan with that ID/);

  assert.match((await olga.call('rack_from_scan', { scan: 'ESC-7K3M9Q' })).error, /role cannot propose/);
  const put = await ana.call('rack_from_scan', { scan: 'ESC-7K3M9Q', responsable: 'Ana P.' });
  assert.equal(put.error, undefined, put.error);
  assert.ok(put.proposalId);
  assert.equal(put.responsable, 'Ana P.');
  assert.deepEqual(put.racks[0].tubes, { new: 1, moved: 1, same: 1, check: 0, empty: 92, missing: 1 });
  assert.ok(put.ask.some(a => /no tube for D1/.test(a)));
  assert.ok(put.issues.some(i => /D1/.test(i)));
  assert.equal(store.db.prepare('SELECT last_by FROM ai_proposals WHERE id = ?').get(put.proposalId).last_by, 'ai');
  // The chat's deposit is the one rack_deposit changes; a second scan's rack joins it.
  const fields = await ana.call('rack_deposit', { racks: [{ rack: RACK, empty: ['D1'], ...FIELDS }] });
  assert.deepEqual([fields.proposalId, fields.ask], [put.proposalId, undefined]);
  save('ESC-333333', [rackSection(['A1'], { rackId: 'FK00000009', cells: { A1: { id: 'FS61000000' } } })]);
  const two = await ana.call('rack_from_scan', { scan: 'ESC-333333' });
  assert.deepEqual([two.proposalId, two.racks.map(r => r.rack)], [put.proposalId, [RACK, 'FK00000009']]);
  assert.equal(host.status().restarts, 0);
});

test('the tools are offered, scan_get with every chat; the phone keeps the tubes for offline', () => {
  const tools = new Map(mcpTools().map(x => [x.name, x]));
  assert.deepEqual([...SCAN_TOOL_NAMES], ['scan_get', 'rack_from_scan']);
  assert.equal(tools.get('scan_get')._meta?.['anthropic/alwaysLoad'], true);
  assert.equal(tools.get('rack_from_scan')._meta, undefined);
  const sw = readFileSync(new URL('../frontend/public/sw.js', import.meta.url), 'utf8');
  const reads = new Function(`return ${/^const READS = (.*)$/m.exec(sw)[1]}`)();
  for (const path of ['/ithomiini/api/scans/tubes', '/api/scans/tubes?x=1', '/api/bootstrap']) assert.ok(reads.test(path), path);
  for (const path of ['/api/scans', '/api/scans/ESC-7K3M9Q', '/api/scans/lookup']) assert.ok(!reads.test(path), path);
});
