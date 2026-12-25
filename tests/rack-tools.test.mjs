import test from 'node:test';
import assert from 'node:assert/strict';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { inflateRawSync } from 'node:zlib';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { mcpTools } from '../server/assistant.mjs';
import { loadPhoto, mergeReadings, readOne, wellOf } from '../server/rack-reader.mjs';
import { lookupTubes } from '../server/rack-deposit.mjs';
import { buildCopy } from '../server/replica.mjs';
import { RACK_TOOL_NAMES, createRackTools, reportFile, wellName } from '../server/rack-tools.mjs';
import { RACK_PHOTO, REAL, photoSha256, rackReading, savedReading } from './helpers/rack-reading.mjs';

const TUBE_PHOTO = new URL('./fixtures/tube-bottom-fs50849233.jpg', import.meta.url).pathname;
// The rack photo's reading (tests/helpers/rack-reading.mjs): the one saved from the real read, or in the slow suite
// (ITHOMIINI_TEST_REAL_RACK=1) the photo read for real, once for the two tests that look at that reading; there
// rack_read_photos reads its own copy through the tools' own reader.
let rackRead = null;
const readRack = () => (rackRead ??= rackReading());
const slow = !REAL && 'reads a photo for real: the slow suite (npm run test:slow)';
// The rack photographed on 28 Oct: pre-loaded tubes FS50849233 (A1) … FS50849328 (H12), column by column.
const expected = well => `FS${50849233 + (Number(well.slice(1)) - 1) * 8 + 'ABCDEFGH'.indexOf(well[0])}`;

/** The entries of an .xlsx (our own zip: deflated, sizes in the local headers). */
function unzip(buf) {
  const out = {};
  let at = 0;
  while (buf.readUInt32LE(at) === 0x04034b50) {
    const size = buf.readUInt32LE(at + 18);
    const nameLength = buf.readUInt16LE(at + 26);
    const name = buf.subarray(at + 30, at + 30 + nameLength).toString();
    const start = at + 30 + nameLength;
    out[name] = inflateRawSync(buf.subarray(start, start + size)).toString();
    at = start + size;
  }
  return out;
}
const cellsOf = sheet => Object.fromEntries([...sheet.matchAll(/<c r="([A-Z]+\d+)"[^>]*?(?:\/>|>(?:<v>([^<]*)<\/v>|<is><t>([^<]*)<\/t><\/is>)<\/c>)/g)].map(m => [m[1], m[2] ?? m[3] ?? null]));

const seed = {
  Collection_data: [
    { row: 2, values: { CAM_ID: 'CAM079877', SPECIES: 'Ithomia salapia', Sex: 'female', Tube_1_id: 'FS50849233', Tube_1_tissue: 'WHOLE_ORGANISM', Preservation_medium: 'Flash frozen' } },
  ],
  Insectary_data: [
    { row: 2, values: { CAM_ID: 'CAM080001', SPECIES: 'Mechanitis menapis', Tube_1_id: 'FS50849234', Tube_1_tissue: '**OTHER_SOMATIC_ANIMAL_TISSUE** | WING CLIP', T1_Preservation_medium: 'Ethanol', Preservation_medium: 'NOT_COLLECTED' } },
  ],
};

async function setup({ readPhoto } = {}) {
  const store = new Store({ localMode: true }, { sheets: new LocalSheets(seed) });
  await store.sync({ sheets: Object.keys(seed) });
  const home = mkdtempSync(join(tmpdir(), 'rack-t3-'));
  mkdirSync(join(home, 'userdata', 'attachments'), { recursive: true });
  copyFileSync(RACK_PHOTO, join(home, 'userdata', 'attachments', 'thread-1-rack.jpg'));
  const rackReportsDir = mkdtempSync(join(tmpdir(), 'rack-reports-'));
  const config = { t3: { home }, rackReportsDir, publicUrl: 'https://app.test' };
  return { store, config, tools: createRackTools({ store, config, ...(readPhoto ? { readPhoto } : {}) }), rackReportsDir };
}
const franz = { id: 'u1', username: 'franz', role: 'editor' };

test('the rack tools are offered to the chats', () => {
  const names = new Set(mcpTools().map(t => t.name));
  // The names the chats call, written out (a rename changes what the chats can call).
  const rack = ['rack_read_photos', 'rack_deposit', 'rack_report', 'tubes_lookup'];
  for (const n of rack) assert.ok(names.has(n), n);
  assert.deepEqual([...RACK_TOOL_NAMES].sort(), [...rack].sort());
});

test("Franz's rack photo: at least 92 of 96 tubes, every one where its ID says, the rack code, A1 from the IDs", async () => {
  const one = await readRack();
  assert.equal(one.rack?.text, 'FK00274230');
  const m = mergeReadings([one]);
  assert.equal(m.orientation.mapping, 'm1');
  // The code beside A12 (a FluidX rack's) places it, confirmed; the IDs, pre-loaded in sequence here, check it.
  assert.deepEqual(m.orientation.basis, ['rack_code_default', 'tube_sequence']);
  assert.equal(m.orientation.assumed, false);
  assert.equal(m.orientation.checked_by_ids, true);
  // Without the code's corner the IDs alone do not decide: the person is asked, with the IDs' hint.
  const noCode = mergeReadings([{ ...one, rack: null }]);
  assert.equal(noCode.orientation.mapping, null);
  assert.match(noCode.orientation.note, /code .* was not read .*a hint, not proof/);
  assert.equal(m.orientation.rack_code_beside, 'A12');
  const wells = [...m.cells].filter(([, v]) => v.id).map(([k, v]) => [wellOf('m1', ...k.split(',').map(Number)), v.id]);
  assert.ok(wells.length >= 92, `${wells.length} read`);
  for (const [well, id] of wells) assert.equal(id, expected(well), well);
});

test('the saved reading is of this photo', () => {
  assert.equal(savedReading().photo_sha256, photoSha256(), 'the photo changed: node tests/slow/make-rack-reading.mjs');
});

test('a photo of one tube: its code, without a grid', { skip: slow }, async () => {
  const one = await readOne(await loadPhoto(TUBE_PHOTO));
  assert.equal(one.lattice, false);
  assert.ok(one.loose.includes('FS50849233'));
});

test('rack_read_photos → rack_report: the Anexo1 sheet, refused while a well is open, served to its maker', async () => {
  // The slow suite: through the tools' own photo reader.
  const { tools, rackReportsDir } = await setup(REAL ? {} : { readPhoto: () => rackReading() });
  const read = await tools.run('rack_read_photos', { photos: ['/somewhere/thread-1-rack.jpg'] }, franz);
  assert.equal(read.rack_id, 'FK00274230');
  assert.match(read.orientation.a1, /^confirmed by the rack code: the rack code beside A12/);
  assert.ok(read.tubes_read >= 92);
  for (const [well, id] of Object.entries(read.wells)) assert.equal(id, expected(well));
  const open = read.missing.map(m => m.well);
  const refused = tools.run('rack_report', { responsable: 'Franz Chandi', racks: [{ reading: read.reading, estanteria: '2', fila_de_rack: '1', caja: '1' }] }, franz);
  assert.match((await refused).problems[0], new RegExp(open[0]));
  const fill = Object.fromEntries(open.map(w => [w, expected(w)]));
  const made = await tools.run('rack_report', { responsable: 'Franz Chandi', racks: [{ reading: read.reading, estanteria: '2', fila_de_rack: '1', caja: '1', fill }] }, franz);
  assert.deepEqual(made.sheets, ['Caja FK00274230 (8x12)']);
  const [, token, file] = /\/api\/rack-reports\/([a-f0-9]{24})\/(.+)$/.exec(made.download);
  assert.equal(reportFile(rackReportsDir, token, file, { id: 'someone else', role: 'editor' }), null);
  assert.equal(reportFile(rackReportsDir, token, file, { id: 'admin', role: 'admin' })?.name, file);
  const xlsx = unzip(readFileSync(reportFile(rackReportsDir, token, file, franz).path));
  assert.match(xlsx['xl/workbook.xml'], /<sheet name="Caja FK00274230 \(8x12\)"/);
  const sheet = xlsx['xl/worksheets/sheet1.xml'];
  const c = cellsOf(sheet);
  assert.equal(c.A1, 'Responsable: Franz Chandi');
  assert.equal(c.G1, 'Diagrama de posición de tubos por caja');
  assert.deepEqual([c.A2, c.B2, c.C2, c.D2, c.E2, c.G2, c.R2], ['Ultracongelador', 'Estanteria', 'Rack', 'Fila de rack', 'Nro. Caja', '1', '12']);
  assert.deepEqual([c.A3, c.B3, c.C3, c.D3, c.E3, c.F3, c.F10], ['LBI062', '2', 'FK00274230', '1', '1', 'A', 'H']);
  assert.equal(c.G3, 'FS50849233'); // A1
  assert.equal(c.R3, 'FS50849321'); // A12
  assert.equal(c.G10, 'FS50849240'); // H1
  assert.equal(c.R10, 'FS50849328'); // H12
  for (const m of ['G1:R1', 'A3:A10', 'E3:E10']) assert.match(sheet, new RegExp(`<mergeCell ref="${m}"/>`));
});

test('A1 unknown (tubes not in sequence): positions stay photo positions and the report asks; a1_tube settles it', async () => {
  // A deposit rack filled by hand: IDs in no order. Photo frame (c, r) → the ID; no rack code read.
  const ids = Array.from({ length: 96 }, (_, k) => `FS${63886000 + ((k * 37) % 96) * 3}`);
  const reading = { tubes: new Map(ids.map((id, k) => [`${k % 12},${Math.floor(k / 12)}`, id])), seen: new Set(), rack: null, lattice: true };
  const { tools } = await setup({ readPhoto: async () => reading });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz);
  assert.equal(read.orientation.a1, 'unknown');
  assert.match(read.orientation.ask, /which tube is in A1/);
  assert.equal(read.photo_positions.R1C1, ids[0]);
  const refused = await tools.run('rack_report', { responsable: 'X', racks: [{ reading: read.reading }] }, franz);
  assert.match(refused.problems[0], /A1 is not known/);
  // The person: "A1 is the tube at the photo's bottom-left" → its ID.
  const a1 = ids[7 * 12];
  const again = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], a1_tube: a1 }, franz);
  assert.equal(again.orientation.a1, 'confirmed by the person');
  assert.equal(again.wells.A1, a1);
  assert.equal(again.wells.H12, ids[11]);
  // A tube not at a corner a bottom photo allows is refused, not guessed.
  const wrong = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], a1_tube: ids[5] }, franz);
  assert.equal(wrong.orientation.a1, 'unknown');
  assert.match(wrong.orientation.problems[0], /not a corner/);
});

test('the A1 tube not read: noted, other evidence still places the rack, and the person is asked for A12 or H1', async () => {
  // A hand-filled rack (IDs in no order, no rack code); A1 is at the photo's bottom left (m2), under glare.
  const ids = Array.from({ length: 96 }, (_, k) => `FS${63886000 + ((k * 37) % 96) * 3}`);
  const at = (c, r) => ids[r * 12 + c];
  const tubes = new Map(ids.map((id, k) => [`${k % 12},${Math.floor(k / 12)}`, id]));
  tubes.delete('0,7');
  const reading = { tubes, seen: new Set(['0,7']), rack: null, lattice: true };
  const { tools } = await setup({ readPhoto: async () => reading });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], a1_tube: at(0, 7) }, franz);
  assert.equal(read.orientation.a1, 'unknown');
  assert.deepEqual(read.orientation.not_read, [{ well: 'A1', id: at(0, 7) }]);
  assert.equal(read.orientation.problems, undefined);
  assert.match(read.orientation.ask, /was not read in these photos\. Ask the person for the ID of the tube in A12 or H1 instead/);
  // The tube in A12 (photo bottom right in this mirror) settles it; A1 is the open well.
  const a12 = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], a1_tube: at(0, 7), corner_tube: { well: 'a12', id: at(11, 7).toLowerCase() } }, franz);
  assert.equal(a12.orientation.a1, 'confirmed by the person');
  assert.deepEqual(a12.orientation.basis, ['corner_tube']);
  assert.equal(a12.wells.A12, at(11, 7));
  assert.equal(a12.wells.H1, at(0, 0));
  assert.equal(a12.wells.A1, undefined);
  assert.deepEqual(a12.missing, [{ well: 'A1', square_seen: true }]);
  // H1 the same way.
  const h1 = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], corner_tube: { well: 'H1', id: at(0, 0) } }, franz);
  assert.equal(h1.wells.H12, at(11, 0));
  // A tube named at a corner it cannot be at in this photo: refused, never guessed.
  const wrong = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'], corner_tube: { well: 'A12', id: at(11, 0) } }, franz);
  assert.equal(wrong.orientation.a1, 'unknown');
  assert.match(wrong.orientation.problems[0], /given as A12\) is at photo position R1C12, not a corner where A12 can be/);
});

test('a partly filled rack is placed from a named corner tube that was read', () => {
  // Rows D..H are filled, at the photo's top (m2: H1 at the top left); no rack code, no sequence.
  const ids = new Map();
  for (let c = 0; c < 12; c++) for (let r = 0; r < 5; r++) ids.set(`${c},${r}`, `FS${70000000 + c * 97 + r * 13}`);
  const reading = { tubes: ids, seen: new Set(), rack: null, lattice: true };
  const unplaced = mergeReadings([reading]);
  assert.equal(unplaced.orientation.mapping, null);
  const m = mergeReadings([reading], { cornerTubes: [{ well: 'H1', id: ids.get('0,0') }] });
  assert.equal(m.orientation.mapping, 'm2');
  assert.deepEqual(m.frame.origin, [0, 0]);
  assert.equal(wellOf('m2', 0, 4), 'D1');
  assert.equal(m.cells.get('0,4').id, ids.get('0,4'));
  // The same tube said to be at A1 cannot place it (A1 is never at that photo corner): no wells.
  const asA1 = mergeReadings([reading], { a1Tube: ids.get('0,0') });
  assert.equal(asA1.orientation.mapping, null);
});

test("Franz's rack FK00274230: A1 under glare does not block the IDs' proof; A12 agrees; H12 is not assumed", async () => {
  const one = await readRack();
  const a1 = expected('A1');
  const glare = mergeReadings([one], { a1Tube: a1 });
  const a1Read = [...glare.cells.values()].some(v => v.id === a1);
  if (!a1Read) assert.deepEqual(glare.orientation.not_read, [{ well: 'A1', id: a1 }]);
  assert.equal(glare.orientation.mapping, 'm1');
  const a12 = mergeReadings([one], { cornerTubes: [{ well: 'A12', id: expected('A12') }] });
  assert.equal(a12.orientation.mapping, 'm1');
  assert.deepEqual(a12.orientation.basis, ['corner_tube', 'tube_sequence']);
  assert.equal(a12.orientation.rack_code_beside, 'A12');
  // The A12 tube said to be at H12 (as if the code sat beside H12): a problem, no wells.
  const h12 = mergeReadings([one], { cornerTubes: [{ well: 'H12', id: expected('A12') }] });
  assert.equal(h12.orientation.mapping, null);
  assert.match(h12.orientation.problems[0], /given as H12\)/);
});

test('tubes_lookup: rows with CAM, species, tissue and medium; IDs not in the workbook', async () => {
  const { tools } = await setup();
  const out = await tools.run('tubes_lookup', { tubes: ['fs50849233', 'FS50849234', 'FS50849300'] }, franz);
  assert.deepEqual(out.not_found, ['FS50849300']);
  const [a, b] = out.tubes;
  assert.deepEqual([a.rows[0].cam_id, a.rows[0].species, a.rows[0].sample_type], ['CAM079877', 'Ithomia salapia', 'Flash frozen · WHOLE_ORGANISM']);
  assert.equal(b.rows[0].sample_type, 'Ethanol · **OTHER_SOMATIC_ANIMAL_TISSUE** | WING CLIP');
});

test('wells and attachments: names tidied, other files refused', async () => {
  assert.equal(wellName('a01'), 'A1');
  assert.equal(wellName('I1'), null);
  const { tools } = await setup();
  const out = await tools.run('rack_read_photos', { photos: ['../../etc/passwd'] }, franz);
  assert.match(out.error, /Not chat attachments/);
});

// A photo's reading as readOne gives it: frame (c, r) → ID, the 8 × 12 rack at (0, 0)..(11, 7).
const seq = (c, r) => `FS${50849233 + (11 - c) * 8 + r}`; // the photo as Franz's: A1 top right
const readingOf = (cells, rack = null) => ({ tubes: new Map(cells.map(([c, r, id]) => [`${c},${r}`, id ?? seq(c, r)])), seen: new Set(), rack, lattice: true });
const allCells = filter => Array.from({ length: 96 }, (_, k) => [k % 12, Math.floor(k / 12)]).filter(filter ?? (() => true));

test('a partly filled rack without its code: the IDs prove the mirror, not where row A is; no wells', async () => {
  // Rows B..H only (row A empty): shifting would call B "A".
  const { tools } = await setup({ readPhoto: async () => readingOf(allCells(([, r]) => r > 0)) });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz);
  assert.equal(read.orientation.a1, 'unknown');
  assert.match(read.orientation.problems.join(' '), /not filled edge to edge/);
  assert.equal(read.wells, undefined);
  const refused = await tools.run('rack_report', { responsable: 'X', racks: [{ reading: read.reading }] }, franz);
  assert.match(refused.problems[0], /A1 is not known/);
  // With the rack's code beside the top-left tube (R1C1), its row is the rack's first: the wells are known.
  const coded = await setup({ readPhoto: async () => readingOf(allCells(([, r]) => r > 0), { text: 'FK00274230', at: [-0.95, 0], corner: [0, 0] }) });
  const again = await coded.tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz);
  assert.match(again.orientation.a1, /^confirmed by the rack code: the rack code beside A12/);
  assert.equal(again.wells.B1, 'FS50849234');
  assert.deepEqual(again.missing.map(m => m.well).sort(), Array.from({ length: 12 }, (_, k) => `A${k + 1}`).sort());
});

test('photos without a grid: their codes come back, no error', async () => {
  const { tools } = await setup({ readPhoto: async () => ({ tubes: new Map(), seen: new Set(), rack: null, loose: ['FS50849233'], codes: 1, lattice: false }) });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz);
  assert.equal(read.error, undefined);
  assert.deepEqual(read.photos[0].codes, ['FS50849233']);
  assert.equal(read.orientation.a1, 'unknown');
});

test('two photos disagreeing on a well: the report waits for the person to say which tube is there', async () => {
  const code = { text: 'FK00274230', at: [-0.95, 0], corner: [0, 0] };
  const photos = [readingOf(allCells(), code), readingOf(allCells().map(([c, r]) => [c, r, c === 0 && r === 0 ? 'FS99999999' : null]), code)];
  let n = 0;
  const { tools } = await setup({ readPhoto: async () => photos[n++ % 2] });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg', 'thread-1-rack.jpg'] }, franz);
  assert.deepEqual(read.conflicts.map(c => c.wells).flat(), ['A12']);
  const base = { reading: read.reading };
  const refused = await tools.run('rack_report', { responsable: 'X', racks: [base] }, franz);
  assert.match(refused.problems.join(' '), /disagree on A12/);
  const made = await tools.run('rack_report', { responsable: 'X', racks: [{ ...base, fill: { A12: 'FS50849321' } }] }, franz);
  assert.deepEqual(made.sheets, ['Caja FK00274230 (8x12)']);
});

test("the rack code beyond the short side: rows A..G stay A..G (the code's side is not assumed)", async () => {
  // Tubes on rows A..G (frame rows 0..6), the code above the top-left tube; row H empty.
  const { tools } = await setup({ readPhoto: async () => readingOf(allCells(([, r]) => r < 7), { text: 'FK00274230', at: [0, -0.95], corner: [0, 0] }) });
  const read = await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz);
  assert.match(read.orientation.a1, /^confirmed by the rack code: the rack code beside A12/);
  assert.equal(read.wells.A1, 'FS50849233');
  assert.equal(read.wells.G12, 'FS50849327');
  assert.deepEqual(read.missing.map(m => m.well).sort(), Array.from({ length: 12 }, (_, k) => `H${k + 1}`).sort());
});

test('rack_read_photos: a FluidX rack is confirmed by its code at A12 or H12 unless its IDs run the other way; a Sanger one is assumed', async () => {
  const read = async (text, corner, id) => {
    const cells = allCells().map(([c, r]) => [c, r, id?.(c, r) ?? `FS${63886000 + (((r * 12 + c) * 37) % 96) * 3}`]);
    const { tools } = await setup({ readPhoto: async () => readingOf(cells, { text, at: [corner[0] ? 11.95 : -0.95, corner[1]], corner }) });
    return { tools, out: await tools.run('rack_read_photos', { photos: ['thread-1-rack.jpg'] }, franz) };
  };
  for (const text of ['FK00274230', 'FH00274230', 'FE00274230'])
    for (const [corner, well] of [[[0, 0], 'A12'], [[0, 7], 'H12'], [[11, 0], 'H12']]) {
      const { orientation: o } = (await read(text, corner)).out;
      assert.deepEqual([o.rack_code_beside, o.assumed, o.problems], [well, false, undefined], `${text} ${corner}`);
      assert.match(o.a1, /^confirmed by the rack code/);
    }
  const sanger = (await read('SA00274230', [0, 0])).out.orientation;
  assert.equal(sanger.assumed, true);
  assert.match(sanger.a1, /^assumed: the rack code beside A12: confirm with the person/);

  // In sequence from the opposite corner: placed by the code, nothing made until the person says.
  const { tools, out } = await read('FK00274230', [0, 0], (c, r) => `FS${50849233 + c * 8 + 7 - r}`);
  assert.equal(out.orientation.assumed, true);
  assert.match(out.orientation.a1, /^assumed: the rack code beside A12, but the tubes' IDs run the other way/);
  assert.match(out.orientation.problems[0], /^The evidence disagrees/);
  const rack = { reading: out.reading };
  const refused = await tools.run('rack_report', { responsable: 'X', racks: [rack] }, franz);
  assert.match(refused.problems[0], /The evidence disagrees/);
  const state = entry => tools.state({ racks: [{ ...rack, ...entry }] }, franz);
  assert.deepEqual([state({}).newRows.length, state({}).deposit.racks[0].assumed], [0, true]);
  assert.equal(state({ confirmed: true }).newRows.length, 96);
  const turned = state({ code_beside: 'H1', confirmed: true });
  assert.deepEqual([turned.deposit.racks[0].wells.A1.t, turned.deposit.racks[0].problems], ['FS50849233', []]);
});

test("tubes_lookup by the sheets' copy: the same answer as reading every row, which it does once the copy is behind", async () => {
  const { store } = await setup();
  const copy = join(mkdtempSync(join(tmpdir(), 'ithomiini-copy-')), 'sheets.sqlite');
  const asked = ['fs50849233', 'FS50849234', 'FS50849300'];
  const scanned = lookupTubes(store, asked);
  // No copy yet: every row read.
  assert.deepEqual(lookupTubes(store, asked, { copy }), scanned);
  buildCopy(store.db, copy);
  const reads = [];
  const prepare = store.db.prepare.bind(store.db);
  store.db.prepare = sql => (reads.push(sql), prepare(sql));
  assert.deepEqual(lookupTubes(store, asked, { copy }), scanned);
  assert.ok(!reads.some(sql => sql.includes('json_each(r.values_json)')), 'by the index');
  // A tube written since: the copy does not have it, the rows do.
  const row = store.getRecordBySheetRow('Collection_data', 2);
  store.db.prepare("UPDATE records SET values_json = json_set(values_json, '$.Tube_1_id', 'FS50849300'), version = version + 1 WHERE id = ?").run(row.id);
  const after = lookupTubes(store, asked, { copy });
  assert.deepEqual(after.not_found, ['FS50849233']);
  assert.ok(reads.some(sql => sql.includes('json_each(r.values_json)')));
  store.close();
});
