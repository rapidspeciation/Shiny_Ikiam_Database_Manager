// The Escáner tab's scans on the server: saved scans (table `scans`, server/store.mjs), the tubes of the workbook
// for its specimen cards (all of them for the phone to keep, or some looked up now), the .xlsx of a scan, and what
// the assistant reads of one (scan_get) or puts into its rack deposit (rack_from_scan, server/assistant.mjs).
// Nothing here writes the workbook: racks go to «Cambios propuestos» as those read from photos do.
//
// A scan's document, as PUT /api/scans/:id takes and keeps it (cleanDoc; other keys are left out):
//   { sections: [rack | list] }; `key?` in each: which section it is, whatever its place in the scan
//   rack: { kind: 'rack', rackId, name?, order: 'columns'|'rows', orientation: 'relative'|'assumed'|'confirmed',
//           codeSeen, codeBeside?: 'A12' (default)|'H1'|'A1'|'H12', byCode?: confirmed by its FluidX code alone, next?, estanteria?, fila_de_rack?, caja?,
//           cells: { [well, or "column,row" from 0 while relative]: { id, by?, locked?, rivals? } | { empty: true, by? } } }
//           (also taken: `wells` { A1: tube } and `empty` [wells], kept as cells)
//   list: { kind: 'list', name?, items: [{ id, by?, at? } | { divider: a rack's code or a title }] }

import { msg, msgError } from './messages.mjs';
import { RACK_FIELDS, TUBE, cellOf, depositIssues, depositState, everyTube, lookupTubes, newDeposit, scanIssue as issue, wellName } from './rack-deposit.mjs';
import { COLS, ROWS, WELLS, fillOrder, wellOf } from './rack-reader.mjs';
import { STYLE, createRackTools, saveReport, tableXml, workbook } from './rack-tools.mjs';
import { readScan } from './store.mjs';
import { RESULT_BUDGET, fitList } from './tool-budget.mjs';

export const SCAN_ID = /^ESC-[2-9A-HJ-NP-Z]{6}$/;
const [MAX_DOC_KB, MAX_RACKS, MAX_ITEMS, MAX_LOOKUP] = [512, 20, 2000, 500];
const BY = ['rack', 'side', 'bottom', 'typed'];
const CORNERS = ['A12', 'H1', 'A1', 'H12'];

const text = v => (v === null || v === undefined ? '' : String(v).trim());
const upper = v => text(v).toUpperCase();
const object = v => !!v && typeof v === 'object' && !Array.isArray(v);
const blank = v => ['', 'NA', 'N/A', 'NOT_COLLECTED', 'NOT_PROVIDED'].includes(upper(v));
const fail = (code, status, message, details) => msgError(message, { code, status, ...(details ? { details } : {}) });
const invalid = message => fail('INVALID_SCAN', 400, message);
const shape = where => invalid(msg('El escaneo no tiene el formato esperado ({where})', { where }));

// ---------------------------------------------------------------- the document
const tubeId = value => {
  const id = upper(value);
  if (!TUBE.test(id)) throw invalid(msg('{value} no es un ID de tubo (dos letras y de 6 a 10 cifras)', { value: text(value).slice(0, 40) || '—' }));
  return id;
};
/** Optional keys of `from`, tidied, only those given. */
const optional = (from, readers) =>
  Object.fromEntries(Object.entries(readers).flatMap(([k, read]) => (from[k] === undefined || from[k] === null ? [] : [[k, read(from[k])]])).filter(([, v]) => v !== '' && v !== null));
const short = n => v => text(v).slice(0, n);
const known = v => (BY.includes(v) ? v : null);
const sectionKey = v => (/^[A-Z0-9]{4,16}$/.test(v) ? v : null);

function cleanRack(s, where) {
  const orientation = s.orientation ?? 'relative';
  if (!['relative', 'assumed', 'confirmed'].includes(orientation)) throw shape(`${where}.orientation`);
  if (s.codeBeside !== undefined && s.codeBeside !== null && !CORNERS.includes(s.codeBeside)) throw shape(`${where}.codeBeside`);
  const rackId = upper(s.rackId) || null;
  if (rackId && !/^[A-Z0-9-]{1,20}$/.test(rackId)) throw shape(`${where}.rackId`);
  const keyOf = name => {
    if (orientation !== 'relative') return wellName(name);
    const m = /^(\d{1,2}),(\d)$/.exec(name);
    return m && Number(m[1]) < COLS && Number(m[2]) < ROWS ? `${Number(m[1])},${Number(m[2])}` : null;
  };
  const given = [
    ...Object.entries(object(s.cells) ? s.cells : {}),
    ...Object.entries(object(s.wells) ? s.wells : {}).filter(([, id]) => id !== null && id !== ''),
    ...(Array.isArray(s.empty) ? s.empty : []).map(w => [String(w), { empty: true }]),
  ];
  const cells = {};
  for (const [name, value] of given) {
    const key = keyOf(name);
    if (!key) throw shape(`${where}.cells ${String(name).slice(0, 20)}`);
    const cell = typeof value === 'string' ? { id: value } : value;
    if (!object(cell)) throw shape(`${where}.cells ${key}`);
    const id = text(cell.id) ? tubeId(cell.id) : null;
    const rivals = [...new Set((Array.isArray(cell.rivals) ? cell.rivals.slice(0, 10) : []).map(tubeId))].filter(t => t !== id);
    if (cells[key] ? !!cells[key].empty !== !!cell.empty : id && cell.empty)
      throw invalid(msg('{well} no puede tener un tubo y estar vacío a la vez', { well: key }));
    if (cells[key]) throw shape(`${where}.cells ${key}: 2`);
    if (!id && !cell.empty && !rivals.length) continue;
    cells[key] = { id, ...(cell.empty ? { empty: true } : {}), ...optional(cell, { by: known }), ...(cell.locked ? { locked: true } : {}), ...(rivals.length ? { rivals } : {}) };
  }
  return {
    kind: 'rack',
    ...optional(s, { key: sectionKey }),
    rackId,
    ...optional(s, { name: short(120) }),
    order: s.order === 'rows' ? 'rows' : 'columns',
    orientation,
    codeSeen: s.codeSeen === true,
    ...optional(s, { codeBeside: v => v, next: wellName, ...Object.fromEntries(RACK_FIELDS.map(f => [f, short(80)])) }),
    ...(s.byCode === true && orientation === 'confirmed' ? { byCode: true } : {}),
    cells,
  };
}

function cleanList(s, where) {
  if (!Array.isArray(s.items)) throw shape(`${where}.items`);
  const items = s.items.map((item, k) => {
    const it = typeof item === 'string' ? { id: item } : item;
    if (!object(it)) throw shape(`${where}.items[${k}]`);
    if (text(it.divider)) return { divider: short(80)(it.divider), ...optional(it, { at: short(40) }) };
    return { id: tubeId(it.id), ...optional(it, { by: known, at: short(40) }) };
  });
  return { kind: 'list', ...optional(s, { key: sectionKey, name: short(120) }), items };
}

/** A scan's document checked and tidied (the shape above); throws what is wrong with it, nothing cut silently. */
export function cleanDoc(doc) {
  if (!object(doc) || !Array.isArray(doc.sections)) throw shape('doc.sections');
  if (Buffer.byteLength(JSON.stringify(doc)) > MAX_DOC_KB * 1024) throw fail('SCAN_TOO_LARGE', 413, msg('El escaneo es demasiado grande (máximo {n} KB)', { n: MAX_DOC_KB }));
  const count = (kind, n) => doc.sections.reduce((sum, s) => sum + (s?.kind === kind ? n(s) : 0), 0);
  if (count('rack', () => 1) > MAX_RACKS) throw invalid(msg('Un escaneo admite como máximo {n} racks', { n: MAX_RACKS }));
  if (doc.sections.length > MAX_RACKS * 2) throw shape('doc.sections');
  if (count('list', s => s.items?.length ?? 0) > MAX_ITEMS) throw invalid(msg('Un escaneo admite como máximo {n} tubos en listas', { n: MAX_ITEMS }));
  return {
    sections: doc.sections.map((s, k) => {
      if (s?.kind === 'rack') return cleanRack(s, `sections[${k}]`);
      if (s?.kind === 'list') return cleanList(s, `sections[${k}]`);
      throw shape(`sections[${k}].kind`);
    }),
  };
}

const parsed = row => JSON.parse(row.doc_json);
/** A saved scan as the API gives it. */
const scanView = row => ({ id: row.id, owner_id: row.owner_id, owner_name: row.owner_name, name: row.name, rev: row.rev, doc: parsed(row), created_at: row.created_at, updated_at: row.updated_at });
/** Refused: another device changed the scan since. Its copy goes in the error's details too, where the app's api() keeps it. */
export function scanConflict(row) {
  const m = msg('El escaneo cambió en otro dispositivo: elige qué versión guardar');
  const server = scanView(row);
  return { status: 409, headers: noStore, body: { error: { code: 'CONFLICT', message: m.text, messageMsg: m.msg, details: { server } }, server } };
}
/** Whether the person asked for something of a revision (`expected_rev`, optional) that is no longer the saved one. */
export const isStale = (row, expected) => expected !== undefined && row.rev !== expected;
/** What a scan holds: 'rack', 'list' or 'mixed', and how many of each. */
function scanCounts(doc) {
  const racks = doc.sections.filter(s => s.kind === 'rack');
  const lists = doc.sections.filter(s => s.kind === 'list');
  const cells = racks.flatMap(r => Object.values(r.cells));
  return {
    kind: racks.length && lists.length ? 'mixed' : lists.length ? 'list' : 'rack',
    counts: {
      racks: racks.length,
      lists: lists.length,
      tubes: cells.filter(c => c.id).length + lists.flatMap(l => l.items).filter(i => i.id).length,
      empty: cells.filter(c => c.empty).length,
    },
  };
}
const defaultName = (id, doc) => doc.sections.map(s => s.rackId ?? s.name).filter(Boolean).slice(0, 3).join(', ').slice(0, 120) || id;

/** The scan named in `value` (its ID, or a pasted «Escaneo ESC-7K3M9Q (…)»), or null. */
export function findScan(store, value) {
  const id = /ESC-[2-9A-HJ-NP-Z]{6}(?![A-Z0-9])/.exec(upper(value))?.[0];
  return id ? readScan(store.db, id) : null;
}

const rowMajor = new Map(WELLS.map((w, k) => [w, k]));
/**
 * The tubes of a scan in its order, one row each: { section, rack, well, id, unplaced } (a list's rack: its last divider).
 * `rivals`: the other tubes read in its well, not settled; `said_empty`: the person marked it empty and this was read.
 */
export function scanRows(doc, only = null) {
  return doc.sections.flatMap((s, k) => {
    if (only !== null && k !== only) return [];
    if (s.kind === 'list') {
      let rack = null;
      return s.items.flatMap(it => (it.divider ? ((rack = it.divider), []) : [{ section: k, rack, well: null, id: it.id }]));
    }
    const relative = s.orientation === 'relative';
    const place = key => (relative ? Number(key.split(',')[1]) * COLS + Number(key.split(',')[0]) : s.order === 'rows' ? rowMajor.get(key) : fillOrder(key));
    return Object.entries(s.cells)
      .filter(([, c]) => c.id || c.rivals?.length)
      .sort((a, b) => place(a[0]) - place(b[0]))
      .map(([key, c]) => {
        const [id, ...rivals] = [c.id, ...(c.rivals ?? [])].filter(Boolean);
        return { section: k, rack: s.rackId, well: relative ? null : key, id, ...(s.orientation !== 'confirmed' ? { unplaced: true } : {}), ...(rivals.length ? { rivals } : {}), ...(c.empty ? { said_empty: true } : {}) };
      });
  });
}

// ---------------------------------------------------------------- the workbook's tubes
/** The workbook's copy as looked up now: its rows' revision, and when it was last read from Google. */
function workbookState(store) {
  const r = store.db.prepare('SELECT count(*) n, max(updated_at) u, total(version) v, total(row_num) r FROM records WHERE missing = 0').get();
  return { workbook_revision: r.n ? `${r.n}-${r.u}-${r.v}-${r.r}` : null, synced_at: store.getSetting('lastSync') };
}
/** The one value every row agrees on, else null (rows that differ are never settled by picking one). */
const agreed = (rows, field) => {
  const values = [...new Set(rows.map(r => r[field]).filter(v => !blank(v)))];
  return values.length === 1 ? values[0] : null;
};
const samePlace = locations => new Set(locations.map(l => `${upper(l.rack)} ${wellName(l.well) ?? upper(l.well)}`)).size < 2;

const kept = new WeakMap();
/**
 * Every tube of the workbook, short, for the phone to keep (GET /api/scans/tubes). `multi`: it has that many sample
 * rows, and what they disagree on is null; `loc_conflict`: the tube-locations sheet has it in several places (the
 * first is given). Kept until the workbook's copy changes.
 */
export function tubeIndex(store) {
  const state = workbookState(store);
  let tubes = kept.get(store)?.revision === state.workbook_revision ? kept.get(store).tubes : null;
  if (!tubes) {
    tubes = {};
    for (const [id, { rows, locations }] of everyTube(store))
      tubes[id] = {
        cam: agreed(rows, 'cam_id'),
        ins: agreed(rows, 'insectary_id'),
        sp: agreed(rows, 'species'),
        sex: agreed(rows, 'sex'),
        tissue: agreed(rows, 'tissue'),
        medium: agreed(rows, 'medium'),
        rack: locations[0]?.rack ?? null,
        well: locations[0]?.well ?? null,
        ...(rows.length > 1 ? { multi: rows.length } : {}),
        ...(samePlace(locations) ? {} : { loc_conflict: true }),
      };
    kept.set(store, { revision: state.workbook_revision, tubes });
  }
  return { ...state, tubes };
}

/** Tubes looked up now, an entry for each asked, also those the workbook does not have (`found: false`). */
export function lookupBatch(store, ids) {
  if (!Array.isArray(ids) || !ids.length || ids.length > MAX_LOOKUP) throw fail('INVALID_IDS', 400, msg('Da entre 1 y {n} IDs de tubos', { n: MAX_LOOKUP }));
  return { ...workbookState(store), results: Object.fromEntries(lookupAll(store, ids.map(id => upper(id).slice(0, 40)).filter(Boolean))) };
}
function lookupAll(store, list) {
  const ids = [...new Set(list)];
  const out = new Map(ids.map(id => [id, { tube_id: id, found: false, rows: [], locations: [] }]));
  // lookupTubes takes 2,000 at most.
  for (let k = 0; k < ids.length; k += 2000) for (const t of lookupTubes(store, ids.slice(k, k + 2000)).tubes) out.set(t.tube_id, { ...t, found: t.rows.length > 0 });
  return out;
}

// ---------------------------------------------------------------- a scan's racks as the deposit's readings
/**
 * Wells with more than one answer (two tubes read, or a tube read where the person had set another or none) until the
 * person chooses one, which takes the `rivals` away: neither the Anexo1 nor a deposit is made with them.
 */
const unsettled = section => Object.entries(section.cells).filter(([, c]) => c.rivals?.length);

/**
 * A confirmed rack of a scan as a reading (what rack_read_photos keeps): placed by `mapping` 'm1', its code beside
 * `codeBeside` when the camera saw it (A12: cell 0,0), so «Cambios propuestos» can still turn it. null when its
 * orientation is not confirmed. The wells said empty go with the deposit's entry (rackEntry), not here.
 */
export function scanToReading(section) {
  if (section?.kind !== 'rack' || section.orientation !== 'confirmed') return null;
  const open = new Set(unsettled(section).map(([w]) => w));
  const read = Object.entries(section.cells).filter(([w, c]) => c.id && !open.has(w));
  const wells = Object.fromEntries(read.sort((a, b) => fillOrder(a[0]) - fillOrder(b[0])).map(([w, c]) => [w, c.id]));
  const corner = section.codeSeen ? cellOf(section.codeBeside ?? 'A12') : null;
  return {
    rack_id: section.rackId ?? null,
    orientation: { mapping: 'm1', basis: ['scanner'], assumed: false, checked_by_ids: false, rack_code_beside: corner ? wellOf('m1', ...corner) : null, problems: [], note: null },
    mapping: 'm1',
    code_corner: corner,
    frame_cells: Object.fromEntries(Object.entries(wells).map(([w, id]) => [cellOf(w).join(','), id])),
    seen: [],
    wells,
    photo_positions: null,
    missing: WELLS.filter(w => !wells[w]).map(well => ({ well, square_seen: false })),
    conflicts: [],
    photos: [],
  };
}
/** The deposit's entry of a rack of a scan (rack-deposit.mjs RACK_INPUT); `reading`: its kept reading's token. */
const rackEntry = (scan, section, k, reading) => ({
  reading,
  photos: [],
  confirmed: true,
  ...(section.rackId ? { rack_id: section.rackId } : {}),
  empty: Object.entries(section.cells).filter(([, c]) => c.empty && !c.rivals?.length).map(([w]) => w),
  ...Object.fromEntries(RACK_FIELDS.filter(f => section[f]).map(f => [f, section[f]])),
  scan: { id: scan.id, section: k, ...(section.key ? { key: section.key } : {}) },
});
const rackName = (section, k) => section.rackId ?? `Rack ${k + 1}`;

/**
 * The racks of a saved scan ready for a deposit: { racks: [{ section, reading, entry(token) }], issues, blocked }.
 * `issues` [{ section, message, messageMsg }]: racks left out (not confirmed) and wells to settle; `blocked`: why none
 * of it can go on (the same rack in two sections, or a well in conflict: nobody can choose between them here).
 */
export function scanRacks(scan, only = null) {
  const racks = [];
  const issues = [];
  let blocked = null;
  const { sections } = parsed(scan);
  for (const [k, s] of sections.entries()) {
    if (s.kind !== 'rack' || (only !== null && k !== only)) continue;
    const reading = scanToReading(s);
    if (!reading) {
      issues.push(issue(k, msg('{rack}: falta confirmar la orientación', { rack: rackName(s, k) })));
      continue;
    }
    if (s.rackId && racks.some(r => r.reading.rack_id === s.rackId)) {
      blocked = msg('El mismo rack está en dos secciones del escaneo');
      issues.push(issue(k, msg('{rack} está en dos secciones del escaneo: deja una', { rack: s.rackId })));
    }
    for (const [well, c] of unsettled(s)) {
      blocked ??= msg('Hay pocillos en conflicto en el escaneo: elige primero qué tubo es cada uno');
      const about = { rack: rackName(s, k), well, tubes: [c.id, ...c.rivals].filter(Boolean) };
      issues.push(issue(k, c.empty ? msg('{rack} {well}: está marcado vacío pero se leyó {tubes}, elige cuál es', about) : msg('{rack} {well}: se leyeron varios tubos ({tubes}), elige cuál es', about)));
    }
    racks.push({ section: k, reading, entry: token => rackEntry(scan, s, k, token) });
  }
  return { racks, issues, blocked };
}

/**
 * The racks of a deposit (`there`) once those of a saved scan (`entries`, its confirmed racks) are put in: { racks,
 * again: the sections already there, gone: the racks taken out }. Each rack of the scan takes the place of the one it
 * was before in this deposit (the same section, whatever its code or place in the scan is now), or of the same rack
 * from elsewhere (photos, another scan), keeping what the person changed in its table and the fields the scan does not
 * give. One this scan put there and no longer has goes; the other racks stay as they are.
 */
export function putScanRacks(there, scan, entries) {
  const sections = parsed(scan).sections.flatMap((s, k) => (s.kind === 'rack' ? [{ k, key: s.key, code: s.rackId }] : []));
  const given = new Map(entries.map(e => [e.scan.section, e]));
  const placeOf = new Map();
  const mine = r => r.scan?.id === scan.id;
  const match = same => {
    for (const s of sections) {
      if ([...placeOf.values()].includes(s.k)) continue;
      const r = there.find(x => !placeOf.has(x) && same(x, s));
      if (r) placeOf.set(r, s.k);
    }
  };
  match((r, s) => !mine(r) && !!s.code && r.rack_id === s.code && given.has(s.k));
  match((r, s) => mine(r) && !!s.key && r.scan.key === s.key);
  match((r, s) => mine(r) && !!s.code && r.rack_id === s.code);
  // Saved without keys: by its place in the scan.
  match((r, s) => mine(r) && !(r.scan.key && s.key) && r.scan.section === s.k);
  const gone = there.filter(r => mine(r) && !placeOf.has(r));
  const again = [...placeOf.values()].filter(k => given.has(k));
  const racks = there.filter(r => !gone.includes(r)).map(r => {
    const k = placeOf.get(r);
    if (k === undefined) return r;
    const entry = given.get(k);
    // Its orientation is not confirmed any more: said in `issues`, and what the deposit had stays.
    if (!entry) return { ...r, scan: { ...r.scan, section: k } };
    const keep = ['rack_id', ...RACK_FIELDS, 'set', 'moves'].filter(f => entry[f] === undefined && r[f] !== undefined && r[f] !== null && r[f] !== '');
    return { ...entry, ...Object.fromEntries(keep.map(f => [f, r[f]])) };
  });
  return { racks: [...racks, ...entries.filter(e => !again.includes(e.scan.section))], again, gone };
}

// ---------------------------------------------------------------- the .xlsx
const ecuador = options => new Intl.DateTimeFormat('es-EC', { ...options, timeZone: 'America/Guayaquil' });
const LIST_COLUMNS = [
  ['Orden', 8], ['Rack', 13], ['Pocillo', 9], ['Tubo', 14], ['CAM', 13], ['Insectario', 11], ['Especie', 30], ['Sexo', 9],
  ['Tejido', 12], ['Medio', 14], ['Ubicación actual', 24], ['Estado', 34], ['Consultado', 18],
];
/** All the values the rows have, never one picked among several. */
const values = (rows, field) => [...new Set(rows.map(r => r[field]).filter(v => !blank(v)))].join(' | ');

function listXlsx({ store, config, user, scan, sectionIndex }) {
  const rows = scanRows(parsed(scan), sectionIndex);
  if (!rows.length) return { error: msg('El escaneo no tiene tubos todavía'), problems: [] };
  const at = new Date();
  const when = ecuador({ dateStyle: 'short', timeStyle: 'short' }).format(at);
  const found = lookupAll(store, rows.map(r => r.id));
  const times = new Map();
  for (const r of rows) times.set(r.id, (times.get(r.id) ?? 0) + 1);
  const table = rows.map((r, n) => {
    const t = found.get(r.id);
    const here = t.locations.length === 1 && r.rack && r.well && (upper(t.locations[0].rack) !== r.rack || wellName(t.locations[0].well) !== r.well);
    const state = [
      t.rows.length > 1 ? `En ${t.rows.length} filas del libro` : t.rows.length ? 'En el libro' : t.locations.length ? 'Solo en la hoja de tubos' : 'Sin fila en el libro',
      samePlace(t.locations) ? null : 'varias ubicaciones en la hoja',
      here ? 'en otra ubicación en la hoja' : null,
      times.get(r.id) > 1 ? 'repetido en el escaneo' : null,
      r.unplaced ? 'posición sin confirmar' : null,
      r.said_empty ? 'conflicto: marcado vacío, pero se leyó este tubo' : null,
      r.rivals ? `conflicto: también se leyó ${r.rivals.join(', ')}` : null,
    ];
    const places = t.locations.map(l => [l.rack, l.well].filter(Boolean).join(' ')).join(' | ');
    return [n + 1, r.rack, r.well, r.id, ...['cam_id', 'insectary_id', 'species', 'sex', 'tissue', 'medium'].map(f => values(t.rows, f)), places, state.filter(Boolean).join('; '), when];
  });
  const synced = store.getSetting('lastSync');
  const about = [
    [{ v: `Escaneo ${scan.id}: ${scan.name}`, s: STYLE.title }],
    ...[
      `Hecho por: ${scan.owner_name} · revisión ${scan.rev} · ${rows.length} ${rows.length === 1 ? 'tubo' : 'tubos'}`,
      `Consultado en el libro: ${when} (hora de Ecuador)${synced ? `; última lectura del libro: ${ecuador({ dateStyle: 'short', timeStyle: 'short' }).format(new Date(synced))}` : ''}`,
      'Un tubo en varias filas del libro muestra todos sus valores, separados por « | ».',
    ].map(v => [{ v, s: STYLE.wrap }]),
  ];
  const header = LIST_COLUMNS.map(([v]) => ({ v, s: STYLE.header }));
  const day = new Intl.DateTimeFormat('en-CA', { timeZone: 'America/Guayaquil' }).format(at);
  const sheets = [
    { name: 'Lista', xml: tableXml([header, ...table], { widths: LIST_COLUMNS.map(([, w]) => w), freeze: 1 }) },
    { name: 'Léeme', xml: tableXml(about, { widths: [110] }) },
  ];
  return saveReport(config, user, `Lista-tubos-${day}-${scan.id}.xlsx`, workbook(sheets));
}

function anexo1({ store, config, user, scan, sectionIndex, fields }) {
  const { racks, issues, blocked } = scanRacks(scan, sectionIndex);
  const refused = msg('Todavía no se puede hacer el Anexo1: falta información');
  // One rack left out would make a deposit sheet that looks whole.
  if (!racks.length || blocked || issues.length)
    return { error: racks.length || issues.length ? refused : msg('Este escaneo no tiene ningún rack 8×12'), problems: issues.map(i => i.message), issues };
  const deposit = newDeposit(user);
  for (const f of ['responsable', 'ultracongelador']) if (text(fields[f])) deposit[f] = short(80)(fields[f]);
  // A field given with the request goes over the rack's own when it is about one rack; with several, it fills the gaps.
  deposit.racks = racks.map((r, k) => {
    const entry = r.entry(k);
    for (const f of RACK_FIELDS) if (text(fields[f]) && (racks.length === 1 || !entry[f])) entry[f] = short(80)(fields[f]);
    return entry;
  });
  const state = depositState(store, deposit, k => racks[k].reading).deposit;
  const made = createRackTools({ store, config }).depositReport(state, user);
  if (made.problems) return { error: refused, problems: made.problems, issues: depositIssues(state, scan) };
  return made.error ? made : { file: made.file, token: made.token, download: made.download, markdown: made.markdown };
}

/**
 * A saved scan (its row) as an .xlsx kept for `user`: 'list' (every tube in order, with what the workbook has of it)
 * or 'anexo1' (the LBI's deposit sheet, refused until every well and field is there). `sectionIndex`: that section only.
 * { file, token, download, markdown } or { error, problems }.
 */
export function exportScanXlsx({ store, config, user, scan, kind, sectionIndex = null, fields = {} }) {
  if (!['list', 'anexo1'].includes(kind)) throw shape('kind');
  if (sectionIndex !== null && !parsed(scan).sections[sectionIndex]) throw shape('sectionIndex');
  return (kind === 'list' ? listXlsx : anexo1)({ store, config, user, scan, sectionIndex, fields: object(fields) ? fields : {} });
}

// ---------------------------------------------------------------- the routes (/api/scans…, any signed-in person)
const noStore = { 'cache-control': 'private, no-store' };
/** The answer of a route: { status, body, headers?, tagged? }; throws what is refused. */
export function scansRoute({ store, config, method, path, body, user }) {
  const unknown = () => fail('NOT_FOUND', 404, msg('Escaneo no encontrado'));
  if (path === '/api/scans' && method === 'GET')
    return { status: 200, headers: noStore, body: { scans: store.listScans(user.id, 50).map(r => ({ id: r.id, name: r.name, rev: r.rev, ...scanCounts(parsed(r)), updated_at: r.updated_at, owner_name: r.owner_name })) } };
  if (path === '/api/scans/tubes' && method === 'GET') return { status: 200, tagged: true, body: tubeIndex(store) };
  if (path === '/api/scans/lookup' && method === 'POST') return { status: 200, body: lookupBatch(store, body?.ids) };
  const [, given, xlsx] = /^\/api\/scans\/([^/]+)(\/xlsx)?$/.exec(path) ?? [];
  if (!given || !(xlsx ? method === 'POST' : ['GET', 'PUT', 'DELETE'].includes(method))) return null;
  const id = given.toUpperCase();
  if (!SCAN_ID.test(id)) throw fail('INVALID_SCAN_ID', 400, msg('El ID del escaneo no es válido: ESC- y 6 letras o cifras, sin 0, 1, I ni O'));
  const scan = store.getScan(id);
  if (!scan && method !== 'PUT') throw unknown();
  if (xlsx) {
    if (isStale(scan, body?.expected_rev)) return scanConflict(scan);
    const sectionIndex = body?.sectionIndex ?? null;
    if (sectionIndex !== null && !Number.isInteger(sectionIndex)) throw shape('sectionIndex');
    const made = exportScanXlsx({ store, config, user, scan, kind: body?.kind, sectionIndex, fields: body?.fields ?? {} });
    if (!made.error) return { status: 200, body: { file: made.file, download: made.download, markdown: made.markdown } };
    const { error, problems = [], issues = [] } = made;
    const said = error.msg ? { message: error.text, messageMsg: error.msg } : { message: error };
    return { status: 400, body: { error: { code: 'NOT_READY', ...said, details: { problems, issues } }, problems } };
  }
  if (method === 'GET') return { status: 200, headers: noStore, body: { scan: scanView(scan) } };
  if (scan && scan.owner_id !== user.id && user.role !== 'admin') throw fail('FORBIDDEN', 403, msg('Solo quien hizo el escaneo o un administrador puede cambiarlo'));
  if (method === 'DELETE') return { status: 200, body: { ok: store.deleteScan(id) } };
  const doc = cleanDoc(body?.doc);
  const saved = store.saveScan({
    id,
    owner_id: user.id,
    owner_name: text(user.displayName) || user.username,
    name: short(120)(body.name) || scan?.name || defaultName(id, doc),
    expectedRev: body.rev,
    doc_json: JSON.stringify(doc),
  });
  if (saved.conflict) return scanConflict(saved.server);
  return { status: scan ? 200 : 201, headers: noStore, body: { scan: scanView(saved) } };
}

// ---------------------------------------------------------------- the assistant's tools
export const SCAN_TOOLS = [
  {
    type: 'function',
    function: {
      name: 'scan_get',
      description:
        "A tube scan saved in the app's Escáner tab, by its ID (ESC-XXXXXX, in the message): its racks (code, empty and missing wells, whether A1 is confirmed) and lists, the tubes in order with their CAM, species and place in the workbook (`offset`, `limit` page them) and `lookup`: tubes without a row, in several, or elsewhere. Read-only; rack_from_scan puts its racks in the deposit.",
      parameters: {
        type: 'object',
        properties: { scan: { type: 'string' }, offset: { type: 'integer' }, limit: { type: 'integer', description: '1 to 200, default 100' } },
        required: ['scan'],
      },
    },
  },
  {
    type: 'function',
    function: {
      name: 'rack_from_scan',
      description: [
        "Puts the racks of a scan of the Escáner tab (ESC-XXXXXX, see scan_get) into this chat's deposit proposal in «Cambios propuestos», as rack_read_photos does with photos; nothing is written until the person applies it. Only racks whose orientation the person confirmed in Escáner go in; `issues` names the others. A well in conflict stops it until the person settles it there.",
        "- `proposal`: the deposit (default: this chat's pending one, else a new one). A rack already in it is read again from the scan, keeping the wells changed in its table and the fields the scan does not give; one no longer in the scan is taken out.",
        "- `responsable`, `ultracongelador`, `batch`: as in rack_deposit, which also changes everything else afterwards.",
      ].join('\n'),
      parameters: {
        type: 'object',
        properties: { scan: { type: 'string' }, proposal: { type: 'string' }, responsable: { type: 'string' }, ultracongelador: { type: 'string' }, batch: { type: 'string' } },
        required: ['scan'],
      },
    },
  },
];
export const SCAN_TOOL_NAMES = new Set(SCAN_TOOLS.map(t => t.function.name));
export const NO_SCAN = 'No scan with that ID. Give the ID as the Escáner tab shows it (ESC- and 6 letters or digits); it is there once the person saved the scan.';

/** scan_get's answer. */
export function scanGet(store, args = {}) {
  const scan = findScan(store, args.scan);
  if (!scan) return { error: NO_SCAN };
  const doc = parsed(scan);
  const rows = scanRows(doc);
  const found = lookupAll(store, rows.map(r => r.id));
  const all = [...found.values()];
  const offset = Math.max(0, Math.trunc(Number(args.offset)) || 0);
  const limit = Math.min(200, Math.max(1, Math.trunc(Number(args.limit)) || 100));
  // As many IDs as help; the count says how many there are.
  const some = list => ({ count: list.length, ...(list.length ? { tubes: list.slice(0, 60).map(t => t.tube_id) } : {}) });
  const out = {
    scan: scan.id,
    name: scan.name,
    made_by: scan.owner_name,
    rev: scan.rev,
    updated_at: scan.updated_at,
    sections: doc.sections.map((s, k) => {
      if (s.kind === 'list') return { section: k + 1, kind: 'list', ...(s.name ? { name: s.name } : {}), tubes: s.items.filter(i => i.id).length };
      const cells = Object.entries(s.cells);
      const placed = s.orientation !== 'relative';
      const open = unsettled(s);
      return {
        section: k + 1,
        kind: 'rack',
        rack_id: s.rackId,
        orientation: s.orientation,
        ...(s.codeSeen ? { code_beside: s.codeBeside ?? 'A12' } : { code_seen: false }),
        tubes: cells.filter(([, c]) => c.id).length,
        ...(placed
          ? { empty: cells.filter(([, c]) => c.empty).map(([w]) => w), missing: WELLS.filter(w => !s.cells[w]?.id && !s.cells[w]?.empty) }
          : { note: 'A1 is not known yet: the person confirms the orientation in Escáner.' }),
        ...(open.length ? { to_settle: Object.fromEntries(open.map(([w, c]) => [w, [c.id, ...c.rivals].filter(Boolean)])) } : {}),
        ...Object.fromEntries(RACK_FIELDS.filter(f => s[f]).map(f => [f, s[f]])),
      };
    }),
    lookup: {
      synced_at: store.getSetting('lastSync'),
      tubes: all.length,
      with_row: all.filter(t => t.found).length,
      without_row: some(all.filter(t => !t.found)),
      several_rows: some(all.filter(t => t.rows.length > 1)),
      several_places: some(all.filter(t => !samePlace(t.locations))),
    },
    total: rows.length,
    offset,
    tubes: rows.slice(offset, offset + limit).map((r, k) => {
      const t = found.get(r.id);
      const at = t.locations.map(l => [l.rack, l.well].filter(Boolean).join(' '));
      const sample = Object.entries({ cam: 'cam_id', insectary_id: 'insectary_id', species: 'species', sex: 'sex', sample: 'sample_type' }).map(([key, field]) => [key, values(t.rows, field)]);
      const item = { n: offset + k + 1, section: r.section + 1, rack: r.rack, well: r.well, tube: r.id, ...Object.fromEntries(sample), in_sheet_at: at.join(' | '), ...(t.found ? {} : { no_row: true }), ...(r.rivals || r.said_empty ? { conflict: [...(r.said_empty ? ['marked empty'] : []), ...(r.rivals ?? [])].join(', ') } : {}) };
      return Object.fromEntries(Object.entries(item).filter(([, v]) => v !== null && v !== ''));
    }),
  };
  const next = n => (offset + n < rows.length ? { next_offset: offset + n } : {});
  return fitList({ ...out, ...next(out.tubes.length) }, 'tubes', RESULT_BUDGET - 400, next).out;
}
