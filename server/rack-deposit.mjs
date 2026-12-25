// A deposit of racks at the LBI freezer, as the assistant's «Cambios propuestos» shows it
// (docs/assistant-tools-rack-reader.md): one proposal per chat holding every rack read there, each rack with
// its wells (A1..H12, from rack_read_photos' reading placed by the corner its code sits beside), the deposit
// sheet's fields (Anexo1: responsable, freezer, shelf, rack row, box) and what the workbook's tube-locations
// sheet would need: new rows for tubes it does not have, the rack or the well of those it has elsewhere.
// Nothing here writes: server/assistant.mjs saves the changes as a proposal (the person presses «Aplicar»).
//
// The page_json of such a proposal holds { photos, deposit }: deposit = { responsable, ultracongelador, batch,
// racks: [entry], xlsx?, drive? }, an entry = { reading, rack_id, code_beside, confirmed, estanteria,
// fila_de_rack, caja, fill, empty } as given, plus what depositState works out for the table (wells …).

import { DatabaseSync } from 'node:sqlite';
import { sourceState } from './replica.mjs';
import { COLS, RACK_ID, ROW_LETTERS, ROWS, WELLS, fillOrder, sequenceFit, wellOf } from './rack-reader.mjs';
import { moduleMap } from './schema.mjs';
import { msg } from './messages.mjs';

export const FREEZER = 'LBI062';
/** A tube's ID, upper case (FS50849233). */
export const TUBE = /^[A-Z]{2}\d{6,10}$/;
const text = v => (v === null || v === undefined ? '' : String(v).trim());
const upper = v => text(v).toUpperCase();
const blank = v => ['', 'NA', 'N/A', 'NOT_COLLECTED', 'NOT_PROVIDED'].includes(upper(v));

/** The workbook's tube-locations sheet (Ithomiini_tube_locations_18Jun26), or null. */
export const tubeSheet = () => [...moduleMap.keys()].find(s => /tube_locations/i.test(s)) ?? null;

/** The well name, tidy (a1 → A1), or null. */
export function wellName(value) {
  const m = /^([A-Ha-h])\s*0?(\d{1,2})$/.exec(text(value));
  return m && Number(m[2]) >= 1 && Number(m[2]) <= COLS ? `${m[1].toUpperCase()}${Number(m[2])}` : null;
}

/** The fields a rack of the deposit sheet needs, and the deposit's own (said empty to the person until given). */
export const RACK_FIELDS = ['estanteria', 'fila_de_rack', 'caja'];
export const DEPOSIT_FIELDS = ['responsable', 'ultracongelador'];

/**
 * Columns of the tube-locations sheet a deposit also fills when the sheet has them (it has none of these on
 * 29 Oct 2026: Sort, Tube_ID, Rack_ID, Tube_location, Batch, permits, Sanger's IDs, Exclude).
 */
const PLACE_COLUMNS = [
  [/^(freezer|ultracongelador)$/i, (d, r) => d.ultracongelador],
  [/^(shelf|estanter[ií]a)$/i, (d, r) => r.estanteria],
  [/^(rack[ _]?row|fila[ _]de[ _]rack)$/i, (d, r) => r.fila_de_rack],
  [/^(box|caja|nro\.? ?caja)$/i, (d, r) => r.caja],
];

/**
 * Where the tubes of a reading are with its code beside `codeBeside` ('A12' or 'H12'), or as the reading
 * placed them (null): { mapping, wells: Map well → tube, disputed: [wells the photos disagree on], seen: Set of
 * wells with a code square not read } — null when the reading has no corner to place it by.
 */
export function placeReading(reading, codeBeside = null) {
  const corner = reading.code_corner;
  let mapping = reading.mapping ?? null;
  if (codeBeside && corner) mapping = ['m1', 'm2'].find(m => wellOf(m, ...corner) === codeBeside) ?? mapping;
  if (!mapping) return null;
  // Readings made before 29 Oct kept their wells only (as read).
  if (!reading.frame_cells) {
    if (mapping !== reading.mapping || !reading.wells) return null;
    const disputed = (reading.conflicts ?? []).flatMap(c => c.wells ?? []);
    return { mapping, wells: new Map(Object.entries(reading.wells)), disputed, seen: new Set() };
  }
  const wells = new Map();
  for (const [k, id] of Object.entries(reading.frame_cells)) wells.set(wellOf(mapping, ...k.split(',').map(Number)), id);
  const asWell = name => {
    const m = /^R(\d+)C(\d+)$/.exec(name ?? '');
    return m ? wellOf(mapping, Number(m[2]) - 1, Number(m[1]) - 1) : null;
  };
  const disputed = [...new Set((reading.conflicts ?? []).flatMap(c => [c.photo_position, c.also_at, c.kept_at].map(asWell).filter(Boolean)))];
  const seen = new Set((reading.seen ?? []).map(k => wellOf(mapping, ...k.split(',').map(Number))));
  return { mapping, wells, disputed, seen };
}

/** The cell [column, row] of a reading a well has under mapping 'm1' (wellOf the other way round). */
export const cellOf = well => [COLS - Number(well.slice(1)), ROW_LETTERS.indexOf(well[0])];
/** The two wells the tube beside the code can be in these photos (one per mirror: A12 or H1 on FK00274230). */
export const codeOptions = reading => (reading.code_corner ? ['m1', 'm2'].map(m => wellOf(m, ...reading.code_corner)) : []);
/** The well beside which a reading's code sits under its own placing (A12 on FK00274230), or null. */
export const codeBesideOf = reading => (reading.code_corner && reading.mapping ? wellOf(reading.mapping, ...reading.code_corner) : null);

/**
 * One rack's wells as the deposit has them: the reading placed by the entry's corner, the person's `fill`
 * (wells the photos did not read, from the tubes' side labels) and `empty`. Returns { wells: Map, empty: Set,
 * missing: [wells nobody has said], problems, code_beside, checked_by_ids }; wells null when A1 is not known.
 */
export function rackWells(reading, entry) {
  const options = codeOptions(reading);
  if (entry.code_beside && options.length && !options.includes(entry.code_beside))
    return { wells: null, empty: new Set(), missing: [...WELLS], problems: [`In these photos the rack code can only be beside ${options.join(' or ')}, not ${entry.code_beside}.`], code_beside: null, checked_by_ids: false };
  const placed = placeReading(reading, entry.code_beside ?? null);
  if (!placed) return { wells: null, empty: new Set(), missing: [...WELLS], problems: ['A1 is not known for this rack: ' + (reading.orientation?.note ?? 'ask the person.')], code_beside: null, checked_by_ids: false };
  const wells = new Map(placed.wells);
  // Placed by its FluidX code against the tubes' IDs (merge.ts orient): nothing is made of it until the person says.
  const problems = entry.confirmed || entry.code_beside ? [] : [...(reading.orientation?.problems ?? [])];
  // Wells the photos disagree on: the person says which tube (fill) or that it is empty.
  for (const w of placed.disputed) wells.delete(w);
  const empty = new Set((Array.isArray(entry.empty) ? entry.empty : []).map(wellName).filter(Boolean));
  for (const [w, id] of Object.entries(entry.fill && typeof entry.fill === 'object' ? entry.fill : {})) {
    const well = wellName(w);
    const tube = upper(id);
    if (!well || !TUBE.test(tube)) problems.push(`${w} = ${id} is not a well and a tube ID.`);
    else if (wells.has(well) && wells.get(well) !== tube && !placed.disputed.includes(well)) problems.push(`${well} was read as ${wells.get(well)}, not ${tube}.`);
    else wells.set(well, tube);
  }
  for (const w of empty) wells.delete(w);
  // The person's edits of the table's rows, routed into the rack (routeRowEdit): `set` {well: tube, or null for a
  // well whose tube they moved away}, over the reading and the fill, as said; `moves` [{ tube, from, to }]: a tube
  // moved in its row to a well holding another tube, a conflict both wells show until the person resolves it on the
  // grid (it goes through once `to` is free, or holds that tube; gone once `from` no longer holds it).
  const before = new Map(wells);
  const edits = [];
  for (const [w, id] of Object.entries(entry.set && typeof entry.set === 'object' ? entry.set : {})) {
    const well = wellName(w);
    if (!well) continue;
    if (id === null || id === '') wells.delete(well);
    else {
      wells.set(well, upper(id));
      empty.delete(well);
    }
  }
  for (const [well, tube] of wells) {
    if (before.get(well) === tube) continue;
    const from = [...before].find(([w, t]) => t === tube && w !== well && wells.get(w) !== tube)?.[0];
    if (from) edits.push({ tube, field: 'Tube_location', ai: from });
    else if (before.has(well)) edits.push({ tube, field: 'Tube_ID', ai: before.get(well) });
  }
  const conflicts = [];
  for (const m of Array.isArray(entry.moves) ? entry.moves : []) {
    const from = wellName(m?.from);
    const to = wellName(m?.to);
    const tube = upper(m?.tube);
    // Where the tube is now (its row's well, or wherever the grid has it since): gone from the rack, nothing waits.
    const at = wells.get(from) === tube ? from : [...wells].find(([, t]) => t === tube)?.[0];
    if (!at || !to || at === to) continue;
    const other = wells.get(to);
    if (other && other !== tube) {
      conflicts.push({ tube, from: at, to, other });
      edits.push({ tube, field: 'Tube_location', ai: at, value: to, conflict: true });
      continue;
    }
    wells.delete(at);
    wells.set(to, tube);
    empty.delete(to);
    edits.push({ tube, field: 'Tube_location', ai: at });
  }
  const twice = [...wells.values()].filter((id, n, all) => all.indexOf(id) !== n);
  if (twice.length) problems.push(`${[...new Set(twice)].join(', ')} on two wells.`);
  const missing = WELLS.filter(w => !wells.has(w) && !empty.has(w)).sort((a, b) => fillOrder(a) - fillOrder(b));
  const fit = sequenceFit(wells);
  const code_beside = reading.code_corner ? wellOf(placed.mapping, ...reading.code_corner) : null;
  return { wells, empty, missing, disputed: placed.disputed.filter(w => missing.includes(w)), problems, code_beside, checked_by_ids: fit.pairs >= 10 && fit.fit >= 0.8 * fit.pairs, seen: placed.seen, conflicts, edits };
}

/** A well as the rack turned (its code beside the other corner): the photos' other mirror, A1 ↔ H12. */
export const turnedWell = well => {
  const w = wellName(well);
  return w ? `${ROW_LETTERS[ROWS - 1 - ROW_LETTERS.indexOf(w[0])]}${COLS + 1 - Number(w.slice(1))}` : well;
};
/** The wells the person set in a rack's rows (set, moves) and those said empty, turned with the rack so they stay on their tubes. */
export function turnWells(entry) {
  if (entry.set) entry.set = Object.fromEntries(Object.entries(entry.set).map(([w, t]) => [turnedWell(w), t]));
  if (entry.moves) entry.moves = entry.moves.map(m => ({ ...m, from: turnedWell(m.from), to: turnedWell(m.to) }));
  if (Array.isArray(entry.empty)) entry.empty = entry.empty.map(turnedWell);
}

/**
 * The columns of the tube-locations rows the rack decides (the rack is their single source): Tube_ID and
 * Tube_location edited in a row go into the grid (routeRowEdit), Rack_ID is the rack's field, Sort is numbered
 * on its own. The rows' other columns stay editable, carried through each recompute by the tube.
 */
export const RACK_ROW_FIELDS = ['Tube_ID', 'Tube_location', 'Rack_ID', 'Sort'];

/** The rack (index), well and tube a row of the deposit's proposal stands for, in the deposit as shown; or null. */
export function rowWell(shown, row) {
  const tube = upper(row?.values?.Tube_ID);
  for (const [k, r] of (shown?.racks ?? []).entries())
    for (const [well, w] of Object.entries(r.wells ?? {}))
      if (w.t && (row.create ? w.s === 'new' && w.t === tube : w.s === 'moved' && w.r === row.recordId)) return { rack: k, well, tube: w.t };
  return null;
}

/**
 * A cell of a deposit row edited (`at` from rowWell), routed into the rack: `deposit` as given (its racks as
 * rackInput) is changed; `wellsOf(k)` the wells rack k has now (rackWells, after earlier edits). Tube_ID sets that
 * well's tube; Tube_location moves the tube there (a well holding another tube: a conflict on both, not
 * overwritten); Rack_ID and Sort are refused. { error: msg() } refuses, nothing changed; { renamed: [old, new] }.
 */
export function routeRowEdit(deposit, at, field, value, wellsOf) {
  const entry = deposit.racks?.[at.rack];
  if (field === 'Rack_ID') return { error: msg('Rack_ID se cambia en los datos del rack (el campo «Rack» junto a su cuadrícula)') };
  if (field === 'Sort') return { error: msg('Sort es automático: no se cambia a mano') };
  const now = entry ? wellsOf(at.rack) : null;
  const from = now && [...now].find(([, t]) => t === at.tube)?.[0];
  if (!from) return { error: msg('{tube} ya no está en la cuadrícula del rack: mira la cuadrícula', { tube: at.tube }) };
  const typed = text(value);
  entry.set = { ...(entry.set ?? {}) };
  if (field === 'Tube_ID') {
    const tube = typed.toUpperCase();
    if (!tube) return { error: msg('El ID del tubo no puede quedar vacío: se mantiene {tube}', { tube: at.tube }) };
    if (!TUBE.test(tube)) return { error: msg('{value} no es un ID de tubo (dos letras y de 6 a 10 cifras): se mantiene {tube}', { value: typed, tube: at.tube }) };
    if (tube === at.tube) return {};
    for (const [k, r] of deposit.racks.entries()) {
      const there = [...(wellsOf(k) ?? [])].find(([, t]) => t === tube)?.[0];
      if (there) return { error: msg('{tube} ya está en {rack} {well}: cámbialo en la cuadrícula', { tube, rack: r.rack_id ?? `rack ${k + 1}`, well: there }) };
    }
    entry.set[from] = tube;
    // A move of this tube still waiting (a conflict) goes on under its new ID.
    entry.moves = (entry.moves ?? []).map(m => (upper(m.tube) === at.tube ? { ...m, tube } : m));
    return { renamed: [at.tube, tube] };
  }
  if (field === 'Tube_location') {
    const to = wellName(typed);
    if (!to) return { error: msg('{value} no es un pocillo (A1 a H12): se mantiene {well}', { value: typed || '—', well: from }) };
    // A move typed again replaces the one waiting; back to its own well, nothing waits.
    entry.moves = (entry.moves ?? []).filter(m => upper(m.tube) !== at.tube);
    if (to === from) return {};
    const other = now.get(to);
    if (other && other !== at.tube) {
      entry.moves.push({ tube: at.tube, from, to });
      return {};
    }
    entry.set[from] = null;
    entry.set[to] = at.tube;
    entry.empty = (entry.empty ?? []).filter(e => wellName(e) !== to);
    return {};
  }
  return { error: msg('{field} no se cambia aquí', { field }) };
}

/**
 * The tubes that rows [{ sheet, row_num, values_json }] of the workbook's copy hold, in any tube column: per ID
 * `rows`, the samples (CAM, Insectary ID, species, sex, tissue, medium), and `locations`, every row it has in the
 * tube-locations sheet, by row (two rows are two places: neither is dropped). `known(id)`: the IDs wanted.
 */
const TUBE_FIELD = /^(?:[FM]_)?Tube_\d(?:_id)?(?:_LEGS)?$|^Tube_ID$|^Tube$/i;
const SKIP_SHEETS = /tube_locations|manifest/i;
const LOCATIONS = /tube_locations/i;
function tubesIn(rows, known) {
  const found = new Map();
  const at = id => found.get(id) ?? found.set(id, { rows: [], locations: [] }).get(id);
  for (const row of rows) {
    const v = JSON.parse(row.values_json);
    if (LOCATIONS.test(row.sheet)) {
      const id = upper(v.Tube_ID);
      if (known(id)) at(id).locations.push({ rack: text(v.Rack_ID) || null, well: text(v.Tube_location) || null, sheet: row.sheet, row: row.row_num });
      continue;
    }
    if (SKIP_SHEETS.test(row.sheet)) continue;
    for (const [field, value] of Object.entries(v)) {
      if (!TUBE_FIELD.test(field)) continue;
      const id = upper(value);
      if (!known(id)) continue;
      const stem = field.replace(/_id(_LEGS)?$/i, '').replace(/^Tube_ID$/i, 'Tube');
      const n = /Tube_(\d)/i.exec(field)?.[1];
      const tissue = /_LEGS$/i.test(field) ? 'LEGS' : text(v[`${stem}_tissue`]) || null;
      const medium = [n && v[`T${n}_Preservation_medium`], v.Preservation_medium].find(x => !blank(x));
      const insectary = [v.Insectary_ID, v.Insectary_id].find(x => !blank(x));
      at(id).rows.push({
        sheet: row.sheet,
        row: row.row_num,
        field,
        cam_id: text(v.CAM_ID) || null,
        insectary_id: insectary ? text(insectary) : null,
        species: text(v.SPECIES ?? v.Species) || null,
        subspecies: text(v.Subspecies_Form) || null,
        sex: blank(v.Sex) ? null : text(v.Sex),
        tissue,
        medium: medium ? text(medium) : null,
        sample_type: [medium && text(medium), tissue].filter(Boolean).join(' · ') || null,
      });
    }
  }
  for (const f of found.values()) f.locations.sort((a, b) => a.row - b.row);
  return found;
}

/** What the sheets' copy would be made from now (sourceState), kept while the app's database is as it was. */
const states = new WeakMap();
function stateNow(store, again = false) {
  const version = store.copyVersion?.() ?? null;
  const hit = states.get(store);
  if (!again && version !== null && hit?.version === version) return hit.state;
  const state = sourceState(store.db);
  states.set(store, { version, state });
  return state;
}
/**
 * The rows holding some tubes, by the index of the sheets' copy (`copy`: its file, server/replica.mjs), or null when
 * there is no copy or the workbook changed since it was made: the caller reads every row then.
 */
function rowsByCopy(store, copy, ids) {
  let db = null;
  try {
    db = new DatabaseSync(copy, { readOnly: true });
    const made = db.prepare("SELECT value FROM _meta WHERE key = 'state'").get()?.value;
    if (!made || (made !== stateNow(store) && made !== stateNow(store, true))) return null;
    const found = db.prepare('SELECT DISTINCT _id FROM tubes WHERE tube IN (SELECT value FROM json_each(?))').all(JSON.stringify(ids));
    return store.db
      .prepare('SELECT sheet, row_num, values_json FROM records WHERE missing = 0 AND id IN (SELECT value FROM json_each(?)) ORDER BY rowid')
      .all(JSON.stringify(found.map(r => r._id)));
  } catch {
    return null;
  } finally {
    db?.close();
  }
}

/**
 * Tube IDs looked up in every tube column of the workbook (tubes_lookup): per ID the rows holding it and its
 * places in the tube-locations sheet (tubesIn); `location`: the first of them; `not_found`: IDs no row has.
 * `copy`: the sheets' copy, whose index of tubes is used while it is up to date.
 */
export function lookupTubes(store, list, { copy = null } = {}) {
  const ids = [...new Set(list.map(upper).filter(Boolean))].slice(0, 2000);
  const indexed = ids.length && copy ? rowsByCopy(store, copy, ids) : null;
  const rows = indexed ?? (ids.length
    ? store.db
        .prepare(
          `SELECT DISTINCT r.sheet, r.row_num, r.values_json FROM records r, json_each(r.values_json) j
           WHERE r.missing = 0 AND j.type = 'text' AND upper(trim(j.value)) IN (SELECT value FROM json_each(?))`,
        )
        .all(JSON.stringify(ids))
    : []);
  const asked = new Set(ids);
  const found = tubesIn(rows, id => asked.has(id));
  const tubes = ids.map(id => {
    const { rows, locations } = found.get(id) ?? { rows: [], locations: [] };
    const [first] = locations;
    return { tube_id: id, rows, locations, ...(first ? { location: { rack: first.rack, well: first.well, sheet: first.sheet } } : {}) };
  });
  return {
    asked: ids.length,
    found: tubes.filter(t => t.rows.length).length,
    not_found: tubes.filter(t => !t.rows.length).map(t => t.tube_id),
    tubes: tubes.filter(t => t.rows.length || t.location),
  };
}

/** Every tube of the workbook: Map ID → { rows, locations } as tubesIn has them (what is not a tube's ID, NA…, left out). */
export function everyTube(store) {
  const sheets = [...moduleMap].filter(([id, m]) => LOCATIONS.test(id) || (!SKIP_SHEETS.test(id) && m.fields.some(f => TUBE_FIELD.test(f.key)))).map(([id]) => id);
  const rows = store.db
    .prepare('SELECT sheet, row_num, values_json FROM records WHERE missing = 0 AND sheet IN (SELECT value FROM json_each(?))')
    .iterate(JSON.stringify(sheets));
  return tubesIn(rows, id => TUBE.test(id));
}

/**
 * What a rack entry keeps as given (the rest depositState works out again each time). `scan`: { id, section }, the
 * Escáner scan a rack came from (server/scans.mjs) instead of photos. `code_beside` only once the person confirmed it:
 * until then it is what depositState worked out, not their word.
 */
export const RACK_INPUT = ['reading', 'photos', 'rack_id', 'code_beside', 'confirmed', 'estanteria', 'fila_de_rack', 'caja', 'fill', 'empty', 'set', 'moves', 'scan'];
export const rackInput = entry => Object.fromEntries(RACK_INPUT.filter(k => entry?.[k] !== undefined && (k !== 'code_beside' || entry.confirmed === true)).map(k => [k, entry[k]]));

/** A new deposit for the person signed in: the freezer LBI062 and their name as responsable (said, to confirm). */
export const newDeposit = user => ({
  responsable: text(user?.displayName ?? user?.display_name ?? user?.username) || '',
  responsable_default: true,
  ultracongelador: FREEZER,
  racks: [],
});

/**
 * The deposit as the table shows it, and the changes it implies in the tube-locations sheet: per rack its
 * wells (`wells[well] = { t: tube, s: 'new' | 'moved' | 'same' | 'check', r: recordId, was: { rack, well } }`;
 * `s: 'empty'` for a well said empty; wells nobody said are in `missing`), the tubes no sheet of the workbook
 * has (`need_rows`: they need their rows, never invented), the sheet's tubes on this rack the photos do not
 * show there (`elsewhere`), tubes with two rows in the sheet (`duplicates`). `readingOf(token)` reads a reading
 * (its owner's); `changes` / `newRows` as propose_changes takes them; `reason` the proposal's.
 */
export function depositState(store, deposit, readingOf) {
  const sheet = tubeSheet();
  const columns = new Set(moduleMap.get(sheet)?.fields.map(f => f.key) ?? []);
  const racks = [];
  for (const entry of deposit.racks ?? []) {
    const reading = readingOf(entry.reading);
    if (!reading) {
      racks.push({ ...entry, wells: {}, missing: [...WELLS], problems: ['Its reading is gone: read the photos again.'] });
      continue;
    }
    const placed = rackWells(reading, entry);
    const rack_id = upper(entry.rack_id || reading.rack_id) || null;
    racks.push({
      ...entry,
      rack_id,
      rack_id_read: !!reading.rack_id && upper(reading.rack_id) === rack_id,
      code_beside: placed.code_beside,
      code_read: !!reading.code_corner,
      code_options: codeOptions(reading),
      // The code's corner taken by default, not yet confirmed by the person (a FluidX rack's needs no word: orient).
      assumed: !entry.confirmed && !!reading.orientation?.assumed && placed.code_beside === codeBesideOf(reading),
      checked_by_ids: placed.checked_by_ids,
      tubes_read: Object.keys(reading.frame_cells ?? reading.wells ?? {}).length,
      _wells: placed.wells,
      _empty: placed.empty,
      conflicts: placed.conflicts ?? [],
      edits: placed.edits ?? [],
      missing: placed.missing,
      disputed: placed.disputed ?? [],
      problems: [...placed.problems, ...(rack_id && !RACK_ID.test(rack_id) ? [`${rack_id} is not a rack code (FK…, FH…, FE…, SA… and 8 digits).`] : []), ...(rack_id ? [] : ['The rack code was not read: ask the person for it (printed beside a corner).'])],
    });
  }
  // The same tube on two racks of the deposit (twice on one rack is rackWells' «on two wells»).
  const onRack = new Map();
  for (const r of racks) for (const id of new Set(r._wells?.values() ?? [])) onRack.set(id, [...(onRack.get(id) ?? []), r]);
  for (const r of racks)
    for (const id of new Set(r._wells?.values() ?? []))
      if (onRack.get(id).length > 1) r.problems.push(`${id} is on ${onRack.get(id).map(x => x.rack_id ?? '?').join(' and ')}.`);
  const ids = [...onRack.keys()];
  const rackIds = racks.map(r => r.rack_id).filter(Boolean);
  const byTube = new Map();
  const byRack = new Map();
  if (sheet && (ids.length || rackIds.length))
    for (const row of store.db
      .prepare(
        `SELECT id, row_num, values_json FROM records WHERE sheet = ? AND missing = 0 AND (
           upper(trim(json_extract(values_json, '$.Tube_ID'))) IN (SELECT value FROM json_each(?))
           OR upper(trim(json_extract(values_json, '$.Rack_ID'))) IN (SELECT value FROM json_each(?)))`,
      )
      .all(sheet, JSON.stringify(ids), JSON.stringify(rackIds))) {
      const v = JSON.parse(row.values_json);
      const r = { id: row.id, row: row.row_num, tube: upper(v.Tube_ID), rack: upper(v.Rack_ID), well: wellName(v.Tube_location) ?? text(v.Tube_location) };
      byTube.set(r.tube, [...(byTube.get(r.tube) ?? []), r]);
      if (r.rack) byRack.set(r.rack, [...(byRack.get(r.rack) ?? []), r]);
    }
  let sort = null;
  if (sheet && columns.has('Sort'))
    sort = Number(store.db.prepare("SELECT max(CAST(json_extract(values_json, '$.Sort') AS INTEGER)) n FROM records WHERE sheet = ? AND missing = 0").get(sheet).n) || 0;
  const need = new Set(ids.length ? lookupTubes(store, ids).not_found : []);
  // Rows the person took out of the table (by tube): not drafted again until they bring them back.
  const leftOut = new Set((Array.isArray(deposit.left_out) ? deposit.left_out : []).map(upper));
  const changes = [];
  const newRows = [];
  // Where a rack's wells were read, for its rows' notes: the person's scan (Escáner), else the photos.
  const scanned = r => (r.scan?.id ? `Escáner ${r.scan.id}` : null);
  const out = racks.map(r => {
    const { _wells, _empty, ...entry } = r;
    const wells = {};
    for (const w of _empty ?? []) wells[w] = { s: 'empty' };
    const counts = { new: 0, moved: 0, same: 0, check: 0 };
    const duplicates = [];
    const ready = !!_wells && !!r.rack_id && RACK_ID.test(r.rack_id) && !r.problems.length;
    for (const [well, tube] of [...(_wells ?? [])].sort((a, b) => fillOrder(a[0]) - fillOrder(b[0]))) {
      const rows = byTube.get(tube) ?? [];
      const here = rows.find(x => x.rack === r.rack_id && x.well === well);
      let cell;
      if (here) cell = { t: tube, s: 'same', r: here.id };
      else if (rows.length > 1) {
        cell = { t: tube, s: 'check', was: rows.map(x => ({ rack: x.rack, well: x.well })) };
        duplicates.push(tube);
      } else if (rows.length === 1) {
        const old = rows[0];
        cell = { t: tube, s: 'moved', r: old.id, was: { rack: old.rack || null, well: old.well || null } };
        if (ready && !leftOut.has(tube)) {
          const values = {};
          if (old.rack !== r.rack_id) values.Rack_ID = r.rack_id;
          if (old.well !== well) values.Tube_location = well;
          changes.push({ recordId: old.id, values, note: `Antes: ${old.rack || '—'} ${old.well || '—'}; ${scanned(r) ?? 'las fotos del rack'}: ${r.rack_id} ${well}` });
        }
      } else {
        cell = { t: tube, s: 'new' };
        if (ready && !leftOut.has(tube)) {
          const values = { Tube_ID: tube, Rack_ID: r.rack_id, Tube_location: well };
          if (sort !== null) values.Sort = ++sort;
          if (text(deposit.batch) && columns.has('Batch')) values.Batch = text(deposit.batch);
          for (const [pattern, of] of PLACE_COLUMNS) {
            const column = [...columns].find(c => pattern.test(c));
            const value = column && text(of(deposit, r));
            if (value) values[column] = value;
          }
          newRows.push({ sheet, values, note: `Rack ${r.rack_id}, ${well}: ${scanned(r) ? `escaneado (${scanned(r)})` : 'leído de las fotos'}` });
        }
      }
      if (need.has(tube)) cell.n = 1;
      counts[cell.s]++;
      wells[well] = cell;
    }
    const placedTubes = new Set(_wells?.values() ?? []);
    const elsewhere = (byRack.get(r.rack_id) ?? [])
      .filter(x => !placedTubes.has(x.tube))
      .map(x => ({ tube: x.tube, well: x.well }))
      .sort((a, b) => (fillOrder(a.well ?? 'A1') || 0) - (fillOrder(b.well ?? 'A1') || 0));
    // Wells where the sheet records another tube of this rack (one the photos do not show there): marked on the grid.
    const sheet_here = Object.fromEntries(elsewhere.filter(e => wellName(e.well)).map(e => [wellName(e.well), e.tube]));
    return {
      ...entry,
      wells,
      sheet_here,
      counts: { ...counts, empty: _empty?.size ?? 0, missing: r.missing.length },
      need_rows: [...(_wells?.values() ?? [])].filter(t => need.has(t)),
      elsewhere,
      duplicates,
      unset: RACK_FIELDS.filter(f => !text(r[f])),
    };
  });
  const unset = [...DEPOSIT_FIELDS.filter(f => !text(deposit[f])), ...(deposit.responsable_default && text(deposit.responsable) ? ['responsable (assumed: the person signed in)'] : [])];
  const codes = out.map(r => r.rack_id ?? '?');
  const told = [
    newRows.length ? `${newRows.length} ${newRows.length === 1 ? 'tubo nuevo' : 'tubos nuevos'}` : null,
    changes.length ? `${changes.length} con otra posición` : null,
  ].filter(Boolean);
  const reason = `Depósito LBI · ${codes.length === 1 ? 'rack' : 'racks'} ${codes.join(', ')}${told.length ? `: ${told.join(', ')}` : ': sin cambios en la hoja'}`;
  return { sheet, deposit: { ...deposit, sheet, racks: out, unset }, changes, newRows, reason };
}

/**
 * Whether a deposit can be written as the Anexo1 sheet: every well of every rack read, filled or said empty, and
 * (`fields`) the sheet's fields given: responsable, freezer, and per rack shelf, rack row and box.
 */
export function depositProblems(deposit, { fields = true, responsable = true } = {}) {
  const problems = [];
  if (responsable && !text(deposit.responsable)) problems.push('responsable: the person depositing the samples.');
  if (fields && !text(deposit.ultracongelador)) problems.push('ultracongelador: the freezer (LBI062).');
  for (const [k, r] of (deposit.racks ?? []).entries()) {
    const name = `Rack ${k + 1} (${r.rack_id ?? 'code not read'})`;
    for (const p of r.problems ?? []) problems.push(`${name}: ${p}`);
    const unset = fields ? RACK_FIELDS.filter(f => !text(r[f])) : [];
    if (unset.length) problems.push(`${name}: ${unset.join(', ')} not given: ask the person.`);
    for (const c of r.conflicts ?? []) problems.push(`${name}: ${c.tube} was moved to ${c.to} in the table, but ${c.other} is there: the person resolves it on the grid.`);
    const disputed = r.disputed ?? [];
    if (disputed.length) problems.push(`${name}: the photos disagree on ${disputed.join(', ')}: ask the person which tube is there (fill) or whether it is empty.`);
    const open = (r.missing ?? []).filter(w => !disputed.includes(w));
    if (open.length) problems.push(`${name}: no tube for ${open.join(', ')}: give each (its side label) or say it is empty.`);
  }
  return problems;
}

/**
 * Whether the tube-locations changes (the .xlsx to paste by hand) can be made: the same rule as the deposit sheet's
 * wells (every well read, filled or said empty; no conflict, no problem, the rack code known), without the deposit
 * sheet's own fields (responsable, shelf, rack row, box), which the tube-locations sheet does not have.
 */
export const changesProblems = deposit => {
  const problems = depositProblems(deposit, { fields: false, responsable: false });
  if (!deposit.racks?.length) problems.push('No rack in this deposit yet: read its photos (rack_read_photos).');
  return problems;
};

const FIELD_NAMES = { estanteria: msg('Estantería'), fila_de_rack: msg('Fila de rack'), caja: msg('Nro. Caja') };
/** Something to settle in a section (from 0) of an Escáner scan, in the person's words. */
export const scanIssue = (section, m) => ({ section, message: m.text, messageMsg: m.msg });
/** What the racks a deposit (depositState's) has from a scan (server/scans.mjs) still need. */
export function depositIssues(deposit, scan) {
  return deposit.racks
    .filter(r => r.scan?.id === scan.id)
    .flatMap(r => {
      const rack = r.rack_id ?? `Rack ${r.scan.section + 1}`;
      const add = (list, m) => (list?.length ? [scanIssue(r.scan.section, m)] : []);
      return [
        ...(r.problems ?? []).map(p => ({ section: r.scan.section, message: `${rack}: ${p}` })),
        ...add(r.missing, msg('{rack}: sin tubo ni marcados como vacíos: {wells}', { rack, wells: r.missing })),
        ...add(r.unset, msg('{rack}: falta {fields}', { rack, fields: r.unset?.map(f => FIELD_NAMES[f]) })),
        ...add(r.need_rows, msg('{rack}: tubos sin fila en el libro: {tubes}', { rack, tubes: r.need_rows })),
      ];
    });
}

/** A rack's wells as the deposit sheet writes them (Map well → tube). */
export const sheetWells = rack => new Map(Object.entries(rack.wells ?? {}).filter(([, c]) => c.t).map(([w, c]) => [w, c.t]));

export { ROWS, ROW_LETTERS };
