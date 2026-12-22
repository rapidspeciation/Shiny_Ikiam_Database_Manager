import { createHash, randomUUID } from 'node:crypto';
import { photoIndex } from './photodata.mjs';
import { sexOpen } from './sex-skip.mjs';
import { unreliableFor } from './sex-check.mjs';
// The pairing of walk points with sheet rows is shared with the browser (Node strips the types).
import * as lib from '../frontend/src/lib/monitoring.ts';
import {
  normalizeTrailMeta,
  parseDistanceKm,
  parseIsoDate,
  parseRecordedMonth,
  trackDistanceKm,
  walkDate,
} from '../tools/wikiloc/lib.mjs';

/**
 * GPS tracks and capture points of the Ikiam monitoring walks (Wikiloc GPX
 * exports). They are kept in the app database, not in the workbook: the
 * Collection_data sheet has no columns for per-capture coordinates.
 */

const MAX_POINTS = 100_000;
const MAX_CAPTURES = 1000;
const fail = (code, message, status = 400) => Object.assign(new Error(message), { code, status });

export function initMonitoring(db) {
  db.exec(`CREATE TABLE IF NOT EXISTS monitoring_tracks(id TEXT PRIMARY KEY, request_id TEXT UNIQUE, fingerprint TEXT UNIQUE NOT NULL,
    date TEXT NOT NULL, collector TEXT, name TEXT NOT NULL, data_json TEXT NOT NULL, created_by TEXT NOT NULL, created_at TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS wikiloc_walks(id TEXT PRIMARY KEY, wikiloc_id TEXT UNIQUE NOT NULL, url TEXT NOT NULL, name TEXT NOT NULL,
      date TEXT, data_json TEXT NOT NULL, status TEXT NOT NULL, track_id TEXT, created_by TEXT NOT NULL, created_at TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS monitoring_photos(id TEXT PRIMARY KEY, walk_id TEXT NOT NULL, mime_type TEXT NOT NULL, data BLOB NOT NULL,
      source_url TEXT NOT NULL, created_at TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS wikiloc_profiles(id TEXT PRIMARY KEY, wikiloc_user TEXT UNIQUE NOT NULL, name TEXT, pattern TEXT NOT NULL,
      added_by TEXT NOT NULL, created_at TEXT NOT NULL, last_checked TEXT);
    CREATE TABLE IF NOT EXISTS wikiloc_jobs(id TEXT PRIMARY KEY, kind TEXT NOT NULL, target TEXT NOT NULL, status TEXT NOT NULL,
      message TEXT, requested_by TEXT NOT NULL, created_at TEXT NOT NULL, updated_at TEXT NOT NULL);
    CREATE TABLE IF NOT EXISTS wikiloc_removed(wikiloc_id TEXT PRIMARY KEY, removed_by TEXT NOT NULL, removed_at TEXT NOT NULL);`);
  // Added later: the collector whose walks a followed profile holds (e.g. "AA - Alex Arias").
  if (!db.prepare('PRAGMA table_info(wikiloc_profiles)').all().some(c => c.name === 'collector'))
    db.exec('ALTER TABLE wikiloc_profiles ADD COLUMN collector TEXT');
  // Added later: the walk's proposal in the review table (Monitoreo → Importar), the latest one.
  const walkColumns = db.prepare('PRAGMA table_info(wikiloc_walks)').all().map(c => c.name);
  if (!walkColumns.includes('proposal_id')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN proposal_id TEXT');
  // The proposal's revision as the app last saved it: a later one is someone's work (the person's, the chat's).
  if (!walkColumns.includes('proposal_revision')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN proposal_revision INTEGER');
  // Added later: multi-profile date/month/place/distance metadata on wikiloc_walks for fast indexed lookups.
  if (!walkColumns.includes('profile_id')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN profile_id TEXT');
  if (!walkColumns.includes('recorded_date')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN recorded_date TEXT');
  if (!walkColumns.includes('recorded_month')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN recorded_month TEXT');
  if (!walkColumns.includes('uploaded_date')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN uploaded_date TEXT');
  if (!walkColumns.includes('place')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN place TEXT');
  if (!walkColumns.includes('distance_km')) db.exec('ALTER TABLE wikiloc_walks ADD COLUMN distance_km REAL');
  db.exec(`CREATE INDEX IF NOT EXISTS wikiloc_walks_profile_date ON wikiloc_walks(profile_id, recorded_date);
    CREATE INDEX IF NOT EXISTS wikiloc_walks_recorded_month ON wikiloc_walks(recorded_month);`);
  // Lightweight multi-profile trail index (all trails seen across user-configured profiles + saved walks).
  db.exec(`CREATE TABLE IF NOT EXISTS wikiloc_trail_index(
      wikiloc_id TEXT PRIMARY KEY,
      wikiloc_id_num INTEGER,
      profile_id TEXT,
      trail_url TEXT NOT NULL,
      title TEXT NOT NULL,
      place TEXT,
      recorded_date TEXT,
      recorded_month TEXT,
      uploaded_date TEXT,
      distance_km REAL,
      search_text TEXT NOT NULL,
      walk_id TEXT,
      indexed_at TEXT NOT NULL
    );
    CREATE INDEX IF NOT EXISTS wikiloc_trail_index_profile_date ON wikiloc_trail_index(profile_id, recorded_date);
    CREATE INDEX IF NOT EXISTS wikiloc_trail_index_recorded_month ON wikiloc_trail_index(recorded_month);
    CREATE INDEX IF NOT EXISTS wikiloc_trail_index_date ON wikiloc_trail_index(recorded_date);
    CREATE INDEX IF NOT EXISTS wikiloc_trail_index_profile_id_num ON wikiloc_trail_index(profile_id, wikiloc_id_num);`);
  // Added later: a job Cloudflare stopped is tried again later (attempts, not before).
  const jobColumns = db.prepare('PRAGMA table_info(wikiloc_jobs)').all().map(c => c.name);
  if (!jobColumns.includes('attempts')) db.exec('ALTER TABLE wikiloc_jobs ADD COLUMN attempts INTEGER NOT NULL DEFAULT 0');
  if (!jobColumns.includes('not_before')) db.exec('ALTER TABLE wikiloc_jobs ADD COLUMN not_before TEXT');
  backfillWikilocIndex(db);
}

/** Accent- and case-folded text for fast LIKE searches across trail titles and places. */
function foldSearchText(value) {
  return String(value ?? '')
    .toLowerCase()
    .normalize('NFD')
    .replace(/[\u0300-\u036f]/g, '')
    .replace(/\s+/g, ' ')
    .trim();
}

const escapeLike = value => String(value).replace(/[\\%_]/g, '\\$&');

/**
 * Idempotent migration backfill: populates the new metadata columns on existing wikiloc_walks rows
 * and mirrors them into wikiloc_trail_index so historical walks are immediately searchable.
 */
function backfillWikilocIndex(db) {
  if (!db.prepare('SELECT 1 FROM wikiloc_walks LIMIT 1').get()) return;
  const rows = db
    .prepare(
      `SELECT w.id, w.wikiloc_id, w.url, w.name, w.date, w.data_json, w.profile_id, w.recorded_date,
              w.recorded_month, w.uploaded_date, w.place, w.distance_km, w.created_at, i.wikiloc_id AS indexed_id
       FROM wikiloc_walks w
       LEFT JOIN wikiloc_trail_index i ON i.wikiloc_id = w.wikiloc_id
       WHERE i.wikiloc_id IS NULL`,
    )
    .all();
  if (!rows.length) return;
  const updateWalk = db.prepare(
    `UPDATE wikiloc_walks
     SET profile_id = COALESCE(?, profile_id),
         recorded_date = COALESCE(?, recorded_date),
         recorded_month = COALESCE(?, recorded_month),
         uploaded_date = COALESCE(?, uploaded_date),
         place = COALESCE(?, place),
         distance_km = COALESCE(?, distance_km)
     WHERE id = ?`,
  );
  const upsertIndex = db.prepare(
    `INSERT INTO wikiloc_trail_index(
       wikiloc_id, wikiloc_id_num, profile_id, trail_url, title, place,
       recorded_date, recorded_month, uploaded_date, distance_km, search_text, walk_id, indexed_at
     ) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?)
     ON CONFLICT(wikiloc_id) DO UPDATE SET
       profile_id = COALESCE(excluded.profile_id, wikiloc_trail_index.profile_id),
       trail_url = excluded.trail_url,
       title = excluded.title,
       place = COALESCE(excluded.place, wikiloc_trail_index.place),
       recorded_date = COALESCE(excluded.recorded_date, wikiloc_trail_index.recorded_date),
       recorded_month = COALESCE(excluded.recorded_month, wikiloc_trail_index.recorded_month),
       uploaded_date = COALESCE(excluded.uploaded_date, wikiloc_trail_index.uploaded_date),
       distance_km = COALESCE(excluded.distance_km, wikiloc_trail_index.distance_km),
       search_text = excluded.search_text,
       walk_id = COALESCE(excluded.walk_id, wikiloc_trail_index.walk_id),
       indexed_at = excluded.indexed_at`,
  );
  const ownTx = !db.isTransaction;
  if (ownTx) db.exec('BEGIN IMMEDIATE');
  try {
    for (const r of rows) {
      let data = {};
      try {
        data = JSON.parse(r.data_json || '{}');
      } catch {
        data = {};
      }
      // Legacy worker rows may hold an upload-day fallback in `date` when the title had no day:
      // only treat a day as confirmed `recorded_date` if already stored in `recorded_date`, recoverable
      // from title + `data.recorded` without upload fallback, or when no `data.recorded` month text exists.
      const legacyRecordedDate =
        r.recorded_date ?? (data.recorded ? walkDate(r.name, data.recorded, null) : r.date ?? null);
      const meta = normalizeTrailMeta({
        wikilocId: r.wikiloc_id,
        url: r.url,
        title: r.name,
        profileId: r.profile_id ?? data.author ?? null,
        recordedDate: legacyRecordedDate,
        recordedMonth: r.recorded_month ?? null,
        recorded: data.recorded ?? null,
        uploadedDate: r.uploaded_date ?? data.uploadedDate ?? null,
        place: r.place ?? data.place ?? null,
        distanceKm: r.distance_km ?? data.distanceKm ?? trackDistanceKm(data.track),
      });
      if (!meta) continue;
      updateWalk.run(meta.profileId, meta.recordedDate, meta.recordedMonth, meta.uploadedDate, meta.place, meta.distanceKm, r.id);
      const searchText = foldSearchText([meta.title, meta.place].filter(Boolean).join(' '));
      upsertIndex.run(
        meta.wikilocId,
        Number(meta.wikilocId),
        meta.profileId,
        meta.trailUrl,
        meta.title,
        meta.place,
        meta.recordedDate,
        meta.recordedMonth,
        meta.uploadedDate,
        meta.distanceKm,
        searchText,
        r.id,
        r.created_at || new Date().toISOString(),
      );
    }
    if (ownTx) db.exec('COMMIT');
  } catch (e) {
    if (ownTx) db.exec('ROLLBACK');
    throw e;
  }
}

const text = (value, max = 300) => {
  if (value === null || value === undefined || value === '') return null;
  if (typeof value !== 'string' && typeof value !== 'number') throw fail('INVALID_TRACK', 'Invalid text value');
  return String(value).slice(0, max);
};
const number = (value, min = -Infinity, max = Infinity) => {
  if (value === null || value === undefined || value === '') return null;
  const n = Number(value);
  if (!Number.isFinite(n) || n < min || n > max) throw fail('INVALID_TRACK', 'Invalid number');
  return n;
};
const coordinate = (lat, lon) => {
  const a = number(lat, -90, 90);
  const b = number(lon, -180, 180);
  if (a === null || b === null) throw fail('INVALID_TRACK', 'Every point needs a latitude and longitude');
  return [a, b];
};

function cleanTrack(points) {
  if (!Array.isArray(points) || points.length > MAX_POINTS) throw fail('INVALID_TRACK', 'Invalid track');
  return points.map(p => {
    if (!Array.isArray(p)) throw fail('INVALID_TRACK', 'Invalid track point');
    const time = text(p[3], 40);
    if (time && !Number.isFinite(Date.parse(time))) throw fail('INVALID_TRACK', 'Invalid track time');
    return [...coordinate(p[0], p[1]), number(p[2], -1000, 10000), time];
  });
}

function cleanCapture(c) {
  if (!c || typeof c !== 'object') throw fail('INVALID_TRACK', 'Invalid capture');
  const [lat, lon] = coordinate(c.lat, c.lon);
  const sex = c.sex === 'female' || c.sex === 'male' ? c.sex : null;
  return {
    lat,
    lon,
    ele: number(c.ele, -1000, 10000),
    text: text(c.text, 500) || '',
    seq: number(c.seq, 0, 100000),
    species: text(c.species, 120),
    subspecies: text(c.subspecies, 120),
    sex,
    minutes: number(c.minutes, 0, 1440),
    height: number(c.height, 0, 100),
    cloud: text(c.cloud, 60),
    markId: text(c.markId, 20),
    recapture: !!c.recapture,
    section: number(c.section, 1, 4),
    photos: cleanPhotoIds(c.photos),
    // The Collection_data row the capture was matched to when stored (for the map popup).
    row: number(c.row, 1, 10_000_000),
    // Its record, which keeps pointing at the butterfly when rows above it are removed.
    recordId: text(c.recordId, 80),
    // Chosen by a person (a row, or "none": no row): matching again never changes it.
    link: c.link === 'manual' || c.link === 'none' ? c.link : null,
    // Stored without a row because its pairing was doubtful: listed in Dudas until a person pairs it.
    ...(c.doubt === true && !c.recordId && !c.link ? { doubt: true } : {}),
  };
}

/**
 * Bumped on every write to the stored tracks, so Revisión de datos knows when to look again. Kept in
 * the database (settings), so the assistant's worker, on its own connection, sees it move too.
 */
const touched = store =>
  store.db
    .prepare("INSERT INTO settings(key,value) VALUES('tracksRevision','1') ON CONFLICT(key) DO UPDATE SET value=CAST(value AS INTEGER)+1")
    .run();
export const tracksRevision = store =>
  Number(store.db.prepare("SELECT value FROM settings WHERE key='tracksRevision'").get()?.value) || 0;

/** Record ids (the rows of a walk's day with no point). */
function cleanIds(ids) {
  if (ids === undefined || ids === null) return [];
  if (!Array.isArray(ids) || ids.length > MAX_CAPTURES || ids.some(id => typeof id !== 'string' || !id || id.length > 80))
    throw fail('INVALID_TRACK', 'Invalid row list');
  return [...new Set(ids)];
}

function cleanPhotoIds(ids) {
  if (ids === undefined || ids === null) return [];
  if (!Array.isArray(ids) || ids.length > 20 || ids.some(id => typeof id !== 'string' || !/^\d{1,20}$/.test(id)))
    throw fail('INVALID_TRACK', 'Invalid photo list');
  return ids;
}

const fromRow = row => ({
  id: row.id,
  date: row.date,
  collector: row.collector,
  name: row.name,
  createdBy: row.created_by,
  createdAt: row.created_at,
  ...JSON.parse(row.data_json),
});

/** Stored tracks with their captures linked to the current sheet rows; `canDelete` for the person asking. */
export function listTracks(store, user = null) {
  const tracks = store.db
    .prepare('SELECT * FROM monitoring_tracks ORDER BY date DESC, created_at DESC')
    .all()
    .map(row => ({ ...fromRow(row), canDelete: canDeleteTrack(store, row, user) }));
  return relinkCaptures(store, tracks);
}

// ------------------------------------------------ captures and their sheet rows

const EPOCH = Date.UTC(1899, 11, 30);
const serialOf = iso => Math.round((Date.parse(`${iso}T00:00:00Z`) - EPOCH) / 864e5);
const clean = v => (v === null || v === undefined ? '' : String(v).trim());
const initialsOf = collector => clean(collector).split(' - ')[0].trim().toUpperCase();
const sexOf = v => {
  const s = clean(v).toLowerCase().replace(/[_\s]*\?$/, '');
  return s === 'female' || s === 'male' ? s : null;
};

/** Collection_data rows by date serial, rebuilt only when the local copy changes. */
const dayIndexes = new WeakMap();
function rowsByDay(store) {
  const state = store.db.prepare("SELECT count(*) n, max(updated_at) u FROM records WHERE sheet='Collection_data'").get();
  const stamp = `${state.n}:${state.u}`;
  const hit = dayIndexes.get(store);
  if (hit?.stamp === stamp) return hit;
  const byDay = new Map();
  const byId = new Map();
  for (const r of store.db
    .prepare("SELECT id,row_num,values_json FROM records WHERE sheet='Collection_data' AND observed=1 AND missing=0 AND row_num<2000000000")
    .all()) {
    const v = JSON.parse(r.values_json);
    const row = { id: r.id, row: r.row_num, version: 0, observed: true, values: v, formulas: [] };
    byId.set(r.id, row);
    if (typeof v.Collection_date === 'number') (byDay.get(v.Collection_date) || byDay.set(v.Collection_date, []).get(v.Collection_date)).push(row);
  }
  // Names to read the notes with (built once per state of the sheet, when first needed).
  let names = null;
  const taxa = () => {
    if (!names) {
      const all = [...byId.values()];
      names = { taxa: lib.taxaFrom(all), local: lib.taxaFrom(all.filter(r => /^ikiam$/i.test(clean(r.values.Collection_location)))) };
    }
    return names;
  };
  const entry = { stamp, byDay, byId, taxa };
  dayIndexes.set(store, entry);
  return entry;
}

/** The rows of a walk's day, of its collector (every row of the day when the walk has none). */
function dayRows(index, date, collector) {
  const who = initialsOf(collector);
  return (index.byDay.get(serialOf(date)) || []).filter(r => !who || initialsOf(r.values.Collector) === who);
}

/** Whether a sheet row is still the capture's butterfly: same day, and mark, minute, species and sex that agree. */
function holds(row, capture, serial) {
  const v = row.values;
  if (v.Collection_date !== serial) return false;
  if (capture.markId && clean(v.FieldMark_ID).toUpperCase() !== capture.markId.toUpperCase()) return false;
  const minute = typeof v.Collection_time === 'number' ? Math.round(v.Collection_time * 1440) : null;
  // The same mark that day is the butterfly even with another hour written (a common slip).
  if (!capture.markId && capture.minutes !== null && minute !== null && Math.abs(minute - capture.minutes) > lib.TIME_TOLERANCE)
    return false;
  const species = clean(v.SPECIES).toLowerCase();
  if (capture.species && species && species !== capture.species.toLowerCase()) return false;
  const sex = sexOf(v.Sex);
  return !(capture.sex && sex && sex !== capture.sex);
}

/**
 * A link by record still holds while the record is of that day and keeps the
 * capture's mark: the record is the butterfly even when its minute, species or
 * sex are corrected later (a row number, instead, may now be another butterfly).
 */
function recordHolds(row, capture, serial) {
  if (row.values.Collection_date !== serial) return false;
  return !capture.markId || !lib.hasMark(row) || clean(row.values.FieldMark_ID).toUpperCase() === capture.markId.toUpperCase();
}

/** A capture shown with its row's curated species, sex, mark and section (the note may lack them). Paired: no longer a doubt. */
function withRow(capture, row) {
  const c = { ...capture };
  delete c.doubt;
  if (!row) return { ...c, row: null, recordId: null };
  const v = row.values;
  const section = Number(clean(v.Transect_section));
  return {
    ...c,
    species: clean(v.SPECIES) || c.species,
    subspecies: clean(v.Subspecies_Form) || c.subspecies,
    sex: sexOf(v.Sex) || c.sex,
    markId: lib.hasMark(row) ? clean(v.FieldMark_ID).toUpperCase() : c.markId,
    section: section >= 1 && section <= 4 ? section : c.section,
    row: row.row,
    recordId: row.id,
  };
}

/**
 * The stored captures point at Collection_data rows (for the map popup and the
 * recapture photos). When rows are removed or moved in the sheet, a stored row
 * number points at another butterfly: each capture is checked against its row
 * and, if it no longer holds it, found again with the shared matcher
 * (lib.matchWalk), taking only pairings by mark or sure ones. Captures stored
 * before their rows were saved (an import) are found the same way; those stored
 * as doubtful only when the note agrees with the row. A link chosen by a person
 * stays while its record exists. Nothing is written; the links are fixed on
 * every read.
 */
export function relinkCaptures(store, tracks) {
  const index = rowsByDay(store);
  const { byId } = index;
  const byRow = new Map();
  for (const r of byId.values()) byRow.set(r.row, r);
  for (const t of tracks) {
    const serial = serialOf(t.date);
    const taken = new Set();
    const open = [];
    t.captures = t.captures.map((c, i) => {
      if (c.link === 'none') return { ...c, row: null, recordId: null };
      const record = c.recordId && byId.get(c.recordId);
      const linked = record || (c.row && byRow.get(c.row));
      const kept =
        linked &&
        !taken.has(linked.id) &&
        (c.link === 'manual' ? linked === record : record ? recordHolds(record, c, serial) : holds(linked, c, serial));
      if (kept) {
        taken.add(linked.id);
        return withRow(c, linked);
      }
      open.push(i);
      return { ...c, row: null, recordId: null };
    });
    const free = dayRows(index, t.date, t.collector).filter(r => !taken.has(r.id));
    if (!open.length || !free.length) continue;
    const { taxa, local } = index.taxa();
    const { points, groups } = lib.storedPoints(
      open.map(i => t.captures[i]),
      taxa,
      local,
    );
    const match = lib.matchWalk(free, t.date, t.collector || '', points, { shift: false });
    groups.forEach((g, p) => {
      const m = match.matches[p];
      // Gone from the sheet, or not sure: no row rather than the wrong one.
      if (m.confidence !== 'mark' && m.confidence !== 'sure') return;
      if (g.some(k => t.captures[open[k]].doubt) && lib.doubtfulMatch(m)) return;
      g.forEach((k, n) => {
        if (m.rows[n]) t.captures[open[k]] = withRow(t.captures[open[k]], m.rows[n]);
      });
    });
  }
  return tracks;
}

// ------------------------------------------------ matching again, and the doubts

const rowInfo = row =>
  row && {
    recordId: row.id,
    row: row.row,
    species: clean(row.values.SPECIES) || null,
    subspecies: clean(row.values.Subspecies_Form) || null,
    sex: sexOf(row.values.Sex),
    minutes: typeof row.values.Collection_time === 'number' ? Math.round(row.values.Collection_time * 1440) : null,
    markId: lib.hasMark(row) ? clean(row.values.FieldMark_ID).toUpperCase() : null,
    kind: clean(row.values.Release_Collect) || null,
    section: clean(row.values.Transect_section) || null,
    cam: /^CAM\d{6}$/i.test(clean(row.values.CAM_ID)) ? clean(row.values.CAM_ID).toUpperCase() : null,
  };

/**
 * The project photos and the collection sex model's call of each CAM, for Dudas: the CAM's first dorsal and ventral
 * photo (Photo_links; served by /api/photo) with the wing box of the photo readings (photo_wing_boxes, fractions), and
 * the sex of photo_predictions. That sex is out of fold: the readings score each CAM with the fold model trained
 * without it (identifier/sex cand_cv), so it never repeats the CAM's own label. A CAM of the skip list gets no sex.
 */
export function projectInfo(store, cams) {
  const out = {};
  if (!cams.size) return out;
  const index = photoIndex(store);
  const boxes = new Map(
    store.db
      .prepare('SELECT name, box_json FROM photo_wing_boxes')
      .all()
      .map(b => [String(b.name).toUpperCase(), b.box_json]),
  );
  const prediction = store.db.prepare('SELECT sex_p_male, sex_supported, sex_species, sex_status FROM photo_predictions WHERE cam=?');
  for (const cam of cams) {
    const entry = index.byCam.get(cam);
    const photos = ['dorsal', 'ventral'].flatMap(view => {
      const id = entry?.[view]?.[0];
      if (!id) return [];
      let box = null;
      try {
        box = JSON.parse(boxes.get(index.files.get(id).name.toUpperCase()) ?? 'null');
      } catch {}
      return [{ id, view, box: Array.isArray(box) && box.length === 4 ? box : null }];
    });
    // The collection sex model's locked test portion, or no valid list: no sex (server/sex-skip.mjs).
    const p = sexOpen(cam) ? prediction.get(cam) : null;
    const scored = p && p.sex_p_male !== null && p.sex_p_male !== undefined && !String(p.sex_status ?? '').startsWith('not_scored');
    out[cam] = {
      photos,
      // sure: the model's own confidence screen passed (not «below_confidence»); supported: its species screen too.
      sex: scored
        ? {
            pMale: p.sex_p_male,
            sure: p.sex_status !== 'below_confidence',
            supported: !!p.sex_supported,
            unreliable: !!unreliableFor(p.sex_species),
          }
        : null,
    };
  }
  return out;
}

/** What the Wikiloc note itself says, beside its row's values in Dudas. */
const noteInfo = c => ({
  species: c.species || null,
  subspecies: c.subspecies || null,
  sex: c.sex || null,
  minutes: c.timeFromTrack ? null : c.minutes ?? null,
  markId: c.markId || null,
});

/**
 * Rows of the day within ten minutes of the point (or of its row), so a person
 * can pick another one when the note and its row disagree (e.g. a mark written
 * on the next row of the sheet).
 */
function nearby(day, point, match) {
  const minute = r => (typeof r.values.Collection_time === 'number' ? Math.round(r.values.Collection_time * 1440) : null);
  const at = point.timeFromTrack ? null : point.minutes ?? (match.rows[0] ? minute(match.rows[0]) : null);
  if (at === null) return [];
  return day
    .filter(r => minute(r) !== null && Math.abs(minute(r) - at) <= 10)
    .sort((a, b) => Math.abs(minute(a) - at) - Math.abs(minute(b) - at))
    .slice(0, 6);
}

/**
 * The identifier's reading of each photo already read (server/walk-ids.mjs): its species as kept (at most five, from
 * 1 %) and the wing detector's box, for Dudas (the first three beside the note and the row, and the note's or the
 * row's species when lower; the photo shown on its wings).
 */
function photoReadings(store, ids) {
  if (!ids?.length || !store.db.prepare("SELECT 1 FROM sqlite_master WHERE type='table' AND name='walk_photo_ids'").get()) return [];
  const get = store.db.prepare("SELECT * FROM walk_photo_ids WHERE photo_id=? AND status='done'");
  return ids.flatMap(id => {
    const r = get.get(String(id));
    const species = r?.species_json ? JSON.parse(r.species_json) : [];
    return species.length ? [{ photo: String(id), species, box: r.wing_box ? JSON.parse(r.wing_box) : null }] : [];
  });
}

/**
 * When each Wikiloc point was saved (the waypoint's GPS time; Wikiloc's photos keep no EXIF time), by photo and, for
 * points without one, by day and place, from every walk read: a stored track's point may come from another copy of
 * its walk. A place with two different times that day is left out (two points there: which one is not known).
 */
function savedTimes(store) {
  const byPhoto = new Map();
  const byPlace = new Map();
  const rows = store.db
    .prepare(
      "SELECT wikiloc_walks.date AS date, wp.value AS point FROM wikiloc_walks, json_each(wikiloc_walks.data_json, '$.waypoints') wp WHERE json_extract(wp.value, '$.time') IS NOT NULL",
    )
    .all();
  for (const { date, point } of rows) {
    const w = JSON.parse(point);
    for (const id of w.photos || []) byPhoto.set(String(id), w.time);
    const key = `${date}|${w.lat},${w.lon}`;
    byPlace.set(key, byPlace.has(key) && byPlace.get(key) !== w.time ? null : w.time);
  }
  return { byPhoto, byPlace };
}
/** A point's GPS time in minutes of the day in Ecuador, or null. */
function gpsMinutes(saved, c, date) {
  const time = (c.photos || []).map(id => saved.byPhoto.get(String(id))).find(Boolean) || saved.byPlace.get(`${date}|${c.lat},${c.lon}`);
  return time ? (lib.localTime(time)?.minutes ?? null) : null;
}

/** Public (wklcdn) addresses of the photos, for the message to a collector. */
function photoLinks(store, ids) {
  if (!ids?.length) return [];
  const get = store.db.prepare('SELECT source_url FROM monitoring_photos WHERE id=?');
  return ids.map(id => get.get(String(id))?.source_url).filter(Boolean);
}

/** Stored without a row as doubtful, and not paired since (on reading, or by a person). */
const waitingPair = c => !!c.doubt && !c.recordId && !c.link;

/**
 * One stored walk (links as read now) paired again with the shared matcher,
 * keeping the links chosen by a person: the links that would change, and the
 * doubtful points. Points stored without a row as doubtful are always doubts
 * and never changes (the banner does not pair them); a person picks their row,
 * also among the rows of the day that no other point has.
 */
function trackDoubts(store, index, t, saved = savedTimes(store)) {
  const { taxa, local } = index.taxa();
  const changes = [];
  const doubts = [];
  const day = dayRows(index, t.date, t.collector);
  const { points, groups } = lib.storedPoints(t.captures, taxa, local);
  // Kept as a person chose them: the whole point was chosen (every stored copy).
  const fixed = new Map();
  groups.forEach((g, p) => {
    if (g.every(i => t.captures[i].link === 'manual' || t.captures[i].link === 'none'))
      fixed.set(p, g.flatMap(i => (t.captures[i].link === 'manual' && t.captures[i].recordId ? [t.captures[i].recordId] : [])));
  });
  const match = lib.matchWalk(day, t.date, t.collector || '', points, { fixed, shift: false });
  const linked = new Set(t.captures.map(c => c.recordId).filter(Boolean));
  groups.forEach((g, p) => {
    const m = match.matches[p];
    // While any copy of the point waits for its row, a person pairs it (not the banner).
    const pending = g.some(i => waitingPair(t.captures[i]));
    const next = m.rows.map(r => r.id);
    const current = g.map(i => t.captures[i].recordId || null);
    // Copies keep the row they have when it is still one of the point's rows.
    const spare = next.filter(id => !current.includes(id));
    const proposed = current.map(id => (id && next.includes(id) ? id : (spare.shift() ?? null)));
    const changed = !pending && !m.manual && proposed.some((id, k) => id !== current[k]);
    g.forEach((i, k) => {
      if (changed && proposed[k] !== current[k])
        changes.push({
          trackId: t.id,
          index: i,
          from: current[k],
          to: proposed[k],
          date: t.date,
          collector: t.collector,
          name: t.name,
          text: t.captures[i].text,
          confidence: m.confidence,
          before: rowInfo(current[k] && index.byId.get(current[k])),
          after: rowInfo(proposed[k] && index.byId.get(proposed[k])),
        });
    });
    if (!pending && !changed && !lib.doubtfulMatch(m)) return;
    const c = t.captures[g[0]];
    const near = [...m.rows, ...m.candidates, ...nearby(day, points[p], m)];
    // Without a row yet: any row of the day no other point has, in time order.
    const free = pending
      ? day
          .filter(r => !linked.has(r.id))
          .sort((a, b) => (rowInfo(a).minutes ?? 1e6) - (rowInfo(b).minutes ?? 1e6) || a.row - b.row)
      : [];
    doubts.push({
      source: 'track',
      trackId: t.id,
      indexes: g,
      date: t.date,
      collector: t.collector,
      name: t.name,
      wikiloc: t.wikiloc?.url || null,
      text: c.text,
      // Its GPS position, for the section it lies in beside its row's Transect_section.
      lat: c.lat,
      lon: c.lon,
      minutes: points[p].timeFromTrack ? null : points[p].minutes,
      note: noteInfo(points[p]),
      gps: gpsMinutes(saved, c, t.date),
      photos: c.photos || [],
      photoLinks: photoLinks(store, c.photos),
      readings: photoReadings(store, c.photos),
      confidence: m.confidence,
      conflicts: m.conflicts,
      changed,
      pending,
      current: current.map(id => rowInfo(id && index.byId.get(id))),
      proposed: proposed.map(id => rowInfo(id && index.byId.get(id))),
      candidates: [...new Map([...near, ...free].map(r => [r.id, r])).values()].map(rowInfo),
    });
  });
  return { changes, doubts };
}

/**
 * Points of stored walks still waiting for a row (stored as doubtful), with the
 * rows they could be: the walk_doubt kind of Revisión de datos.
 */
export function pendingPoints(store) {
  const index = rowsByDay(store);
  const saved = savedTimes(store);
  return listTracks(store)
    .filter(t => t.captures.some(waitingPair))
    .flatMap(t => trackDoubts(store, index, t, saved).doubts.filter(d => d.pending));
}

/**
 * Every stored walk paired again (trackDoubts): per stored capture, what would
 * change, and the doubtful points (ties, points placed by order, notes that
 * disagree with their row, points stored without a row as doubtful, and the
 * changes). Also the walks still waiting in "por revisar" that have rows that
 * day, with each point's proposed row, to be paired by a person before going
 * on the map. Nothing is written.
 */
export function rematchTracks(store, user = null) {
  const index = rowsByDay(store);
  const { taxa, local } = index.taxa();
  const tracks = listTracks(store, user);
  const changes = [];
  const doubts = [];
  const walks = [];
  const saved = savedTimes(store);
  for (const t of tracks) {
    const found = trackDoubts(store, index, t, saved);
    changes.push(...found.changes);
    doubts.push(...found.doubts);
    if (found.doubts.length)
      walks.push({ source: 'track', id: t.id, date: t.date, collector: t.collector, name: t.name, doubts: found.doubts.length });
  }
  // Walks waiting for review whose points do not all pair surely (e.g. old notes without times).
  for (const w of listWalks(store).filter(w => w.status === 'waiting' && w.date && w.collector)) {
    const captures = w.waypoints.map(p => lib.locateCapture({ ...p, time: null }, taxa, local));
    const match = lib.matchWalk([...index.byId.values()], w.date, w.collector, captures);
    const day = dayRows(index, match.date, w.collector);
    if (!day.length || !match.matches.some(m => lib.doubtfulMatch(m) || m.confidence === 'none')) continue;
    if (!match.matches.some(m => m.rows.length || m.candidates.length)) continue;
    match.matches.forEach((m, i) => {
      const used = new Set(match.matches.flatMap((o, j) => (j === i ? [] : o.rows.map(r => r.id))));
      doubts.push({
        source: 'walk',
        walkId: w.id,
        indexes: [i],
        date: match.date,
        collector: w.collector,
        name: w.name,
        wikiloc: w.url,
        text: captures[i].text,
        lat: captures[i].lat,
        lon: captures[i].lon,
        minutes: captures[i].minutes,
        note: noteInfo(captures[i]),
        gps: gpsMinutes(saved, captures[i], w.date),
        photos: captures[i].photos,
        photoLinks: photoLinks(store, captures[i].photos),
        readings: photoReadings(store, captures[i].photos),
        confidence: m.confidence,
        conflicts: m.conflicts,
        changed: false,
        current: [],
        proposed: m.rows.map(rowInfo),
        // Any row of that day not proposed for another point.
        candidates: [...new Map([...m.rows, ...m.candidates, ...day.filter(r => !used.has(r.id))].map(r => [r.id, r])).values()]
          .sort((a, b) => (rowInfo(a).minutes ?? 1e6) - (rowInfo(b).minutes ?? 1e6) || a.row - b.row)
          .map(rowInfo),
      });
    });
    walks.push({ source: 'walk', id: w.id, date: match.date, collector: w.collector, name: w.name, doubts: captures.length });
  }
  const cams = new Set(doubts.flatMap(d => [...d.current, ...d.proposed, ...d.candidates].flatMap(r => (r?.cam ? [r.cam] : []))));
  return { changes, doubts, walks, projects: projectInfo(store, cams) };
}

/** Applies the changes of rematchTracks that are still the same now (each named by track, capture, from and to). */
export function applyRematch(store, body) {
  const wanted = Array.isArray(body.changes) ? body.changes : [];
  if (!wanted.length || wanted.length > 5000) throw fail('INVALID_CHANGES', 'Give the changes to apply');
  const key = c => `${c.trackId}|${c.index}|${c.from ?? ''}|${c.to ?? ''}`;
  const asked = new Set(wanted.map(key));
  const { changes } = rematchTracks(store);
  const index = rowsByDay(store);
  const byTrack = new Map();
  for (const c of changes) if (asked.has(key(c))) byTrack.set(c.trackId, [...(byTrack.get(c.trackId) || []), c]);
  let applied = 0;
  for (const [trackId, list] of byTrack) {
    const row = store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(trackId);
    if (!row) continue;
    const data = JSON.parse(row.data_json);
    for (const c of list) {
      const capture = data.captures[c.index];
      if (!capture) continue;
      data.captures[c.index] = { ...withRow(capture, c.to ? index.byId.get(c.to) : null), link: null };
      applied++;
    }
    store.db.prepare('UPDATE monitoring_tracks SET data_json=? WHERE id=?').run(JSON.stringify(data), trackId);
    touched(store);
  }
  return { applied, skipped: wanted.length - applied };
}

/**
 * A person pairs one stored capture with a row (or says it is none of them,
 * `recordId` null). Kept as chosen: matching again never changes it.
 */
export function linkCapture(store, trackId, body) {
  const row = store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(trackId);
  if (!row) throw fail('TRACK_NOT_FOUND', 'Track not found', 404);
  const data = JSON.parse(row.data_json);
  const i = Number(body.index);
  if (!Number.isInteger(i) || !data.captures[i]) throw fail('INVALID_LINK', 'Unknown capture');
  const index = rowsByDay(store);
  let target = null;
  if (body.recordId) {
    target = index.byId.get(String(body.recordId));
    if (!target || target.values.Collection_date !== serialOf(row.date)) throw fail('INVALID_LINK', 'That row is not of the walk’s day');
    // The row leaves any other capture of the walk that had it.
    data.captures.forEach((c, k) => {
      if (k !== i && c.recordId === target.id) data.captures[k] = { ...c, row: null, recordId: null, link: null };
    });
  }
  data.captures[i] = { ...withRow(data.captures[i], target), link: target ? 'manual' : 'none' };
  store.db.prepare('UPDATE monitoring_tracks SET data_json=? WHERE id=?').run(JSON.stringify(data), trackId);
  touched(store);
  return { track: relinkCaptures(store, [fromRow(store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(trackId))])[0] };
}

/**
 * A Wikiloc walk reviewed in "Dudas" (a waiting one, or an imported one paired
 * again on its board): each point with the rows a person chose (none for a
 * point that is not a butterfly of the sheet), stored on the map with those
 * links kept as chosen. 'new' is a point whose row is still being added (a
 * recapture written only in notes, made a row): stored without a link, so it is
 * paired with its row once that is saved. `rowsWithoutPoint` are the day's rows
 * a person said have no point in the walk.
 */
export function storeReviewedWalk(store, walkId, body, user) {
  const walk = store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(walkId);
  if (!walk) throw fail('WALK_NOT_FOUND', 'Wikiloc walk not found', 404);
  const data = JSON.parse(walk.data_json);
  const date = text(body.date, 10) || walk.date;
  const collector = text(body.collector, 120) || data.collector;
  if (!date || !collector) throw fail('INVALID_WALK', 'The walk needs a date and a collector');
  const links = Array.isArray(body.links) ? body.links : [];
  if (links.length !== data.waypoints.length) throw fail('INVALID_LINK', 'Give the rows of every point');
  const index = rowsByDay(store);
  const { taxa, local } = index.taxa();
  const seen = new Set();
  const points = data.waypoints.map(p => lib.locateCapture({ ...p, time: null }, taxa, local));
  // New mark or recapture, from the marks before the walk (as Importar recorrido does).
  const roles = lib.walkMarkRoles([...index.byId.values()], date, points);
  const captures = data.waypoints.flatMap((p, i) => {
    const c = points[i];
    if (links[i] === 'new') return [{ ...c, recapture: roles[i]?.role === 'recapture', row: null, recordId: null }];
    const ids = Array.isArray(links[i]) ? links[i].map(String) : [];
    const rows = ids.map(id => {
      const r = index.byId.get(id);
      if (!r || r.values.Collection_date !== serialOf(date) || seen.has(id)) throw fail('INVALID_LINK', 'A chosen row is not of that day, or chosen twice');
      seen.add(id);
      return r;
    });
    const base = { ...c, recapture: roles[i]?.role === 'recapture' };
    return rows.length ? rows.map(r => ({ ...withRow(base, r), link: 'manual' })) : [{ ...base, row: null, recordId: null, link: 'none' }];
  });
  const day = new Set(dayRows(index, date, collector).map(r => r.id));
  const rowsWithoutPoint = cleanIds(body.rowsWithoutPoint);
  if (rowsWithoutPoint.some(id => !day.has(id) || seen.has(id))) throw fail('INVALID_LINK', 'A row without a point is not of that day, or has a point');
  return saveTrack(
    store,
    { requestId: text(body.requestId, 80) || randomUUID(), date, collector, name: walk.name, track: data.track, wikilocWalkId: walk.id, captures, rowsWithoutPoint },
    user,
    // Every point was decided here: none keeps an older pairing.
    { keepChosen: false },
  );
}

/**
 * Saves a track once: the same file uploaded again returns the stored copy,
 * with its captures' row links refreshed. A Wikiloc walk reviewed again
 * replaces its earlier track; its points paired by hand keep that pairing
 * unless `keepChosen` is false (every point decided again).
 */
export function saveTrack(store, body, user, { keepChosen = true } = {}) {
  const date = text(body.date, 10);
  if (!date || !/^\d{4}-\d{2}-\d{2}$/.test(date) || !Number.isFinite(Date.parse(date)))
    throw fail('INVALID_TRACK', 'A date (YYYY-MM-DD) is required');
  const track = cleanTrack(body.track);
  if (!Array.isArray(body.captures) || body.captures.length > MAX_CAPTURES)
    throw fail('INVALID_TRACK', 'Invalid capture list');
  const captures = body.captures.map(cleanCapture);
  if (!track.length && !captures.length) throw fail('INVALID_TRACK', 'The file has no track or waypoints');
  // Rows of the day a person said have no point (the pairing board); kept until the walk is reviewed again.
  const withoutPoint = body.rowsWithoutPoint === undefined ? undefined : cleanIds(body.rowsWithoutPoint);
  const name = text(body.name, 200) || `Monitoreo ${date}`;
  const collector = text(body.collector, 120);
  const walk = body.wikilocWalkId ? store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(String(body.wikilocWalkId)) : null;
  if (body.wikilocWalkId && !walk) throw fail('WALK_NOT_FOUND', 'Wikiloc walk not found', 404);
  const fingerprint = createHash('sha256')
    .update(JSON.stringify([date, track, captures.map(c => [c.lat, c.lon, c.text])]))
    .digest('hex');
  const replay = store.db.prepare('SELECT * FROM monitoring_tracks WHERE request_id=?').get(body.requestId);
  if (replay) return { track: fromRow(replay), duplicate: true };
  const existing =
    (walk?.track_id && store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(walk.track_id)) ||
    store.db.prepare('SELECT * FROM monitoring_tracks WHERE fingerprint=?').get(fingerprint);
  if (existing) {
    // Reviewed again: the captures (rows found, recaptures) are the new ones. A GPX
    // track with GPS times is not replaced by the Wikiloc page's track, which has none.
    const old = JSON.parse(existing.data_json);
    const timed = points => points.some(p => p[3]);
    // A point a person paired by hand keeps that pairing (same note at the same place).
    const chosen = new Map(
      (keepChosen ? old.captures || [] : []).filter(c => c.link).map(c => [`${c.text}|${c.lat}|${c.lon}`, c]),
    );
    const kept = captures.map(c => {
      const was = !c.link && chosen.get(`${c.text}|${c.lat}|${c.lon}`);
      if (!was) return c;
      chosen.delete(`${c.text}|${c.lat}|${c.lon}`);
      return { ...withRow(c, null), row: was.row, recordId: was.recordId, link: was.link };
    });
    const data = { ...old, track: timed(old.track || []) && !timed(track) ? old.track : track, captures: kept };
    if (withoutPoint) data.rowsWithoutPoint = withoutPoint;
    if (walk) data.wikiloc = { id: walk.wikiloc_id, url: walk.url };
    const clash = store.db.prepare('SELECT id FROM monitoring_tracks WHERE fingerprint=? AND id<>?').get(fingerprint, existing.id);
    store.db
      // The latest request id, so a retry of this request is recognised.
      .prepare('UPDATE monitoring_tracks SET request_id=?, date=?, collector=?, name=?, data_json=?, fingerprint=? WHERE id=?')
      .run(body.requestId, date, collector, name, JSON.stringify(data), clash ? existing.fingerprint : fingerprint, existing.id);
    touched(store);
    if (walk) markImported(store, walk.id, existing.id);
    return { track: fromRow(store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(existing.id)), duplicate: true };
  }
  const row = {
    id: randomUUID(),
    request_id: body.requestId,
    fingerprint,
    date,
    collector,
    name,
    data_json: JSON.stringify({
      track,
      captures,
      wikiloc: walk ? { id: walk.wikiloc_id, url: walk.url } : null,
      ...(withoutPoint?.length ? { rowsWithoutPoint: withoutPoint } : {}),
    }),
    created_by: user.username,
    created_at: new Date().toISOString(),
  };
  store.db
    .prepare(
      'INSERT INTO monitoring_tracks(id,request_id,fingerprint,date,collector,name,data_json,created_by,created_at) VALUES(?,?,?,?,?,?,?,?,?)',
    )
    .run(...Object.values(row));
  touched(store);
  if (walk) markImported(store, walk.id, row.id);
  return { track: fromRow(row), duplicate: false };
}

/**
 * Who may remove a stored track: the person who uploaded it or brought its
 * Wikiloc walk into the app, a reviewer or an administrator. Not every editor:
 * a GPX track (with its GPS times) cannot be brought back from Wikiloc, and the
 * track is someone else's walk on the map and in the report's distances.
 */
export function canDeleteTrack(store, track, user) {
  if (!user || !['editor', 'reviewer', 'admin'].includes(user.role)) return false;
  if (['reviewer', 'admin'].includes(user.role) || track.created_by === user.username) return true;
  return !!store.db.prepare('SELECT 1 FROM wikiloc_walks WHERE track_id=? AND created_by=?').get(track.id, user.username);
}

/** Removes a track from the map; its Wikiloc walk goes back to "por revisar". */
export function deleteTrack(store, id, user) {
  const row = store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(id);
  if (!row) throw fail('TRACK_NOT_FOUND', 'Track not found', 404);
  if (!canDeleteTrack(store, row, user))
    throw fail('FORBIDDEN', 'Only the uploader, a reviewer or an administrator can remove this track', 403);
  store.db.prepare('DELETE FROM monitoring_tracks WHERE id=?').run(id);
  touched(store);
  store.db.prepare("UPDATE wikiloc_walks SET status='waiting', track_id=NULL WHERE track_id=?").run(id);
  return { ok: true };
}

// ------------------------------------------------------------------ Wikiloc

/*
 * Walks read from public Wikiloc trail pages by the helper in tools/wikiloc
 * using Camoufox on the app server. They wait here, with their photos,
 * until someone reviews them in "Importar recorrido".
 */
const PHOTO_HOST = /^https:\/\/s\d*\.wklcdn\.com\/image_\d+\/[\w/]+\.jpe?g$/i;
const MAX_PHOTO = 8 * 1024 * 1024;
const walkRow = row => {
  const data = JSON.parse(row.data_json);
  return {
    id: row.id,
    wikilocId: row.wikiloc_id,
    url: row.url,
    name: row.name,
    date: row.date,
    status: row.status,
    trackId: row.track_id,
    proposalId: row.proposal_id ?? null,
    createdBy: row.created_by,
    createdAt: row.created_at,
    ...data,
  };
};
function markImported(store, walkId, trackId) {
  store.db.prepare("UPDATE wikiloc_walks SET status='imported', track_id=? WHERE id=?").run(trackId, walkId);
}

export function listWalks(store) {
  // With the state of each walk's proposal (Monitoreo → Importar), where the assistant's proposals are kept.
  const proposals = !!store.db.prepare("SELECT 1 FROM sqlite_master WHERE type='table' AND name='ai_proposals'").get();
  const sql = proposals
    ? 'SELECT w.*, p.status AS proposal_status FROM wikiloc_walks w LEFT JOIN ai_proposals p ON p.id = w.proposal_id ORDER BY w.date DESC, w.created_at DESC'
    : 'SELECT * FROM wikiloc_walks ORDER BY date DESC, created_at DESC';
  return store.db
    .prepare(sql)
    .all()
    .map(row => ({ ...walkRow(row), proposalStatus: row.proposal_status ?? null }));
}

async function fetchPhoto(url) {
  const response = await fetch(url, { signal: AbortSignal.timeout(30_000), redirect: 'error' });
  if (!response.ok) throw new Error(`photo ${response.status}`);
  const type = response.headers.get('content-type') || '';
  if (!/^image\/(jpeg|png|webp)$/.test(type.split(';')[0].trim())) throw new Error('not an image');
  const data = Buffer.from(await response.arrayBuffer());
  if (data.length > MAX_PHOTO) throw new Error('photo too large');
  return { type: type.split(';')[0].trim(), data };
}

/**
 * Stores (or refreshes) a walk read from Wikiloc and downloads its photos.
 * The same trail sent again replaces the waiting copy; photos already stored
 * are not downloaded twice.
 */
export async function saveWalk(store, body, user, { fetchImage = fetchPhoto } = {}) {
  const url = text(body.url, 500);
  const wikilocId = /(\d{6,12})\/?(?:[?#].*)?$/.exec(url || '')?.[1];
  // www.wikiloc.com too: a short link (loc.wiki/t/…) the browser followed there.
  if (!url || !/^https:\/\/([a-z]{2}\.|www\.)?wikiloc\.com\//.test(url) || !wikilocId)
    throw fail('INVALID_WALK', 'A Wikiloc trail URL is required');
  const date = text(body.date, 10);
  if (date && (!/^\d{4}-\d{2}-\d{2}$/.test(date) || !Number.isFinite(Date.parse(date))))
    throw fail('INVALID_WALK', 'Invalid date');
  const track = cleanTrack(body.track || []);
  if (!Array.isArray(body.waypoints) || body.waypoints.length > MAX_CAPTURES)
    throw fail('INVALID_WALK', 'Invalid waypoint list');
  const waypoints = [];
  const failed = [];
  for (const w of body.waypoints) {
    if (!w || typeof w !== 'object') throw fail('INVALID_WALK', 'Invalid waypoint');
    const [lat, lon] = coordinate(w.lat, w.lon);
    const urls = Array.isArray(w.photos) ? w.photos.slice(0, 20) : [];
    const photos = [];
    for (const photoUrl of urls) {
      const id = /\/(\d+)(?:Master)?\.jpe?g$/i.exec(String(photoUrl))?.[1];
      if (!PHOTO_HOST.test(String(photoUrl)) || !id) throw fail('INVALID_WALK', 'Photos must come from wklcdn.com');
      if (!store.db.prepare('SELECT 1 FROM monitoring_photos WHERE id=?').get(id)) {
        try {
          const image = await fetchImage(String(photoUrl));
          store.db
            .prepare('INSERT INTO monitoring_photos(id,walk_id,mime_type,data,source_url,created_at) VALUES(?,?,?,?,?,?)')
            .run(id, wikilocId, image.type, image.data, String(photoUrl), new Date().toISOString());
        } catch (e) {
          failed.push({ url: String(photoUrl), error: String(e.message).slice(0, 120) });
          continue;
        }
      }
      photos.push(id);
    }
    // When the point was saved in Wikiloc (ISO): the time of a note that does not write one.
    const saved = typeof w.time === 'string' && Number.isFinite(Date.parse(w.time)) ? new Date(w.time).toISOString() : null;
    waypoints.push({ lat, lon, ele: number(w.ele, -1000, 10000), text: text(w.text, 500) || '', photos, ...(saved ? { time: saved } : {}) });
  }
  const name = text(body.name, 200) || `Wikiloc ${wikilocId}`;
  // The collector: given by the profile being checked, or known from the trail's author.
  const author = /^\d{3,12}$/.test(String(body.author || '')) ? String(body.author) : null;
  const collector =
    text(body.collector, 120) ||
    (author && store.db.prepare('SELECT collector FROM wikiloc_profiles WHERE wikiloc_user=?').get(author)?.collector) ||
    null;
  // When the recording started and how long it took (Wikiloc's "Tiempo"), and the trail's description:
  // the SamplingDay_data row (start, end, notes) of a walk read from its public page.
  const started = typeof body.started === 'string' && Number.isFinite(Date.parse(body.started)) ? new Date(body.started).toISOString() : null;
  const minutes = number(body.minutes, 0, 24 * 60);
  const recordedText = text(body.recorded, 60);
  // Explicit recordedDate (including null from readTrail when only the upload day is known) stays distinct from `date`.
  // When an older worker sends `recorded` without `recordedDate`, recover only a title-backed day (never upload fallback).
  const hasExplicitRecordedDate = Object.hasOwn(body, 'recordedDate') || Object.hasOwn(body, 'recorded_date');
  const recordedDate = hasExplicitRecordedDate
    ? parseIsoDate(body.recordedDate ?? body.recorded_date)
    : recordedText
      ? walkDate(name, recordedText, null)
      : date || null;
  const recordedMonth =
    (recordedDate ? recordedDate.slice(0, 7) : null) ??
    parseRecordedMonth(body.recordedMonth ?? body.recorded_month) ??
    parseRecordedMonth(recordedText) ??
    parseRecordedMonth(name);
  const uploadedDate = parseIsoDate(body.uploadedDate ?? body.uploaded_date ?? body.created);
  const place = text(body.place, 200);
  const distanceKm = parseDistanceKm(body.distanceKm ?? body.distance_km ?? body.distance) ?? trackDistanceKm(track);
  const data = JSON.stringify({
    track,
    waypoints,
    collector,
    recorded: recordedText,
    author,
    ...(started ? { started } : {}),
    ...(minutes !== null ? { minutes } : {}),
    ...(uploadedDate ? { uploadedDate } : {}),
    ...(place ? { place } : {}),
    ...(distanceKm !== null ? { distanceKm } : {}),
    ...(text(body.description, 2000) ? { description: text(body.description, 2000) } : {}),
  });
  const existing = store.db.prepare('SELECT * FROM wikiloc_walks WHERE wikiloc_id=?').get(wikilocId);
  if (existing) {
    store.db
      .prepare(
        `UPDATE wikiloc_walks
         SET url=?, name=?, date=?, data_json=?,
             profile_id=COALESCE(?, profile_id),
             recorded_date=?,
             recorded_month=?,
             uploaded_date=COALESCE(?, uploaded_date),
             place=COALESCE(?, place),
             distance_km=COALESCE(?, distance_km)
         WHERE id=?`,
      )
      .run(url, name, date, data, author, recordedDate, recordedMonth, uploadedDate, place, distanceKm, existing.id);
    upsertTrailIndex(
      store,
      [{ wikilocId, profileId: author, trailUrl: url, title: name, place, recordedDate, recordedMonth, uploadedDate, distanceKm }],
      { profileId: author, walkId: existing.id, authoritative: true },
    );
    return { walk: walkRow(store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(existing.id)), failed, updated: true };
  }
  const id = randomUUID();
  // Removed from the list before and brought back (a pasted link): known again as a walk.
  store.db.prepare('DELETE FROM wikiloc_removed WHERE wikiloc_id=?').run(wikilocId);
  store.db
    .prepare(
      `INSERT INTO wikiloc_walks(
         id, wikiloc_id, url, name, date, data_json, status, track_id, created_by, created_at,
         profile_id, recorded_date, recorded_month, uploaded_date, place, distance_km
       ) VALUES(?,?,?,?,?,?,'waiting',NULL,?,?,?,?,?,?,?,?)`,
    )
    .run(
      id,
      wikilocId,
      url,
      name,
      date,
      data,
      jobRequester(store, body.jobId) || user.username,
      new Date().toISOString(),
      author,
      recordedDate,
      recordedMonth,
      uploadedDate,
      place,
      distanceKm,
    );
  upsertTrailIndex(
    store,
    [{ wikilocId, profileId: author, trailUrl: url, title: name, place, recordedDate, recordedMonth, uploadedDate, distanceKm }],
    { profileId: author, walkId: id, authoritative: true },
  );
  return { walk: walkRow(store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(id)), failed, updated: false };
}

/**
 * An imported walk back to "por revisar", e.g. after its rows were removed from
 * the sheet or its notes corrected in Wikiloc. Its track stays on the map until
 * the walk is imported again, which then replaces it (saveTrack).
 */
export function reopenWalk(store, id) {
  const row = store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(id);
  if (!row) throw fail('WALK_NOT_FOUND', 'Wikiloc walk not found', 404);
  store.db.prepare("UPDATE wikiloc_walks SET status='waiting' WHERE id=?").run(id);
  return { walk: walkRow(store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(id)) };
}

export function deleteWalk(store, id, user) {
  const row = store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(id);
  if (!row) throw fail('WALK_NOT_FOUND', 'Wikiloc walk not found', 404);
  const dailyFound = row.created_by === DAILY_SYNC_USER.username && row.status === 'waiting';
  if (row.created_by !== user.username && !dailyFound && !['reviewer', 'admin'].includes(user.role))
    throw fail('FORBIDDEN', 'Only the uploader, a reviewer or an administrator can remove this walk', 403);
  store.db.prepare('DELETE FROM wikiloc_walks WHERE id=?').run(id);
  store.db.prepare('UPDATE wikiloc_trail_index SET walk_id=NULL WHERE walk_id=?').run(id);
  // Profile checks (daily and «Buscar nuevos») leave it out from now on; its pasted link brings it back (saveWalk).
  store.db
    .prepare('INSERT INTO wikiloc_removed(wikiloc_id,removed_by,removed_at) VALUES(?,?,?) ON CONFLICT(wikiloc_id) DO UPDATE SET removed_by=excluded.removed_by, removed_at=excluded.removed_at')
    .run(row.wikiloc_id, user.username, new Date().toISOString());
  return { ok: true };
}

export function getPhoto(store, id) {
  return store.db.prepare('SELECT id, mime_type, data FROM monitoring_photos WHERE id=?').get(String(id)) || null;
}

/**
 * Adds the photos of a Wikiloc walk to a track already stored from a GPX of
 * the same walk (matching waypoints by their note), so the GPS times are kept.
 */
export function attachWalkPhotos(store, trackId, walkId) {
  const trackRow = store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(trackId);
  if (!trackRow) throw fail('TRACK_NOT_FOUND', 'Track not found', 404);
  const walk = store.db.prepare('SELECT * FROM wikiloc_walks WHERE id=?').get(walkId);
  if (!walk) throw fail('WALK_NOT_FOUND', 'Wikiloc walk not found', 404);
  const key = t => String(t || '').toLowerCase().replace(/\s+/g, ' ').trim();
  const photos = new Map(JSON.parse(walk.data_json).waypoints.map(w => [key(w.text), w.photos]));
  const data = JSON.parse(trackRow.data_json);
  let matched = 0;
  for (const c of data.captures) {
    const found = photos.get(key(c.text));
    if (found?.length) {
      c.photos = [...new Set([...(c.photos || []), ...found])];
      matched++;
    }
  }
  data.wikiloc = { id: walk.wikiloc_id, url: walk.url };
  store.db.prepare('UPDATE monitoring_tracks SET data_json=? WHERE id=?').run(JSON.stringify(data), trackId);
  touched(store);
  markImported(store, walk.id, trackId);
  return { track: fromRow(store.db.prepare('SELECT * FROM monitoring_tracks WHERE id=?').get(trackId)), matched };
}

// ------------------------------------------------ links and followed profiles

/*
 * People paste Wikiloc links (or share them from the phone), or ask to look
 * for new monitoring trails on followed profiles. The server's Camoufox
 * worker (tools/wikiloc/worker.mjs) claims, runs and reports these jobs.
 */
const now = () => new Date().toISOString();
const STALE_MS = 15 * 60_000;
const jobRow = r => ({
  id: r.id,
  kind: r.kind,
  target: r.target,
  status: r.status,
  message: r.message,
  requestedBy: r.requested_by,
  createdAt: r.created_at,
  updatedAt: r.updated_at,
  attempts: r.attempts ?? 0,
  notBefore: r.not_before ?? null,
});
const profileRow = r => ({
  id: r.id,
  wikilocUser: r.wikiloc_user,
  name: r.name,
  pattern: r.pattern,
  addedBy: r.added_by,
  createdAt: r.created_at,
  lastChecked: r.last_checked,
  collector: r.collector || null,
});

/**
 * A Wikiloc trail link, cleaned: https, Wikiloc host, ending in the trail number.
 * Wikiloc's «Share» gives a short link, loc.wiki/t/<number>, which sends to
 * Wikiloc's open-trail-link.do?id=<number> (then to the trail's page): that is
 * the link kept, and the worker's browser follows it like a person's.
 */
export function trailUrl(value) {
  const text = String(value || '').trim();
  const match = /https:\/\/(?:[a-z]{2,3}\.)?wikiloc\.com\/[^\s?#]*?-(\d{6,12})(?=[/?#\s]|$)/i.exec(text);
  if (match) return { url: match[0], wikilocId: match[1] };
  const byId =
    /(?:https?:\/\/)?(?:www\.)?loc\.wiki\/t\/(\d{6,12})(?=[/?#\s]|$)/i.exec(text) ??
    /https:\/\/(?:[a-z]{2,3}\.)?wikiloc\.com\/wikiloc\/(?:view|open-trail-link)\.do\?(?:[^\s#]*&)?id=(\d{6,12})(?=[&#\s]|$)/i.exec(text);
  return byId ? { url: `https://www.wikiloc.com/wikiloc/open-trail-link.do?id=${byId[1]}`, wikilocId: byId[1] } : null;
}

function addJob(store, kind, target, user) {
  const open = store.db
    .prepare("SELECT * FROM wikiloc_jobs WHERE kind=? AND target=? AND status IN ('queued','running')")
    .get(kind, target);
  if (open) {
    // Asked again while it waits for its retry time: tried at once.
    if (open.status === 'queued' && open.not_before) store.db.prepare('UPDATE wikiloc_jobs SET not_before=NULL WHERE id=?').run(open.id);
    return jobRow({ ...open, not_before: null });
  }
  const row = { id: randomUUID(), kind, target, status: 'queued', message: null, requested_by: user.username, created_at: now(), updated_at: now() };
  store.db
    .prepare('INSERT INTO wikiloc_jobs(id,kind,target,status,message,requested_by,created_at,updated_at) VALUES(?,?,?,?,?,?,?,?)')
    .run(...Object.values(row));
  return jobRow(row);
}

/**
 * Queues a pasted or shared link (any text containing one is accepted). A walk
 * already in the app is read again; `known` and `walkId` let the screen offer
 * to review an imported one again (reopenWalk).
 */
export function queueLink(store, body, user) {
  const found = trailUrl(body.url || body.text);
  if (!found) throw fail('INVALID_WALK', 'No Wikiloc trail link found');
  const known = store.db.prepare('SELECT id, status, name, date FROM wikiloc_walks WHERE wikiloc_id=?').get(found.wikilocId);
  return {
    job: addJob(store, 'trail', found.url, user),
    known: known?.status || null,
    walkId: known?.id || null,
    name: known?.name || null,
    date: known?.date || null,
  };
}

/**
 * The daily look at the followed profiles: «Buscar nuevos» (queueSync) by itself, once a day from this hour in
 * Ecuador (UTC-5 all year). 21:00: the server's browser passes Cloudflare's check through the home computer's tunnel,
 * which is up in the evening (the computer was off from 23:34 to 16:24 on 9-10 Nov 2026); the day's work at Ikiam is
 * over; the server's night jobs come later (backup 00:01, nightly tests 01:30, Drive sync 03:00), and the retries
 * (5 and 20 minutes) are over before the nightly reads /health. WIKILOC_DAILY_CHECK=0 in service.env turns it off.
 */
export const DAILY_SYNC_HOUR_EC = 21;
/** The requester of the daily jobs (`requestedBy` in the jobs API); any editor can remove a waiting walk it found (deleteWalk). */
const DAILY_SYNC_USER = { username: 'wikiloc-daily' };

/**
 * Queues the day's look once its hour has come (`at`: the clock, for tests): one job per followed profile, as
 * «Buscar nuevos». Null when not yet, done today already, or no profile followed. A profile whose job still waits or
 * runs gets no second one, and its retry wait is kept (Buscar nuevos would clear it).
 */
export function dailySync(store, at = Date.now()) {
  const ec = new Date(at - 5 * 3600_000);
  const day = ec.toISOString().slice(0, 10);
  if (ec.getUTCHours() < DAILY_SYNC_HOUR_EC || store.getSetting('wikilocDailySync') === day) return null;
  const profiles = store.db
    .prepare(
      "SELECT wikiloc_user FROM wikiloc_profiles p WHERE NOT EXISTS (SELECT 1 FROM wikiloc_jobs j WHERE j.kind='profile' AND j.target=p.wikiloc_user AND j.status IN ('queued','running')) ORDER BY created_at",
    )
    .all();
  if (!store.db.prepare('SELECT 1 FROM wikiloc_profiles LIMIT 1').get()) return null;
  store.setSetting('wikilocDailySync', day);
  const jobs = profiles.map(p => addJob(store, 'profile', p.wikiloc_user, DAILY_SYNC_USER));
  console.log(`Wikiloc daily check ${day}: ${jobs.length} followed profiles queued`);
  return { day, jobs };
}

/** Looks every 10 minutes whether the day's look is due (createApp; stop() on close). */
export function startDailySync(store, { now = Date.now } = {}) {
  const timer = setInterval(() => {
    try {
      dailySync(store, now());
    } catch (e) {
      console.error('Wikiloc daily check:', e.message);
    }
  }, 10 * 60_000);
  timer.unref?.();
  return { stop: () => clearInterval(timer) };
}

/** One job per followed profile, to look for monitoring trails not yet in the app. */
export function queueSync(store, user) {
  const profiles = store.db.prepare('SELECT * FROM wikiloc_profiles ORDER BY created_at').all();
  if (!profiles.length) throw fail('NO_PROFILES', 'Add a Wikiloc profile to follow first');
  return { jobs: profiles.map(p => addJob(store, 'profile', p.wikiloc_user, user)) };
}

/**
 * Resolves which followed Wikiloc profile(s) an on-demand refresh should check:
 * - explicit `profileId` ("all", a single numeric ID/URL, or an array of IDs), or
 * - omitted: the signed-in person's matching profile(s) (by folded collector/profile name),
 *   falling back to all followed profiles if none match.
 */
export function resolveRefreshProfiles(store, { profileId = null, user = null } = {}) {
  const all = store.db.prepare('SELECT * FROM wikiloc_profiles ORDER BY created_at').all();
  if (!all.length) return { error: 'No Wikiloc profiles are configured to follow.' };
  const byUser = new Map(all.map(p => [p.wikiloc_user, p]));

  if (profileId !== undefined && profileId !== null && String(profileId).trim() !== '') {
    if (!Array.isArray(profileId) && String(profileId).trim().toLowerCase() === 'all') {
      return { profiles: all };
    }
    const rawList = Array.isArray(profileId) ? profileId : [profileId];
    const picked = [];
    const seen = new Set();
    for (const item of rawList) {
      const raw = String(item ?? '').trim();
      const extracted = /user\.do\?id=(\d{3,12})/.exec(raw)?.[1] ?? (/^\d{3,12}$/.test(raw) ? raw : null);
      if (!extracted) return { error: 'profile_id must be a numeric Wikiloc user ID (e.g. 11910200 or 13756119) or "all"' };
      const found = byUser.get(extracted);
      if (!found) return { error: `Wikiloc profile ${extracted} is not in the followed profiles list` };
      if (!seen.has(extracted)) {
        seen.add(extracted);
        picked.push(found);
      }
    }
    return { profiles: picked };
  }

  const userTokens = foldSearchText([user?.name, user?.username].filter(Boolean).join(' '))
    .split(' ')
    .filter(tok => tok.length >= 3);
  if (userTokens.length) {
    const matched = all.filter(p => {
      const hay = foldSearchText([p.name, p.collector].filter(Boolean).join(' '));
      return hay && userTokens.some(tok => hay.includes(tok));
    });
    if (matched.length) return { profiles: matched, matchedByUser: true };
  }
  return { profiles: all, matchedByUser: false };
}

/** Queues incremental profile check jobs for the given followed Wikiloc user IDs. */
export function queueProfileJobs(store, profileIds, user) {
  return profileIds.map(id => addJob(store, 'profile', String(id), user));
}

export function listJobs(store) {
  const jobs = store.db.prepare('SELECT * FROM wikiloc_jobs ORDER BY created_at DESC LIMIT 30').all().map(jobRow);
  return { jobs, workerSeen: store.getSetting('wikilocWorkerSeen') };
}

/** A job Cloudflare's check stopped is tried again: after these waits, then it fails. */
export const RETRY_WAITS_MIN = [5, 20];

/** The worker takes the oldest waiting job whose retry time has come; jobs stuck "running" for 15 minutes are retried. */
export function claimJob(store) {
  store.setSetting('wikilocWorkerSeen', now());
  store.db
    .prepare("UPDATE wikiloc_jobs SET status='queued', updated_at=? WHERE status='running' AND updated_at < ?")
    .run(now(), new Date(Date.now() - STALE_MS).toISOString());
  const job = store.db
    .prepare("SELECT * FROM wikiloc_jobs WHERE status='queued' AND (not_before IS NULL OR not_before <= ?) ORDER BY created_at LIMIT 1")
    .get(now());
  if (!job) return { job: null };
  store.db.prepare("UPDATE wikiloc_jobs SET status='running', updated_at=? WHERE id=?").run(now(), job.id);
  const out = jobRow({ ...job, status: 'running' });
  if (job.kind === 'profile') {
    const profile = store.db.prepare('SELECT * FROM wikiloc_profiles WHERE wikiloc_user=?').get(job.target);
    out.profile = profile ? profileRow(profile) : null;
    out.knownIds = [
      ...new Set([
        ...store.db.prepare('SELECT wikiloc_id FROM wikiloc_walks').all().map(r => r.wikiloc_id),
        // Walks removed from Importar's list: not brought back by a profile check (a pasted link still does).
        ...store.db.prepare('SELECT wikiloc_id FROM wikiloc_removed').all().map(r => r.wikiloc_id),
        ...store.db
          .prepare("SELECT json_extract(data_json,'$.wikiloc.id') AS id FROM monitoring_tracks WHERE id IS NOT NULL")
          .all()
          .map(r => r.id)
          .filter(Boolean),
      ]),
    ];
    // Already-indexed trails for this profile: lets the worker stop pagination once it reaches known pages.
    out.indexedIds = store.db
      .prepare('SELECT wikiloc_id FROM wikiloc_trail_index WHERE profile_id=?')
      .all(job.target)
      .map(r => r.wikiloc_id);
  }
  return { job: out };
}

export function finishJob(store, id, body) {
  const job = store.db.prepare('SELECT * FROM wikiloc_jobs WHERE id=?').get(id);
  if (!job) throw fail('JOB_NOT_FOUND', 'Job not found', 404);
  // Cloudflare's check did not clear (`retry`): queued again for later while tries are left.
  const attempts = (job.attempts ?? 0) + (body.status === 'retry' ? 1 : 0);
  if (body.status === 'retry' && attempts <= RETRY_WAITS_MIN.length) {
    const at = new Date(Date.now() + RETRY_WAITS_MIN[attempts - 1] * 60_000);
    const hour = at.toLocaleTimeString('es-EC', { timeZone: 'America/Guayaquil', hour: '2-digit', minute: '2-digit', hourCycle: 'h23' });
    store.db
      .prepare("UPDATE wikiloc_jobs SET status='queued', attempts=?, not_before=?, message=?, updated_at=? WHERE id=?")
      .run(
        attempts,
        at.toISOString(),
        `${text(body.message, 300) || 'Cloudflare'}: se intenta de nuevo hacia las ${hour} (intento ${attempts + 1} de ${RETRY_WAITS_MIN.length + 1})`,
        now(),
        id,
      );
    return { job: jobRow(store.db.prepare('SELECT * FROM wikiloc_jobs WHERE id=?').get(id)) };
  }
  const status = body.status === 'done' ? 'done' : 'failed';
  store.db
    .prepare('UPDATE wikiloc_jobs SET status=?, message=?, attempts=?, updated_at=? WHERE id=?')
    .run(status, text(body.message, 1000), attempts, now(), id);
  // In the app's log (journalctl --user -u ithomiini) as well as on Importar; /health's `wikiloc` and the nightly flag it.
  if (status === 'failed')
    console.error(`Wikiloc import failed: ${job.kind} job ${id} (try ${(job.attempts ?? 0) + 1}): ${text(body.message, 300) || 'no message'}`);
  if (job.kind === 'profile' && status === 'done') {
    store.db.prepare('UPDATE wikiloc_profiles SET last_checked=?, name=COALESCE(?, name) WHERE wikiloc_user=?').run(now(), text(body.profileName, 120), job.target);
    if (Array.isArray(body.trails) && body.trails.length) upsertTrailIndex(store, body.trails.slice(0, 5000), { profileId: job.target });
  }
  return { job: jobRow(store.db.prepare('SELECT * FROM wikiloc_jobs WHERE id=?').get(id)) };
}

/** A followed profile not looked at for this long (or never since it was followed): flagged as `stale`. */
export const PROFILE_STALE_DAYS = 30;
/** The worker asks for work every 30 s, a minute after an error, and after each job (a profile's took 9 minutes). */
const WORKER_SILENT_MS = 60 * 60_000;

/**
 * Whether the Wikiloc imports work, for /health (public: counts and times only, no links, names or messages) and the
 * nightly check (scripts/nightly-app-checks.mjs). In Oct 2026 three imports failed and no walk came in for six weeks
 * with nothing saying so outside Importar. `status`:
 * - `failing`: the latest finished job failed (`failedSinceOk` jobs since the last that worked), a followed profile's
 *   latest check failed (`profilesFailing`), or the worker
 *   has not asked for work in an hour;
 * - `stale`: a followed profile has not been looked at in PROFILE_STALE_DAYS days (Importar's «Buscar nuevos»);
 * - `ok`, or `unused` before any job or profile.
 */
export function wikilocHealth(store, at = Date.now()) {
  const db = store.db;
  const lastOk = db.prepare("SELECT max(updated_at) AS t FROM wikiloc_jobs WHERE status='done'").get().t ?? null;
  const failed = db
    .prepare("SELECT count(*) AS n, max(updated_at) AS t FROM wikiloc_jobs WHERE status='failed' AND (? IS NULL OR updated_at > ?)")
    .get(lastOk, lastOk);
  // A followed profile whose latest finished check failed (a profile failing each night would hide behind the others).
  const profileFailed = db
    .prepare(
      `SELECT count(*) AS n, max(j.updated_at) AS t FROM wikiloc_profiles p JOIN wikiloc_jobs j ON j.kind='profile' AND j.target=p.wikiloc_user
       WHERE j.status='failed' AND j.id = (SELECT id FROM wikiloc_jobs k WHERE k.kind='profile' AND k.target=p.wikiloc_user
         AND k.status IN ('done','failed') ORDER BY k.updated_at DESC, k.rowid DESC LIMIT 1)`,
    )
    .get();
  const waiting = db.prepare("SELECT count(*) AS n FROM wikiloc_jobs WHERE status IN ('queued','running')").get().n;
  const profiles = db.prepare('SELECT count(*) AS n, min(COALESCE(last_checked, created_at)) AS t FROM wikiloc_profiles').get();
  const jobs = db.prepare('SELECT count(*) AS n FROM wikiloc_jobs').get().n;
  const workerSeen = store.getSetting('wikilocWorkerSeen') || null;
  // A job of its own claimed within the hour means it was seen then too; one left `running` longer was cut.
  const silent = jobs > 0 && (!workerSeen || at - Date.parse(workerSeen) > WORKER_SILENT_MS);
  const stale = profiles.n > 0 && at - Date.parse(profiles.t) > PROFILE_STALE_DAYS * 864e5;
  const status = failed.n > 0 || profileFailed.n > 0 || silent ? 'failing' : stale ? 'stale' : jobs || profiles.n ? 'ok' : 'unused';
  return {
    status,
    // Why it is failing: the latest import failed, or the worker went silent.
    ...(status === 'failing' ? { reason: failed.n > 0 || profileFailed.n > 0 ? 'failed' : 'worker' } : {}),
    lastOk,
    failedSinceOk: failed.n,
    // Followed profiles whose latest check failed.
    profilesFailing: profileFailed.n,
    lastFailed: [failed.t, profileFailed.t].filter(Boolean).sort().at(-1) ?? null,
    waiting,
    workerSeen,
    profiles: profiles.n,
    oldestProfileCheck: profiles.n ? profiles.t : null,
    // The day (Ecuador) the daily check last ran (it queues the profiles with no open job); /health adds `daily`, on or off.
    dailyQueued: store.getSetting('wikilocDailySync') || null,
  };
}

/** Who requested the job a walk comes from: the walk is theirs, not the worker's. */
export function jobRequester(store, jobId) {
  return jobId ? store.db.prepare('SELECT requested_by FROM wikiloc_jobs WHERE id=?').get(String(jobId))?.requested_by || null : null;
}

export function listProfiles(store) {
  return store.db.prepare('SELECT * FROM wikiloc_profiles ORDER BY created_at').all().map(profileRow);
}

/** Follows a profile, given its page link (…/wikiloc/user.do?id=13756119) or number. */
export function addProfile(store, body, user) {
  const id = /user\.do\?id=(\d{3,12})/.exec(String(body.url || ''))?.[1] || /^\d{3,12}$/.exec(String(body.url || '').trim())?.[0];
  if (!id) throw fail('INVALID_PROFILE', 'Paste the link of a Wikiloc profile (…/wikiloc/user.do?id=…)');
  // "monitor" also catches typos such as "Monitoro 12/7".
  const pattern = text(body.pattern, 100) || 'monitor';
  const collector = text(body.collector, 120);
  const existing = store.db.prepare('SELECT * FROM wikiloc_profiles WHERE wikiloc_user=?').get(id);
  if (existing) {
    store.db
      .prepare('UPDATE wikiloc_profiles SET pattern=?, collector=COALESCE(?, collector), name=COALESCE(?, name) WHERE id=?')
      .run(text(body.pattern, 100) || existing.pattern, collector, text(body.name, 120), existing.id);
    return { profile: profileRow(store.db.prepare('SELECT * FROM wikiloc_profiles WHERE id=?').get(existing.id)) };
  }
  const row = {
    id: randomUUID(),
    wikiloc_user: id,
    name: text(body.name, 120),
    pattern,
    added_by: user.username,
    created_at: now(),
    last_checked: null,
    collector,
  };
  store.db
    .prepare('INSERT INTO wikiloc_profiles(id,wikiloc_user,name,pattern,added_by,created_at,last_checked,collector) VALUES(?,?,?,?,?,?,?,?)')
    .run(...Object.values(row));
  return { profile: profileRow(row) };
}

export function removeProfile(store, id) {
  if (!store.db.prepare('DELETE FROM wikiloc_profiles WHERE id=?').run(id).changes) throw fail('PROFILE_NOT_FOUND', 'Profile not found', 404);
  return { ok: true };
}

// ------------------------------------------------ multi-profile trail index & read-only lookup

const DEFAULT_FIND_LIMIT = 20;
const MAX_FIND_LIMIT = 100;

/**
 * Upserts normalized trail metadata entries into `wikiloc_trail_index` (from profile syncs or saveWalk).
 * `authoritative: true` (saveWalk) updates recorded_date + recorded_month together from the full trail page;
 * listing-card syncs (`authoritative: false`) never overwrite a saved walk's date, month, place or distance.
 */
export function upsertTrailIndex(store, trails, { profileId = null, walkId = null, authoritative = false } = {}) {
  const list = Array.isArray(trails) ? trails : [];
  if (!list.length) return { indexed: 0, skipped: 0 };
  const db = store.db;
  const existingStmt = db.prepare(
    `SELECT profile_id, title, place, recorded_date, recorded_month, uploaded_date, distance_km, walk_id
     FROM wikiloc_trail_index WHERE wikiloc_id = ?`,
  );
  const upsertStmt = db.prepare(
    `INSERT INTO wikiloc_trail_index(
       wikiloc_id, wikiloc_id_num, profile_id, trail_url, title, place,
       recorded_date, recorded_month, uploaded_date, distance_km, search_text, walk_id, indexed_at
     ) VALUES(?,?,?,?,?,?,?,?,?,?,?,?,?)
     ON CONFLICT(wikiloc_id) DO UPDATE SET
       wikiloc_id_num = excluded.wikiloc_id_num,
       profile_id = excluded.profile_id,
       trail_url = excluded.trail_url,
       title = excluded.title,
       place = excluded.place,
       recorded_date = excluded.recorded_date,
       recorded_month = excluded.recorded_month,
       uploaded_date = excluded.uploaded_date,
       distance_km = excluded.distance_km,
       search_text = excluded.search_text,
       walk_id = excluded.walk_id,
       indexed_at = excluded.indexed_at`,
  );
  const stamp = now();
  let indexed = 0;
  let skipped = 0;
  const ownTx = !db.isTransaction;
  if (ownTx) db.exec('BEGIN IMMEDIATE');
  try {
    for (const raw of list) {
      const meta = normalizeTrailMeta(raw, profileId);
      if (!meta) {
        skipped++;
        continue;
      }
      const prev = existingStmt.get(meta.wikilocId);
      const rawTitle = String(raw.title ?? raw.name ?? '').replace(/\s+/g, ' ').trim();
      const keepSaved = !authoritative && Boolean(prev?.walk_id);
      const titleChanged = Boolean(prev && rawTitle && prev.title !== rawTitle);
      const prevTitleDate = prev ? walkDate(prev.title, null, null) : null;
      const prevTitleMonth = prev ? (prevTitleDate ? prevTitleDate.slice(0, 7) : parseRecordedMonth(prev.title)) : null;
      const retitleDateFromTitle = titleChanged && prev.recorded_date !== null && prev.recorded_date === prevTitleDate;
      const retitleMonthFromTitle = titleChanged && prev.recorded_month !== null && prev.recorded_month === prevTitleMonth;
      const keepExistingDate = keepSaved || (!authoritative && !retitleDateFromTitle && Boolean(prev?.recorded_date));
      const keepExistingMonth = keepSaved || (!authoritative && !retitleMonthFromTitle && Boolean(prev?.recorded_month));
      const mergedProfileId = meta.profileId ?? prev?.profile_id ?? null;
      const mergedTitle = (rawTitle ? meta.title : prev?.title) || meta.title || `Wikiloc ${meta.wikilocId}`;
      const mergedPlace = keepSaved ? (prev.place ?? meta.place) : (meta.place ?? prev?.place ?? null);
      const mergedRecordedDate = keepExistingDate
        ? prev.recorded_date
        : authoritative || retitleDateFromTitle
          ? meta.recordedDate
          : (meta.recordedDate ?? prev?.recorded_date ?? null);
      const mergedRecordedMonth = mergedRecordedDate
        ? mergedRecordedDate.slice(0, 7)
        : keepExistingMonth
          ? prev.recorded_month
          : authoritative || retitleMonthFromTitle
            ? meta.recordedMonth
            : (meta.recordedMonth ?? prev?.recorded_month ?? null);
      const mergedUploadedDate = keepSaved ? (prev.uploaded_date ?? meta.uploadedDate) : (meta.uploadedDate ?? prev?.uploaded_date ?? null);
      const mergedDistanceKm = keepSaved ? (prev.distance_km ?? meta.distanceKm) : (meta.distanceKm ?? prev?.distance_km ?? null);
      const mergedWalkId = walkId ?? (typeof raw.walkId === 'string' ? raw.walkId : null) ?? prev?.walk_id ?? null;
      const searchText = foldSearchText([mergedTitle, mergedPlace].filter(Boolean).join(' '));
      upsertStmt.run(
        meta.wikilocId,
        Number(meta.wikilocId),
        mergedProfileId,
        meta.trailUrl,
        mergedTitle,
        mergedPlace,
        mergedRecordedDate,
        mergedRecordedMonth,
        mergedUploadedDate,
        mergedDistanceKm,
        searchText,
        mergedWalkId,
        stamp,
      );
      indexed++;
    }
    if (ownTx) db.exec('COMMIT');
  } catch (e) {
    if (ownTx) db.exec('ROLLBACK');
    throw e;
  }
  return { indexed, skipped };
}

const formatIndexedWalk = r => ({
  wikiloc_id: r.wikiloc_id,
  profile_id: r.profile_id ?? null,
  profile_name: r.profile_name ?? null,
  collector: r.collector ?? null,
  title: r.title,
  place: r.place ?? null,
  recorded_date: r.recorded_date ?? null,
  recorded_month: r.recorded_month ?? null,
  uploaded_date: r.uploaded_date ?? null,
  distance_km: r.distance_km ?? null,
  trail_url: r.trail_url,
  walk_id: r.walk_id ?? null,
  walk_status: r.walk_status ?? null,
});

/**
 * Strictly read-only indexed SQLite query over `wikiloc_trail_index` across all configured profiles.
 * Parameterized SQL only; zero network calls, zero DB writes.
 */
export function queryTrailIndex(
  store,
  { dateFrom, dateTo, month, place, profileId, idMin, idMax, limit } = {},
) {
  let from = null;
  if (dateFrom !== undefined && dateFrom !== null && String(dateFrom).trim() !== '') {
    const raw = String(dateFrom).trim();
    if (!/^\d{4}-\d{2}-\d{2}$/.test(raw) || !parseIsoDate(raw))
      return { error: 'date_from must be a valid YYYY-MM-DD date' };
    from = raw;
  }
  let to = null;
  if (dateTo !== undefined && dateTo !== null && String(dateTo).trim() !== '') {
    const raw = String(dateTo).trim();
    if (!/^\d{4}-\d{2}-\d{2}$/.test(raw) || !parseIsoDate(raw))
      return { error: 'date_to must be a valid YYYY-MM-DD date' };
    to = raw;
  }
  if (from && to && from > to) return { error: 'date_from must be on or before date_to' };

  let monthFilter = null;
  if (month !== undefined && month !== null && String(month).trim() !== '') {
    const raw = String(month).trim();
    if (!/^\d{4}-(0[1-9]|1[0-2])$/.test(raw) || !parseRecordedMonth(raw))
      return { error: 'month must be YYYY-MM (e.g. 2022-12)' };
    monthFilter = raw;
  }

  let profileFilter = null;
  if (profileId !== undefined && profileId !== null && String(profileId).trim() !== '') {
    const raw = String(profileId).trim();
    const extracted = /user\.do\?id=(\d{3,12})/.exec(raw)?.[1] ?? (/^\d{3,12}$/.test(raw) ? raw : null);
    if (!extracted) return { error: 'profile_id must be a numeric Wikiloc user ID (e.g. 11910200 or 13756119)' };
    profileFilter = extracted;
  }

  let minNum = null;
  if (idMin !== undefined && idMin !== null && String(idMin).trim() !== '') {
    const n = Number(idMin);
    if (!Number.isInteger(n) || n < 1) return { error: 'id_min must be a positive integer' };
    minNum = n;
  }
  let maxNum = null;
  if (idMax !== undefined && idMax !== null && String(idMax).trim() !== '') {
    const n = Number(idMax);
    if (!Number.isInteger(n) || n < 1) return { error: 'id_max must be a positive integer' };
    maxNum = n;
  }
  if (minNum !== null && maxNum !== null && minNum > maxNum) return { error: 'id_min must be <= id_max' };

  let cappedLimit = DEFAULT_FIND_LIMIT;
  if (limit !== undefined && limit !== null && String(limit).trim() !== '') {
    const n = Number(limit);
    if (!Number.isInteger(n) || n < 1) return { error: 'limit must be an integer >= 1 (max 100)' };
    cappedLimit = Math.min(n, MAX_FIND_LIMIT);
  }

  const placeTokens = [];
  if (place !== undefined && place !== null && String(place).trim() !== '') {
    const folded = foldSearchText(String(place).slice(0, 120));
    if (folded) placeTokens.push(...folded.split(' ').filter(Boolean).slice(0, 8));
  }

  const baseClauses = [];
  const baseParams = [];
  if (profileFilter) {
    baseClauses.push('t.profile_id = ?');
    baseParams.push(profileFilter);
  }
  if (minNum !== null) {
    baseClauses.push('t.wikiloc_id_num >= ?');
    baseParams.push(minNum);
  }
  if (maxNum !== null) {
    baseClauses.push('t.wikiloc_id_num <= ?');
    baseParams.push(maxNum);
  }
  for (const tok of placeTokens) {
    baseClauses.push("t.search_text LIKE ? ESCAPE '\\'");
    baseParams.push(`%${escapeLike(tok)}%`);
  }

  const mainClauses = [...baseClauses];
  const mainParams = [...baseParams];
  if (monthFilter) {
    mainClauses.push('t.recorded_month = ?');
    mainParams.push(monthFilter);
  }
  if (from) {
    mainClauses.push('t.recorded_date >= ?');
    mainParams.push(from);
  }
  if (to) {
    mainClauses.push('t.recorded_date <= ?');
    mainParams.push(to);
  }

  const where = mainClauses.length ? `WHERE ${mainClauses.join(' AND ')}` : '';
  const total = store.db.prepare(`SELECT COUNT(*) AS n FROM wikiloc_trail_index t ${where}`).get(...mainParams).n;
  const rows = store.db
    .prepare(
      `SELECT t.wikiloc_id, t.profile_id, t.trail_url, t.title, t.place,
              t.recorded_date, t.recorded_month, t.uploaded_date, t.distance_km, t.walk_id,
              p.name AS profile_name, p.collector AS collector, w.status AS walk_status
       FROM wikiloc_trail_index t
       LEFT JOIN wikiloc_profiles p ON p.wikiloc_user = t.profile_id
       LEFT JOIN wikiloc_walks w ON w.wikiloc_id = t.wikiloc_id
       ${where}
       ORDER BY COALESCE(t.recorded_date, t.recorded_month || '-00', t.uploaded_date, '') DESC, t.wikiloc_id_num DESC
       LIMIT ?`,
    )
    .all(...mainParams, cappedLimit);

  // When filtering by date range, also surface any month-only trails (recorded_date IS NULL)
  // whose recorded_month overlaps the range (and equals `month` when supplied), using the recorded_month index.
  let monthCandidates = [];
  if (from || to) {
    const mcClauses = [...baseClauses, 't.recorded_date IS NULL'];
    const mcParams = [...baseParams];
    if (monthFilter) {
      mcClauses.push('t.recorded_month = ?');
      mcParams.push(monthFilter);
    }
    if (from) {
      mcClauses.push('t.recorded_month >= ?');
      mcParams.push(from.slice(0, 7));
    }
    if (to) {
      mcClauses.push('t.recorded_month <= ?');
      mcParams.push(to.slice(0, 7));
    }
    monthCandidates = store.db
      .prepare(
        `SELECT t.wikiloc_id, t.profile_id, t.trail_url, t.title, t.place,
                t.recorded_date, t.recorded_month, t.uploaded_date, t.distance_km, t.walk_id,
                p.name AS profile_name, p.collector AS collector, w.status AS walk_status
         FROM wikiloc_trail_index t
         LEFT JOIN wikiloc_profiles p ON p.wikiloc_user = t.profile_id
         LEFT JOIN wikiloc_walks w ON w.wikiloc_id = t.wikiloc_id
         WHERE ${mcClauses.join(' AND ')}
         ORDER BY t.recorded_month DESC, t.wikiloc_id_num DESC
         LIMIT ?`,
      )
      .all(...mcParams, Math.min(cappedLimit, DEFAULT_FIND_LIMIT))
      .map(formatIndexedWalk);
  }

  // When a date or month filter is active, count undated trails matching the other filters so callers know they exist.
  let undated = 0;
  if (from || to || monthFilter) {
    const undatedClauses = [...baseClauses, 't.recorded_date IS NULL', 't.recorded_month IS NULL'];
    undated = store.db
      .prepare(`SELECT COUNT(*) AS n FROM wikiloc_trail_index t WHERE ${undatedClauses.join(' AND ')}`)
      .get(...baseParams).n;
  }

  const profiles = store.db
    .prepare('SELECT wikiloc_user, name, collector, last_checked FROM wikiloc_profiles ORDER BY created_at')
    .all()
    .map(p => ({
      profile_id: p.wikiloc_user,
      name: p.name ?? null,
      collector: p.collector ?? null,
      last_checked: p.last_checked ?? null,
    }));

  const walks = rows.map(formatIndexedWalk);
  return {
    total,
    returned: walks.length,
    walks,
    ...(monthCandidates.length ? { month_candidates: monthCandidates } : {}),
    ...(undated ? { undated } : {}),
    profiles,
    truncated: total > walks.length,
  };
}

/** Newest indexed trails on the given profile(s), regardless of whether a date was parsed from their titles. */
export function latestTrailsForProfiles(store, profileIds, limit = 5) {
  const ids = [...new Set((Array.isArray(profileIds) ? profileIds : []).map(String).filter(Boolean))];
  if (!ids.length) return [];
  const placeholders = ids.map(() => '?').join(',');
  return store.db
    .prepare(
      `SELECT t.wikiloc_id, t.profile_id, t.trail_url, t.title, t.place,
              t.recorded_date, t.recorded_month, t.uploaded_date, t.distance_km, t.walk_id,
              p.name AS profile_name, p.collector AS collector, w.status AS walk_status
       FROM wikiloc_trail_index t
       LEFT JOIN wikiloc_profiles p ON p.wikiloc_user = t.profile_id
       LEFT JOIN wikiloc_walks w ON w.wikiloc_id = t.wikiloc_id
       WHERE t.profile_id IN (${placeholders})
       ORDER BY t.wikiloc_id_num DESC
       LIMIT ?`,
    )
    .all(...ids, Math.max(1, Math.min(Number(limit) || 5, 20)))
    .map(formatIndexedWalk);
}
