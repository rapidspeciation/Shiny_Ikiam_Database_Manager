// Reference photos for the Identificar tab (frontend/identificar/, src/views/IdentifyView.vue). The tab is cross-origin
// isolated (COEP require-corp, server/offline-id.mjs), so iNaturalist's photos cannot be shown from their own servers
// (they send no Cross-Origin-Resource-Policy): they come through here, same origin, and the phone keeps them.
//
// - GET /api/identify/ref-photo?u=<url>: one iNaturalist photo, only of iNaturalist's photo hosts and sizes (the URLs
//   /api/species-photos gives, and «large» for the full-screen viewer), streamed with a size limit. Without a sign-in only
//   the photos the server lists, with a per-address limit (server/public-reads.mjs).
// - GET /api/identify/field-photos: one photo per Ithomiini species of the identifier's head (the genera the workbook
//   files under Tribe Ithomiini, server/frozen-stock.mjs) for «Fotos para el campo»: those iNaturalist has at species
//   level (a genus fallback would show another species), with their credit; `pending` the names still being looked up.

import { randomUUID } from 'node:crypto';
import { mkdirSync, rmSync, writeFileSync } from 'node:fs';
import { readFile } from 'node:fs/promises';
import { join } from 'node:path';

const HOSTS = /^https:\/\/(inaturalist-open-data\.s3\.amazonaws\.com|static\.inaturalist\.org)\/photos\/\d+\/(square|small|medium|large)\.(jpe?g|png|gif|webp)$/i;
const MAX_BYTES = 3 * 1024 * 1024;

/** The iNaturalist photo URL, or null when it is not one this proxy sends. */
export function refPhotoUrl(u) {
  const value = String(u ?? '').trim();
  return HOSTS.test(value) ? value : null;
}

/** Streams the photo at `u` (checked by refPhotoUrl) to `res`; 404 when not allowed, 502 when iNaturalist fails. */
export async function sendRefPhoto(req, res, u, { fetchImpl = fetch } = {}) {
  const url = refPhotoUrl(u);
  const fail = (status, message) => {
    res.writeHead(status, { 'content-type': 'application/json', 'cache-control': 'no-store' });
    res.end(JSON.stringify({ error: { code: 'REF_PHOTO', message } }));
  };
  if (!url) return fail(404, 'Not an iNaturalist photo');
  let r;
  try {
    r = await fetchImpl(url, { signal: AbortSignal.timeout(15_000), redirect: 'error' });
  } catch {
    return fail(502, 'iNaturalist did not answer');
  }
  const type = r.headers.get('content-type') || '';
  const length = Number(r.headers.get('content-length') || 0);
  if (!r.ok || !type.startsWith('image/') || length > MAX_BYTES) {
    r.body?.cancel().catch(() => {});
    return fail(502, `iNaturalist: ${r.status}`);
  }
  const chunks = [];
  let got = 0;
  for await (const chunk of r.body) {
    got += chunk.length;
    if (got > MAX_BYTES) return fail(502, 'Photo too large');
    chunks.push(chunk);
  }
  const body = Buffer.concat(chunks);
  res.writeHead(200, {
    'content-type': type,
    'content-length': body.length,
    // A photo of a URL never changes; the phone keeps it (the tab's Cache Storage) for use without signal.
    'cache-control': 'private, max-age=2592000, immutable',
    'cross-origin-resource-policy': 'same-origin',
    'x-content-type-options': 'nosniff',
  });
  res.end(req.method === 'HEAD' ? undefined : body);
}

/** The head's species of the Ithomiini genera, sorted. */
export function ithomiiniSpecies(headSpecies, genera) {
  const set = new Set(genera);
  return headSpecies.filter(s => set.has(s.split(' ')[0])).sort();
}

/**
 * { species: [{ name, thumb, attribution, license, taxonUrl }], pending, total }: one photo per species that
 * iNaturalist has at species level. `photosOf` is server/species-photos.mjs's (at most `batch` names per call).
 */
export function fieldPhotos(photosOf, names, { batch = 300 } = {}) {
  const species = [];
  let pending = 0;
  for (let i = 0; i < names.length; i += batch) {
    const found = photosOf(names.slice(i, i + batch));
    for (const name of names.slice(i, i + batch)) {
      const entry = found[name];
      if (entry?.pending) pending++;
      const inat = entry?.inat;
      const photo = inat && inat.level !== 'genus' ? inat.photos?.find(p => refPhotoUrl(p.thumb)) : null;
      if (photo) species.push({ name, thumb: photo.thumb, attribution: photo.attribution, license: photo.license, taxonUrl: inat.taxon?.url ?? null });
    }
  }
  return { species, pending, total: names.length };
}

/**
 * POST /api/ai/identify-photo (server/assistant.mjs), Identificar's «En línea (servidor)», signed in only: a photo
 * the page made smaller (JPEG as base64, at most MAX_UPLOAD bytes) read by the team's AI Identifier
 * (server/identifier.mjs, the same process as identify_species), with the side of the Andes. The photo is written to
 * a file of its own for the identifier and removed after, whatever the answer: nothing is kept.
 * Returns { status, body }: 200 { species, subspecies, genus, tribe, subfamily, recorded, crop, wingBox, prior, ms } (the worker's lists),
 * plus head (the worker's head id) and fieldSex (fieldSexBlock) when the worker gave them; 400 a bad photo, 503 no identifier here or it failed.
 */
export const MAX_UPLOAD = 6 * 1024 * 1024;

/**
 * The general sex line's block from the worker (tools/identifier/field_sex.py), cleaned: the species it is for, its
 * status, the bar position p (P(female), 0 to 1, 3 decimals), the side it leans to, whether it is outside the
 * «no seguro» band, and whether the species is one of the six verified on fresh photos.
 * - Verified: the whole % only when the status is 'call' (90 to 99); a 'call' without a valid % becomes
 *   'cell_under_90' (bar, no %).
 * - Estimated (verified false, any other species of the model): also the calibration level and the number of
 *   training photos; the whole % only when the status is 'estimate' (50 to 95), inside the band too; an 'estimate'
 *   without a valid % keeps the bar and loses the %. A verified block is sent exactly as before (no new keys).
 * null when there is no block, or it is not one the page knows.
 */
const FIELD_SEX_STATUS = new Set(['call', 'band', 'cell_under_90', 'species_unsure', 'no_wings']);
const FIELD_SEX_ESTIMATE_STATUS = new Set(['estimate', 'species_unsure', 'no_wings']);
const FIELD_SEX_LEVELS = new Set(['species', 'genus', 'family', 'global']);
export function fieldSexBlock(fs) {
  if (!fs || typeof fs !== 'object' || typeof fs.species !== 'string') return null;
  const estimated = fs.verified === false;
  if (!(estimated ? FIELD_SEX_ESTIMATE_STATUS : FIELD_SEX_STATUS).has(fs.status)) return null;
  const p = Number(fs.p);
  if (!Number.isFinite(p) || p < 0 || p > 1 || (fs.sex !== 'female' && fs.sex !== 'male')) return null;
  const out = { species: fs.species, status: fs.status, p: Math.round(p * 1000) / 1000, sex: fs.sex, sure: fs.sure === true, version: typeof fs.version === 'string' ? fs.version : null };
  if (estimated) {
    if (!FIELD_SEX_LEVELS.has(fs.level)) return null;
    const n = Number(fs.trainPhotos);
    const est = { ...out, verified: false, level: fs.level, trainPhotos: Number.isInteger(n) && n > 0 ? n : null };
    if (fs.status !== 'estimate') return est;
    const pct = Number(fs.pct);
    if (!Number.isInteger(pct) || pct < 50 || pct > 95) return est;
    return { ...est, pct };
  }
  if (fs.status !== 'call') return out;
  const pct = Number(fs.pct);
  if (!Number.isInteger(pct) || pct < 90 || pct > 99) return { ...out, status: 'cell_under_90' };
  return { ...out, pct };
}
/** Validate V3-11 smooth Beta display confidence block forwarded from worker.py (post-geo_prior display only). */
export function displayConfidenceBlock(dc) {
  if (!dc || typeof dc !== 'object') return null;
  const prob = v => {
    const n = Number(v);
    return Number.isFinite(n) && n >= 0 && n <= 1 ? Math.round(n * 1e4) / 1e4 : null;
  };
  const species = prob(dc.species);
  const genus = prob(dc.genus);
  if (species === null || genus === null) return null;
  const genera = {};
  if (dc.genera && typeof dc.genera === 'object' && !Array.isArray(dc.genera)) {
    for (const [k, v] of Object.entries(dc.genera)) {
      const p = prob(v);
      if (k && p !== null) genera[k] = p;
    }
  }
  const method = typeof dc.method === 'string' && dc.method ? dc.method : 'v3_11_beta_slot1';
  return { species, genus, ...(Object.keys(genera).length ? { genera } : {}), method };
}

const IMMATURE_KILL_SWITCH = new Set(['0', 'false', 'off', 'no']);
const IMMATURE_STAGES = new Set(['larva', 'pupa']);
const IMMATURE_RANKS = new Set(['species', 'genus', 'family', 'abstain']);

/** Server kill-switch env var: IMMATURE_ID in {"0", "false", "off", "no"} (case-insensitive) disables immature_id. */
export function isImmatureIdEnabled(env = process.env) {
  const raw = env?.IMMATURE_ID;
  if (raw === undefined || raw === null) return true;
  return !IMMATURE_KILL_SWITCH.has(String(raw).trim().toLowerCase());
}

/** Validate ImmLep-v1 immature_id block forwarded from worker.py (triggered larva/pupa or unsupported egg; else null). */
export function immatureIdBlock(imm) {
  if (!imm || typeof imm !== 'object' || Array.isArray(imm)) return null;
  const modelVersion = typeof imm.model_version === 'string' && imm.model_version ? imm.model_version : null;
  if (!modelVersion) return null;
  if (imm.triggered === false) {
    if (imm.stage !== 'egg' || imm.decision_rank !== 'unsupported_stage') return null;
    return {
      triggered: false,
      stage: 'egg',
      decision_rank: 'unsupported_stage',
      model_version: modelVersion,
      abstain_reason: 'unsupported_stage',
    };
  }
  if (imm.triggered !== true || !IMMATURE_STAGES.has(imm.stage) || !IMMATURE_RANKS.has(imm.decision_rank)) return null;
  const prob = v => {
    const n = Number(v);
    return Number.isFinite(n) && n >= 0 && n <= 1 ? Math.round(n * 1e4) / 1e4 : null;
  };
  const routeScore = prob(imm.route_score);
  if (routeScore === null) return null;
  const taxon = obj => {
    if (!obj || typeof obj !== 'object' || typeof obj.name !== 'string' || !obj.name) return null;
    const p = prob(obj.prob);
    const rp = prob(obj.raw_prob);
    return p !== null && rp !== null ? { name: obj.name, prob: p, raw_prob: rp } : null;
  };
  const isAbstain = imm.decision_rank === 'abstain';
  const abstainReason = isAbstain
    ? imm.abstain_reason === 'inconsistent_taxonomy'
      ? 'inconsistent_taxonomy'
      : 'below_family_threshold'
    : null;
  let family = null;
  let genus = null;
  let species = null;
  if (abstainReason === 'inconsistent_taxonomy') {
    if (imm.family !== null && imm.family !== undefined && !taxon(imm.family)) return null;
    if (imm.genus !== null && imm.genus !== undefined && !taxon(imm.genus)) return null;
    if (imm.species !== null && imm.species !== undefined && !taxon(imm.species)) return null;
  } else if (isAbstain) {
    family = imm.family === null ? null : taxon(imm.family);
    genus = imm.genus === null ? null : taxon(imm.genus);
    species = imm.species === null ? null : taxon(imm.species);
    if ((imm.family !== null && !family) || (imm.genus !== null && !genus) || (imm.species !== null && !species)) return null;
  } else {
    family = taxon(imm.family);
    genus = taxon(imm.genus);
    species = taxon(imm.species);
    if (!family || !genus || !species) return null;
  }
  if (!Array.isArray(imm.top3_genera) || imm.top3_genera.length === 0) return null;
  const top3_genera = [];
  for (const g of imm.top3_genera.slice(0, 3)) {
    if (!g || typeof g !== 'object' || typeof g.name !== 'string' || !g.name || typeof g.family !== 'string' || !g.family) return null;
    const p = prob(g.prob);
    const rp = prob(g.raw_prob);
    if (p === null || rp === null) return null;
    top3_genera.push({ name: g.name, family: g.family, prob: p, raw_prob: rp });
  }
  const cut = imm.cutoffs;
  if (!cut || typeof cut !== 'object') return null;
  const cSp = Number(cut.species);
  const cGen = Number(cut.genus);
  const cFam = Number(cut.family);
  if (![cSp, cGen, cFam].every(v => Number.isFinite(v) && v >= 0 && v <= 1)) return null;
  return {
    triggered: true,
    stage: imm.stage,
    route_score: routeScore,
    decision_rank: imm.decision_rank,
    family,
    genus,
    species,
    top3_genera,
    cutoffs: { species: cSp, genus: cGen, family: cFam },
    model_version: modelVersion,
    abstain_reason: abstainReason,
  };
}
const bad = (status, code, message) => ({ status, body: { error: { code, message } } });
/**
 * The photo of a request checked: { photo (its base64), side } or { error: { status, body } }. The page sends any
 * photo the browser opens (JPEG, PNG, WebP, HEIC where the phone reads it) as a JPEG of at most 1600 px
 * (frontend/src/lib/identifyOnline.ts photoCanvas), so only a JPEG of at most MAX_UPLOAD bytes is taken.
 */
export function checkPhoto(body) {
  const data = typeof body?.photo === 'string' ? body.photo : '';
  if (!data || data.length > Math.ceil(MAX_UPLOAD / 3) * 4 || !/^[A-Za-z0-9+/=]+$/.test(data)) return { error: bad(400, 'invalid_photo', 'Send the photo as base64 JPEG.') };
  const head = Buffer.from(data.slice(0, 8), 'base64');
  if (head.length < 4 || head[0] !== 0xff || head[1] !== 0xd8) return { error: bad(400, 'invalid_photo', 'The photo must be a JPEG.') };
  return { photo: data, side: body?.side === 'East' || body?.side === 'West' ? body.side : null };
}
/**
 * `priority` (server/identifier.mjs): 0 a team member waiting (the default, «first»), 1 a visitor's photo
 * (server/visitor-identify.mjs), after the team's and before the background ones; a visitor's `signal` takes it out of
 * the identifier's queue while it waits, and its `ticket` asks its place there.
 */
export async function identifyUpload({ identifier, body, scratch, sides = async () => null, priority = 0, signal = null, ticket = null }) {
  if (!identifier) return bad(503, 'unavailable', 'The identifier is not installed on this server.');
  const checked = checkPhoto(body);
  if (checked.error) return checked.error;
  const bytes = Buffer.from(checked.photo, 'base64');
  const side = checked.side;
  mkdirSync(scratch, { recursive: true, mode: 0o700 });
  const path = join(scratch, `${randomUUID()}.jpg`);
  try {
    writeFileSync(path, bytes, { mode: 0o600 });
    const out = await identifier.identify({ path, side, ...(priority ? { priority, signal, ticket } : { first: true }) });
    if (!out || out.error) return bad(503, 'identifier_failed', String(out?.error ?? 'The identifier did not answer.'));
    const pairs = list => (Array.isArray(list) ? list.filter(x => Array.isArray(x) && typeof x[0] === 'string').map(([n, p]) => [n, Number(p) || 0]) : []);
    const species = pairs(out.species);
    const known = await sides().catch(() => null);
    const fieldSex = fieldSexBlock(out.fieldSex);
    const displayConfidence = displayConfidenceBlock(out.displayConfidence);
    const immature_id = isImmatureIdEnabled() ? immatureIdBlock(out.immature_id) : null;
    return {
      status: 200,
      body: {
        species,
        // The sides of the Andes where the head records each species in Ecuador (the frozen panel's targets).
        recorded: known ? Object.fromEntries(species.filter(([n]) => known.has(n)).map(([n]) => [n, known.get(n)])) : null,
        subspecies: pairs(out.subspecies),
        genus: pairs(out.genus),
        // Each tribe's and subfamily's total (worker.py, placeholders left out): the page's tribe / subfamily
        // answer (frontend/src/lib/identifyResult.ts headline).
        tribe: pairs(out.tribe),
        subfamily: pairs(out.subfamily),
        crop: typeof out.crop === 'string' ? out.crop : null,
        ...(out.attnRecrop === true ? { attnRecrop: true } : {}),
        wingBox: Array.isArray(out.wingBox) && out.wingBox.length === 4 ? out.wingBox.map(Number) : null,
        prior: out.prior ?? null,
        ms: Number(out.ms) || null,
        ...(typeof out.head === 'string' && out.head ? { head: out.head } : {}),
        ...(displayConfidence ? { displayConfidence } : {}),
        ...(out.life_stage ? { life_stage: out.life_stage } : {}),
        // Only when there is one (one of the general sex line's species): other answers stay as they were.
        ...(fieldSex ? { fieldSex } : {}),
        immature_id,
      },
    };
  } finally {
    rmSync(path, { force: true });
  }
}

/**
 * species -> { East, West }: where the offline head's JSON (the same head as the server's) records each species in
 * Ecuador, as frontend/src/lib/offlineId.ts speciesSides reads it (geo: one hex digit per leaf, bits 1 known,
 * 2 in Ecuador, 4 East, 8 West). Read once per file.
 */
let sidesMemo = { path: null, sides: null };
export async function headSides(path) {
  if (sidesMemo.path === path) return sidesMemo.sides;
  const meta = JSON.parse(await readFile(path, 'utf8'));
  const out = new Map();
  if (typeof meta.geo === 'string' && Array.isArray(meta.leaf2sp))
    for (let r = 0; r < meta.geo.length; r++) {
      const g = parseInt(meta.geo[r], 16);
      if (!(g & 1) || !(g & 2)) continue;
      const name = meta.species[meta.leaf2sp[r]];
      const e = out.get(name) ?? { East: false, West: false };
      if (g & 4) e.East = true;
      if (g & 8) e.West = true;
      out.set(name, e);
    }
  sidesMemo = { path, sides: out };
  return out;
}
