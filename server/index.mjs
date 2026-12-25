import { t3Admin, t3Checks, t3Pairing } from './t3admin.mjs';
import { createT3Bridge } from './t3bridge.mjs';
import { chatStarter, createT3Projects, projectKey, provisioner } from './t3projects.mjs';
import { REVIEW_PROMPT } from './rename-photos.mjs';
import { meetingDocsConfig } from './meeting-doc.mjs';
import http from 'node:http';
import { execFile } from 'node:child_process';
import { readFileSync, statSync, createReadStream, existsSync, chmodSync, renameSync, writeFileSync } from 'node:fs';
import { join, resolve, extname, dirname } from 'node:path';
import { fileURLToPath } from 'node:url';
import { createHash, randomUUID } from 'node:crypto';
import { backup } from 'node:sqlite';
import { brotliCompress, brotliCompressSync, constants as zlib, gzip, gzipSync } from 'node:zlib';
import { promisify } from 'node:util';
import { Store } from './store.mjs';
import { copyBeside } from './replica.mjs';
import { openFileSheets } from './file-sheets.mjs';
import { applyBatch } from './batch.mjs';
import { cellHistory, historyGroup, historyGroups, previewEdits, sheetAsOf, undoEdits } from './history.mjs';
import {
  addProfile,
  attachWalkPhotos,
  claimJob,
  deleteTrack,
  deleteWalk,
  getPhoto,
  finishJob,
  listJobs,
  listProfiles,
  listTracks,
  listWalks,
  queueLink,
  queueSync,
  removeProfile,
  reopenWalk,
  saveTrack,
  saveWalk,
  wikilocHealth,
  startDailySync,
  rematchTracks,
  applyRematch,
  linkCapture,
  storeReviewedWalk,
} from './monitoring.mjs';
import { freshCorrections, monitoringRowsCsv, pointsCsv, walksGpx } from './monitoring-export.mjs';
import { research } from './research.mjs';
import { compactSpecimens, compressedAnswer, idSuggestions, insectaryGaps, insectaryStart, specimenAnswer, specimenChanges, tableChanges, tableRevision, tableText, tableView } from './grid.mjs';
import { holdId, releaseHold } from './holds.mjs';
import { searchRange } from './search.mjs';
import { serveOfflineId } from './offline-id.mjs';
import { frozenStock, headSpecies, syncedAt } from './frozen-stock.mjs';
import { checkPhoto, fieldPhotos, ithomiiniSpecies, refPhotoUrl, sendRefPhoto } from './identify-photos.mjs';
import { createPublicAiId, DEFAULT_ALLOWED_ORIGINS } from './public-ai-id.mjs';
import { createVisitorIdentify } from './visitor-identify.mjs';
import { AddressLimiter, anonymousSpeciesPhotos, clientAddress, createPublicLists, DriveBudget, publicPhotoFile, queueAdmission } from './public-reads.mjs';
import { ITHOMIINI_GENERA } from '../frontend/src/lib/ithomiiniGenera.ts';
import { extendPremadeRows } from './premade.mjs';
import {
  addClutchCheck,
  addClutchEvent,
  addClutchStep,
  clutchDay,
  clutchEvents,
  clutchState,
  notebookChanges,
  removeClutchCheck,
  removeClutchEvent,
  renameClutchGroup,
  setClutchNote,
  setClutchSettings,
  setNotebookUpTo,
  undoClutchStep,
  updateClutchEvent,
} from './clutches.mjs';
import {
  addMark,
  cancelCensus,
  censusDetail,
  censusOverview,
  finishCensus,
  learnedLookAlikes,
  removeMark,
  reopenCensus,
  setCensusNotebook,
  startCensus,
  updateMark,
} from './census.mjs';
import { enteredDeaths, notebookUpdate, openedHighlights } from './paper-notebook.mjs';
import { createSheetHook } from './hooks.mjs';
import { createInvitations, mailerFromEnv } from './invitations.mjs';
import { createPasswordResets } from './passwordReset.mjs';
import { freshSummary } from './summary.mjs';
import { applyIdChange, planIdChange } from './insectaryId.mjs';
import { UNIQUE, TUBE_FIELD } from './verifications.mjs';
import { CHECK_KINDS, checkData, freshIssues } from './checks.mjs';
import { createChecksHost } from './checks-host.mjs';
import { createSearchHost } from './search-host.mjs';
import { reviewPage, setVerdicts, trainingLabels, verdictHistory } from './review.mjs';
import { allSuggestions, suggestionPage, suggestionSources, suggestionsCsv } from './suggestions/index.mjs';
import { solvedFindings } from './findings.mjs';
import { freshAlerts } from './alerts.mjs';
import { REPO_ROOT, createInstructions } from './instructions.mjs';
import { ASK_TEXT, REVISE_TEXT, createDocReview, createGitSync } from './doc-review.mjs';
import { measureModules, measureWith, readBudget } from '../scripts/context-budget.mjs';
import { createPhotoService, photoCacheDir } from './photos.mjs';
import { createSpeciesPhotos } from './species-photos.mjs';
import { CHUNK_MAX, clutchPhotoDir, createClutchPhotos } from './clutch-photos.mjs';
import { contributionsDir, createContributions } from './contributions.mjs';
import { listOptions } from './verify.mjs';
import { moduleMap, validateValues } from './schema.mjs';
import { REAL_ID, checkWorkbookId, workbookFromEnv, workbookUrl } from './workbook.mjs';
import { chatModel, createWhatsAppRelay, ensureServiceUser, t3Glue, verifySignature, wacliSender } from './whatsapp.mjs';
import { haikuGate } from './whatsapp-gate.mjs';
import { claudeUsage } from './claude-usage.mjs';

/** The WhatsApp gate when WA_GATE is not set: the one the calibration passed (tools/whatsapp/README.md). */
const WA_GATE_DEFAULT = 'rules';
import { tellChat } from './t3tell.mjs';
import { watchEventLoop } from './event-loop.mjs';
import { createReadings } from './readings.mjs';
import { createSexCheck } from './sex-check.mjs';
import { galleryFiles } from './gallery-public.mjs';
import { createSiteUpdates } from './site-updates.mjs';
import { reportFile, reportsDir } from './rack-tools.mjs';
import { scansRoute } from './scans.mjs';
import {
  LAB_COOKIE,
  VERIFY_HEADER,
  clearLabCookie,
  extractCookie,
  formatLabCookie,
  isLabAllowed,
  labAccepts,
  labConfigFromEnv,
  labRequestSession,
  labSnapshotAt,
  labTtl,
  signLabCookie,
  signLabVerify,
  verifyLabCookie,
} from './lab-channel.mjs';
import {
  setup,
  login,
  labOpenLogin,
  getSession,
  checkCsrf,
  revoke,
  cookie,
  publicUser,
  requireAdmin,
  resolveAccount,
  createUser,
  updateUser,
  csrfForSession,
} from './auth.mjs';

const here = dirname(fileURLToPath(import.meta.url));
const webRoot = resolve(here, '../web');
/** The Rename Photos app built for this site (scripts/build-rename-app.sh), shown in the «Fotos» tab. */
const renameAppRoot = resolve(here, '../rename-app');
const now = () => new Date().toISOString();
const gzipAsync = promisify(gzip);
const brotliAsync = promisify(brotliCompress);
const accepts = (req, encoding) => new RegExp(`\\b${encoding}\\b`).test(req?.headers['accept-encoding'] || '');
const fail = (code, message, status = 400, details) => Object.assign(new Error(message), { code, status, details });
const json = (res, status, value, headers = {}) => send(res, status, JSON.stringify(value), headers);
/**
 * Sends JSON, compressed when the client accepts it and the body is large: brotli
 * (at a fast level: a 500-row proposal list, 216 kB, takes 1.4 ms, to 25 kB), else
 * gzip (27 kB); `ready`: the body compressed already (a cached answer), as { br } or { gzip }.
 */
function send(res, status, text, headers = {}, ready = null) {
  const large = !!ready || text.length > 8192;
  const encoding = !large
    ? null
    : accepts(res.req, 'br') && (!ready || ready.br)
      ? 'br'
      : accepts(res.req, 'gzip')
        ? 'gzip'
        : null;
  res.writeHead(status, {
    'content-type': 'application/json; charset=utf-8',
    'cache-control': 'no-store',
    'x-content-type-options': 'nosniff',
    vary: res.hasHeader('x-ithomiini-channel') ? 'Accept-Encoding, X-Ithomiini-Channel' : 'accept-encoding',
    ...(encoding ? { 'content-encoding': encoding } : {}),
    ...headers,
  });
  res.end(
    encoding === 'br'
      ? ready?.br ||
          brotliCompressSync(text, { params: { [zlib.BROTLI_PARAM_QUALITY]: 4, [zlib.BROTLI_PARAM_SIZE_HINT]: Buffer.byteLength(text) } })
      : encoding === 'gzip'
        ? ready?.gzip || gzipSync(text)
        : text,
  );
}
/**
 * A large answer that is often asked again unchanged (the walks and tracks of
 * Monitoreo, a sheet's lists): tagged with a hash of its body, so the browser
 * revalidates and an unchanged answer comes back as a 304 without the body.
 * When the answer was made (generatedAt, computedAt, ms) is not a change.
 */
function sendTagged(res, value) {
  const text = JSON.stringify(value);
  const { generatedAt, computedAt, ms, ...content } = value;
  const same = generatedAt || computedAt ? JSON.stringify(content) : text;
  const etag = `"${createHash('sha1').update(same).digest('base64url')}"`;
  const headers = { etag, 'cache-control': 'private, no-cache' };
  if (hasTag(res.req, etag)) {
    res.writeHead(304, headers);
    return res.end();
  }
  return send(res, 200, text, headers);
}
/** Whether the browser holds the copy `etag` names (a proxy that compressed it may have made the tag weak). */
const hasTag = (req, etag) => (req?.headers['if-none-match'] ?? '').split(/\s*,\s*/).some(t => t.replace(/^W\//, '') === etag);
/** An answer kept with its tag and its compressed copies (server/grid.mjs keptAnswer). */
async function sendKept(req, res, answer) {
  const headers = { etag: answer.etag, 'cache-control': 'private, no-cache' };
  if (hasTag(req, answer.etag)) {
    res.writeHead(304, headers);
    return res.end();
  }
  const encoding = answer.text.length <= 8192 ? null : ['br', 'gzip'].find(e => accepts(req, e));
  return send(res, 200, answer.text, headers, encoding ? { [encoding]: await compressedAnswer(answer, encoding) } : null);
}
/** A walk's or track's line is most of its size: the lists leave it out when asked (?summary=1). */
const withoutLine = ({ track, ...rest }) => rest;
/** The lines alone, for the walks a page draws: ?geometry=<id,id…> or ?geometry=all. */
function linesOf(store, table, wanted) {
  const ids = wanted === 'all' ? null : String(wanted).split(',').filter(Boolean).slice(0, 500);
  return store.db
    .prepare(`SELECT id, json_extract(data_json,'$.track') track FROM ${table}${ids ? ` WHERE id IN (${ids.map(() => '?').join(',')})` : ''}`)
    .all(...(ids ?? []))
    .map(r => ({ id: r.id, track: JSON.parse(r.track ?? '[]') }));
}
/**
 * A file of the Wings Gallery's photo readings (server/gallery-public.mjs): 404 until made; gzip when accepted;
 * a 304 for an unchanged one (ETag, Last-Modified); kept by caches five minutes.
 */
function sendGalleryFile(req, res, files, name) {
  const file = /^[\w.-]+\.json$/.test(name) ? files.get(name) : null;
  const headers = { 'content-type': 'application/json; charset=utf-8', 'x-content-type-options': 'nosniff', 'access-control-allow-origin': '*', vary: 'accept-encoding' };
  if (!file) {
    res.writeHead(404, { ...headers, 'cache-control': 'no-store' });
    return res.end(req.method === 'HEAD' ? undefined : JSON.stringify({ error: { code: 'NOT_FOUND', message: 'Not built yet' } }));
  }
  const tags = { etag: file.etag, 'last-modified': file.modified, 'cache-control': 'public, max-age=300' };
  const match = req.headers['if-none-match'];
  if (match ? match.split(/\s*,\s*/).includes(file.etag) : req.headers['if-modified-since'] && Date.parse(req.headers['if-modified-since']) >= Date.parse(file.modified)) {
    res.writeHead(304, { ...tags, vary: 'accept-encoding' });
    return res.end();
  }
  const zipped = file.gz && accepts(req, 'gzip');
  const body = zipped ? file.gz : file.body;
  res.writeHead(200, { ...headers, ...tags, ...(zipped ? { 'content-encoding': 'gzip' } : {}), 'content-length': body.length });
  return res.end(req.method === 'HEAD' ? undefined : body);
}
function decodePart(part) {
  try {
    return decodeURIComponent(part);
  } catch {
    throw fail('INVALID_PATH', 'Malformed URL');
  }
}

/**
 * Failed sign-ins are limited per account and per client address. Behind the
 * reverse proxy every request comes from 127.0.0.1, so the forwarded address
 * is used when the connection itself is local.
 */
class LoginLimiter {
  constructor({ limit = 8, windowMs = 15 * 60_000 } = {}) {
    this.limit = limit;
    this.windowMs = windowMs;
    this.failures = new Map();
  }
  keys(req, username) {
    return [`user:${String(username || '').toLowerCase()}`, `ip:${clientAddress(req)}`];
  }
  recent(key) {
    const cutoff = Date.now() - this.windowMs;
    const list = (this.failures.get(key) || []).filter(t => t > cutoff);
    if (list.length) this.failures.set(key, list);
    else this.failures.delete(key);
    return list;
  }
  /** An address gets more attempts than an account, since several people may share one. */
  accountBlocked(req, username) {
    return this.recent(this.keys(req, username)[0]).length >= this.limit;
  }
  addressBlocked(req) {
    return this.recent(this.keys(req, '')[1]).length >= this.limit * 3;
  }
  check(req, username) {
    if (this.accountBlocked(req, username) || this.addressBlocked(req))
      throw fail('RATE_LIMITED', 'Too many attempts; wait 15 minutes and try again', 429);
  }
  failed(req, username) {
    for (const key of this.keys(req, username)) this.failures.set(key, [...this.recent(key), Date.now()]);
  }
  succeeded(req, username) {
    this.failures.delete(this.keys(req, username)[0]);
  }
}
const mime = {
  '.html': 'text/html; charset=utf-8',
  '.js': 'text/javascript; charset=utf-8',
  '.mjs': 'text/javascript; charset=utf-8',
  '.css': 'text/css; charset=utf-8',
  '.svg': 'image/svg+xml',
  '.png': 'image/png',
  '.webp': 'image/webp',
  '.jpg': 'image/jpeg',
  '.ico': 'image/x-icon',
  '.json': 'application/json',
  '.webmanifest': 'application/manifest+json',
  // As a font, not a download: the proxy compresses it (Caddy's encode skips unknown types).
  '.ttf': 'font/ttf',
  '.woff2': 'font/woff2',
  // The Escáner tab's barcode reader: compiled as it downloads only with this type.
  '.wasm': 'application/wasm',
};

/** What makes or changes a sign-in, and the Lab cookie: Stable's alone. */
const LAB_STABLE_ONLY = /^\/api\/(auth\/(setup|login|reset(\/.*)?)|invitations\/.*|lab\/channel)$/;
const channelChanged = (status = 409) => fail('CHANNEL_CHANGED', 'Esta página es de la otra versión de la app (Stable o Lab). Recárgala antes de guardar.', status);
/** What a page of the other version may still read: who is signed in and which version answers (it starts from these). */
const EITHER_CHANNEL = /^\/api\/(auth\/session|bootstrap|lab\/.*)$/;
const LOOPBACK = /^(127\.\d{1,3}\.\d{1,3}\.\d{1,3}|localhost|::1|\[::1\])$/i;
/**
 * The lab's open login (ITHOMIINI_LAB_OPEN_LOGIN=1: any password logs in, POST /api/auth/login): only in a lab
 * copy, on a loopback address (Tailscale serve in front, Franz's network only), with a lab signal production never
 * has (LOCAL_MODE=1: offline, nothing reaches Google; or ITHOMIINI_LAB_URL with a workbook that is not the team's)
 * and never with NODE_ENV=production. Asked for anywhere else, it throws: the app does not start.
 * The lab signal is the production guard: the live server binds loopback too (behind Caddy) and sets no NODE_ENV;
 * the loopback check only stops a lab copy bound to a public address.
 */
export function labOpenLoginAllowed({ flag, host, localMode, labUrl, workbookId, nodeEnv }) {
  if (flag === undefined || flag === '' || flag === '0' || flag === false) return false;
  const why = [];
  if (flag !== '1' && flag !== true) why.push(`its value is ${JSON.stringify(flag)} (1 or 0)`);
  if (nodeEnv === 'production') why.push('NODE_ENV=production');
  if (!LOOPBACK.test(String(host ?? ''))) why.push(`APP_HOST ${host} is not a loopback address`);
  if (!(localMode || (labUrl && workbookId !== REAL_ID))) why.push("no lab signal (LOCAL_MODE=1, or ITHOMIINI_LAB_URL with a workbook other than the team's)");
  if (why.length) throw Object.assign(new Error(`ITHOMIINI_LAB_OPEN_LOGIN is for the lab only: ${why.join('; ')}`), { code: 'LAB_OPEN_LOGIN_REFUSED' });
  return true;
}

export function configFromEnv(env = process.env) {
  const workbook = workbookFromEnv(env);
  return {
    // The lab only: any password logs in (labOpenLoginAllowed throws anywhere else).
    labOpenLogin: labOpenLoginAllowed({
      flag: env.ITHOMIINI_LAB_OPEN_LOGIN,
      host: env.APP_HOST || '127.0.0.1',
      localMode: env.LOCAL_MODE === '1',
      labUrl: env.ITHOMIINI_LAB_URL,
      workbookId: workbook.id,
      nodeEnv: env.NODE_ENV,
    }),
    labUrl: env.ITHOMIINI_LAB_URL || undefined,
    host: env.APP_HOST || '127.0.0.1',
    // The Stable ↔ Lab switch (server/lab-channel.mjs): off unless its secret and its allowlist are set.
    lab: labConfigFromEnv(env),
    // This is the staged Lab copy (deploy/ithomiini-lab.service): only the allowlist's people, signed in by Stable.
    labChannelMode: env.LAB_CHANNEL_MODE === '1',
    labSnapshotAt: labSnapshotAt(env),
    // 0: a free port, written to APP_PORT_FILE when that is set (several copies at once).
    port: env.APP_PORT !== undefined && env.APP_PORT !== '' ? Number(env.APP_PORT) : 8794,
    basePath: normalizeBase(env.APP_BASE_PATH || '/ithomiini'),
    databasePath: env.DATABASE_PATH || join(here, '../.local/app.sqlite'),
    // The sheets' copy the assistant's `query` reads (server/replica.mjs); beside the database by default.
    sheetsCopyPath: env.SHEETS_COPY_PATH || undefined,
    // The team's WhatsApp groups for whatsapp_search (server/wa-search.mjs; copied here by tools/whatsapp/search-export.mjs):
    // wa-search/wa-search.sqlite beside the database by default.
    waSearchPath: env.WA_SEARCH_PATH ? resolve(env.WA_SEARCH_PATH) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'wa-search', 'wa-search.sqlite') : undefined,
    // LOCAL_MODE (the lab): a recorded listing of the photo folders on Drive, read by sync_photo_links (server/drive.mjs).
    driveListingFile: env.DRIVE_LISTING_FILE || undefined,
    // Explicit lab-only file sandbox, including when Sheets uses a disposable Google copy.
    driveSandbox: env.ITHOMIINI_LAB_DRIVE_SANDBOX === '1' && !!env.ITHOMIINI_LAB_URL && workbook.id !== REAL_ID,
    // The Google account that changes files on Drive when the assistant puts the photo folders in order
    // (organize_photos, server/drive.mjs driveWriterFor): the project's own, an editor of those folders.
    driveCredentialsFile: env.GOOGLE_DRIVE_CREDENTIALS_FILE || undefined,
    // The assistant's rack readings and deposit sheets (server/rack-tools.mjs): rack-reports beside the database by default.
    rackReportsDir: env.RACK_REPORTS_DIR || undefined,
    // The deposit sheets' copies on the project account's Drive (rack_report, server/rack-tools.mjs): the folder
    // «Depósitos LBI (racks)» by its ID, else found or made in RACK_DRIVE_PARENT, else in the account's My Drive.
    rackDriveFolder: env.RACK_DRIVE_FOLDER || undefined,
    rackDriveParent: env.RACK_DRIVE_PARENT || undefined,
    // The password of the Cloudflare Workers that start the two public sites' updates (update_websites, server/site-updates.mjs).
    siteUpdatePasswordFile: env.SITE_UPDATE_PASSWORD_FILE || undefined,
    // Where the Rename Photos app's build is (the «Fotos» tab's frame); rename-app/ beside the server by default.
    renameAppRoot: env.RENAME_APP_ROOT ? resolve(env.RENAME_APP_ROOT) : undefined,
    // The Rename Photos app's reader for photos on Drive (server/drive-photos.mjs): photo-reader/ beside the server by default.
    photoReaderDir: env.PHOTO_READER_DIR ? resolve(env.PHOTO_READER_DIR) : resolve(here, '..', 'photo-reader'),
    // Where the batches' small pictures are kept (at most 1 GB): beside the database by default.
    drivePhotosCache: env.DRIVE_PHOTOS_CACHE ? resolve(env.DRIVE_PHOTOS_CACHE) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'drive-photos') : undefined,
    // The AI Identifier's files (identify_species, server/identifier.mjs; tools/identifier/setup.sh): beside the database by default.
    identifierDir: env.IDENTIFIER_DIR ? resolve(env.IDENTIFIER_DIR) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'identifier') : undefined,
    // Identificar's photo packs (scripts/photo-packs.py) when they are kept outside the build (too large for Git):
    // served at /identificar/packs/. Unset: those beside the page (frontend/public/identificar/packs/).
    packsDir: env.PACKS_DIR ? resolve(env.PACKS_DIR) : undefined,
    // Field and specimen photos of species from Ecuador's butterfly sites (reference_photos, server/reference-photos.mjs;
    // made and copied there by scripts/reference-photos.mjs): beside the database by default.
    referencePhotosDir: env.REFERENCE_PHOTOS_DIR ? resolve(env.REFERENCE_PHOTOS_DIR) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'reference-photos') : undefined,
    // The background photo readings (server/readings.mjs): on where the photo reader and the identifier are
    // installed, except in LOCAL_MODE (the lab: READINGS=1 turns them on); READINGS=0 turns them off. READINGS_THREADS (2).
    readings: env.READINGS === '0' ? false : env.READINGS === '1' ? true : 'auto',
    readingsThreads: env.READINGS_THREADS ? Number(env.READINGS_THREADS) : undefined,
    // The daily look at the followed Wikiloc profiles (server/monitoring.mjs dailySync): on, except in LOCAL_MODE (the lab:
    // WIKILOC_DAILY_CHECK=1 turns it on); WIKILOC_DAILY_CHECK=0 turns it off.
    wikilocDaily: env.WIKILOC_DAILY_CHECK === '0' ? false : env.WIKILOC_DAILY_CHECK === '1' ? true : 'auto',
    // The Wings Gallery's files made from the photo readings (server/gallery-public.mjs): beside the database by default.
    publicGalleryDir: env.PUBLIC_GALLERY_DIR ? resolve(env.PUBLIC_GALLERY_DIR) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'gallery-public') : undefined,
    // Identificar's «En línea (servidor)» for visitors without a sign-in (server/visitor-identify.mjs): off unless
    // ANON_SERVER_IDENTIFY=1. One photo at a time through the app's one identifier, at most ANON_IDENTIFY_QUEUE
    // visitors' photos in at once (20, waiting or being read), ANON_IDENTIFY_PER_10MIN photos the queue took per
    // address in 10 minutes (60: a class behind one campus address; the queue's cap and the one worker bound the load,
    // not this).
    anonServerIdentify: env.ANON_SERVER_IDENTIFY === '1',
    // Public HF Space-compatible AI Identifier API for Shiny_Ikiam_Wings_Gallery (/api/public/ai-id/*;
    // server/public-ai-id.mjs): on by default wherever the identifier is installed (PUBLIC_AIID=0 disables it).
    publicAiId: env.PUBLIC_AIID !== '0',
    ...(() => {
      const pos = v => { const n = Number(v); return v !== undefined && v !== '' && Number.isFinite(n) && n > 0 ? n : null; };
      const posInt = v => { const n = pos(v); return n !== null && Number.isInteger(n) ? n : null; };
      const q = posInt(env.ANON_IDENTIFY_QUEUE), p = posInt(env.ANON_IDENTIFY_PER_10MIN), t = pos(env.ANON_IDENTIFY_TIMEOUT_S);
      const pq = posInt(env.PUBLIC_AIID_MAX_WAITING), pp = posInt(env.PUBLIC_AIID_PER_MIN), pt = pos(env.PUBLIC_AIID_TIMEOUT_S), pb = posInt(env.PUBLIC_AIID_MAX_BYTES);
      const extraOrigins = String(env.PUBLIC_AIID_CORS_ORIGINS || '')
        .split(',')
        .map(s => s.trim())
        .filter(Boolean);
      const nice = env.IDENTIFIER_NICE !== undefined && env.IDENTIFIER_NICE !== '' && Number.isInteger(Number(env.IDENTIFIER_NICE)) ? Number(env.IDENTIFIER_NICE) : 10;
      const threads = posInt(env.IDENTIFIER_THREADS), idle = pos(env.IDENTIFIER_IDLE_MINUTES);
      return {
        anonIdentify: { ...(q ? { maxWaiting: q } : {}), ...(p ? { perWindow: p } : {}), ...(t ? { timeoutMs: t * 1000 } : {}) },
        publicAiIdOptions: {
          ...(extraOrigins.length ? { allowedOrigins: [...DEFAULT_ALLOWED_ORIGINS, ...extraOrigins] } : {}),
          ...(pq ? { maxWaiting: pq } : {}),
          ...(pp ? { perMinute: pp } : {}),
          ...(pt ? { timeoutMs: pt * 1000 } : {}),
          ...(pb ? { maxFileBytes: pb } : {}),
        },
        identifierOptions: {
          // The one identifier process (the team's and visitors' photos: shared, so the server never reads two at once):
          // 3 cores (IDENTIFIER_THREADS) at nice 10 (IDENTIFIER_NICE). Measured on claudeclaw, 17 Nov 2026
          // (.work/anon-identify-20261117 measure report): 1.26 s a photo at 3 threads, the app's pages no slower at nice
          // 10, which lets the app and the other services come first when they need a core (it was nice 5).
          nice,
          ...(threads ? { threads } : {}),
          ...(idle ? { idleMinutes: idle } : {}),
          // Another image encoder under IDENTIFIER_DIR (e.g. onnx/bioclip25h_visual.onnx, fp32).
          ...(env.IDENTIFIER_ENCODER ? { encoder: env.IDENTIFIER_ENCODER } : {}),
        },
      };
    })(),
    // Whole photos kept for the assistant to look closer (GB; 0: none), the least used dropped first.
    drivePhotosOriginalsGb: env.DRIVE_PHOTOS_ORIGINALS_GB !== undefined ? Number(env.DRIVE_PHOTOS_ORIGINALS_GB) : undefined,
    // A folder of photos on this computer shown as a Drive folder (the lab: LocalDrive, server/drive.mjs).
    driveLocalPhotos: env.DRIVE_LOCAL_PHOTOS ? { dir: resolve(env.DRIVE_LOCAL_PHOTOS), under: env.DRIVE_LOCAL_PHOTOS_UNDER || 'Photos wings of collected butterflies' } : undefined,
    // The team's sheet where another account does its part of a plan (server/transfer-sheet.mjs); the team's own by default.
    transferSheetId: env.TRANSFER_SHEET_ID || undefined,
    // LOCAL_MODE: the address that account has in the recorded listing (it owns that owner's files).
    driveAccount: env.DRIVE_ACCOUNT || undefined,
    // The AI's tool calls and the proposals' views in worker threads (server/assistant-host.mjs): 'auto', or '0' to run them in the app's thread.
    assistantWorker: env.ASSISTANT_WORKER || 'auto',
    // How many workers answer the assistant's tool calls (server/worker-slot.mjs POOL_SIZE by default).
    assistantToolWorkers: env.ASSISTANT_TOOL_WORKERS || undefined,
    // How many workers answer the Buscador's searches at once (server/search-host.mjs SEARCH_WORKERS by default).
    searchWorkers: env.SEARCH_WORKERS || undefined,
    // Minutes a worker thread (the assistant's tools and views, the checks) waits for work before it stops and
    // gives its memory back (server/worker-slot.mjs IDLE_MS by default; 0: never).
    workerIdleMs: env.WORKER_IDLE_MINUTES !== undefined && env.WORKER_IDLE_MINUTES !== '' ? Number(env.WORKER_IDLE_MINUTES) * 60_000 : undefined,
    googleCredentialsFile: env.GOOGLE_CREDENTIALS_FILE,
    researchDir: env.ITHOMIINI_RESEARCH_DIR,
    setupToken: env.SETUP_TOKEN,
    localMode: env.LOCAL_MODE === '1',
    // Emergidos and Clutches keep their changes in the app until «Guardar en Google Sheets» (server/staged.mjs),
    // as do a census's disappearances; STAGED_SAVING=0 saves those tabs and the census straight to the sheet.
    stagedSaving: env.STAGED_SAVING !== '0',
    seedFile: env.SEED_FILE,
    // LOCAL_MODE with SEED_FILE: the snapshot's rows in a SQLite file beside DATABASE_PATH ("file"), or in memory ("memory").
    // "readonly" (or READ_ONLY_SNAPSHOT=1): the file as it is, shared by several copies (server/file-sheets.mjs readOnly).
    localSheets: env.LOCAL_SHEETS || 'file',
    readOnlySnapshot: env.READ_ONLY_SNAPSHOT === '1',
    secureCookies: env.SECURE_COOKIES !== '0',
    // The Google Sheets workbook (WORKBOOK_ID, the team's workbook by default).
    spreadsheetId: workbook.id,
    syncIntervalMs: Number(env.SYNC_INTERVAL_MS || 300000),
    // How often a workbook that does not answer is asked again (server/workbook-health.mjs).
    health: env.GOOGLE_PROBE_SECONDS ? { probeMs: Number(env.GOOGLE_PROBE_SECONDS) * 1000 } : undefined,
    // LOCAL_MODE (the lab): start with the sheets answering as a recalculating workbook, "mode:minutes" (tools/lab/README.md).
    localBusy: env.LOCAL_BUSY || null,
    sheetHookSecret: env.SHEET_HOOK_SECRET,
    // The WhatsApp relay (server/whatsapp.mjs), on when its webhook secret is set (a file, mode 600).
    // WA_SENDER=wacli would send answers with wacli; 'outbox' (the default) only writes them down.
    whatsapp: env.WA_WEBHOOK_SECRET_FILE
      ? {
          secretFile: env.WA_WEBHOOK_SECRET_FILE,
          serviceUser: env.WA_SERVICE_USER || 'whatsapp',
          botJids: (env.WA_BOT_JIDS || '').split(',').map(s => s.trim()).filter(Boolean),
          botName: env.WA_BOT_NAME || '\\b(ithobot|asistente|assistant)\\b',
          sender: env.WA_SENDER === 'wacli' ? 'wacli' : 'outbox',
          wacliBin: env.WA_WACLI_BIN || 'wacli',
          wacliAccount: env.WA_WACLI_ACCOUNT || null,
          // The lab: the simulator may set the list up (POST /api/wa/setup).
          lab: env.WA_LAB === '1',
          debounceMs: env.WA_DEBOUNCE_MS ? Number(env.WA_DEBOUNCE_MS) : undefined,
          // Lab runs of the simulator only: a shorter wait for unanswered questions, no quiet hours, more answers an hour.
          questionWaitMs: env.WA_LAB === '1' && env.WA_QUESTION_WAIT_MS ? Number(env.WA_QUESTION_WAIT_MS) : undefined,
          quietHours: env.WA_LAB === '1' && env.WA_QUIET_HOURS === '0' ? false : undefined,
          sendsHour: env.WA_LAB === '1' && env.WA_SENDS_HOUR ? Number(env.WA_SENDS_HOUR) : undefined,
          // The shared chat's model and effort (Opus or Sonnet 5.5; low, medium or high).
          chatModel: env.WA_MODEL || 'claude-opus-5-5',
          chatEffort: env.WA_EFFORT || 'medium',
          // The Haiku gate for helpful groups' lines no rule woke (server/whatsapp-gate.mjs): WA_GATE=haiku or rules.
          gate: env.WA_GATE === 'rules' ? 'rules' : env.WA_GATE === 'haiku' ? 'haiku' : WA_GATE_DEFAULT,
          claudeBin: env.WA_CLAUDE_BIN || 'claude',
          // /usage: the Claude account the server runs on (its ~/.claude login); WA_USAGE=0 turns it off.
          usage: env.WA_USAGE !== '0',
          // Incoming photos, kept for the chat and identify_species: beside the database by default.
          mediaDir: env.WA_MEDIA_DIR ? resolve(env.WA_MEDIA_DIR) : env.DATABASE_PATH ? join(dirname(resolve(env.DATABASE_PATH)), 'wa-media') : undefined,
        }
      : null,
    // The app's address for links the assistant gives (e.g. to a save in the Historial).
    publicUrl: (env.APP_PUBLIC_URL || env.APP_ORIGIN || '').replace(/\/+$/, ''),
    // Specimen photos fetched from Drive for the Revisión tab (server/photos.mjs).
    photoCacheDir: env.PHOTO_CACHE_DIR,
    photoCacheMb: Number(env.PHOTO_CACHE_MB || 1024),
    // iNaturalist photos in the Monitoreo report (server/species-photos.mjs); SPECIES_PHOTOS=0 turns them off.
    speciesPhotos: env.SPECIES_PHOTOS !== '0',
    // Photos of clutches taken in the app (server/clutch-photos.mjs): clutch-photos next to the database by default.
    clutchPhotoDir: env.CLUTCH_PHOTO_DIR,
    // Photos sent from Identificar to train the AI (server/contributions.mjs): contributions next to the database by default;
    // the store's cap and the free space below which it takes no more, in GB.
    contributionsDir: env.CONTRIB_DIR,
    contributionsMaxGb: env.CONTRIB_MAX_GB ? Number(env.CONTRIB_MAX_GB) : undefined,
    contributionsMinFreeGb: env.CONTRIB_MIN_FREE_GB ? Number(env.CONTRIB_MIN_FREE_GB) : undefined,
    // The address the consent gives for deletions and questions (set in service.env on the server, never in the repo).
    contributionsContact: env.CONTRIB_CONTACT_EMAIL,
    // T3 Code (stock install on its own host), shown inside the Asistente tab.
    t3: env.ITHOMIINI_T3_URL
      ? {
          url: env.ITHOMIINI_T3_URL.replace(/\/+$/, ''),
          local: env.ITHOMIINI_T3_LOCAL || 'http://127.0.0.1:3773',
          tokenFile: env.ITHOMIINI_T3_ADMIN_TOKEN_FILE,
          home: env.ITHOMIINI_T3_HOME || '/home/ubuntu/.t3',
          // The lab: all of T3 through this app on 127.0.0.1:<port>, its pages with the bridge (server/t3bridge.mjs).
          proxyPort: Number(env.ITHOMIINI_T3_PROXY_PORT) || null,
          // How a person's own T3 project is made the first time they open the Asistente tab
          // (server/t3projects.mjs): 'systemd' on the live server, 'direct' in the lab, 'off'.
          provision: env.ITHOMIINI_T3_PROVISION || 'systemd',
          // How «Actualizar T3» runs scripts/t3-update.mjs: the unit ithomiini-t3-update@<version> on the
          // server; in the lab a command, given the version (tools/lab/t3.sh --update).
          updateCommand: env.ITHOMIINI_T3_UPDATE_COMMAND || null,
          // The T3 provider instance (Claude account) of the chats the app makes (server/t3projects.mjs):
          // claude-ithomiini on the live server since 4 Nov 2026, T3's stock claudeAgent elsewhere.
          claudeInstance: env.ITHOMIINI_T3_CLAUDE_INSTANCE || 'claudeAgent',
        }
      : null,
    // Changes to the instructions applied in #/instrucciones (server/doc-review.mjs): committed in this worktree
    // of the source (DOC_SYNC_WORKTREE; none: no commits), pushed only with DOC_SYNC_PUSH=1 (the live server: to
    // main; a LOCAL_MODE lab only to a repository on this disk, server/doc-review.mjs isLocalRemote); the workspaces
    // refreshed after each one (DOC_REFRESH: direct, systemd or off; as ITHOMIINI_T3_PROVISION by default).
    docSync: {
      worktree: env.DOC_SYNC_WORKTREE || null,
      push: env.DOC_SYNC_PUSH === '1',
      remote: env.DOC_SYNC_REMOTE || 'origin',
      branch: env.DOC_SYNC_BRANCH || 'main',
      refresh: env.DOC_REFRESH || null,
    },
    // The people's T3 workspaces (scripts/t3-provision.mjs), where match_notebook reads a reader's linesFile;
    // beside the database by default (<shared>/t3-workspaces on the server).
    t3Workspaces: env.ITHOMIINI_T3_WORKSPACES || undefined,
    aiApiKey: env.AI_API_KEY || env.OPENAI_API_KEY,
    aiModel: env.AI_MODEL || env.OPENAI_MODEL,
    aiBaseUrl: env.AI_BASE_URL,
    geminiApiKey: env.GEMINI_API_KEY,
    knowledgeRoots: env.KNOWLEDGE_DIR ? [env.KNOWLEDGE_DIR] : [],
    // The weekly meeting's document proposals (server/meeting-doc.mjs).
    meetingDocs: meetingDocsConfig(env),
    ai: {
      baseUrl: env.ITHOMIINI_AI_BASE_URL || env.AI_BASE_URL,
      model: env.ITHOMIINI_AI_MODEL || env.AI_MODEL,
      apiKeyFile: env.ITHOMIINI_AI_API_KEY_FILE,
      apiKey: env.ITHOMIINI_AI_API_KEY || env.AI_API_KEY,
      transcriptionModel: env.ITHOMIINI_AI_TRANSCRIPTION_MODEL,
      transcriptionMode: env.ITHOMIINI_AI_TRANSCRIPTION_MODE,
      visionModel: env.ITHOMIINI_AI_VISION_MODEL,
    },
  };
}
function normalizeBase(value) {
  const raw = '/' + String(value).replace(/^\/+|\/+$/g, '');
  return raw === '/' ? '/' : raw;
}
function routePath(url, base) {
  const path = new URL(url, 'http://localhost').pathname;
  return base !== '/' && path.startsWith(base + '/') ? path.slice(base.length) : path === base ? '/' : path;
}
async function bodyOf(req) {
  const pieces = [];
  let size = 0;
  for await (const chunk of req) {
    size += chunk.length;
    if (size > 15 * 1024 * 1024) throw fail('BODY_TOO_LARGE', 'Request body is too large', 413);
    pieces.push(chunk);
  }
  if (!size) return {};
  try {
    return JSON.parse(Buffer.concat(pieces).toString('utf8'));
  } catch {
    throw fail('INVALID_JSON', 'Request body must be valid JSON');
  }
}
/** A request's bytes as they came (a photo's chunk), up to `limit`. */
async function bytesOf(req, limit) {
  const pieces = [];
  let size = 0;
  for await (const chunk of req) {
    size += chunk.length;
    if (size > limit) throw fail('BODY_TOO_LARGE', 'Request body is too large', 413);
    pieces.push(chunk);
  }
  return Buffer.concat(pieces);
}
function parseFilters(text) {
  if (!text) return {};
  try {
    const filters = JSON.parse(text);
    if (filters && typeof filters === 'object' && !Array.isArray(filters)) return filters;
  } catch {
    /* fall through */
  }
  throw fail('INVALID_FILTER', 'filters must be a JSON object');
}
function requireId(body) {
  if (typeof body.requestId !== 'string' || body.requestId.length < 8)
    throw fail('REQUEST_ID_REQUIRED', 'A unique requestId is required');
}
function checkOrigin(req) {
  if (req.headers['sec-fetch-site'] === 'cross-site')
    throw fail('ORIGIN_FORBIDDEN', 'Cross-site requests are not allowed', 403);
  if (!req.headers.origin) return;
  let origin;
  try {
    origin = new URL(req.headers.origin);
  } catch {
    throw fail('ORIGIN_FORBIDDEN', 'Invalid Origin header', 403);
  }
  const host = String(req.headers['x-forwarded-host'] || req.headers.host || '')
    .split(',')[0]
    .trim();
  if (origin.host !== host) throw fail('ORIGIN_FORBIDDEN', 'Cross-origin requests are not allowed', 403);
}
function requireEditor(user) {
  if (!['editor', 'reviewer', 'admin'].includes(user.role)) throw fail('FORBIDDEN', 'Editor role required', 403);
}
function requireReviewer(user) {
  if (!['reviewer', 'admin'].includes(user.role)) throw fail('FORBIDDEN', 'Reviewer role required', 403);
}
function cleanTask(body, old = {}) {
  const title = body.title === undefined ? old.title : String(body.title).trim();
  if (!title || title.length > 200) throw fail('INVALID_TASK', 'Task title is required');
  const status = body.status ?? old.status ?? 'open';
  if (!['open', 'in_progress', 'blocked', 'done', 'cancelled'].includes(status))
    throw fail('INVALID_TASK', 'Invalid task status');
  return {
    title,
    description: body.description === undefined ? (old.description ?? null) : String(body.description).slice(0, 5000),
    dueDate: body.dueDate === undefined ? (old.dueDate ?? null) : body.dueDate,
    assignee: body.assignee === undefined ? (old.assignee ?? null) : body.assignee,
    status,
    recordId: body.recordId === undefined ? (old.recordId ?? null) : body.recordId,
  };
}
function csvRows(text) {
  const rows = [];
  let row = [],
    cell = '',
    quoted = false;
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (quoted) {
      if (c === '"' && text[i + 1] === '"') {
        cell += '"';
        i++;
      } else if (c === '"') quoted = false;
      else cell += c;
    } else if (c === '"') quoted = true;
    else if (c === ',') {
      row.push(cell);
      cell = '';
    } else if (c === '\n') {
      row.push(cell.replace(/\r$/, ''));
      rows.push(row);
      row = [];
      cell = '';
    } else cell += c;
  }
  if (quoted) throw fail('INVALID_CSV', 'CSV has an unclosed quote');
  if (cell || row.length) {
    row.push(cell.replace(/\r$/, ''));
    rows.push(row);
  }
  return rows;
}
function csvEscape(value) {
  if (typeof value === 'number' || typeof value === 'boolean') return String(value);
  const raw = value == null ? '' : String(value);
  const text = /^[=+\-@\t]/.test(raw) ? `'${raw}` : raw;
  return /[",\r\n]/.test(text) ? `"${text.replaceAll('"', '""')}"` : text;
}

/** The WhatsApp relay with its glue to T3 and the database's CAMs, or null when it is off. */
function createWhatsApp(store, config, assistant) {
  const wa = config.whatsapp;
  if (!wa?.secretFile) return null;
  let secret;
  try {
    secret = readFileSync(wa.secretFile, 'utf8').trim();
  } catch (e) {
    console.error('WhatsApp relay off: its secret file cannot be read:', e.code);
    return null;
  }
  if (secret.length < 16) {
    console.error('WhatsApp relay off: its secret is too short');
    return null;
  }
  const db = store.db;
  ensureServiceUser(db, wa.serviceUser);
  const cam = db.prepare("SELECT values_json FROM records WHERE sheet = 'Collection_data' AND missing = 0 AND label = ? LIMIT 1");
  let genera = null;
  let relay = null;
  let model;
  try {
    model = chatModel({ model: wa.chatModel, effort: wa.chatEffort });
  } catch (e) {
    console.error('WhatsApp relay off:', e.message);
    return null;
  }
  const glue = t3Glue({
    model,
    t3: config.t3,
    chats: assistant?.t3 ?? null,
    provision: provisioner(config.t3?.provision),
    serviceUser: wa.serviceUser,
    getThread: () => relay.thread(),
    setThread: id => relay.setThread(id),
    tell: tellChat,
  });
  const beside = name => join(dirname(resolve(db.location?.() || config.databasePath || 'wa.sqlite')), name);
  relay = createWhatsAppRelay({
    db,
    secret,
    serviceUser: wa.serviceUser,
    botJids: wa.botJids,
    botName: new RegExp(wa.botName, 'i'),
    sender: wa.sender,
    send: wa.sender === 'wacli' ? wacliSender({ bin: wa.wacliBin, account: wa.wacliAccount }) : null,
    wake: glue.wake,
    busy: glue.busy,
    outboxFile: beside('wa-outbox.jsonl'),
    logFile: beside('wa-relay.log.jsonl'),
    mediaDir: wa.mediaDir ?? beside('wa-media'),
    gate: wa.gate === 'haiku' ? haikuGate({ bin: wa.claudeBin }) : null,
    usage: wa.usage ? claudeUsage() : null,
    chatModel: `${model.model.replace(/^claude-(\w)/, (_, c) => c.toUpperCase()).replace(/-(\d+)-(\d+)$/, ' $1.$2')} (${wa.chatEffort})`,
    lab: wa.lab,
    options: Object.fromEntries(
      Object.entries({ debounceMs: wa.debounceMs, questionWaitMs: wa.questionWaitMs, quietHours: wa.quietHours, sendsHour: wa.sendsHour }).filter(([, v]) => v !== undefined),
    ),
    lookupCam: id => {
      const row = cam.get(id);
      if (!row) return null;
      const v = JSON.parse(row.values_json);
      return { genus: v.Genus ?? null, species: v.SPECIES ?? null, sex: v.Sex ?? null };
    },
    genera: () =>
      (genera ??= new Set(
        db
          .prepare("SELECT DISTINCT json_extract(values_json, '$.Genus') g FROM records WHERE sheet = 'Collection_data' AND missing = 0")
          .all()
          .map(r => r.g)
          .filter(g => typeof g === 'string' && /^[A-Z][a-z]{3,}$/.test(g)),
      )),
  });
  // The relay's turns: the queue is looked at every 5 s (a read of T3's database, no model).
  relay.start();
  return { relay, secret, lab: wa.lab, spreadsheetId: config.spreadsheetId };
}

/** /api/wa/…: inbound (wacli), and for the lab's simulator the info, a message's state and the list's setup. */
async function whatsappRoute(req, res, whatsapp, path, url, method) {
  if (!whatsapp) throw fail('NOT_FOUND', 'Not found', 404);
  const { relay, secret } = whatsapp;
  if (method === 'POST' && path === '/api/wa/inbound') {
    const raw = await bytesOf(req, 1024 * 1024);
    const out = relay.receive(req.headers, raw);
    return json(res, out.status, out.body);
  }
  // The rest: signed like the webhook, over the request's method, path and body.
  const raw = method === 'POST' ? await bytesOf(req, 1024 * 1024) : Buffer.alloc(0);
  const signed = Buffer.concat([Buffer.from(`${method} ${url.pathname}${url.search}\n`), raw]);
  if (!verifySignature(secret, signed, req.headers['x-wacli-signature'])) throw fail('WA_FORBIDDEN', 'Invalid signature', 403);
  if (method === 'GET' && path === '/api/wa/info')
    return json(res, 200, { lab: whatsapp.lab, realWorkbook: whatsapp.spreadsheetId === REAL_ID, status: relay.status() });
  if (method === 'GET' && path.startsWith('/api/wa/messages/')) {
    const found = relay.message(decodeURIComponent(path.slice('/api/wa/messages/'.length)));
    return found ? json(res, 200, found) : json(res, 404, { error: 'No such message' });
  }
  if (method === 'POST' && path === '/api/wa/setup') {
    if (!whatsapp.lab || whatsapp.spreadsheetId === REAL_ID) throw fail('WA_LAB_ONLY', 'Setup from the simulator is for the lab only', 403);
    const body = raw.length ? JSON.parse(raw.toString('utf8')) : {};
    for (const p of body.people ?? []) relay.setPerson(p);
    for (const g of body.groups ?? []) relay.setGroup(g);
    if (body.resetThread) relay.setThread(null);
    return json(res, 200, { people: relay.people().length, groups: relay.groups().length, thread: relay.thread() });
  }
  throw fail('NOT_FOUND', 'Not found', 404);
}

/** The doc review with its git worktree, the workspaces' refresh and the context-size ratchet. */
async function makeDocReview(store, config, options) {
  const root = options.instructions?.root ?? REPO_ROOT;
  const ds = { ...(config.docSync ?? {}), ...(options.docSync ?? {}) };
  const mode = ds.refresh ?? (config.t3?.provision === 'direct' ? 'direct' : config.t3?.provision === 'systemd' ? 'systemd' : 'off');
  const script = join(here, '..', 'scripts', 't3-provision.mjs');
  const run = (bin, args) =>
    new Promise((ok, no) => execFile(bin, args, { timeout: 300_000 }, (e, _out, err) => (e ? no(new Error(String(err || e.message).trim().slice(-300))) : ok())));
  const refresh =
    options.docRefresh ??
    (mode === 'direct' ? () => run(process.execPath, [script, '--refresh-all'])
      : mode === 'systemd' ? () => run('systemctl', ['--user', 'start', '--', 'ithomiini-t3-provision@--refresh-all.service'])
      : null);
  // The ratchet's modules once (the brief and the tool list), then measured in this thread on each change.
  let modules = null;
  try {
    if (options.docMeasure === undefined && existsSync(join(root, 'server', 'assistant.mjs'))) modules = await measureModules(root);
  } catch (e) {
    console.error('Context budget for doc changes off:', e.message);
  }
  let chatsOf = () => null;
  const review = createDocReview({
    db: store.db,
    root,
    git: options.docGit ?? createGitSync({ worktree: ds.worktree, push: ds.push, remote: ds.remote, branch: ds.branch, localOnly: !!config.localMode }),
    refresh,
    measure: options.docMeasure ?? (modules ? read => measureWith(modules, root, read) : null),
    budget: () => readBudget(join(root, 'assistant', 'context-budget.json')).parts,
    chats: { session: id => chatsOf()?.session?.(id) ?? null },
  });
  return { ...review, useChats: f => (chatsOf = f) };
}

/** /api/doc-review…: the page's state, threads, comments, changes, and «Pedir a Claude». */
async function docReviewRoute({ docReview: d, method, path, body, user, config, t3Projects, chats }) {
  const parts = path.split('/').slice(3); // after /api/doc-review
  const [kind, id, action] = parts;
  if (method === 'GET' && !kind) return d.state(user);
  if (method === 'POST' && kind === 'threads' && !id) return { thread: d.createThread(user, body) };
  if (method === 'POST' && kind === 'threads' && action === 'comments') return { thread: d.reply(user, id, body?.body) };
  if (method === 'POST' && kind === 'threads' && action === 'resolve') return { thread: d.resolve(user, id) };
  if (method === 'POST' && kind === 'threads' && action === 'reopen') return { thread: d.reopen(user, id) };
  if (method === 'PATCH' && kind === 'comments' && id) return d.editComment(user, id, body?.body);
  if (method === 'DELETE' && kind === 'comments' && id) return d.deleteComment(user, id);
  if (method === 'POST' && kind === 'changes' && action === 'comments') return { change: d.commentChange(user, id, body?.body) };
  if (method === 'POST' && kind === 'changes' && action === 'apply') return d.apply(user, id, { anyway: body?.anyway === true, version: body?.version ?? null });
  if (method === 'POST' && kind === 'changes' && action === 'discard') return d.discard(user, id);
  if (method === 'POST' && kind === 'changes' && action === 'undo') return d.undo(user, id);
  if (method === 'POST' && kind === 'changes' && action === 'repropose') return d.repropose(user, id);
  if (method === 'POST' && kind === 'revisions' && action === 'retry') return d.retryGit(user, id);
  if (method === 'POST' && kind === 'asks' && action === 'seen') return d.seenAsk(user, id);
  // «Pedir versión nueva» (a comment on a change) and «Pedir a Claude que la rehaga» (a stale one): to the change's chat.
  if (method === 'POST' && kind === 'changes' && action === 'revise') {
    if (!d.isAdmin(user)) throw fail('FORBIDDEN', 'Only administrators', 403);
    const c = d.change(id);
    if (!c) throw fail('NOT_FOUND', 'No such change', 404);
    // An outside proposer's change: the request waits for it (doc_threads), no T3 chat is started.
    if (c.source === 'external') return { chat: null, sent: false, waiting: true, change: d.requestRevision(user, c.id, { body: body?.body }) };
    if (String(body?.body ?? '').trim()) d.commentChange(user, c.id, body.body);
    const text = REVISE_TEXT(c, body?.why === 'stale' ? 'stale' : 'comment');
    const chat = c.chat_id ?? d.lastAskChat();
    const told = chat ? await tellChat({ t3: config.t3, chats, threadId: chat, username: user.username, text }) : { sent: false, reason: 'no_chat' };
    if (told.sent) {
      d.recordAsk(user, chat, 'revise', { changes: [c.series_id] });
      return { chat, sent: true, change: d.view(c.id, user) };
    }
    const started = await startDocChat({ config, t3Projects, user, text: `${text} Respuestas cortas.` });
    if (started) d.recordAsk(user, started, 'revise', { changes: [c.series_id] });
    return { chat: started, sent: !!started, prompt: started ? null : text, change: d.view(c.id, user) };
  }
  if (method === 'POST' && kind === 'ask') {
    if (!d.isAdmin(user)) throw fail('FORBIDDEN', 'Only administrators', 403);
    const open = d.openThreads();
    if (!open.length) throw fail('NOTHING_OPEN', 'No open comments', 409);
    const now = d.askState(user);
    if (now.state === 'running') return { chat: now.chat, running: true };
    const text = ASK_TEXT(open.length, config.publicUrl);
    const chat = await startDocChat({ config, t3Projects, user, text });
    if (chat) d.recordAsk(user, chat, 'ask', { threads: open });
    return { chat, prompt: chat ? null : text };
  }
  throw fail('NOT_FOUND', 'Not found', 404);
}
/** A chat in the person's own T3 project, titled for the instructions' comments; null without T3. */
async function startDocChat({ config, t3Projects, user, text }) {
  const start = chatStarter(config.t3 ?? {});
  const own = config.t3 && start ? await t3Projects.ensure(user) : null;
  if (!own?.project) return null;
  try {
    return await start(own.project, { title: 'Comentarios de las instrucciones', text });
  } catch (e) {
    console.error(`Doc review chat for ${user.username}:`, e.message);
    return null;
  }
}

export async function createApp(config = {}, options = {}) {
  const given = config;
  config = { ...configFromEnv({}), ...config };
  config.basePath = normalizeBase(config.basePath || '/ithomiini');
  config.spreadsheetId = checkWorkbookId(config.spreadsheetId || REAL_ID);
  // Checked again on the config as given (a caller may pass labOpenLogin itself).
  config.labOpenLogin = labOpenLoginAllowed({
    flag: config.labOpenLogin,
    host: config.host,
    localMode: config.localMode,
    labUrl: config.labUrl,
    workbookId: config.spreadsheetId,
    nodeEnv: process.env.NODE_ENV,
  });
  if (config.labOpenLogin)
    console.warn(`LAB OPEN LOGIN on (ITHOMIINI_LAB_OPEN_LOGIN=1): any password logs in on ${config.host}:${config.port}; a blank or unknown username is the lab's admin`);
  // The staged Lab copy never opens the team's workbook, never listens beyond this machine and never takes "any password".
  if (config.labChannelMode) {
    const why = [];
    if (!config.localMode) why.push('it needs LOCAL_MODE=1 (its own copy of the data)');
    if (config.labOpenLogin) why.push('ITHOMIINI_LAB_OPEN_LOGIN must be 0');
    if (!LOOPBACK.test(String(config.host ?? ''))) why.push(`APP_HOST ${config.host} is not a loopback address`);
    if (!config.lab.secret) why.push('LAB_SWITCH_SECRET is missing, shorter than 32 characters or still the example');
    if (!config.lab.users.length && !config.lab.userIds.length) why.push('LAB_ALLOWED_USERS and LAB_ALLOWED_USER_IDS are empty');
    if (!config.lab.stableUrl) why.push('LAB_STABLE_URL is missing (Stable, asked about every request)');
    if (why.length) throw Object.assign(new Error(`LAB_CHANNEL_MODE refused: ${why.join('; ')}`), { code: 'LAB_CHANNEL_REFUSED' });
  }
  let seed = options.seed;
  let sheets = options.sheets;
  if (!seed && !sheets && !options.store && config.localMode && config.seedFile) {
    // The lab: the snapshot's rows in a SQLite file of their own (server/file-sheets.mjs) rather than some 700 MB
    // of memory; LOCAL_SHEETS=memory keeps them in memory, as before.
    if (config.localSheets !== 'memory')
      sheets = await openFileSheets({
        seedFile: config.seedFile,
        databasePath: config.databasePath,
        health: config.health,
        readOnly: config.localSheets === 'readonly' || config.readOnlySnapshot === true,
      });
    if (!sheets) {
      seed = JSON.parse(readFileSync(config.seedFile, 'utf8'));
      seed = seed.sheets || seed;
    }
  }
  const store = options.store || new Store(config, { sheets, seed });
  if (config.localBusy && store.localMode && store.sheets.simulateBusy) {
    const [mode, minutes] = String(config.localBusy).split(':');
    store.sheets.simulateBusy({ mode: mode || 'unavailable', minutes: Number(minutes) || 5 });
  }
  // The sheets' copy for the assistant's `query`: beside the database file the store opened (none in memory).
  if (given.sheetsCopyPath === undefined) config.sheetsCopyPath = copyBeside(store.db.location?.() ?? null);
  const mailer = options.mailer ?? mailerFromEnv();
  // Invitations: from Usuarios, and from an administrator's chat (the assistant's invite_person).
  const invitations = createInvitations(store, mailer, options.mail ? { send: options.mail } : {});
  // Comments on the instructions and the changes proposed for them (server/doc-review.mjs).
  const docReview = options.docReview === false ? null : await makeDocReview(store, config, options);
  // The Revisión checks' whole scan, the suggested edits, the alerts, Inicio's summaries and the Wikiloc corrections in a worker thread where it can (server/checks-host.mjs).
  const checks = createChecksHost({ store, config });
  const assistantFile = new URL('./assistant.mjs', import.meta.url);
  let assistant = null;
  if (existsSync(fileURLToPath(assistantFile))) {
    // The AI's tool calls and the proposals' views in worker threads where it can (server/assistant-host.mjs).
    const { createAssistantHost } = await import(new URL('./assistant-host.mjs', import.meta.url).href);
    assistant = createAssistantHost({ store, config, invitations, docReview, checks });
  }
  // The Buscador's search in a worker thread where it can (server/search-host.mjs).
  const search = createSearchHost({ store, config });
  // Each person's own T3 project, made when missing (server/t3projects.mjs).
  const t3Projects = createT3Projects({
    chats: assistant?.t3 ?? null,
    provision: provisioner(config.t3?.provision),
    startChat: chatStarter(config.t3 ?? {}),
  });
  const loginLimiter = new LoginLimiter();
  // The photo readings of new Photo_links photos, in a child process at the lowest priority (server/readings.mjs),
  // the Wings Gallery's files made from them, and the gallery's update when a batch has new ones.
  const readings =
    options.readings ??
    createReadings({
      store,
      readerDir: config.photoReaderDir ?? null,
      identifierDir: config.identifierDir ?? null,
      publicDir: config.publicGalleryDir ?? null,
      siteUpdates: options.siteUpdates ?? createSiteUpdates({ passwordFile: config.siteUpdatePasswordFile ?? null, ...(config.siteUpdates ?? {}) }),
      enabled: config.readings === true || (config.readings !== false && !config.localMode),
      ...(config.readingsThreads ? { threads: config.readingsThreads } : {}),
    });
  // The «Fotos» tab's sex check of a batch before it goes to Drive (server/sex-check.mjs): asked by the tab, a butterfly at a time.
  const sexCheck = options.sexCheck ?? createSexCheck({ store, readerDir: config.photoReaderDir ?? null, identifierDir: config.identifierDir ?? null });
  const publicGallery = galleryFiles(config.publicGalleryDir ?? null);
  // A first look a minute after the start (photos listed while the app was stopped), then after each sync.
  const readingsStart = setTimeout(() => readings.afterSync?.(), 60_000);
  readingsStart.unref?.();
  // The followed Wikiloc profiles looked at once a day (21:00 Ecuador), the jobs «Buscar nuevos» queues.
  const wikilocDaily = config.wikilocDaily === true || (config.wikilocDaily !== false && !config.localMode);
  const dailyWikiloc = wikilocDaily ? startDailySync(store) : null;
  // How late the server answers (/health): one long piece of work holds up every request.
  const eventLoop = watchEventLoop();
  const tableCache = new Map();
  const sheetHook = createSheetHook(store, { secret: config.sheetHookSecret });
  const whatsapp = createWhatsApp(store, config, assistant);
  // The AI instructions page: the assistant's brief, skills, subagents and tools with their history.
  const instructions = createInstructions({ tools: () => assistant?.tools?.() ?? [], docReview, ...options.instructions });
  docReview?.useChats(() => assistant?.t3 ?? null);
  const photos = createPhotoService(store, {
    // Next to the database file the store really opened; in memory for an in-memory database.
    dir: config.photoCacheDir || photoCacheDir({}, store.db.location?.() ?? null),
    maxBytes: (config.photoCacheMb || 1024) * 1024 * 1024,
    ...(options.fetchPhoto ? { fetchImpl: options.fetchPhoto } : {}),
  });
  // iNaturalist and specimen photos of the species in the Monitoreo report (server/species-photos.mjs).
  const speciesPhotos = createSpeciesPhotos(store, {
    enabled: config.speciesPhotos !== false,
    ...(options.fetchInat ? { fetchImpl: options.fetchInat } : {}),
    ...(Number.isFinite(options.inatIntervalMs) ? { intervalMs: options.inatIntervalMs } : {}),
  });
  // Identificar's and Buscar's public reads without a sign-in (server/public-reads.mjs): what the server lists, and
  // per address and 15 minutes at most 120 photo lists (20 names each), 3000 iNaturalist photos and 1500 specimen
  // photos (one campus network is one address; the browser keeps each photo); specimen photos not cached yet come
  // from Drive within one budget for every visitor together (2 a second, 20 at once).
  const publicLists = createPublicLists(store, { webRoot: config.webRoot ?? webRoot, identifierDir: config.identifierDir ?? null });
  const anonLimits = {
    speciesPhotos: new AddressLimiter({ limit: 120, ...config.anonLimits?.speciesPhotos }),
    refPhoto: new AddressLimiter({ limit: 3000, ...config.anonLimits?.refPhoto }),
    photo: new AddressLimiter({ limit: 1500, ...config.anonLimits?.photo }),
  };
  const anonDrive = new DriveBudget({ perSecond: 2, burst: 20, ...config.anonLimits?.drive });
  // Visitors' photos for the server's identifier (server/visitor-identify.mjs), when ANON_SERVER_IDENTIFY is on and the
  // identifier is here: per address 60 photos the queue took in 10 minutes, and the queue's polls (one a second and a half).
  const visitorIdentify =
    config.anonServerIdentify && assistant?.identifyPhoto && assistant.identifier
      ? createVisitorIdentify({
          // The team's sex line (fieldSex) stays the team's: a visitor gets the species answer only.
          read: async ({ photo, side, signal, ticket }) => {
            const out = await assistant.identifyPhoto({ photo, side }, { priority: 1, signal, ticket });
            if (out.status === 200 && out.body) delete out.body.fieldSex;
            return out;
          },
          standing: ticket => assistant.identifier.standing(ticket),
          queued: () => assistant.identifier.queued(1),
          ...config.anonIdentify,
        })
      : null;
  const visitorLimits = visitorIdentify
    ? {
        submit: new AddressLimiter({ limit: config.anonIdentify?.perWindow ?? 60, windowMs: 10 * 60_000, ...config.anonLimits?.visitorIdentify }),
        poll: new AddressLimiter({ limit: 1500, windowMs: 10 * 60_000, ...config.anonLimits?.visitorPoll }),
      }
    : null;
  // Public Wings Gallery AI Identifier API (/api/public/ai-id/*; server/public-ai-id.mjs): reuses the app's single
  // identifier worker at priority 1 (team priority 0 always runs ahead), strict CORS allowlist, tight 503 busy cap.
  const publicAiId =
    config.publicAiId !== false
      ? createPublicAiId({
          identifier: assistant?.identifier ?? null,
          identifierDir: config.identifierDir ?? null,
          ...(config.publicAiIdScratch ? { scratch: config.publicAiIdScratch } : {}),
          ...(config.publicAiIdOptions ?? {}),
        })
      : null;
  // A visitor's names join the iNaturalist queue only while fewer than 20 wait, and 300 a day for all visitors.
  const anonQueue = queueAdmission(speciesPhotos, { waiting: 20, perDay: 300, ...config.anonLimits?.queue });
  const refPhotoOptions = options.fetchRefPhoto ? { fetchImpl: options.fetchRefPhoto } : {};
  /** A specimen photo (server/photos.mjs) to the browser, with its ETag. */
  async function sendPhoto(req, res, id, width, opts) {
    const photo = await photos.get(id, width, opts);
    if (req.headers['if-none-match'] === photo.etag) {
      res.writeHead(304, { etag: photo.etag, 'cache-control': 'private, max-age=2592000, immutable' });
      return res.end();
    }
    res.writeHead(200, {
      'content-type': photo.mime,
      'content-security-policy': 'sandbox; default-src none',
      'x-content-type-options': 'nosniff',
      'cache-control': 'private, max-age=2592000, immutable',
      etag: photo.etag,
    });
    return res.end(photo.data);
  }
  const clutchPhotos = createClutchPhotos(store, {
    dir: config.clutchPhotoDir || clutchPhotoDir({}, store.db.location?.() ?? null),
  });
  const contributions = createContributions(store, {
    dir: config.contributionsDir || contributionsDir({}, store.db.location?.() ?? null),
    ...(Number.isFinite(config.contributionsMaxGb) ? { maxBytes: config.contributionsMaxGb * 1024 ** 3 } : {}),
    ...(Number.isFinite(config.contributionsMinFreeGb) ? { minFreeBytes: config.contributionsMinFreeGb * 1024 ** 3 } : {}),
    contact: config.contributionsContact ?? null,
    ...options.contributions,
  });
  const resets = createPasswordResets(store, mailer, options.mail ? { send: options.mail } : {});
  // Reset links asked for from the sign-in page: 3 per account and 9 per address every 15 minutes.
  const resetLimiter = new LoginLimiter({ limit: 3 });
  // Codes asked for from an invitation's page after its 7 days: 3 per invitation and 9 per address every hour.
  const codeLimiter = new LoginLimiter({ limit: 3, windowMs: 60 * 60_000 });
  // T3's pages with the script that tells the Asistente tab which chat they show (server/t3bridge.mjs).
  const t3Bridge = config.t3?.url && config.t3?.local ? createT3Bridge({ t3: config.t3, appOrigin: config.publicUrl }) : null;
  let t3Proxy = null;
  const channel = config.labChannelMode ? 'lab' : 'stable';
  const labCookie = { path: '/', secure: config.secureCookies };
  /** A fresh sign-in's cookies: its own, and the end of a Lab cookie left by another sign-in (it is not of this one). */
  const signInCookies = (req, token) => {
    const own = cookie(token, { path: config.basePath, secure: config.secureCookies });
    return { 'set-cookie': extractCookie(req.headers.cookie, LAB_COOKIE) ? [own, clearLabCookie(labCookie)] : own };
  };
  const server = http.createServer(async (req, res) => {
    // Production: Caddy sends T3's page loads here (deploy/Caddyfile.fragment).
    if (t3Bridge?.owns(req)) return t3Bridge.handle(req, res);
    const requestId = randomUUID();
    res.setHeader('x-request-id', requestId);
    try {
      const url = new URL(req.url, 'http://localhost'),
        path = routePath(req.url, config.basePath),
        method = req.method;
      // `writing`: what a restart would cut (scripts/deploy.sh waits for it to be all 0).
      // `google`: whether the workbook answers (ok, slow, busy), saves waiting for it, entries kept in the app.
      // `eventLoop`: over the last minute, how late the server got to what was waiting (p99 and the longest).
      // `assistant`: where the AI's tool calls run (worker, inline, degraded), how many now, how often a worker was replaced.
      // `checks`: where the Revisión checks, suggested edits, alerts, Inicio's summaries and the Wikiloc corrections run; how many runs and the last one's time (each).
      if (method === 'GET' && path === '/health')
        return json(res, 200, {
          status: 'ok',
          sync: store.syncStatus.state,
          writing: writingNow(),
          google: store.googleState(),
          eventLoop: eventLoop.stats(),
          ...(assistant?.status ? { assistant: assistant.status() } : {}),
          checks: checks.status(),
          search: search.status(),
          // The photo readings: idle, reading (its batch: photos, done) or off (why); the last batch; the gallery's update.
          readings: readings.status(),
          // The Wikiloc imports: ok, stale (a followed profile not looked at in 30 days) or failing (server/monitoring.mjs wikilocHealth).
          wikiloc: (() => {
            try {
              return { ...wikilocHealth(store), daily: wikilocDaily ? 'on' : 'off' };
            } catch (e) {
              console.error('Wikiloc health:', e.message);
              return { status: 'unknown' };
            }
          })(),
          ...(whatsapp ? { whatsapp: whatsapp.relay.status() } : {}),
          // The lab (LOCAL_MODE): whether the start's work (the first sync, the checks' warm-up) is done;
          // tools/lab/dev-app.sh lets the next copy start then.
          ...(config.localMode ? { settled: startSettled } : {}),
        });
      // The Lab copy: everything but /health is for the allowlist's people only, whatever address the request came by. It
      // knows them by what Stable signed (its own database has no sessions).
      let labPerson = null;
      const sessionOf = () => (config.labChannelMode ? labPerson : getSession(store, req.headers.cookie));
      if (config.labChannelMode) {
        // Stable's question, never answered here (nor asked again of itself if LAB_STABLE_URL named this copy).
        if (path === '/api/lab/verify') throw fail('LAB_STABLE_ONLY', 'Only in Stable', 403);
        const person = (labPerson = await labRequestSession(store, req.headers, config.lab));
        if (!person) throw fail('AUTH_REQUIRED', 'Sign in required', 401);
        // A session made here would be unknown to Stable and sign the person out of both (Caddy sends these to Stable).
        if (method !== 'GET' && method !== 'HEAD' && LAB_STABLE_ONLY.test(path)) throw fail('LAB_STABLE_ONLY', 'Only in Stable', 403);
        // Stable's question before a switch (lab-channel.mjs labAccepts): this copy takes the person.
        if (method === 'GET' && path === '/api/lab/ready') return json(res, 200, { ok: true, channel, user: { id: person.user.id, username: person.user.username } });
        // The phone's photos for the AI stay on the phone until it is back in Stable (507: lib/contribOutbox.ts keeps them):
        // taken here they would be lost with the next snapshot, and this copy's list would lack the ones sent since.
        if (/^\/api\/identify\/contributions(?!\/consent$)(\/|$)/.test(path)) throw fail('LAB_KEEP_ON_DEVICE', 'Photos are sent from Stable, not from Lab', 507);
      }
      // The Wings Gallery's files of the photo readings, for its update_data.yml: public (the collection's
      // predictions, on the gallery already), gzip when accepted, an ETag and Last-Modified.
      if ((method === 'GET' || method === 'HEAD') && path.startsWith('/api/public/gallery/')) return sendGalleryFile(req, res, publicGallery, path.slice('/api/public/gallery/'.length));
      // Public Wings Gallery AI Identifier endpoints (HF Space-compatible, strict CORS, rate-limited, priority 1).
      if (path.startsWith('/api/public/ai-id/')) {
        if (!publicAiId) return json(res, 503, { error: { code: 'UNAVAILABLE', message: 'Public AI Identifier is disabled' } });
        return await publicAiId.handle(req, res, path.slice('/api/public/ai-id'.length), url);
      }
      // Shares are normally caught by the service worker; if it was not active yet,
      // open the import screen and let the person share again.
      if (method === 'POST' && path === '/share-target') {
        req.resume();
        res.writeHead(303, { location: `${config.basePath === '/' ? '' : config.basePath}/monitoreo?vista=importar&compartido=0` });
        return res.end();
      }
      if (path === '/rename-app' || path.startsWith('/rename-app/')) return serveRenameApp(req, res, path.slice('/rename-app'.length), config.renameAppRoot);
      // The Identificar tab (frontend/identificar/): a page of its own with the test page's headers; models from /prueba-offline/models/.
      if (path === '/identificar' || path.startsWith('/identificar/'))
        return serveOfflineId(req, res, { page: 'identificar', path: path.slice('/identificar'.length), webRoot: config.webRoot ?? webRoot, identifierDir: null, user: null, packsDir: config.packsDir ?? null });
      // The offline identifier test page: its own headers (cross-origin isolated, WebAssembly) and its models behind the sign-in.
      if (path === '/prueba-offline' || path.startsWith('/prueba-offline/'))
        return serveOfflineId(req, res, {
          path: path.slice('/prueba-offline'.length),
          webRoot: config.webRoot ?? webRoot,
          identifierDir: config.identifierDir ?? null,
          user: path.startsWith('/prueba-offline/models/') ? sessionOf()?.user ?? null : null,
        });
      if (!path.startsWith('/api/')) return serveStatic(req, res, path, config.basePath, config.t3?.url, config.webRoot, config.lab.enabled || config.labChannelMode);
      // wacli's webhook and the lab's simulator, signed with the relay's secret instead of a session.
      if (path.startsWith('/api/wa/')) return whatsappRoute(req, res, whatsapp, path, url, method);
      if (method !== 'GET' && method !== 'HEAD') checkOrigin(req);
      const session = sessionOf();
      // Which version answered: public/sw.js keeps each one's copies apart by it.
      res.setHeader('x-ithomiini-channel', channel);
      // Caddy's question before it passes a request with a Lab cookie to the Lab copy (forward_auth): 200 only for a live
      // session here, of a person on the allowlist, with a cookie signed for that session and that person.
      if (method === 'GET' && path === '/api/lab/verify') {
        if (!session) throw fail('AUTH_REQUIRED', 'Sign in required', 401);
        const claims = isLabAllowed(session.user, config.lab) ? verifyLabCookie(req.headers.cookie, { secret: config.lab.secret, sessionIdHash: session.idHash }) : null;
        if (claims?.uid !== session.user.id) throw fail('LAB_FORBIDDEN', 'Not in Lab', 403);
        return json(res, 200, { ok: true, channel: 'lab', user: session.user.username }, { 'x-ithomiini-lab-user': session.user.username, [VERIFY_HEADER]: signLabVerify(claims, config.lab) });
      }
      // The way out when Lab does not answer (the page Caddy shows then has no CSRF token): only takes the cookie away,
      // and only from a page of this same address.
      if (method === 'POST' && path === '/api/lab/reset') {
        const site = req.headers['sec-fetch-site'];
        if (!req.headers.origin || (site && site !== 'same-origin')) throw fail('ORIGIN_FORBIDDEN', 'Same-origin requests only', 403);
        if (!session) throw fail('AUTH_REQUIRED', 'Sign in required', 401);
        return json(res, 200, { ok: true, channel: 'stable' }, { 'set-cookie': clearLabCookie(labCookie) });
      }
      // A tab left open in the other version (lib/api.ts says which one it is of): told to reload, never answered from
      // this one's data. Above all no 404, which would make it drop a save waiting there (stores/pending.ts).
      const pageOf = req.headers['x-ithomiini-channel'];
      if (session && pageOf && pageOf !== channel && (method === 'GET' || method === 'HEAD') && !EITHER_CHANNEL.test(path)) throw channelChanged();
      if (method === 'GET' && path === '/api/auth/session')
        return json(res, 200, {
          user: session?.user || null,
          csrf: session ? csrfForSession(store, session) : null,
          setupRequired: !store.db.prepare("SELECT 1 FROM users WHERE role='admin' AND active=1").get(),
        });
      // A chunk of a clutch photo arrives as bytes (server/clutch-photos.mjs), read once the person is known.
      const rawUpload = method === 'PUT' && /^\/api\/clutches\/photo-uploads\/[^/]+$/.test(path);
      const body = ['POST', 'PATCH', 'PUT', 'DELETE'].includes(method) && !rawUpload ? await bodyOf(req) : {};
      // T3 Code's chats reach the assistant's tools here with the person's token (scripts/t3-provision.mjs) instead of a session.
      if (path === '/api/ai/mcp') {
        if (!assistant?.mcp) throw fail('NOT_FOUND', 'Not found', 404);
        if (method !== 'POST') {
          res.writeHead(405, { allow: 'POST' });
          return res.end();
        }
        // The WhatsApp chat's token gets whatsapp_reply (and no apply_proposal): server/whatsapp.mjs.
        const out = whatsapp ? await whatsapp.relay.mcp(req.headers, body, () => assistant.mcp(req.headers, body)) : await assistant.mcp(req.headers, body);
        if (out.status === 202) {
          res.writeHead(202);
          return res.end();
        }
        return json(res, out.status, out.body);
      }
      // Called by the Apps Script trigger, which has no session; it sends a shared secret instead.
      if (method === 'POST' && path === '/api/hooks/sheet-edit')
        return json(res, 202, sheetHook.receive(req.headers, body));
      if (method === 'POST' && path === '/api/auth/setup') {
        const user = setup(store, body, config);
        const auth = login(store, { username: user.username, password: body.password });
        return json(
          res,
          201,
          { user: auth.user, csrf: auth.csrf },
          signInCookies(req, auth.token),
        );
      }
      if (method === 'POST' && path === '/api/auth/login') {
        // Username or email: failures count against the account, however it was named.
        const account = resolveAccount(store, body.username)?.username ?? String(body.username ?? '').trim();
        loginLimiter.check(req, account);
        try {
          const auth = config.labOpenLogin ? labOpenLogin(store, body) : login(store, body);
          loginLimiter.succeeded(req, account);
          return json(
            res,
            200,
            { user: auth.user, csrf: auth.csrf },
            signInCookies(req, auth.token),
          );
        } catch (e) {
          loginLimiter.failed(req, account);
          throw e;
        }
      }
      // Forgotten password: the answer is the same whether or not the account exists
      // (and the email is sent in the background, so the timing does not tell either).
      if (method === 'POST' && path === '/api/auth/reset/request') {
        const identifier = String(body.identifier ?? '').trim();
        if (!identifier) throw fail('IDENTIFIER_REQUIRED', 'Enter your username or email');
        if (resetLimiter.addressBlocked(req))
          throw fail('RATE_LIMITED', 'Too many requests; wait 15 minutes and try again', 429);
        const account = resolveAccount(store, identifier)?.username ?? identifier.toLowerCase();
        const blocked = resetLimiter.accountBlocked(req, account);
        resetLimiter.failed(req, account);
        if (!blocked) resets.request(identifier)?.catch(() => {});
        return json(res, 202, { ok: true });
      }
      if (method === 'GET' && path === '/api/auth/reset/lookup')
        return json(res, 200, { reset: resets.lookup(url.searchParams.get('t')) });
      if (method === 'POST' && path === '/api/auth/reset') {
        // Guessed links count against the address (with failed sign-ins); an expired or used one does not.
        if (loginLimiter.addressBlocked(req))
          throw fail('RATE_LIMITED', 'Too many attempts; wait 15 minutes and try again', 429);
        let changed;
        try {
          changed = resets.use(body.token, body.password);
        } catch (e) {
          if (e.code === 'RESET_INVALID') loginLimiter.failed(req, 'password-reset');
          throw e;
        }
        const auth = login(store, { username: changed.username, password: body.password });
        return json(
          res,
          200,
          { user: auth.user, csrf: auth.csrf },
          signInCookies(req, auth.token),
        );
      }
      // The home page is open to visitors: natural-history summaries only (the team's
      // counts are added for signed-in people).
      if (method === 'GET' && path === '/api/summary') return sendTagged(res, await freshSummary(store, { signedIn: !!session }));
      // The invitation page is used before the person has an account.
      if (method === 'GET' && path === '/api/invitations/lookup')
        return json(res, 200, { invitation: invitations.lookup(url.searchParams.get('t')) });
      // Codes asked for, and failed tries (a wrong code, a taken username, a link that is not valid), count per link and per address.
      const invitationKey = `invitation:${String(body?.token ?? '').slice(0, 64)}`;
      // After the 7 days: a code to the invitation's email.
      if (method === 'POST' && path === '/api/invitations/code') {
        if (codeLimiter.accountBlocked(req, invitationKey) || codeLimiter.addressBlocked(req))
          throw fail('CODE_LIMIT', 'Too many codes asked for; wait an hour and try again', 429);
        codeLimiter.failed(req, invitationKey);
        return json(res, 200, await invitations.sendCode(body.token));
      }
      if (method === 'POST' && path === '/api/invitations/code/check') {
        loginLimiter.check(req, invitationKey);
        try {
          return json(res, 200, invitations.checkCode(body.token, body.code));
        } catch (e) {
          loginLimiter.failed(req, invitationKey);
          throw e;
        }
      }
      if (method === 'POST' && path === '/api/invitations/accept') {
        loginLimiter.check(req, invitationKey);
        let created;
        try {
          created = invitations.accept(body.token, body);
        } catch (e) {
          loginLimiter.failed(req, invitationKey);
          throw e;
        }
        const auth = login(store, { username: created.username, password: body.password });
        return json(
          res,
          201,
          { user: auth.user, csrf: auth.csrf },
          signInCookies(req, auth.token),
        );
      }
      // Public reads without a sign-in (server/public-reads.mjs; archived design note at 8c5b0b34:.work/public-gates-20261113/GATES.md): reference photos
      // of a species and the project's specimen photos, with only their public fields, each with its own limits.
      if (!session) {
        if (method === 'POST' && path === '/api/species-photos') {
          anonLimits.speciesPhotos.check(req);
          return json(res, 200, { species: anonymousSpeciesPhotos({ speciesPhotos, store, admit: anonQueue }, body.names, await publicLists.canonicalNames()) });
        }
        if ((method === 'GET' || method === 'HEAD') && path === '/api/identify/ref-photo') {
          anonLimits.refPhoto.check(req);
          const u = url.searchParams.get('u');
          if (!refPhotoUrl(u) || !(await publicLists.knownPhoto(u))) throw fail('NOT_FOUND', 'Not a photo this server lists', 404);
          return sendRefPhoto(req, res, u, refPhotoOptions);
        }
        if (method === 'GET' && /^\/api\/photo\/[\w-]+$/.test(path)) {
          anonLimits.photo.check(req);
          const id = path.split('/')[3];
          if (url.searchParams.has('card') || !publicPhotoFile(store, id)) throw fail('PHOTO_NOT_FOUND', 'Photo not found', 404);
          return await sendPhoto(req, res, id, Number(url.searchParams.get('w') || 400), { beforeDownload: () => anonDrive.take() });
        }
      }
      // Identificar's «En línea (servidor)» for visitors (ANON_SERVER_IDENTIFY; server/visitor-identify.mjs): GET what the
      // queue holds, POST a photo (202 a ticket), GET a ticket (its place, then its answer once), DELETE it (leaving).
      // A ticket's GET and DELETE whatever the session: a visitor who signed in meanwhile in another tab still gets it.
      if (visitorIdentify && (path.startsWith('/api/visitor/identify/') || (!session && path === '/api/visitor/identify'))) {
        if (path === '/api/visitor/identify' && method === 'GET') {
          visitorLimits.poll.check(req);
          // on: the identifier's files are here (otherwise the page keeps the phone's models only).
          const installed = assistant.identifier.status().installed;
          return json(res, 200, { on: installed, ...visitorIdentify.info() }, { 'cache-control': 'no-store' });
        }
        if (path === '/api/visitor/identify' && method === 'POST') {
          const checked = checkPhoto(body);
          if (checked.error) return json(res, checked.error.status, checked.error.body);
          if (!assistant.identifier.status().installed) throw fail('UNAVAILABLE', 'The identifier is not installed on this server', 503);
          // Counted only when the queue takes the photo: a refusal (busy, closing) is given back.
          visitorLimits.submit.check(req);
          try {
            return json(res, 202, visitorIdentify.submit(checked), { 'cache-control': 'no-store' });
          } catch (e) {
            visitorLimits.submit.refund(req);
            if (e.code === 'BUSY') return json(res, 503, { error: { code: 'BUSY', message: e.message } }, { 'retry-after': '60' });
            throw e;
          }
        }
        const ticket = /^\/api\/visitor\/identify\/([0-9a-f-]{36})$/.exec(path)?.[1];
        if (ticket && method === 'GET') {
          // Valid tickets are throttled per ticket (server/visitor-identify.mjs maxPolls), so a class behind one
          // address never loses accepted jobs to the shared per-IP discovery/probe limit.
          const out = visitorIdentify.status(ticket);
          if (!out) {
            visitorLimits.poll.check(req);
            throw fail('NOT_FOUND', 'No such ticket (it ended or was dropped)', 404);
          }
          return json(res, 200, out, { 'cache-control': 'no-store' });
        }
        if (ticket && method === 'DELETE') {
          visitorIdentify.cancel(ticket);
          return json(res, 200, { ok: true });
        }
        throw fail('NOT_FOUND', 'Not found', 404);
      }
      if (!session) throw fail('AUTH_REQUIRED', 'Sign in required', 401);
      if (method !== 'GET' && method !== 'HEAD') {
        // `<token>~<channel>`: which version the page is of (stores/session.ts), when its person has two. A tab left open
        // in Lab must not write to the team's workbook after a switch in another one, nor Stable's changes end in Lab.
        const [token, page] = String(req.headers['x-csrf-token'] ?? '').split('~');
        checkCsrf(session, token);
        // 403 for the phone's photos for the AI: lib/contribOutbox.ts keeps them on a 403 and gives them up on a 409.
        if (page && page !== channel && path !== '/api/lab/channel' && path !== '/api/auth/logout')
          throw channelChanged(/^\/api\/identify\/contributions(\/|$)/.test(path) ? 403 : 409);
      }
      const user = session.user,
        query = Object.fromEntries(url.searchParams.entries());
      if (method === 'POST' && path === '/api/auth/logout') {
        revoke(store, session);
        return json(
          res,
          200,
          { ok: true },
          // Signing out leaves Lab too.
          { 'set-cookie': [cookie('', { path: config.basePath, secure: config.secureCookies }), clearLabCookie(labCookie)] },
        );
      }
      // The switch in the header (components/LabSwitcher.vue). Caddy always sends it to Stable, so leaving Lab works while Lab is down.
      if (method === 'POST' && path === '/api/lab/channel') {
        const allowed = isLabAllowed(user, config.lab);
        // Out of Lab: whoever has the cookie, also after leaving the allowlist.
        if (!allowed && !(body.channel === 'stable' && extractCookie(req.headers.cookie, LAB_COOKIE))) throw fail('LAB_FORBIDDEN', 'Lab is not available for this account', 403);
        if (body.channel === 'stable') return json(res, 200, { ok: true, channel: 'stable' }, { 'set-cookie': clearLabCookie(labCookie) });
        if (body.channel !== 'lab') throw fail('INVALID_CHANNEL', 'Unknown channel');
        const { secret, backendUrl } = config.lab;
        const ttlSeconds = labTtl(session);
        const token = signLabCookie({ user, sessionIdHash: session.idHash, secret, ttlSeconds });
        // The cookie only once Lab has taken this very sign-in.
        if (backendUrl && !(await labAccepts(backendUrl, { user, sessionToken: session.token, labToken: token })))
          return json(res, 503, { error: { code: 'LAB_UNAVAILABLE', message: 'Lab does not answer; try again in a minute' } });
        return json(res, 200, { ok: true, channel: 'lab' }, { 'set-cookie': formatLabCookie(token, { ...labCookie, maxAge: ttlSeconds }) });
      }
      if (method === 'GET' && path === '/api/bootstrap')
        return sendTagged(res, {
          user,
          csrf: csrfForSession(store, session),
          modules: store.listModules(),
          stats: store.getStats(),
          options: {},
          sync: store.syncStatus,
          settings: {
            language: 'es',
            // The lab's offline copy (LOCAL_MODE) has no sheet of its own: no link to the team's.
            sheetUrl: store.localMode ? null : workbookUrl(store.sheets.spreadsheetId),
            ...(config.researchDir ? { research: true } : {}),
            localMode: store.localMode,
            basePath: config.basePath,
            stagedSaving: config.stagedSaving !== false,
            channel,
            // The page shows the switch by this alone (never by a name it knows).
            labSwitchAllowed: isLabAllowed(user, config.lab),
            labSnapshotAt: config.labSnapshotAt || null,
          },
        });
      if (path.startsWith('/api/research/')) {
        res.setHeader('Cache-Control', 'no-store');
        const result = research(config.researchDir, path, method, body, user, store);
        if (Buffer.isBuffer(result)) {
          res.setHeader('Content-Type', 'image/jpeg');
          res.setHeader('Cross-Origin-Resource-Policy', 'same-origin');
          return res.end(result);
        }
        return json(res, 200, result);
      }
      if (method === 'GET' && path === '/api/records')
        return json(res, 200, store.searchRecords({ ...query, filters: parseFilters(query.filters) }));
      if (method === 'GET' && /^\/api\/records\/[^/]+$/.test(path)) {
        const record = store.getRecord(decodePart(path.split('/')[3]));
        if (!record) throw fail('RECORD_NOT_FOUND', 'Record not found', 404);
        const related = relatedRecords(store, record);
        return json(res, 200, {
          record,
          related,
          history: store.getHistory({ recordId: record.id, limit: 50 }).actions,
        });
      }
      if (method === 'POST' && path === '/api/records') {
        requireEditor(user);
        return json(res, 201, await store.createRecord(body, user));
      }
      if (method === 'PATCH' && /^\/api\/records\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, await store.updateRecord(decodePart(path.split('/')[3]), body, user));
      }
      if (method === 'DELETE' && /^\/api\/records\/[^/]+$/.test(path)) {
        requireEditor(user);
        requireId(body);
        const record = store.getRecord(decodePart(path.split('/')[3]));
        if (!record) throw fail('RECORD_NOT_FOUND', 'Record not found', 404);
        const event = addEvent(
          store,
          {
            kind: 'withdrawal',
            recordId: record.id,
            values: { reason: body.reason || 'Withdrawn after review' },
            requestId: body.requestId,
          },
          user,
        );
        return json(res, 200, { record, event, status: 'recorded_in_app' });
      }
      if (method === 'POST' && path === '/api/records/batch') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, await applyBatch(store, body, user, { source: 'app' }));
      }
      // What open pages follow: the workbook's state, the saves waiting for it, the entries kept in the app.
      // wait=1 with the revision the page holds: answers when something changes, or after 25 s.
      if (method === 'GET' && path === '/api/pulse') {
        if (query.wait && query.revision) await store.waitLive(String(query.revision), config.pulseWaitMs ?? 25_000);
        // The app stopped while the page waited: it asks the next process.
        if (store.closed) return json(res, 503, { error: { code: 'SHUTTING_DOWN', message: 'La app se está reiniciando; vuelve a guardar en un minuto' } });
        const mine = store.db
          .prepare("SELECT id, status, kind, ref, updated_at FROM outbox WHERE actor = ? AND (status IN ('queued','writing') OR updated_at > ?) ORDER BY rowid")
          .all(user.id, new Date(Date.now() - 10 * 60_000).toISOString());
        return json(res, 200, { revision: store.liveRevision(), ...store.googleState(), mine, census: store.censusStamp ?? 0 });
      }
      // Emergidos and Clutches entries kept in the app (everyone's), taken back, saved to Google Sheets.
      if (method === 'GET' && path === '/api/staged') return json(res, 200, store.staged.list());
      if (method === 'POST' && path === '/api/staged') {
        requireEditor(user);
        return json(res, 200, await store.staged.stage(body, user));
      }
      if (method === 'POST' && path === '/api/staged/flush') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, await store.staged.flush(body, user, { waitMs: config.flushWaitMs ?? 20_000 }));
      }
      if (method === 'DELETE' && /^\/api\/staged\/(items|entries)\/[^/]+$/.test(path)) {
        requireEditor(user);
        const [, , , what, id] = path.split('/');
        return json(res, 200, await store.staged.remove(what === 'items' ? { itemId: decodePart(id) } : { entryId: decodePart(id) }, user));
      }
      // Saves waiting for Google: the list (the banner), and one save's outcome (its page asks until it is settled).
      if (method === 'GET' && path === '/api/outbox') return json(res, 200, store.outbox.list({ settled: query.settled }));
      if (method === 'GET' && /^\/api\/outbox\/[^/]+$/.test(path)) {
        const item = store.outbox.get(decodePart(path.split('/')[3]));
        if (!item) throw fail('NOT_FOUND', 'Not found', 404);
        if (item.actor !== user.id) return json(res, 200, store.outbox.view(item));
        try {
          return json(res, 200, store.outbox.answer(item, user));
        } catch (e) {
          // A refused save: its reasons, as the save would have answered.
          return json(res, 200, { ...store.outbox.view(item), status: item.status, error: { code: e.code, message: e.message, ...(e.messageMsg ? { messageMsg: e.messageMsg } : {}), details: e.details } });
        }
      }
      if (method === 'GET' && path === '/api/table') {
        const module = String(query.module || '');
        // Only the part of the sheet the page needs (server/grid.mjs tableView).
        if (query.view) return await sendKept(req, res, tableView(store, module, String(query.view)));
        // Whole sheets are cached compressed until the local copy changes.
        const revision = tableRevision(store, module);
        // Lab's copy tagged apart: the browser must never take one channel's sheet for the other's.
        const etag = `"${Buffer.from(`${config.labChannelMode ? 'lab:' : ''}${module}:${revision}`).toString('base64url')}"`;
        if (req.headers['if-none-match'] === etag) {
          res.writeHead(304, { etag, 'cache-control': 'no-cache', vary: 'Accept-Encoding, X-Ithomiini-Channel' });
          return res.end();
        }
        let cached = tableCache.get(module);
        if (cached?.revision !== revision) {
          // Only the rows that changed are read again; compressed in zlib's threads, not the app's.
          // Brotli at level 5, what browsers take: 12–25% smaller than gzip for a whole sheet
          // (Insectary_data 811 → 712 kB, Collection_data 762 → 578 kB) in about the same time.
          // Gzip only for a client that asks for it.
          const text = tableText(store, module, revision);
          const level = { [zlib.BROTLI_PARAM_QUALITY]: 5, [zlib.BROTLI_PARAM_SIZE_HINT]: Buffer.byteLength(text) };
          const kept = (cached = { revision, text, br: brotliAsync(text, { params: level }), gzipped: null });
          kept.br.catch(() => tableCache.get(module) === kept && tableCache.delete(module));
          tableCache.set(module, cached);
        }
        let ready = null;
        if (accepts(req, 'br')) ready = { br: await cached.br };
        else if (accepts(req, 'gzip')) {
          const kept = cached;
          if (!kept.gzipped) {
            kept.gzipped = gzipAsync(kept.text);
            kept.gzipped.catch(() => tableCache.get(module) === kept && tableCache.delete(module));
          }
          ready = { gzip: await kept.gzipped };
        }
        return send(res, 200, cached.text, { etag, 'cache-control': 'no-cache' }, ready);
      }
      if (method === 'GET' && path === '/api/table/changes')
        return json(
          res,
          200,
          // A view: only whether it changed (the page then reads it again).
          query.view ? { revision: tableView(store, String(query.module || ''), String(query.view)).revision } : tableChanges(store, String(query.module || ''), query.since),
        );
      // The Buscador: a text in every sheet, with the rows around each sheet's match; more rows by range.
      if (method === 'GET' && path === '/api/search') return json(res, 200, await search.all(query));
      if (method === 'GET' && path === '/api/search/rows') return json(res, 200, searchRange(store, query));
      if (method === 'GET' && path === '/api/specimens') return await sendKept(req, res, query.view === 'compact' ? compactSpecimens(store) : specimenAnswer(store));
      if (method === 'GET' && path === '/api/specimens/changes') return json(res, 200, specimenChanges(store, query));
      if (method === 'GET' && path === '/api/ids') return json(res, 200, idSuggestions(store, query));
      // The runs of free pre-made Insectary IDs, newest first: Emergidos' «Siguiente ID».
      if (method === 'GET' && path === '/api/ids/gaps') return json(res, 200, insectaryGaps(store));
      // An ID typed there: the buttons start from it when it is free, else why not and the next free one.
      if (method === 'GET' && path === '/api/ids/start') return json(res, 200, insectaryStart(store, query.value, user));
      // An Insectary ID held for a card of Emergidos from the tap that gives it (server/holds.mjs).
      if (method === 'POST' && path === '/api/ids/hold') {
        requireEditor(user);
        return json(res, 200, holdId(store, body, user));
      }
      if (method === 'DELETE' && /^\/api\/ids\/hold\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, releaseHold(store, decodePart(path.split('/')[4]), user));
      }
      // Clutches (cards): the counts' sum formulas and last changes; the day's checks and changes; marking a check.
      if (method === 'GET' && path === '/api/clutches/state') return sendTagged(res, clutchState(store));
      if (method === 'GET' && path === '/api/clutches/day') return json(res, 200, clutchDay(store, query));
      if (method === 'POST' && path === '/api/clutches/checks') {
        requireEditor(user);
        requireId(body);
        const saved = addClutchCheck(store, body, user);
        return json(res, saved.duplicate ? 200 : 201, { check: saved.check });
      }
      if (method === 'DELETE' && /^\/api\/clutches\/checks\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, removeClutchCheck(store, decodePart(path.split('/')[4]), user));
      }
      // App-only events (hatched, died, disappeared, preserved), the team's setting, the notebook's list.
      if (method === 'GET' && path === '/api/clutches/events') return json(res, 200, clutchEvents(store, query));
      if (method === 'POST' && path === '/api/clutches/events') {
        requireEditor(user);
        requireId(body);
        const saved = addClutchEvent(store, body, user);
        return json(res, saved.duplicate ? 200 : 201, { event: saved.event });
      }
      if (method === 'DELETE' && /^\/api\/clutches\/events\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, removeClutchEvent(store, decodePart(path.split('/')[4]), user));
      }
      if (method === 'PATCH' && /^\/api\/clutches\/events\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, updateClutchEvent(store, decodePart(path.split('/')[4]), body, user));
      }
      // A step: one action's events, groups and history line at once (taken back as a whole); a group's label; the day's note.
      if (method === 'POST' && path === '/api/clutches/steps') {
        requireEditor(user);
        requireId(body);
        const saved = addClutchStep(store, body, user);
        return json(res, saved.duplicate ? 200 : 201, { step: saved.step });
      }
      if (method === 'DELETE' && /^\/api\/clutches\/steps\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, undoClutchStep(store, decodePart(path.split('/')[4]), user));
      }
      if (method === 'PATCH' && /^\/api\/clutches\/groups\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, renameClutchGroup(store, decodePart(path.split('/')[4]), body));
      }
      if (method === 'PUT' && path === '/api/clutches/notes') {
        requireEditor(user);
        return json(res, 200, setClutchNote(store, body, user));
      }
      if (method === 'PUT' && path === '/api/clutches/settings') return json(res, 200, setClutchSettings(store, body, user));
      if (method === 'GET' && path === '/api/clutches/notebook') return json(res, 200, notebookChanges(store, query));
      // Clutch photos (app only): uploaded in chunks that resume, then stored; listed, shown, relinked, removed.
      if (rawUpload) {
        requireEditor(user);
        const chunk = await bytesOf(req, CHUNK_MAX);
        const out = clutchPhotos.receiveChunk(decodePart(path.split('/')[4]), query.offset, chunk, user);
        return json(res, out.status ?? 200, { received: out.received, done: !!out.done });
      }
      if (method === 'GET' && /^\/api\/clutches\/photo-uploads\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, clutchPhotos.uploadState(decodePart(path.split('/')[4]), user));
      }
      if (method === 'POST' && path === '/api/clutches/photos') {
        requireEditor(user);
        const saved = await clutchPhotos.finish(body, user);
        return json(res, saved.duplicate ? 200 : 201, { photo: saved.photo });
      }
      if (method === 'GET' && path === '/api/clutches/photos') return json(res, 200, clutchPhotos.list(query));
      if (method === 'GET' && /^\/api\/clutches\/photos\/[^/]+$/.test(path)) {
        const data = clutchPhotos.file(decodePart(path.split('/')[4]), query.size === 'thumb' ? 'thumb' : 'full');
        if (!data) throw fail('PHOTO_NOT_FOUND', 'Photo not found', 404);
        // A photo never changes under its id.
        res.writeHead(200, {
          'content-type': 'image/jpeg',
          'content-length': data.length,
          'content-security-policy': 'sandbox; default-src none',
          'x-content-type-options': 'nosniff',
          'cache-control': 'private, max-age=31536000, immutable',
        });
        return res.end(data);
      }
      if (method === 'PATCH' && /^\/api\/clutches\/photos\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, clutchPhotos.update(decodePart(path.split('/')[4]), body, user));
      }
      if (method === 'DELETE' && /^\/api\/clutches\/photos\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, clutchPhotos.remove(decodePart(path.split('/')[4]), user));
      }
      // Photos sent from Identificar to train the AI (server/contributions.mjs; the team only in v1, so after the sign-in check):
      // sent once per item (idempotent by its id), the person's own listed, deleted with a tombstone.
      if (method === 'POST' && path === '/api/identify/contributions') {
        const out = contributions.accept(body, user);
        return json(res, out.status, out.body);
      }
      if (method === 'GET' && path === '/api/identify/contributions/mine') return json(res, 200, contributions.mine(user));
      if (method === 'GET' && path === '/api/identify/contributions/consent') return json(res, 200, contributions.consentInfo());
      // Their review (reviewer or admin): the queue, and accept / reject / unsure («sin identificar»).
      if (method === 'GET' && path === '/api/review/contributions')
        return json(res, 200, contributions.queue(user, { status: url.searchParams.get('status') ?? 'received', limit: url.searchParams.get('limit') }));
      if (method === 'POST' && /^\/api\/review\/contributions\/[^/]+\/verdict$/.test(path))
        return json(res, 200, contributions.review(decodePart(path.split('/')[4]), body, user));
      if (method === 'DELETE' && /^\/api\/identify\/contributions\/[^/]+$/.test(path))
        return json(res, 200, contributions.remove(decodePart(path.split('/')[4]), user));
      if (method === 'PUT' && path === '/api/clutches/notebook/up-to') {
        requireEditor(user);
        return json(res, 200, setNotebookUpTo(store, body, user));
      }
      // Censuses (Censo tab): start or join, everyone's marks, finish (disappearances kept in the app, or written with staged saving off), history.
      if (method === 'GET' && path === '/api/census') return json(res, 200, censusOverview(store, query));
      if (method === 'POST' && path === '/api/census') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, startCensus(store, body, user));
      }
      if (method === 'GET' && path === '/api/census/lookalikes') return json(res, 200, { pairs: learnedLookAlikes(store) });
      // What to mark in the paper Emergidos notebook: a day's censuses (☺ / ✗ / ▬), and the deaths entered since a moment.
      if (method === 'GET' && path === '/api/census/notebook') return json(res, 200, await notebookUpdate(store, query));
      if (method === 'GET' && path === '/api/deaths/highlights') return json(res, 200, enteredDeaths(store, query));
      if (method === 'POST' && path === '/api/deaths/highlights/opened') return json(res, 200, openedHighlights(store, user));
      if (path.startsWith('/api/census/')) {
        const [, , , censusId, part, markId, extra] = path.split('/');
        const id = decodePart(censusId ?? '');
        if (method === 'GET' && !part) return json(res, 200, censusDetail(store, id));
        if (method !== 'GET' && extra === undefined) {
          requireEditor(user);
          if (method === 'POST' && part === 'marks' && !markId) {
            requireId(body);
            const out = addMark(store, id, body, user);
            return json(res, out.duplicate || out.already ? 200 : 201, out);
          }
          if (method === 'PATCH' && part === 'marks' && markId) return json(res, 200, updateMark(store, id, decodePart(markId), body, user));
          if (method === 'DELETE' && part === 'marks' && markId) return json(res, 200, removeMark(store, id, decodePart(markId), user));
          if (method === 'POST' && part === 'finish' && !markId) {
            requireId(body);
            return json(res, 200, await finishCensus(store, id, body, user));
          }
          if (method === 'POST' && part === 'reopen' && !markId) return json(res, 200, await reopenCensus(store, id, user));
          if (method === 'POST' && part === 'cancel' && !markId) return json(res, 200, cancelCensus(store, id, user));
          if (method === 'PUT' && part === 'notebook' && !markId) return json(res, 200, setCensusNotebook(store, id, body, user));
        }
      }
      // More pre-made rows (formulas, formats, dropdowns; Insectary IDs) at the end of a sheet.
      if (method === 'POST' && /^\/api\/sheets\/[^/]+\/extend$/.test(path)) {
        requireReviewer(user);
        const sheet = decodePart(path.split('/')[3]);
        if (!moduleMap.has(sheet)) throw fail('MODULE_NOT_FOUND', 'Hoja desconocida', 404);
        return json(res, 200, await extendPremadeRows(store, sheet, body.count, user));
      }
      // The sheet's own checks for one sheet (repeated IDs, dropdown lists), for the grids to colour.
      if (method === 'GET' && path === '/api/verifications') {
        const module = String(query.module || '');
        const mod = moduleMap.get(module);
        if (!mod) throw fail('MODULE_NOT_FOUND', 'Unknown module', 404);
        const lists = Object.fromEntries(
          Object.entries(listOptions(store, module)).map(([field, o]) => [field, { strict: o.strict, source: o.source, values: [...o.values] }]),
        );
        const unique = mod.fields.map(f => f.key).filter(k => UNIQUE[module]?.includes(k) || TUBE_FIELD.test(k));
        return sendTagged(res, { module, unique, lists });
      }
      // Revisión de datos: inconsistencies across the workbook (the assistant's review_issues tool).
      if (method === 'GET' && path === '/api/checks') return json(res, 200, checkData(store, query, await freshIssues(store)));
      // The Revisión tab: the same issues with people's verdicts, and the specimen photos they show.
      if (method === 'GET' && path === '/api/review') {
        requireEditor(user);
        return json(res, 200, reviewPage(store, query, await freshIssues(store)));
      }
      if (method === 'GET' && path === '/api/review/verdicts') {
        requireEditor(user);
        return json(res, 200, { history: verdictHistory(store, query.issueId) });
      }
      if (method === 'POST' && path === '/api/review/verdicts') {
        requireEditor(user);
        return json(res, 200, setVerdicts(store, body, user, await freshIssues(store)));
      }
      // Suggested edits (server/suggestions/): read-only, for people to look at and copy; nothing applies them.
      if (method === 'GET' && path === '/api/suggested-edits') {
        requireEditor(user);
        return json(res, 200, await suggestionPage(store, query));
      }
      if (method === 'GET' && path === '/api/suggested-edits/csv') {
        requireEditor(user);
        // format=tsv: the same list to copy and paste into a sheet.
        const tsv = query.format === 'tsv';
        const csv = await suggestionsCsv(store, query, { tsv });
        if (tsv)
          return send(res, 200, csv, { 'content-type': 'text/tab-separated-values; charset=utf-8', 'cache-control': 'no-store' });
        res.writeHead(200, {
          'content-type': 'text/csv; charset=utf-8',
          'content-disposition': `attachment; filename="suggested-edits-${new Date().toISOString().slice(0, 10)}.csv"`,
          'cache-control': 'no-store',
        });
        return res.end(`\ufeff${csv}`);
      }
      // Problems and suggestions the sheet no longer has (server/findings.mjs), after looking again.
      if (method === 'GET' && path === '/api/solved') {
        requireEditor(user);
        await freshIssues(store);
        await allSuggestions(store);
        const titles = { check: CHECK_KINDS, suggestion: Object.fromEntries(suggestionSources().map(s => [s.id, s.title])) };
        return json(res, 200, { ...solvedFindings(store, query), titles });
      }
      // CAM pools running out and the 30-preserved rule (server/alerts.mjs): for the team (Inicio, Revisión).
      if (method === 'GET' && path === '/api/alerts') return sendTagged(res, await freshAlerts(store));
      // Flash-frozen specimens per species (server/frozen-stock.mjs), for the offline identifier page: asked again by ETag.
      if (method === 'GET' && path === '/api/frozen-stock') {
        if (!config.identifierDir) throw fail('NOT_FOUND', 'The identifier is not installed on this server', 404);
        const stock = await frozenStock(store, config.identifierDir);
        // x-synced-at: when the copy last read the workbook, on a 304 too (the page dates the inventory by it).
        const headers = { etag: `"${stock.version}"`, 'cache-control': 'private, no-cache', 'x-synced-at': syncedAt(store) ?? '' };
        if ((req.headers['if-none-match'] ?? '').split(/\s*,\s*/).some(t => t.replace(/^W\//, '') === headers.etag)) {
          res.writeHead(304, headers);
          return res.end();
        }
        return json(res, 200, stock, headers);
      }
      // Verdicts on what models read from the photos, kept as training labels.
      if (method === 'GET' && path === '/api/review/labels') {
        requireEditor(user);
        res.writeHead(200, {
          'content-type': 'application/x-ndjson; charset=utf-8',
          'content-disposition': 'attachment; filename="review-labels.jsonl"',
          'cache-control': 'no-store',
        });
        return res.end(trainingLabels(store));
      }
      // Photos of species by name: what is cached now, the rest marked pending (asked again by the page).
      if (method === 'POST' && path === '/api/species-photos')
        return json(res, 200, { species: speciesPhotos.photosOf(body.names) });
      // The Identificar tab's reference photos (server/identify-photos.mjs): iNaturalist's, same origin for its isolated page.
      if ((method === 'GET' || method === 'HEAD') && path === '/api/identify/ref-photo') return sendRefPhoto(req, res, query.u, refPhotoOptions);
      if (method === 'GET' && path === '/api/identify/field-photos') {
        if (!config.identifierDir) throw fail('NOT_FOUND', 'The identifier is not installed on this server', 404);
        const names = ithomiiniSpecies(await headSpecies(config.identifierDir), ITHOMIINI_GENERA);
        return json(res, 200, fieldPhotos(speciesPhotos.photosOf, names), { 'cache-control': 'no-store' });
      }
      if (method === 'GET' && /^\/api\/photo\/[\w-]+$/.test(path)) {
        const id = path.split('/')[3];
        // A photo card's file not listed yet (a new photo of a Photo_links reading): ?card=<its proposal>.
        const listed = !(query.card && assistant?.cardHasFile?.(query.card, id, user));
        return await sendPhoto(req, res, id, Number(query.w || 400), { listed });
      }
      // Correcting an Insectary ID after saving: preview, then one undoable save.
      if (method === 'GET' && path === '/api/insectary-ids/plan') {
        const plan = planIdChange(store, query.from, query.to);
        return json(res, 200, { ...plan, edits: plan.edits.length });
      }
      if (method === 'POST' && path === '/api/insectary-ids/change') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, await applyIdChange(store, body, user));
      }
      if (method === 'POST' && path === '/api/actions') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, await domainAction(store, body, user));
      }
      if (method === 'GET' && path === '/api/history') return json(res, 200, store.getHistory(query));
      // Saves grouped by person, purpose and time (Historial tab); a group with all its changes.
      // Without the saves' ids: no page reads them in the list, and one group can have thousands.
      if (method === 'GET' && path === '/api/history/groups') {
        const { groups, ...rest } = historyGroups(store, query);
        return sendTagged(res, { ...rest, groups: groups.map(({ actionIds, ...group }) => group) });
      }
      if (method === 'GET' && /^\/api\/history\/groups\/[^/]+$/.test(path))
        return json(res, 200, { group: historyGroup(store, decodePart(path.split('/')[4])) });
      // A cell's (or row's) edits, oldest first; a window of a sheet as it was before or after a save (the Buscador).
      if (method === 'GET' && path === '/api/history/cell') return json(res, 200, cellHistory(store, query));
      if (method === 'GET' && path === '/api/history/as-of') return json(res, 200, sheetAsOf(store, query));
      // Undo whole groups (groupIds), saves (actionIds) or single changes (changeIds).
      if (method === 'POST' && path === '/api/history/preview') return json(res, 200, previewEdits(store, body));
      if (method === 'POST' && path === '/api/history/undo') return json(res, 200, await undoEdits(store, body, user));
      if (method === 'GET' && path === '/api/tasks') return json(res, 200, { tasks: store.listTasks() });
      if (method === 'POST' && path === '/api/tasks') {
        requireEditor(user);
        requireId(body);
        const prior = store.db.prepare('SELECT value FROM settings WHERE key=?').get(`request:${body.requestId}`);
        if (prior) return json(res, 200, JSON.parse(prior.value));
        const task = cleanTask(body),
          id = randomUUID(),
          stamp = now();
        store.db
          .prepare('INSERT INTO tasks VALUES(?,?,?,?,?,?,?,?,?,?)')
          .run(
            id,
            task.title,
            task.description,
            task.dueDate,
            task.assignee,
            task.status,
            task.recordId,
            user.id,
            stamp,
            stamp,
          );
        const result = { task: store.task(store.db.prepare('SELECT * FROM tasks WHERE id=?').get(id)) };
        store.setSetting(`request:${body.requestId}`, JSON.stringify(result));
        return json(res, 201, result);
      }
      if (method === 'PATCH' && /^\/api\/tasks\/[^/]+$/.test(path)) {
        requireEditor(user);
        requireId(body);
        const id = path.split('/')[3],
          old = store.db.prepare('SELECT * FROM tasks WHERE id=?').get(id);
        if (!old) throw fail('TASK_NOT_FOUND', 'Task not found', 404);
        const task = cleanTask(body, store.task(old));
        store.db
          .prepare(
            'UPDATE tasks SET title=?,description=?,due_date=?,assignee=?,status=?,record_id=?,updated_at=? WHERE id=?',
          )
          .run(task.title, task.description, task.dueDate, task.assignee, task.status, task.recordId, now(), id);
        return json(res, 200, { task: store.task(store.db.prepare('SELECT * FROM tasks WHERE id=?').get(id)) });
      }
      if (method === 'GET' && path === '/api/events') return json(res, 200, { events: store.listEvents(query) });
      if (method === 'POST' && path === '/api/events') {
        requireEditor(user);
        requireId(body);
        return json(res, 201, { event: addEvent(store, body, user) });
      }
      if (method === 'GET' && path === '/api/options')
        return json(res, 200, { options: optionsFor(store, query.module, query.field, query.q, query.species) });
      if (method === 'GET' && path === '/api/suggestions') return json(res, 200, suggestionsFor(store, query.module));
      if (method === 'GET' && path === '/api/sync')
        return json(res, 200, { ...store.syncStatus, hook: sheetHook.status });
      // The photo readings (server/readings.mjs): how they go and how many photos waited at the last batch; started on demand.
      if (method === 'GET' && path === '/api/readings') return json(res, 200, readings.status());
      if (method === 'POST' && path === '/api/readings/run') {
        requireEditor(user);
        return json(res, 200, readings.run('asked'));
      }
      // The «Fotos» tab's sex check (server/sex-check.mjs): a butterfly's d and v photos as the tab will upload them
      // (JPEG, base64), its three sexes (the model's, the envelope's, the database's) and the flag. GET: whether it can run here.
      if (path === '/api/sex-check' && method === 'GET') return json(res, 200, sexCheck.status());
      if (path === '/api/sex-check' && method === 'POST') {
        requireEditor(user);
        const photo = v => (typeof v === 'string' && v.length > 100 ? Buffer.from(v, 'base64') : null);
        const [d, v] = [photo(body?.d), photo(body?.v)];
        if (!d || !v) throw fail('NO_PHOTOS', 'Send the d and v photos', 400);
        try {
          return json(res, 200, await sexCheck.check({ cam: body?.cam, d, v }));
        } catch (e) {
          throw fail(e.status === 400 ? 'NOT_A_CAM' : 'SEX_CHECK', e.message, e.status ?? 500);
        }
      }
      if (method === 'POST' && path === '/api/sync') {
        requireEditor(user);
        return json(res, 200, await store.sync({ force: true }));
      }
      // LOCAL_MODE only (the lab, tests): someone types in the sheet, as in Google Sheets. With hook: false the
      // app is not told (as before the next sync); otherwise the row is read as the sheet's edit trigger has it read.
      if (method === 'POST' && path === '/api/local/sheet-edit') {
        requireAdmin(user);
        if (!store.localMode) throw fail('NOT_FOUND', 'Only in LOCAL_MODE', 404);
        const sheet = String(body.sheet ?? '');
        const row = Number(body.row);
        if (!moduleMap.has(sheet) || !Number.isInteger(row) || row <= moduleMap.get(sheet).headerRow || !body.values || typeof body.values !== 'object')
          throw fail('INVALID_VALUES', 'Give sheet, row and values');
        await store.sheets.externalEdit(sheet, row, body.values);
        if (body.hook === false) return json(res, 200, { edited: true, read: false });
        const out = await store.refreshRows(sheet, [row]);
        if (out.needsSync) await store.sync({ sheets: [sheet] });
        return json(res, 200, { edited: true, read: true });
      }
      // LOCAL_MODE only (the lab, tests): the sheets answer as Google's do while the team's workbook recalculates
      // (tools/lab/busy.mjs): `mode` unavailable (503), hang (no answer) or slow, for `minutes` (0 ends it).
      if (method === 'POST' && path === '/api/local/busy') {
        requireAdmin(user);
        if (!store.localMode || !store.sheets.simulateBusy) throw fail('NOT_FOUND', 'Only in LOCAL_MODE', 404);
        const minutes = Number(body.minutes ?? 5);
        if (!Number.isFinite(minutes) || minutes < 0 || minutes > 120) throw fail('INVALID_VALUES', 'minutes: 0 to 120');
        const health = store.sheets.health;
        if (body.probeSeconds !== undefined) health.probeMs = Math.max(1, Number(body.probeSeconds) || 60) * 1000;
        const simulated = store.sheets.simulateBusy({ minutes, mode: body.mode ?? 'unavailable', delayMs: body.delayMs ?? 3000 });
        // Told at once, as the first request after an edit would find it; ended: asked at once.
        if (minutes > 0) await store.sheets.probe().catch(() => {});
        else await health.runProbe();
        return json(res, 200, { simulated, ...store.googleState() });
      }
      if (method === 'POST' && path === '/api/import/preview') {
        requireEditor(user);
        return json(res, 200, previewImport(store, body, user));
      }
      if (method === 'POST' && path === '/api/import/apply') {
        requireEditor(user);
        requireId(body);
        return json(res, 200, await applyImport(store, body, user));
      }
      if (method === 'GET' && path === '/api/export') {
        const mod = moduleMap.get(query.module);
        if (!mod) throw fail('MODULE_NOT_FOUND', 'Unknown module', 404);
        if (query.format && query.format !== 'csv') throw fail('INVALID_FORMAT', 'Only CSV is supported');
        const records = store.searchRecords({ module: mod.id, limit: 500000 }).records;
        const fields = mod.fields.map(f => f.key);
        const csv = [
          fields.map(csvEscape).join(','),
          ...records.map(r => fields.map(k => csvEscape(r.values[k])).join(',')),
        ].join('\r\n');
        res.writeHead(200, {
          'content-type': 'text/csv; charset=utf-8',
          'content-disposition': `attachment; filename="${mod.id.replaceAll('/', '_')}.csv"`,
          'cache-control': 'no-store',
        });
        return res.end(csv);
      }
      // A rack's deposit sheet made by the assistant's rack_report (server/rack-tools.mjs): its maker or an admin.
      if (method === 'GET' && /^\/api\/rack-reports\/[a-f0-9]{24}\/[\w.-]+\.xlsx$/.test(path)) {
        const [, , , token, name] = path.split('/');
        const file = reportFile(reportsDir(config), token, name, user);
        if (!file) throw fail('NOT_FOUND', 'Report not found', 404);
        res.writeHead(200, {
          'content-type': 'application/vnd.openxmlformats-officedocument.spreadsheetml.sheet',
          'content-disposition': `attachment; filename="${file.name}"`,
          'cache-control': 'no-store',
          'x-content-type-options': 'nosniff',
        });
        return res.end(readFileSync(file.path));
      }
      // The Escáner tab: saved scans, the workbook's tubes, a scan's .xlsx (server/scans.mjs).
      if (path === '/api/scans' || path.startsWith('/api/scans/')) {
        const answer = scansRoute({ store, config, method, path, body, user });
        if (answer?.tagged) return sendTagged(res, answer.body);
        if (answer) return json(res, answer.status, answer.body, answer.headers);
      }
      if (method === 'GET' && path === '/api/monitoring/tracks') {
        if (query.geometry) return sendTagged(res, { tracks: linesOf(store, 'monitoring_tracks', query.geometry) });
        const tracks = listTracks(store, user);
        return sendTagged(res, { tracks: query.summary ? tracks.map(withoutLine) : tracks });
      }
      // Monitoreo → Wikiloc: what the app holds, the corrections its points suggest, and the downloads (anyone signed in).
      if (method === 'GET' && path === '/api/monitoring/wikiloc-data') return sendTagged(res, await freshCorrections(store));
      if (method === 'GET' && /^\/api\/monitoring\/export\/(rows\.csv|points\.csv|walks\.gpx)$/.test(path)) {
        const kind = path.split('/')[4];
        const walk = query.walk ? String(query.walk) : null;
        const file =
          kind === 'rows.csv' ? monitoringRowsCsv(store) : kind === 'points.csv' ? pointsCsv(store, walk) : walksGpx(store, walk);
        res.writeHead(200, {
          'content-type': file.type,
          'content-disposition': `attachment; filename="${file.name}"`,
          'cache-control': 'no-store',
          'x-content-type-options': 'nosniff',
        });
        return res.end(file.body);
      }
      if (method === 'POST' && path === '/api/monitoring/tracks') {
        requireEditor(user);
        requireId(body);
        // The page lists the walks without their lines: a walk sent without one is stored with its own.
        const line = body.wikilocWalkId && !body.track?.length ? linesOf(store, 'wikiloc_walks', body.wikilocWalkId)[0]?.track : null;
        const saved = saveTrack(store, line ? { ...body, track: line } : body, user);
        return json(res, saved.duplicate ? 200 : 201, saved);
      }
      // Pairing of walk points with sheet rows: what matching again would change, and the doubts.
      if (method === 'GET' && path === '/api/monitoring/rematch') {
        requireEditor(user);
        return json(res, 200, rematchTracks(store, user));
      }
      if (method === 'POST' && path === '/api/monitoring/rematch') {
        requireReviewer(user);
        return json(res, 200, applyRematch(store, body));
      }
      if (method === 'POST' && /^\/api\/monitoring\/tracks\/[^/]+\/link$/.test(path)) {
        requireEditor(user);
        return json(res, 200, linkCapture(store, decodePart(path.split('/')[4]), body));
      }
      if (method === 'POST' && /^\/api\/monitoring\/wikiloc\/[^/]+\/store$/.test(path)) {
        requireEditor(user);
        return json(res, 201, storeReviewedWalk(store, decodePart(path.split('/')[4]), body, user));
      }
      if (method === 'POST' && /^\/api\/monitoring\/tracks\/[^/]+\/photos$/.test(path)) {
        requireEditor(user);
        return json(res, 200, attachWalkPhotos(store, decodePart(path.split('/')[4]), String(body.walkId || '')));
      }
      if (method === 'GET' && path === '/api/monitoring/wikiloc/jobs') return json(res, 200, listJobs(store));
      if (method === 'POST' && path === '/api/monitoring/wikiloc/links') {
        requireEditor(user);
        return json(res, 201, queueLink(store, body, user));
      }
      if (method === 'POST' && path === '/api/monitoring/wikiloc/sync') {
        requireEditor(user);
        return json(res, 201, queueSync(store, user));
      }
      if (method === 'POST' && path === '/api/monitoring/wikiloc/jobs/claim') {
        requireEditor(user);
        return json(res, 200, claimJob(store));
      }
      if (method === 'POST' && /^\/api\/monitoring\/wikiloc\/jobs\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, finishJob(store, decodePart(path.split('/')[5]), body));
      }
      if (method === 'GET' && path === '/api/monitoring/wikiloc/profiles')
        return json(res, 200, { profiles: listProfiles(store) });
      if (method === 'POST' && path === '/api/monitoring/wikiloc/profiles') {
        requireEditor(user);
        return json(res, 201, addProfile(store, body, user));
      }
      if (method === 'DELETE' && /^\/api\/monitoring\/wikiloc\/profiles\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, removeProfile(store, decodePart(path.split('/')[5])));
      }
      if (method === 'GET' && path === '/api/monitoring/wikiloc') {
        if (query.geometry) return sendTagged(res, { walks: linesOf(store, 'wikiloc_walks', query.geometry) });
        const walks = listWalks(store);
        return sendTagged(res, { walks: query.summary ? walks.map(withoutLine) : walks });
      }
      if (method === 'POST' && path === '/api/monitoring/wikiloc') {
        requireEditor(user);
        const saved = await saveWalk(store, body, user);
        return json(res, saved.updated ? 200 : 201, saved);
      }
      if (method === 'POST' && /^\/api\/monitoring\/wikiloc\/[^/]+\/reopen$/.test(path)) {
        requireEditor(user);
        return json(res, 200, reopenWalk(store, decodePart(path.split('/')[4])));
      }
      if (method === 'DELETE' && /^\/api\/monitoring\/wikiloc\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, deleteWalk(store, decodePart(path.split('/')[4]), user));
      }
      if (method === 'GET' && /^\/api\/monitoring\/photos\/\d+$/.test(path)) {
        const photo = getPhoto(store, path.split('/')[4]);
        if (!photo) throw fail('PHOTO_NOT_FOUND', 'Photo not found', 404);
        res.writeHead(200, {
          'content-type': photo.mime_type,
          'content-security-policy': 'sandbox; default-src none',
          'x-content-type-options': 'nosniff',
          'cache-control': 'private, max-age=86400',
        });
        return res.end(photo.data);
      }
      if (method === 'DELETE' && /^\/api\/monitoring\/tracks\/[^/]+$/.test(path)) {
        requireEditor(user);
        return json(res, 200, deleteTrack(store, decodePart(path.split('/')[4]), user));
      }
      if (method === 'GET' && path === '/api/attachments')
        return json(res, 200, { attachments: listAttachments(store, query.recordId) });
      if (method === 'POST' && path === '/api/attachments') {
        requireEditor(user);
        requireId(body);
        return json(res, 201, { attachment: addAttachment(store, body, user) });
      }
      if (method === 'GET' && /^\/api\/attachments\/[^/]+\/content$/.test(path)) {
        const attachment = store.getAttachment(path.split('/')[3]);
        if (!attachment) throw fail('ATTACHMENT_NOT_FOUND', 'Attachment not found', 404);
        res.writeHead(200, {
          'content-type': attachment.mimeType,
          'content-disposition': `${attachment.mimeType.startsWith('image/') || attachment.mimeType.startsWith('audio/') ? 'inline' : 'attachment'}; filename="${attachment.name.replace(/["\r\n]/g, '_')}"`,
          'content-security-policy': 'sandbox; default-src none',
          'x-content-type-options': 'nosniff',
          'cache-control': 'private, no-store',
        });
        return res.end(attachment.data);
      }
      if (path === '/api/admin/users' && method === 'GET') {
        requireAdmin(user);
        return json(res, 200, {
          users: store.db.prepare('SELECT * FROM users ORDER BY username').all().map(publicUser),
        });
      }
      if (path === '/api/admin/users' && method === 'POST') {
        requireAdmin(user);
        requireId(body);
        return json(res, 201, { user: createUser(store, body) });
      }
      if (/^\/api\/admin\/users\/[^/]+$/.test(path) && method === 'PATCH') {
        requireAdmin(user);
        requireId(body);
        return json(res, 200, { user: updateUser(store, path.split('/')[4], body, user) });
      }
      const resetLink = /^\/api\/admin\/users\/([^/]+)\/reset-link$/.exec(path);
      if (resetLink && method === 'POST') {
        requireAdmin(user);
        return json(res, 201, await resets.adminLink(resetLink[1], user));
      }
      // environmentId: T3's chats are at <url>/<environmentId>/<threadId> (links that open a chat in the frame).
      // projectKey and chat: the person's own T3 project (made the first time) and the chat of it the frame opens on.
      if (method === 'GET' && path === '/api/t3/status') {
        const environmentId = t3EnvironmentId(config.t3);
        const own = config.t3 && ['editor', 'reviewer', 'admin'].includes(user.role) ? await t3Projects.ensure(user) : null;
        return json(res, 200, {
          url: config.t3?.url ?? null,
          environmentId,
          projectKey: projectKey(environmentId, own?.project?.root),
          chat: own?.chat ?? null,
          // The T3 version running: a browser signed in to another one signs in again (its permissions follow T3's).
          version: config.t3 ? await t3Version(config.t3) : null,
        });
      }
      // The «Fotos» tab's review: a chat of the person's own T3 project that starts with the request to
      // check the batch open in the tab (server/rename-photos.mjs). Without T3, the request comes back to be pasted.
      // The chat that reviewed a folder is kept with it (rename_reviews, by person and folder): the folder
      // opened again goes back to it; `fresh: true` starts another. GET: the folder's chat, if any.
      // The weekly meeting's document proposals: preview, apply, discard (server/meeting-doc.mjs).
      if (path.startsWith('/api/meeting-docs/') && assistant?.meetingDocs) {
        const sendHtml = (r, html) => send(r, 200, html, { 'content-type': 'text/html; charset=utf-8', 'content-security-policy': "frame-ancestors 'none'" });
        if (await assistant.meetingDocs.route({ method, path, user, res, sendHtml, json })) return;
      }
      if (path === '/api/rename/review' && (method === 'POST' || method === 'GET')) {
        requireEditor(user);
        store.db.exec(
          'CREATE TABLE IF NOT EXISTS rename_reviews (owner TEXT NOT NULL, folder_key TEXT NOT NULL, folder TEXT NOT NULL, chat TEXT NOT NULL, created_at TEXT NOT NULL, PRIMARY KEY (owner, folder_key))',
        );
        const open = assistant?.renamePhotos?.folderOf(user) ?? null;
        const kept = open ? store.db.prepare('SELECT chat, created_at FROM rename_reviews WHERE owner = ? AND folder_key = ?').get(user.username, open.key) : null;
        if (method === 'GET') return json(res, 200, { folder: open?.folder ?? null, chat: kept?.chat ?? null, at: kept?.created_at ?? null });
        if (kept && body?.fresh !== true) return json(res, 200, { chat: kept.chat, resumed: true, prompt: REVIEW_PROMPT });
        const start = chatStarter(config.t3 ?? {});
        const own = config.t3 && start ? await t3Projects.ensure(user) : null;
        const [title, text] = [open ? `Revisión de fotos · ${open.folder}`.slice(0, 80) : 'Revisión de fotos', REVIEW_PROMPT];
        let chat = null;
        if (own?.project)
          try {
            chat = await start(own.project, { title, text });
          } catch (e) {
            console.error(`Review chat for ${user.username}:`, e.message);
          }
        if (chat && open)
          store.db
            .prepare('INSERT OR REPLACE INTO rename_reviews (owner, folder_key, folder, chat, created_at) VALUES (?,?,?,?,?)')
            .run(user.username, open.key, open.folder, chat, now());
        return json(res, chat ? 201 : 200, { chat, prompt: text });
      }
      // A chat of the person's own T3 project that starts with a request a page makes for them (a card's
      // «Preguntar a Claude»). Without T3 the request comes back, to be pasted.
      if (method === 'POST' && path === '/api/t3/ask') {
        requireEditor(user);
        const text = String(body?.text ?? '').trim().slice(0, 4000);
        if (!text) throw fail('NO_TEXT', 'Say what to ask', 400);
        const start = chatStarter(config.t3 ?? {});
        const own = config.t3 && start ? await t3Projects.ensure(user) : null;
        let chat = null;
        if (own?.project)
          try {
            chat = await start(own.project, { title: String(body?.title ?? '').trim().slice(0, 80) || text.slice(0, 60), text });
          } catch (e) {
            console.error(`Chat for ${user.username}:`, e.message);
          }
        return json(res, chat ? 201 : 200, { chat, prompt: text });
      }
      // Whose the chat on screen is (its T3 project's person): another's, and the Asistente tab says the AI takes you for them there.
      if (method === 'GET' && path === '/api/t3/chat-owner') {
        const username = assistant?.t3?.ownerOf(String(query.chat ?? '')) ?? null;
        const found = username ? store.db.prepare('SELECT display_name FROM users WHERE username = ?').get(username) : null;
        return json(res, 200, { mine: !username || username === user.username, owner: found?.display_name ?? null });
      }
      // What the assistant is told (any signed-in person): every file, the tools, each one's history.
      if (method === 'GET' && path === '/api/instructions') return sendTagged(res, await instructions.list());
      if (method === 'GET' && path === '/api/instructions/diff') {
        const found = await instructions.diff(String(query.id ?? ''), String(query.commit ?? ''));
        if (!found) throw fail('NOT_FOUND', 'No such change', 404);
        return json(res, 200, found);
      }
      // Comments on the instructions and Claude's changes to them (server/doc-review.mjs).
      if (path === '/api/doc-review' || path.startsWith('/api/doc-review/')) {
        if (!docReview) throw fail('NOT_FOUND', 'Not found', 404);
        return json(res, 200, await docReviewRoute({ docReview, method, path, body, user, config, t3Projects, chats: assistant?.t3 ?? null }));
      }
      // Admins update T3 Code from the Asistente tab (server/t3admin.mjs): what an update would do and how
      // the last one went (GET), the update to a version (POST { version }), and the checks of what the app needs.
      if ((path === '/api/admin/t3' && (method === 'GET' || method === 'POST')) || (path === '/api/admin/t3/checks' && method === 'GET')) {
        requireAdmin(user);
        if (!config.t3) throw fail('T3_DISABLED', 'T3 Code is not configured', 404);
        const admin = t3Admin({ home: config.t3.home, local: config.t3.local, command: config.t3.updateCommand });
        if (path === '/api/admin/t3/checks')
          return json(res, 200, { checks: await t3Checks({ t3: config.t3, admin, chats: assistant?.t3 ?? null, user, appOrigin: config.publicUrl }) });
        return json(res, 200, method === 'GET' ? await admin.status() : await admin.update(body ?? {}));
      }
      if (method === 'POST' && path === '/api/t3/pair') {
        requireEditor(user);
        if (!config.t3?.tokenFile) throw fail('T3_DISABLED', 'T3 Code is not configured', 404);
        return json(res, 200, await t3Pairing(config.t3, user));
      }
      if (path === '/api/admin/invitations' && method === 'GET') {
        requireAdmin(user);
        return json(res, 200, { invitations: invitations.list() });
      }
      if (path === '/api/admin/invitations' && method === 'POST') {
        requireAdmin(user);
        return json(res, 201, await invitations.create(body, user));
      }
      const invitationAction = /^\/api\/admin\/invitations\/([0-9a-f]{24})\/(resend|revoke)$/.exec(path);
      if (invitationAction && method === 'POST') {
        requireAdmin(user);
        const [, id, action] = invitationAction;
        return json(
          res,
          200,
          action === 'resend' ? await invitations.resend(id, user) : { invitation: invitations.revoke(id) },
        );
      }
      if (path === '/api/admin/status' && method === 'GET') {
        requireAdmin(user);
        return json(res, 200, {
          sync: store.syncStatus,
          stats: store.getStats(),
          pending: store.db.prepare("SELECT count(*) n FROM actions WHERE status IN ('pending','uncertain')").get().n,
          databasePath: config.databasePath,
          workbookId: store.sheets.spreadsheetId,
        });
      }
      if (path === '/api/admin/recover' && method === 'POST') {
        requireAdmin(user);
        return json(res, 200, await store.recoverPending());
      }
      if (/^\/api\/admin\/actions\/[^/]+\/resolve$/.test(path) && method === 'POST') {
        requireAdmin(user);
        return json(res, 200, { action: store.resolveAction(path.split('/')[4], body.status) });
      }
      if (path === '/api/admin/backup' && method === 'POST') {
        requireAdmin(user);
        requireId(body);
        if (config.databasePath === ':memory:')
          throw fail('BACKUP_UNAVAILABLE', 'In-memory database cannot be backed up', 409);
        const path = resolve(
          dirname(config.databasePath),
          `backup-${new Date().toISOString().replace(/[:.]/g, '-')}.sqlite`,
        );
        await backup(store.db, path);
        chmodSync(path, 0o600);
        return json(res, 200, { path, createdAt: now() });
      }
      if (assistant) {
        // The page asking (lib/api.ts): Cambios propuestos skips the list it already has after its own edits.
        const page = String(req.headers['x-ithomiini-page'] ?? '').slice(0, 64) || null;
        const answer = await assistant.handle({ method, path, body, user, query, page, headers: req.headers });
        if (answer?.tagged) return sendTagged(res, answer.body);
        // Bytes (a proposal's notebook photo), or JSON.
        if (answer && 'raw' in answer) {
          res.writeHead(answer.status || 200, answer.headers);
          return res.end(answer.raw ?? undefined);
        }
        if (answer) return json(res, answer.status || 200, answer.body, answer.headers);
      }
      throw fail('NOT_FOUND', 'Route not found', 404);
    } catch (e) {
      const status = Number(e.status) || 500;
      // A full contributions store (507) and the visitors' spent Drive budget (503) are said in one line: every retry would print a stack.
      if (e.code === 'STORE_FULL' || e.code === 'CONSENT_OUTDATED' || e.code === 'BUSY' || e.code === 'LAB_KEEP_ON_DEVICE') console.warn(`[${requestId}] ${e.message}`);
      else if (status >= 500) console.error(`[${requestId}]`, e.stack || e.message);
      return json(res, status, {
        error: {
          code: e.code || 'SERVER_ERROR',
          message: status >= 500 && !e.code ? 'Server error' : e.message,
          // Its descriptor, for the interface language (server/messages.mjs).
          ...(e.messageMsg && (status < 500 || e.code) ? { messageMsg: e.messageMsg } : {}),
          ...(e.details ? { details: e.details } : {}),
        },
      }, e.headers?.['retry-after'] ? { 'retry-after': e.headers['retry-after'] } : {});
    }
  });
  /** Proposals being applied, saves being written and saves whose outcome is still unknown; whether the app is stopping. */
  const writingNow = () => {
    let applying = 0;
    try {
      applying = store.db.prepare("SELECT count(*) n FROM ai_proposals WHERE status = 'applying'").get().n;
    } catch {
      /* No assistant tables (tests). */
    }
    return {
      applying,
      inFlight: store.writesInFlight ?? 0,
      unconfirmed: store.unconfirmedCount(),
      draining: !!store.draining,
      // The AI's tool calls running in the assistant's worker (they may be drafting a proposal).
      ...(assistant?.mode === 'worker' ? { aiCalls: assistant.inFlight() } : {}),
    };
  };
  /**
   * Before the process stops (a deploy, a restart): no new saves or applies, and those in
   * progress finish (up to `ms`), so none is cut off between Google and the app's copy.
   */
  const drain = async (ms = 100_000) => {
    store.draining = true;
    const until = Date.now() + ms;
    for (;;) {
      const w = writingNow();
      if (!w.applying && !w.inFlight && !w.aiCalls) return true;
      if (Date.now() > until) return false;
      await new Promise(resolve => setTimeout(resolve, 250));
    }
  };
  const ready = options.skipInitialSync
    ? Promise.resolve(store.syncStatus)
    : new Promise(resolve => setImmediate(resolve))
        .then(() => store.sync())
        .then(() => store.recoverPending())
        .catch(e => {
          console.error('Initial sync failed:', e.message);
          return store.syncStatus;
        })
        .finally(() => store.outbox.kick());
  // After a restart the first pages find Inicio's summaries and alerts, the issues and the suggested
  // edits done already (in the worker: nobody waits for them).
  const warmed =
    checks.mode === 'worker'
      ? ready.then(() => {
          if (store.closed) return;
          const said = e => store.closed || e.code === 'WORKER_CLOSED' || console.error('Checks:', e.message);
          return Promise.all([
            freshSummary(store, { signedIn: true }).catch(said),
            freshAlerts(store).catch(said),
            freshIssues(store).catch(said),
            allSuggestions(store).catch(said),
          ]);
        })
      : ready;
  let startSettled = false;
  // The lab's copies (LOCAL_MODE, started with --expose-gc: tools/lab/dev-app.sh): the start's garbage (the
  // first sync's whole-sheet copies, some 1 GB, and the copies of the warm-up's answers) is collected as soon as
  // that work is done, instead of whenever V8 gets to it, so an idle copy is small within a minute of its start.
  // "last-resort": a full collection that also hands the freed pages back at once (a plain one keeps them pooled
  // for a while); some 0.1–0.3 s, twice per start. The checks' worker, which kept what the warm-up read (some
  // 0.5 GB), stops at once too; the next check starts another.
  const gc = config.localMode && typeof globalThis.gc === 'function' ? globalThis.gc : null;
  if (gc) {
    const collect = () => store.closed || gc({ type: 'major', execution: 'sync', flavor: 'last-resort' });
    ready.then(collect);
    const settle = () => {
      if (store.closed) return;
      checks.release?.();
      collect();
    };
    warmed.then(settle, settle);
  }
  warmed.finally(() => (startSettled = true)).catch(() => {});
  // Saves kept while Google did not answer (before a restart too): written once it does.
  store.outbox.start(config.outboxCheckMs ?? undefined);
  const interval =
    config.syncIntervalMs > 0
      ? setInterval(() => {
          // A busy workbook is asked once a minute (server/workbook-health.mjs), not read whole.
          if (store.sheets.health?.state === 'busy') return;
          store.sync().catch(e => console.error('Scheduled sync failed:', e.message));
        }, config.syncIntervalMs)
      : null;
  interval?.unref();
  return {
    server,
    store,
    ready,
    drain,
    writingNow,
    // tests: the background iNaturalist lookups (idle() before closing)
    speciesPhotos,
    /** Visitors' photos for the server's identifier (null when ANON_SERVER_IDENTIFY is off). */
    visitorIdentify,
    /** Public Wings Gallery AI Identifier handler (null when PUBLIC_AIID=0). */
    publicAiId,
    listen: async (port = config.port, host = config.host) => {
      // The open login on loopback only, whatever address the caller gives here.
      if (config.labOpenLogin && !LOOPBACK.test(String(host ?? '')))
        throw Object.assign(new Error(`ITHOMIINI_LAB_OPEN_LOGIN is for the lab only: APP_HOST ${host} is not a loopback address`), { code: 'LAB_OPEN_LOGIN_REFUSED' });
      if (t3Bridge && config.t3.proxyPort && !t3Proxy)
        t3Proxy = await t3Bridge.listen(config.t3.proxyPort).then(
          proxy => (console.log(`T3 Code (${config.t3.local}) with the bridge on 127.0.0.1:${config.t3.proxyPort}`), proxy),
          e => console.error('T3 proxy:', e.message),
        );
      return new Promise(resolve => server.listen(port, host, () => resolve(server.address())));
    },
    close: async () => {
      if (interval) clearInterval(interval);
      eventLoop.stop();
      if (t3Proxy) {
        t3Proxy.closeAllConnections();
        await new Promise(resolve => t3Proxy.close(resolve));
      }
      t3Bridge?.close();
      visitorIdentify?.close();
      publicAiId?.close();
      assistant?.close?.();
      whatsapp?.relay.close();
      checks.close();
      search.close();
      clearTimeout(readingsStart);
      dailyWikiloc?.stop();
      readings.close?.();
      sexCheck.close?.();
      // A page's wait for news (wait=1, up to 25 s) would hold the stop until the 5 s limit: what is
      // still open after a second is cut (the pages ask again, as after any restart).
      const closed = new Promise(resolve => server.close(resolve));
      const cut = setTimeout(() => server.closeAllConnections(), 1000);
      await closed;
      clearTimeout(cut);
      store.close();
    },
  };
}

/** The version T3 runs (its own description), asked at most every 30 s; null when it does not answer. */
const t3Versions = new Map();
async function t3Version(t3) {
  const known = t3Versions.get(t3.local);
  if (known && Date.now() - known.at < 30_000) return known.version;
  const running = await t3Admin({ home: t3.home, local: t3.local }).describe();
  const version = running?.serverVersion ?? null;
  t3Versions.set(t3.local, { at: Date.now(), version });
  return version;
}

/** The id of T3's environment (its chats' addresses start with it), read once it exists. */
const t3Environments = new Map();
function t3EnvironmentId(t3) {
  if (!t3?.home) return null;
  if (t3Environments.has(t3.home)) return t3Environments.get(t3.home);
  let id = null;
  try {
    id = readFileSync(join(t3.home, 'userdata', 'environment-id'), 'utf8').trim();
  } catch {
    return null;
  }
  if (!/^[0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12}$/i.test(id)) return null;
  t3Environments.set(t3.home, id);
  return id;
}

/**
 * The Rename Photos app's built files (`root`: rename-app/, config.renameAppRoot for tests), for the
 * frame of the «Fotos» tab: only this site may frame them, its reader runs WebAssembly
 * in workers, and its other reader (Gemini, with the person's own key) calls Google.
 */
function serveRenameApp(req, res, path, root = renameAppRoot) {
  if (req.method !== 'GET' && req.method !== 'HEAD') throw fail('METHOD_NOT_ALLOWED', 'Method not allowed', 405);
  const clean = decodeURIComponent(path).replace(/^\/+/, '');
  const file = resolve(root, clean || 'index.html');
  if ((!file.startsWith(root + '/') && file !== root) || !existsSync(file) || !statSync(file).isFile()) throw fail('NOT_FOUND', 'File not found', 404);
  const type = { ...mime, '.wasm': 'application/wasm', '.onnx': 'application/octet-stream' }[extname(file)] || 'application/octet-stream';
  res.writeHead(200, {
    'content-type': type,
    'content-length': statSync(file).size,
    'x-content-type-options': 'nosniff',
    'content-security-policy':
      "default-src 'self'; object-src 'none'; base-uri 'self'; frame-ancestors 'self'; img-src 'self' data: blob:; connect-src 'self' https://generativelanguage.googleapis.com; font-src 'self' data:; style-src 'self' 'unsafe-inline'; script-src 'self' 'wasm-unsafe-eval'; worker-src 'self' blob:",
    // Built scripts carry a content hash in their name; the reader's models change with a new build's page.
    'cache-control': file.endsWith('index.html') ? 'no-cache' : /^assets\//.test(clean) ? 'public, max-age=31536000, immutable' : 'public, max-age=86400',
  });
  if (req.method === 'HEAD') return res.end();
  createReadStream(file).pipe(res);
}

const indexCache = new Map();
/** Reads index.html and injects `<base href="${home}" />` so relative assets and API calls resolve from deep SPA routes. */
function indexHtml(file, home) {
  const { mtimeMs, size } = statSync(file);
  const key = `${file}\0${home}`;
  const cached = indexCache.get(key);
  if (cached && cached.mtimeMs === mtimeMs && cached.size === size) return cached;
  const raw = readFileSync(file, 'utf8');
  const html = /<base\b/i.test(raw)
    ? raw
    : /<head\b[^>]*>/i.test(raw)
      ? raw.replace(/<head\b[^>]*>/i, match => `${match}\n    <base href="${home}" />`)
      : raw;
  const buf = Buffer.from(html, 'utf8');
  const entry = { mtimeMs, size, buf, br: null };
  if (indexCache.size > 32) indexCache.clear();
  indexCache.set(key, entry);
  return entry;
}

/**
 * The built page from `root` (web/; config.webRoot for tests). `channels`: Stable and Lab share this address, so the
 * files whose name stays the same from one build to the other are never kept by a cache.
 */
function serveStatic(req, res, path, base, frameSrc = '', root = webRoot, channels = false) {
  if (req.method !== 'GET' && req.method !== 'HEAD') throw fail('METHOD_NOT_ALLOWED', 'Method not allowed', 405);
  const clean = decodePart(path).replace(/^\/+/, ''),
    target = resolve(root, clean || 'index.html');
  if (!target.startsWith(root + '/') && target !== root) throw fail('NOT_FOUND', 'File not found', 404);
  const found = existsSync(target) && statSync(target).isFile();
  const { pathname, search } = new URL(req.url, 'http://localhost');
  const home = base === '/' ? '/' : `${base}/`;
  // The base without its trailing slash (e.g. /ithomiini -> /ithomiini/).
  if (base !== '/' && pathname === base) {
    res.writeHead(302, { location: `${home}${search}` });
    return res.end();
  }
  // A missing script, style, icon, font or any file with an extension is a 404,
  // never the SPA shell: served as HTML it broke the page instead of letting it reload.
  if (!found && (/(^|\/)(assets|icons|fonts)\//.test(clean) || /\.[a-z0-9]+$/i.test(clean)))
    throw fail('NOT_FOUND', 'File not found', 404);
  // Explicit non-HTML Accept headers asking for an unknown route also get 404, not index.html.
  const accept = String(req.headers.accept || '');
  if (!found && accept && !/\btext\/html\b|\*\/\*/i.test(accept))
    throw fail('NOT_FOUND', 'File not found', 404);
  const indexFile = join(root, 'index.html');
  const file = found ? target : indexFile;
  if (!existsSync(file)) throw fail('NOT_FOUND', 'Frontend is not built', 404);
  const csp = `default-src 'self'; object-src 'none'; base-uri 'self'; frame-ancestors 'none'; img-src 'self' data: blob: https:; connect-src 'self'; font-src 'self'; style-src 'self' 'unsafe-inline'; script-src 'self' 'wasm-unsafe-eval'; worker-src 'self'; frame-src 'self'${frameSrc ? ` ${frameSrc}` : ''}`;
  if (file === indexFile) {
    const page = indexHtml(file, home);
    const br = accepts(req, 'br') && page.buf.length >= 1024;
    if (br && !page.br) {
      page.br = brotliCompressSync(page.buf, {
        params: { [zlib.BROTLI_PARAM_QUALITY]: 4, [zlib.BROTLI_PARAM_SIZE_HINT]: page.buf.length },
      });
    }
    const body = br ? page.br : page.buf;
    res.writeHead(200, {
      'content-type': mime['.html'],
      'content-length': body.length,
      vary: channels ? 'Cookie, Accept-Encoding' : 'accept-encoding',
      ...(br ? { 'content-encoding': 'br' } : {}),
      'x-content-type-options': 'nosniff',
      'content-security-policy': csp,
      'cache-control': channels ? 'no-store' : 'no-cache',
    });
    if (req.method === 'HEAD') return res.end();
    return res.end(body);
  }
  // Scripts, styles and fonts come with a copy compressed at brotli's highest level beside them (the
  // build makes it: frontend/vite.config.ts), a fifth smaller than what the proxy compresses on the fly.
  const compressed = existsSync(`${file}.br`);
  const br = compressed && accepts(req, 'br');
  const perChannel = channels && /^(sw\.js|version\.json)$/.test(clean);
  // Fonts, pictures and the other files whose name does not change with their content: after their hour the browser
  // asks again by tag, and an unchanged one is not sent.
  const { size, mtimeMs } = statSync(file);
  const etag = `"${size.toString(36)}-${Math.floor(mtimeMs).toString(36)}${br ? '-br' : ''}"`;
  const cacheControl = /(index\.html|\.webmanifest)$/.test(file)
    ? 'no-cache'
    : found && /^(assets|icons)\//.test(clean)
      ? 'public, max-age=31536000, immutable'
      : 'public, max-age=3600';
  if (!perChannel && hasTag(req, etag)) {
    res.writeHead(304, { etag, 'cache-control': cacheControl, ...(compressed ? { vary: 'accept-encoding' } : {}) });
    return res.end();
  }
  res.writeHead(200, {
    ...(perChannel ? {} : { etag }),
    'content-type': mime[extname(file)] || 'application/octet-stream',
    ...(perChannel ? { vary: 'Cookie, Accept-Encoding' } : compressed ? { vary: 'accept-encoding' } : {}),
    ...(br ? { 'content-encoding': 'br', 'content-length': statSync(`${file}.br`).size } : {}),
    'x-content-type-options': 'nosniff',
    // 'wasm-unsafe-eval': WebAssembly only (not JS eval), for the sex estimate of Monitoreo → Dudas (onnxruntime-web).
    'content-security-policy': csp,
    // Built scripts and styles, and the app's icons, carry a content hash in their name: a new build or
    // icon gets new names. The manifest is checked each time: installed apps compare it to update their icon.
    'cache-control': perChannel ? 'no-store' : cacheControl,
  });
  if (req.method === 'HEAD') return res.end();
  createReadStream(br ? `${file}.br` : file).pipe(res);
}
function relatedRecords(store, record) {
  const identityField =
    /^(CAM_ID(?:_.*)?|Insectary_ID|FieldMark_ID|Tube_(?:[1-5]_)?id|CLUTCH NUMBER|Clutch_No\.|Female|Male|Mother ID|Father ID|female Id|male Id|male_ID|female_ID)$/i;
  const normalize = value =>
    String(value ?? '')
      .trim()
      .toUpperCase();
  const ids = [
    ...new Set(
      Object.entries(record.values)
        .filter(
          ([key, value]) =>
            identityField.test(key) &&
            value != null &&
            normalize(value).length >= 2 &&
            !['NA', 'N/A'].includes(normalize(value)),
        )
        .map(([, value]) => normalize(value)),
    ),
  ].slice(0, 8);
  const seen = new Set([record.id]),
    related = [];
  for (const value of ids) {
    for (const hit of store.searchRecords({ q: value, limit: 150 }).records) {
      const exact = Object.entries(hit.values).some(
        ([key, candidate]) => identityField.test(key) && normalize(candidate) === value,
      );
      if (exact && !seen.has(hit.id)) {
        seen.add(hit.id);
        related.push(hit);
      }
      if (related.length >= 30) return related;
    }
  }
  return related;
}
function addEvent(store, body, user) {
  if (typeof body.kind !== 'string' || !body.kind.trim()) throw fail('INVALID_EVENT', 'Event kind required');
  const old = store.db.prepare('SELECT * FROM events WHERE request_id=?').get(body.requestId);
  if (old)
    return {
      id: old.id,
      kind: old.kind,
      recordId: old.record_id,
      values: JSON.parse(old.values_json),
      actor: old.actor,
      createdAt: old.created_at,
      source: 'app',
    };
  if (body.recordId && !store.getRecord(body.recordId)) throw fail('RECORD_NOT_FOUND', 'Record not found', 404);
  const id = randomUUID(),
    stamp = now();
  store.db
    .prepare('INSERT INTO events(id,kind,record_id,values_json,actor,created_at,request_id) VALUES(?,?,?,?,?,?,?)')
    .run(id, body.kind, body.recordId || null, JSON.stringify(body.values || {}), user.id, stamp, body.requestId);
  return {
    id,
    kind: body.kind,
    recordId: body.recordId || null,
    values: body.values || {},
    actor: user.id,
    createdAt: stamp,
    source: 'app',
  };
}
const ACTION_TYPES = new Set(['death', 'preservation', 'collection', 'emergence', 'tubes', 'correction', 'edit']);

/**
 * Named record actions from older clients. Every value must be a real sheet
 * column: unknown fields are rejected instead of being kept only in the app.
 * The history source is always "app"; the action type is kept in the reason.
 */
async function domainAction(store, body, user) {
  const type = String(body.type || '').trim();
  if (!ACTION_TYPES.has(type)) throw fail('INVALID_ACTION', `Unknown action type: ${type || '(empty)'}`);
  const reason = body.reason ? `${type}: ${body.reason}` : type;
  if (body.recordId && ['death', 'preservation'].includes(type)) {
    const source = store.getRecord(body.recordId);
    if (!source) throw fail('RECORD_NOT_FOUND', 'Record not found', 404);
    if (source.sheet === 'Collection_data') {
      // Death and preservation cells in Collection_data are formulas reading
      // Insectary_data, so the event is written to the linked insectary row.
      const link = source.values.Insectary_ID;
      const matches = link
        ? store
            .searchRecords({ module: 'Insectary_data', q: String(link), limit: 100 })
            .records.filter(r => r.values.Insectary_ID === link)
        : [];
      if (matches.length !== 1)
        throw fail('IDENTITY_CONFLICT', 'Choose the linked insectary record before recording this event', 409, {
          matches: matches.map(r => ({ id: r.id, row: r.row, label: r.label })),
        });
      const map = {
        Death_date: 'Death_date',
        Death_cause: 'Death_cause',
        Preservation_date: 'Preservation_date',
        Preservation_medium: 'Preservation_medium',
        Preserved_dead_alive: 'Preserved_Dead_Alive',
        Preserved_Dead_Alive: 'Preserved_Dead_Alive',
      };
      const values = {};
      for (const [key, value] of Object.entries(body.values || {})) {
        if (!map[key]) throw fail('INVALID_FIELD', `${key} has no sheet-backed insectary destination`);
        values[map[key]] = value;
      }
      const result = await applyBatch(
        store,
        {
          requestId: body.requestId,
          reason: `${reason} (linked from Collection_data row ${source.row})`,
          edits: [{ id: matches[0].id, values, expectedVersion: body.expectedVersion }],
        },
        user,
      );
      return { ...result, sourceRecordId: source.id };
    }
  }
  const items = Array.isArray(body.records)
    ? body.records
    : [body.recordId ? { id: body.recordId, values: body.values } : { module: body.module, values: body.values }];
  return applyBatch(
    store,
    {
      requestId: body.requestId,
      reason,
      edits: items
        .filter(item => item.id)
        .map(item => ({
          id: item.id,
          values: item.values,
          expectedVersion: item.expectedVersion ?? body.expectedVersion,
        })),
      creates: items
        .filter(item => !item.id)
        .map(item => ({ module: item.module || body.module, values: item.values })),
    },
    user,
  );
}
function optionsFor(store, module, field, q = '', species = '') {
  const mod = moduleMap.get(module);
  if (!mod || !mod.fields.some(f => f.key === field)) throw fail('INVALID_FIELD', 'Known module and field required');
  const rows = store.db
    .prepare('SELECT values_json FROM records WHERE sheet=? AND missing=0 AND observed=1 ORDER BY row_num DESC')
    .all(module);
  const counts = new Map();
  const add = value => {
    if (
      value != null &&
      value !== '' &&
      !['NA', 'N/A'].includes(String(value).trim().toUpperCase()) &&
      String(value).toLowerCase().includes(String(q).toLowerCase())
    )
      counts.set(String(value), (counts.get(String(value)) || 0) + 1);
  };
  for (const row of rows) {
    const values = JSON.parse(row.values_json);
    if (field === 'Subspecies_Form' && species && values.SPECIES !== species) continue;
    add(values[field]);
  }
  const listField = { Identifier: 'Abbr_name', Collector: 'Abbr_name', CAM_ID_insectary: 'InsectaryWild&Reared_CAMid' }[
    field
  ];
  if (listField)
    for (const row of store.db
      .prepare('SELECT values_json FROM records WHERE sheet=? AND missing=0 ORDER BY row_num')
      .all('Lists'))
      add(JSON.parse(row.values_json)[listField]);
  if (field === 'Collection_location')
    for (const row of store.db
      .prepare('SELECT values_json FROM records WHERE sheet=? AND missing=0 ORDER BY row_num')
      .all('Location_data'))
      add(JSON.parse(row.values_json).Collection_location);
  if (field === 'Sex') for (const value of ['male', 'female', 'unknown']) add(value);
  let options = [...counts].map(([value, count]) => ({ value, count }));
  if (field === 'CAM_ID_insectary') {
    const numeric = value => Number(/^CAM(\d+)$/i.exec(String(value))?.[1] ?? -1);
    const last = Math.max(-1, ...rows.map(row => numeric(JSON.parse(row.values_json)[field])));
    options.sort(
      (a, b) =>
        (numeric(a.value) > last ? 0 : 1) - (numeric(b.value) > last ? 0 : 1) || numeric(a.value) - numeric(b.value),
    );
  }
  return options.slice(0, 100);
}
function suggestionsFor(store, module) {
  const mod = moduleMap.get(module);
  if (!mod) throw fail('MODULE_NOT_FOUND', 'Unknown module', 404);
  const recent = store.db
    .prepare(
      'SELECT values_json FROM records WHERE sheet=? AND missing=0 AND observed=1 ORDER BY row_num DESC LIMIT 500',
    )
    .all(module)
    .map(r => JSON.parse(r.values_json));
  const defaults = {
    Collection_data: ['Country', 'Side_Andes', 'Collection_location', 'Transect_section', 'Collector', 'Identifier'],
    Insectary_data: ['Collection_location'],
    SamplingDay_data: ['Location', 'Collectors_initials', 'DataLogger'],
  };
  const values = {};
  for (const key of defaults[module] || []) {
    const latest = recent.find(r => r[key] != null && r[key] !== '');
    if (latest) values[key] = latest[key];
  }
  if (module === 'Insectary_data') values.Insectary_ID = store.suggestInsectaryId();
  if (['Collection_data', 'Insectary_data'].includes(module)) {
    const camIds = store.db
      .prepare('SELECT values_json FROM records WHERE sheet=? AND missing=0 AND observed=1 ORDER BY row_num DESC')
      .all(module)
      .map(r => JSON.parse(r.values_json).CAM_ID);
    const latestCam = camIds.find(id => /^CAM\d+$/i.test(id || ''));
    if (latestCam) {
      const used = new Set(camIds);
      let n = Number(latestCam.slice(3)),
        candidate;
      do {
        candidate = `CAM${String(++n).padStart(latestCam.length - 3, '0')}`;
      } while (used.has(candidate));
      values.CAM_ID = candidate;
    }
  }
  const options = Object.fromEntries(
    mod.fields
      .filter(f =>
        /(?:species|subspecies|location|collector|identifier|CAM_ID_insectary|rainfall|cloud_cover|sex|medium|purpose|stock|cage)/i.test(
          f.key,
        ),
      )
      .map(f => [f.key, optionsFor(store, module, f.key)]),
  );
  if (['Collection_data', 'Insectary_data'].includes(module)) {
    const recentTube = recent.flatMap(r =>
      Object.entries(r)
        .filter(([k, v]) => /^Tube_[1-5]_id$/.test(k) && /^FS\d+$/i.test(v || ''))
        .map(([, v]) => v),
    )[0];
    if (recentTube) {
      const used = new Set();
      for (const sheet of ['Collection_data', 'Insectary_data'])
        for (const row of store.db
          .prepare('SELECT values_json FROM records WHERE sheet=? AND missing=0 AND observed=1')
          .all(sheet))
          for (const [k, v] of Object.entries(JSON.parse(row.values_json)))
            if (/^Tube_[1-5]_id$/.test(k) && /^FS\d+$/i.test(v || '')) used.add(v);
      let n = Number(recentTube.slice(2));
      const tubeIds = [];
      while (tubeIds.length < 100) {
        const candidate = `FS${String(++n).padStart(recentTube.length - 2, '0')}`;
        if (!used.has(candidate)) tubeIds.push(candidate);
      }
      options.tubeIds = tubeIds;
      for (const field of mod.fields.filter(f => /^Tube_[1-5]_id$/.test(f.key))) options[field.key] = tubeIds;
    }
  }
  let target = null;
  const identityKey = mod.identityFields.find(key => values[key] != null);
  if (identityKey) {
    const matches = store.db
      .prepare(
        'SELECT * FROM records WHERE sheet=? AND missing=0 AND observed=0 AND json_extract(values_json,?)=? LIMIT 2',
      )
      .all(module, `$.${JSON.stringify(identityKey)}`, values[identityKey]);
    if (matches.length === 1) target = store.hydrate(matches[0]);
  }
  const formulas = target?.formulas || {};
  for (const key of Object.keys(formulas)) if (key !== 'Insectary_ID' && key !== 'CAM_ID') delete values[key];
  return { values, options, readonlyFields: Object.keys(formulas), formulas, targetRow: target?.row || null };
}
function previewImport(store, body, user) {
  const mod = moduleMap.get(body.module);
  if (!mod) throw fail('MODULE_NOT_FOUND', 'Unknown module', 404);
  if (typeof body.csv !== 'string' || body.csv.length > 5_000_000) throw fail('INVALID_CSV', 'CSV must be under 5 MB');
  const data = csvRows(body.csv),
    headers = data.shift() || [],
    errors = [],
    rows = [],
    seen = new Set();
  if (new Set(headers).size !== headers.length)
    errors.push({ row: 1, message: 'CSV header contains duplicate fields' });
  for (const [i, cells] of data.entries()) {
    if (cells.length !== headers.length) {
      errors.push({ row: i + 2, message: 'Column count differs from header' });
      continue;
    }
    const values = {};
    for (let c = 0; c < headers.length; c++) {
      const field = mod.fields.find(f => f.key === headers[c]);
      if (!field) errors.push({ row: i + 2, field: headers[c], message: 'Unknown field' });
      else if (cells[c] !== '') {
        const n = field.type === 'number' ? Number(cells[c]) : null;
        if (field.type === 'number' && !Number.isFinite(n))
          errors.push({ row: i + 2, field: headers[c], message: 'Number is invalid' });
        else if (field.type === 'date') {
          const text = cells[c].trim();
          if (/^\d{4}-\d{2}-\d{2}$/.test(text)) {
            const ms = Date.parse(`${text}T00:00:00Z`);
            if (!Number.isFinite(ms) || new Date(ms).toISOString().slice(0, 10) !== text)
              errors.push({ row: i + 2, field: headers[c], message: 'Date must be a real YYYY-MM-DD date' });
            else values[headers[c]] = (ms - Date.UTC(1899, 11, 30)) / 86_400_000;
          } else if (Number.isFinite(Number(text))) values[headers[c]] = Number(text);
          else errors.push({ row: i + 2, field: headers[c], message: 'Date must be YYYY-MM-DD or a Sheets serial' });
        } else values[headers[c]] = field.type === 'number' ? n : cells[c];
      }
    }
    try {
      validateValues(body.module, values);
    } catch (e) {
      errors.push({ row: i + 2, message: e.message });
    }
    const key = mod.identityFields.find(k => values[k]);
    if (key) {
      const marker = `${key}:${values[key]}`;
      const duplicate = store.db
        .prepare('SELECT 1 FROM records WHERE sheet=? AND missing=0 AND json_extract(values_json,?)=? LIMIT 1')
        .get(mod.id, `$.${JSON.stringify(key)}`, values[key]);
      if (duplicate || seen.has(marker))
        errors.push({ row: i + 2, field: key, message: 'Possible existing identifier; review before import' });
      seen.add(marker);
    }
    if (Object.keys(values).length) rows.push(values);
  }
  const id = randomUUID();
  store.db
    .prepare('INSERT INTO import_previews(id,module,rows_json,errors_json,actor,created_at) VALUES(?,?,?,?,?,?)')
    .run(id, body.module, JSON.stringify(rows), JSON.stringify(errors), user.id, now());
  return { previewId: id, rows: rows.slice(0, 50), rowCount: rows.length, errors };
}
async function applyImport(store, body, user) {
  const preview = store.db.prepare('SELECT * FROM import_previews WHERE id=?').get(body.previewId);
  if (!preview || preview.actor !== user.id) throw fail('PREVIEW_NOT_FOUND', 'Import preview not found', 404);
  if (preview.applied) throw fail('IMPORT_APPLIED', 'Import was already applied', 409);
  const errors = JSON.parse(preview.errors_json);
  if (errors.length) throw fail('IMPORT_INVALID', 'Import has validation errors', 409, { errors });
  const rows = JSON.parse(preview.rows_json),
    results = [];
  for (let i = 0; i < rows.length; i++) {
    try {
      results.push(
        await store.createRecord(
          { module: preview.module, values: rows[i], requestId: `${body.requestId}:${i}`, reason: 'CSV import' },
          user,
          'import',
        ),
      );
    } catch (e) {
      if (results.length)
        throw fail('PARTIAL_IMPORT', 'Some rows were saved; review them before retrying', 409, {
          applied: results.map(x => ({ recordId: x.record?.id, actionId: x.action?.id, status: x.status })),
          failedIndex: i,
          cause: e.code || 'ERROR',
        });
      throw e;
    }
  }
  store.db.prepare('UPDATE import_previews SET applied=1 WHERE id=?').run(preview.id);
  return { created: results.length, records: results.map(r => r.record), status: 'verified' };
}
function listAttachments(store, recordId) {
  const rows = recordId
    ? store.db.prepare('SELECT * FROM attachments WHERE record_id=? ORDER BY created_at DESC').all(recordId)
    : store.db.prepare('SELECT * FROM attachments ORDER BY created_at DESC LIMIT 100').all();
  return rows.map(r => ({
    id: r.id,
    recordId: r.record_id,
    name: r.name,
    mimeType: r.mime_type,
    size: r.data.length,
    createdBy: r.created_by,
    createdAt: r.created_at,
  }));
}
function addAttachment(store, body, user) {
  if (body.recordId && !store.getRecord(body.recordId)) throw fail('RECORD_NOT_FOUND', 'Record not found', 404);
  const allowed = new Set([
    'image/jpeg',
    'image/png',
    'image/webp',
    'application/pdf',
    'audio/mpeg',
    'audio/mp4',
    'audio/webm',
    'audio/ogg',
    'text/plain',
  ]);
  if (!allowed.has(body.mimeType)) throw fail('INVALID_MIME', 'File type is not supported');
  if (
    typeof body.dataBase64 !== 'string' ||
    body.dataBase64.length > 14_000_000 ||
    !/^[-A-Za-z0-9+/=\s]+$/.test(body.dataBase64)
  )
    throw fail('INVALID_ATTACHMENT', 'Invalid attachment data');
  const data = Buffer.from(body.dataBase64, 'base64');
  if (!data.length || data.length > 10 * 1024 * 1024)
    throw fail('INVALID_ATTACHMENT', 'Attachment must be under 10 MB');
  const name = String(body.name || 'attachment')
      .replace(/[\\/\0\r\n]/g, '_')
      .slice(0, 160),
    id = randomUUID(),
    stamp = now();
  store.db
    .prepare('INSERT INTO attachments VALUES(?,?,?,?,?,?,?)')
    .run(id, body.recordId || null, name, body.mimeType, data, user.id, stamp);
  return {
    id,
    recordId: body.recordId || null,
    name,
    mimeType: body.mimeType,
    size: data.length,
    createdBy: user.id,
    createdAt: stamp,
  };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const app = await createApp(configFromEnv());
  // systemd stops the app with SIGTERM (deploy/ithomiini.service gives it TimeoutStopSec): saves
  // in progress finish first, new ones are refused with "restarting".
  let stopping = false;
  const stop = async signal => {
    if (stopping) return;
    stopping = true;
    const before = app.writingNow();
    if (before.applying || before.inFlight) console.log(`${signal}: waiting for saves in progress`, JSON.stringify(before));
    const drained = await app.drain();
    if (!drained) console.error(`${signal}: saves still in progress after the wait; stopping anyway`, JSON.stringify(app.writingNow()));
    await Promise.race([app.close().catch(e => console.error('Close:', e.message)), new Promise(resolve => setTimeout(resolve, 5000))]);
    process.exit(0);
  };
  process.once('SIGTERM', () => stop('SIGTERM'));
  process.once('SIGINT', () => stop('SIGINT'));
  const address = await app.listen();
  // The port it got (APP_PORT=0), for whoever started it: written whole or not at all.
  if (process.env.APP_PORT_FILE) {
    const tmp = `${process.env.APP_PORT_FILE}.${process.pid}.tmp`;
    writeFileSync(tmp, `${address.port}\n`);
    renameSync(tmp, process.env.APP_PORT_FILE);
  }
  console.log(
    `Ithomiini app listening on ${address.address}:${address.port}${app.store.config.basePath || '/ithomiini'}`,
  );
}
