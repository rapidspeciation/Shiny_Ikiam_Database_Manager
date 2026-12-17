// Public HF Space-compatible AI Identifier endpoints for Shiny_Ikiam_Wings_Gallery
// (`/api/public/ai-id/health`, `/status`, `/metadata`, `/predict_raw`).
//
// Zero extra model RAM: every prediction goes through the app's single existing identifier queue
// (server/identifier.mjs, priority 1 — always behind signed-in team identifications at priority 0,
// ahead of background scans at priority 2).
//
// Abuse protection & failover:
// - Strict CORS origin allowlist (default: https://rapidspeciation.github.io; never wildcard, never credentials).
// - Per-IP rate limits (AddressLimiter from server/public-reads.mjs): 30 predict/min & 300 status/min by default.
// - Tight queue + upload cap (`maxWaiting`, default 4): immediately returns 503 BUSY so clients with a fallback
//   backend fail over cleanly instead of piling up uploads or requests on claudeclaw.
// - Strict multipart bounds (single image, <= 10 MB, JPEG/PNG/WebP magic bytes, upload timeout, client-abort cancellation).
// - Privacy: zero DB writes, zero stored photos, zero logged photo contents; temp files are always unlinked after the
//   worker settles.
// - Fast gzip (level 1) on /predict_raw responses when the client accepts gzip (~300 KB wire size, < 10 ms).

import { createHash, randomUUID } from 'node:crypto';
import { existsSync, mkdirSync, readFileSync, rmSync, statSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { promisify } from 'node:util';
import { gzip } from 'node:zlib';
import { immatureIdBlock, isImmatureIdEnabled } from './identify-photos.mjs';
import { IMMATURE_MODELS, IMMATURE_VERSION } from './offline-id.mjs';
import { AddressLimiter } from './public-reads.mjs';

const gzipAsync = promisify(gzip);

export const DEFAULT_ALLOWED_ORIGINS = ['https://rapidspeciation.github.io'];
export const MODEL_NAME = 'Slot 1 Option A (BioCLIP-2.5-H + DINOv2-S + DINOv3-S, INT8 head, V3-11 Beta)';
export const ATTRIBUTION = 'Built with DINOv3.';
export const PIPELINE_REVISION = 'slot1-option-a-20261204';
export const BETA_METHOD = 'v3_11_beta_slot1';
export const LIFESTAGE_VERSION = 'lifestage-cs6t-20261014';
export const LIFESTAGE_SHA256 = 'ec5b19fd8723d4cded4406f6a732c6e970ede618913c71fa876a2c23c50d07c8';
export const W1C_ATTN_FP32_BYTES = 87508340;
export const W1C_ATTN_FP32_SHA256 = 'd6ede58be6f823cc617fddf6bea1a2b3351296fe2959f11f67438675241c7c45';
export const IMMATURE_MODEL_VERSION = IMMATURE_VERSION;
const IMMATURE_WORKER_MODELS = IMMATURE_MODELS.filter(m => m.role !== 'immature-lifestage');
const ATTN_RECROP_KILL_SWITCH = new Set(['0', 'false', 'off', 'no']);

/** Server kill-switch env var: ATTN_RECROP in {"0", "false", "off", "no"} (case-insensitive) disables fallback attention recrop. */
export function isAttnRecropEnabled(env = process.env) {
  const raw = env?.ATTN_RECROP;
  if (raw === undefined || raw === null) return true;
  return !ATTN_RECROP_KILL_SWITCH.has(String(raw).trim().toLowerCase());
}

const DEFAULT_MAX_FILE_BYTES = 10 * 1024 * 1024;
const MULTIPART_OVERHEAD_BYTES = 64 * 1024;
const MAX_MULTIPART_PARTS = 10;
const MAX_HEADER_BYTES = 8 * 1024;
const MAX_FIELD_BYTES = 4 * 1024;
const UPLOAD_TIMEOUT_MS = 15_000;
const JOB_TTL_MS = 120_000;
const MAX_JOBS = 500;
const LEAF_MERGES_PATH = new URL('../tools/identifier/leaf_merges_6fa6ab78.json', import.meta.url).pathname;

const httpErr = (status, code, message, headers = {}) => Object.assign(new Error(message), { status, code, headers });

/** Parse a list/CSV of allowed CORS origins. Rejects wildcards and non-http(s) URLs. */
export function normalizeAllowedOrigins(origins = DEFAULT_ALLOWED_ORIGINS) {
  const raw = Array.isArray(origins)
    ? origins
    : String(origins ?? '')
        .split(',')
        .map(s => s.trim())
        .filter(Boolean);
  const out = new Set();
  for (const item of raw) {
    if (!item || item === '*') continue;
    try {
      const u = new URL(item);
      if ((u.protocol === 'https:' || u.protocol === 'http:') && u.origin !== 'null') out.add(u.origin);
    } catch {
      // ignore malformed origin entries
    }
  }
  return out;
}

/** Whether Accept-Encoding permits gzip (respects gzip;q=0 and wildcard *;q>0). */
export function acceptsGzip(header) {
  const q = {};
  for (const part of String(header || '').toLowerCase().split(',')) {
    const [rawToken, ...params] = part.trim().split(';');
    const token = rawToken.trim();
    if (!token) continue;
    const qp = params.map(p => p.trim()).find(p => p.startsWith('q='));
    const val = qp ? Number(qp.slice(2)) : 1;
    q[token] = Number.isFinite(val) ? val : 0;
  }
  return (q.gzip ?? q['*'] ?? 0) > 0;
}

/** Validate JPEG, PNG, or WebP magic bytes; returns file extension or null. */
export function detectImageExt(buf) {
  if (!Buffer.isBuffer(buf) || buf.length < 12) return null;
  if (buf[0] === 0xff && buf[1] === 0xd8 && buf[2] === 0xff) return '.jpg';
  if (
    buf[0] === 0x89 &&
    buf[1] === 0x50 &&
    buf[2] === 0x4e &&
    buf[3] === 0x47 &&
    buf[4] === 0x0d &&
    buf[5] === 0x0a &&
    buf[6] === 0x1a &&
    buf[7] === 0x0a
  )
    return '.png';
  if (buf.subarray(0, 4).toString('ascii') === 'RIFF' && buf.subarray(8, 12).toString('ascii') === 'WEBP') return '.webp';
  return null;
}

function sanitizeFilename(raw, fallbackExt) {
  const base = String(raw || '')
    .replace(/\\/g, '/')
    .split('/')
    .pop()
    .replace(/[\u0000-\u001f\u007f<>:"|?*]/g, '_')
    .trim()
    .slice(0, 180);
  return base || `image${fallbackExt}`;
}

function parseBoundary(contentType) {
  const ct = String(contentType || '');
  if (!/^multipart\/form-data\b/i.test(ct)) return null;
  const m = /;\s*boundary=(?:"([^"]+)"|([^\s;]+))/i.exec(ct);
  const boundary = m?.[1] ?? m?.[2] ?? '';
  if (!boundary || boundary.length > 70 || /[\r\n]/.test(boundary)) return null;
  return boundary;
}

function parseDisposition(line) {
  const nameMatch = /;\s*name=(?:"([^"]*)"|([^\s;]+))/i.exec(line);
  const name = nameMatch ? (nameMatch[1] ?? nameMatch[2]) : null;
  let filename = null;
  const fnStar = /;\s*filename\*=(?:UTF-8''|utf-8'')([^;\s]+)/i.exec(line);
  if (fnStar) {
    try {
      filename = decodeURIComponent(fnStar[1]);
    } catch {
      filename = fnStar[1];
    }
  } else {
    const fnMatch = /;\s*filename="([^"]*)"/i.exec(line);
    if (fnMatch) filename = fnMatch[1];
  }
  return { name, filename };
}

/** Read request body with strict byte cap, timeout, and client-disconnect awareness. */
function readBoundedBody(req, { maxBytes, timeoutMs = UPLOAD_TIMEOUT_MS }) {
  const contentLength = req.headers['content-length'];
  if (contentLength !== undefined) {
    const n = Number(contentLength);
    if (!Number.isFinite(n) || n < 0) return Promise.reject(httpErr(400, 'INVALID_CONTENT_LENGTH', 'Invalid Content-Length header'));
    if (n > maxBytes) return Promise.reject(httpErr(413, 'PAYLOAD_TOO_LARGE', `Upload exceeds ${Math.round(maxBytes / (1024 * 1024))} MB limit`, { connection: 'close' }));
  }
  return new Promise((resolve, reject) => {
    const chunks = [];
    let total = 0;
    let settled = false;
    const done = (err, value) => {
      if (settled) return;
      settled = true;
      clearTimeout(timer);
      req.off('data', onData);
      req.off('end', onEnd);
      req.off('error', onError);
      req.off('aborted', onAborted);
      if (err) reject(err);
      else resolve(value);
    };
    const timer = setTimeout(() => {
      req.pause();
      done(httpErr(408, 'UPLOAD_TIMEOUT', 'Upload timed out', { connection: 'close' }));
    }, timeoutMs);
    timer.unref?.();
    const onData = chunk => {
      total += chunk.length;
      if (total > maxBytes) {
        req.pause();
        return done(httpErr(413, 'PAYLOAD_TOO_LARGE', `Upload exceeds ${Math.round(maxBytes / (1024 * 1024))} MB limit`, { connection: 'close' }));
      }
      chunks.push(chunk);
    };
    const onEnd = () => done(null, Buffer.concat(chunks, total));
    const onError = e => done(httpErr(400, 'UPLOAD_ERROR', e?.message || 'Upload failed'));
    const onAborted = () => done(httpErr(499, 'CLIENT_ABORTED', 'Client disconnected'));
    req.on('data', onData);
    req.on('end', onEnd);
    req.on('error', onError);
    req.on('aborted', onAborted);
  });
}

/** Parse RFC 7578 multipart/form-data for /predict_raw: single image + optional box, yolo, job fields. */
export function parsePredictRawMultipart(body, boundary, { maxFileBytes = DEFAULT_MAX_FILE_BYTES } = {}) {
  const delim = Buffer.from(`--${boundary}`);
  const crlfDelim = Buffer.from(`\r\n--${boundary}`);
  let pos = 0;
  if (!body.subarray(0, delim.length).equals(delim)) {
    pos = body.indexOf(crlfDelim);
    if (pos >= 0) pos += 2;
  }
  if (pos < 0) {
    throw httpErr(400, 'INVALID_MULTIPART', 'Malformed multipart boundary');
  }
  let image = null;
  const fields = {};
  let parts = 0;

  while (pos >= 0) {
    let cursor = pos + delim.length;
    if (body[cursor] === 0x2d && body[cursor + 1] === 0x2d) break; // closing `--boundary--`
    if (body[cursor] === 0x0d && body[cursor + 1] === 0x0a) cursor += 2;
    else throw httpErr(400, 'INVALID_MULTIPART', 'Malformed multipart delimiter');

    if (++parts > MAX_MULTIPART_PARTS) throw httpErr(400, 'TOO_MANY_PARTS', `At most ${MAX_MULTIPART_PARTS} multipart fields allowed`);

    const headerEnd = body.indexOf('\r\n\r\n', cursor);
    if (headerEnd < 0 || headerEnd - cursor > MAX_HEADER_BYTES) {
      throw httpErr(400, 'INVALID_MULTIPART', 'Malformed or oversized multipart headers');
    }
    const headerText = body.subarray(cursor, headerEnd).toString('utf8');
    const dataStart = headerEnd + 4;
    const nextPos = body.indexOf(crlfDelim, dataStart);
    if (nextPos < 0) throw httpErr(400, 'INVALID_MULTIPART', 'Unterminated multipart part');
    const partData = body.subarray(dataStart, nextPos);

    let disposition = '';
    for (const line of headerText.split('\r\n')) {
      const colon = line.indexOf(':');
      if (colon < 0) continue;
      if (line.slice(0, colon).trim().toLowerCase() === 'content-disposition') {
        disposition = line.slice(colon + 1).trim();
        break;
      }
    }
    const { name, filename } = parseDisposition(disposition);
    if (!name) throw httpErr(400, 'INVALID_MULTIPART', 'Multipart part missing field name');

    if (name === 'images') {
      if (image) throw httpErr(400, 'TOO_MANY_IMAGES', 'Send exactly one image per request');
      if (partData.length === 0) throw httpErr(400, 'INVALID_IMAGE', 'Empty image upload');
      if (partData.length > maxFileBytes) {
        throw httpErr(413, 'IMAGE_TOO_LARGE', `Image exceeds ${Math.round(maxFileBytes / (1024 * 1024))} MB limit`);
      }
      const ext = detectImageExt(partData);
      if (!ext) throw httpErr(400, 'INVALID_IMAGE', 'Image must be a valid JPEG, PNG, or WebP');
      image = { bytes: partData, ext, filename: sanitizeFilename(filename, ext) };
    } else {
      if (partData.length > MAX_FIELD_BYTES) throw httpErr(400, 'FIELD_TOO_LARGE', `Form field "${name}" is too large`);
      fields[name] = partData.toString('utf8');
    }

    pos = nextPos + 2; // advance past leading \r\n onto `--boundary`
  }

  if (!image) throw httpErr(400, 'MISSING_IMAGE', 'Missing required "images" file field');

  const yoloRaw = (fields.yolo ?? '').trim().toLowerCase();
  if (yoloRaw !== '' && yoloRaw !== 'auto' && yoloRaw !== 'off') {
    throw httpErr(400, 'INVALID_YOLO', 'Field "yolo" must be "auto" or "off"');
  }
  const yolo = yoloRaw !== 'off';

  let box = null;
  const boxRaw = (fields.box ?? '').trim();
  if (boxRaw) {
    let parsed;
    try {
      parsed = JSON.parse(boxRaw);
    } catch {
      throw httpErr(400, 'INVALID_BOX', 'Field "box" must be a JSON array [x1,y1,x2,y2]');
    }
    if (!Array.isArray(parsed) || parsed.length !== 4) {
      throw httpErr(400, 'INVALID_BOX', 'Field "box" must be [x1,y1,x2,y2]');
    }
    const nums = parsed.map(Number);
    if (
      !nums.every(v => Number.isFinite(v) && v >= 0 && v <= 1) ||
      nums[0] >= nums[2] ||
      nums[1] >= nums[3]
    ) {
      throw httpErr(400, 'INVALID_BOX', 'Field "box" values must be in [0, 1] with x1 < x2 and y1 < y2');
    }
    box = nums;
  }

  const rawJob = (fields.job ?? '').trim();
  const job = /^[A-Za-z0-9._-]{1,64}$/.test(rawJob) ? rawJob : null;

  return { image, box, yolo, job };
}

/**
 * Compute HF Space-compatible /metadata directly from disk (no Python worker spawn),
 * cached by head metadata + asset file stats. Returns null when Slot 1 Option A files are absent.
 */
export function createMetadataReader(
  identifierDir,
  {
    leafMergesPath = LEAF_MERGES_PATH,
    env = null,
    lifeStageSha256 = LIFESTAGE_SHA256,
    w1cAttnSha256 = W1C_ATTN_FP32_SHA256,
    w1cAttnBytes = W1C_ATTN_FP32_BYTES,
  } = {},
) {
  let memo = null;
  const fileStatId = p => {
    try {
      const s = statSync(p, { bigint: true });
      return s.isFile() ? `${s.dev}:${s.ino}:${s.size}:${s.mtimeNs}:${s.ctimeNs}` : '0';
    } catch {
      return '0';
    }
  };
  return function readMetadata() {
    if (!identifierDir) return null;
    const headMetaPath = join(identifierDir, 'offline', 'head_slot1_v3_26_int8.json');
    const mode = (env ?? process.env).SERVER_CLS_MODE;
    const folder = join(identifierDir, 'server_3m');
    const three = mode === '3m_fp32' || (mode === undefined && existsSync(folder));
    if (!three && mode !== undefined && mode !== 'm3_legacy') return null;
    const headOnnxPath = three ? join(folder, '3m_s1701_manifest.json') : join(identifierDir, 'offline', 'head_slot1_v3_26_mmi.onnx');
    const w1cAttnPath = join(identifierDir, 'onnx', 'w1c_pre384_attn_fp32.onnx');
    const w1cLegacyPath = join(identifierDir, 'onnx', 'w1c_pre384_fp32.onnx');
    const w1dPath = join(identifierDir, 'onnx', 'w1d_pre384_fp32.onnx');
    const wingSegPath = join(identifierDir, 'app', 'assets', 'wing_seg_s2.onnx');
    const lifeStagePath = join(identifierDir, 'app', 'assets', 'lifestage_head.pt');
    let metaStat;
    let onnxStat;
    let w1dStat;
    try {
      metaStat = statSync(headMetaPath, { bigint: true });
      onnxStat = statSync(headOnnxPath, { bigint: true });
      w1dStat = three ? null : statSync(w1dPath, { bigint: true });
    } catch {
      return null;
    }
    const w1cAttnStat = fileStatId(w1cAttnPath);
    const w1cLegacyStat = fileStatId(w1cLegacyPath);
    if (w1cAttnStat === '0' && w1cLegacyStat === '0') return null;
    const hasWingSeg = existsSync(wingSegPath);
    const lifeStageStat = fileStatId(lifeStagePath);
    const curEnv = env ?? process.env;
    const immatureEnabled = isImmatureIdEnabled(curEnv);
    const attnRecropEnabled = isAttnRecropEnabled(curEnv);
    const immStats = IMMATURE_WORKER_MODELS.map(m => {
      try {
        const s = statSync(join(identifierDir, m.path), { bigint: true });
        return s.isFile() ? `${s.dev}:${s.ino}:${s.size}:${s.mtimeNs}:${s.ctimeNs}:${s.size === BigInt(m.bytes) ? 1 : 0}` : '0';
      } catch {
        return '0';
      }
    });
    const key = `${metaStat.dev}:${metaStat.ino}:${metaStat.size}:${metaStat.mtimeNs}:${metaStat.ctimeNs}|${onnxStat.dev}:${onnxStat.ino}:${onnxStat.size}:${onnxStat.mtimeNs}:${onnxStat.ctimeNs}|${w1cAttnStat}|${w1cLegacyStat}|${w1dStat?.size}|${hasWingSeg}|${lifeStageStat}|${lifeStageSha256}|${immatureEnabled}|${attnRecropEnabled}|${w1cAttnBytes}|${w1cAttnSha256}|${immStats.join(',')}`;
    if (memo?.key === key) return memo.value;
    let hasAttnRecrop = false;
    if (attnRecropEnabled && w1cAttnStat !== '0') {
      try {
        const s = statSync(w1cAttnPath);
        if (s.isFile() && s.size === w1cAttnBytes) {
          const got = createHash('sha256').update(readFileSync(w1cAttnPath)).digest('hex');
          hasAttnRecrop = got === w1cAttnSha256;
        }
      } catch {
        hasAttnRecrop = false;
      }
    }
    let hasLifeStage = false;
    if (lifeStageStat !== '0') {
      try {
        const got = createHash('sha256').update(readFileSync(lifeStagePath)).digest('hex');
        hasLifeStage = got === lifeStageSha256;
      } catch {
        hasLifeStage = false;
      }
    }
    const immSizeOk = immatureEnabled && hasLifeStage && immStats.every(x => x.endsWith(':1'));
    let hasImmature = false;
    if (immSizeOk) {
      hasImmature = IMMATURE_WORKER_MODELS.every(m => {
        try {
          const got = createHash('sha256').update(readFileSync(join(identifierDir, m.path))).digest('hex');
          return got === m.sha256;
        } catch {
          return false;
        }
      });
    }

    let rawMetaBuf;
    let meta;
    let merges = {};
    try {
      rawMetaBuf = readFileSync(headMetaPath);
      meta = JSON.parse(rawMetaBuf.toString('utf8'));
      if (existsSync(leafMergesPath)) {
        const mdoc = JSON.parse(readFileSync(leafMergesPath, 'utf8'));
        if (mdoc?.merges && typeof mdoc.merges === 'object') merges = mdoc.merges;
      }
    } catch {
      return null;
    }
    const headMetaSha256 = createHash('sha256').update(rawMetaBuf).digest('hex');
    const rawLeaves = Array.isArray(meta.leaves) ? meta.leaves : [];
    const rawSpecies = Array.isArray(meta.species) ? meta.species : [];
    const rawLeaf2sp = Array.isArray(meta.leaf2sp) ? meta.leaf2sp : [];
    const rawIndex = new Map(rawLeaves.map((lf, i) => [lf, i]));
    const displayLeaves = new Set();
    const displaySpecies = new Set();
    const displayGenera = new Set();
    for (let i = 0; i < rawLeaves.length; i++) {
      const lf = rawLeaves[i];
      const target = Object.hasOwn(merges, lf) ? merges[lf] : lf;
      if (displayLeaves.has(target)) continue;
      displayLeaves.add(target);
      const orig = rawIndex.get(target);
      const sp = orig !== undefined ? rawSpecies[rawLeaf2sp[orig]] : target.split(' ').slice(0, 2).join(' ');
      if (sp) {
        displaySpecies.add(sp);
        displayGenera.add(sp.split(' ')[0]);
      }
    }

    const cal = meta.v3_11_beta_display_cal;
    const spCal = cal?.species_slot1_frozen;
    const geCal = cal?.genus_slot1_frozen;
    const betaCalibration =
      spCal && geCal
        ? {
            method: BETA_METHOD,
            species: { a: Number(spCal.a), b: Number(spCal.b), c: Number(spCal.c) },
            genus: { a: Number(geCal.a), b: Number(geCal.b), c: Number(geCal.c) },
          }
        : null;

    const value = {
      mock: false,
      model: MODEL_NAME,
      attribution: ATTRIBUTION,
      feat_dim: 1024,
      n_leaves: displayLeaves.size,
      n_species: displaySpecies.size,
      n_genera: displayGenera.size,
      wing_seg: hasWingSeg,
      wing_detector: hasWingSeg ? 'wings-v5n-s2' : null,
      wing_detector_imgsz: hasWingSeg ? 640 : null,
      sex_prediction: false,
      sex_head_version: null,
      life_stage: hasLifeStage,
      life_stage_version: hasLifeStage ? LIFESTAGE_VERSION : null,
      immature_id: hasImmature,
      immature_model_version: hasImmature ? IMMATURE_MODEL_VERSION : null,
      attn_recrop: hasAttnRecrop,
      no_detection_crop: 'centre_90_percent',
      pipeline_revision: PIPELINE_REVISION,
      head_sha256: meta.onnx_head_mmi_sha256 ?? null,
      head_meta_sha256: headMetaSha256,
      beta_calibration: betaCalibration,
      leaf_distribution_complete: true,
      leaf_merges_count: Object.keys(merges).length,
    };
    if (three) {
      try {
        const bytes = readFileSync(headOnnxPath);
        const digest = createHash('sha256').update(bytes).digest('hex');
        if (digest !== 'c2c985e9e994e164b3f1041d789285698c770edbce56efbb3c25802b41a43f41') return null;
        const spec = JSON.parse(bytes);
        if (headMetaSha256 !== spec.shared_sha256['head_slot1_v3_26_int8.json']) return null;
        if (!Object.values(spec.files).every(file => statSync(join(folder, file.name)).size === file.bytes)) return null;
        const [a, b, c] = spec.beta;
        Object.assign(value, {
          model: 'BioCLIP 2.5-H + DINOv2-S/14 + DINOv2-L/14-reg4 LoRA',
          attribution: 'BioCLIP 2.5 and DINOv2',
          head: '3m_bio_d2s_d2l_eq_s1701',
          pipeline_revision: '3m-fp32-s1701-20261217',
          head_sha256: digest,
          head_meta_sha256: digest,
          classifier_files: spec.files,
          beta_calibration: { method: 'smooth_beta_3m_s1701', species: { a, b, c }, genus: { a: 1, b: 1, c: 0 } },
        });
      } catch {
        return null;
      }
    }
    memo = { key, value };
    return value;
  };
}

/**
 * Create the public AI-ID HTTP route handler for `/api/public/ai-id/*`.
 * Reuses the app's single `identifier` (server/identifier.mjs) at priority 1.
 */
export function createPublicAiId({
  identifier = null,
  identifierDir = null,
  scratch = join(tmpdir(), 'ithomiini-public-ai-id'),
  allowedOrigins = DEFAULT_ALLOWED_ORIGINS,
  maxWaiting = 4,
  perMinute = 30,
  statusPerMinute = 300,
  maxFileBytes = DEFAULT_MAX_FILE_BYTES,
  timeoutMs = 45_000,
  uploadTimeoutMs = UPLOAD_TIMEOUT_MS,
  metadataOverride = null,
  lifeStageSha256 = LIFESTAGE_SHA256,
  w1cAttnSha256 = W1C_ATTN_FP32_SHA256,
  w1cAttnBytes = W1C_ATTN_FP32_BYTES,
  now = () => Date.now(),
} = {}) {
  const origins = normalizeAllowedOrigins(allowedOrigins);
  const predictLimiter = new AddressLimiter({ limit: perMinute, windowMs: 60_000, now });
  const statusLimiter = new AddressLimiter({ limit: statusPerMinute, windowMs: 60_000, now });
  const readMetadata = metadataOverride ? () => metadataOverride : createMetadataReader(identifierDir, { lifeStageSha256, w1cAttnSha256, w1cAttnBytes });

  let closed = false;
  let inFlight = 0;
  let uploading = 0;
  const pending = new Set();
  const jobs = new Map();

  function sweepJobs() {
    const t = now();
    for (const [k, v] of jobs) {
      if (t - v.ts > JOB_TTL_MS) jobs.delete(k);
    }
    while (jobs.size > MAX_JOBS) {
      const oldest = jobs.keys().next().value;
      jobs.delete(oldest);
    }
  }

  function jobStageOf(jobId) {
    const entry = jobs.get(jobId);
    if (!entry) return null;
    if (entry.stage === 'done') return 'done';
    const standing = entry.ticket ? identifier?.standing?.(entry.ticket) : null;
    if (standing?.state === 'running') return 'running';
    return entry.stage;
  }

  function queueSnapshot() {
    const q = identifier?.queueStats?.() ?? { active: 0, waiting: 0, waitingHigh: 0, concurrency: 1 };
    const waitingHigh = q.waitingHigh ?? q.waiting ?? 0;
    return { active: q.active, waiting: waitingHigh, concurrency: q.concurrency ?? 1 };
  }

  function isInstalled() {
    return !closed && Boolean(identifier?.status?.().installed);
  }

  /**
   * Busy check caps BOTH queued/running public jobs AND concurrent in-progress upload buffers (`inFlight + uploading`)
   * as well as priority <= 1 waiting jobs (team/visitors), while ignoring rank-2 background scans that public requests
   * run ahead of.
   */
  function isBusy() {
    const q = queueSnapshot();
    return inFlight + uploading >= maxWaiting || q.waiting >= maxWaiting;
  }

  function corsFor(req) {
    const origin = req.headers.origin;
    const allowed = typeof origin === 'string' && origins.has(origin);
    return {
      allowed,
      origin: allowed ? origin : null,
      headers: {
        ...(allowed ? { 'access-control-allow-origin': origin, 'access-control-expose-headers': 'Server-Timing' } : {}),
        vary: 'Origin, Accept-Encoding',
        'cross-origin-resource-policy': 'cross-origin',
        'x-content-type-options': 'nosniff',
        'cache-control': 'no-store',
      },
    };
  }

  function sendJson(req, res, status, value, extraHeaders = {}) {
    if (res.writableEnded || res.destroyed) return;
    const cors = corsFor(req);
    const body = Buffer.from(JSON.stringify(value));
    res.writeHead(status, {
      'content-type': 'application/json; charset=utf-8',
      ...cors.headers,
      'content-length': body.length,
      ...extraHeaders,
    });
    res.end(req.method === 'HEAD' ? undefined : body);
  }

  async function handle(req, res, subpath, url) {
    const method = req.method;

    // CORS preflight
    if (method === 'OPTIONS') {
      const cors = corsFor(req);
      if (!cors.allowed) {
        return sendJson(req, res, 403, { error: { code: 'ORIGIN_FORBIDDEN', message: 'Origin not allowed' } });
      }
      res.writeHead(204, {
        'access-control-allow-origin': cors.origin,
        'access-control-allow-methods': 'GET, POST, OPTIONS',
        'access-control-allow-headers': 'Content-Type, X-Job-Id',
        'access-control-max-age': '600',
        vary: 'Origin',
        'x-content-type-options': 'nosniff',
        'cache-control': 'no-store',
      });
      return res.end();
    }

    if (subpath === '/health' && (method === 'GET' || method === 'HEAD')) {
      try {
        statusLimiter.check(req);
      } catch (e) {
        return sendJson(req, res, e.status || 429, { error: { code: e.code || 'RATE_LIMITED', message: e.message } }, e.headers || {});
      }
      if (!isInstalled()) return sendJson(req, res, 503, { status: 'unavailable', mode: 'unavailable' });
      return sendJson(req, res, 200, { status: 'ok', mode: 'real' });
    }

    if (subpath === '/status' && (method === 'GET' || method === 'HEAD')) {
      try {
        statusLimiter.check(req);
      } catch (e) {
        return sendJson(req, res, e.status || 429, { error: { code: e.code || 'RATE_LIMITED', message: e.message } }, e.headers || {});
      }
      sweepJobs();
      const queue = queueSnapshot();
      const jobParam = url?.searchParams?.get('job') || '';
      const jobStage = jobParam ? jobStageOf(jobParam) : null;
      if (!isInstalled()) {
        return sendJson(req, res, 503, {
          mode: 'unavailable',
          stage: 'unavailable',
          ready: false,
          serving: 'unavailable',
          error: 'Identifier unavailable',
          queue,
          ...(jobParam ? { job: jobStage } : {}),
        });
      }
      if (isBusy()) {
        // Callers polling an ALREADY admitted job get 200 with their live job state (so clients don't treat it as server-down);
        // new callers without a known job get 503 so clients with a fallback backend fail over cleanly.
        if (jobParam && jobStage) {
          return sendJson(req, res, 200, {
            mode: 'real',
            stage: 'busy',
            ready: false,
            serving: 'real',
            error: null,
            queue,
            job: jobStage,
          });
        }
        return sendJson(
          req,
          res,
          503,
          {
            mode: 'real',
            stage: 'busy',
            ready: false,
            serving: 'unavailable',
            error: 'Queue busy',
            queue,
            ...(jobParam ? { job: jobStage } : {}),
          },
          { 'retry-after': '5' },
        );
      }
      return sendJson(req, res, 200, {
        mode: 'real',
        stage: 'ready',
        ready: true,
        serving: 'real',
        error: null,
        queue,
        ...(jobParam ? { job: jobStage } : {}),
      });
    }

    if (subpath === '/metadata' && (method === 'GET' || method === 'HEAD')) {
      try {
        statusLimiter.check(req);
      } catch (e) {
        return sendJson(req, res, e.status || 429, { error: { code: e.code || 'RATE_LIMITED', message: e.message } }, e.headers || {});
      }
      if (!isInstalled()) {
        return sendJson(req, res, 503, { error: { code: 'UNAVAILABLE', message: 'Identifier unavailable' } });
      }
      const meta = readMetadata();
      if (!meta) {
        return sendJson(req, res, 503, { error: { code: 'UNAVAILABLE', message: 'Identifier metadata unavailable' } });
      }
      return sendJson(req, res, 200, meta);
    }

    if (subpath === '/predict_raw' && method === 'POST') {
      const tStart = performance.now();
      const rawOrigin = req.headers.origin;
      const crossSite = req.headers['sec-fetch-site'] === 'cross-site';
      if ((rawOrigin && !origins.has(rawOrigin)) || (crossSite && (!rawOrigin || !origins.has(rawOrigin)))) {
        return sendJson(req, res, 403, { error: { code: 'ORIGIN_FORBIDDEN', message: 'Origin not allowed' } });
      }
      if (!isInstalled()) {
        return sendJson(req, res, 503, { error: { code: 'UNAVAILABLE', message: 'Identifier unavailable' } });
      }
      if (isBusy()) {
        return sendJson(req, res, 503, { error: { code: 'BUSY', message: 'Identifier busy; retry or use fallback' } }, { 'retry-after': '5' });
      }
      try {
        predictLimiter.check(req);
      } catch (e) {
        return sendJson(req, res, e.status || 429, { error: { code: e.code || 'RATE_LIMITED', message: e.message } }, e.headers || {});
      }

      const boundary = parseBoundary(req.headers['content-type']);
      if (!boundary) {
        return sendJson(req, res, 400, { error: { code: 'INVALID_MULTIPART', message: 'Expected multipart/form-data with boundary' } });
      }

      // Reserve an upload/queue slot BEFORE reading the body so concurrent uploads stay bounded in RAM (<= maxWaiting).
      uploading += 1;
      let parsed;
      try {
        const rawBody = await readBoundedBody(req, { maxBytes: maxFileBytes + MULTIPART_OVERHEAD_BYTES, timeoutMs: uploadTimeoutMs });
        parsed = parsePredictRawMultipart(rawBody, boundary, { maxFileBytes });
      } catch (e) {
        uploading -= 1;
        if (e.code === 'CLIENT_ABORTED') return;
        return sendJson(req, res, e.status || 400, { error: { code: e.code || 'INVALID_REQUEST', message: e.message } }, e.headers || {});
      }
      const parseMs = performance.now() - tStart;

      // Client disconnected during upload or server closed meanwhile.
      if (res.destroyed || res.writableEnded) {
        uploading -= 1;
        return;
      }
      if (!isInstalled()) {
        uploading -= 1;
        return sendJson(req, res, 503, { error: { code: 'UNAVAILABLE', message: 'Identifier unavailable' } });
      }
      // If priority <= 1 queue grew (e.g. team/visitor burst) during upload, fail fast without refunding consumed upload bandwidth.
      if (queueSnapshot().waiting >= maxWaiting) {
        uploading -= 1;
        return sendJson(req, res, 503, { error: { code: 'BUSY', message: 'Identifier busy; retry or use fallback' } }, { 'retry-after': '5' });
      }

      const headerJob = String(req.headers['x-job-id'] || '').trim();
      const jobId = parsed.job || (/^[A-Za-z0-9._-]{1,64}$/.test(headerJob) ? headerJob : randomUUID());
      const ticket = {};
      const ctl = new AbortController();
      let clientGone = false;
      const onClose = () => {
        if (!res.writableEnded) {
          clientGone = true;
          ctl.abort();
        }
      };
      res.on('close', onClose);

      // Hand slot atomically from uploading -> inFlight.
      uploading -= 1;
      inFlight += 1;
      sweepJobs();
      jobs.set(jobId, { ticket, stage: 'queued', ts: now() });

      const filePath = join(scratch, `${randomUUID()}${parsed.image.ext}`);
      try {
        mkdirSync(scratch, { recursive: true, mode: 0o700 });
        writeFileSync(filePath, parsed.image.bytes, { mode: 0o600 });
      } catch {
        res.off('close', onClose);
        inFlight -= 1;
        if (jobs.get(jobId)?.ticket === ticket) jobs.delete(jobId);
        try {
          rmSync(filePath, { force: true });
        } catch {
          // ignore cleanup failure on broken scratch path
        }
        return sendJson(req, res, 503, { error: { code: 'SCRATCH_ERROR', message: 'Could not stage upload' } });
      }

      const tInferStart = performance.now();
      const work = Promise.resolve()
        .then(() =>
          identifier.predictRaw({
            path: filePath,
            box: parsed.box,
            yolo: parsed.yolo,
            priority: 1,
            signal: ctl.signal,
            ticket,
          }),
        )
        .catch(e => ({ error: String(e?.message || e) }));

      // Temp file and inFlight slot stay owned until the worker call truly settles (never unlinked mid-read).
      const cleanup = work.finally(() => {
        try {
          rmSync(filePath, { force: true });
        } catch {
          // ignore cleanup failure
        }
        inFlight -= 1;
        const j = jobs.get(jobId);
        if (j && j.ticket === ticket) {
          j.stage = 'done';
          j.ticket = null;
          j.ts = now();
        }
        pending.delete(cleanup);
      });
      pending.add(cleanup);

      let timer;
      let timedOut = false;
      const timeoutPromise = new Promise(resolve => {
        timer = setTimeout(() => {
          timedOut = true;
          ctl.abort();
          resolve({ __timeout: true });
        }, timeoutMs);
        timer.unref?.();
      });

      const out = await Promise.race([work, timeoutPromise]);
      clearTimeout(timer);
      res.off('close', onClose);

      if (clientGone || res.writableEnded || res.destroyed) return;
      if (out?.__timeout || timedOut) {
        return sendJson(req, res, 504, { error: { code: 'TIMEOUT', message: 'Identifier request timed out' } });
      }
      if (out?.cancelled) return;
      if (!out || out.error) {
        const errText = String(out?.error || '');
        const invalidImage =
          out?.errorCode === 'invalid_image' ||
          /UnidentifiedImageError|DecompressionBombError|cannot identify image file|image file is truncated/i.test(errText);
        if (invalidImage) {
          return sendJson(req, res, 400, { error: { code: 'INVALID_IMAGE', message: 'Could not decode image file' } });
        }
        console.error('public-ai-id: identifier error:', errText.slice(0, 200));
        return sendJson(req, res, 503, { error: { code: 'IDENTIFIER_FAILED', message: 'Identifier temporarily unavailable' } });
      }

      const inferMs = performance.now() - tInferStart;
      const payload = {
        mock: false,
        results: [
          {
            filename: parsed.image.filename,
            leaves: out.leaves,
            full_leaves: out.full_leaves,
            leaf_distribution_complete: out.leaf_distribution_complete === true,
            ...(out.head ? { head: out.head } : {}),
            pipeline_revision: out.pipeline_revision ?? PIPELINE_REVISION,
            display_confidence: out.display_confidence ?? null,
            beta_calibration: out.beta_calibration ?? null,
            sex_prediction: null,
            life_stage: out.life_stage ?? null,
            immature_id: isImmatureIdEnabled() ? immatureIdBlock(out.immature_id) : null,
            crop_status: out.crop_status ?? null,
            ...(typeof out.attn_recrop === 'boolean' ? { attn_recrop: out.attn_recrop } : {}),
            wing_box: out.wing_box ?? null,
            boxes: Array.isArray(out.boxes) ? out.boxes : [],
            elapsed_seconds: Math.round((inferMs / 1000) * 100) / 100,
          },
        ],
      };

      const rawBuf = Buffer.from(JSON.stringify(payload));
      let wireBuf = rawBuf;
      let encoding = null;
      let gzipMs = 0;
      if (rawBuf.length >= 1024 && acceptsGzip(req.headers['accept-encoding'])) {
        const tGz = performance.now();
        wireBuf = await gzipAsync(rawBuf, { level: 1 });
        gzipMs = performance.now() - tGz;
        encoding = 'gzip';
      }
      if (clientGone || res.writableEnded || res.destroyed) return;

      const totalMs = performance.now() - tStart;
      const timingParts = [`parse;dur=${parseMs.toFixed(1)}`, `infer;dur=${inferMs.toFixed(1)}`];
      if (encoding) timingParts.push(`gzip;dur=${gzipMs.toFixed(1)}`);
      timingParts.push(`total;dur=${totalMs.toFixed(1)}`);

      const cors = corsFor(req);
      res.writeHead(200, {
        'content-type': 'application/json; charset=utf-8',
        ...cors.headers,
        'server-timing': timingParts.join(', '),
        ...(encoding ? { 'content-encoding': encoding } : {}),
        'content-length': wireBuf.length,
      });
      return res.end(wireBuf);
    }

    return sendJson(req, res, 404, { error: { code: 'NOT_FOUND', message: 'Not found' } });
  }

  return {
    handle,
    idle: () => Promise.all([...pending]),
    close() {
      closed = true;
      jobs.clear();
    },
  };
}
