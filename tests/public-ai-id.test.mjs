// Public HF Space-compatible AI Identifier API (/api/public/ai-id/*, server/public-ai-id.mjs):
// strict CORS allowlist, multipart parsing & bounds, magic-byte validation, per-IP rate limiting,
// 503 busy failover cap, priority ordering (team 0 > public 1 > background 2), client-abort cancellation,
// timeout cleanup, disk-only metadata (zero worker spawn), full 15,300-leaf mass conservation, and level-1 gzip.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { createHash } from 'node:crypto';
import { existsSync, mkdirSync, mkdtempSync, readdirSync, renameSync, rmSync, writeFileSync } from 'node:fs';
import http from 'node:http';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { gunzipSync } from 'node:zlib';
import { configFromEnv, createApp } from '../server/index.mjs';
import { createIdentifier } from '../server/identifier.mjs';
import { setPasswordHashCost } from '../server/auth.mjs';
import {
  acceptsGzip,
  createMetadataReader,
  DEFAULT_ALLOWED_ORIGINS,
  detectImageExt,
  IMMATURE_MODEL_VERSION,
  isAttnRecropEnabled,
  LIFESTAGE_SHA256,
  normalizeAllowedOrigins,
  parsePredictRawMultipart,
  W1C_ATTN_FP32_BYTES,
  W1C_ATTN_FP32_SHA256,
} from '../server/public-ai-id.mjs';
import { immatureIdBlock } from '../server/identify-photos.mjs';
import { IMMATURE_MODELS } from '../server/offline-id.mjs';

const FAKE_LIFESTAGE_SHA256 = createHash('sha256').update('fake-lifestage').digest('hex');

setPasswordHashCost(16);

const FAKE = new URL('./fixtures/fake-identifier.mjs', import.meta.url).pathname;
const GALLERY_ORIGIN = 'https://rapidspeciation.github.io';

/** Minimal valid JPEG / PNG / WebP magic headers followed by stand-in instructions. */
const jpeg = text => Buffer.concat([Buffer.from([0xff, 0xd8, 0xff]), Buffer.from(text), Buffer.from('            ')]);
const png = text => Buffer.concat([Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]), Buffer.from(text), Buffer.from('            ')]);
const webp = text => Buffer.concat([Buffer.from('RIFF\x00\x00\x00\x00WEBP'), Buffer.from(text)]);

/** Build a multipart/form-data Buffer and Content-Type header. */
function makeMultipart(parts, boundary = '----IthomiiniTestBoundary1234') {
  const chunks = [];
  for (const part of parts) {
    chunks.push(Buffer.from(`--${boundary}\r\n`));
    const fn = part.filename !== undefined ? `; filename="${part.filename}"` : '';
    chunks.push(Buffer.from(`Content-Disposition: form-data; name="${part.name}"${fn}\r\n`));
    if (part.contentType) chunks.push(Buffer.from(`Content-Type: ${part.contentType}\r\n`));
    chunks.push(Buffer.from('\r\n'));
    chunks.push(Buffer.isBuffer(part.data) ? part.data : Buffer.from(String(part.data)));
    chunks.push(Buffer.from('\r\n'));
  }
  chunks.push(Buffer.from(`--${boundary}--\r\n`));
  return {
    contentType: `multipart/form-data; boundary=${boundary}`,
    body: Buffer.concat(chunks),
  };
}

/** Raw HTTP request helper (so we can inspect Content-Encoding: gzip and wire bytes directly). */
function rawRequest(port, { method = 'GET', path, headers = {}, body = null }) {
  return new Promise((resolve, reject) => {
    const req = http.request({ host: '127.0.0.1', port, method, path, headers }, res => {
      const chunks = [];
      res.on('data', c => chunks.push(c));
      res.on('end', () => resolve({ status: res.statusCode, headers: res.headers, raw: Buffer.concat(chunks) }));
    });
    req.on('error', reject);
    if (body) req.write(body);
    req.end();
  });
}

/** Populate a fake identifierDir with Option A metadata files so /metadata works without spawning Python. */
function seedOptionAMetadata(dir, { withLifeStage = true } = {}) {
  mkdirSync(join(dir, 'offline'), { recursive: true });
  mkdirSync(join(dir, 'onnx'), { recursive: true });
  mkdirSync(join(dir, 'app', 'assets'), { recursive: true });
  writeFileSync(join(dir, 'offline', 'head_slot1_v3_26_mmi.onnx'), 'fake-onnx-head');
  writeFileSync(join(dir, 'onnx', 'w1c_pre384_fp32.onnx'), 'fake-w1c');
  writeFileSync(join(dir, 'onnx', 'w1d_pre384_fp32.onnx'), 'fake-w1d');
  writeFileSync(join(dir, 'app', 'assets', 'wing_seg_s2.onnx'), 'fake-wing-seg');
  if (withLifeStage) writeFileSync(join(dir, 'app', 'assets', 'lifestage_head.pt'), 'fake-lifestage');
  const meta = {
    schema: 'ithomiini-offline-fusion-head/2',
    onnx_head_mmi_sha256: '4c460b0ae0128763fe9841c331cc1185fee3047e302a2efb302fb6f5dfcb5a17',
    leaves: ['Greta diaphanus diaphanus', 'Greta diaphanus', 'Peridroma saucia', 'Condica sutor'],
    species: ['Greta diaphanus', 'Peridroma saucia', 'Condica sutor'],
    leaf2sp: [0, 0, 1, 2],
    v3_11_beta_display_cal: {
      species_slot1_frozen: { a: 0.88064, b: 0.979115, c: 0.944051 },
      genus_slot1_frozen: { a: 1.167092, b: 1.144634, c: 2.180142 },
    },
  };
  writeFileSync(join(dir, 'offline', 'head_slot1_v3_26_int8.json'), JSON.stringify(meta));
}

function fakeIdentifier(t, { withLifeStage = true } = {}) {
  const dir = mkdtempSync(join(tmpdir(), 'public-aiid-ident-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  seedOptionAMetadata(dir, { withLifeStage });
  const seen = { now: 0, most: 0, jobs: [], answered: [] };
  const spawnImpl = (exe, argv, opts) => {
    const proc = spawn(exe, argv, opts);
    const write = proc.stdin.write.bind(proc.stdin);
    proc.stdin.write = (data, ...rest) => {
      seen.now += 1;
      seen.most = Math.max(seen.most, seen.now);
      seen.jobs.push(JSON.parse(String(data)));
      return write(data, ...rest);
    };
    let buf = '';
    proc.stdout.on('data', d => {
      buf += d;
      const lines = buf.split('\n');
      buf = lines.pop();
      for (const line of lines)
        if (/"id":/.test(line)) {
          seen.now -= 1;
          const msg = JSON.parse(line);
          seen.answered.push(msg.leaves?.[0]?.[0] ?? msg.species?.[0]?.[0] ?? null);
        }
    });
    return proc;
  };
  const identifier = createIdentifier({ dir, python: process.execPath, args: [FAKE, '--idle', '60'], spawnImpl });
  t.after(() => identifier.close());
  return { dir, identifier, seen };
}

async function setup(t, { publicAiId = true, publicAiIdOptions = {}, installed = true, withLifeStage = true } = {}) {
  const fake = installed ? fakeIdentifier(t, { withLifeStage }) : null;
  const scratch = mkdtempSync(join(tmpdir(), 'public-aiid-scratch-'));
  t.after(() => rmSync(scratch, { recursive: true, force: true }));
  const app = await createApp({
    databasePath: ':memory:',
    localMode: true,
    secureCookies: false,
    syncIntervalMs: 0,
    setupToken: 'public-aiid-setup',
    identifier: fake ? fake.identifier : createIdentifier({ dir: join(tmpdir(), 'missing-public-aiid-dir') }),
    identifierDir: fake ? fake.dir : join(tmpdir(), 'missing-public-aiid-dir'),
    publicAiIdScratch: scratch,
    publicAiId,
    publicAiIdOptions:
      withLifeStage && publicAiIdOptions.lifeStageSha256 === undefined
        ? { lifeStageSha256: FAKE_LIFESTAGE_SHA256, ...publicAiIdOptions }
        : publicAiIdOptions,
  });
  await app.ready;
  const address = await app.listen(0, '127.0.0.1');
  t.after(async () => {
    await app.publicAiId?.idle();
    await app.close();
  });
  const basePath = '/ithomiini/api/public/ai-id';
  const req = (method, sub, opts = {}) =>
    rawRequest(address.port, {
      method,
      path: basePath + sub,
      headers: opts.headers ?? {},
      body: opts.body ?? null,
    });
  return { app, port: address.port, basePath, req, identifier: fake?.identifier, seen: fake?.seen, scratch };
}

test('CORS: allows Wings Gallery origin, exposes Server-Timing, blocks other origins and wildcards', async t => {
  assert.deepEqual([...normalizeAllowedOrigins(['*', 'not-a-url', 'javascript:alert(1)', 'https://rapidspeciation.github.io/extra'])], ['https://rapidspeciation.github.io']);

  const { req, identifier } = await setup(t);

  // Allowed preflight
  const preOk = await req('OPTIONS', '/predict_raw', { headers: { origin: GALLERY_ORIGIN } });
  assert.equal(preOk.status, 204);
  assert.equal(preOk.headers['access-control-allow-origin'], GALLERY_ORIGIN);
  assert.equal(preOk.headers['access-control-allow-credentials'], undefined);
  assert.match(preOk.headers['access-control-allow-methods'], /POST/);

  // Blocked preflight
  const preBad = await req('OPTIONS', '/predict_raw', { headers: { origin: 'https://evil.example' } });
  assert.equal(preBad.status, 403);
  assert.equal(preBad.headers['access-control-allow-origin'], undefined);

  // GET /health, /status, /metadata with allowed origin -> ACAO set, worker NOT spawned!
  const health = await req('GET', '/health', { headers: { origin: GALLERY_ORIGIN } });
  assert.equal(health.status, 200);
  assert.equal(health.headers['access-control-allow-origin'], GALLERY_ORIGIN);
  assert.equal(health.headers['access-control-expose-headers'], 'Server-Timing');
  assert.deepEqual(JSON.parse(health.raw.toString('utf8')), { status: 'ok', mode: 'real' });

  const status = await req('GET', '/status', { headers: { origin: GALLERY_ORIGIN } });
  assert.equal(status.status, 200);
  const stBody = JSON.parse(status.raw.toString('utf8'));
  assert.deepEqual(stBody, {
    mode: 'real',
    stage: 'ready',
    ready: true,
    serving: 'real',
    error: null,
    queue: { active: 0, waiting: 0, concurrency: 1 },
  });

  const meta = await req('GET', '/metadata', { headers: { origin: GALLERY_ORIGIN } });
  assert.equal(meta.status, 200);
  const mBody = JSON.parse(meta.raw.toString('utf8'));
  assert.equal(mBody.mock, false);
  assert.equal(mBody.attribution, 'Built with DINOv3.');
  assert.equal(mBody.pipeline_revision, 'slot1-option-a-20261204');
  assert.equal(mBody.wing_seg, true);
  assert.equal(mBody.life_stage, true);
  assert.equal(mBody.life_stage_version, 'lifestage-cs6t-20261014');
  assert.equal(mBody.leaf_distribution_complete, true);
  assert.equal(mBody.leaf_merges_count, 48);
  assert.equal(mBody.n_leaves, 3); // Greta diaphanus diaphanus merged into Greta diaphanus!
  assert.equal(mBody.n_species, 3);
  assert.equal(mBody.n_genera, 3);
  assert.equal(mBody.beta_calibration.method, 'v3_11_beta_slot1');
  // /metadata must NEVER spawn the 2.3 GB Python worker!
  assert.equal(identifier.status().running, false);

  // GET from disallowed origin has no ACAO
  const metaEvil = await req('GET', '/metadata', { headers: { origin: 'https://evil.example' } });
  assert.equal(metaEvil.status, 200);
  assert.equal(metaEvil.headers['access-control-allow-origin'], undefined);

  // POST /predict_raw from disallowed origin -> 403 immediately
  const mp = makeMultipart([{ name: 'images', filename: 'a.jpg', data: jpeg('Peridroma saucia 0.8') }]);
  const postEvil = await req('POST', '/predict_raw', {
    headers: { origin: 'https://evil.example', 'content-type': mp.contentType },
    body: mp.body,
  });
  assert.equal(postEvil.status, 403);
  assert.equal(postEvil.headers['access-control-allow-origin'], undefined);

  // Cross-site POST without Origin -> 403
  const postCrossNoOrigin = await req('POST', '/predict_raw', {
    headers: { 'sec-fetch-site': 'cross-site', 'content-type': mp.contentType },
    body: mp.body,
  });
  assert.equal(postCrossNoOrigin.status, 403);
  assert.equal(identifier.status().running, false);
});

test('predict_raw returns 15,300 leaves summing to 1.0, gzip level-1, Server-Timing, box & yolo=off, PNG/WebP, zero temp files', async t => {
  const { req, scratch, app } = await setup(t);

  // 1. Full 15,300-leaf gzip response
  const mp = makeMultipart([
    { name: 'images', filename: 'moth_crop.jpg', data: jpeg('Peridroma saucia 0.02513 full15300 centre') },
    { name: 'job', data: 'job-1234' },
  ]);
  const res = await req('POST', '/predict_raw', {
    headers: {
      origin: GALLERY_ORIGIN,
      'accept-encoding': 'gzip',
      'content-type': mp.contentType,
      'content-length': String(mp.body.length),
    },
    body: mp.body,
  });
  assert.equal(res.status, 200, res.raw.toString('utf8'));
  assert.equal(res.headers['access-control-allow-origin'], GALLERY_ORIGIN);
  assert.equal(res.headers['access-control-expose-headers'], 'Server-Timing');
  assert.equal(res.headers['content-encoding'], 'gzip');
  assert.match(String(res.headers['vary']), /Origin/i);
  assert.match(String(res.headers['vary']), /Accept-Encoding/i);
  assert.match(String(res.headers['server-timing']), /parse;dur=.*infer;dur=.*gzip;dur=.*total;dur=/);

  const json = JSON.parse(gunzipSync(res.raw).toString('utf8'));
  assert.equal(json.mock, false);
  assert.equal(json.results.length, 1);
  const r = json.results[0];
  assert.equal(r.filename, 'moth_crop.jpg');
  assert.equal(r.leaves[0][0], 'Peridroma saucia');
  assert.equal(r.full_leaves.length, 15300);
  const mass = r.full_leaves.reduce((a, [, p]) => a + p, 0);
  assert.ok(Math.abs(mass - 1.0) < 1e-5, `mass=${mass}`);
  assert.equal(r.leaf_distribution_complete, true);
  assert.equal(r.pipeline_revision, 'slot1-option-a-20261204');
  assert.equal(r.beta_calibration.method, 'v3_11_beta_slot1');
  assert.equal(r.display_confidence.method, 'v3_11_beta_slot1');
  assert.equal(r.sex_prediction, null);
  assert.equal(r.life_stage.version, 'lifestage-cs6t-20261014');
  assert.equal(r.crop_status, 'centre_crop_fallback');

  // Job status should be 'done' after completion
  const jobSt = await req('GET', '/status?job=job-1234');
  assert.equal(jobSt.status, 200);
  assert.equal(JSON.parse(jobSt.raw.toString('utf8')).job, 'done');

  // 2. Manual box (PNG)
  const mpBox = makeMultipart([
    { name: 'images', filename: 'wing.png', data: png('Oleria onega 0.77') },
    { name: 'box', data: JSON.stringify([0.1, 0.2, 0.8, 0.9]) },
  ]);
  const resBox = await req('POST', '/predict_raw', {
    headers: { 'content-type': mpBox.contentType },
    body: mpBox.body,
  });
  assert.equal(resBox.status, 200);
  const rBox = JSON.parse(resBox.raw.toString('utf8')).results[0];
  assert.equal(rBox.crop_status, 'manual_bbox_square_letterbox');
  assert.deepEqual(rBox.wing_box, [0.1, 0.2, 0.8, 0.9]);
  assert.deepEqual(rBox.boxes, []);

  // 3. yolo=off (WebP)
  const mpOff = makeMultipart([
    { name: 'images', filename: 'full.webp', data: webp('Mechanitis polymnia 0.65') },
    { name: 'yolo', data: 'off' },
  ]);
  const resOff = await req('POST', '/predict_raw', {
    headers: { 'content-type': mpOff.contentType },
    body: mpOff.body,
  });
  assert.equal(resOff.status, 200);
  const rOff = JSON.parse(resOff.raw.toString('utf8')).results[0];
  assert.equal(rOff.crop_status, 'user_full_image_square_letterbox');
  assert.equal(rOff.wing_box, null);

  await app.publicAiId.idle();
  assert.deepEqual(readdirSync(scratch), []);
});

test('upload validation: bad multipart, bad magic bytes, multiple images, oversized file, invalid box/yolo', async t => {
  assert.equal(detectImageExt(Buffer.from('not an image at all')), null);
  const { req } = await setup(t, { publicAiIdOptions: { maxFileBytes: 1024 } });

  // Non-multipart
  const r1 = await req('POST', '/predict_raw', { headers: { 'content-type': 'application/json' }, body: Buffer.from('{}') });
  assert.equal(r1.status, 400);

  // Missing images
  const mEmpty = makeMultipart([{ name: 'yolo', data: 'auto' }]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mEmpty.contentType }, body: mEmpty.body })).status, 400);

  // Bad magic bytes
  const mText = makeMultipart([{ name: 'images', filename: 'x.jpg', data: Buffer.from('hello world, not a jpeg') }]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mText.contentType }, body: mText.body })).status, 400);

  // Two images -> 400
  const mTwo = makeMultipart([
    { name: 'images', filename: 'a.jpg', data: jpeg('Oleria onega 0.8') },
    { name: 'images', filename: 'b.jpg', data: jpeg('Oleria onega 0.8') },
  ]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mTwo.contentType }, body: mTwo.body })).status, 400);

  // Oversized image (> 1024 bytes) -> 413
  const mBig = makeMultipart([{ name: 'images', filename: 'big.jpg', data: Buffer.concat([jpeg('Oleria onega 0.8'), Buffer.alloc(1500)]) }]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mBig.contentType }, body: mBig.body })).status, 413);

  // Invalid box -> 400
  const mBadBox = makeMultipart([
    { name: 'images', filename: 'a.jpg', data: jpeg('Oleria onega 0.8') },
    { name: 'box', data: '[0.8, 0.2, 0.1, 0.9]' },
  ]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mBadBox.contentType }, body: mBadBox.body })).status, 400);

  // Invalid yolo -> 400
  const mBadYolo = makeMultipart([
    { name: 'images', filename: 'a.jpg', data: jpeg('Oleria onega 0.8') },
    { name: 'yolo', data: 'sometimes' },
  ]);
  assert.equal((await req('POST', '/predict_raw', { headers: { 'content-type': mBadYolo.contentType }, body: mBadYolo.body })).status, 400);
});

test('per-IP rate limit (429) and busy failover cap (503) with refund on BUSY', async t => {
  const { req, app, identifier } = await setup(t, { publicAiIdOptions: { perMinute: 2, maxWaiting: 2 } });

  const post = (text, ip, job = '') => {
    const mp = makeMultipart([
      { name: 'images', filename: 'a.jpg', data: jpeg(text) },
      ...(job ? [{ name: 'job', data: job }] : []),
    ]);
    return req('POST', '/predict_raw', {
      headers: { 'content-type': mp.contentType, 'x-forwarded-for': ip },
      body: mp.body,
    });
  };

  // Saturate maxWaiting=2 from IP1 -> 3rd gets 503 BUSY (before rate-limit check, so IP1 keeps its quota)
  const p1 = post('sleep 300 Oleria onega 0.9', '198.51.100.1', 'j-busy-1');
  const p2 = post('sleep 250 Mechanitis polymnia 0.8', '198.51.100.2', 'j-busy-2');
  for (let i = 0; i < 200; i++) {
    const q = identifier.queueStats();
    if (q.active === 1 && q.waiting >= 1) break;
    await new Promise(r => setTimeout(r, 5));
  }

  // New caller without known job gets 503 busy (for failover)
  const stBusy = await req('GET', '/status');
  assert.equal(stBusy.status, 503);
  const stBusyBody = JSON.parse(stBusy.raw.toString('utf8'));
  assert.equal(stBusyBody.ready, false);
  assert.equal(stBusyBody.stage, 'busy');

  // Admitted caller polling its own known job gets 200 with live job state
  const stKnown = await req('GET', '/status?job=j-busy-1');
  assert.equal(stKnown.status, 200);
  const stKnownBody = JSON.parse(stKnown.raw.toString('utf8'));
  assert.match(stKnownBody.job, /queued|running/);

  const p3 = await post('Oleria onega 0.9', '198.51.100.1');
  assert.equal(p3.status, 503);
  assert.equal(p3.headers['retry-after'], '5');
  assert.equal(JSON.parse(p3.raw.toString('utf8')).error.code, 'BUSY');

  const [r1, r2] = await Promise.all([p1, p2]);
  assert.equal(r1.status, 200);
  assert.equal(r2.status, 200);
  await app.publicAiId.idle();

  // /status recovers to 200 ready
  assert.equal((await req('GET', '/status')).status, 200);

  // IP1 had 1 accepted + 1 BUSY (refunded) -> 1 more succeeds, then next hits 429 RATE_LIMITED
  assert.equal((await post('Oleria onega 0.9', '198.51.100.1')).status, 200);
  const over = await post('Oleria onega 0.9', '198.51.100.1');
  assert.equal(over.status, 429);
  assert.equal(JSON.parse(over.raw.toString('utf8')).error.code, 'RATE_LIMITED');
  assert.ok(Number(over.headers['retry-after']) >= 1);

  // Different IP is unaffected
  assert.equal((await post('Oleria onega 0.9', '198.51.100.99')).status, 200);
});

test('priority ordering: team (0) runs ahead of public Wings Gallery (1), which runs ahead of background (2), single worker only', async t => {
  const { req, identifier, seen, scratch, app } = await setup(t, { publicAiIdOptions: { maxWaiting: 6 } });
  const dir = mkdtempSync(join(tmpdir(), 'public-aiid-prio-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const write = (name, text) => (writeFileSync(join(dir, name), jpeg(text)), join(dir, name));

  const done = [];
  // Start a running public job first and wait deterministically until it is in the worker
  const mp1 = makeMultipart([{ name: 'images', filename: 'p1.jpg', data: jpeg('sleep 250 Genus pub1 0.8') }]);
  const mp2 = makeMultipart([{ name: 'images', filename: 'p2.jpg', data: jpeg('sleep 20 Genus pub2 0.8') }]);

  const pub1 = req('POST', '/predict_raw', { headers: { 'content-type': mp1.contentType }, body: mp1.body }).then(r => {
    assert.equal(r.status, 200);
    done.push('pub1');
  });
  for (let i = 0; i < 400 && seen.jobs.length < 1; i++) await new Promise(r => setTimeout(r, 5));

  const bg = identifier.identify({ path: write('bg.jpg', 'sleep 20 Genus bg 0.5') }).then(() => done.push('bg'));
  const pub2 = req('POST', '/predict_raw', { headers: { 'content-type': mp2.contentType }, body: mp2.body }).then(r => {
    assert.equal(r.status, 200);
    done.push('pub2');
  });
  for (let i = 0; i < 400 && identifier.queueStats().waitingHigh < 1; i++) await new Promise(r => setTimeout(r, 5));
  const team = identifier.identify({ path: write('team.jpg', 'sleep 20 Genus team 0.9'), first: true }).then(() => done.push('team'));

  await Promise.all([pub1, bg, pub2, team]);
  // Check exact worker execution order (seen.answered avoids HTTP-response loopback races vs in-process promises):
  // pub1 was already running; team (priority 0) jumps ahead of pub2 (priority 1), which jumps ahead of bg (priority 2)!
  assert.deepEqual(seen.answered, ['Genus pub1', 'Genus team', 'Genus pub2', 'Genus bg']);
  assert.equal(seen.most, 1);
  await app.publicAiId.idle();
  assert.deepEqual(readdirSync(scratch), []);
});

test('timeout (504) and client-abort cancellation clean up temp files and drop queued jobs', async t => {
  const { req, port, basePath, seen, scratch, app } = await setup(t, { publicAiIdOptions: { timeoutMs: 90, maxWaiting: 4 } });

  // Timeout while worker is slow -> 504, temp file removed once worker settles
  const mpSlow = makeMultipart([{ name: 'images', filename: 'slow.jpg', data: jpeg('sleep 220 Oleria onega 0.9') }]);
  const timed = await req('POST', '/predict_raw', { headers: { 'content-type': mpSlow.contentType }, body: mpSlow.body });
  assert.equal(timed.status, 504);
  assert.equal(JSON.parse(timed.raw.toString('utf8')).error.code, 'TIMEOUT');
  await app.publicAiId.idle();
  assert.deepEqual(readdirSync(scratch), []);

  // Client disconnects while waiting in queue -> job is removed from queue before worker ever sees it
  const beforeJobs = seen.jobs.length;
  const mpHold = makeMultipart([{ name: 'images', filename: 'hold.jpg', data: jpeg('sleep 300 Oleria hold 0.9') }]);
  const mpDrop = makeMultipart([{ name: 'images', filename: 'drop.jpg', data: jpeg('Oleria dropped 0.9') }]);
  const holdReq = req('POST', '/predict_raw', { headers: { 'content-type': mpHold.contentType }, body: mpHold.body });
  for (let i = 0; i < 400 && seen.jobs.length <= beforeJobs; i++) await new Promise(r => setTimeout(r, 5));

  // Send second request and destroy socket immediately after upload completes
  await new Promise(resolve => {
    const clientReq = http.request({
      host: '127.0.0.1',
      port,
      method: 'POST',
      path: `${basePath}/predict_raw`,
      headers: { 'content-type': mpDrop.contentType, 'content-length': String(mpDrop.body.length) },
    });
    clientReq.on('error', () => {});
    clientReq.end(mpDrop.body, () => {
      setTimeout(() => {
        clientReq.destroy();
        resolve();
      }, 25);
    });
  });

  await holdReq; // may 504 due to 90ms timeout, that's fine
  await app.publicAiId.idle();
  // Only the hold job entered the worker; the disconnected waiting job was cancelled before dispatch!
  assert.equal(seen.jobs.length, beforeJobs + 1);
  assert.deepEqual(readdirSync(scratch), []);
});

test('disabled (PUBLIC_AIID=0) or uninstalled identifier returns 503 cleanly for failover', async t => {
  const disabled = await setup(t, { publicAiId: false });
  assert.equal((await disabled.req('GET', '/health')).status, 503);
  assert.equal((await disabled.req('GET', '/status')).status, 503);

  const missing = await setup(t, { installed: false });
  assert.equal((await missing.req('GET', '/health')).status, 503);
  const st = await missing.req('GET', '/status');
  assert.equal(st.status, 503);
  assert.equal(JSON.parse(st.raw.toString('utf8')).ready, false);
  assert.equal((await missing.req('GET', '/metadata')).status, 503);
});

test('corrupt images return 400 INVALID_IMAGE, worker crashes return generic 503, concurrent uploads are bounded, and rank-2 scans never trip busy cap', async t => {
  assert.equal(acceptsGzip('gzip ; q=0'), false);
  assert.equal(acceptsGzip('br, gzip;q=0.5'), true);
  assert.equal(acceptsGzip('*'), true);
  // Leading CRLF before first multipart boundary (RFC 2046 preamble)
  const mpLead = makeMultipart([{ name: 'images', filename: 'lead.jpg', data: jpeg('Oleria onega 0.9') }], 'TestBnd');
  const parsedLead = parsePredictRawMultipart(Buffer.concat([Buffer.from('\r\n'), mpLead.body]), 'TestBnd');
  assert.equal(parsedLead.image.filename, 'lead.jpg');

  const { req, port, basePath, identifier, scratch, app } = await setup(t, { publicAiIdOptions: { maxWaiting: 2 } });

  // 1. Corrupt image passing JPEG magic bytes -> 400 INVALID_IMAGE with fixed safe message (not 503)
  const mpBad = makeMultipart([{ name: 'images', filename: 'corrupt.jpg', data: jpeg('not-parseable-by-worker') }]);
  const badRes = await req('POST', '/predict_raw', { headers: { 'content-type': mpBad.contentType }, body: mpBad.body });
  assert.equal(badRes.status, 400);
  const badBody = JSON.parse(badRes.raw.toString('utf8'));
  assert.equal(badBody.error.code, 'INVALID_IMAGE');
  assert.equal(badBody.error.message, 'Could not decode image file');

  // 2. Worker crash -> 503 IDENTIFIER_FAILED with fixed safe message (no internal error text leaked)
  const mpCrash = makeMultipart([{ name: 'images', filename: 'crash.jpg', data: jpeg('crash') }]);
  const crashRes = await req('POST', '/predict_raw', { headers: { 'content-type': mpCrash.contentType }, body: mpCrash.body });
  assert.equal(crashRes.status, 503);
  const crashBody = JSON.parse(crashRes.raw.toString('utf8'));
  assert.equal(crashBody.error.code, 'IDENTIFIER_FAILED');
  assert.equal(crashBody.error.message, 'Identifier temporarily unavailable');

  // 3. Concurrent slow uploads count against maxWaiting BEFORE finishing body read (no unbounded RAM buffering)
  const slow1 = http.request({
    host: '127.0.0.1',
    port,
    method: 'POST',
    path: `${basePath}/predict_raw`,
    headers: { 'content-type': 'multipart/form-data; boundary=SlowBnd1' },
  });
  const slow2 = http.request({
    host: '127.0.0.1',
    port,
    method: 'POST',
    path: `${basePath}/predict_raw`,
    headers: { 'content-type': 'multipart/form-data; boundary=SlowBnd2' },
  });
  slow1.on('error', () => {});
  slow2.on('error', () => {});
  slow1.write('--SlowBnd1\r\n');
  slow2.write('--SlowBnd2\r\n');
  await new Promise(r => setTimeout(r, 40));

  const mpThird = makeMultipart([{ name: 'images', filename: 'a.jpg', data: jpeg('Oleria onega 0.9') }]);
  const thirdRes = await req('POST', '/predict_raw', { headers: { 'content-type': mpThird.contentType }, body: mpThird.body });
  assert.equal(thirdRes.status, 503);
  assert.equal(JSON.parse(thirdRes.raw.toString('utf8')).error.code, 'BUSY');
  slow1.destroy();
  slow2.destroy();
  await new Promise(r => setTimeout(r, 40));

  // 4. Rank-2 background jobs waiting in identifier queue do NOT trip public busy cap (priority 1 jumps ahead of them)
  const bgDir = mkdtempSync(join(tmpdir(), 'public-aiid-bg-'));
  t.after(() => rmSync(bgDir, { recursive: true, force: true }));
  const bgFile = name => (writeFileSync(join(bgDir, name), jpeg('sleep 60 Genus bg 0.5')), join(bgDir, name));
  const bgJobs = [0, 1, 2, 3].map(i => identifier.identify({ path: bgFile(`bg${i}.jpg`) }));
  await new Promise(r => setTimeout(r, 20));
  const pubOverBg = await req('POST', '/predict_raw', { headers: { 'content-type': mpThird.contentType }, body: mpThird.body });
  assert.equal(pubOverBg.status, 200);
  await Promise.all(bgJobs);

  await app.publicAiId.idle();
  assert.deepEqual(readdirSync(scratch), []);
});

test('configFromEnv parses PUBLIC_AIID* env vars safely and keeps default Wings Gallery origin', () => {
  const def = configFromEnv({});
  assert.equal(def.publicAiId, true);
  assert.deepEqual(def.publicAiIdOptions, {});

  const off = configFromEnv({ PUBLIC_AIID: '0' });
  assert.equal(off.publicAiId, false);

  const custom = configFromEnv({
    PUBLIC_AIID_CORS_ORIGINS: 'http://localhost:5173, *',
    PUBLIC_AIID_MAX_WAITING: '6',
    PUBLIC_AIID_PER_MIN: '40',
    PUBLIC_AIID_TIMEOUT_S: '30',
    PUBLIC_AIID_MAX_BYTES: '5242880',
  });
  assert.deepEqual(custom.publicAiIdOptions.allowedOrigins, [...DEFAULT_ALLOWED_ORIGINS, 'http://localhost:5173', '*']);
  assert.equal(custom.publicAiIdOptions.maxWaiting, 6);
  assert.equal(custom.publicAiIdOptions.perMinute, 40);
  assert.equal(custom.publicAiIdOptions.timeoutMs, 30_000);
  assert.equal(custom.publicAiIdOptions.maxFileBytes, 5242880);
});

test('public-ai-id: /metadata advertises immature_id fail-closed (SHA-256 + kill-switch) and /predict_raw propagates immature_id', async t => {
  const { req, app } = await setup(t);
  // 1. Without immature_v1 files: /metadata reports immature_id: false, immature_model_version: null.
  const metaOff = JSON.parse((await req('GET', '/metadata', { headers: { origin: GALLERY_ORIGIN } })).raw.toString('utf8'));
  assert.equal(metaOff.immature_id, false);
  assert.equal(metaOff.immature_model_version, null);

  // 2. /predict_raw returns immature_id: null for adult, triggered object for larva, unsupported_stage for egg.
  const sendImg = async text => {
    const mp = makeMultipart([{ name: 'images', filename: 'p.jpg', data: jpeg(text) }]);
    const res = await req('POST', '/predict_raw', { headers: { origin: GALLERY_ORIGIN, 'content-type': mp.contentType }, body: mp.body });
    assert.equal(res.status, 200);
    return JSON.parse(res.raw.toString('utf8')).results[0];
  };
  assert.equal((await sendImg('Peridroma saucia 0.8')).immature_id, null);
  const larva = await sendImg('Peridroma saucia 0.8 larva');
  assert.equal(larva.immature_id.triggered, true);
  assert.equal(larva.immature_id.stage, 'larva');
  assert.equal(larva.immature_id.species.name, 'Syntomeida epilais');
  const egg = await sendImg('Peridroma saucia 0.8 egg');
  assert.deepEqual(egg.immature_id, {
    triggered: false,
    stage: 'egg',
    decision_rank: 'unsupported_stage',
    model_version: IMMATURE_MODEL_VERSION,
    abstain_reason: 'unsupported_stage',
  });

  // 3. Kill-switch IMMATURE_ID=0 forces immature_id: null even on larva.
  const prevEnv = process.env.IMMATURE_ID;
  try {
    process.env.IMMATURE_ID = '0';
    assert.equal((await sendImg('Peridroma saucia 0.8 larva')).immature_id, null);
  } finally {
    if (prevEnv === undefined) delete process.env.IMMATURE_ID;
    else process.env.IMMATURE_ID = prevEnv;
  }

  // 4. createMetadataReader checks ONLY the 4 worker immature files (NOT offline lifestage_head_cs6t_fp16.bin),
  //    verifies lifestage_head.pt SHA-256 fail-closed (default LIFESTAGE_SHA256), and invalidates memo on overwrite.
  const dir = mkdtempSync(join(tmpdir(), 'public-aiid-imm-meta-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  seedOptionAMetadata(dir, { withLifeStage: true });
  mkdirSync(join(dir, 'immature_v1'), { recursive: true });
  const workerModels = IMMATURE_MODELS.filter(m => m.role !== 'immature-lifestage');
  assert.equal(workerModels.length, 4);
  const origImm = workerModels.map(m => ({ bytes: m.bytes, sha256: m.sha256 }));
  try {
    for (let i = 0; i < workerModels.length; i++) {
      const m = workerModels[i];
      const buf = Buffer.from(`imm-test-file-${i}`);
      writeFileSync(join(dir, m.path), buf);
      m.bytes = buf.length;
      m.sha256 = createHash('sha256').update(buf).digest('hex');
    }
    // Corrupt lifestage_head.pt ('fake-lifestage' != real LIFESTAGE_SHA256) + valid 4 worker files -> fail-closed false!
    assert.equal(existsSync(join(dir, 'immature_v1', 'lifestage_head_cs6t_fp16.bin')), false);
    const readCorruptLs = createMetadataReader(dir, { env: {} });
    const mCorruptLs = readCorruptLs();
    assert.equal(mCorruptLs.life_stage, false);
    assert.equal(mCorruptLs.life_stage_version, null);
    assert.equal(mCorruptLs.immature_id, false);
    assert.equal(mCorruptLs.immature_model_version, null);

    // Valid lifestage_head.pt + ONLY the 4 worker files (without offline lifestage_head_cs6t_fp16.bin) -> true!
    const readOn = createMetadataReader(dir, { env: {}, lifeStageSha256: FAKE_LIFESTAGE_SHA256 });
    const mOn = readOn();
    assert.equal(mOn.life_stage, true);
    assert.equal(mOn.immature_id, true);
    assert.equal(mOn.immature_model_version, IMMATURE_MODEL_VERSION);

    // Kill-switch disables immature_id while keeping life_stage true
    const readOff = createMetadataReader(dir, { env: { IMMATURE_ID: 'false' }, lifeStageSha256: FAKE_LIFESTAGE_SHA256 });
    const mOff = readOff();
    assert.equal(mOff.life_stage, true);
    assert.equal(mOff.immature_id, false);
    assert.equal(mOff.immature_model_version, null);

    // Same-size corrupt replacement of lifestage_head.pt invalidates memo on the SAME reader (dev:ino:size:mtimeNs:ctimeNs)
    const lsPath = join(dir, 'app', 'assets', 'lifestage_head.pt');
    writeFileSync(`${lsPath}.tmp`, 'Xake-lifestage');
    renameSync(`${lsPath}.tmp`, lsPath);
    const mAfterLsTamper = readOn();
    assert.equal(mAfterLsTamper.life_stage, false);
    assert.equal(mAfterLsTamper.life_stage_version, null);
    assert.equal(mAfterLsTamper.immature_id, false);
    assert.equal(mAfterLsTamper.immature_model_version, null);

    // Restore lifestage_head.pt, tamper 1 byte of worker immature file -> fail-closed false
    writeFileSync(lsPath, 'fake-lifestage');
    const badPath = join(dir, workerModels[0].path);
    writeFileSync(badPath, Buffer.from('Xmm-test-file-0'));
    const readBad = createMetadataReader(dir, { env: {}, lifeStageSha256: FAKE_LIFESTAGE_SHA256 });
    assert.equal(readBad().immature_id, false);
    assert.equal(readBad().immature_model_version, null);
    assert.equal(LIFESTAGE_SHA256, 'ec5b19fd8723d4cded4406f6a732c6e970ede618913c71fa876a2c23c50d07c8');
  } finally {
    workerModels.forEach((m, i) => {
      m.bytes = origImm[i].bytes;
      m.sha256 = origImm[i].sha256;
    });
  }

  // 5. immatureIdBlock suppresses family/genus/species to null on inconsistent_taxonomy and requires non-null on confirmed ranks
  const incBlock = immatureIdBlock({
    triggered: true,
    stage: 'larva',
    route_score: 0.96,
    decision_rank: 'abstain',
    family: null,
    genus: null,
    species: null,
    top3_genera: [{ name: 'Syntomeida', family: 'Erebidae', prob: 0.01, raw_prob: 0.01 }],
    cutoffs: { species: 0.9, genus: 0.85, family: 0.85 },
    model_version: IMMATURE_MODEL_VERSION,
    abstain_reason: 'inconsistent_taxonomy',
  });
  assert.equal(incBlock?.decision_rank, 'abstain');
  assert.equal(incBlock?.abstain_reason, 'inconsistent_taxonomy');
  assert.equal(incBlock?.family, null);
  assert.equal(incBlock?.genus, null);
  assert.equal(incBlock?.species, null);
  assert.equal(
    immatureIdBlock({
      ...incBlock,
      decision_rank: 'species',
      abstain_reason: null,
    }),
    null,
  );
  await app.publicAiId.idle();
});

test('public-ai-id: /metadata advertises attn_recrop fail-closed (SHA-256 + bytes + ATTN_RECROP kill-switch) and supports w1c_attn-only installs', t => {
  assert.equal(W1C_ATTN_FP32_BYTES, 87508340);
  assert.equal(W1C_ATTN_FP32_SHA256, 'd6ede58be6f823cc617fddf6bea1a2b3351296fe2959f11f67438675241c7c45');
  assert.equal(isAttnRecropEnabled({}), true);
  assert.equal(isAttnRecropEnabled({ ATTN_RECROP: '1' }), true);
  for (const off of ['0', 'false', 'FALSE', 'no', 'off']) {
    assert.equal(isAttnRecropEnabled({ ATTN_RECROP: off }), false);
  }

  const dir = mkdtempSync(join(tmpdir(), 'public-aiid-attn-meta-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  seedOptionAMetadata(dir, { withLifeStage: true });

  // 1. Legacy w1c only -> attn_recrop: false
  const readLegacy = createMetadataReader(dir, { env: {}, lifeStageSha256: FAKE_LIFESTAGE_SHA256 });
  assert.equal(readLegacy().attn_recrop, false);

  // 2. Valid w1c_pre384_attn_fp32.onnx -> attn_recrop: true
  const attnBuf = Buffer.from('fake-w1c-attn-fp32-bytes');
  const attnSha = createHash('sha256').update(attnBuf).digest('hex');
  const attnPath = join(dir, 'onnx', 'w1c_pre384_attn_fp32.onnx');
  writeFileSync(attnPath, attnBuf);
  const readAttn = createMetadataReader(dir, {
    env: {},
    lifeStageSha256: FAKE_LIFESTAGE_SHA256,
    w1cAttnSha256: attnSha,
    w1cAttnBytes: attnBuf.length,
  });
  assert.equal(readAttn().attn_recrop, true);

  // 3. Kill-switch ATTN_RECROP=0 -> attn_recrop: false
  const readOff = createMetadataReader(dir, {
    env: { ATTN_RECROP: '0' },
    lifeStageSha256: FAKE_LIFESTAGE_SHA256,
    w1cAttnSha256: attnSha,
    w1cAttnBytes: attnBuf.length,
  });
  assert.equal(readOff().attn_recrop, false);

  // 4. Same-size 1-byte tamper invalidates memo and reports attn_recrop: false fail-closed!
  const badBuf = Buffer.from(attnBuf);
  badBuf[0] ^= 0xff;
  writeFileSync(`${attnPath}.tmp`, badBuf);
  renameSync(`${attnPath}.tmp`, attnPath);
  assert.equal(readAttn().attn_recrop, false);

  // 5. Restore valid w1c_attn and remove legacy w1c_pre384_fp32.onnx -> /metadata still works with attn_recrop: true!
  writeFileSync(`${attnPath}.ok`, attnBuf);
  renameSync(`${attnPath}.ok`, attnPath);
  rmSync(join(dir, 'onnx', 'w1c_pre384_fp32.onnx'));
  assert.equal(readAttn().attn_recrop, true);
});
