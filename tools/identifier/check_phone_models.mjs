// What the phone's model list (Identificar → Descargas, /prueba-offline/models/list.json) offers from an identifier
// folder: each file's role, size, version and SHA-256, and why something is not offered (an invalid sex-model
// or small-model manifest, a file whose size or SHA-256 is not the manifest's). Read-only: hashes the files, changes
// nothing. Run it after dropping in a new sex or small model (its .onnx and offline/sex-model.json or
// offline/student-model.json; model-versions HANDOFF.md).
//   node tools/identifier/check_phone_models.mjs /home/ubuntu/ithomiini/shared/identifier
// Exit 1 when the sex model or the small model is not offered (missing, not its bytes) or a manifest is invalid.
import { createHash } from 'node:crypto';
import { createReadStream } from 'node:fs';
import { stat } from 'node:fs/promises';
import { join } from 'node:path';
import { COMPAT_MODELS, contentVersion, FUSION_MODELS, FUSION_MODELS_V2, FUSION_MODELS_V3, IMMATURE_MODELS, phoneModels, SEX_MANIFEST, STUDENT, STUDENT_MANIFEST } from '../../server/offline-id.mjs';

const dir = process.argv[2];
if (!dir) {
  console.error('usage: check_phone_models.mjs <identifier dir>');
  process.exit(2);
}
const sha = file =>
  new Promise((ok, fail) => {
    const h = createHash('sha256');
    createReadStream(file, { highWaterMark: 1 << 20 })
      .on('data', b => h.update(b))
      .on('end', () => ok(h.digest('hex')))
      .on('error', fail);
  });
const { models, problems } = await phoneModels(dir, { versioned: true });
const manifest = await stat(join(dir, SEX_MANIFEST)).catch(() => null);
console.log(`Sex model: ${manifest ? SEX_MANIFEST : `no ${SEX_MANIFEST}, model B (built in)`}`);
const smallManifest = await stat(join(dir, STUDENT_MANIFEST)).catch(() => null);
console.log(`Small model: ${smallManifest ? STUDENT_MANIFEST : `no ${STUDENT_MANIFEST}, ${STUDENT.version} (built in)`}`);
let sexOffered = false;
const hashCache = new Map();
async function checkFile(m) {
  const file = join(dir, m.path);
  const s = await stat(file).catch(() => null);
  if (!s?.isFile()) return { s: null, got: null, bad: [] };
  if (!hashCache.has(file)) hashCache.set(file, await sha(file));
  const got = hashCache.get(file);
  const bad = (m.bytes && s.size !== m.bytes ? [`size ${s.size}, expected ${m.bytes}`] : []).concat(m.sha256 && got !== m.sha256 ? [`sha256 ${got}, expected ${m.sha256}`] : []);
  return { s, got, bad };
}
for (const m of models) {
  const { s, got, bad } = await checkFile(m);
  if (!s) {
    console.log(`${m.role.padEnd(16)} ${m.name}: MISSING${m.optional ? ' (optional: not offered)' : ''}`);
    // The sex model and the small model («Rápido y liviano», the recommended first download) must be offered.
    if (m.role === 'sex' || m.role === 'student') problems.push(`${m.path} is missing`);
    continue;
  }
  console.log(`${m.role.padEnd(16)} ${m.name}: ${s.size} B, version "${m.version ?? contentVersion(got)}", sha256 ${got}${bad.length ? `: NOT OFFERED (${bad.join('; ')})` : ''}`);
  if (m.role === 'sex') {
    if (bad.length) problems.push(`${m.name}: ${bad.join('; ')}`);
    else sexOffered = true;
    if (m.calibration) console.log(`                 calibration ${JSON.stringify(m.calibration)}`);
  }
  if (m.role === 'student' && bad.length) problems.push(`${m.name}: ${bad.join('; ')}`);
  if (m.input) console.log(`                 input ${m.input.size} x ${m.input.size} (${m.input.values})`);
}
async function checkFusionBundle(label, caps, list, seenNames, anchorRoles) {
  let present = 0;
  let anchorPresent = 0;
  let valid = 0;
  const issues = [];
  for (const m of list) {
    const { s, got, bad } = await checkFile(m);
    const alreadyPrinted = seenNames.has(m.name);
    seenNames.add(m.name);
    const isAnchor = anchorRoles.includes(m.role);
    if (!s) {
      if (!alreadyPrinted) console.log(`${m.role.padEnd(16)} ${m.name}: MISSING (optional: not offered)`);
      issues.push(`${m.path} is missing`);
      continue;
    }
    present++;
    if (isAnchor) anchorPresent++;
    if (!alreadyPrinted) console.log(`${m.role.padEnd(16)} ${m.name}: ${s.size} B, version "${m.version ?? contentVersion(got)}", sha256 ${got}${bad.length ? `: NOT OFFERED (${bad.join('; ')})` : ''}`);
    if (bad.length) issues.push(`${m.name}: ${bad.join('; ')}`);
    else valid++;
  }
  if (valid === list.length) {
    console.log(`${label}: READY (${valid}/${list.length} verified, offered to ${caps} clients)`);
  } else if (present === 0 || anchorPresent === 0) {
    console.log(`${label}: not installed (${valid}/${list.length})`);
  } else {
    console.log(`${label}: INCOMPLETE (${valid}/${list.length} valid; fail-closed: not offered)`);
    for (const issue of issues) problems.push(`${label}: ${issue}`);
  }
}
const seenFusion = new Set();
await checkFusionBundle('Slot 1 M3 (fusion2+attn1)', '?caps=versions,fusion,fusion2,attn1', FUSION_MODELS_V3, seenFusion, ['dino-w1c-attn']);
await checkFusionBundle('Slot 1 Option A (fusion2)', '?caps=versions,fusion,fusion2', FUSION_MODELS_V2, seenFusion, ['fusion-v2-head', 'fusion-v2-head-meta']);
await checkFusionBundle('Slot 1 fusion v1 (compat)', '?caps=versions,fusion', FUSION_MODELS, seenFusion, ['fusion-head', 'fusion-head-meta']);
{
  let present = 0;
  let valid = 0;
  const issues = [];
  for (const m of IMMATURE_MODELS) {
    const { s, got, bad } = await checkFile(m);
    if (!s) {
      console.log(`${m.role.padEnd(20)} ${m.name}: MISSING (optional: not offered)`);
      issues.push(`${m.path} is missing`);
      continue;
    }
    present++;
    console.log(`${m.role.padEnd(20)} ${m.name}: ${s.size} B, version "${m.version ?? contentVersion(got)}", sha256 ${got}${bad.length ? `: NOT OFFERED (${bad.join('; ')})` : ''}`);
    if (bad.length) issues.push(`${m.name}: ${bad.join('; ')}`);
    else valid++;
  }
  if (valid === IMMATURE_MODELS.length) {
    console.log(`ImmLep-v1 (immature1): READY (${valid}/${IMMATURE_MODELS.length} verified, offered to ?caps=versions,...,immature1 clients)`);
  } else if (present === 0) {
    console.log(`ImmLep-v1 (immature1): not installed (0/${IMMATURE_MODELS.length})`);
  } else {
    console.log(`ImmLep-v1 (immature1): INCOMPLETE (${valid}/${IMMATURE_MODELS.length} valid; fail-closed: not offered)`);
    for (const issue of issues) problems.push(`ImmLep-v1 (immature1): ${issue}`);
  }
}
// Pages from before model versions get L1 and B (server/offline-id.mjs COMPAT_MODELS): keep their files. A warning only.
for (const m of COMPAT_MODELS.filter(c => !models.some(x => x.name === c.name))) {
  const file = join(dir, m.path);
  const ok = (await stat(file).catch(() => null))?.isFile() && (!m.sha256 || (await sha(file)) === m.sha256);
  console.log(`for older pages: ${m.role.padEnd(16)} ${m.name}: ${ok ? 'present' : 'MISSING or other bytes (older open pages cannot download it)'}`);
}
for (const p of problems) console.error(`Problem: ${p}`);
process.exit(sexOffered && !problems.length ? 0 : 1);
