// A stand-in for tools/identifier/worker.py (tests/identifier.test.mjs): the same lines on stdin and
// stdout. The photo's file says what to answer: "Genus species p" (a name and its probability),
// "slow" (no answer), "crash" (the process ends), or anything else (an error for that photo). "sleep <ms> <rest>":
// <rest> answered after that long. A JPEG's first two bytes (FF D8) before the text are skipped (tests/visitor-identify).
// `--idle <s>`: ends after that long without photos, as the real one does.
import { readFileSync } from 'node:fs';
import { createInterface } from 'node:readline';

const idle = Number(process.argv[process.argv.indexOf('--idle') + 1] || 600);
let timer = null;
const quiet = () => {
  clearTimeout(timer);
  timer = setTimeout(() => {
    process.stdout.write(`${JSON.stringify({ idle: true })}\n`);
    process.exit(0);
  }, idle * 1000);
};
const say = o => process.stdout.write(`${JSON.stringify(o)}\n`);
say({ ready: true, pid: process.pid });
// What libraries print goes to stderr in the real one; a stray line here must be ignored.
process.stdout.write('Loading something...\n');
quiet();
let loaded = false;
createInterface({ input: process.stdin }).on('line', line => {
  const job = JSON.parse(line);
  quiet();
  let text;
  try {
    const bytes = readFileSync(job.path);
    const offset =
      bytes[0] === 0xff && bytes[1] === 0xd8 && bytes[2] === 0xff
        ? 3
        : bytes[0] === 0xff && bytes[1] === 0xd8
          ? 2
          : bytes[0] === 0x89 && bytes[1] === 0x50 && bytes[2] === 0x4e && bytes[3] === 0x47
            ? 8
            : bytes.length >= 12 && bytes.subarray(0, 4).toString('ascii') === 'RIFF' && bytes.subarray(8, 12).toString('ascii') === 'WEBP'
              ? 12
              : 0;
    text = bytes.subarray(offset).toString('utf8').trim();
  } catch (e) {
    return say({ id: job.id, error: `FileNotFoundError: ${job.path}` });
  }
  const sleep = /^sleep (\d+) (.*)$/.exec(text);
  if (sleep) return setTimeout(() => answer(job, sleep[2]), Number(sleep[1]));
  answer(job, text);
});
function answer(job, text) {
  if (text === 'slow') return;
  if (text === 'crash') process.exit(3);
  const m = /^(\S+) (\S+) ([\d.]+)(?:\s+(.*))?$/.exec(text);
  if (!m) return say({ id: job.id, error: 'UnidentifiedImageError: cannot identify image file', errorCode: 'invalid_image' });
  const p = Number(m[3]);
  const extra = m[4] || '';
  const fakeImmature = extra.includes('larva')
    ? {
        triggered: true,
        stage: 'larva',
        route_score: 0.9612,
        decision_rank: 'species',
        family: { name: 'Erebidae', prob: 0.9987, raw_prob: 0.9884 },
        genus: { name: 'Syntomeida', prob: 0.9917, raw_prob: 0.9859 },
        species: { name: 'Syntomeida epilais', prob: 0.9387, raw_prob: 0.9859 },
        top3_genera: [{ name: 'Syntomeida', family: 'Erebidae', prob: 0.9917, raw_prob: 0.9859 }],
        cutoffs: { species: 0.9, genus: 0.85, family: 0.85 },
        model_version: 'immlep_v1_c1_s101_int8',
        abstain_reason: null,
      }
    : extra.includes('egg')
      ? {
          triggered: false,
          stage: 'egg',
          decision_rank: 'unsupported_stage',
          model_version: 'immlep_v1_c1_s101_int8',
          abstain_reason: 'unsupported_stage',
        }
      : null;
  if (job.op === 'predict_raw') {
    const nLeaves = extra.includes('full15300') ? 15300 : 12;
    const topName = `${m[1]} ${m[2]}`;
    const rest = Math.max(0, 1 - p);
    const each = rest / (nLeaves - 1);
    const fullLeaves = [[topName, p]];
    for (let i = 1; i < nLeaves; i++) fullLeaves.push([`Taxon${i} sp${i}`, each]);
    const cropStatus = job.box
      ? 'manual_bbox_square_letterbox'
      : job.yolo === false
        ? 'user_full_image_square_letterbox'
        : extra.includes('centre')
          ? 'centre_crop_fallback'
          : 'success';
    const out = {
      id: job.id,
      leaves: fullLeaves.slice(0, 64).map(([n, v]) => [n, Math.round(v * 1e5) / 1e5]),
      full_leaves: fullLeaves,
      leaf_distribution_complete: true,
      pipeline_revision: 'slot1-option-a-20261204',
      display_confidence: { species: 0.72, genus: 0.85, genera: { [m[1]]: 0.85 }, method: 'v3_11_beta_slot1' },
      beta_calibration: {
        method: 'v3_11_beta_slot1',
        species: { a: 0.88064, b: 0.979115, c: 0.944051 },
        genus: { a: 1.167092, b: 1.144634, c: 2.180142 },
      },
      sex_prediction: null,
      life_stage: { version: 'lifestage-cs6t-20261014', probs: { adult: 0.99, larva: 0.002, pupa: 0, egg: 0.003, label: 0.002, prep: 0.003 }, not_adult: 0.01, threshold: 0.51, flag: null },
      immature_id: fakeImmature,
      crop_status: cropStatus,
      wing_box: job.box ?? (job.yolo === false ? null : [0.05, 0.05, 0.95, 0.95]),
      boxes: job.box || job.yolo === false ? [] : [{ box: [0.05, 0.05, 0.95, 0.95], conf: 0.91 }],
      head: 'head_slot1_v3_26_mmi',
      ms: 5,
      pid: process.pid,
    };
    if (!loaded) out.loadMs = 10;
    loaded = true;
    return say(out);
  }
  const out = {
    id: job.id,
    species: [[`${m[1]} ${m[2]}`, p], [`${m[1]} other`, (1 - p) * 0.9], ['Tiny one', 0.004]],
    subspecies: [[`${m[1]} ${m[2]} ${m[2]}`, p * 0.8]],
    genus: [[m[1], Math.min(1, p + 0.05)]],
    top: [`${m[1]} ${m[2]} ${m[2]}`, p * 0.8],
    crop: job.box ? 'manual_bbox_square_letterbox' : text.includes('centre') ? 'centre_crop_fallback' : 'success',
    wingBox: null,
    prior: job.side ?? null,
    immature_id: fakeImmature,
    ms: 5,
    pid: process.pid,
  };
  if (!loaded) out.loadMs = 10;
  loaded = true;
  say(out);
}
process.stdin.on('end', () => process.exit(0));
