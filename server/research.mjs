// Private snapshots, never served as static assets. One local Node process owns the answers.
import { readFileSync, renameSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';
import { nameView } from './photodata.mjs';

const read = path => JSON.parse(readFileSync(path, 'utf8'));
const reject = (status, code) => { throw Object.assign(new Error(code), { code, status }); };
const round4 = n => Math.round(Math.min(Math.max(n, 0), 1) * 10000) / 10000;
const isFiniteNum = n => typeof n === 'number' && Number.isFinite(n);
const EXACT_STEM = /^CAM\d{6}_?[dv]$/i;
const stemOf = name => String(name ?? '').trim().replace(/\.[a-z0-9]+$/i, '');

function parseJson(text) {
  try {
    return JSON.parse(text);
  } catch {
    return null;
  }
}

function readingSide(row) {
  const view = String(row.view ?? '').trim().toLowerCase();
  if (view === 'd' || view === 'dorsal') return 'd';
  if (view === 'v' || view === 'ventral') return 'v';
  return nameView(row.name);
}

function normalizeBox(bboxJson, sizeJson) {
  const bbox = parseJson(bboxJson);
  const size = parseJson(sizeJson);
  if (!Array.isArray(bbox) || bbox.length !== 4 || !Array.isArray(size) || size.length !== 2) return null;
  if (!bbox.every(isFiniteNum) || !size.every(isFiniteNum)) return null;
  const [x0, y0, x1, y1] = bbox;
  const [w, h] = size;
  if (w <= 0 || h <= 0 || x1 <= x0 || y1 <= y0) return null;
  const box = [round4(x0 / w), round4(y0 / h), round4(x1 / w), round4(y1 / h)];
  if (!(box[2] > box[0] && box[3] > box[1])) return null;
  return { box, ...(w !== h ? { wide: w > h } : {}) };
}

function lookupEnvelope(stmt, candidate) {
  if (!candidate?.cam || !candidate.views || typeof candidate.views !== 'object') return null;
  const matches = [];
  for (const row of stmt.all(candidate.cam)) {
    const side = readingSide(row);
    if ((side !== 'd' && side !== 'v') || !Object.hasOwn(candidate.views, side)) continue;
    const norm = normalizeBox(row.bbox_json, row.size_json);
    if (!norm) continue;
    const rawTurn = isFiniteNum(row.turned) ? row.turned : 0;
    const normTurn = ((rawTurn % 360) + 360) % 360;
    const turned = [0, 90, 180, 270].includes(normTurn) ? normTurn : 0;
    const exact = EXACT_STEM.test(stemOf(row.name));
    const conf = isFiniteNum(row.camid_conf) ? row.camid_conf : -Infinity;
    matches.push({ side, box: norm.box, wide: norm.wide, turned, exact, conf });
  }
  if (!matches.length) return null;
  matches.sort((a, b) => {
    if (a.side !== b.side) return a.side === 'd' ? -1 : 1;
    if (a.exact !== b.exact) return a.exact ? -1 : 1;
    return b.conf - a.conf;
  });
  const best = matches[0];
  return {
    side: best.side,
    box: best.box,
    turned: best.turned,
    ...(best.wide !== undefined ? { wide: best.wide } : {}),
  };
}

function enrichEnvelopes(candidates, store) {
  const db = store?.db;
  if (!db || !Array.isArray(candidates)) return candidates;
  let hasTable = false;
  try {
    hasTable = Boolean(db.prepare("SELECT 1 FROM sqlite_master WHERE type='table' AND name='envelope_readings'").get());
  } catch {
    return candidates;
  }
  if (!hasTable) return candidates;
  const stmt = db.prepare(
    'SELECT name, view, bbox_json, turned, size_json, camid_conf FROM envelope_readings WHERE cam = ? AND bbox_json IS NOT NULL AND size_json IS NOT NULL',
  );
  return candidates.map(candidate => {
    if (!candidate || Object.hasOwn(candidate, 'envelope')) return candidate;
    const envelope = lookupEnvelope(stmt, candidate);
    return envelope ? { ...candidate, envelope } : candidate;
  });
}

export function research(dir, path, method, body, user, store = null) {
  if (!dir || !['reviewer', 'admin'].includes(user.role)) reject(403, 'FORBIDDEN');
  if (path === '/api/research/sequencing' && method === 'GET') return read(join(dir, 'sequencing.json'));
  const fileName = /^\/api\/research\/photos\/(CAM\d{6})([dv])\.jpg$/.exec(path);
  if (fileName && method === 'GET') {
    const row = read(join(dir, 'candidates.json')).find(r => r.cam === fileName[1]);
    if (!row?.views || !Object.hasOwn(row.views, fileName[2])) reject(404, 'NOT_FOUND');
    try {
      return readFileSync(join(dir, 'photos', fileName[1] + fileName[2] + '.jpg'));
    } catch (error) {
      if (error.code === 'ENOENT') reject(404, 'NOT_FOUND');
      throw error;
    }
  }
  if (path !== '/api/research/sanger') reject(404, 'NOT_FOUND');
  const candidates = read(join(dir, 'candidates.json'));
  const file = join(dir, 'verdicts.json');
  let answers = {};
  try {
    answers = read(file);
  } catch (error) {
    if (error.code !== 'ENOENT') throw error;
  }
  if (method === 'GET') return { candidates: enrichEnvelopes(candidates, store), answers };
  if (method !== 'POST') reject(405, 'METHOD_NOT_ALLOWED');
  const { id, verdict, comment, revision } = body ?? {};
  if (!candidates.some(c => c.id === id) || ![null, 'agree', 'disagree'].includes(verdict) ||
      typeof comment !== 'string' || comment.length > 4000 || !Number.isSafeInteger(revision))
    reject(400, 'INVALID_ANSWER');
  const previous = answers[id];
  // Do not overwrite a newer phone/desktop answer. A retry of a lost response is safe.
  if ((previous?.revision ?? 0) !== revision) {
    if (previous && previous.comment === comment.trim() && previous.verdict === verdict) return previous;
    reject(409, 'ANSWER_CHANGED');
  }
  answers[id] = { verdict, comment: comment.trim(), revision: revision + 1, at: new Date().toISOString(), by: user.username };
  writeFileSync(file + '.tmp', JSON.stringify(answers, null, 2) + '\n', { mode: 0o600, flush: true });
  renameSync(file + '.tmp', file);
  return answers[id];
}
