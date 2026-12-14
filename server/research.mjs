// Private snapshots, never served as static assets. One local Node process owns the answers.
import { readFileSync, renameSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const read = path => JSON.parse(readFileSync(path, 'utf8'));
const reject = (status, code) => { throw Object.assign(new Error(code), { code, status }); };

export function research(dir, path, method, body, user) {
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
  if (method === 'GET') return { candidates, answers };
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
