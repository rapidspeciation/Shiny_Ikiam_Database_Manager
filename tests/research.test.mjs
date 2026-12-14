import { test } from 'node:test';
import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, writeFileSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { research } from '../server/research.mjs';

test('private review writes one candidate, supports a neutral note and refuses a stale overwrite', t => {
  const dir = mkdtempSync(join(tmpdir(), 'sanger-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const path = '/api/research/sanger';
  const reviewer = { username: 'anna', role: 'reviewer' };
  const save = body => research(dir, path, 'POST', body, reviewer);
  writeFileSync(join(dir, 'candidates.json'), '[{"id":"cam:sex"},{"id":"cam:form"}]');
  const first = { id: 'cam:sex', revision: 0, verdict: null, comment: 'Check photo' };
  assert.throws(() => research(dir, path, 'GET', {}, { role: 'observer' }), { status: 403 });
  assert.throws(() => save({ ...first, id: '__proto__' }), { status: 400 });
  assert.throws(() => save({ ...first, verdict: true }), { status: 400 });
  assert.equal(save(first).verdict, null);
  assert.equal(save(first).revision, 1);
  assert.throws(() => save({ ...first, verdict: 'agree' }), { status: 409 });
  assert.equal(save({ ...first, revision: 1, verdict: 'agree' }).revision, 2);
  save({ ...first, id: 'cam:form', verdict: 'disagree' });
  const result = research(dir, path, 'GET', null, reviewer);
  assert.equal(result.answers['cam:sex'].comment, 'Check photo');
  assert.equal(result.answers['cam:form'].verdict, 'disagree');
  assert.deepEqual(JSON.parse(readFileSync(join(dir, 'verdicts.json'))), result.answers);
});

test('private photos require reviewer access, a listed candidate and an exact side', t => {
  const dir = mkdtempSync(join(tmpdir(), 'sanger-images-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  mkdirSync(join(dir, 'photos'));
  writeFileSync(join(dir, 'candidates.json'), '[{"cam":"CAM123456","views":{"d":null,"v":null}}]');
  const fetchPhoto = (name, role = 'reviewer') => research(dir, '/api/research/photos/' + name, 'GET', null, { role });
  for (const name of ['CAM123456d.jpg', 'CAM123456v.jpg', 'CAM123457d.jpg']) writeFileSync(join(dir, 'photos', name), name);
  for (const side of ['d', 'v']) {
    const file = 'CAM123456' + side + '.jpg';
    assert.equal(fetchPhoto(file).toString(), file);
    assert.throws(() => fetchPhoto(file, 'observer'), { status: 403 });
  }
  for (const name of ['CAM123457d.jpg', '../candidates.json', 'CAM123456x.jpg'])
    assert.throws(() => fetchPhoto(name), { status: 404 });
});
