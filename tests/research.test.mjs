import { test } from 'node:test';
import assert from 'node:assert/strict';
import { mkdirSync, mkdtempSync, writeFileSync, readFileSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { DatabaseSync } from 'node:sqlite';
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

test('enriches sanger candidates with normalized envelope boxes from sqlite without mutating disk', t => {
  const dir = mkdtempSync(join(tmpdir(), 'sanger-envelope-'));
  t.after(() => rmSync(dir, { recursive: true, force: true }));
  const candidatesPath = join(dir, 'candidates.json');
  const rawCandidates = [
    { id: 'CAM000001:sex', cam: 'CAM000001', views: { d: [0.2, 0.2, 0.8, 0.8], v: [0.2, 0.2, 0.8, 0.8] } },
    { id: 'CAM000002:sex', cam: 'CAM000002', views: { d: null, v: null } },
    { id: 'CAM000003:sex', cam: 'CAM000003', views: { v: null } },
    {
      id: 'CAM000004:sex',
      cam: 'CAM000004',
      views: { d: null, v: null },
      envelope: { side: 'v', box: [0.1, 0.2, 0.3, 0.4], turned: 90 },
    },
    { id: 'CAM000005:sex', cam: 'CAM000005', views: { d: null, v: null } },
    { id: 'CAM000006:sex', cam: 'CAM000006', views: { d: null, v: null } },
  ];
  const initialJson = JSON.stringify(rawCandidates);
  writeFileSync(candidatesPath, initialJson);

  const db = new DatabaseSync(':memory:');
  t.after(() => db.close());
  db.exec(`CREATE TABLE envelope_readings(
    name TEXT PRIMARY KEY, cam TEXT NOT NULL, view TEXT, bbox_json TEXT,
    turned INTEGER NOT NULL DEFAULT 0, size_json TEXT, camid_conf REAL
  )`);
  const insert = db.prepare(
    'INSERT INTO envelope_readings(name, cam, view, bbox_json, turned, size_json, camid_conf) VALUES (?,?,?,?,?,?,?)',
  );
  // CAM000001: prefers dorsal over ventral, and exact stem (CAM000001d / _d) over suffixed d2 even if d2 has higher conf;
  // also tests clamping and wide=true on landscape photo (1600x1000)
  insert.run('CAM000001v', 'CAM000001', 'ventral', '[100,100,500,500]', 0, '[1000,1000]', 0.99);
  insert.run('CAM000001d2', 'CAM000001', 'dorsal', '[10,20,210,420]', 0, '[1600,1000]', 0.99);
  insert.run('CAM000001d', 'CAM000001', 'dorsal', '[-20,100,800,1100]', 180, '[1600,1000]', 0.85);
  // CAM000002: only ventral reading exists (via name suffix fallback when view is null); portrait photo -> wide=false
  insert.run('CAM000002v.jpg', 'CAM000002', null, '[125,250,375,750]', 0, '[500,1000]', 0.88);
  // CAM000003: dorsal reading exists in DB, but candidate.views only has 'v' -> must fall back to 'v'; square photo omits wide
  insert.run('CAM000003d', 'CAM000003', 'dorsal', '[0,0,500,500]', 0, '[1000,1000]', 0.99);
  insert.run('CAM000003v', 'CAM000003', 'ventral', '[100,200,600,800]', 270, '[1000,1000]', 0.77);
  // CAM000004: explicit envelope in candidates.json must be preserved even though DB has dorsal
  insert.run('CAM000004d', 'CAM000004', 'dorsal', '[0,0,900,900]', 0, '[1000,1000]', 1.0);
  // CAM000005: rejects null bbox, null-element bbox ([null,0,50,50]), and degenerate box (x1 <= x0)
  insert.run('CAM000005d', 'CAM000005', 'dorsal', null, 0, '[1000,1000]', 0.9);
  insert.run('CAM000005d2', 'CAM000005', 'dorsal', '[null,0,50,50]', 0, '[100,100]', 0.95);
  insert.run('CAM000005v', 'CAM000005', 'ventral', '[60,10,60,80]', 0, '[100,100]', 0.95);
  // CAM000006: unsupported angle (45°) and non-numeric turned coerce to 0
  insert.run('CAM000006d', 'CAM000006', 'dorsal', '[10,20,60,80]', 45, '[100,100]', 0.9);
  insert.run('CAM000006v', 'CAM000006', 'ventral', '[10,20,60,80]', 'bad', '[100,100]', 0.9);

  const reviewer = { username: 'anna', role: 'reviewer' };
  const result = research(dir, '/api/research/sanger', 'GET', null, reviewer, { db });

  assert.deepEqual(result.candidates[0].envelope, { side: 'd', box: [0, 0.1, 0.5, 1], turned: 180, wide: true });
  assert.deepEqual(result.candidates[1].envelope, { side: 'v', box: [0.25, 0.25, 0.75, 0.75], turned: 0, wide: false });
  assert.deepEqual(result.candidates[2].envelope, { side: 'v', box: [0.1, 0.2, 0.6, 0.8], turned: 270 });
  assert.deepEqual(result.candidates[3].envelope, { side: 'v', box: [0.1, 0.2, 0.3, 0.4], turned: 90 });
  assert.equal('envelope' in result.candidates[4], false);
  assert.deepEqual(result.candidates[5].envelope, { side: 'd', box: [0.1, 0.2, 0.6, 0.8], turned: 0 });
  assert.equal(readFileSync(candidatesPath, 'utf8'), initialJson);

  // Verify non-numeric turned also coerces to 0 when it is the selected row
  db.exec("DELETE FROM envelope_readings WHERE name = 'CAM000006d'");
  const afterDelete = research(dir, '/api/research/sanger', 'GET', null, reviewer, { db });
  assert.deepEqual(afterDelete.candidates[5].envelope, { side: 'v', box: [0.1, 0.2, 0.6, 0.8], turned: 0 });

  // Omitted store or DB without envelope_readings degrades gracefully
  const withoutStore = research(dir, '/api/research/sanger', 'GET', null, reviewer);
  assert.equal('envelope' in withoutStore.candidates[0], false);
  assert.deepEqual(withoutStore.candidates[3].envelope, { side: 'v', box: [0.1, 0.2, 0.3, 0.4], turned: 90 });

  const emptyDb = new DatabaseSync(':memory:');
  t.after(() => emptyDb.close());
  const withoutTable = research(dir, '/api/research/sanger', 'GET', null, reviewer, { db: emptyDb });
  assert.equal('envelope' in withoutTable.candidates[0], false);
});
