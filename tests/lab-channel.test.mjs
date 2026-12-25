// The Stable ↔ Lab switch (server/lab-channel.mjs): the signed cookie, who may have one, what Caddy is told
// (GET /api/lab/verify), and the staged copy that knows its people by that cookie. Everything fails closed.
import test from 'node:test';
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { createHash, createHmac, randomUUID } from 'node:crypto';
import http from 'node:http';
import { existsSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { configFromEnv, createApp } from '../server/index.mjs';
import { Store } from '../server/store.mjs';
import { LocalSheets } from '../server/sheets.mjs';
import { setPasswordHashCost } from '../server/auth.mjs';
import {
  LAB_TTL_SECONDS,
  VERIFY_HEADER,
  clearLabCookie,
  extractCookie,
  formatLabCookie,
  isLabAllowed,
  labConfigFromEnv,
  labSnapshotAt,
  labTtl,
  signLabCookie,
  signLabVerify,
  verifyLabCookie,
  verifyLabHeader,
} from '../server/lab-channel.mjs';

setPasswordHashCost(16);

const SECRET = 'a-test-secret-of-more-than-32-characters';
const ENV = { LAB_SWITCH_SECRET: SECRET, LAB_ALLOWED_USERS: 'franz' };
const franz = { id: 'f1', username: 'franz', active: true };
const sid = createHash('sha256').update('token').digest('hex');
const header = value => `other=1; ithomiini_lab=${value}`;

test('config: off without a real secret or without an allowlist', () => {
  assert.equal(labConfigFromEnv({}).enabled, false);
  assert.equal(labConfigFromEnv({ LAB_SWITCH_SECRET: SECRET }).enabled, false);
  assert.equal(labConfigFromEnv({ LAB_SWITCH_SECRET: SECRET, LAB_ALLOWED_USERS: ' , ' }).enabled, false);
  assert.equal(labConfigFromEnv({ LAB_ALLOWED_USERS: 'franz' }).enabled, false);
  assert.equal(labConfigFromEnv({ ...ENV, LAB_SWITCH_SECRET: 'short' }).enabled, false);
  assert.equal(labConfigFromEnv({ ...ENV, LAB_SWITCH_SECRET: 'replace-with-private-random-value-of-64-characters' }).enabled, false);
  assert.equal(labConfigFromEnv(ENV).enabled, true);
  assert.equal(labConfigFromEnv({ LAB_SWITCH_SECRET: SECRET, LAB_ALLOWED_USER_IDS: 'f1' }).enabled, true);
  // The app's own settings, with nothing set: nobody.
  assert.equal(configFromEnv({}).lab.enabled, false);
  assert.equal(configFromEnv({}).labChannelMode, false);
});

test('allowlist: by username or id, active accounts only, nobody when it is off', () => {
  const byName = labConfigFromEnv({ ...ENV, LAB_ALLOWED_USERS: 'Franz, other' });
  assert.equal(isLabAllowed(franz, byName), true);
  assert.equal(isLabAllowed({ ...franz, active: false }, byName), false);
  assert.equal(isLabAllowed({ id: 'x', username: 'boss', role: 'admin', active: true }, byName), false);
  assert.equal(isLabAllowed({ active: true }, byName), false);
  assert.equal(isLabAllowed(null, byName), false);
  const byId = labConfigFromEnv({ LAB_SWITCH_SECRET: SECRET, LAB_ALLOWED_USER_IDS: 'F1' });
  assert.equal(isLabAllowed(franz, byId), true);
  assert.equal(isLabAllowed({ ...franz, id: 'f2' }, byId), false);
  assert.equal(isLabAllowed(franz, labConfigFromEnv({ LAB_ALLOWED_USERS: 'franz' })), false);
  assert.equal(isLabAllowed(franz, undefined), false);
});

test('cookie: signed, bound to the session and the time; anything changed is refused', () => {
  const nowMs = Date.parse('2026-12-24T12:00:00Z');
  const token = signLabCookie({ user: franz, sessionIdHash: sid, secret: SECRET, ttlSeconds: 60, nowMs });
  const check = (value, options = {}) => verifyLabCookie(header(value), { secret: SECRET, sessionIdHash: sid, nowMs, ...options });
  assert.deepEqual(check(token), { uid: 'f1', usr: 'franz', sid, exp: nowMs / 1000 + 60 });
  assert.equal(check(token, { nowMs: nowMs + 59_000 })?.uid, 'f1');
  assert.equal(check(token, { nowMs: nowMs + 60_000 }), null, 'expired');
  assert.equal(check(token, { sessionIdHash: sid.replace(/^./, c => (c === '0' ? '1' : '0')) }), null, 'another session');
  assert.equal(check(token, { sessionIdHash: undefined }), null);
  assert.equal(check(token, { secret: `${SECRET}x` }), null, 'another secret');
  assert.equal(check(token, { secret: null }), null, 'no secret');

  const [version, payload, mac] = token.split('.');
  const claims = JSON.parse(Buffer.from(payload, 'base64url'));
  const forged = Buffer.from(JSON.stringify({ ...claims, uid: 'x', exp: claims.exp + 1000 })).toString('base64url');
  assert.equal(check([version, forged, mac].join('.')), null, 'changed claims');
  assert.equal(check([version, payload, mac.replace(/^./, c => (c === 'A' ? 'B' : 'A'))].join('.')), null, 'changed signature');
  assert.equal(check([version, payload, ''].join('.')), null);
  assert.equal(check([version, payload].join('.')), null);
  assert.equal(check(['v2', payload, mac].join('.')), null);
  assert.equal(check(`${token}.x`), null);
  assert.equal(check([version, payload, createHmac('sha256', '').update(payload).digest('base64url')].join('.')), null);
  assert.equal(check('x'.repeat(5000)), null);
  assert.equal(verifyLabCookie('', { secret: SECRET, sessionIdHash: sid }), null);
  assert.throws(() => signLabCookie({ user: franz, sessionIdHash: sid, secret: '' }));
  assert.throws(() => signLabCookie({ user: franz, secret: SECRET }));
});

test('verify header: Stable’s signed "yes" for those claims, good for 30 seconds', () => {
  const nowMs = Date.parse('2026-12-24T12:00:00Z');
  const claims = { uid: 'f1', usr: 'franz', sid, exp: 1 };
  const value = signLabVerify(claims, { secret: SECRET, nowMs });
  const check = (v, more = {}, c = claims) => verifyLabHeader(v, c, { secret: SECRET, nowMs, ...more });
  assert.equal(check(value), true);
  assert.equal(check(value, { nowMs: nowMs + 30_000 }), true);
  assert.equal(check(value, { nowMs: nowMs + 31_000 }), false, 'old');
  assert.equal(check(value, { nowMs: nowMs - 6_000 }), false, 'from the future');
  assert.equal(check(value, { secret: `${SECRET}x` }), false);
  assert.equal(check(value, { secret: null }), false);
  for (const other of [{ uid: 'x' }, { usr: 'x' }, { sid: 'x' }]) assert.equal(check(value, {}, { ...claims, ...other }), false);
  assert.equal(check(value, {}, null), false);
  for (const bad of [undefined, null, '', 'v1', `${value}x`, value.replace('v1', 'v2')]) assert.equal(check(bad), false);
  // One never passes for the other, though both are signed with the same secret.
  const token = signLabCookie({ user: franz, sessionIdHash: sid, secret: SECRET, nowMs });
  assert.equal(check(token), false);
  assert.equal(verifyLabCookie(header(value), { secret: SECRET, sessionIdHash: sid, nowMs }), null);
});

test('cookie: its attributes, and how long it lasts', () => {
  assert.equal(formatLabCookie('v', { secure: true, maxAge: 60 }), 'ithomiini_lab=v; Path=/; HttpOnly; SameSite=Lax; Max-Age=60; Secure');
  assert.equal(clearLabCookie({ secure: false }), 'ithomiini_lab=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0');
  assert.equal(extractCookie('xithomiini_lab=no; ithomiini_lab=a=b; ithomiini_lab=c', 'ithomiini_lab'), 'a=b');
  assert.equal(extractCookie(undefined, 'ithomiini_lab'), null);
  const now = Date.now();
  assert.equal(labTtl({ expiresAt: new Date(now + 14 * 86_400_000).toISOString() }, now), LAB_TTL_SECONDS);
  assert.equal(labTtl({ expiresAt: new Date(now + 60_000).toISOString() }, now), 60);
  assert.equal(labTtl({ expiresAt: new Date(now - 60_000).toISOString() }, now), 0);
});

test('when the copy was made: the file, else the setting, else nothing', () => {
  const dir = mkdtempSync(join(tmpdir(), 'lab-snapshot-at-'));
  try {
    const file = join(dir, 'snapshot.taken');
    assert.equal(labSnapshotAt({ LAB_SNAPSHOT_FILE: file, LAB_SNAPSHOT_AT: '2026-12-01T00:00:00Z' }), '2026-12-01T00:00:00Z');
    writeFileSync(file, '2026-12-24T10:00:00Z\n');
    assert.equal(labSnapshotAt({ LAB_SNAPSHOT_FILE: file, LAB_SNAPSHOT_AT: '2026-12-01T00:00:00Z' }), '2026-12-24T10:00:00Z');
    assert.equal(labSnapshotAt({ LAB_SNAPSHOT_AT: 'soon' }), null);
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
});

/** One app (in-memory data) with `config`; `call(method, path, {body, session, headers})`. */
async function start(config = {}, webRoot) {
  const store = new Store({ localMode: true }, { sheets: new LocalSheets({ Insectary_data: [{ row: 2, values: { Insectary_ID: 'B5B' } }] }) });
  await store.sync({ sheets: ['Insectary_data'] });
  const app = await createApp({ localMode: true, secureCookies: false, setupToken: 'test-setup-secret', syncIntervalMs: 0, basePath: '/', webRoot, ...config }, { store, skipInitialSync: true });
  const { port } = await app.listen(0, '127.0.0.1');
  const origin = `http://127.0.0.1:${port}`;
  const call = async (method, path, { body, cookies = [], csrf, headers = {} } = {}) => {
    const response = await fetch(origin + path, {
      method,
      headers: {
        ...(body ? { 'content-type': 'application/json' } : {}),
        ...(cookies.length ? { cookie: cookies.join('; ') } : {}),
        ...(csrf ? { 'x-csrf-token': csrf } : {}),
        ...headers,
      },
      body: body && JSON.stringify(body),
    });
    const text = await response.text();
    return {
      status: response.status,
      headers: response.headers,
      body: (response.headers.get('content-type') ?? '').startsWith('application/json') ? JSON.parse(text) : text,
      setCookies: response.headers.getSetCookie(),
    };
  };
  return { app, store, origin, call };
}
const signedIn = answer => ({ cookies: [answer.setCookies[0].split(';')[0]], csrf: answer.body.csrf });
const labValue = answer => answer.setCookies.find(c => c.startsWith('ithomiini_lab=')).split(';')[0];
/** The admin `boss`, the editor `ana` and `franz`, signed in. */
async function people(stable) {
  const boss = signedIn(await stable.call('POST', '/api/auth/setup', { body: { token: 'test-setup-secret', username: 'boss', password: 'secret1', displayName: 'Boss' } }));
  const out = { boss };
  for (const [username, role] of [['franz', 'admin'], ['ana', 'editor']]) {
    const made = await stable.call('POST', '/api/admin/users', { ...boss, body: { requestId: randomUUID(), username, password: 'secret1', role, displayName: username } });
    assert.equal(made.status, 201, JSON.stringify(made.body));
    out[username] = signedIn(await stable.call('POST', '/api/auth/login', { body: { username, password: 'secret1' } }));
  }
  return out;
}
const withLab = (person, value) => ({ ...person, cookies: [...person.cookies, value] });
/** Lab's settings: Stable is asked about every request. */
const labOf = (stable, env = {}) => ({ lab: labConfigFromEnv({ ...ENV, LAB_STABLE_URL: stable.origin, ...env }), labChannelMode: true });
/** Stable's signed "yes" for these cookies, as anyone holding them could read and keep it. */
const captured = async (stable, person) => ({ [VERIFY_HEADER]: (await stable.call('GET', '/api/lab/verify', { cookies: person.cookies })).headers.get(VERIFY_HEADER) });
/** The Lab copy with Stable's accounts (the snapshot: no session). */
function copyUsers(stable, lab) {
  const rows = stable.store.db.prepare('SELECT * FROM users').all();
  for (const r of rows) {
    const keys = Object.keys(r);
    lab.store.db.prepare(`INSERT OR REPLACE INTO users(${keys.join(',')}) VALUES(${keys.map(() => '?').join(',')})`).run(...keys.map(k => r[k]));
  }
  return rows;
}

test('switching: only the allowlist, with a session and its CSRF token; verify answers 200 only for that session', async () => {
  const s = await start({ lab: labConfigFromEnv(ENV) });
  try {
    const { boss, ana, franz } = await people(s);
    const lab = { channel: 'lab' };
    assert.equal((await s.call('POST', '/api/lab/channel', { body: lab })).status, 401);
    assert.equal((await s.call('POST', '/api/lab/channel', { body: lab, cookies: franz.cookies })).status, 403, 'no CSRF token');
    for (const other of [boss, ana]) {
      for (const body of [lab, { channel: 'stable' }]) {
        const refused = await s.call('POST', '/api/lab/channel', { ...other, body });
        assert.equal(refused.status, 403);
        assert.equal(refused.body.error.code, 'LAB_FORBIDDEN');
        assert.deepEqual(refused.setCookies, []);
      }
      assert.equal((await s.call('GET', '/api/bootstrap', other)).body.settings.labSwitchAllowed, false);
    }
    assert.equal((await s.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'x' } })).status, 400);

    const on = await s.call('POST', '/api/lab/channel', { ...franz, body: lab });
    assert.equal(on.status, 200);
    assert.deepEqual(on.body, { ok: true, channel: 'lab' });
    assert.match(on.setCookies[0], /^ithomiini_lab=v1\.[\w-]+\.[\w-]+; Path=\/; HttpOnly; SameSite=Lax; Max-Age=\d+$/);
    const value = labValue(on);

    const settings = (await s.call('GET', '/api/bootstrap', franz)).body.settings;
    assert.equal(settings.channel, 'stable');
    assert.equal(settings.labSwitchAllowed, true);
    assert.equal(settings.labSnapshotAt, null);

    const verify = options => s.call('GET', '/api/lab/verify', options);
    const ok = await verify(withLab(franz, value));
    assert.equal(ok.status, 200);
    assert.deepEqual(ok.body, { ok: true, channel: 'lab', user: 'franz' });
    assert.equal(ok.headers.get('x-ithomiini-lab-user'), 'franz');
    assert.equal(verifyLabHeader(ok.headers.get(VERIFY_HEADER), verifyLabCookie(value, { secret: SECRET, sessionIdHash: createHash('sha256').update(franz.cookies[0].split('=')[1]).digest('hex') }), { secret: SECRET }), true);
    assert.equal(ok.headers.get('cache-control'), 'no-store');
    const refused = async (options, status) => {
      const answer = await verify(options);
      assert.equal(answer.status, status, JSON.stringify(answer.body));
      assert.equal(answer.headers.get('cache-control'), 'no-store');
      assert.equal(answer.headers.get('x-ithomiini-lab-user'), null);
      assert.equal(answer.headers.get(VERIFY_HEADER), null);
    };
    await refused({}, 401);
    await refused({ cookies: [value] }, 401);
    await refused(franz, 403);
    // Someone else's sign-in with Franz's cookie, and a cookie signed (with the right secret) for a person not allowed.
    await refused(withLab(boss, value), 403);
    const bossSid = createHash('sha256').update(boss.cookies[0].split('=')[1]).digest('hex');
    const bossRow = s.store.db.prepare("SELECT id, username FROM users WHERE username='boss'").get();
    await refused(withLab(boss, `ithomiini_lab=${signLabCookie({ user: bossRow, sessionIdHash: bossSid, secret: SECRET })}`), 403);
    // Franz's session with a cookie that names another person.
    const franzSid = createHash('sha256').update(franz.cookies[0].split('=')[1]).digest('hex');
    await refused(withLab(franz, `ithomiini_lab=${signLabCookie({ user: bossRow, sessionIdHash: franzSid, secret: SECRET })}`), 403);
    await refused(withLab(franz, 'ithomiini_lab=1'), 403);
    await refused(withLab(franz, `${value}x`), 403);
    // Another sign-in of Franz's: that session has no Lab cookie of its own.
    const again = signedIn(await s.call('POST', '/api/auth/login', { body: { username: 'franz', password: 'secret1' } }));
    await refused(withLab(again, value), 403);
    // The account switched off, then the session ended.
    s.store.db.prepare("UPDATE users SET active=0 WHERE username='franz'").run();
    await refused(withLab(franz, value), 401);
    s.store.db.prepare("UPDATE users SET active=1 WHERE username='franz'").run();
    await refused(withLab(franz, `${value}x`), 403);
    assert.equal((await verify(withLab(franz, value))).status, 200);

    const off = await s.call('POST', '/api/lab/channel', { ...withLab(franz, value), body: { channel: 'stable' } });
    assert.equal(off.status, 200);
    assert.deepEqual(off.setCookies, ['ithomiini_lab=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0']);

    const out = await s.call('POST', '/api/auth/logout', { ...withLab(franz, value), body: {} });
    assert.equal(out.status, 200);
    assert.deepEqual(out.setCookies.map(c => c.split(';')[0]), ['ithomiini_session=', 'ithomiini_lab=']);
    for (const c of out.setCookies) assert.match(c, /Max-Age=0/);
    await refused(withLab(franz, value), 401);
  } finally {
    await s.app.close();
  }
});

test('not configured: no switch, no cookie, and even a well-signed one opens nothing', async () => {
  const s = await start({ lab: labConfigFromEnv({ LAB_ALLOWED_USERS: 'franz' }) });
  try {
    const { franz } = await people(s);
    assert.equal((await s.call('GET', '/api/bootstrap', franz)).body.settings.labSwitchAllowed, false);
    assert.equal((await s.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'lab' } })).status, 403);
    const own = createHash('sha256').update(franz.cookies[0].split('=')[1]).digest('hex');
    const row = s.store.db.prepare("SELECT id, username FROM users WHERE username='franz'").get();
    const value = `ithomiini_lab=${signLabCookie({ user: row, sessionIdHash: own, secret: SECRET })}`;
    assert.equal((await s.call('GET', '/api/lab/verify', withLab(franz, value))).status, 403);
  } finally {
    await s.app.close();
  }
});

test('a Lab that does not answer, or does not take the person: 503 and no cookie; one that does: the switch', async () => {
  let ready = { status: 200, body: { ok: true, channel: 'lab', user: { username: 'franz' } } };
  const backend = http.createServer((req, res) => {
    // Alive all the time: that is not enough.
    const answer = req.url === '/api/lab/ready' ? ready : { status: req.url === '/health' ? 200 : 404, body: { status: 'ok' } };
    res.writeHead(answer.status, { 'content-type': 'application/json' });
    res.end(JSON.stringify(answer.body));
  });
  await new Promise(done => backend.listen(0, '127.0.0.1', done));
  const s = await start({ lab: labConfigFromEnv({ ...ENV, LAB_BACKEND_URL: `http://127.0.0.1:${backend.address().port}/` }) });
  try {
    const { franz } = await people(s);
    const ask = () => s.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'lab' } });
    assert.equal((await ask()).status, 200);
    for (ready of [
      { status: 500, body: {} },
      { status: 401, body: { error: { code: 'AUTH_REQUIRED' } } },
      { status: 200, body: { ok: true, channel: 'lab', user: { id: 'x', username: 'ana' } } },
      { status: 200, body: { ok: true, channel: 'stable', user: { username: 'franz' } } },
    ]) {
      const sick = await ask();
      assert.equal(sick.status, 503);
      assert.equal(sick.body.error.code, 'LAB_UNAVAILABLE');
      assert.deepEqual(sick.setCookies, []);
    }
    await new Promise(done => (backend.close(done), backend.closeAllConnections()));
    const down = await ask();
    assert.equal(down.status, 503);
    assert.deepEqual(down.setCookies, []);
    // Back to Stable never needs Lab.
    assert.equal((await s.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'stable' } })).status, 200);
  } finally {
    backend.close();
    await s.app.close();
  }
});

test('the way out while Lab is down: no CSRF token, but only from a page of this address with a session', async () => {
  const s = await start({ lab: labConfigFromEnv(ENV) });
  try {
    const { franz } = await people(s);
    const reset = (headers, cookies = franz.cookies) => s.call('POST', '/api/lab/reset', { body: {}, cookies, headers });
    const good = await reset({ origin: s.origin, 'sec-fetch-site': 'same-origin' });
    assert.equal(good.status, 200);
    assert.deepEqual(good.setCookies, ['ithomiini_lab=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0']);
    // An older browser says no Sec-Fetch-Site: its Origin decides.
    assert.equal((await reset({ origin: s.origin })).status, 200);
    for (const headers of [{}, { 'sec-fetch-site': 'same-origin' }, { origin: 'https://evil.example' }, { origin: 'null' }, { origin: s.origin, 'sec-fetch-site': 'same-site' }, { origin: s.origin, 'sec-fetch-site': 'cross-site' }]) {
      const refused = await reset(headers);
      assert.equal(refused.status, 403, JSON.stringify(headers));
      assert.deepEqual(refused.setCookies, []);
    }
    assert.equal((await reset({ origin: s.origin, 'sec-fetch-site': 'same-origin' }, [])).status, 401);
    // Never by a link or an image.
    assert.equal((await s.call('GET', '/api/lab/reset', franz)).status, 404);
  } finally {
    await s.app.close();
  }
});

test('the Lab copy: Franz comes in with the cookies Stable gave him; nobody else does', async () => {
  const stable = await start({ lab: labConfigFromEnv(ENV) });
  const lab = await start({ ...labOf(stable), labSnapshotAt: '2026-12-24T10:00:00Z' });
  try {
    const { boss, franz } = await people(stable);
    // The snapshot: the accounts, no session.
    const rows = copyUsers(stable, lab);
    assert.equal(lab.store.db.prepare('SELECT count(*) n FROM sessions').get().n, 0);
    const value = labValue(await stable.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'lab' } }));
    const inLab = withLab(franz, value);

    const boot = await lab.call('GET', '/api/bootstrap', inLab);
    assert.equal(boot.status, 200);
    assert.equal(boot.body.user.username, 'franz');
    assert.equal(boot.body.csrf, franz.csrf, 'the same CSRF token as in Stable');
    assert.deepEqual(
      Object.fromEntries(['channel', 'labSwitchAllowed', 'labSnapshotAt'].map(k => [k, boot.body.settings[k]])),
      { channel: 'lab', labSwitchAllowed: true, labSnapshotAt: '2026-12-24T10:00:00Z' },
    );
    assert.equal((await lab.call('GET', '/api/auth/session', inLab)).body.csrf, franz.csrf);
    // Only Stable gives (or takes) the cookie.
    for (const channel of ['lab', 'stable']) {
      const minted = await lab.call('POST', '/api/lab/channel', { ...inLab, body: { channel } });
      assert.equal(minted.status, 403);
      assert.equal(minted.body.error.code, 'LAB_STABLE_ONLY');
      assert.deepEqual(minted.setCookies, []);
    }
    // A write in Lab: with that token, and only there.
    assert.equal((await lab.call('POST', '/api/staged', { ...inLab, csrf: undefined, body: {} })).status, 403);

    // A tab of the other version (its token says so) writes in neither; the switch and the sign-out work from any tab.
    const write = (s, who, page) => s.call('POST', '/api/staged', { ...who, csrf: `${who.csrf}~${page}`, body: {} });
    for (const [s, who, page] of [[lab, inLab, 'stable'], [stable, franz, 'lab']]) {
      const refused = await write(s, who, page);
      assert.equal(refused.status, 409);
      assert.equal(refused.body.error.code, 'CHANNEL_CHANGED');
    }
    assert.notEqual((await write(lab, inLab, 'lab')).body.error?.code, 'CHANNEL_CHANGED');
    assert.notEqual((await write(stable, franz, 'stable')).body.error?.code, 'CHANNEL_CHANGED');
    // The phone's photos for the AI: 403, which keeps them on the phone (lib/contribOutbox.ts gives them up on a 409).
    for (const [method, path] of [['POST', ''], ['DELETE', '/abc']]) {
      const kept = await stable.call(method, `/api/identify/contributions${path}`, { ...franz, csrf: `${franz.csrf}~lab`, body: {} });
      assert.equal(kept.status, 403);
      assert.equal(kept.body.error.code, 'CHANNEL_CHANGED');
    }
    // Reads too: 409, never this version's data nor a 404 (a save waiting in the other one would be dropped).
    const read = (s, who, page, path) => s.call('GET', path, { ...who, headers: { ...who.headers, 'x-ithomiini-channel': page } });
    for (const [s, who, own, other] of [[lab, inLab, 'lab', 'stable'], [stable, franz, 'stable', 'lab']]) {
      for (const path of ['/api/outbox/none', '/api/table?module=Insectary_data', '/api/pulse', '/api/summary']) {
        const refused = await read(s, who, other, path);
        assert.equal(refused.status, 409, path);
        assert.equal(refused.body.error.code, 'CHANNEL_CHANGED');
        assert.notEqual((await read(s, who, own, path)).status, 409, path);
      }
      assert.equal((await read(s, who, own, '/api/outbox/none')).status, 404);
      for (const path of ['/api/auth/session', '/api/bootstrap', '/health']) assert.equal((await read(s, who, other, path)).status, 200, path);
    }
    assert.equal((await stable.call('POST', '/api/lab/channel', { ...inLab, csrf: `${inLab.csrf}~lab`, body: { channel: 'stable' } })).status, 200);
    assert.equal((await stable.call('POST', '/api/staged', { ...franz, csrf: 'x~stable', body: {} })).status, 403);

    // Without the Lab cookie, with one that is not this session's, or as someone else: nothing but /health.
    const bossSid = createHash('sha256').update(boss.cookies[0].split('=')[1]).digest('hex');
    const bossCookie = `ithomiini_lab=${signLabCookie({ user: rows.find(r => r.username === 'boss'), sessionIdHash: bossSid, secret: SECRET })}`;
    // Franz's signed "yes" on the request helps none of them.
    const headers = await captured(stable, inLab);
    assert.ok(headers[VERIFY_HEADER]);
    for (const who of [{}, franz, boss, { ...franz, headers }, { ...withLab(boss, value), headers }, { ...withLab(boss, bossCookie), headers }, { ...withLab(franz, `${value}x`), headers }])
      for (const path of ['/api/bootstrap', '/api/table?module=Insectary_data', '/api/summary', '/api/auth/session', '/'])
        assert.equal((await lab.call('GET', path, who)).status, 401, `${path} ${JSON.stringify(who.cookies)}`);
    assert.equal((await lab.call('GET', '/health')).status, 200);
    // A session row that did reach the copy opens nothing.
    for (const [who, name] of [[boss, 'boss'], [franz, 'franz']]) {
      const hash = createHash('sha256').update(who.cookies[0].split('=')[1]).digest('hex');
      lab.store.db.prepare('INSERT INTO sessions(id_hash,user_id,csrf_hash,expires_at,created_at) VALUES(?,?,?,?,?)').run(hash, rows.find(r => r.username === name).id, 'x', '2999-01-01T00:00:00Z', '2026-01-01T00:00:00Z');
      assert.equal((await lab.call('GET', '/api/bootstrap', who)).status, 401);
    }

    // Signing in and invitations are Stable's: a session made here would sign him out of both.
    for (const path of ['/api/auth/login', '/api/auth/setup', '/api/auth/reset', '/api/auth/reset/request', '/api/invitations/accept'])
      assert.equal((await lab.call('POST', path, { ...inLab, body: { username: 'franz', password: 'secret1' } })).body.error.code, 'LAB_STABLE_ONLY', path);
    assert.equal((await lab.call('POST', '/api/auth/login', { body: { username: 'franz', password: 'secret1' } })).status, 401);
    // The phone's photos for the AI wait for Stable (507 keeps them on the phone).
    for (const [method, path] of [['POST', ''], ['GET', '/mine'], ['DELETE', '/abc']])
      assert.equal((await lab.call(method, `/api/identify/contributions${path}`, { ...inLab, ...(method === 'POST' ? { body: {} } : {}) })).status, 507);

    // Each answer says which version gave it (public/sw.js keeps them apart by it).
    for (const [s, who, channel] of [[lab, inLab, 'lab'], [stable, franz, 'stable']])
      for (const path of ['/api/auth/session', '/api/bootstrap', '/api/table?module=Insectary_data', '/api/specimens', '/api/ids']) {
        const { headers: said } = await s.call('GET', path, who);
        assert.equal(said.get('x-ithomiini-channel'), channel, path);
        assert.equal(said.get('vary'), 'Accept-Encoding, X-Ithomiini-Channel', path);
      }

    // The same sheet has another tag in each channel.
    const tag = async (s, who) => (await s.call('GET', '/api/table?module=Insectary_data', who)).headers.get('etag');
    assert.notEqual(await tag(lab, inLab), await tag(stable, franz));

    lab.store.db.exec('DELETE FROM sessions');
    // An account of that name with another id (an older copy) is taken by its name; one switched off in the copy is not.
    lab.store.db.prepare("UPDATE users SET active=0 WHERE username='franz'").run();
    assert.equal((await lab.call('GET', '/api/bootstrap', inLab)).status, 401);
    lab.store.db.prepare("UPDATE users SET active=1, id='older-id' WHERE username='franz'").run();
    assert.equal((await lab.call('GET', '/api/bootstrap', inLab)).body.user.id, 'older-id');
  } finally {
    await stable.app.close();
    await lab.app.close();
  }
});

test('Stable and Lab together: the switch once Lab takes the sign-in; a sign-out in Stable closes Lab at once', async () => {
  const switching = labConfigFromEnv(ENV);
  const stable = await start({ lab: switching });
  const lab = await start(labOf(stable));
  const otherSecret = await start(labOf(stable, { LAB_SWITCH_SECRET: `${SECRET}-other` }));
  const lostStable = await start(labOf(stable, { LAB_STABLE_URL: 'http://127.0.0.1:1' }));
  try {
    const { franz } = await people(stable);
    const ask = async backend => {
      switching.backendUrl = backend.origin;
      return stable.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'lab' } });
    };
    assert.equal((await ask(lab)).status, 503, 'the copy lacks the account');
    copyUsers(stable, lab);
    copyUsers(stable, lostStable);
    copyUsers(stable, otherSecret);
    assert.equal((await ask(otherSecret)).status, 503, 'another secret there');
    assert.equal((await ask(stable)).status, 503, 'not a Lab copy');
    assert.equal((await ask(lostStable)).status, 503, 'it cannot ask Stable');
    const on = await ask(lab);
    assert.equal(on.status, 200);

    // Straight to Lab's port, without Caddy: the same.
    const cookies = withLab(franz, labValue(on));
    assert.equal((await lab.call('GET', '/api/bootstrap', cookies)).status, 200);
    // Stable's "yes" kept from before the sign-out, still within its 30 seconds.
    const replay = { ...cookies, headers: await captured(stable, cookies) };
    assert.ok(replay.headers[VERIFY_HEADER]);
    assert.equal((await lab.call('GET', '/api/bootstrap', replay)).status, 200);
    // Stable's question is never answered by Lab.
    assert.equal((await lab.call('GET', '/api/lab/verify', cookies)).body.error.code, 'LAB_STABLE_ONLY');

    assert.equal((await stable.call('POST', '/api/auth/logout', { ...cookies, body: {} })).status, 200);
    assert.equal((await lab.call('GET', '/api/bootstrap', cookies)).status, 401);
    for (const path of ['/api/bootstrap', '/api/table?module=Insectary_data', '/api/lab/ready', '/'])
      assert.equal((await lab.call('GET', path, replay)).status, 401, `replayed after the sign-out: ${path}`);
    assert.equal((await lab.call('POST', '/api/staged', { ...replay, body: {} })).status, 401);
    await stable.app.close();
    assert.equal((await lab.call('GET', '/api/bootstrap', replay)).status, 401, 'Stable down: closed');
  } finally {
    await Promise.allSettled([stable, lab, lostStable, otherSecret].map(s => s.app.close()));
  }
});

test('out of Lab after leaving the allowlist; a fresh sign-in ends a Lab cookie left by another', async () => {
  const switching = labConfigFromEnv(ENV);
  const s = await start({ lab: switching });
  try {
    const { franz, ana } = await people(s);
    const value = labValue(await s.call('POST', '/api/lab/channel', { ...franz, body: { channel: 'lab' } }));
    switching.users = ['someone'];
    const post = (who, channel) => s.call('POST', '/api/lab/channel', { ...who, body: { channel } });
    assert.equal((await post(franz, 'stable')).status, 403, 'no Lab cookie');
    assert.equal((await post(withLab(franz, value), 'lab')).status, 403);
    for (const who of [withLab(franz, value), withLab(ana, 'ithomiini_lab=old')]) {
      const out = await post(who, 'stable');
      assert.equal(out.status, 200);
      assert.deepEqual(out.setCookies, ['ithomiini_lab=; Path=/; HttpOnly; SameSite=Lax; Max-Age=0']);
    }

    const login = cookies => s.call('POST', '/api/auth/login', { cookies, body: { username: 'ana', password: 'secret1' } });
    const fresh = await login([value]);
    assert.equal(fresh.status, 200);
    assert.deepEqual(fresh.setCookies.map(c => c.split('=')[0]), ['ithomiini_session', 'ithomiini_lab']);
    assert.match(fresh.setCookies[1], /^ithomiini_lab=; .*Max-Age=0/);
    assert.deepEqual((await login([])).setCookies.map(c => c.split('=')[0]), ['ithomiini_session']);
    assert.deepEqual((await s.call('POST', '/api/auth/login', { cookies: [value], body: { username: 'ana', password: 'wrong' } })).setCookies, []);
  } finally {
    await s.app.close();
  }
});

test('Lab mode starts only as a copy of its own: local data, a loopback address, no open login', async () => {
  const url = { LAB_STABLE_URL: 'http://127.0.0.1:8794' };
  const lab = labConfigFromEnv({ ...ENV, ...url });
  const short = labConfigFromEnv({ ...ENV, ...url, LAB_SWITCH_SECRET: 'short' });
  const example = labConfigFromEnv({ ...ENV, ...url, LAB_SWITCH_SECRET: 'replace-with-private-random-value-of-64-characters' });
  const nobody = labConfigFromEnv({ ...url, LAB_SWITCH_SECRET: SECRET });
  for (const config of [
    { localMode: false },
    { localMode: true, host: '0.0.0.0' },
    { localMode: true, labOpenLogin: true },
    { localMode: true, lab: labConfigFromEnv({ LAB_ALLOWED_USERS: 'franz', ...url }) },
    { localMode: true, lab: labConfigFromEnv(ENV) },
    { localMode: true, lab: short },
    { localMode: true, lab: example },
    { localMode: true, lab: nobody },
  ])
    await assert.rejects(createApp({ lab, labChannelMode: true, ...config }, {}), { code: 'LAB_CHANNEL_REFUSED' });
});

test('the page, sw.js and version.json are never cached once the address has two channels', async () => {
  const webRoot = mkdtempSync(join(tmpdir(), 'lab-static-'));
  mkdirSync(join(webRoot, 'assets'));
  writeFileSync(join(webRoot, 'index.html'), '<!doctype html><html><head></head></html>');
  writeFileSync(join(webRoot, 'sw.js'), '//');
  writeFileSync(join(webRoot, 'version.json'), '{}');
  writeFileSync(join(webRoot, 'assets', 'a-1.js'), '//');
  const on = await start({ lab: labConfigFromEnv(ENV) }, webRoot);
  const off = await start({}, webRoot);
  try {
    for (const path of ['/', '/index.html', '/inicio', '/sw.js', '/version.json']) {
      const answer = await on.call('GET', path, { headers: { accept: '*/*' } });
      assert.equal(answer.status, 200, path);
      assert.equal(answer.headers.get('cache-control'), 'no-store', path);
      assert.equal(answer.headers.get('vary'), 'Cookie, Accept-Encoding', path);
      if (path === '/sw.js' || path === '/version.json') {
        const tag = (await off.call('GET', path)).headers.get('etag');
        assert.ok(tag);
        const switched = await on.call('GET', path, { headers: { 'if-none-match': tag } });
        assert.equal(switched.status, 200, path);
        assert.equal(switched.headers.get('etag'), null, path);
      }
    }
    assert.equal((await on.call('GET', '/assets/a-1.js')).headers.get('cache-control'), 'public, max-age=31536000, immutable');
    // Without the switch: as before.
    assert.equal((await off.call('GET', '/')).headers.get('cache-control'), 'no-cache');
    assert.equal((await off.call('GET', '/sw.js')).headers.get('cache-control'), 'public, max-age=3600');
  } finally {
    await on.app.close();
    await off.app.close();
    rmSync(webRoot, { recursive: true, force: true });
  }
});

test('APP_PORT: 8794 unless set; 0 takes a free port and writes it to APP_PORT_FILE', async () => {
  assert.equal(configFromEnv({}).port, 8794);
  assert.equal(configFromEnv({ APP_PORT: '' }).port, 8794);
  assert.equal(configFromEnv({ APP_PORT: '0' }).port, 0);
  assert.equal(configFromEnv({ APP_PORT: '9000' }).port, 9000);
  const dir = mkdtempSync(join(tmpdir(), 'lab-port-'));
  const file = join(dir, 'port');
  const env = Object.fromEntries(['PATH', 'HOME', 'NODE_OPTIONS', 'NOAI_GUARD_PARENT', 'NOAI_GUARD_LOG'].filter(k => process.env[k]).map(k => [k, process.env[k]]));
  const child = spawn(process.execPath, [fileURLToPath(new URL('../server/index.mjs', import.meta.url))], {
    env: { ...env, HOME: dir, LOCAL_MODE: '1', APP_PORT: '0', APP_PORT_FILE: file, APP_BASE_PATH: '/', DATABASE_PATH: join(dir, 'app.sqlite'), SYNC_INTERVAL_MS: '0' },
    stdio: ['ignore', 'pipe', 'pipe'],
  });
  let said = '';
  child.stdout.on('data', d => (said += d));
  child.stderr.on('data', d => (said += d));
  const gone = new Promise(done => child.once('exit', done));
  try {
    for (let i = 0; i < 300 && !existsSync(file) && child.exitCode === null; i++) await new Promise(done => setTimeout(done, 100));
    assert.ok(existsSync(file), said);
    const text = readFileSync(file, 'utf8');
    assert.match(text, /^\d+\n$/);
    const port = Number(text);
    assert.ok(port > 0 && port !== 8794);
    assert.equal((await (await fetch(`http://127.0.0.1:${port}/health`)).json()).status, 'ok');
  } finally {
    child.kill('SIGTERM');
    await gone;
    rmSync(dir, { recursive: true, force: true });
  }
});
