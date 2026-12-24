// The Stable ↔ Lab switch on the app's own address (deploy/Caddyfile.fragment): a person on the allowlist asks Stable
// for the signed cookie `ithomiini_lab`; while the browser sends it, Caddy asks Stable (GET /api/lab/verify) on every
// request and passes the verified ones to the staged copy (deploy/ithomiini-lab.service, a snapshot of its own).
//
// The cookie alone opens nothing: it is bound to the sign-in it was made under (the hash of that session's token) and
// to the person, and each check also needs that session to be live and the person to be on the allowlist still. Lab
// cannot see that by itself (its database has no sessions), so it asks Stable about every request (LAB_STABLE_URL),
// whatever address it came by: a sign-out in Stable closes Lab at once, on its own port too.
// Everything fails closed: without LAB_SWITCH_SECRET, or with nobody on the allowlist, there is no Lab for anyone.

import { createHash, createHmac, timingSafeEqual } from 'node:crypto';
import { readFileSync } from 'node:fs';
import { publicUser } from './auth.mjs';

export const LAB_COOKIE = 'ithomiini_lab';
const SESSION_COOKIE = 'ithomiini_session';
/** Stable's signed "yes" (GET /api/lab/verify), read by Lab from Stable's own answer only: on a request it counts for nothing. */
export const VERIFY_HEADER = 'x-ithomiini-lab-verify';
export const VERIFY_TTL_SECONDS = 30;
/** How long a switch to Lab lasts at most (never longer than the sign-in it was made under). */
export const LAB_TTL_SECONDS = 7 * 24 * 60 * 60;
/** A shorter secret, or the example file's placeholder, counts as none. */
const MIN_SECRET = 32;
const VERSION = 'v1';

const sha256 = text => createHash('sha256').update(text).digest('hex');
const list = value =>
  String(value ?? '')
    .split(',')
    .map(s => s.trim().toLowerCase())
    .filter(Boolean);

/**
 * LAB_SWITCH_SECRET (shared by Stable and Lab, 32 characters or more), LAB_ALLOWED_USERS (usernames) and
 * LAB_ALLOWED_USER_IDS (users.id), LAB_BACKEND_URL (Stable only: asked whether it takes the person before a switch to
 * Lab), LAB_STABLE_URL (Lab only, required there: Stable, asked about every request).
 */
const address = value => String(value ?? '').trim().replace(/\/+$/, '') || null;
export function labConfigFromEnv(env = {}) {
  const given = String(env.LAB_SWITCH_SECRET ?? '').trim();
  const secret = given.length >= MIN_SECRET && !/^replace-with/i.test(given) ? given : null;
  const users = list(env.LAB_ALLOWED_USERS);
  const userIds = list(env.LAB_ALLOWED_USER_IDS);
  return {
    enabled: Boolean(secret && (users.length || userIds.length)),
    secret,
    users,
    userIds,
    backendUrl: address(env.LAB_BACKEND_URL),
    stableUrl: address(env.LAB_STABLE_URL),
  };
}

/** When the Lab's data was copied: LAB_SNAPSHOT_FILE (scripts/lab-snapshot.sh writes it), else LAB_SNAPSHOT_AT. */
export function labSnapshotAt(env = {}) {
  let text = '';
  if (env.LAB_SNAPSHOT_FILE)
    try {
      text = readFileSync(env.LAB_SNAPSHOT_FILE, 'utf8').trim();
    } catch {
      /* no snapshot written yet */
    }
  text ||= String(env.LAB_SNAPSHOT_AT ?? '').trim();
  return text && !Number.isNaN(Date.parse(text)) ? text : null;
}

/** Whether this account (publicUser's shape) may use Lab: active, and on the allowlist by username or id. */
export function isLabAllowed(user, cfg) {
  if (!cfg?.enabled || user?.active !== true) return false;
  return (
    (Boolean(user.username) && cfg.users.includes(String(user.username).toLowerCase())) ||
    (Boolean(user.id) && cfg.userIds.includes(String(user.id).toLowerCase()))
  );
}

/** A cookie's value from a Cookie header (the first of that name, as getSession takes it), or null. */
export function extractCookie(cookieHeader, name) {
  for (const part of String(cookieHeader ?? '').split(';')) {
    const text = part.trim();
    if (text.startsWith(`${name}=`)) return text.slice(name.length + 1) || null;
  }
  return null;
}

// `purpose` is part of what is signed: a cookie never passes for a verify header, nor the other way round.
const signature = (payload, secret, purpose) => createHmac('sha256', secret).update(`${purpose}:${VERSION}.${payload}`).digest('base64url');
/** `v1.<payload>.<HMAC-SHA256>`. */
function seal(claims, secret, purpose) {
  const payload = Buffer.from(JSON.stringify(claims)).toString('base64url');
  return `${VERSION}.${payload}.${signature(payload, secret, purpose)}`;
}
/** The claims of a value sealed here for `purpose`; null when anything in it was changed. */
function unseal(value, secret, purpose) {
  if (!secret || typeof value !== 'string' || !value || value.length > 2048) return null;
  const parts = value.split('.');
  if (parts.length !== 3 || parts[0] !== VERSION) return null;
  const expected = Buffer.from(signature(parts[1], secret, purpose));
  const given = Buffer.from(parts[2]);
  if (expected.length !== given.length || !timingSafeEqual(expected, given)) return null;
  try {
    return JSON.parse(Buffer.from(parts[1], 'base64url').toString('utf8'));
  } catch {
    return null;
  }
}

/** The cookie's value: the person, the hash of their session's token and the end (in seconds). */
export function signLabCookie({ user, sessionIdHash, secret, ttlSeconds = LAB_TTL_SECONDS, nowMs = Date.now() }) {
  if (!secret) throw new Error('LAB_SWITCH_SECRET is not set');
  if (!user?.id || !user?.username || !sessionIdHash) throw new Error('A Lab cookie needs a person and their session');
  return seal({ uid: user.id, usr: user.username, sid: sessionIdHash, exp: Math.floor(nowMs / 1000) + Math.floor(ttlSeconds) }, secret, LAB_COOKIE);
}

/** The claims of a Cookie header's Lab cookie when it is ours, unexpired and of this session; else null. */
export function verifyLabCookie(cookieHeader, { secret, sessionIdHash, nowMs = Date.now() } = {}) {
  if (!sessionIdHash) return null;
  const claims = unseal(extractCookie(cookieHeader, LAB_COOKIE), secret, LAB_COOKIE);
  if (!claims || typeof claims.uid !== 'string' || typeof claims.usr !== 'string' || claims.sid !== sessionIdHash) return null;
  if (!Number.isFinite(claims.exp) || claims.exp * 1000 <= nowMs) return null;
  return claims;
}

/** Stable's "yes" for the request with these cookie claims, now (VERIFY_HEADER's value). */
export function signLabVerify(claims, { secret, nowMs = Date.now() }) {
  return seal({ uid: claims.uid, usr: claims.usr, sid: claims.sid, iat: Math.floor(nowMs / 1000) }, secret, VERIFY_HEADER);
}
/** Whether `value` is Stable's "yes" for these same claims, given in the last VERIFY_TTL_SECONDS. */
export function verifyLabHeader(value, claims, { secret, nowMs = Date.now() }) {
  const said = unseal(value, secret, VERIFY_HEADER);
  if (!said || !claims || said.uid !== claims.uid || said.usr !== claims.usr || said.sid !== claims.sid) return false;
  // Both run on one machine; 5 seconds cover a clock set back in between.
  const age = nowMs / 1000 - said.iat;
  return Number.isFinite(said.iat) && age >= -5 && age <= VERIFY_TTL_SECONDS;
}

export function formatLabCookie(value, { path = '/', secure = true, maxAge = LAB_TTL_SECONDS } = {}) {
  return `${LAB_COOKIE}=${value || ''}; Path=${path}; HttpOnly; SameSite=Lax; Max-Age=${value ? Math.floor(maxAge) : 0}${secure ? '; Secure' : ''}`;
}
export const clearLabCookie = options => formatLabCookie('', options);

/** Asks Stable now about a request's cookies: its signed "yes", or null (refused, or no answer). */
async function askStable(stableUrl, cookieHeader, { timeoutMs = 3000, fetchImpl = fetch } = {}) {
  try {
    const response = await fetchImpl(`${stableUrl}/api/lab/verify`, { headers: { cookie: cookieHeader }, signal: AbortSignal.timeout(timeoutMs), redirect: 'error' });
    // Read to its end, so the connection serves the next request.
    await response.arrayBuffer();
    return response.ok ? response.headers.get(VERIFY_HEADER) : null;
  } catch {
    return null;
  }
}

/**
 * The person of a request on the Lab copy, whose database has no sessions (scripts/lab-snapshot.sh takes them out): from
 * the Lab cookie Stable signed for the session token that comes with it, and Stable's "yes", asked now. The same person,
 * session hash and CSRF token as on Stable (the token is made from the session's). Null unless every check passes; a
 * session row in Lab's own database opens nothing.
 */
export async function labRequestSession(store, headers, cfg) {
  if (!cfg?.enabled || !cfg.stableUrl) return null;
  const cookieHeader = headers.cookie;
  const raw = extractCookie(cookieHeader, SESSION_COOKIE);
  if (!raw) return null;
  const idHash = sha256(raw);
  const claims = verifyLabCookie(cookieHeader, { secret: cfg.secret, sessionIdHash: idHash });
  if (!claims) return null;
  if (!verifyLabHeader(await askStable(cfg.stableUrl, cookieHeader), claims, { secret: cfg.secret })) return null;
  // By id; by username only when the copy has no account of that id (one switched off there stays out).
  const row =
    store.db.prepare('SELECT * FROM users WHERE id=?').get(claims.uid) ??
    store.db.prepare('SELECT * FROM users WHERE username=?').get(claims.usr);
  const user = publicUser(row);
  if (!isLabAllowed(user, cfg)) return null;
  return {
    user,
    token: raw,
    idHash,
    csrfHash: sha256(sha256(`csrf:${raw}`)),
    expiresAt: new Date(claims.exp * 1000).toISOString(),
    viaLabToken: true,
  };
}

/**
 * Whether the Lab copy takes this person, asked (GET /api/lab/ready) with the cookies the browser would send after the
 * switch. Lab asks back here (GET /api/lab/verify) as it will for every request, so a wrong LAB_STABLE_URL shows now too.
 * False when it is down, has another secret or allowlist, lacks the account, or is not the Lab copy.
 */
export async function labAccepts(backendUrl, { user, sessionToken, labToken }, { timeoutMs = 5000, fetchImpl = fetch } = {}) {
  try {
    const response = await fetchImpl(`${backendUrl}/api/lab/ready`, {
      headers: { cookie: `${SESSION_COOKIE}=${sessionToken}; ${LAB_COOKIE}=${labToken}` },
      signal: AbortSignal.timeout(timeoutMs),
      redirect: 'error',
    });
    const body = await response.json();
    // By username too, as labRequestSession finds the account.
    if (response.ok && body?.channel === 'lab' && (body.user?.id === user.id || body.user?.username === user.username)) return true;
    console.warn(`Lab answers but does not take ${user.username} (HTTP ${response.status}): do both services have the same LAB_SWITCH_SECRET and allowlist, and Lab its LAB_STABLE_URL?`);
  } catch (e) {
    console.warn(`Lab does not answer: ${e.message}`);
  }
  return false;
}

/** Seconds a switch lasts: LAB_TTL_SECONDS, or what is left of the sign-in when that is less. */
export function labTtl(session, nowMs = Date.now()) {
  const left = Math.floor((Date.parse(session?.expiresAt ?? '') - nowMs) / 1000);
  return Number.isFinite(left) ? Math.max(0, Math.min(LAB_TTL_SECONDS, left)) : LAB_TTL_SECONDS;
}
