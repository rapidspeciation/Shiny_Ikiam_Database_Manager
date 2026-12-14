import { requestId } from './api'
/**
 * The phone's outbox for photos sent to train the AI (DESIGN.md §3, server/contributions.mjs). An item is kept on
 * the phone from Enviar until the server has it, and sent with the id made once at Enviar, so a retry never makes a
 * second copy. Without signal it waits; it is sent at the page's start, when the signal comes back, when the page is
 * shown again, right after Enviar, and on a timer that backs off (30 s → 1 h).
 *
 * The answers (the server's status codes):
 * - 201, or 200 `already`: sent. The photo is dropped from the phone; a small thumbnail and the status stay. After
 *   `already` with an `id` (the same photo sent before under another id) that id is kept: it is the one to delete,
 *   and the item shows the labels the server holds (the first ones). If this phone lists that first item already,
 *   the new one is dropped (`already` in the flush's answer: «Esta foto ya se había enviado»).
 * - 401 / 403: paused until the person signs in again.
 * - 400 / 409 / 413 / 422: failed for good, with the reason; the person can delete it.
 * - 410: deleted on the server before: dropped from the phone.
 * - 429: waits for Retry-After. 0 (no signal), 5xx, 507 (the server is full): backs off and tries again.
 *
 * «Borrar» deletes an item on the phone and on the server: one never sent goes at once; one that may have reached the
 * server is kept as `deleting` (without its photo) until the server has deleted it, signal or not.
 * Only the signed-in person's items are sent or listed; another person on the same phone never sees them.
 * An item queued under an older consent (v1-draft) is held, not sent, until its person accepts the current one
 * (`reconsent`); the server takes only the current version. No location is ever sent: the request carries exactly the
 * fields below, so a `gps` an older version of the app kept with an item stays on the phone (and goes with `reconsent`).
 * The storage is behind `OutboxStore` (IndexedDB in the app, lib/contribIdb.ts; memory in tests).
 */
import { CONSENT_VERSION, MAX_PENDING } from './contribConfig'
import { apiRoot, csrfToken } from './api'

export type ItemState = 'pending' | 'sending' | 'sent' | 'failed' | 'deleting'

/** What goes to POST /api/identify/contributions besides id, photo, thumb and sha256. */
export interface Payload {
  createdAt: string
  takenAt: string | null
  labels: {
    sex: 'female' | 'male' | null
    photoKind: 'hand' | 'live' | 'collection' | null
    species: { name: string; rank: 'genus' | 'species' | 'subspecies'; confirmed: boolean; freeText: boolean } | null
  }
  prediction: Record<string, unknown>
  consent: { version: string }
}

export interface Item {
  id: string
  userId: string
  createdAt: string
  state: ItemState
  attempts: number
  /** ms: not sent again before (backoff, Retry-After). */
  nextAt: number
  lastError: string | null
  /** The id the server holds it under, when it differs (`already` with another id). */
  serverId: string | null
  /** Base64 JPEG (at most 1600 px) and its SHA-256, and the 224 px square: only until sent. */
  photo: string | null
  sha256: string | null
  thumb: string | null
  /** A 72 px data: URL for «Mis envíos». */
  mini: string
  payload: Payload
  /** The server's status once listed (received, accepted, …). */
  serverStatus: string | null
}

export interface OutboxStore {
  all(): Promise<Item[]>
  put(item: Item): Promise<void>
  delete(id: string): Promise<void>
}

/** A request's answer: `status` 0 when there was no answer (no signal). */
export interface Answer {
  status: number
  body: Record<string, unknown> | null
  retryAfter: number | null
}
export type Send = (method: 'POST' | 'DELETE' | 'GET', path: string, body?: unknown) => Promise<Answer>

/** The app's API with the session's cookie and token; keeps the status and Retry-After that api() does not give. */
export const httpSend: Send = async (method, path, body) => {
  const headers: Record<string, string> = {}
  if (body !== undefined) headers['content-type'] = 'application/json'
  const csrf = csrfToken()
  if (method !== 'GET' && csrf) headers['x-csrf-token'] = csrf
  let r: Response
  try {
    r = await fetch(`${apiRoot}api/${path}`, { method, headers, credentials: 'same-origin', body: body === undefined ? undefined : JSON.stringify(body), signal: AbortSignal.timeout(120_000) })
  } catch {
    return { status: 0, body: null, retryAfter: null }
  }
  let data: Record<string, unknown> | null = null
  try {
    data = await r.json()
  } catch {
    data = null
  }
  const retry = Number(r.headers.get('retry-after'))
  // A service worker's offline answer, or a proxy's page: no answer from the app.
  if (!data && r.status >= 500) return { status: 0, body: null, retryAfter: null }
  return { status: r.status, body: data, retryAfter: Number.isFinite(retry) && retry > 0 ? retry : null }
}

export interface FlushResult {
  sent: number
  /** Why it stopped before the end: no session, the limit, no signal or the server. */
  stopped: 'auth' | 'rate' | 'offline' | null
  /** Items dropped because this phone already lists the same photo, sent before under another id. */
  already: string[]
}

/** 30 s, 1 min, 2 min, 5 min, 15 min, then every hour, ±20 %. */
export const BACKOFF = [30_000, 60_000, 120_000, 300_000, 900_000, 3_600_000]
export const backoff = (attempts: number, rand = Math.random) => {
  const base = BACKOFF[Math.min(Math.max(attempts, 1), BACKOFF.length) - 1]
  return Math.round(base * (0.8 + 0.4 * rand()))
}

/** An item as GET …/mine and POST answer it (server/contributions.mjs shape). */
interface ServerItem {
  id: string
  status?: string
  createdAt?: string | null
  receivedAt?: string
  takenAt?: string | null
  sex?: 'female' | 'male' | null
  photoKind?: Payload['labels']['photoKind']
  species?: Payload['labels']['species']
}
const labelsOf = (c: ServerItem): Payload['labels'] => ({ sex: c.sex ?? null, photoKind: c.photoKind ?? null, species: c.species ?? null })

/** Waiting for its person to accept the current consent: it was queued under an older one (held, not sent). */
export const heldForConsent = (i: Item) => (i.state === 'pending' || i.state === 'sending') && i.payload.consent?.version !== CONSENT_VERSION

export function memoryStore(): OutboxStore & { items: Map<string, Item> } {
  const items = new Map<string, Item>()
  const copy = (i: Item) => structuredClone(i)
  return {
    items,
    all: async () => [...items.values()].map(copy),
    put: async i => void items.set(i.id, copy(i)),
    delete: async id => void items.delete(id),
  }
}

export interface Draft {
  photo: string
  sha256: string
  thumb: string | null
  mini: string
  payload: Payload
}

export class OutboxFull extends Error {}
/** The same photo is listed already (sent or waiting), with its first labels: delete that one to send it again. */
export class AlreadyListed extends Error {}

export function createOutbox({
  store,
  send,
  now = Date.now,
  rand = Math.random,
  uuid = requestId,
  lock,
}: {
  store: OutboxStore
  send: Send
  now?: () => number
  rand?: () => number
  uuid?: () => string
  /** One sender at a time across the phone's tabs (navigator.locks); in this page a flag does the same. */
  lock?: <T>(fn: () => Promise<T>) => Promise<T | null>
}) {
  let running: Promise<FlushResult> | null = null
  let runningUser: string | null = null
  const mine = async (userId: string) => (await store.all()).filter(i => i.userId === userId).sort((a, b) => a.createdAt.localeCompare(b.createdAt))
  const waiting = (i: Item) => i.state === 'pending' || i.state === 'sending'
  const activePending = (i: Item) => waiting(i) && !heldForConsent(i)

  /** A new item for `userId` from Enviar; refused (OutboxFull) while MAX_PENDING active items wait for signal (held old-consent items do not count). */
  async function add(userId: string, draft: Draft): Promise<Item> {
    const items = await mine(userId)
    if (items.some(i => i.sha256 === draft.sha256 && i.state !== 'deleting' && i.state !== 'failed')) throw new AlreadyListed('already')
    if (items.filter(activePending).length >= MAX_PENDING) throw new OutboxFull('full')
    const item: Item = {
      id: uuid(),
      userId,
      createdAt: draft.payload.createdAt,
      state: 'pending',
      attempts: 0,
      nextAt: 0,
      lastError: null,
      serverId: null,
      photo: draft.photo,
      sha256: draft.sha256,
      thumb: draft.thumb,
      mini: draft.mini,
      payload: draft.payload,
      serverStatus: null,
    }
    await store.put(item)
    return item
  }

  const errorOf = (a: Answer) => {
    const e = a.body?.error as { message?: string } | undefined
    return e?.message ?? `HTTP ${a.status}`
  }

  async function sendOne(item: Item, t: number): Promise<FlushResult['stopped'] | 'sent' | 'next' | 'already'> {
    if (item.state === 'deleting') {
      const a = await send('DELETE', `identify/contributions/${encodeURIComponent(item.serverId ?? item.id)}`)
      if (a.status === 200 || a.status === 400 || a.status === 404) {
        await store.delete(item.id)
        return 'next'
      }
      if (a.status === 401 || a.status === 403) return 'auth'
      await store.put({ ...item, attempts: item.attempts + 1, nextAt: t + backoff(item.attempts + 1, rand) })
      return a.status === 429 ? 'rate' : 'offline'
    }
    await store.put({ ...item, state: 'sending' })
    const { createdAt, takenAt, labels, prediction, consent } = item.payload
    const a = await send('POST', 'identify/contributions', { id: item.id, photo: item.photo, thumb: item.thumb, sha256: item.sha256, createdAt, takenAt, labels, prediction, consent })
    // Deleted while it was on its way: the delete follows (the server knows the id now, or refuses it when it comes).
    const now2 = (await store.all()).find(i => i.id === item.id)
    if (!now2) return 'next'
    if (now2.state === 'deleting') {
      const serverId = a.status === 200 && typeof a.body?.id === 'string' ? a.body.id : now2.serverId
      await store.put({ ...now2, serverId })
      return 'next'
    }
    const contribution = a.body?.contribution as ServerItem | undefined
    if ((a.status === 201 || a.status === 200) && contribution) {
      const first = typeof a.body?.id === 'string' && a.body.id !== item.id ? a.body.id : null
      const listed = first ? (await store.all()).find(i => i.id !== item.id && (i.id === first || i.serverId === first)) : undefined
      // The first one is being deleted here (Borrar, then Enviar again): this one waits for that delete, then is new.
      if (listed?.state === 'deleting') {
        await store.put({ ...item, state: 'pending', nextAt: Math.max(listed.nextAt, t) + 1 })
        return 'next'
      }
      if (listed) {
        await store.delete(item.id)
        return 'already'
      }
      await store.put({
        ...item,
        state: 'sent',
        serverId: first,
        photo: null,
        thumb: null,
        lastError: null,
        // The labels the server holds (the first ones, when the photo was sent before from elsewhere).
        payload: first ? { ...item.payload, labels: labelsOf(contribution) } : item.payload,
        serverStatus: contribution.status ?? 'received',
      })
      return 'sent'
    }
    if (a.status === 410) {
      await store.delete(item.id)
      return 'next'
    }
    if (a.status === 401 || a.status === 403) {
      await store.put({ ...item, state: 'pending' })
      return 'auth'
    }
    if ([400, 409, 413, 422].includes(a.status)) {
      await store.put({ ...item, state: 'failed', photo: null, thumb: null, lastError: errorOf(a) })
      return 'next'
    }
    const attempts = item.attempts + 1
    const wait = a.status === 429 && a.retryAfter ? a.retryAfter * 1000 : backoff(attempts, rand)
    await store.put({ ...item, state: 'pending', attempts, nextAt: t + wait, lastError: a.status ? errorOf(a) : null })
    return a.status === 429 ? 'rate' : 'offline'
  }

  /**
   * Sends what waits for `userId`, oldest first. `force` (the signal back, the page shown, Enviar) does not wait for
   * the backoff. One run at a time: a call during a run waits for it and sweeps any items added or reconsented meanwhile
   * (unless the in-flight pass for this user already stopped on auth/rate/offline), so a newly queued item does not
   * flash as offline while older items finish sending.
   */
  async function flush(userId: string, { force = false } = {}): Promise<FlushResult> {
    if (running) {
      const sameUser = runningUser === userId
      const first = await running
      if (first.stopped && sameUser) return first
      const more = await flush(userId, { force })
      return sameUser
        ? { sent: first.sent + more.sent, stopped: more.stopped, already: [...first.already, ...more.already] }
        : more
    }
    const run = async (): Promise<FlushResult> => {
      const out: FlushResult = { sent: 0, stopped: null, already: [] }
      // Deletes first (a photo sent again after «Borrar» goes after its delete); sent ones are not walked.
      const todo = (await mine(userId)).filter(i => waiting(i) || i.state === 'deleting').sort((a, b) => Number(b.state === 'deleting') - Number(a.state === 'deleting'))
      for (const { id } of todo) {
        // Read again: «Borrar» may have changed it while the one before was on its way.
        const item = (await store.all()).find(i => i.id === id)
        if (!item || !(waiting(item) || item.state === 'deleting') || heldForConsent(item)) continue
        const t = now()
        if (!force && item.nextAt > t) continue
        const r = await sendOne(item, t)
        if (r === 'sent') out.sent++
        else if (r === 'already') out.already.push(item.id)
        else if (r !== 'next') {
          out.stopped = r
          break
        }
      }
      return out
    }
    runningUser = userId
    running = (async () => {
      try {
        return (lock ? await lock(run) : await run()) ?? { sent: 0, stopped: null, already: [] }
      } finally {
        running = null
        runningUser = null
      }
    })()
    return running
  }

  /** «Borrar» or «Deshacer»: gone from the phone; from the server too (now, or once there is signal). */
  async function remove(id: string): Promise<void> {
    const item = (await store.all()).find(i => i.id === id)
    if (!item) return
    if (item.state === 'pending' && item.attempts === 0 && !running) return store.delete(id)
    if (item.state === 'failed' && item.lastError) return store.delete(id)
    await store.put({ ...item, state: 'deleting', photo: null, thumb: null, attempts: 0, nextAt: 0 })
  }

  /** The person's items for «Mis envíos», newest first (deleting ones are already gone for the person). */
  async function list(userId: string): Promise<Item[]> {
    return (await mine(userId)).filter(i => i.state !== 'deleting').reverse()
  }

  /**
   * «Mis envíos» as the server has them (GET …/mine): the statuses; the person's items sent from another phone (no
   * thumbnail), so any of them can be deleted here; and sent items the server no longer holds (deleted elsewhere) gone.
   */
  async function refresh(userId: string): Promise<void> {
    // The phone's list as it was before the question: an item sent or deleted meanwhile is not judged by an older answer.
    const local = await mine(userId)
    const a = await send('GET', 'identify/contributions/mine')
    const list = a.body?.contributions as ServerItem[] | undefined
    if (a.status !== 200 || !Array.isArray(list)) return
    const server = new Map(list.map(c => [c.id, c]))
    const now = new Map((await store.all()).map(i => [i.id, i]))
    const known = new Set(local.map(i => i.serverId ?? i.id))
    for (const item of local) {
      if (item.state !== 'sent' || now.get(item.id)?.state !== 'sent') continue
      const c = server.get(item.serverId ?? item.id)
      if (!c) await store.delete(item.id)
      else if (c.status !== item.serverStatus) await store.put({ ...item, serverStatus: c.status ?? null })
    }
    for (const c of list) {
      if (known.has(c.id) || now.has(c.id) || [...now.values()].some(i => i.serverId === c.id)) continue
      const at = c.createdAt ?? c.receivedAt ?? new Date(0).toISOString()
      await store.put({
        id: c.id,
        userId,
        createdAt: at,
        state: 'sent',
        attempts: 0,
        nextAt: 0,
        lastError: null,
        serverId: null,
        photo: null,
        sha256: null,
        thumb: null,
        mini: '',
        payload: { createdAt: at, takenAt: c.takenAt ?? null, labels: labelsOf(c), prediction: {}, consent: { version: '' } },
        serverStatus: c.status ?? 'received',
      })
    }
  }

  /** When the next timed send is due (ms), or null. */
  async function nextAt(userId: string): Promise<number | null> {
    const due = (await mine(userId)).filter(i => (waiting(i) || i.state === 'deleting') && !heldForConsent(i)).map(i => i.nextAt)
    return due.length ? Math.min(...due) : null
  }

  /** How many wait for signal (the page's «N envíos pendientes»; held old-consent items are counted by held()). */
  async function pending(userId: string): Promise<number> {
    return (await mine(userId)).filter(activePending).length
  }

  /** How many of the person's items wait for them to accept the current consent («Mis envíos» offers it). */
  async function held(userId: string): Promise<number> {
    return (await mine(userId)).filter(heldForConsent).length
  }

  /**
   * The person accepted the current consent: their held items carry it now and go with the next send. Whatever an
   * older version kept beside the payload's fields (a location) is dropped from the phone too.
   */
  async function reconsent(userId: string): Promise<number> {
    const items = (await mine(userId)).filter(heldForConsent)
    for (const item of items) {
      const { createdAt, takenAt, labels, prediction } = item.payload
      await store.put({ ...item, state: 'pending', nextAt: 0, payload: { createdAt, takenAt, labels, prediction, consent: { version: CONSENT_VERSION } } })
    }
    return items.length
  }

  return { add, flush, remove, list, refresh, nextAt, pending, held, reconsent }
}
export type Outbox = ReturnType<typeof createOutbox>
