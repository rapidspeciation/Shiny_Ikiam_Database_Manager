import type { ApiErrorBody } from './types'
import { learnMsg, t } from './i18n'
import { channelMoved } from './updates'

export class ApiError extends Error {
  code: string
  status: number
  details: unknown
  constructor(status: number, body: ApiErrorBody) {
    super(body.message)
    this.code = body.code
    this.status = status
    this.details = body.details
    // Messages with values come with their descriptor: t(message) then shows them in the interface language.
    learnMsg(body.message, body.messageMsg)
    learnItems((body.details as { items?: unknown } | undefined)?.items)
  }
}

/** Learns the descriptors of refused items (a save's cells): { message, messageMsg }. */
export function learnItems(items: unknown) {
  if (Array.isArray(items)) for (const item of items) learnMsg(item?.message, item?.messageMsg)
}

let csrf: string | null = null
/** Which version of the app this page is of (Stable or Lab), once the server has said it (stores/session.ts). */
let channel: string | null = null
export function setCsrf(token: string | null, pageChannel: string | null = null) {
  csrf = token
  channel = pageChannel
}
/** The session's token, for requests not made through api() (a photo's chunks, sent with their progress). */
export const csrfToken = () => csrf

/** This page load: Cambios propuestos does not fetch again a list its own edits changed (server/assistant.mjs). */
export const pageId = `${Date.now().toString(36)}.${Math.random().toString(36).slice(2, 12)}`

/** The app's folder relative to this page: '' for the app, '../' for a page in a folder of its own (lib/appRoot.ts). */
export const apiRoot = typeof document === 'undefined' ? '' : (document.querySelector<HTMLMetaElement>('meta[name="app-root"]')?.content ?? '')

/** Requests are relative to the page, so the app works under any base path. */
export async function api<T>(
  path: string,
  options: { method?: string; body?: unknown; signal?: AbortSignal } = {},
): Promise<T> {
  const method = options.method || 'GET'
  const headers: Record<string, string> = { 'x-ithomiini-page': pageId }
  if (options.body !== undefined) headers['content-type'] = 'application/json'
  if (method !== 'GET' && csrf) headers['x-csrf-token'] = csrf
  if (channel) headers['x-ithomiini-channel'] = channel
  let response: Response
  try {
    response = await fetch(`${apiRoot}api/${path}`, {
      method,
      headers,
      credentials: 'same-origin',
      body: options.body === undefined ? undefined : JSON.stringify(options.body),
      signal: options.signal,
    })
  } catch {
    throw new ApiError(0, { code: 'OFFLINE', message: t('Sin conexión con el servidor') })
  }
  const text = await response.text()
  const data = text ? JSON.parse(text) : {}
  // Another tab switched between Stable and Lab: this page gets nothing more until it is loaded again.
  if (response.status === 409 && data.error?.code === 'CHANNEL_CHANGED') channelMoved()
  if (!response.ok) throw new ApiError(response.status, data.error || { code: 'SERVER_ERROR', message: response.statusText })
  return data as T
}

// randomUUID requires HTTPS. getRandomValues also works on a private HTTP preview.
export function requestId(): string {
  if (crypto.randomUUID) return crypto.randomUUID()
  const bytes = crypto.getRandomValues(new Uint8Array(16))
  bytes[6] = (bytes[6]! & 15) | 64
  bytes[8] = (bytes[8]! & 63) | 128
  return Array.from(bytes, (b, i) => ([4, 6, 8, 10].includes(i) ? '-' : '') + b.toString(16).padStart(2, '0')).join('')
}

/**
 * A GET asked as the page starts, before the page that shows it is built (main.ts: Inicio's
 * summary, at the same time as the session); that page takes it once with `early(path)`, or
 * asks again when it is gone or older than a minute.
 */
const asked = new Map<string, { at: number; answer: Promise<unknown> }>()
export function askEarly(path: string) {
  const answer = api(path)
  answer.catch(() => {})
  asked.set(path, { at: Date.now(), answer })
}
export function early<T>(path: string): Promise<T> {
  const kept = asked.get(path)
  asked.delete(path)
  return kept && Date.now() - kept.at < 60_000 ? (kept.answer as Promise<T>) : api<T>(path)
}
