import { beforeEach, describe, expect, it } from 'vitest'
import { readFileSync } from 'node:fs'
import { join } from 'node:path'

// Stable and Lab answer at one address: the service worker (public/sw.js) keeps their answers apart, so without signal a
// page never gets the other version's.

const STABLE = 'ithomiini-data-stable-v1'
const LAB = 'ithomiini-data-lab-v1'
const LEGACY = 'ithomiini-data-v1'
const OFFLINE_ID = 'ithomiini-prueba-offline'
const source = readFileSync(join(process.cwd(), 'public', 'sw.js'), 'utf8').replace(/\[\/\*__(CORE|TAB)_ASSETS__\*\/\]/g, '[]')
const BASE = 'https://app.example/'

let kept: Map<string, Map<string, Response>>
let on: Record<string, (event: unknown) => void>
let server: (() => Response) | null
const urlOf = (r: string | { url: string }) => new URL(typeof r === 'string' ? r : r.url, BASE).href
const open = (name: string) => {
  const files = kept.get(name) ?? kept.set(name, new Map()).get(name)!
  return {
    match: async (r: string | { url: string }) => files.get(urlOf(r))?.clone(),
    put: async (r: string | { url: string }, response: Response) => void files.set(urlOf(r), response),
    delete: async (r: string | { url: string }) => files.delete(urlOf(r)),
  }
}

beforeEach(() => {
  kept = new Map()
  on = {}
  server = null
  const scope = { addEventListener: (name: string, f: (event: unknown) => void) => (on[name] = f), registration: { scope: BASE }, clients: { claim: async () => {} } }
  const caches = { open: async (name: string) => open(name), delete: async (name: string) => kept.delete(name), keys: async () => [...kept.keys()] }
  const fetch = async () => {
    if (!server) throw new TypeError('Failed to fetch')
    return server()
  }
  new Function('self', 'caches', 'location', 'fetch', source)(scope, caches, { origin: 'https://app.example' }, fetch)
})

/** A page's GET through the worker; `page`: the version it says it is of (none while it starts). */
async function get(path: string, page?: 'stable' | 'lab') {
  let answer: Promise<Response> | null = null
  const headers = new Headers(page ? { 'x-ithomiini-channel': page } : {})
  on.fetch!({ request: { method: 'GET', url: urlOf(path), mode: 'cors', headers }, respondWith: (p: Promise<Response>) => (answer = p) })
  const text = await (answer as unknown as Promise<Response>).then(r => r.text(), (e: Error) => e.message)
  await new Promise(done => setTimeout(done, 0))
  return text
}
const answers = (text: string, channel?: 'stable' | 'lab', status = 200) => () =>
  new Response(text, { status, headers: channel ? { 'x-ithomiini-channel': channel, vary: 'Accept-Encoding, X-Ithomiini-Channel' } : {} })
async function tell(name: 'message' | 'activate', data?: string) {
  const waited: Promise<unknown>[] = []
  on[name]!({ data, waitUntil: (p: Promise<unknown>) => waited.push(p) })
  await Promise.all(waited)
}
const TABLE = 'api/table?module=Insectary_data'

describe('the service worker with Stable and Lab at one address', () => {
  it('without signal each version gets its own copy only', async () => {
    server = answers('lab rows', 'lab')
    expect(await get(TABLE, 'lab')).toBe('lab rows')
    server = null
    expect(await get(TABLE, 'stable')).toBe('offline')
    expect(await get(TABLE)).toBe('offline')
    expect(await get(TABLE, 'lab')).toBe('lab rows')
    server = answers('stable rows', 'stable')
    await get(TABLE, 'stable')
    server = null
    expect(await get(TABLE, 'stable')).toBe('stable rows')
    expect(await get(TABLE, 'lab')).toBe('lab rows')
  })

  it('a starting page, which does not say its version, never gets Lab’s session or bootstrap', async () => {
    for (const path of ['api/auth/session', 'api/bootstrap']) {
      server = answers('stable', 'stable')
      await get(path)
      // The same request answered by Lab after a switch: kept as Lab's, by the answer's own word.
      server = answers('lab', 'lab')
      expect(await get(path)).toBe('lab')
      server = null
      expect(await get(path)).toBe('stable')
    }
    expect([...kept.get(LAB)!.keys()]).toHaveLength(2)
  })

  it('one copy per address, the newest, however the page asked; a server without the header is Stable', async () => {
    server = answers('first', undefined)
    await get('api/bootstrap')
    server = answers('second', 'stable')
    await get('api/bootstrap', 'stable')
    server = answers('refused', 'lab', 409)
    await get('api/bootstrap', 'stable')
    server = null
    expect(await get('api/bootstrap')).toBe('second')
    expect(kept.has(LAB)).toBe(false)
  })

  it('a switch, a sign-out and an update: the answers of both go or stay together, the identifier’s models always stay', async () => {
    const fill = async () => {
      server = answers('s', 'stable')
      await get(TABLE, 'stable')
      server = answers('l', 'lab')
      await get(TABLE, 'lab')
      await open(OFFLINE_ID).put('prueba-offline/models/x', new Response('model'))
    }
    await fill()
    kept.set('ithomiini-files-old', new Map())
    await tell('activate')
    expect([...kept.keys()].sort()).toEqual([LAB, OFFLINE_ID, STABLE].sort())
    for (const message of ['clear-data', 'clear']) {
      await fill()
      await tell('message', message)
      expect([kept.has(STABLE), kept.has(LAB)]).toEqual([false, false])
      expect(kept.get(OFFLINE_ID)!.has(urlOf('prueba-offline/models/x'))).toBe(true)
    }
  })

  it('upgrading from the old shared cache evicts it and rejects mismatched cached responses', async () => {
    // Previous worker cached a Lab bootstrap in legacy ithomiini-data-v1.
    await open(LEGACY).put('api/bootstrap', answers('legacy-lab', 'lab')())
    await open(OFFLINE_ID).put('prueba-offline/models/x', new Response('model'))
    await tell('activate')
    expect(kept.has(LEGACY)).toBe(false)
    expect(kept.get(OFFLINE_ID)!.has(urlOf('prueba-offline/models/x'))).toBe(true)
    server = null
    expect(await get('api/bootstrap')).toBe('offline')
    // Even if a mismatched response ends up in the Stable cache, offline lookup refuses it.
    await open(STABLE).put('api/bootstrap', answers('mismatched-lab', 'lab')())
    expect(await get('api/bootstrap')).toBe('offline')
    expect(await get('api/bootstrap', 'stable')).toBe('offline')
  })
})
