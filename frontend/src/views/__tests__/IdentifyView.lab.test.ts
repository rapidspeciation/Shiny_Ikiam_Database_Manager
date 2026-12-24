import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import type { Item } from '../../lib/contribOutbox'

// The photos a phone keeps for the AI are one queue for Stable and Lab (the same address): Lab never opens it, so
// what waits there is neither sent to the copy nor changed.

const opened = vi.fn()
const written = vi.fn()
const waiting = {
  id: 'i1', userId: 'u1', state: 'pending', createdAt: '2026-12-24T10:00:00Z', attempts: 0, nextAt: 0, lastError: null, serverId: null,
  photo: 'AA==', thumb: null, mini: '', sha256: 'x', serverStatus: null,
  payload: { createdAt: '2026-12-24T10:00:00Z', takenAt: null, labels: { species: null, sex: null, photoKind: null }, prediction: {}, consent: { version: 'v2' } },
} as unknown as Item
vi.mock('../../lib/contribIdb', () => ({
  idbStore: async () => {
    opened()
    return { persistent: true, all: async () => [structuredClone(waiting)], put: async (i: Item) => void written(i), delete: async (id: string) => void written(id) }
  },
  askPersistence() {},
  browserLock: <T,>(fn: () => Promise<T>) => fn(),
}))
vi.mock('../../lib/offlineEngine', async original => ({
  ...(await original<typeof import('../../lib/offlineEngine')>()),
  createEngine: () => ({
    list: async () => ({ files: [] }),
    ready: async () => ({ small: false, full: false }),
    stored: async () => null,
    toDownload: () => ({ plain: 1, wire: 1, total: 1 }),
    offer: () => ({ state: 'missing', plain: 1, wire: 1, total: 1, from: null, to: null, fromBytes: null, toBytes: null, notes: null }),
    sexReady: async () => false,
    sexInfo: async () => null,
    sexLoaded: () => null,
    sexToDownload: () => ({ plain: 1, wire: 1, total: 1 }),
    busy: () => false,
    saved: async () => ({ done: 0, total: 0 }),
    pageOffline: async () => false,
    stock: async () => null,
    refreshStock: async () => {},
    forgetStock: async () => {},
    forgetSex: async () => {},
    loadHead: async () => null,
    loaded: () => false,
    lastMs: {},
    loadGeneration: () => 0,
  }),
}))

let unmount = () => {}
afterEach(() => {
  unmount()
  vi.unstubAllEnvs()
  vi.unstubAllGlobals()
  document.body.innerHTML = ''
  opened.mockClear()
  written.mockClear()
})

async function open(channel: 'stable' | 'lab') {
  vi.resetModules()
  vi.stubEnv('VITE_CONTRIB', '1')
  vi.stubGlobal('matchMedia', () => ({ matches: false, addEventListener() {}, removeEventListener() {} }))
  const asked: string[] = []
  vi.stubGlobal('fetch', async (url: RequestInfo | URL, init?: RequestInit) => {
    asked.push(`${init?.method ?? 'GET'} ${url}`)
    return new Response('{}', { status: 404 })
  })
  const { t, tn } = await import('../../lib/i18n')
  const { useSession } = await import('../../stores/session')
  const pinia = createPinia()
  setActivePinia(pinia)
  const session = useSession()
  session.ready = true
  session.user = { id: 'u1', username: 'franz', displayName: 'Franz', role: 'admin' } as never
  session.settings = { language: 'es', sheetUrl: null, basePath: '/', channel, labSwitchAllowed: true } as never
  const { default: IdentifyView } = await import('../IdentifyView.vue')
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:p(.*)', component: IdentifyView }] })
  await router.push('/identificar')
  const host = document.createElement('div')
  document.body.append(host)
  const app = createApp(IdentifyView)
  app.use(pinia).use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.mount(host)
  unmount = () => app.unmount()
  await vi.dynamicImportSettled()
  for (let i = 0; i < 30; i++) await new Promise(r => setTimeout(r, 0))
  // The signal back and the page shown again send what waits, too.
  dispatchEvent(new Event('online'))
  document.dispatchEvent(new Event('visibilitychange'))
  for (let i = 0; i < 30; i++) await new Promise(r => setTimeout(r, 0))
  await nextTick()
  return { host, contributions: asked.filter(a => a.includes('identify/contributions')) }
}

it('Stable: the queue is opened, sent and listed', async () => {
  const { host, contributions } = await open('stable')
  expect(opened).toHaveBeenCalledOnce()
  expect(contributions.some(a => a.startsWith('POST'))).toBe(true)
  expect(host.querySelector('[data-testid="my-contributions"]')).not.toBeNull()
})

it('Lab: the queue is never opened, nothing is sent or deleted, and nothing of it is shown', async () => {
  const { host, contributions } = await open('lab')
  expect(opened).not.toHaveBeenCalled()
  expect(written).not.toHaveBeenCalled()
  expect(contributions).toEqual([])
  expect(host.querySelector('[data-testid="my-contributions"], [data-testid="contrib-pending"]')).toBeNull()
})
