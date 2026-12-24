import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { createApp, nextTick, type Component } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { t, tn } from '../../lib/i18n'
import DatabaseBadge from '../DatabaseBadge.vue'
import LabSwitcher from '../LabSwitcher.vue'
import { useSession } from '../../stores/session'
import { usePending } from '../../stores/pending'
import { notice } from '../../lib/notice'
import type { Settings } from '../../lib/types'

// The header's Stable | Lab switch: shown by the server's answer alone, and a switch that keeps each version's drafts
// apart, drops the other version's cached answers and starts the page again in place.

const calls: { path: string; method?: string; body?: unknown }[] = []
const tokens: (string | null)[] = []
const pages: unknown[] = []
let refuse: Error | null = null
let bootstrap: unknown = {}
vi.mock('../../lib/api', async original => ({
  ...(await original<typeof import('../../lib/api')>()),
  setCsrf: (token: string | null, page?: string | null) => void (tokens.push(token), pages.push(page)),
  api: async (path: string, options: { method?: string; body?: unknown } = {}) => {
    calls.push({ path, method: options.method, body: options.body })
    if (path === 'lab/channel' && refuse) throw refuse
    return path === 'bootstrap' ? bootstrap : {}
  },
}))

const settings = (more: Partial<Settings> = {}): Settings => ({ language: 'es', sheetUrl: 'https://sheet.example', basePath: '/', channel: 'stable', ...more })
const inLab: Partial<Settings> = { channel: 'lab', labSwitchAllowed: true, localMode: true, sheetUrl: null, labSnapshotAt: '2026-12-24T15:00:00Z' }

const reload = vi.fn()
const deleted: string[] = []
const posted: unknown[] = []
const update = vi.fn()
let unmount = () => {}
let pinia = createPinia()

beforeEach(() => {
  localStorage.clear()
  sessionStorage.clear()
  calls.length = tokens.length = pages.length = deleted.length = posted.length = 0
  refuse = null
  notice.text = ''
  reload.mockClear()
  update.mockClear()
  pinia = createPinia()
  setActivePinia(pinia)
  vi.stubGlobal('location', { href: 'https://app.example/inicio', origin: 'https://app.example', pathname: '/inicio', search: '', hash: '', reload })
  vi.stubGlobal('caches', { delete: async (name: string) => (deleted.push(name), true) })
  Object.defineProperty(navigator, 'serviceWorker', {
    configurable: true,
    value: { controller: { postMessage: (m: unknown) => posted.push(m) }, getRegistration: async () => ({ update }) },
  })
})
afterEach(() => {
  unmount()
  unmount = () => {}
  usePending().stopTimers()
  document.body.innerHTML = ''
  Reflect.deleteProperty(navigator, 'serviceWorker')
  vi.unstubAllGlobals()
})

function mount(component: Component, more: Partial<Settings>, props = {}, signedIn = true) {
  const session = useSession()
  session.user = signedIn ? ({ id: 'u1', username: 'franz', displayName: 'Franz', role: 'admin' } as never) : null
  session.settings = settings(more)
  const host = document.createElement('div')
  document.body.append(host)
  const app = createApp(component, props)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.use(pinia).mount(host)
  unmount = () => app.unmount()
  return host
}
const button = (host: HTMLElement, channel: string) => host.querySelector<HTMLButtonElement>(`[data-channel-button="${channel}"]`)!
const settle = async () => {
  for (let i = 0; i < 10; i++) await nextTick()
}
const edit = () => usePending().addCreate('Insectary_data', 'Nueva', { Sex: 'female' })

describe('LabSwitcher', () => {
  it('shows nothing to people the server does not let switch, whoever they are, nor without a sign-in', () => {
    expect(mount(LabSwitcher, {}).querySelector('[data-lab-switcher]')).toBeNull()
    unmount()
    expect(mount(LabSwitcher, { labSwitchAllowed: false }).querySelector('[data-lab-switcher]')).toBeNull()
    unmount()
    expect(mount(LabSwitcher, { labSwitchAllowed: true }, {}, false).querySelector('[data-lab-switcher]')).toBeNull()
  })

  it('in Stable: Stable pressed, no Lab badge', () => {
    const host = mount(LabSwitcher, { labSwitchAllowed: true })
    expect(button(host, 'stable').getAttribute('aria-pressed')).toBe('true')
    expect(button(host, 'lab').getAttribute('aria-pressed')).toBe('false')
    expect(host.querySelector('[data-lab-badge]')).toBeNull()
  })

  it('in Lab: the badge, what it is on hover and on a tap, and a way out whatever the allowlist says', async () => {
    const host = mount(LabSwitcher, { ...inLab, labSwitchAllowed: false })
    expect(button(host, 'lab').getAttribute('aria-pressed')).toBe('true')
    expect(host.querySelector('[data-lab-badge]')).not.toBeNull()
    expect(button(host, 'lab').title).toMatch(/24-D[ei]c-26 10:00/)
    button(host, 'lab').click()
    await settle()
    expect(notice.text).toMatch(/24-D[ei]c-26 10:00/)
    expect(calls).toEqual([])
    button(host, 'stable').click()
    await settle()
    expect(calls).toEqual([{ path: 'lab/channel', method: 'POST', body: { channel: 'stable' } }])
    expect(reload).toHaveBeenCalledOnce()
  })

  it('a switch: asks the server, drops the cached answers (never the identifier’s models), starts the page again once', async () => {
    const host = mount(LabSwitcher, { labSwitchAllowed: true })
    button(host, 'lab').click()
    button(host, 'lab').click()
    await settle()
    expect(calls).toEqual([{ path: 'lab/channel', method: 'POST', body: { channel: 'lab' } }])
    expect(posted).toEqual(['clear-data'])
    expect(deleted).toEqual(['ithomiini-data-v1', 'ithomiini-data-stable-v1', 'ithomiini-data-lab-v1'])
    expect(deleted).not.toContain('ithomiini-prueba-offline')
    expect(update).toHaveBeenCalledOnce()
    expect(reload).toHaveBeenCalledOnce()
  })

  it('unsaved changes: asked first; «no» stays, «yes» goes without an automatic save on the way', async () => {
    const host = mount(LabSwitcher, { labSwitchAllowed: true })
    edit()
    const asked = vi.fn(() => false)
    vi.stubGlobal('confirm', asked)
    button(host, 'lab').click()
    await settle()
    expect(asked).toHaveBeenCalledOnce()
    expect(calls).toEqual([])
    asked.mockReturnValue(true)
    const stopped = vi.spyOn(usePending(), 'stopTimers')
    button(host, 'lab').click()
    await settle()
    expect(stopped).toHaveBeenCalled()
    expect(reload).toHaveBeenCalledOnce()
    // Kept for Stable.
    expect(JSON.parse(localStorage.getItem('ithomiini:pending:franz')!).creates).toHaveLength(1)
  })

  it('Lab down: says so, stays, keeps the cache, and the automatic save goes on', async () => {
    const host = mount(LabSwitcher, { labSwitchAllowed: true })
    edit()
    vi.stubGlobal('confirm', () => true)
    const resumed = vi.spyOn(usePending(), 'scheduleAutoSave')
    refuse = Object.assign(new Error('Lab does not answer'), { code: 'LAB_UNAVAILABLE', status: 503 })
    button(host, 'lab').click()
    await settle()
    expect(notice.kind).toBe('error')
    expect(notice.text).toBe(t('Lab no responde ahora. Sigues en Stable; prueba de nuevo en un minuto.'))
    expect(button(host, 'stable').getAttribute('aria-pressed')).toBe('true')
    expect(resumed).toHaveBeenCalled()
    expect(deleted).toEqual([])
    expect(reload).not.toHaveBeenCalled()
  })

  it('waits while a save is on its way', async () => {
    const host = mount(LabSwitcher, { labSwitchAllowed: true })
    usePending().saving = true
    button(host, 'lab').click()
    await settle()
    expect(calls).toEqual([])
    expect(notice.text).not.toBe('')
  })
})

describe('Lab and Stable apart on this device', () => {
  it('drafts and the automatic save: a key of their own each', () => {
    mount(LabSwitcher, { labSwitchAllowed: true })
    const session = useSession()
    const pending = usePending()
    expect(pending.storageKey()).toBe('ithomiini:pending:franz')
    edit()
    session.settings = settings(inLab)
    expect(pending.storageKey()).toBe('ithomiini:pending:lab:franz')
    pending.restore()
    expect(pending.changeCount).toBe(0)
    pending.setAutoSave(false)
    session.settings = settings({ labSwitchAllowed: true })
    pending.restore()
    expect(pending.changeCount).toBe(1)
    expect(pending.autoSave).toBe(true)
  })

  it('writes say which version the page is of, only where there are two', async () => {
    const load = async (more: Partial<Settings>) => {
      bootstrap = { user: { id: 'u', username: 'x', role: 'editor' }, csrf: 'token', modules: [], sync: null, settings: settings(more) }
      await useSession().load()
      return tokens.at(-1)
    }
    expect(await load({})).toBe('token')
    expect(await load({ labSwitchAllowed: false })).toBe('token')
    expect(await load({ labSwitchAllowed: true })).toBe('token~stable')
    expect(await load(inLab)).toBe('token~lab')
  })

  it('requests say which version the page is of, once the server has said it', async () => {
    bootstrap = { user: { id: 'u', username: 'x', role: 'editor' }, csrf: 'token', modules: [], sync: null, settings: settings(inLab) }
    await useSession().load()
    expect(pages.at(-1)).toBe('lab')
  })

  it('Tubos: what is chosen in one is not there in the other; Stable keeps its own keys', async () => {
    mount(LabSwitcher, { labSwitchAllowed: true })
    const { createTubesState, tubesKey } = await import('../../composables/useTubesState')
    const stable = createTubesState()
    stable.picked.value = ['B5B']
    stable.typed.value = { B5B: { cam: 'CAM1', tubes: ['FS1'] } } as never
    stable.presDate.value = '2026-12-24'
    await settle()
    expect(JSON.parse(sessionStorage.getItem('ithomiini:tubes:loaded')!)).toEqual(['B5B'])
    useSession().settings = settings(inLab)
    expect(tubesKey('picked')).toBe('lab:tubes:picked')
    const lab = createTubesState()
    expect([lab.picked.value, lab.typed.value, lab.presDate.value]).toEqual([[], {}, ''])
    lab.picked.value = ['C1C']
    await settle()
    useSession().settings = settings({ labSwitchAllowed: true })
    expect(createTubesState().picked.value).toEqual(['B5B'])
  })

  it('signing out in Lab starts the page again as Stable’s; in Stable it does not', async () => {
    mount(LabSwitcher, { labSwitchAllowed: true })
    const session = useSession()
    await session.logout()
    expect(reload).not.toHaveBeenCalled()
    expect(deleted).toEqual([])
    expect(session.settings).not.toBeNull()
    unmount()
    mount(LabSwitcher, inLab)
    await session.logout()
    expect(session.user).toBeNull()
    expect(session.settings).toBeNull()
    expect(deleted).toEqual(['ithomiini-data-v1', 'ithomiini-data-stable-v1', 'ithomiini-data-lab-v1'])
    expect(update).toHaveBeenCalledOnce()
    expect(reload).toHaveBeenCalledOnce()
  })

  it('the database badge: the switch says it in the header; a page without one shows «Lab»', () => {
    expect(mount(DatabaseBadge, inLab).querySelector('[data-database]')).toBeNull()
    unmount()
    expect(mount(DatabaseBadge, inLab, { tone: 'surface' }).querySelector('[data-database="lab"]')?.textContent?.trim()).toBe('Lab')
    unmount()
    expect(mount(DatabaseBadge, { localMode: true }).querySelector('[data-database="local"]')).not.toBeNull()
    unmount()
    expect(mount(DatabaseBadge, { labSwitchAllowed: true }).querySelector('[data-database="sheet"]')).not.toBeNull()
  })

  it('the service worker: «clear-data» drops the answers only, and api/lab is never kept', async () => {
    const source = readFileSync(join(process.cwd(), 'public', 'sw.js'), 'utf8').replace(/\[\/\*__(CORE|TAB)_ASSETS__\*\/\]/g, '[]')
    const on: Record<string, (event: unknown) => void> = {}
    const gone: string[] = []
    const scope = { addEventListener: (name: string, f: (event: unknown) => void) => (on[name] = f), registration: { scope: 'https://app.example/' } }
    const store = { delete: async (name: string) => void gone.push(name), open: async () => ({ match: async () => undefined, put: async () => {}, delete: async () => {} }) }
    new Function('self', 'caches', 'location', 'fetch', source)(scope, store, { origin: 'https://app.example' }, async () => new Response('{}'))
    const waited: Promise<unknown>[] = []
    on.message!({ data: 'clear-data', waitUntil: (p: Promise<unknown>) => waited.push(p) })
    await Promise.all(waited)
    expect(gone).toEqual(['ithomiini-data-v1', 'ithomiini-data-stable-v1', 'ithomiini-data-lab-v1'])
    const answered = (path: string) => {
      const respondWith = vi.fn((p: Promise<unknown>) => void p.catch(() => {}))
      on.fetch!({ request: { method: 'GET', url: `https://app.example${path}`, mode: 'cors' }, respondWith })
      return respondWith.mock.calls.length > 0
    }
    expect(answered('/api/bootstrap')).toBe(true)
    expect(answered('/api/lab/verify')).toBe(false)
  })
})
