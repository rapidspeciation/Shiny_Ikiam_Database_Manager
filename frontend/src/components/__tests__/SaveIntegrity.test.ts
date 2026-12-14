import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick, type Component } from 'vue'
import { createPinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import { locale, t, tn } from '../../lib/i18n'
import { usePending } from '../../stores/pending'
import { useSession } from '../../stores/session'
import { useTubesState } from '../../composables/useTubesState'
import ProposalsLive from '../assistant/ProposalsLive.vue'
import DrivePhotosCard from '../assistant/DrivePhotosCard.vue'
import TubesCards from '../tubes/TubesCards.vue'
import RevisionView from '../../views/RevisionView.vue'

const api = vi.hoisted(() => vi.fn())
vi.mock('../../lib/api', async orig => ({ ...await orig<typeof import('../../lib/api')>(), api }))

vi.mock('../ProposalGrid.vue', () => ({
  __esModule: true, __v_isVNode: false,
  default: {
    props: ['failed', 'busy'],
    emits: ['apply'],
    template: `<button :disabled="busy" @click="$emit('apply', [0], 1)">{{ failed || 'Aplicar' }}</button>`,
  },
}))

let unmount = () => {}
afterEach(() => {
  unmount()
  document.body.innerHTML = ''
  api.mockReset()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
  location.hash = ''
  sessionStorage.clear()
  localStorage.clear()
})
const settle = async () => {
  await new Promise(r => setTimeout(r, 0))
  await nextTick()
}
async function mount(component: Component, props = {}) {
  locale.value = 'es'
  const app = createApp(component, props)
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/revision', component }, { path: '/propuestas/:id?', component }] })
  await router.push('/revision')
  app.use(createPinia()).use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  useSession().user = { id: 'u', username: 'test', displayName: 'Test', role: 'editor' } as never
  const host = document.createElement('div')
  document.body.append(host)
  app.mount(host)
  unmount = () => {
    usePending().stopTimers()
    app.unmount()
  }
  await settle()
  return host
}
const button = (host: HTMLElement, name: string) =>
  [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.textContent?.trim().startsWith(name))!

it('keeps the reviewed ID on a failed correction and blocks applying until retry and read-back', async () => {
  const row = { name: 'raw.jpg', read: true, marked: true, file: 'abc', camid: 'CAM1', view: 'd' }
  api.mockResolvedValueOnce({ revision: 'r1', rows: [row] }).mockRejectedValueOnce(new Error('Offline'))
    .mockResolvedValueOnce({ changed: 1 }).mockResolvedValueOnce({ revision: 'r2', rows: [{ ...row, camid: 'CAM2' }] })
    .mockResolvedValueOnce({ plan: 'test' })
  const host = await mount(DrivePhotosCard, { proposal: { sync: { batch: 'b', state: 'ready' } } })
  const input = host.querySelector('input')!
  const apply = host.querySelector<HTMLButtonElement>('[data-apply]')!
  expect(apply.disabled).toBe(false)
  input.value = 'cam2'
  input.dispatchEvent(new Event('input'))
  await nextTick()
  expect(apply.disabled).toBe(true)
  expect(input.value).toBe('cam2')
  input.dispatchEvent(new Event('change'))
  apply.click()
  await settle()
  expect(input.value).toBe('CAM1')
  expect(apply.disabled).toBe(true)
  expect(api).toHaveBeenCalledTimes(2)
  button(host, 'Reintentar').click()
  await settle()
  expect(input.value).toBe('CAM2')
  expect(apply.disabled).toBe(false)
  apply.click()
  await settle()
  expect(api).toHaveBeenLastCalledWith('drive-photos/b/apply', { method: 'POST', body: { revision: 'r2' } })
})

it('freezes the failed tube batch and retries its original slot once', async () => {
  location.hash = '#/tubos'
  api.mockResolvedValue({ suggestions: [], sequence: [], used: {} })
  const state = useTubesState()
  state.picked.value = ['F7H']
  state.typed.value = { F7H: { cam: 'CAM123456', tubes: ['FS90415321'] } }
  const row = { id: 'r1', row: 2, observed: true, formulas: [], version: 1, values: { Insectary_ID: 'F7H', SPECIES: 'Mechanitis polymnia' } }
  const host = await mount(TubesCards, {
    table: { module: 'Insectary_data', revision: '1', columns: [], headerProblems: [], rows: [row] },
    ready: true, mode: 'cards', options: {}, collectors: [],
  })
  const pending = usePending()
  const save = vi.spyOn(pending, 'save').mockRejectedValueOnce(new Error('Offline')).mockImplementationOnce(async () => {
    expect(pending.edits.r1.values.Tube_1_id).toBe('FS90415321')
    expect(pending.edits.r1.values.Tube_2_id).not.toBe('FS90415321')
    pending.settle({ action: { id: 'ok' } }, [JSON.parse(JSON.stringify(pending.edits.r1))], [])
    return { saved: 1, left: 0, actionId: 'ok' }
  })
  button(host, 'Guardar 1').click()
  await settle()
  expect(host.textContent).toContain('Offline')
  expect(host.textContent).toContain('FS90415321')
  expect(host.querySelector('[data-card]')).toBeNull()
  expect(pending.edits.r1.values.Tube_1_id).toBe('FS90415321')
  expect(pending.edits.r1.purpose).toBe('tubos')
  button(host, 'Reintentar').click()
  await settle()
  expect(save).toHaveBeenCalledTimes(2)
  expect(save).toHaveBeenLastCalledWith('', { tubes: true, atomic: true })
  expect(host.textContent).not.toContain('Reintentar')
})

it('keeps a failed application visible, retrying the same request only once', async () => {
  vi.stubGlobal('IntersectionObserver', undefined)
  const requests: string[] = []
  const scope = { chat: 'app', how: 'chosen' }
  api.mockResolvedValueOnce({ revision: '1', scope, follow: scope, chats: [],
    proposals: [{ id: 'p1', revision: 1, status: 'pending', changes: [{ row: 2, sheet: 'Collection_data' }] }] })
    .mockImplementation(async (path: string, options: { body: { requestId: string } }) => {
      if (!path.endsWith('/apply')) return new Promise(() => {})
      requests.push(options.body.requestId)
      if (requests.length === 1) throw new Error('Offline')
      return { status: 'applied', applied: [0] }
    })
  const host = await mount(ProposalsLive, { layout: 'page' })
  await vi.waitFor(() => expect(button(host, 'Aplicar')).toBeDefined())
  button(host, 'Aplicar').click()
  await settle()
  expect(host.textContent).toContain('1 por revisar')
  button(host, 'Offline').click()
  await settle()
  expect(requests).toHaveLength(2)
  expect(requests[0]).toBe(requests[1])
  expect(host.textContent).toContain('nada por revisar')
})

it('keeps a failed verdict comment and pages by remaining cards after retry', async () => {
  const issues = Array.from({ length: 26 }, (_, n) => ({
    id: String(n + 1), label: `CAM${n + 1}`, problem: 'Check', sheet: 'Collection_data', kind: 'sex', verdict: null,
  }))
  let first = true
  api.mockImplementation(async (path: string, options?: { body: { comment: string } }) => {
    if (path === 'alerts') return { alerts: [] }
    if (path === 'review/verdicts') {
      expect(options?.body.comment).toBe('Keep this')
      if (first) {
        first = false
        throw new Error('Offline')
      }
      issues.shift()
      return { ids: ['1'], verdict: { verdict: 'rejected', user: 'Test', at: new Date().toISOString() } }
    }
    const params = new URLSearchParams(path.split('?')[1])
    const offset = Number(params.get('offset'))
    const limit = Number(params.get('limit'))
    return { issues: issues.slice(offset, offset + limit), offset, limit, total: issues.length, kinds: {}, counts: {}, statuses: {},
      sheets: [], people: [], agreed: { tasks: 0, fixes: 0 } }
  })
  const host = await mount(RevisionView)
  const input = host.querySelector<HTMLInputElement>('article input')!
  input.value = 'Keep this'
  input.dispatchEvent(new Event('input'))
  button(host, 'Rechazar').click()
  await settle()
  expect(input.value).toBe('Keep this')
  button(host, 'Reintentar').click()
  await settle()
  expect(input.value).toBe('')
  expect(host.textContent).toContain('1–24 de 25')
  host.querySelector<HTMLButtonElement>('button[title=Siguientes]')!.click()
  await settle()
  expect(host.querySelector('article')?.textContent).toContain('CAM26')
})
