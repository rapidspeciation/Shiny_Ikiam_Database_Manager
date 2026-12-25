// The list sends the rows of its first cards only: the others' are asked for when they are seen.
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import { locale, t, tn } from '../../lib/i18n'
import { useSession } from '../../stores/session'
import ProposalsLive from '../assistant/ProposalsLive.vue'

const api = vi.hoisted(() => vi.fn())
vi.mock('../../lib/api', async orig => ({ ...await orig<typeof import('../../lib/api')>(), api }))
vi.mock('../ProposalGrid.vue', () => ({
  __esModule: true, __v_isVNode: false,
  default: { props: ['proposal'], template: '<div data-grid :data-rev="proposal.revision">{{ proposal.changes.map(c => c.label).join() }}</div>' },
}))

/** The cards' observers: a test scrolls to one with see(). */
const observers = new Map<Element, () => void>()
const see = (host: HTMLElement, id: string) => {
  for (const [el, show] of observers) if (el.closest(`[data-proposal="${id}"]`) && host.contains(el)) show()
}
let unmount = () => {}
beforeEach(() => {
  vi.stubGlobal('IntersectionObserver', class {
    show: () => void
    constructor(cb: (entries: { isIntersecting: boolean }[]) => void) {
      this.show = () => cb([{ isIntersecting: true }])
    }
    observe(el: Element) { observers.set(el, this.show) }
    disconnect() {}
  })
})
afterEach(() => {
  unmount()
  observers.clear()
  document.body.innerHTML = ''
  api.mockReset()
  vi.unstubAllGlobals()
})

const change = (label: string, row: number) => ({ index: 0, key: label, recordId: label, sheet: 'Collection_data', row, label, values: {} })
const base = { reason: '', status: 'pending', revision: 1, fields: [], types: {}, applied: null }
const whole = { ...base, id: 'p1', digest: 'full1', changes: [change('CAM1', 2)] }
const head = { ...base, id: 'p2', digest: 'head2', changes: [], lean: { rows: 1, sheet: 'Collection_data', row: 9 } }
const rows = { ...base, id: 'p2', digest: 'full2', changes: [change('CAM2', 9)] }
const scope = { chat: 'app', how: 'chosen', title: null }
const answer = (proposals: unknown[], revision = '1') => ({ revision, stamp: 's', scope, follow: scope, chats: [], proposals })
const params = (path: string) => new URLSearchParams(path.split('?')[1])

async function mount() {
  locale.value = 'es'
  const app = createApp(ProposalsLive, { layout: 'page' })
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/propuestas/:id?', component: ProposalsLive }] })
  await router.push('/propuestas')
  app.use(createPinia()).use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  useSession().user = { id: 'u', username: 'test', displayName: 'Test', role: 'editor' } as never
  const host = document.createElement('div')
  document.body.append(host)
  app.mount(host)
  unmount = () => app.unmount()
  await nextTick()
  return host
}
/** Lists answered in turn, then waiting (aborted when the page asks again); a card's rows by `one`. */
function server(lists: unknown[], one: () => Promise<unknown>) {
  const asked: URLSearchParams[] = []
  const alone: string[] = []
  let send = (_: unknown) => {}
  api.mockImplementation((path: string, options?: { signal?: AbortSignal }) => {
    const q = params(path)
    if (q.get('only')) {
      alone.push(q.get('only')!)
      return one()
    }
    asked.push(q)
    if (lists.length) return Promise.resolve(lists.shift())
    return new Promise((yes, no) => {
      send = yes
      options?.signal?.addEventListener('abort', () => no(new Error('aborted')))
    })
  })
  return { asked, alone, send: (list: unknown) => send(list) }
}

it("asks for a card's rows only when it is seen, and keeps them", async () => {
  const { asked, alone } = server([answer([head, whole])], async () => answer([rows]))
  const host = await mount()
  await vi.waitFor(() => expect(host.querySelectorAll('[data-proposal]')).toHaveLength(2))
  // In the sheet's order from the head alone.
  expect([...host.querySelectorAll('[data-proposal]')].map(c => c.getAttribute('data-proposal'))).toEqual(['p1', 'p2'])
  expect(asked[0].get('lean')).toBe('1')
  see(host, 'p1')
  await vi.waitFor(() => expect(host.querySelector('[data-grid]')?.textContent).toBe('CAM1'))
  expect(alone).toEqual([])
  see(host, 'p2')
  await nextTick()
  expect(host.querySelector('[data-loading-rows]')?.textContent).toContain('Cargando')
  await vi.waitFor(() => expect(host.querySelectorAll('[data-grid]')).toHaveLength(2))
  expect(alone).toEqual(['p2'])
  // The next list knows both are here whole.
  await vi.waitFor(() => expect(asked.at(-1)!.get('rows')?.split(',').sort()).toEqual(['p1', 'p2']))
  expect(asked.at(-1)!.get('have')?.split(',').sort()).toEqual(['full1', 'full2'])
})

it('a head that crosses with its rows does not take them off the screen; the new ones are read', async () => {
  let n = 0
  const later = { ...rows, revision: 2, digest: 'full2b', changes: [change('CAM2b', 9)] }
  const { asked, alone, send } = server([answer([whole, head])], async () => answer([n++ ? later : rows]))
  const host = await mount()
  await vi.waitFor(() => expect(observers.size).toBeGreaterThan(1))
  see(host, 'p2')
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2'))
  await vi.waitFor(() => expect(asked.at(-1)!.get('rows')).toContain('p2'))
  send(answer([whole, { ...head, revision: 2, digest: 'head2b' }], '2'))
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2b'))
  expect(alone).toEqual(['p2', 'p2'])
  expect(host.querySelector('[data-loading-rows]')).toBeNull()
})

it('refetches if a late hydration answer is older than a revision already received by polling', async () => {
  let resolveFirst!: (v: unknown) => void
  let call = 0
  const later = { ...rows, revision: 2, updatedAt: '2026-12-24T22:00:00Z', digest: 'full2b', changes: [change('CAM2-new', 9)] }
  const { alone, send } = server([answer([whole, head])], () => {
    call++
    if (call === 1) return new Promise(r => (resolveFirst = r))
    return Promise.resolve(answer([later]))
  })
  const host = await mount()
  await vi.waitFor(() => expect(observers.size).toBeGreaterThan(1))
  see(host, 'p2')
  await vi.waitFor(() => expect(alone).toEqual(['p2']))
  // Poll delivers revision 2 while the revision 1 hydration request is still in flight.
  send(answer([whole, { ...head, revision: 2, updatedAt: '2026-12-24T22:00:00Z', digest: 'head2b' }], '2'))
  await nextTick()
  resolveFirst(answer([rows]))
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2-new'))
  expect(alone).toEqual(['p2', 'p2'])
})

it('keeps displayed revision until replacement rows arrive and accepts applying→pending with newer updatedAt', async () => {
  let resolveHydrate!: (v: unknown) => void
  let call = 0
  const { alone, send } = server([answer([whole, head])], () => {
    call++
    if (call === 1) return Promise.resolve(answer([rows]))
    return new Promise(r => (resolveHydrate = r))
  })
  const host = await mount()
  await vi.waitFor(() => expect(observers.size).toBeGreaterThan(1))
  see(host, 'p2')
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2'))
  // Newer lean head (rev 2) arrives for already-hydrated p2: displayed grid MUST keep rev 1 until rev 2 rows load.
  send(answer([whole, { ...head, revision: 2, updatedAt: '2026-12-24T22:01:00Z', status: 'applying', digest: 'head2b' }], '2'))
  await vi.waitFor(() => expect(alone).toEqual(['p2', 'p2']))
  const gridEl = host.querySelector('[data-proposal="p2"] [data-grid]')
  expect(gridEl?.getAttribute('data-rev')).toBe('1')
  // Server completes partial apply: applying -> pending at rev 2 with newer updatedAt; installs once without looping.
  const partialDone = { ...rows, revision: 2, status: 'pending', updatedAt: '2026-12-24T22:02:00Z', digest: 'full2c', changes: [change('CAM2-partial', 9)] }
  resolveHydrate(answer([partialDone]))
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2-partial'))
  expect(host.querySelector('[data-proposal="p2"] [data-grid]')?.getAttribute('data-rev')).toBe('2')
  expect(alone).toEqual(['p2', 'p2'])
})

it('discards late revision-1 hydration when polling already installed full revision-2 rows', async () => {
  let resolveFirst!: (v: unknown) => void
  const { alone, send } = server([answer([whole, head])], () => new Promise(r => (resolveFirst = r)))
  const host = await mount()
  await vi.waitFor(() => expect(observers.size).toBeGreaterThan(1))
  see(host, 'p2')
  await vi.waitFor(() => expect(alone).toEqual(['p2']))
  // Poll delivers FULL revision 2 while revision 1 hydration is still in flight.
  const fullRev2 = { ...rows, revision: 2, updatedAt: '2026-12-24T22:05:00Z', digest: 'full2-new', changes: [change('CAM2-full-rev2', 9)] }
  send(answer([whole, fullRev2], '2'))
  await vi.waitFor(() => expect(host.textContent).toContain('CAM2-full-rev2'))
  // Late rev-1 hydration returns: must be discarded without overwriting rev 2 or triggering an extra fetch.
  resolveFirst(answer([rows]))
  await nextTick()
  await nextTick()
  expect(host.textContent).toContain('CAM2-full-rev2')
  expect(host.querySelector('[data-proposal="p2"] [data-grid]')?.getAttribute('data-rev')).toBe('2')
  expect(alone).toEqual(['p2'])
})
