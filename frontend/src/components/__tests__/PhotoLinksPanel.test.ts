import { afterEach, describe, expect, it, vi } from 'vitest'
import { createApp, h, nextTick } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { t, tn } from '../../lib/i18n'

// «Curación y sincronización» of the «Fotos» tab: the folders «Ya las subí» names are read once, when the part opens.

const ask = vi.hoisted(() => vi.fn(async () => ({ chat: 'review' })))
vi.mock('../../lib/askClaude', () => ({ askClaude: ask }))
let empty = false
const calls: { path: string; body?: unknown }[] = []
vi.mock('../../lib/api', () => ({
  api: async (path: string, options: { body?: unknown } = {}) => {
    calls.push({ path, body: options.body })
    if (path === 'photo-links/folders') return { folders: [{ path: 'Brasil_2025', link: '', files: 9 }] }
    if (path === 'photo-links/read') return { proposalId: '00000000-0000-4000-8000-000000000001', upToDate: false, notFound: [] }
    if (path.startsWith('photo-curation/summary?')) throw new Error('filtered summary unavailable')
    if (empty && path === 'photo-curation/summary') return { total: 0, tiers: {}, kinds: {}, folders: [], years: [] }
    if (path === 'photo-curation/summary') return { total: 3, tiers: { clear: 1, reason: 1, look: 1 }, kinds: { turn: { n: 1, clear: 1, reason: 0, look: 0 } }, folders: [{ name: 'Brasil_2025', n: 3 }], years: [{ name: '2025', n: 3 }] }
    if (path === 'photo-curation/show') return { proposalId: 'curation-card' }
    if (path.startsWith('sites')) return { sites: [], ready: true }
    return {}
  },
}))
vi.mock('../assistant/ProposalsLive.vue', () => ({ __esModule: true, __v_isVNode: false, default: { props: ['only'], render: () => h('div', { 'data-card': '' }) } }))

let unmount = () => {}
afterEach(() => {
  unmount()
  empty = false
  calls.length = 0
  document.body.innerHTML = ''
  localStorage.clear()
})

async function mount(preset: { folders: string[]; at: number } | null) {
  const { default: PhotoLinksPanel } = await import('../PhotoLinksPanel.vue')
  const used: number[] = []
  const host = document.createElement('div')
  document.body.append(host)
  const router = createRouter({ history: createMemoryHistory(), routes: ['/fotos', '/otra'].map(path => ({ path, component: { template: '<div />' } })) })
  await router.push('/fotos')
  const app = createApp({ render: () => h(PhotoLinksPanel, { preset, onUsed: () => used.push(1) }) })
  app.use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.mount(host)
  unmount = () => app.unmount()
  for (let i = 0; i < 5; i++) await nextTick()
  await new Promise(resolve => setTimeout(resolve, 0))
  return { host, used, router }
}

describe('PhotoLinksPanel', () => {
  it('reads the folders it is opened with, once, and says it used them', async () => {
    const { used, host } = await mount({ folders: ['Brasil_2025/JPG', 'Brasil_2025/RAW'], at: 1 })
    const reads = calls.filter(c => c.path === 'photo-links/read')
    expect(reads).toEqual([{ path: 'photo-links/read', body: { only: ['Brasil_2025/JPG', 'Brasil_2025/RAW'], add: [] } }])
    expect(used).toEqual([1])
    expect(localStorage.getItem('photo-links:card')).toBe('00000000-0000-4000-8000-000000000001')
    expect(host.querySelector('[data-card]')).not.toBeNull()
  })

  it('opened without folders, reads nothing until asked', async () => {
    const { used } = await mount(null)
    expect(calls.filter(c => c.path === 'photo-links/read')).toEqual([])
    expect(used).toEqual([])
    expect(calls.map(c => c.path)).toContain('photo-links/folders')
  })

  it('refreshes on a curation decision and disables an empty queue', async () => {
    const { host } = await mount(null)
    const button = host.querySelector<HTMLButtonElement>('[data-review-archive]')!
    expect(button.disabled).toBe(false)
    empty = true
    window.dispatchEvent(new Event('curation:applied'))
    await vi.waitFor(() => expect(button.disabled && button.textContent?.includes('0 casos')).toBe(true))
  })

  it('preserves filter focus and allows resetting after a failed request', async () => {
    const { host } = await mount(null)
    const folder = host.querySelector<HTMLSelectElement>('select[aria-label="Carpeta"]')!
    folder.focus()
    folder.selectedIndex = 1
    folder.dispatchEvent(new Event('change'))
    await vi.waitFor(() => expect(host.querySelector('[role=alert]')?.textContent).toContain('filtered summary unavailable'))
    expect(host.querySelector('[data-stale-counts]')).not.toBeNull()
    expect(document.activeElement).toBe(folder)
    const review = host.querySelector<HTMLButtonElement>('[data-review-archive]')!
    expect(review.disabled).toBe(true)
    host.querySelector<HTMLButtonElement>('[data-reset-archive]')!.click()
    await vi.waitFor(() => expect(review.disabled).toBe(false))
    expect(folder.value).toBe('')
    expect(host.querySelector('[data-stale-counts]')).toBeNull()
    expect(host.querySelector('[data-kind="camid"]')).toBeNull()
  })

  it('combines a work queue with the evidence filter and sends both to the card', async () => {
    const { host } = await mount(null)
    host.querySelector<HTMLButtonElement>('[data-queue="side,turn"]')!.click()
    await nextTick()
    const tier = host.querySelector<HTMLSelectElement>('[data-tier]')!
    const button = host.querySelector<HTMLButtonElement>('[data-review-archive]')!
    tier.value = 'reason'
    tier.dispatchEvent(new Event('change'))
    await nextTick()
    expect(button.disabled).toBe(true)
    tier.value = 'clear'
    tier.dispatchEvent(new Event('change'))
    await nextTick()
    button.click()
    expect(calls.find(c => c.path === 'photo-curation/show')?.body).toMatchObject({ kind: 'side,turn', tier: 'clear' })
  })

  it('requests a review only for a valid manually entered ID', async () => {
    const { host } = await mount(null)
    const form = host.querySelector<HTMLFormElement>('form')!
    const input = form.querySelector('input')!
    for (const value of ['CAM1234 typo', ' cam001234 ']) {
      input.value = value
      input.dispatchEvent(new Event('input'))
      await nextTick()
      form.dispatchEvent(new Event('submit', { cancelable: true }))
    }
    await vi.waitFor(() => expect(ask).toHaveBeenCalledTimes(1))
    expect(ask).toHaveBeenCalledWith(expect.stringContaining('CAM001234'), expect.any(String))
    expect(calls.some(c => c.path.includes('/apply'))).toBe(false)
  })

  it('shows the archive by kind and opens one section in place of the card shown, without reading Drive', async () => {
    localStorage.setItem('photo-links:card', 'old-card')
    const { host } = await mount(null)
    await new Promise(resolve => setTimeout(resolve, 0))
    expect(host.querySelector('[data-archive-summary]')?.textContent).toContain('3 casos')
    host.querySelector<HTMLButtonElement>('[data-kind="turn"]')!.click()
    await nextTick()
    const review = host.querySelector<HTMLButtonElement>('[data-review-archive]')!
    expect(review.textContent).toContain('Revisar 1 caso')
    review.click()
    await new Promise(resolve => setTimeout(resolve, 0))
    expect(calls.find(c => c.path === 'photo-curation/show')?.body).toMatchObject({ kind: 'turn' })
    expect(calls.filter(c => c.path === 'photo-links/read')).toHaveLength(0)
    // The review replaces the card shown; the one before is kept among the recent cards.
    expect(localStorage.getItem('photo-links:card')).toBe('curation-card')
    expect(JSON.parse(localStorage.getItem('photo-links:recent') ?? '[]')[0].id).toBe('old-card')
    expect(host.querySelector('[data-extra-cards]')).toBeNull()
  })

  it('closes «Tarjetas recientes» on a change of page', async () => {
    localStorage.setItem('photo-links:recent', JSON.stringify([{ id: 'old-card', kind: 'reading', at: new Date().toISOString() }]))
    const { host, router } = await mount(null)
    host.querySelector<HTMLElement>('[data-recent] button')!.click()
    await nextTick()
    expect(host.querySelector('[data-recent] ul')).not.toBeNull()
    await router.push('/otra')
    await nextTick()
    expect(host.querySelector('[data-recent] ul')).toBeNull()
  })
})
