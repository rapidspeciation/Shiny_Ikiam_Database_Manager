import { afterEach, describe, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { createMemoryHistory, createRouter } from 'vue-router'
import { locale, t, tn } from '../../lib/i18n'
import { useSession } from '../../stores/session'
import type { VisitorPlace } from '../../lib/identifyOnline'
import { EGG, LARVA_FAMILY, LARVA_SPECIES } from '../../lib/__tests__/fixtures/immatureFixtures'

// Identificar with the server's caterpillar / pupa / egg answer (immature_id): the card on top, the adult wing match
// demoted under it; an adult answer (no immature_id, or null) exactly as before. Stand-ins for the phone and the server. No AI.

const phone = vi.hoisted(() => ({ ready: false, hold: null as Promise<void> | null }))
vi.mock('../../lib/offlineEngine', async orig => {
  const real = await orig<typeof import('../../lib/offlineEngine')>()
  const engine = {
    list: async () => ({ files: [] }),
    ready: async () => (await phone.hold, { small: phone.ready, full: false }),
    stored: async () => null,
    toDownload: () => ({ plain: 1, wire: 1, total: 1 }),
    offer: () => ({ state: phone.ready ? 'current' : 'missing', plain: 1, wire: 1, total: 1, from: null, to: null, fromBytes: null, toBytes: null, notes: null }),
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
  }
  return { ...real, createEngine: () => engine }
})
vi.mock('../../lib/identifyRefs', async orig => {
  const real = await orig<typeof import('../../lib/identifyRefs')>()
  return { ...real, referencePhotos: async () => ({ refs: {}, pending: [] }), fieldIndex: async () => ({ species: [], subspecies: [] }) }
})

/** The visitor's queue: each call says a place, then waits until the test answers or the page gives it up. */
const queue = vi.hoisted(() => ({ calls: [] as { side: unknown; signal?: AbortSignal; place: (p: VisitorPlace) => void; answer: (a: unknown) => void }[] }))
vi.mock('../../lib/identifyOnline', async orig => {
  const real = await orig<typeof import('../../lib/identifyOnline')>()
  return {
    ...real,
    visitorServer: async () => ({ on: true, waitS: 2 }),
    identifyAsVisitor: (_photo: string, side: unknown, { onPlace, signal }: { onPlace?: (p: VisitorPlace) => void; signal?: AbortSignal } = {}) =>
      new Promise((resolve, reject) => {
        signal?.addEventListener('abort', () => reject(new DOMException('aborted', 'AbortError')))
        queue.calls.push({ side, signal, place: p => onPlace?.(p), answer: resolve })
      }),
    identifyOnServer: async () => {
      throw new Error('the team path is not used signed out')
    },
    photoCanvas: async () => Object.assign(document.createElement('canvas'), { width: 400, height: 300 }),
    jpegBase64: () => 'AA==',
    squareCrop: () => 'data:image/jpeg;base64,AA==',
  }
})
const countryHold = vi.hoisted(() => ({ hold: null as Promise<void> | null }))
vi.mock('../../lib/photoCountry', async orig => {
  const real = await orig<typeof import('../../lib/photoCountry')>()
  return { ...real, photoCountry: async () => (await countryHold.hold, null) }
})
vi.mock('../../lib/offlinePhoto', async orig => {
  const real = await orig<typeof import('../../lib/offlinePhoto')>()
  return { ...real, takePhoto: async (_input: unknown, identify: (p: unknown) => unknown) => identify({ blob: new Blob(['x'], { type: 'image/jpeg' }), bytes: new ArrayBuffer(4) }) }
})

let unmount = () => {}
afterEach(() => {
  unmount()
  queue.calls = []
  phone.ready = false
  phone.hold = null
  countryHold.hold = null
  sessionStorage.clear()
  localStorage.clear()
  vi.unstubAllGlobals()
  vi.restoreAllMocks()
  document.body.innerHTML = ''
  locale.value = 'en'
})

async function mountSignedOut(stored: Record<string, unknown> | null = null) {
  vi.stubGlobal('matchMedia', () => ({ matches: false, addEventListener() {}, removeEventListener() {} }))
  vi.stubGlobal('fetch', async () => new Response('{}', { status: 404 }))
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({ drawImage() {}, putImageData() {}, createImageData: () => ({ data: [] }) } as never)
  vi.spyOn(HTMLCanvasElement.prototype, 'toDataURL').mockReturnValue('data:image/jpeg;base64,AA==')
  if (stored) sessionStorage.setItem('identify:last', JSON.stringify(stored))
  localStorage.setItem('ui:locale', 'es')
  locale.value = 'es'
  const pinia = createPinia()
  setActivePinia(pinia)
  const session = useSession()
  session.ready = true
  session.user = null
  const { default: IdentifyView } = await import('../IdentifyView.vue')
  const router = createRouter({ history: createMemoryHistory(), routes: [{ path: '/identificar', component: IdentifyView }, { path: '/buscar', component: { template: '<div />' } }] })
  await router.push('/identificar')
  const host = document.createElement('div')
  document.body.append(host)
  const app = createApp({ template: '<RouterView />' })
  app.use(pinia).use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.mount(host)
  unmount = () => app.unmount()
  const settle = async () => {
    for (let i = 0; i < 40; i++) {
      await new Promise(r => setTimeout(r, 10))
      await nextTick()
      const badge = host.querySelector('[data-testid=ithomiini-badge]')?.textContent ?? ''
      if (!host.querySelector('.animate-pulse') && (!badge || badge.includes('Danainae'))) break
    }
    await nextTick()
  }
  await settle()
  return { host, settle, router }
}


const adult = { species: [['Oleria onega', 0.9]], subspecies: [], genus: [['Oleria', 0.95]], recorded: null, crop: 'success', wingBox: null, prior: null, ms: 400 }
const restored = (server: Record<string, unknown>) => ({ at: '2026-12-05T06:00:00.000Z', source: 'online', visitor: true, crop: 'data:image/jpeg;base64,AA==', status: server.crop ?? 'success', ms: 400, server, photo: 'AA==', side: null })
const html = (host: HTMLElement) => host.querySelector('[data-testid=headline]')!.closest('.min-w-0.flex-1, .min-w-0')!.parentElement!.parentElement!.innerHTML

describe('IdentifyView with the immature answer', () => {
  it('an adult (no immature_id, or null) is exactly as before: no card, no toggle, the whole result', async () => {
    const a = await mountSignedOut(restored(adult))
    const before = html(a.host)
    expect(a.host.querySelector('[data-testid=immature-card]')).toBeNull()
    expect(a.host.querySelector('[data-testid=adult-toggle]')).toBeNull()
    expect(a.host.querySelector('[data-testid=own-photo]')).toBeNull()
    expect(a.host.textContent).toContain('Posible identificación')
    expect(a.host.querySelector('[data-testid=compare]')).not.toBeNull()
    expect(a.host.querySelector('[data-testid=closest]')).not.toBeNull()
    expect(a.host.querySelector('[data-testid=headline]')!.className).toContain('text-2xl')
    unmount()
    const b = await mountSignedOut(restored({ ...adult, immature_id: null }))
    expect(html(b.host)).toBe(before)
  })

  it('a caterpillar: the card, then one folded «adult wing reference» button and the person\'s photo alone', async () => {
    const { host } = await mountSignedOut(restored({ ...adult, crop: 'centre_crop_fallback', immature_id: LARVA_SPECIES }))
    const card = host.querySelector('[data-testid=immature-card]')!
    const toggle = host.querySelector<HTMLButtonElement>('[data-testid=adult-toggle]')!
    expect(card.compareDocumentPosition(toggle) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy()
    // the own photo sits between the card and the toggle: the card's subject, not part of the adult reference
    const ownFig = host.querySelector('[data-testid=own-photo]')!
    expect(card.compareDocumentPosition(ownFig) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy()
    expect(ownFig.compareDocumentPosition(toggle) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy()
    expect(toggle.getAttribute('aria-expanded')).toBe('false')
    expect(toggle.textContent).toContain('Referencia (alas de adulto)')
    expect(toggle.textContent).toContain('Entrenada con adultos; no aplica aquí')
    // folded: the own photo (zoomable, captioned), none of the adult output
    const own = host.querySelector('[data-testid=own-photo]')!
    expect(own.querySelector('[data-testid=zoom-mine]')).not.toBeNull()
    expect(own.textContent).toContain('Su foto')
    for (const id of ['headline', 'compare', 'closest', 'pick-this', 'pick-other', 'ithomiini-badge', 'ranks-above', 'zoom-ref'])
      expect(host.querySelector(`[data-testid=${id}]`)).toBeNull()
    expect(host.textContent).not.toContain('Las más parecidas')
    expect(host.textContent).not.toContain('No encontramos las alas con claridad')
    expect(host.textContent).not.toContain('Posible identificación')
    // still there: where the photo is read, Descargas, Mis identificaciones
    expect(host.querySelector('[data-testid=mode]')).not.toBeNull()
  })

  it('opened: the full adult comparison, demoted, the own photo once (inside the comparison); folds again', async () => {
    const { host, settle } = await mountSignedOut(restored({ ...adult, immature_id: LARVA_SPECIES }))
    const toggle = host.querySelector<HTMLButtonElement>('[data-testid=adult-toggle]')!
    toggle.click()
    await settle()
    expect(toggle.getAttribute('aria-expanded')).toBe('true')
    expect(host.querySelector('[data-testid=own-photo]')).toBeNull()
    expect(host.querySelectorAll('[data-testid=zoom-mine]')).toHaveLength(1)
    expect(host.querySelector('[data-testid=compare] [data-testid=zoom-mine]')).not.toBeNull()
    expect(host.querySelector('[data-testid=closest]')).not.toBeNull()
    expect(host.querySelector('[data-testid=pick-this]')).not.toBeNull()
    expect(host.querySelector('[data-testid=headline]')!.className).toContain('text-lg')
    expect(host.textContent).not.toContain('Posible identificación')
    toggle.click()
    await settle()
    expect(host.querySelector('[data-testid=compare]')).toBeNull()
    expect(host.querySelector('[data-testid=own-photo]')).not.toBeNull()
  })

  it('without the immature answer the same fallback crop still shows the alert', async () => {
    const { host } = await mountSignedOut(restored({ ...adult, crop: 'centre_crop_fallback' }))
    expect(host.textContent).toContain('No encontramos las alas con claridad')
  })

  it('family only and egg reach the card through the server answer, both folded', async () => {
    let m = await mountSignedOut(restored({ ...adult, immature_id: LARVA_FAMILY }))
    expect(m.host.querySelector('[data-testid=immature-card]')!.getAttribute('data-rank')).toBe('family')
    expect(m.host.querySelector('[data-testid=adult-toggle]')).not.toBeNull()
    unmount()
    m = await mountSignedOut(restored({ ...adult, immature_id: EGG }))
    expect(m.host.querySelector('[data-testid=immature-card]')!.getAttribute('data-kind')).toBe('egg')
    expect(m.host.querySelector('[data-testid=adult-toggle]')!.getAttribute('aria-expanded')).toBe('false')
    expect(m.host.querySelector('[data-testid=compare]')).toBeNull()
  })
})
