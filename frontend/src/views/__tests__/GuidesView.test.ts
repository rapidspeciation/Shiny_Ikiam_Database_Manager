import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import GuidesView from '../GuidesView.vue'
import { locale, t, tn } from '../../lib/i18n'
import type { ConfirmarGuidesCatalog } from '../../lib/confirmarGuides'

const CATALOG = JSON.parse(
  readFileSync(
    resolve(import.meta.dirname, '../../../public/identificar/confirmar/confirmar_guides_catalog.json'),
    'utf8',
  ),
) as ConfirmarGuidesCatalog

let unmount = () => {}
afterEach(() => {
  unmount()
  vi.unstubAllGlobals()
  locale.value = 'es'
  document.body.innerHTML = ''
})

async function mountGuides(initialPath = '/guias', initialLocale: 'en' | 'es' = 'en') {
  locale.value = initialLocale
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => new Response(JSON.stringify(CATALOG), { status: 200, headers: { 'content-type': 'application/json' } })),
  )
  const router = createRouter({
    history: createMemoryHistory(),
    routes: [{ path: '/guias', name: 'guides', component: GuidesView }],
  })
  await router.push(initialPath)
  await router.isReady()

  const host = document.createElement('div')
  document.body.append(host)
  const app = createApp(GuidesView)
  app.use(router)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.mount(host)
  unmount = () => app.unmount()

  const flush = async () => {
    for (let i = 0; i < 6; i++) {
      await Promise.resolve()
      await nextTick()
    }
  }
  await flush()
  return { host, router, flush }
}

describe('GuidesView (91-card Confirmar Field Guides browser)', () => {
  it('loads all 91 guides, shows the taxonomic tree with counts, and renders the preview pane with Identify link', async () => {
    const { host } = await mountGuides('/guias', 'en')
    expect(host.querySelector('[data-testid="guides-tree-count"]')?.textContent).toContain('91 guides')
    expect(host.querySelector('[data-testid="tree-group-danainae:ithomiini"]')?.textContent).toContain('59')
    expect(host.querySelector('[data-testid="tree-group-heliconiinae:heliconiini"]')?.textContent).toContain('12')
    expect(host.querySelector('[data-testid="guide-preview-pane"]')).not.toBeNull()
    expect(host.querySelector('[data-testid="guide-plate-image"]')?.getAttribute('src')).toContain('/cards/en/')
    expect(host.querySelector('[data-testid="guides-top-identify-link"]')?.getAttribute('href')).toContain('identificar/')
  })

  it('filters instantly by Spanish/English diagnostic cues and renders the Pilot-10 field tip', async () => {
    const { host, flush } = await mountGuides('/guias', 'en')
    const input = host.querySelector<HTMLInputElement>('[data-testid="guides-search-input"]')!
    input.value = 'antenas amarillas'
    input.dispatchEvent(new Event('input'))
    await flush()

    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('w6_01')
    expect(host.querySelector('[data-testid="guide-field-tip"]')?.textContent).toMatch(/yellow.*antennae/i)
  })

  it('switches cleanly between EN, ES, and EN + ES bilingual display modes', async () => {
    const { host, flush } = await mountGuides('/guias?guia=w6_06', 'en')
    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('w6_06')
    expect(host.querySelector('[data-testid="guide-plate-image"]')?.getAttribute('src')).toContain('/cards/en/w6_06.webp')

    host.querySelector<HTMLButtonElement>('[data-testid="guide-lang-es"]')!.click()
    await flush()
    expect(host.querySelector('[data-testid="guide-plate-image"]')?.getAttribute('src')).toContain('/cards/es/w6_06.webp')
    expect(host.querySelector('[data-testid="guide-field-tip"]')?.textContent).toMatch(/forma amarilla/i)

    host.querySelector<HTMLButtonElement>('[data-testid="guide-lang-both"]')!.click()
    await flush()
    const tipText = host.querySelector('[data-testid="guide-field-tip"]')?.textContent ?? ''
    expect(tipText).toMatch(/Yellow-morph underside caution/i)
    expect(tipText).toMatch(/Cautela en el reverso de la forma amarilla/i)
  })

  it('switches regional siblings on Heliconius erato/melpomene even while a search query excludes the sibling', async () => {
    const { host, flush } = await mountGuides('/guias', 'en')
    const input = host.querySelector<HTMLInputElement>('[data-testid="guides-search-input"]')!
    input.value = 'lativitta'
    input.dispatchEvent(new Event('input'))
    await flush()

    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('p01_east_napo')
    // Only the other region is listed under "Other region for this pair"
    expect(host.querySelector('[data-testid="guide-sibling-p01_east_napo"]')).toBeNull()
    expect(host.querySelector('[data-testid="guide-sibling-p01_west"]')).not.toBeNull()

    host.querySelector<HTMLButtonElement>('[data-testid="guide-sibling-p01_west"]')!.click()
    await flush()
    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('p01_west')
    expect(input.value).toBe('')

    host.querySelector<HTMLButtonElement>('[data-testid="guide-sibling-p01_east_napo"]')!.click()
    await flush()
    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('p01_east_napo')
    expect(host.querySelector('[data-testid="guide-field-tip"]')?.textContent).toMatch(/Open-wing dorsal photos/i)

    host.querySelector<HTMLButtonElement>('[data-testid="guides-region-West"]')!.click()
    await flush()
    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).not.toBe('p01_east_napo')
  })

  it('allows manually collapsing taxonomic groups while a search filter is active', async () => {
    const { host, flush } = await mountGuides('/guias', 'en')
    const input = host.querySelector<HTMLInputElement>('[data-testid="guides-search-input"]')!
    input.value = 'Heliconius'
    input.dispatchEvent(new Event('input'))
    await flush()

    const groupBtn = host.querySelector<HTMLButtonElement>('[data-testid="tree-group-toggle-heliconiinae:heliconiini"]')!
    expect(groupBtn.getAttribute('aria-expanded')).toBe('true')
    groupBtn.click()
    await flush()
    expect(groupBtn.getAttribute('aria-expanded')).toBe('false')

    // Opening mobile drawer after entering a search expands ALL matching branches immediately (including non-selected ones)
    host.querySelector<HTMLButtonElement>('[data-testid="guides-mobile-drawer-toggle"]')!.click()
    await flush()
    const drawer = host.querySelector('[data-testid="guides-mobile-drawer"]')!
    expect(drawer.querySelector('[data-testid="tree-group-toggle-heliconiinae:heliconiini"]')?.getAttribute('aria-expanded')).toBe('true')
    expect(drawer.querySelector('[data-testid="tree-group-toggle-cross-subfamily:heliconiini-ithomiini"]')?.getAttribute('aria-expanded')).toBe('true')
  })

  it('opens and closes the mobile taxonomic drawer when selecting a guide', async () => {
    const { host, flush } = await mountGuides('/guias', 'es')
    expect(host.querySelector('[data-testid="guides-mobile-drawer"]')).toBeNull()

    host.querySelector<HTMLButtonElement>('[data-testid="guides-mobile-drawer-toggle"]')!.click()
    await flush()
    expect(host.querySelector('[data-testid="guides-mobile-drawer"]')).not.toBeNull()

    const drawer = host.querySelector('[data-testid="guides-mobile-drawer"]')!
    drawer.querySelector<HTMLButtonElement>('[data-testid="tree-group-toggle-heliconiinae:heliconiini"]')!.click()
    await flush()
    drawer.querySelector<HTMLButtonElement>('[data-testid="tree-genus-toggle-Heliconius"]')!.click()
    await flush()
    drawer.querySelector<HTMLButtonElement>('[data-testid="tree-card-p01_east_napo"]')!.click()
    await flush()

    expect(host.querySelector('[data-testid="guides-mobile-drawer"]')).toBeNull()
    expect(host.querySelector('[data-testid="guide-preview-pane"]')?.getAttribute('data-card-id')).toBe('p01_east_napo')
  })
})
