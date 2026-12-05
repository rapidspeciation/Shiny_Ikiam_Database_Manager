import { afterEach, describe, expect, it } from 'vitest'
import { createApp, h, nextTick } from 'vue'
import ImmatureCard from '../ImmatureCard.vue'
import { locale, t } from '../../../lib/i18n'
import { parseImmatureId } from '../../../lib/identifyResult'
import { EGG, IMMATURE_FIXTURES, INTERNAL, LARVA_ABSTAIN, LARVA_FAMILY, LARVA_GENUS, LARVA_SPECIES, PUPA_GENUS } from '../../../lib/__tests__/fixtures/immatureFixtures'

let unmount = () => {}
afterEach(() => {
  unmount()
  locale.value = 'es'
})

async function mount(raw: unknown, lang: 'es' | 'en' = 'es') {
  locale.value = lang
  const el = document.createElement('div')
  document.body.appendChild(el)
  const app = createApp({ render: () => h(ImmatureCard, { result: parseImmatureId(raw) }) })
  app.config.globalProperties.$t = t
  app.mount(el)
  unmount = () => {
    app.unmount()
    el.remove()
  }
  await nextTick()
  return el
}
const q = (el: HTMLElement, id: string) => {
  const [tid, ...rest] = id.split(' ')
  return el.querySelector(`[data-testid="${tid}"] ${rest.join(' ')}`.trim())
}
const text = (el: HTMLElement, id: string) => q(el, id)?.textContent?.replace(/\s+/g, ' ').trim() ?? null

describe('ImmatureCard', () => {
  it('adult (null): nothing rendered', async () => {
    const el = await mount(null)
    expect(q(el, 'immature-card')).toBeNull()
  })

  it('caterpillar species, Spanish: badge, rank, path to the genus, headline in italics with its %, other genera, no footer', async () => {
    const el = await mount(LARVA_SPECIES)
    expect(text(el, 'immature-stage')).toBe('Oruga')
    expect(text(el, 'immature-rank')).toBe('Especie')
    expect(text(el, 'immature-path')).toBe('Nymphalidae›Mechanitis')
    // the chevron travels with the genus it introduces (wraps with it on a narrow phone)
    const genusStep = q(el, 'immature-path [data-rank=genus]')!
    expect(genusStep.textContent).toBe('›Mechanitis')
    expect(genusStep.className).toContain('whitespace-nowrap')
    expect(q(el, 'immature-path [data-rank=family]')!.textContent).toBe('Nymphalidae')
    expect(q(el, 'immature-path [data-rank=genus] i')).not.toBeNull()
    expect(q(el, 'immature-path [data-rank=family] i')).toBeNull()
    expect(q(el, 'immature-name i')?.textContent).toBe('Mechanitis polymnia')
    expect(text(el, 'immature-p')).toBe('93 %')
    expect(el.textContent).toContain('Otros géneros')
    expect([...el.querySelectorAll('[data-testid=immature-alt]')].map(n => n.textContent?.replace(/\s+/g, ' ').trim())).toEqual(['Melinaea 2 %', 'Hypothyris 1 %'])
    expect(q(el, 'immature-footer')).toBeNull()
    expect(q(el, 'immature-header')!.className).toContain('flex-nowrap')
  })

  it('caterpillar species, English', async () => {
    const el = await mount(LARVA_SPECIES, 'en')
    expect(text(el, 'immature-stage')).toBe('Caterpillar ID')
    expect(text(el, 'immature-rank')).toBe('Species')
    expect(el.textContent).toContain('Other genera')
  })

  it('caterpillar genus: the genus, never the species', async () => {
    const el = await mount(LARVA_GENUS, 'en')
    expect(text(el, 'immature-rank')).toBe('Genus')
    expect(q(el, 'immature-name i')?.textContent).toBe('Heliconius')
    expect(text(el, 'immature-path')).toBe('Nymphalidae')
    expect(el.textContent).not.toContain('erato')
  })

  it('caterpillar family only: upright family, no path, likely genera with another family named', async () => {
    for (const [lang, rank, label] of [['es', 'Familia', 'Géneros probables'], ['en', 'Family', 'Likely genera']] as const) {
      const el = await mount(LARVA_FAMILY, lang)
      expect(text(el, 'immature-rank')).toBe(rank)
      expect(q(el, 'immature-name i')).toBeNull()
      expect(text(el, 'immature-name')).toBe('Nymphalidae')
      expect(q(el, 'immature-path')).toBeNull()
      expect(el.textContent).toContain(label)
      expect(el.querySelectorAll('[data-testid=immature-alt]')).toHaveLength(3)
      expect(text(el, 'immature-alt-family')).toBe('(Saturniidae)')
      unmount()
    }
  })

  it('abstain: the plain sentence, amber, no taxon, no rank', async () => {
    let el = await mount(LARVA_ABSTAIN, 'en')
    expect(q(el, 'immature-card')!.className).toContain('imm-abstain')
    expect(q(el, 'immature-rank')).toBeNull()
    expect(q(el, 'immature-name')).toBeNull()
    expect(text(el, 'immature-abstain')).toBe('Not confident enough to assign a Lepidoptera family. It may be an unfamiliar taxon or a larva of another insect.')
    expect(el.textContent).not.toContain('Erebidae')
    expect(el.textContent).not.toContain('Hypercompe')
    unmount()
    el = await mount({ ...LARVA_ABSTAIN, stage: 'pupa' }, 'es')
    expect(text(el, 'immature-stage')).toBe('Pupa')
    expect(text(el, 'immature-abstain')).toBe('No hay confianza suficiente para asignar una familia de Lepidoptera. Puede ser un taxón poco conocido o una pupa de otro insecto.')
  })

  it('pupa genus', async () => {
    const el = await mount(PUPA_GENUS, 'en')
    expect(text(el, 'immature-stage')).toBe('Pupa ID')
    expect(text(el, 'immature-rank')).toBe('Genus')
    expect(q(el, 'immature-name i')?.textContent).toBe('Methona')
  })

  it('egg: stage only, one sentence, blue, no Lepidoptera claim', async () => {
    for (const [lang, badge, sentence] of [
      ['es', 'Huevo', 'La identificación taxonómica no está disponible para la etapa de huevo.'],
      ['en', 'Egg', 'Taxonomic identification is not supported at the egg stage.'],
    ] as const) {
      const el = await mount(EGG, lang)
      expect(q(el, 'immature-card')!.className).toContain('imm-egg')
      expect(text(el, 'immature-stage')).toBe(badge)
      expect(text(el, 'immature-egg')).toBe(sentence)
      expect(el.textContent).not.toMatch(/Lepidoptera/)
      unmount()
    }
  })

  it('no internal keys, static (no button or link)', async () => {
    for (const f of Object.values(IMMATURE_FIXTURES))
      for (const lang of ['es', 'en'] as const) {
        const el = await mount(f, lang)
        const shown = el.textContent ?? ''
        for (const word of INTERNAL) expect(shown).not.toContain(word)
        expect(shown).not.toMatch(/\btau\b/)
        expect(el.querySelector('button, a, [role=button], [tabindex]')).toBeNull()
        unmount()
      }
  })
})
