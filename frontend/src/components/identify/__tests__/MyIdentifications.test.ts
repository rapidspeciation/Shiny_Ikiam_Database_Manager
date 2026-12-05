import { afterEach, describe, expect, it } from 'vitest'
import { createApp, h, nextTick } from 'vue'
import MyIdentifications from '../MyIdentifications.vue'
import { locale, t } from '../../../lib/i18n'
import type { LogEntry } from '../../../lib/identifyLog'

// «Mis identificaciones» with caterpillar / pupa / egg items: the immature answer, never the adult wing guess; adult
// items exactly as before.
let unmount = () => {}
afterEach(() => {
  unmount()
  locale.value = 'es'
})

const base = { thumb: 'data:image/jpeg;base64,AA==', ai: 'Oleria onega', p: 0.91, pick: null, side: null, saved: true }
const ENTRIES: Record<string, LogEntry> = {
  adult: { ...base, at: '2026-12-05T10:00:00.000Z' },
  species: { ...base, at: '2026-12-05T10:01:00.000Z', imm: { stage: 'larva', rank: 'species', name: 'Mechanitis polymnia', p: 0.9305 } },
  family: { ...base, at: '2026-12-05T10:02:00.000Z', imm: { stage: 'larva', rank: 'family', name: 'Nymphalidae', p: 0.9127 } },
  abstain: { ...base, at: '2026-12-05T10:03:00.000Z', imm: { stage: 'pupa', rank: 'abstain' } },
  egg: { ...base, at: '2026-12-05T10:04:00.000Z', imm: { stage: 'egg', rank: 'unsupported_stage' } },
}

async function mount(entries: LogEntry[], lang: 'es' | 'en' = 'es') {
  locale.value = lang
  const el = document.createElement('div')
  document.body.appendChild(el)
  const app = createApp({ render: () => h(MyIdentifications, { entries: entries.map(e => ({ ...e, reprocess: false })), current: null, busy: false }) })
  app.config.globalProperties.$t = t
  app.mount(el)
  unmount = () => {
    app.unmount()
    el.remove()
  }
  await nextTick()
  return el
}
const row = (el: HTMLElement) => el.querySelector<HTMLElement>('[data-testid=history-load]')!
const flat = (n: Element | null) => n?.textContent?.replace(/\s+/g, ' ').trim() ?? ''

describe('MyIdentifications', () => {
  it('an adult item is as before: the AI species in italics and its %', async () => {
    const el = await mount([ENTRIES.adult])
    expect(el.querySelector('[data-testid=history-immature]')).toBeNull()
    expect(row(el).querySelector('i')!.textContent).toBe('Oleria onega')
    expect(flat(row(el))).toContain('91 %')
    expect(row(el).getAttribute('aria-label')).toBe('Ver Oleria onega')
  })

  it('a confirmed caterpillar species: its name in italics, the stage, its calibrated %; never the adult guess', async () => {
    for (const [lang, stage] of [['es', 'Oruga'], ['en', 'Caterpillar']] as const) {
      const el = await mount([ENTRIES.species], lang)
      const imm = el.querySelector('[data-testid=history-immature]')!
      expect(imm.querySelector('i')!.textContent).toBe('Mechanitis polymnia')
      expect(imm.querySelector('.hist-stage')!.textContent).toBe(stage)
      expect(flat(imm)).toContain('93 %')
      expect(flat(el)).not.toContain('Oleria')
      expect(flat(el)).not.toContain('91 %')
      unmount()
    }
  })

  it('family only: the family upright', async () => {
    const el = await mount([ENTRIES.family])
    const imm = el.querySelector('[data-testid=history-immature]')!
    expect(imm.querySelector('i')).toBeNull()
    expect(flat(imm)).toContain('Nymphalidae')
    expect(flat(imm)).toContain('91 %')
    expect(flat(el)).not.toContain('Oleria')
  })

  it('abstain and egg: the stage and «not identified», no taxon, no %', async () => {
    for (const [lang, abstain, egg] of [
      ['es', 'Pupa · Sin identificar', 'Huevo · Sin identificar'],
      ['en', 'Pupa · Not identified', 'Egg · Not identified'],
    ] as const) {
      const el = await mount([ENTRIES.abstain, ENTRIES.egg], lang)
      const [a, e] = [...el.querySelectorAll('[data-testid=history-immature]')]
      expect(flat(a)).toContain(abstain)
      expect(flat(e)).toContain(egg)
      expect(flat(el)).not.toContain('Oleria')
      expect(flat(el)).not.toMatch(/\d %/)
      expect(row(el).getAttribute('aria-label')).toContain(abstain)
      unmount()
    }
  })
})
