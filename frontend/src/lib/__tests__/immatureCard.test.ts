import { describe, expect, it } from 'vitest'
import { immatureCard, immatureSummary } from '../immatureCard'
import { parseImmatureId } from '../identifyResult'
import { CUTOFFS, EGG, IMMATURE_FIXTURES, INTERNAL, LARVA_ABSTAIN, LARVA_FAMILY, LARVA_GENUS, LARVA_SPECIES, PUPA_GENUS } from './fixtures/immatureFixtures'

// The caterpillar / pupa / egg card's wording (components/identify/ImmatureCard.vue), from contract payloads under the
// frozen cuts 0.90 / 0.85 / 0.85.
const view = (raw: unknown) => immatureCard(parseImmatureId(raw))

describe('immatureCard', () => {
  it('the fixtures obey the frozen cuts and the decision they claim', () => {
    for (const f of Object.values(IMMATURE_FIXTURES)) {
      const r = parseImmatureId(f)
      expect(r).not.toBeNull()
      if (!r || !r.triggered) continue
      expect(r.cutoffs).toEqual(CUTOFFS)
      if (!r.species || !r.genus || !r.family) {
        expect(r.decision_rank).toBe('abstain')
        continue
      }
      expect(r.species.prob).toBeLessThanOrEqual(r.genus.prob)
      expect(r.genus.prob).toBeLessThanOrEqual(r.family.prob)
      const expected = r.species.prob >= 0.9 ? 'species' : r.genus.prob >= 0.85 ? 'genus' : r.family.prob >= 0.85 ? 'family' : 'abstain'
      expect(r.decision_rank).toBe(expected)
    }
  })

  it('adult, no answer or a malformed one: no card', () => {
    expect(immatureCard(null)).toBeNull()
    expect(immatureCard(undefined)).toBeNull()
    expect(view({ triggered: true })).toBeNull()
  })

  it('species: the species as headline, family then genus as its path, other genera without the named one', () => {
    const v = view(LARVA_SPECIES)!
    expect(v).toMatchObject({ kind: 'taxon', stage: 'larva', rank: 'species', name: 'Mechanitis polymnia', italic: true, p: 0.9305, altLabel: 'other' })
    if (v.kind !== 'taxon') throw new Error()
    expect(v.path).toEqual([
      { rank: 'family', name: 'Nymphalidae', italic: false },
      { rank: 'genus', name: 'Mechanitis', italic: true },
    ])
    expect(v.alternatives.map(a => a.name)).toEqual(['Melinaea', 'Hypothyris'])
    expect(v.alternatives.every(a => a.family === null)).toBe(true)
  })

  it('genus: the genus as headline, never the unconfirmed species', () => {
    const v = view(LARVA_GENUS)!
    if (v.kind !== 'taxon') throw new Error()
    expect(v).toMatchObject({ rank: 'genus', name: 'Heliconius', italic: true, p: 0.8814, altLabel: 'other' })
    expect(v.path).toEqual([{ rank: 'family', name: 'Nymphalidae', italic: false }])
    expect(JSON.stringify(v)).not.toContain('erato')
    expect(v.alternatives.map(a => a.name)).toEqual(['Eueides', 'Dryas'])
  })

  it('family only: the family upright, no path, every listed genus as likely, another family named', () => {
    const v = view(LARVA_FAMILY)!
    if (v.kind !== 'taxon') throw new Error()
    expect(v).toMatchObject({ rank: 'family', name: 'Nymphalidae', italic: false, p: 0.9127, altLabel: 'likely', path: [] })
    expect(v.alternatives).toEqual([
      { name: 'Caligo', family: null, p: 0.4613 },
      { name: 'Opsiphanes', family: null, p: 0.2381 },
      { name: 'Automeris', family: 'Saturniidae', p: 0.0512 },
    ])
    expect(JSON.stringify(v)).not.toContain('eurilochus')
  })

  it('abstain: no taxon at all', () => {
    expect(view(LARVA_ABSTAIN)).toEqual({ kind: 'abstain', stage: 'larva' })
    expect(view({ ...LARVA_ABSTAIN, stage: 'pupa' })).toEqual({ kind: 'abstain', stage: 'pupa' })
  })

  it('pupa genus and egg', () => {
    expect(view(PUPA_GENUS)).toMatchObject({ kind: 'taxon', stage: 'pupa', rank: 'genus', name: 'Methona' })
    expect(view(EGG)).toEqual({ kind: 'egg', stage: 'egg' })
  })

  it('the history summary: the confirmed taxon and its %, or the stage alone; nothing for an adult', () => {
    const sum = (raw: unknown) => immatureSummary(parseImmatureId(raw))
    expect(immatureSummary(null)).toBeNull()
    expect(sum(LARVA_SPECIES)).toEqual({ stage: 'larva', rank: 'species', name: 'Mechanitis polymnia', p: 0.9305 })
    expect(sum(LARVA_FAMILY)).toEqual({ stage: 'larva', rank: 'family', name: 'Nymphalidae', p: 0.9127 })
    expect(sum(PUPA_GENUS)).toEqual({ stage: 'pupa', rank: 'genus', name: 'Methona', p: 0.8702 })
    expect(sum(LARVA_ABSTAIN)).toEqual({ stage: 'larva', rank: 'abstain' })
    expect(sum(EGG)).toEqual({ stage: 'egg', rank: 'unsupported_stage' })
  })

  it('no internal field reaches the view', () => {
    for (const f of Object.values(IMMATURE_FIXTURES)) {
      const text = JSON.stringify(view(f))
      for (const word of INTERNAL) expect(text).not.toContain(word)
    }
  })
})
