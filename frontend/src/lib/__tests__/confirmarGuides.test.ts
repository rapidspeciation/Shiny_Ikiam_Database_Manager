import { readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { describe, expect, it } from 'vitest'
import {
  buildTaxonomicTree,
  filterGuides,
  guideImageUrl,
  normalizeGuideText,
  shortGuideTaxon,
  splitTaxonName,
  type ConfirmarGuidesCatalog,
} from '../confirmarGuides'
import type { ConfirmarVisualManifest } from '../confirmarVisualRouter'

const PUBLIC_CONFIRMAR = resolve(import.meta.dirname, '../../../public/identificar/confirmar')
const CATALOG_RAW = readFileSync(resolve(PUBLIC_CONFIRMAR, 'confirmar_guides_catalog.json'), 'utf8')
const CATALOG = JSON.parse(CATALOG_RAW) as ConfirmarGuidesCatalog
const MANIFEST = JSON.parse(
  readFileSync(resolve(PUBLIC_CONFIRMAR, 'confirmar_visual_manifest.json'), 'utf8'),
) as ConfirmarVisualManifest

describe('confirmarGuides 91-card catalog integrity', () => {
  it('matches all 91 active cards in confirmar_visual_manifest.json 1-to-1 with EN/ES parity', () => {
    expect(CATALOG.schema).toBe('confirmar-guides-catalog/1')
    expect(CATALOG.counts.total_guides).toBe(91)
    expect(CATALOG.counts.ithomiini).toBe(59)
    expect(CATALOG.counts.non_ithomiini).toBe(29)
    expect(CATALOG.counts.cross_subfamily).toBe(3)
    expect(CATALOG.guides).toHaveLength(91)

    const manifestCards = new Map<string, { en: { path: string; sha256: string; width: number; height: number }; es: { path: string; sha256: string; width: number; height: number } }>()
    for (const pair of Object.values(MANIFEST.pairs)) {
      for (const route of pair.routes) {
        if (route.status === 'active' && route.card_id && route.assets) {
          manifestCards.set(route.card_id, route.assets)
        }
      }
    }
    expect(manifestCards.size).toBe(91)

    for (const guide of CATALOG.guides) {
      const m = manifestCards.get(guide.card_id)
      expect(m, guide.card_id).toBeDefined()
      for (const lang of ['en', 'es'] as const) {
        expect(guide.assets[lang].path).toBe(m![lang].path)
        expect(guide.assets[lang].sha256).toBe(m![lang].sha256)
        expect(guide.assets[lang].width).toBe(m![lang].width)
        expect(guide.assets[lang].height).toBe(m![lang].height)
        expect(guide[lang].region.length).toBeGreaterThan(0)
        expect(guide[lang].steps.length).toBeGreaterThan(0)
      }
      expect(guide.en.steps.length).toBe(guide.es.steps.length)
    }
  })

  it('leaks zero CAM museum IDs and zero internal wave machinery in public copy', () => {
    expect(CATALOG_RAW).not.toMatch(/\bCAM\d{5,7}\b/i)
    for (const guide of CATALOG.guides) {
      for (const lang of ['en', 'es'] as const) {
        const blob = JSON.stringify(guide[lang])
        expect(blob, `${guide.card_id}:${lang}`).not.toMatch(/\bwave\d/i)
        expect(blob, `${guide.card_id}:${lang}`).not.toMatch(/subspecies_and_side|side_only|pilot\s*10/i)
      }
    }
  })

  it('includes all 5 real-world Pilot-10 card improvements cleanly in EN and ES without contradictions or wrong claims', () => {
    const byId = new Map(CATALOG.guides.map(g => [g.card_id, g]))

    const w601 = byId.get('w6_01')!
    expect(w601.en.field_tip?.body).toMatch(/yellow.*antennae/i)
    expect(w601.es.field_tip?.body).toMatch(/antenas.*amarill/i)
    expect(w601.en.field_tip?.body).not.toMatch(/speckled/i)
    expect(w601.en.steps).toHaveLength(2)

    const w721 = byId.get('w7_21')!
    expect(w721.en.field_tip?.body).toMatch(/provisional.*underside|not yet validated/i)
    expect(w721.es.field_tip?.body).toMatch(/provisional.*aún sin validar/i)
    expect(w721.en.field_note?.body).not.toMatch(/set aside for testing/i)
    expect(w721.en.field_note?.body).not.toMatch(/white outer-edge dots/i)
    expect(w721.en.field_tip?.body).not.toMatch(/median band/i)
    expect(w721.en.steps).toHaveLength(2)

    const p01e = byId.get('p01_east_napo')!
    expect(p01e.en.field_tip?.body).toMatch(/step 2.*only as support/i)
    expect(p01e.en.field_tip?.body).not.toMatch(/absent in h\. melpomene/i)
    expect(p01e.es.field_tip?.body).toMatch(/paso 2.*solo como apoyo/i)

    const w3b12 = byId.get('w3b_12')!
    expect(w3b12.en.field_tip?.body).toMatch(/orange band is not enough on its own/i)
    expect(w3b12.es.field_tip?.body).toMatch(/banda naranja anterior no basta por sí sola/i)
    expect(w3b12.en.field_note?.body).not.toMatch(/always rely on the broad blocky/i)
    expect(w3b12.es.field_note?.body).not.toMatch(/guíese siempre por la banda naranja/i)
    expect(w3b12.en.steps[0].caution).toMatch(/confirm from the underside/i)
    expect(w3b12.es.steps[0].caution).toMatch(/confirme con el reverso/i)

    const w606 = byId.get('w6_06')!
    expect(w606.en.field_tip?.body).toMatch(/derasa.*apical/i)
    expect(w606.es.field_tip?.body).toMatch(/derasa.*apicales/i)
    expect(w606.en.field_tip?.body).not.toMatch(/lower-outer forewing corner/i)
  })

  it('never assigns trailing image-slot view tags to the wrong diagnostic step (w3b_12, w3b_09)', () => {
    const byId = new Map(CATALOG.guides.map(g => [g.card_id, g]))
    const w3b12 = byId.get('w3b_12')!
    expect(w3b12.en.steps[1].view).toBeNull()
    expect(w3b12.es.steps[1].view).toBeNull()
    const w3b09 = byId.get('w3b_09')!
    expect(w3b09.en.steps[1].view).toBeNull()
    expect(w3b09.es.steps[1].view).toBeNull()
  })
})

describe('confirmarGuides search & taxonomic tree', () => {
  it('matches species, subspecies aliases, genus, tribe, region, and EN/ES diagnostic cues accurately', () => {
    expect(normalizeGuideText('Amazonía · Chocó')).toBe('amazonia · choco')

    expect(filterGuides(CATALOG.guides, 'schunkei').map(g => g.card_id)).toContain('p01_east_napo')
    expect(filterGuides(CATALOG.guides, 'alithea').map(g => g.card_id)).toEqual(
      expect.arrayContaining(['p14', 'w3a_15', 'w4_11']),
    )
    expect(filterGuides(CATALOG.guides, 'Brassolini').map(g => g.card_id)).toEqual(
      expect.arrayContaining(['w3b_08', 'w5_10']),
    )
    expect(filterGuides(CATALOG.guides, 'yellow antennae').map(g => g.card_id)).toContain('w6_01')
    expect(filterGuides(CATALOG.guides, 'antenas amarillas').map(g => g.card_id)).toContain('w6_01')
    expect(filterGuides(CATALOG.guides, 'choco').map(g => g.card_id)).toContain('p01_west')
    expect(filterGuides(CATALOG.guides, 'amazonia').map(g => g.card_id)).toContain('p01_east_napo')

    // Standalone Andes-side tokens must match strictly by side_andes (never "este" matching "oeste" or "napo" matching all East)
    expect(filterGuides(CATALOG.guides, 'este')).toHaveLength(74)
    expect(filterGuides(CATALOG.guides, 'east')).toHaveLength(74)
    expect(filterGuides(CATALOG.guides, 'oeste')).toHaveLength(30)
    expect(filterGuides(CATALOG.guides, 'west')).toHaveLength(30)
    const napoHits = filterGuides(CATALOG.guides, 'napo').map(g => g.card_id)
    expect(napoHits[0]).toBe('p01_east_napo')
    expect(napoHits.length).toBeLessThanOrEqual(5)
  })

  it('filters cleanly by Andes side (East / West / all)', () => {
    const east = filterGuides(CATALOG.guides, '', 'East')
    const west = filterGuides(CATALOG.guides, '', 'West')
    expect(east.every(g => g.side_andes.includes('East'))).toBe(true)
    expect(west.every(g => g.side_andes.includes('West'))).toBe(true)
    expect(east.map(g => g.card_id)).toContain('p01_east_napo')
    expect(east.map(g => g.card_id)).not.toContain('p01_west')
    expect(west.map(g => g.card_id)).toContain('p01_west')
    expect(west.map(g => g.card_id)).not.toContain('p01_east_napo')
  })

  it('builds a taxonomic tree whose top-level group counts sum strictly to 91 and lists cross-genus pairs under both genera', () => {
    const treeEn = buildTaxonomicTree(CATALOG.guides, 'en')
    const total = treeEn.reduce((sum, group) => sum + group.count, 0)
    expect(total).toBe(91)

    expect(treeEn[0].key).toBe('danainae:ithomiini')
    expect(treeEn[0].count).toBe(59)
    expect(treeEn[1].key).toBe('heliconiinae:heliconiini')
    expect(treeEn[1].count).toBe(12)

    const cross = treeEn.find(g => g.key === 'cross-subfamily:heliconiini-ithomiini')
    expect(cross?.count).toBe(1)
    expect(cross?.genera[0].genus).toBe('Heliconius × Melinaea')

    const crossDism = treeEn.find(g => g.key === 'cross-subfamily:dismorphiinae-ithomiini')
    expect(crossDism?.count).toBe(2)

    // Cross-genus Ithomiini pair p03 (Methona confusa vs Thyridia psidii) appears under both Methona and Thyridia
    const methona = treeEn[0].genera.find(gen => gen.genus === 'Methona')
    const thyridia = treeEn[0].genera.find(gen => gen.genus === 'Thyridia')
    expect(methona?.guides.map(g => g.card_id)).toContain('p03')
    expect(thyridia?.guides.map(g => g.card_id)).toContain('p03')

    const treeEs = buildTaxonomicTree(CATALOG.guides, 'es')
    expect(treeEs.find(g => g.key === 'cross-subfamily:heliconiini-ithomiini')?.label).toContain('Mimetismo entre subfamilias')
  })

  it('formats versioned WebP URLs and taxon labels', () => {
    const p01 = CATALOG.guides.find(g => g.card_id === 'p01_west')!
    const url = guideImageUrl(p01, 'en', 'https://ithomiini-database.com/ithomiini/')
    expect(url).toBe(
      `https://ithomiini-database.com/ithomiini/${p01.assets.en.path}?v=${p01.assets.en.sha256.slice(0, 10)}`,
    )
    expect(splitTaxonName('Heliconius erato lativitta')).toEqual({ species: 'Heliconius erato', form: 'lativitta' })
    expect(shortGuideTaxon('Heliconius erato lativitta')).toBe('H. erato lativitta')
  })
})
