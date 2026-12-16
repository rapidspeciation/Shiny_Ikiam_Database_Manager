/**
 * Pure TypeScript catalog, bilingual instant search, and taxonomic tree builder
 * for the 74-card Confirmar Field Guides browser (/guias).
 */
import type { ConfirmarLocale, SideAndes } from './confirmarVisualRouter'

export interface GuideStep {
  title: string
  view: string | null
  caution: string | null
  side_a: string
  side_b: string
}

export interface GuideNote {
  title: string
  body: string
}

export interface GuideLocaleCopy {
  region: string
  region_detail: string | null
  view_badge: string | null
  subtitle: string | null
  wingspan_a: string | null
  wingspan_b: string | null
  steps: GuideStep[]
  field_note: GuideNote | null
  field_tip: GuideNote | null
}

export interface GuideAsset {
  path: string
  width: number
  height: number
  sha256: string
}

export interface ConfirmarGuide {
  card_id: string
  pair_id: string
  species_a: string
  species_b: string
  taxon_a: string
  taxon_b: string
  genera: string[]
  family: string
  subfamily: string
  tribe: string
  subfamily_a: string
  tribe_a: string
  subfamily_b: string
  tribe_b: string
  taxonomic_scope: 'ithomiini' | 'non_ithomiini' | 'mixed_ithomiini_non_ithomiini'
  group_key: string
  group_en: string
  group_es: string
  side_andes: SideAndes[]
  region_bucket: 'occidente' | 'oriente' | 'both'
  subspecies_aliases: string[]
  sibling_card_ids: string[]
  assets: {
    en: GuideAsset
    es: GuideAsset
  }
  en: GuideLocaleCopy
  es: GuideLocaleCopy
}

export interface ConfirmarGuidesCatalog {
  schema: 'confirmar-guides-catalog/1'
  counts: {
    total_guides: number
    ithomiini: number
    non_ithomiini: number
    cross_subfamily: number
  }
  guides: ConfirmarGuide[]
}

export type RegionFilter = 'all' | 'East' | 'West'

export interface TaxonomicGenusNode {
  key: string
  genus: string
  count: number
  guides: ConfirmarGuide[]
}

export interface TaxonomicGroupNode {
  key: string
  label: string
  count: number
  genera: TaxonomicGenusNode[]
}

export const CONFIRMAR_GUIDES_CATALOG_PATH = 'identificar/confirmar/confirmar_guides_catalog.json'

/** Accent-insensitive, lower-case, whitespace-collapsed normalization for bilingual search. */
export function normalizeGuideText(value: string | null | undefined): string {
  return (value ?? '')
    .normalize('NFD')
    .replace(/[\u0300-\u036f]/g, '')
    .toLowerCase()
    .replace(/\s+/g, ' ')
    .trim()
}

const SIDE_TOKEN_MAP: Record<string, SideAndes> = {
  east: 'East',
  este: 'East',
  oriente: 'East',
  west: 'West',
  oeste: 'West',
  occidente: 'West',
}

/** Build the pre-normalized bilingual search index strings for one guide. */
export function buildGuideSearchIndex(guide: ConfirmarGuide): { primary: string; full: string } {
  const primaryParts = [
    guide.species_a,
    guide.species_b,
    guide.taxon_a,
    guide.taxon_b,
    ...guide.genera,
    ...guide.subspecies_aliases,
    guide.family,
    guide.subfamily,
    guide.tribe,
    guide.subfamily_a,
    guide.tribe_a,
    guide.subfamily_b,
    guide.tribe_b,
    guide.group_en,
    guide.group_es,
    guide.en.region,
    guide.en.region_detail ?? '',
    guide.es.region,
    guide.es.region_detail ?? '',
  ]

  const cueParts: string[] = []
  for (const loc of [guide.en, guide.es]) {
    if (loc.view_badge) cueParts.push(loc.view_badge)
    if (loc.subtitle) cueParts.push(loc.subtitle)
    for (const step of loc.steps) {
      cueParts.push(step.title, step.side_a, step.side_b)
      if (step.view) cueParts.push(step.view)
      if (step.caution) cueParts.push(step.caution)
    }
    if (loc.field_note) cueParts.push(loc.field_note.title, loc.field_note.body)
    if (loc.field_tip) cueParts.push(loc.field_tip.title, loc.field_tip.body)
  }

  const primary = normalizeGuideText(primaryParts.join(' '))
  const full = normalizeGuideText(`${primary} ${cueParts.join(' ')}`)
  return { primary, full }
}

const searchIndexCache = new WeakMap<ConfirmarGuide, { primary: string; full: string }>()

function getSearchIndex(guide: ConfirmarGuide): { primary: string; full: string } {
  let cached = searchIndexCache.get(guide)
  if (!cached) {
    cached = buildGuideSearchIndex(guide)
    searchIndexCache.set(guide, cached)
  }
  return cached
}

/**
 * Filter guides by Andes region and bilingual query.
 * Every whitespace-separated query token must match: standalone Andes-side words
 * (east/este/oriente, west/oeste/occidente) match strictly against `side_andes` so
 * "este" never falsely matches "oeste"; all other tokens match taxonomy, aliases,
 * real region metadata, and EN/ES diagnostic cues.
 */
export function filterGuides(
  guides: readonly ConfirmarGuide[],
  query: string,
  region: RegionFilter = 'all',
): ConfirmarGuide[] {
  const regionFiltered =
    region === 'all' ? guides : guides.filter(g => g.side_andes.includes(region))
  const normQuery = normalizeGuideText(query)
  if (!normQuery) return [...regionFiltered]

  const tokens = normQuery.split(' ').filter(Boolean)
  const requiredSides: SideAndes[] = []
  const textTokens: string[] = []
  for (const tok of tokens) {
    const mappedSide = SIDE_TOKEN_MAP[tok]
    if (mappedSide) requiredSides.push(mappedSide)
    else textTokens.push(tok)
  }

  const primaryHits: ConfirmarGuide[] = []
  const cueHits: ConfirmarGuide[] = []

  for (const guide of regionFiltered) {
    if (!requiredSides.every(side => guide.side_andes.includes(side))) continue
    const idx = getSearchIndex(guide)
    if (!textTokens.every(tok => idx.full.includes(tok))) continue
    if (textTokens.length > 0 && textTokens.every(tok => idx.primary.includes(tok))) primaryHits.push(guide)
    else cueHits.push(guide)
  }
  return [...primaryHits, ...cueHits]
}

function groupPriority(key: string): number {
  if (key === 'danainae:ithomiini') return 0
  if (key === 'heliconiinae:heliconiini') return 1
  if (key.startsWith('cross-subfamily:')) return 2
  return 3
}

/**
 * Build the collapsible taxonomic tree: Subfamily / Tribe -> Genus -> Guide card.
 * Top-level group counts sum strictly to the exact number of unique matching guides.
 * Within multi-guide tribes, cross-genus pairs appear under each participating genus so
 * browsing by either genus always finds the guide.
 */
export function buildTaxonomicTree(
  guides: readonly ConfirmarGuide[],
  locale: ConfirmarLocale,
): TaxonomicGroupNode[] {
  const byGroup = new Map<string, { label: string; guides: ConfirmarGuide[] }>()

  for (const guide of guides) {
    const existing = byGroup.get(guide.group_key)
    if (existing) {
      existing.guides.push(guide)
    } else {
      byGroup.set(guide.group_key, {
        label: locale === 'en' ? guide.group_en : guide.group_es,
        guides: [guide],
      })
    }
  }

  const groups: TaxonomicGroupNode[] = []
  for (const [key, entry] of byGroup.entries()) {
    const byGenus = new Map<string, ConfirmarGuide[]>()

    if (entry.guides.length === 1 && entry.guides[0].genera.length === 2 && key.startsWith('cross-subfamily:')) {
      const only = entry.guides[0]
      byGenus.set(`${only.genera[0]} × ${only.genera[1]}`, [only])
    } else {
      for (const guide of entry.guides) {
        for (const genus of guide.genera) {
          const list = byGenus.get(genus)
          if (list) list.push(guide)
          else byGenus.set(genus, [guide])
        }
      }
    }

    const genera: TaxonomicGenusNode[] = [...byGenus.entries()]
      .sort(([a], [b]) => a.localeCompare(b))
      .map(([genus, list]) => ({
        key: `${key}::${genus}`,
        genus,
        count: list.length,
        guides: [...list].sort((a, b) =>
          `${a.taxon_a} ${a.taxon_b}`.localeCompare(`${b.taxon_a} ${b.taxon_b}`),
        ),
      }))

    groups.push({
      key,
      label: entry.label,
      count: entry.guides.length,
      genera,
    })
  }

  groups.sort((a, b) => {
    const pa = groupPriority(a.key)
    const pb = groupPriority(b.key)
    if (pa !== pb) return pa - pb
    if (b.count !== a.count) return b.count - a.count
    return a.label.localeCompare(b.label)
  })

  return groups
}

/** Resolve a versioned WebP URL matching server/offline-id.mjs immutable cardVersioned() caching. */
export function guideImageUrl(guide: ConfirmarGuide, lang: ConfirmarLocale, rootUrl?: string): string {
  const asset = guide.assets[lang]
  const versioned = asset.sha256 ? `${asset.path}?v=${asset.sha256.slice(0, 10)}` : asset.path
  if (!rootUrl) return versioned
  try {
    return new URL(versioned, rootUrl).href
  } catch {
    return versioned
  }
}

/** Split a taxon name into species (first 2 words) and infraspecific epithet/form (remaining words). */
export function splitTaxonName(taxon: string): { species: string; form: string } {
  const words = taxon.trim().split(/\s+/)
  return {
    species: words.slice(0, 2).join(' '),
    form: words.slice(2).join(' '),
  }
}

/** Shorten a taxon label for compact tree rows (e.g. "Heliconius erato lativitta" -> "H. erato lativitta"). */
export function shortGuideTaxon(taxon: string): string {
  const words = taxon.trim().split(/\s+/)
  if (words.length < 2) return taxon.trim()
  return `${words[0][0]}. ${words.slice(1).join(' ')}`
}

/** Load the static 74-card catalog JSON relative to the app root. */
export async function fetchGuidesCatalog(rootUrl: string, signal?: AbortSignal): Promise<ConfirmarGuidesCatalog> {
  const url = new URL(CONFIRMAR_GUIDES_CATALOG_PATH, rootUrl).href
  const res = await fetch(url, { signal })
  if (!res.ok) throw new Error(`HTTP ${res.status}`)
  const data = (await res.json()) as ConfirmarGuidesCatalog
  if (data?.schema !== 'confirmar-guides-catalog/1' || !Array.isArray(data.guides)) {
    throw new Error('Invalid guides catalog format')
  }
  return data
}
