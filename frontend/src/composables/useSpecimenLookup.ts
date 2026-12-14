import { computed, toRaw } from 'vue'
import { formatSerial, isoToSerial, serialToIso, todayIso } from '../lib/dates'
import { buildIndex, factsOf, lifeOf, lookAlikes, searchKey, usedSamples, type Entry, type Facts } from '../lib/deaths'
import { t } from '../lib/i18n'
import { idTokens, resolveIds } from '../lib/ids'
import { initialsOf } from '../lib/rows'
import type { Table, TableRow } from '../lib/types'
import { usePending } from '../stores/pending'
import { useSession } from '../stores/session'

/** Quick-date option shown beside a DateField (Hoy / Ayer). */
export interface QuickDate {
  iso: string
  name: string
}

/** A typed query that matched no specimen in the sheet, with look-alike ID suggestions. */
export interface TypedMissing {
  typed: string
  alike: string[]
}

export interface SpecimenLookupOptions {
  /** Optional user-typed override for signing initials (used by Tubos). */
  initialsOverride?: () => string
  /** Optional species display override for a row (e.g. specimen() canonical lookup in Muertes). */
  speciesOverride?: (row: TableRow) => string | null
}

/** A row's Insectary_ID as text. */
export const idOfRow = (row: TableRow) => String(row.values.Insectary_ID)

/** Case/separator-insensitive comparison of two Insectary IDs. */
export const sameSpecimenId = (a: string, b: string) => searchKey(a) === searchKey(b)

/** Clutch and entry date as one short line under the species (shared by Muertes & Tubos). */
export function formatFactsLine(facts: Facts): string {
  return [
    facts.clutch && t('clutch {c}', { c: facts.clutch }),
    facts.entered !== null &&
      (facts.wild
        ? t('Capturada {date}', { date: formatSerial(facts.entered) })
        : t('Emergió {date}', { date: formatSerial(facts.entered) })),
  ]
    .filter(Boolean)
    .join(' · ')
}

/**
 * Splits pasted or entered text into multiple ID tokens or a range (`B0D-B9D`).
 * Returns `null` for a single plain ID so callers can run single-ID lookup instead.
 */
export function parseBulkIdTokens(text: string): string[] | null {
  const tokens = idTokens(text)
  return tokens.length > 1 || tokens[0]?.includes('-') ? tokens : null
}

/**
 * Shared insectary specimen lookup, session/date boilerplate, and look-alike
 * helpers used across DeathsCards, EmergedCards, and TubesCards.
 */
export function useSpecimenLookup(
  table: () => Table | undefined,
  collectors: () => string[],
  options: SpecimenLookupOptions = {},
) {
  const session = useSession()
  const pending = usePending()

  const today = computed(() => isoToSerial(todayIso()))
  const quickDates = computed<QuickDate[]>(() => [
    { iso: todayIso(), name: t('Hoy') },
    { iso: serialToIso(today.value - 1), name: t('Ayer') },
  ])
  const initials = computed(() => {
    const custom = options.initialsOverride?.().trim().toUpperCase()
    return custom || initialsOf(session.user?.displayName || '', collectors(), session.user?.username || '')
  })
  const canEdit = computed(() => session.canEdit)

  // Indexed once per version of Insectary_data (13k+ rows: typing stays instant).
  const index = computed<Entry[]>(() => {
    const current = table()
    return current ? buildIndex(current.rows) : []
  })
  const byKey = computed(() => new Map(index.value.map(e => [e.key, e])))
  const known = computed(() => new Map(index.value.map(e => [e.key, e.id])))
  const rowById = computed(() => new Map((table()?.rows || []).map(r => [r.id, r])))
  const usedSampleIds = computed(() => usedSamples(index.value))

  /** Rows alive in the sheet; rows with unsaved edits are re-evaluated live. */
  const aliveSaved = computed(() => {
    const out = new Set<string>()
    for (const e of index.value) if (lifeOf(f => e.row.values[f] ?? null).state === 'alive') out.add(e.row.id)
    return out
  })

  const get = (row: TableRow) => (field: string) => pending.value(row, field)

  const isAlive = (entry: Entry) =>
    toRaw(pending.edits)[entry.row.id] ? lifeOf(get(entry.row)).state === 'alive' : aliveSaved.value.has(entry.row.id)

  const factsFor = (row: TableRow): Facts => {
    const facts = factsOf(get(row), today.value)
    const species = options.speciesOverride?.(row)
    return species ? { ...facts, species } : facts
  }

  const lookAlikesFor = (text: string): string[] => lookAlikes(text, known.value)

  function typedMissingFor(query: string, hasSuggestions: boolean, ready: boolean): TypedMissing | null {
    const key = searchKey(query)
    if (key.length < 2 || hasSuggestions || !ready) return null
    return { typed: query.trim(), alike: lookAlikes(key, known.value) }
  }

  const resolveTokens = (tokens: string[]) => resolveIds(tokens, index.value.map(e => e.id))

  return {
    today,
    quickDates,
    initials,
    canEdit,
    index,
    byKey,
    known,
    rowById,
    usedSampleIds,
    aliveSaved,
    get,
    isAlive,
    factsFor,
    idOf: idOfRow,
    sameId: sameSpecimenId,
    line: formatFactsLine,
    lookAlikesFor,
    typedMissingFor,
    resolveTokens,
  }
}
