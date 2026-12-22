import { shallowRef } from 'vue'
import { api } from './api'
import { t } from './i18n'

type Identity = [name: string, sex: string]
type SpecimenKind = 'cam' | 'ins'
export type SpecimenRow = [id: string, label: string, species: string, sex: string, kind?: SpecimenKind]

interface SpecimenMaps {
  byId: Map<string, Identity>
  byCam: Map<string, Identity | null>
  byInsectary: Map<string, Identity | null>
}

const emptyMaps = (): SpecimenMaps => ({ byId: new Map(), byCam: new Map(), byInsectary: new Map() })
const maps = shallowRef<SpecimenMaps>(emptyMaps())
let generation = 0

/** Sheets whose row labels (dates, clutches, locations, reference tables) are not butterfly IDs. */
const NON_SPECIMEN_SHEETS = new Set([
  'SamplingDay_data',
  'Insectary_stocks',
  'Location_data',
  'Melinaea_eggs',
  'CRISPR',
  'Taxonomy_v18Jun25',
  'Lists',
  'File_notes',
  'ME_TempData',
])

const cleanText = (v: unknown) => {
  if (v === null || v === undefined) return ''
  const s = String(v).trim()
  return !s || /^NA$/i.test(s) || s === 'NOT_COLLECTED' ? '' : s
}

function formatIdentity([name, sex]: Identity, nameOnly = false) {
  if (!name) return ''
  if (!sex || nameOnly) return name
  const lower = sex.toLowerCase()
  return name + ' · ' + (lower === 'male' ? t('macho') : lower === 'female' ? t('hembra') : sex)
}

function putUnique(target: Map<string, Identity | null>, key: string, value: Identity) {
  if (!key) return
  target.set(key, target.has(key) ? null : value)
}

export function setSpecimenRows(rows: SpecimenRow[]) {
  const next = emptyMaps()
  for (const [id, label, species, sex, kind] of rows) {
    const entry: Identity = [species, sex]
    next.byId.set(id, entry)
    const key = label.trim().toUpperCase()
    if (!key) continue
    const bucket = kind === 'cam' ? next.byCam : kind === 'ins' ? next.byInsectary : /^CAM/i.test(key) ? next.byCam : next.byInsectary
    putUnique(bucket, key, entry)
  }
  maps.value = next
}

/** One lookup for the entire app, including views that don't load the two full sheets. */
export async function loadSpecimens(signedIn: boolean) {
  const epoch = ++generation
  if (!signedIn) {
    maps.value = emptyMaps()
    return
  }
  try {
    const rows = await api<SpecimenRow[]>('specimens')
    if (epoch !== generation) return
    setSpecimenRows(rows)
  } catch { /* A first offline visit still has the row's own fields. */ }
}

export function specimen(
  id?: string | null,
  label?: string | null,
  options: boolean | { nameOnly?: boolean; sheet?: string | null } = false,
) {
  const nameOnly = typeof options === 'boolean' ? options : !!options.nameOnly
  const sheet = typeof options === 'boolean' ? null : (options.sheet ?? null)
  const { byId, byCam, byInsectary } = maps.value
  const byRecord = id ? byId.get(id) : undefined
  if (byRecord) return formatIdentity(byRecord, nameOnly)
  if (sheet && NON_SPECIMEN_SHEETS.has(sheet)) return ''
  const key = label?.trim().toUpperCase() ?? ''
  if (!key) return ''
  // Collection_data labels can be wild FieldMark_IDs (e.g. B90) that collide with Insectary_IDs:
  // never borrow an Insectary_data butterfly when looking up a Collection_data row by label.
  const hit =
    sheet === 'Collection_data'
      ? byCam.get(key)
      : sheet === 'Insectary_data'
        ? byInsectary.get(key) || byCam.get(key)
        : byCam.get(key) || byInsectary.get(key)
  return hit ? formatIdentity(hit, nameOnly) : ''
}

export interface ProposalSpecimenRow {
  create?: boolean
  recordId?: string | null
  label?: string | null
  before?: Record<string, unknown>
  values?: Record<string, unknown>
}

function rowOwnSpecimen(sheet: string, row: ProposalSpecimenRow): string {
  if (sheet !== 'Collection_data' && sheet !== 'Insectary_data') return ''
  const pick = (field: string) => {
    const v = row.values && field in row.values ? row.values[field] : row.before?.[field]
    return cleanText(v)
  }
  const species = pick('SPECIES')
  if (!species) return ''
  const sub = sheet === 'Collection_data' ? pick('Subspecies_Form') : ''
  const name = !sub || species.endsWith(' ' + sub) ? species : sub.startsWith(species + ' ') ? sub : `${species} ${sub}`
  const sex = pick('Sex')
  return formatIdentity([name, sex])
}

/**
 * Species/sex subtitle for a proposal row:
 * - New rows never borrow an existing butterfly from another sheet/ID namespace (e.g. a wild
 *   Mark_Released FieldMark_ID like B90 matching an insectary-reared B90); they use their own
 *   proposed SPECIES / Subspecies_Form / Sex instead.
 * - Existing rows look up by recordId (and sheet-safe label), falling back to the row's own
 *   species/sex when the sheet had none yet.
 */
export function proposalSpecimen(sheet: string, row?: ProposalSpecimenRow | null): string {
  if (!row || NON_SPECIMEN_SHEETS.has(sheet)) return ''
  if (row.create) return rowOwnSpecimen(sheet, row)
  return specimen(row.recordId, row.label, { sheet }) || rowOwnSpecimen(sheet, row)
}
