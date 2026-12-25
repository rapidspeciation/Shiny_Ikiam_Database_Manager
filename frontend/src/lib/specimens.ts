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
/** The index as the server sent it, to put a save's entries in (updateSpecimens). */
let entries: SpecimenRow[] = []
/** Entries go by the start of their record's id, this long (the server checks that no two records share it). */
let idLength = Infinity
const short = (id: string) => id.slice(0, idLength)

/** GET /api/specimens?view=compact (server/grid.mjs compactSpecimens): columns; name, sex and kind point at `texts`. */
interface CompactSpecimens {
  idLength: number
  ids: string[]
  labels: string[]
  name: number[]
  sex: number[]
  kind: number[]
  texts: string[]
}
/** Signed out, waiting for the first name asked for, on its way, here, or failed (asked again after a while). */
let state: 'off' | 'waiting' | 'loading' | 'ready' = 'off'
let retryAt = 0
const RETRY_MS = 30_000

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

export function setSpecimenRows(rows: SpecimenRow[], length = Infinity) {
  entries = rows
  idLength = length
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

/**
 * One lookup for the entire app, including views that don't load the two full sheets.
 * Signing in only allows it: the index (about 200 kB) is read when a page first shows a
 * butterfly's name (specimen), and Inicio never does. Signing out forgets it.
 */
export function loadSpecimens(signedIn: boolean) {
  generation++
  setSpecimenRows([])
  state = signedIn ? 'waiting' : 'off'
  retryAt = 0
}

async function read() {
  const epoch = ++generation
  state = 'loading'
  try {
    const c = await api<CompactSpecimens>('specimens?view=compact')
    if (epoch !== generation) return
    setSpecimenRows(
      c.ids.map((id, i) => [id, c.labels[i], c.texts[c.name[i]], c.texts[c.sex[i]], c.texts[c.kind[i]] as SpecimenKind]),
      c.idLength,
    )
    state = 'ready'
  } catch {
    // A first offline visit still has the row's own fields.
    if (epoch !== generation) return
    state = 'waiting'
    retryAt = Date.now() + RETRY_MS
  }
}
function need() {
  if (state === 'waiting' && Date.now() >= retryAt) void read()
}

/** A save of more records than this reads the whole index again. */
const MAX_CHANGES = 60
/** Serializes delta merges so overlapping rapid saves never apply out of order. */
let updateQueue: Promise<void> = Promise.resolve()
/**
 * After a save that may change names: asks only for the entries of the saved `records` (and of the butterflies
 * linked to them by CAM). Without them (unknown records, too many, a nameless collection record whose prior CAM
 * is not in `entries`, or a short-id prefix collision) the index is read again. Nothing when no page has asked
 * for a name yet.
 */
export function updateSpecimens(records: { id: string; sheet: string }[] | null): Promise<void> {
  const run = async () => {
    if (state !== 'ready' && state !== 'loading') return
    const saved = records?.filter(r => r.sheet === 'Collection_data' || r.sheet === 'Insectary_data')
    // On its way: the answer may be from before the save.
    if (state === 'loading' || !saved || saved.length > MAX_CHANGES) return read()
    if (!saved.length) return
    const epoch = generation
    const ids = new Set(saved.map(r => r.id))
    const starts = new Set([...ids].map(short))
    // A nameless collection record is omitted from `entries`, so its prior CAM cannot be recovered locally.
    const indexedStarts = new Set(entries.map(e => e[0]))
    if (saved.some(r => r.sheet === 'Collection_data' && !indexedStarts.has(short(r.id)))) return read()
    // The CAMs these rows had: the butterflies linked to them change too.
    const cams = entries.filter(e => e[4] === 'cam' && e[1] && starts.has(e[0])).map(e => e[1])
    try {
      const query = new URLSearchParams({
        ids: [...ids].join(','),
        ...(cams.length ? { cams: cams.join(',') } : {}),
        ...(Number.isFinite(idLength) ? { idLength: String(idLength) } : {}),
      })
      const change = await api<{ ids: string[]; rows: SpecimenRow[]; reload?: boolean }>(`specimens/changes?${query}`)
      if (epoch !== generation) return
      if (change.reload) return read()
      const touched = new Set(change.ids.map(short))
      const now = change.rows.map((r): SpecimenRow => [short(r[0]), r[1], r[2], r[3], r[4]])
      setSpecimenRows([...entries.filter(e => !touched.has(e[0])), ...now], idLength)
    } catch {
      if (epoch === generation) await read()
    }
  }
  const next = updateQueue.then(run, run)
  updateQueue = next.catch(() => {})
  return next
}

export function specimen(
  id?: string | null,
  label?: string | null,
  options: boolean | { nameOnly?: boolean; sheet?: string | null } = false,
) {
  const nameOnly = typeof options === 'boolean' ? options : !!options.nameOnly
  const sheet = typeof options === 'boolean' ? null : (options.sheet ?? null)
  if (id || (label && !(sheet && NON_SPECIMEN_SHEETS.has(sheet)))) need()
  const { byId, byCam, byInsectary } = maps.value
  const byRecord = id ? byId.get(short(id)) : undefined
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
