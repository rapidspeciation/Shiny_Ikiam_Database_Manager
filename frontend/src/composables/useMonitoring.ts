import { computed, inject, type InjectionKey, ref, shallowRef } from 'vue'
import { api } from '../lib/api'
import {
  isMonitoringRow,
  locateCapture,
  matchWalk,
  monitoringDays,
  noPurpose,
  taxaFrom,
  tribesFrom,
  type ImportedCapture,
  type TrackPoint,
} from '../lib/monitoring'
import { recapturesOutsideSheet, type LoosePoint } from '../lib/monitoringMap'
import { errorText, notify } from '../lib/notice'
import { type MonitoringTable, useTables } from '../stores/tables'
import { useSheet } from './useSheet'

/** A monitoring walk kept in the app: its GPS track and the captures marked on it. */
export interface StoredTrack {
  id: string
  date: string
  collector: string | null
  name: string
  createdBy: string
  createdAt: string
  /** Its line: empty in the list (it is most of a walk's size); trackLines has those asked for. */
  track: TrackPoint[]
  captures: StoredCapture[]
  wikiloc?: { id: string; url: string } | null
  /** Rows of the walk's day a person said have no point (the pairing board). */
  rowsWithoutPoint?: string[]
  /** Whether the person signed in may remove it (server/monitoring.mjs canDeleteTrack). */
  canDelete?: boolean
}

export type StoredCapture = Pick<
  ImportedCapture,
  | 'lat'
  | 'lon'
  | 'ele'
  | 'text'
  | 'seq'
  | 'species'
  | 'subspecies'
  | 'sex'
  | 'minutes'
  | 'height'
  | 'cloud'
  | 'markId'
  | 'section'
  | 'photos'
> & {
  recapture: boolean
  row?: number | null
  recordId?: string | null
  /** Paired by a person: with a row ('manual') or with none ('none'). */
  link?: 'manual' | 'none' | null
  /** Stored without a row because its pairing was doubtful: left off the map until paired in Dudas. */
  doubt?: boolean
  /** On the map only: a recapture that is not a row of the sheet (its individual's key). */
  outside?: string
}

/** A walk read from a public Wikiloc page by tools/wikiloc, waiting for review. */
export interface WikilocWalk {
  id: string
  wikilocId: string
  url: string
  name: string
  date: string | null
  status: 'waiting' | 'imported'
  trackId: string | null
  createdBy: string
  /** Set when the walk comes from a followed profile (e.g. "AA - Alex Arias"). */
  collector?: string | null
  /** The Wikiloc profile number of the trail's author. */
  author?: string | null
  /** Wikiloc's "Fecha de realización", e.g. "abril 2025". */
  recorded?: string | null
  /** The walk's proposal in the review table (Monitoreo → Importar) and its state (pending, applied, discarded). */
  proposalId?: string | null
  proposalStatus?: string | null
  /** When the recording started (ISO) and how long it took (minutes), from the public page. */
  started?: string | null
  minutes?: number | null
  description?: string | null
  /** Its line: empty in the list (walkLines); a walk stored without one keeps its own (server/index.mjs). */
  track: TrackPoint[]
  waypoints: { lat: number; lon: number; ele: number | null; text: string; photos: string[]; time?: string | null }[]
}

// Shared by the three monitoring panels, so switching between them does not reload.
const tracks = ref<StoredTrack[]>([])
const tracksLoaded = ref(false)
const walks = ref<WikilocWalk[]>([])
let firstRead: Promise<unknown> | null = null

/** The lines read so far, by id: of the walks on the map (trackLines) and of Wikiloc's (walkLines). */
type Lines = Map<string, TrackPoint[]>
const trackLines = shallowRef<Lines>(new Map())
const walkLines = shallowRef<Lines>(new Map())
type Line = { id: string; track: TrackPoint[] }
/** More walks than this at once: all the lines, in one answer whose address stays short. */
const MANY_LINES = 25
const geometry = (ids: string[]) => (ids.length > MANY_LINES ? 'all' : ids.map(encodeURIComponent).join(','))
/** Reads the lines of these walks of the map, when not here yet. */
async function loadTrackLines(ids: string[]) {
  const kept = trackLines.value
  const missing = ids.filter(id => !kept.has(id))
  if (!missing.length) return
  try {
    const { tracks: found } = await api<{ tracks: Line[] }>(`monitoring/tracks?geometry=${geometry(missing)}`)
    // The walks were read again meanwhile: their lines are asked for again.
    if (trackLines.value !== kept) return loadTrackLines(ids)
    trackLines.value = new Map([...kept, ...missing.map(id => [id, [] as TrackPoint[]] as const), ...found.map(l => [l.id, l.track] as const)])
  } catch (e) {
    notify(errorText(e), 'error')
  }
}
/** Reads a Wikiloc walk's line, when not here yet. */
async function loadWalkLine(id: string) {
  if (walkLines.value.has(id)) return
  try {
    const { walks: found } = await api<{ walks: Line[] }>(`monitoring/wikiloc?geometry=${geometry([id])}`)
    walkLines.value = new Map([...walkLines.value, [id, found[0]?.track ?? []]])
  } catch (e) {
    notify(errorText(e), 'error')
  }
}

async function loadWalks() {
  try {
    walks.value = (await api<{ walks: Omit<WikilocWalk, 'track'>[] }>('monitoring/wikiloc?summary=1')).walks.map(w => ({ ...w, track: [] }))
    walkLines.value = new Map()
  } catch (e) {
    notify(errorText(e), 'error')
  }
}

/** An imported walk back to "por revisar" (server/monitoring.mjs reopenWalk). */
async function reopenWalk(id: string) {
  await api(`monitoring/wikiloc/${encodeURIComponent(id)}/reopen`, { method: 'POST', body: {} })
  await loadWalks()
  return walks.value.find(w => w.id === id) || null
}

async function loadTracks() {
  try {
    tracks.value = (await api<{ tracks: Omit<StoredTrack, 'track'>[] }>('monitoring/tracks?summary=1')).tracks.map(w => ({ ...w, track: [] }))
    trackLines.value = new Map()
    tracksLoaded.value = true
  } catch (e) {
    notify(errorText(e), 'error')
  }
}

/**
 * Whether a panel can do with the monitoring's part of Collection_data (a tenth of the sheet): MonitoringView says so
 * for the panels that only show it. Those that add rows need the whole sheet (IDs in use, formulas, choices, every
 * row of a day), which is the default.
 */
export const MONITORING_PART: InjectionKey<() => boolean> = Symbol('monitoring part')

/** Collection_data restricted to the Ikiam monitoring, plus the stored GPS tracks; `whole`: over the whole sheet. */
export function useMonitoring({ whole = !inject(MONITORING_PART, () => false)() } = {}) {
  const module = ref('Collection_data')
  const own = useSheet(module, ref(whole))
  const tables = useTables()
  if (!whole && !tables.tables.Collection_data)
    tables.loadView('Collection_data', 'monitoring').catch(e => notify(errorText(e), 'error'))
  /** The monitoring's part, while the whole sheet is not here. */
  const part = computed(() => {
    if (whole || own.table.value) return undefined
    void tables.versions['Collection_data:monitoring']
    const found = tables.views['Collection_data:monitoring'] as MonitoringTable | undefined
    return found ? { ...found } : undefined
  })
  const sheet = { ...own, table: computed(() => own.table.value ?? part.value) }
  tables.load('SamplingDay_data').catch(() => {})
  /** Collector-days recorded as monitoring in SamplingDay_data. */
  const days = computed(() => (void tables.version, monitoringDays(tables.tables.SamplingDay_data?.rows || [])))
  const rows = computed(() => sheet.table.value?.rows.filter(r => isMonitoringRow(r, days.value)) || [])
  /** Monitoring rows whose Purpose was left empty or "NA" (to fix in the sheet). */
  const withoutPurpose = computed(() => rows.value.filter(noPurpose))
  const taxa = computed(() => part.value?.taxa ?? taxaFrom(sheet.table.value?.rows || []))
  /** Names seen at Ikiam: abbreviations and a missing subspecies in the notes are read against them first. */
  const localTaxa = computed(() =>
    part.value?.localTaxa ?? taxaFrom((sheet.table.value?.rows || []).filter(r => /^ikiam$/i.test(String(r.values.Collection_location ?? '').trim()))),
  )
  /** The 30-preserved rule applies to Ithomiini only (e.g. Heliconius numata is preserved on purpose). */
  const tribes = computed(() => part.value?.tribes ?? tribesFrom(sheet.table.value?.rows || []))
  const isIthomiini = (species: string | null | undefined) => !!species && tribes.value.get(species) === 'Ithomiini'
  /**
   * Recaptures that are not rows of the sheet: written only in notes, or only as
   * Wikiloc points (on the map, or in walks waiting for review for more than two
   * weeks: a recent walk may just not be entered yet).
   */
  const outsideRecaptures = computed(() => {
    if (!sheet.table.value) return []
    const loose: LoosePoint[] = []
    for (const t of tracks.value)
      t.captures.forEach((c, i) => {
        // A doubtful point's mark may be misread: it is no recapture until paired.
        if (!c.row && c.markId && !c.doubt)
          loose.push({ ...c, date: t.date, collector: t.collector, photos: c.photos || [], ref: `${t.id}|${i}` })
      })
    const recent = new Date(Date.now() - 14 * 864e5).toISOString().slice(0, 10)
    for (const w of walks.value) {
      if (w.status !== 'waiting' || !w.date || !w.collector || w.date > recent) continue
      const points = w.waypoints.map(p => locateCapture({ ...p, time: null }, taxa.value, localTaxa.value))
      const match = matchWalk(rows.value, w.date, w.collector, points)
      points.forEach((c, i) => {
        if (!match.matches[i].rows.length && c.markId)
          loose.push({ ...c, date: match.date, collector: w.collector!, ref: `${w.id}|${i}` })
      })
    }
    return recapturesOutsideSheet(rows.value, loose)
  })
  // Two panels opening together (the import and its Wikiloc bar) ask once.
  if (!tracksLoaded.value) firstRead ??= Promise.all([loadTracks(), loadWalks()]).finally(() => (firstRead = null))
  return {
    ...sheet,
    rows,
    days,
    withoutPurpose,
    taxa,
    localTaxa,
    tribes,
    isIthomiini,
    outsideRecaptures,
    tracks,
    tracksLoaded,
    loadTracks,
    trackLines,
    loadTrackLines,
    walks,
    loadWalks,
    walkLines,
    loadWalkLine,
    reopenWalk,
  }
}
