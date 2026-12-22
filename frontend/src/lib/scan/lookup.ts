/**
 * What the workbook has of the tubes scanned: at once from the phone's copy of every tube (GET /api/scans/tubes, kept
 * by the service worker for when there is no signal), then as the server has it now (POST /api/scans/lookup, in
 * batches). Without a connection a tube the copy does not have is «sin comprobar», never missing.
 */
import { shallowReactive } from 'vue'
import { api } from '../api'
import { samePlace } from './export'
import type { LookupState, TubeLookupDetail, TubeSummary } from './types'

const WAIT = 250
const MAX_IDS = 500
const INDEX_AGE = 5 * 60_000
/** A lookup that failed with the connection up (the server restarting, a weak signal) is tried once more after this. */
const RETRY = 5000

type Fetcher = <T>(path: string, options?: { method?: string; body?: unknown }) => Promise<T>

const fromDetail = (d: TubeLookupDetail): LookupState => ({
  status: d.found ? 'found' : 'no_row',
  rows: d.rows,
  places: d.locations,
  count: d.rows.length,
  live: true,
  locConflict: d.locations.some(l => !samePlace(l, d.locations[0]!)),
})
/** A tube of the phone's copy; one with a place but no sample of its own may have got its row since. */
function fromSummary(s: TubeSummary): LookupState {
  const known = [s.cam, s.ins, s.sp, s.sex, s.tissue, s.medium].some(Boolean) || !!s.multi
  return {
    status: known ? 'found' : 'offline_unchecked',
    rows: known ? [{ sheet: '', row: 0, cam_id: s.cam, insectary_id: s.ins, species: s.sp, sex: s.sex, tissue: s.tissue, medium: s.medium }] : [],
    places: s.rack || s.well ? [{ rack: s.rack, well: s.well }] : [],
    count: s.multi ?? (known ? 1 : 0),
    live: false,
    locConflict: !!s.loc_conflict,
  }
}
const blank = (status: LookupState['status']): LookupState => ({ status, rows: [], places: [], count: 0, live: false, locConflict: false })

export function createTubeLookup(fetcher: Fetcher = api) {
  /** By tube ID; what the screens read. */
  const states = shallowReactive(new Map<string, LookupState>())
  let index: Record<string, TubeSummary> | null = null
  let indexAt = 0
  let loading: Promise<void> | null = null
  /** Goes up when the cache is cleared: answers asked for before it are dropped. */
  let generation = 0
  /** The request each tube was last asked in: an older one arriving late says nothing. */
  const askedIn = new Map<string, number>()
  let request = 0
  const waiting = new Set<string>()
  let timer: ReturnType<typeof setTimeout> | undefined
  let later: ReturnType<typeof setTimeout> | undefined
  /** Whether a failed lookup may be tried again by itself: once, until something new is asked. */
  let spare = true

  /** The phone's copy of every tube, asked again when it is some minutes old. */
  function loadIndex(): Promise<void> {
    if (loading) return loading
    if (index && Date.now() - indexAt < INDEX_AGE) return Promise.resolve()
    const mine = generation
    loading = fetcher<{ tubes: Record<string, TubeSummary> }>('scans/tubes')
      .then(out => {
        if (mine !== generation) return
        index = out.tubes
        indexAt = Date.now()
        for (const [id, state] of states) if (!state.live && index[id]) states.set(id, fromSummary(index[id]!))
      })
      .catch(() => {})
      .finally(() => (loading = null))
    return loading
  }

  /** Looks tubes up; those the server already answered for are left as they are, unless `again`. */
  function ask(ids: Iterable<string>, again = false) {
    let any = false
    for (const id of ids) {
      const known = states.get(id)
      if (known?.live && !again) continue
      if (!known) states.set(id, index?.[id] ? fromSummary(index[id]!) : blank('pending'))
      // Asked already (one whose lookup failed is not in askedIn: it is asked again here).
      if (!again && askedIn.has(id)) continue
      askedIn.set(id, 0)
      waiting.add(id)
      any = true
    }
    if (!any) return
    spare = true
    clearTimeout(timer)
    timer = setTimeout(send, WAIT)
  }

  async function send() {
    const mine = generation
    const ids = [...waiting]
    waiting.clear()
    for (let k = 0; k < ids.length; k += MAX_IDS) {
      const batch = ids.slice(k, k + MAX_IDS)
      const turn = ++request
      for (const id of batch) askedIn.set(id, turn)
      const current = (id: string) => mine === generation && askedIn.get(id) === turn
      try {
        const out = await fetcher<{ results: Record<string, TubeLookupDetail> }>('scans/lookup', { method: 'POST', body: { ids: batch } })
        for (const id of batch) if (current(id) && out.results[id]) states.set(id, fromDetail(out.results[id]!))
      } catch {
        const failed = batch.filter(current)
        for (const id of failed) askedIn.delete(id)
        if (failed.length && spare && navigator.onLine !== false) {
          clearTimeout(later)
          later = setTimeout(() => (retry(), (spare = false)), RETRY)
        }
        spare = false
        await loadIndex()
        if (mine !== generation) return
        for (const id of failed) if (!askedIn.has(id) && !states.get(id)?.live) states.set(id, index?.[id] ? fromSummary(index[id]!) : blank('offline_unchecked'))
      }
    }
  }

  /** The connection is back, or may be: what the server has not answered for is asked again. */
  function retry() {
    ask([...states].filter(([, s]) => !s.live).map(([id]) => id), true)
  }
  function clear() {
    generation++
    clearTimeout(timer)
    clearTimeout(later)
    spare = true
    waiting.clear()
    askedIn.clear()
    states.clear()
    index = null
    indexAt = 0
  }
  return { states, loadIndex, ask, retry, clear }
}
export type TubeLookup = ReturnType<typeof createTubeLookup>

/** The app's one lookup, shared by the scans opened. */
export const tubeLookup = createTubeLookup()
/** Signed out: nothing of the workbook stays in this page (the service worker empties its own copy). */
export const clearLookupCache = () => tubeLookup.clear()
