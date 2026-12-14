import { getCurrentInstance, onBeforeUnmount, reactive, ref, watch, type ComputedRef } from 'vue'
import { api } from '../lib/api'
import { t } from '../lib/i18n'
import { usedWhere, type UsedHolder } from '../lib/staged'
import { localRun, type Problem } from '../lib/tubes'

export interface SampleRunsOptions {
  /** Local check for IDs skipped by the `localRun` fallback (e.g. sheet + unsaved pending edits). */
  isLocallyUsed: (id: string) => boolean
  /**
   * Optional predicate for filtering cached server sequences (defaults to `isLocallyUsed`).
   * Tubos filters cached server runs by sheet-occupied IDs only, because `assign()` already
   * reserves pending edits via `taken` and requests enough IDs to cover them.
   */
  isCachedUsed?: (id: string) => boolean
  /** Debounce delay in ms before querying `ids?kind=...&check=...` (default 400). */
  debounceMs?: number
}

/**
 * Shared CAM/tube sequence caching (`localRun` fallback + server `ids?kind=...&start=...`)
 * and debounced cross-sheet availability checks (`ids?kind=...&check=...`),
 * used by both `TubesCards.vue` and `EmergedCards.vue`.
 */
export function useSampleRuns(options: SampleRunsOptions) {
  const isCachedUsed = options.isCachedUsed ?? options.isLocallyUsed
  const runs = reactive(new Map<string, string[]>())
  const asked = new Set<string>()
  const serverUsed = reactive(new Map<string, string | null>())
  const cancelTimers = new Set<() => void>()

  let runGen = 0
  const availGen = ref(0)
  let disposed = false

  function run(start: string, count: number): string[] {
    const have = runs.get(start)?.filter(id => !isCachedUsed(id))
    if (have && have.length >= count) return have
    const want = Math.ceil(count / 20) * 20
    const key = `${start}:${want}`
    if (!asked.has(key) && !disposed) {
      asked.add(key)
      const gen = runGen
      const kind = start.startsWith('CAM') ? 'cam' : 'tube'
      api<{ sequence: string[] }>(`ids?kind=${kind}&start=${encodeURIComponent(start)}&count=${want}`)
        .then(r => {
          if (disposed || gen !== runGen) return
          const existing = runs.get(start)
          if (!existing || r.sequence.length >= existing.length) {
            runs.set(start, r.sequence)
          }
        })
        .catch(() => {})
    }
    return localRun(start, count, options.isLocallyUsed)
  }

  function watchAvailability(toCheck: ComputedRef<{ cams: string[]; tubes: string[] }>) {
    let timer: ReturnType<typeof setTimeout> | undefined
    const cancel = () => {
      clearTimeout(timer)
      timer = undefined
    }
    cancelTimers.add(cancel)

    watch([toCheck, availGen], ([{ cams, tubes }, gen]) => {
      cancel()
      if (disposed || (!cams.length && !tubes.length)) return
      timer = setTimeout(async () => {
        timer = undefined
        if (disposed || gen !== availGen.value) return
        const ask = async (kind: 'cam' | 'tube', values: string[]) => {
          if (!values.length) return
          const r = await api<{ used: Record<string, UsedHolder> }>(
            `ids?kind=${kind}&check=${encodeURIComponent(values.join(','))}`,
          )
          if (disposed || gen !== availGen.value) return
          for (const v of values) {
            const h = r.used[v]
            serverUsed.set(v, h ? usedWhere(h) : null)
          }
        }
        try {
          await Promise.all([ask('cam', cams), ask('tube', tubes)])
        } catch {
          /* Save checks again on the server. */
        }
      }, options.debounceMs ?? 400)
    })
  }

  function resetRuns(clearServer = false) {
    runGen++
    runs.clear()
    asked.clear()
    if (clearServer) {
      availGen.value++
      for (const cancel of cancelTimers) cancel()
      serverUsed.clear()
    }
  }

  if (getCurrentInstance()) {
    onBeforeUnmount(() => {
      disposed = true
      runGen++
      availGen.value++
      for (const cancel of cancelTimers) cancel()
      cancelTimers.clear()
    })
  }

  return { runs, serverUsed, run, watchAvailability, resetRuns }
}

/** Formats shared CAM/tube validation problems (`form`, `used`, `repeated`, `missing`). */
export function formatSampleProblem(
  p: Problem,
  id: string,
  options: { labelOf?: (key: string) => string; includeIdInMissing?: boolean } = {},
): string {
  const other = (key: string) => (options.labelOf ? options.labelOf(key) : key)
  switch (p.kind) {
    case 'missing':
      if (options.includeIdInMissing) {
        return p.field === 'cam' ? t('Falta el CAM de {id}', { id }) : t('Falta el tubo de {id}', { id })
      }
      return p.field === 'cam' ? t('Falta el CAM') : t('Falta el tubo')
    case 'repeated':
      return t('{value} está en {a} y en {b}', { value: p.value, a: other(p.with), b: id })
    case 'used':
      return t('{value} ya está usado: {where}', { value: p.value, where: p.where })
    case 'form': {
      const f = p.form
      if (f.problem === 'cam') return t('{value} es un CAM, no un tubo', { value: p.value })
      if (f.problem === 'tube') return t('{value} es un tubo, no un CAM', { value: p.value })
      if (f.problem === 'digits')
        return p.field === 'cam'
          ? t('{value}: un CAM lleva 6 dígitos', { value: p.value })
          : t('{value}: un tubo lleva 2 letras y 8 dígitos', { value: p.value })
      return p.field === 'cam'
        ? t('{value} no parece un CAM (CAM y 6 dígitos)', { value: p.value })
        : t('{value} no parece un tubo (2 letras y 8 dígitos)', { value: p.value })
    }
    default:
      return ''
  }
}
