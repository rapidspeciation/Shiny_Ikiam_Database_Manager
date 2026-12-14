import { afterEach, describe, expect, it, vi } from 'vitest'
import { computed, createApp, defineComponent, nextTick, ref } from 'vue'
import { assign } from '../../lib/tubes'
import { formatSampleProblem, useSampleRuns } from '../useSampleRuns'

const apiMock = vi.hoisted(() => vi.fn())
vi.mock('../../lib/api', () => ({ api: apiMock }))

afterEach(() => {
  apiMock.mockReset()
  vi.useRealTimers()
})

function deferred<T>() {
  let resolve!: (value: T) => void
  let reject!: (reason?: unknown) => void
  const promise = new Promise<T>((res, rej) => {
    resolve = res
    reject = rej
  })
  return { promise, resolve, reject }
}

describe('useSampleRuns', () => {
  it('returns localRun immediately, caches server sequence, and resets cleanly', async () => {
    apiMock.mockResolvedValueOnce({ sequence: ['FS90000010', 'FS90000012', 'FS90000013'] })
    const locallyUsed = new Set(['FS90000011'])
    const runs = useSampleRuns({ isLocallyUsed: id => locallyUsed.has(id) })

    expect(runs.run('FS90000010', 2)).toEqual(['FS90000010', 'FS90000012'])
    expect(apiMock).toHaveBeenCalledTimes(1)
    expect(apiMock).toHaveBeenCalledWith('ids?kind=tube&start=FS90000010&count=20')

    await Promise.resolve()
    await Promise.resolve()

    expect(runs.run('FS90000010', 2)).toEqual(['FS90000010', 'FS90000012', 'FS90000013'])
    expect(apiMock).toHaveBeenCalledTimes(1)

    runs.resetRuns()
    apiMock.mockResolvedValueOnce({ sequence: ['FS90000020', 'FS90000021'] })
    runs.run('FS90000010', 2)
    expect(apiMock).toHaveBeenCalledTimes(2)
  })

  it('keeps cached server sequence in Tubos when pending IDs are reserved separately by assign()', async () => {
    // Boundary case: 17 tubes requested, 1 pending FS90000001, start FS90000000 (used on another sheet).
    // Server returns 20 free IDs FS90000001..FS90000020; filtering cached results by sheet-only (empty)
    // keeps all 20 so assign() uses the server sequence, skips FS90000000 and pending FS90000001, and starts at FS90000002.
    const serverSeq = Array.from({ length: 20 }, (_, i) => `FS${String(90000001 + i).padStart(8, '0')}`)
    apiMock.mockResolvedValueOnce({ sequence: serverSeq })

    const usedHere = new Set<string>()
    const pendingUsed = new Set(['FS90000001'])
    const { run } = useSampleRuns({
      isLocallyUsed: id => usedHere.has(id) || pendingUsed.has(id),
      isCachedUsed: id => usedHere.has(id),
    })

    const needs = Array.from({ length: 17 }, (_, i) => ({ id: `B${i}D`, cam: false, tubes: 1 }))
    // Initial pass triggers server fetch while returning local fallback.
    assign(needs, {}, { camStart: '', tubeStart: 'FS90000000', run, taken: pendingUsed })
    expect(apiMock).toHaveBeenCalledWith('ids?kind=tube&start=FS90000000&count=20')

    await Promise.resolve()
    await Promise.resolve()

    // Once server sequence arrives, FS90000000 (occupied on another sheet) is skipped and FS90000001 (pending) is skipped.
    const assigned = assign(needs, {}, { camStart: '', tubeStart: 'FS90000000', run, taken: pendingUsed })
    const tubes = needs.map(n => assigned[n.id].tubes[0].value)
    expect(tubes[0]).toBe('FS90000002')
    expect(tubes).not.toContain('FS90000000')
    expect(tubes).not.toContain('FS90000001')
    expect(tubes[16]).toBe('FS90000018')
  })

  it('ignores stale sequence and availability responses that resolve after resetRuns()', async () => {
    vi.useFakeTimers()
    const seq1 = deferred<{ sequence: string[] }>()
    const seq2 = deferred<{ sequence: string[] }>()
    const avail1 = deferred<{ used: Record<string, { sheet: string; row: number; label: string }> }>()
    const avail2 = deferred<{ used: Record<string, { sheet: string; row: number; label: string }> }>()

    let seqCall = 0
    let availCall = 0
    apiMock.mockImplementation((url: string) => {
      if (url.includes('&start=')) return ++seqCall === 1 ? seq1.promise : seq2.promise
      return ++availCall === 1 ? avail1.promise : avail2.promise
    })

    const cams = ref<string[]>([])
    let handle!: ReturnType<typeof useSampleRuns>
    const Host = defineComponent({
      setup() {
        handle = useSampleRuns({ isLocallyUsed: () => false, debounceMs: 50 })
        handle.watchAvailability(computed(() => ({ cams: cams.value, tubes: [] })))
        return () => null
      },
    })
    const app = createApp(Host)
    app.mount(document.createElement('div'))
    try {
      // 1. Sequence race: req1 starts before resetRuns(), req2 starts after and finishes first.
      handle.run('FS90000010', 2)
      handle.resetRuns()
      handle.run('FS90000010', 2)

      seq2.resolve({ sequence: ['FS90000020', 'FS90000021'] })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.runs.get('FS90000010')).toEqual(['FS90000020', 'FS90000021'])

      // Stale req1 resolves later: must NOT overwrite req2's newer sequence.
      seq1.resolve({ sequence: ['FS90000010', 'FS90000011'] })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.runs.get('FS90000010')).toEqual(['FS90000020', 'FS90000021'])

      // 2. Availability race: avail1 starts, resetRuns(true), avail2 starts and finishes first (occupied), then stale avail1 resolves (free).
      cams.value = ['CAM123456']
      await nextTick()
      await vi.advanceTimersByTimeAsync(60)
      expect(availCall).toBe(1)

      handle.resetRuns(true)
      cams.value = ['CAM123456', 'CAM123457']
      await nextTick()
      await vi.advanceTimersByTimeAsync(60)
      expect(availCall).toBe(2)

      avail2.resolve({ used: { CAM123456: { sheet: 'Collection_data', row: 5, label: 'CAM123456' } } })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.serverUsed.get('CAM123456')).toContain('Collection_data')

      avail1.resolve({ used: {} })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.serverUsed.get('CAM123456')).toContain('Collection_data')
    } finally {
      app.unmount()
    }
  })

  it('cancels pending availability debounce timer when component unmounts before delay expires', async () => {
    vi.useFakeTimers()
    apiMock.mockResolvedValue({ used: {} })

    const cams = ref<string[]>([])
    const Host = defineComponent({
      setup() {
        const handle = useSampleRuns({ isLocallyUsed: () => false, debounceMs: 50 })
        handle.watchAvailability(computed(() => ({ cams: cams.value, tubes: [] })))
        return () => null
      },
    })
    const app = createApp(Host)
    app.mount(document.createElement('div'))

    cams.value = ['CAM123456']
    await nextTick()
    expect(apiMock).not.toHaveBeenCalled()

    // Unmount before the 50ms debounce fires.
    app.unmount()
    await vi.advanceTimersByTimeAsync(100)
    expect(apiMock).not.toHaveBeenCalled()
  })

  it('reschedules availability check after resetRuns(true) for unchanged IDs during delay or in-flight request', async () => {
    vi.useFakeTimers()
    const inFlight = deferred<{ used: Record<string, { sheet: string; row: number; label: string }> }>()
    const freshAfterInFlight = deferred<{ used: Record<string, { sheet: string; row: number; label: string }> }>()

    let call = 0
    apiMock.mockImplementation(() => {
      call++
      if (call === 1) return inFlight.promise
      return freshAfterInFlight.promise
    })

    const cams = ref<string[]>([])
    let handle!: ReturnType<typeof useSampleRuns>
    const Host = defineComponent({
      setup() {
        handle = useSampleRuns({ isLocallyUsed: () => false, debounceMs: 50 })
        handle.watchAvailability(
          computed(() => ({
            cams: cams.value.filter(id => !handle.serverUsed.has(id)),
            tubes: [],
          })),
        )
        return () => null
      },
    })
    const app = createApp(Host)
    app.mount(document.createElement('div'))
    try {
      // Case A: resetRuns(true) during the debounce delay with unchanged IDs.
      cams.value = ['CAM123456']
      await nextTick()
      handle.resetRuns(true)
      await nextTick()
      await vi.advanceTimersByTimeAsync(60)
      expect(call).toBe(1)

      // Case B: resetRuns(true) while first request is in-flight with unchanged IDs.
      handle.resetRuns(true)
      await nextTick()
      await vi.advanceTimersByTimeAsync(60)
      expect(call).toBe(2)

      // Stale in-flight response resolves (free): ignored.
      inFlight.resolve({ used: {} })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.serverUsed.has('CAM123456')).toBe(false)

      // Fresh post-reset response resolves (occupied): recorded.
      freshAfterInFlight.resolve({ used: { CAM123456: { sheet: 'Collection_data', row: 9, label: 'CAM123456' } } })
      await Promise.resolve()
      await Promise.resolve()
      expect(handle.serverUsed.get('CAM123456')).toContain('Collection_data')
    } finally {
      app.unmount()
    }
  })

  it('retains longer same-generation server sequence when a smaller request resolves later', async () => {
    const seq20 = deferred<{ sequence: string[] }>()
    const seq40 = deferred<{ sequence: string[] }>()
    apiMock.mockImplementation((url: string) => (url.includes('count=20') ? seq20.promise : seq40.promise))

    const { run, runs } = useSampleRuns({ isLocallyUsed: () => false })
    run('FS90000001', 20)
    run('FS90000001', 21)

    const longSeq = Array.from({ length: 40 }, (_, i) => `FS${String(90000001 + i).padStart(8, '0')}`)
    const shortSeq = longSeq.slice(0, 20)

    seq40.resolve({ sequence: longSeq })
    await Promise.resolve()
    await Promise.resolve()
    expect(runs.get('FS90000001')?.length).toBe(40)

    // Smaller earlier request resolves later: must NOT shrink the cached 40-ID sequence.
    seq20.resolve({ sequence: shortSeq })
    await Promise.resolve()
    await Promise.resolve()
    expect(runs.get('FS90000001')?.length).toBe(40)
    expect(run('FS90000001', 21).length).toBe(40)
  })

  it('debounces availability checks and populates serverUsed', async () => {
    vi.useFakeTimers()
    apiMock.mockImplementation(async (url: string) => {
      if (url.startsWith('ids?kind=cam')) return { used: { CAM123456: { sheet: 'Collection_data', row: 5, label: 'CAM123456' } } }
      return { used: {} }
    })

    const cams = ref<string[]>([])
    const tubes = ref<string[]>([])
    let apiHandle!: ReturnType<typeof useSampleRuns>
    const Host = defineComponent({
      setup() {
        apiHandle = useSampleRuns({ isLocallyUsed: () => false, debounceMs: 50 })
        apiHandle.watchAvailability(computed(() => ({ cams: cams.value, tubes: tubes.value })))
        return () => null
      },
    })
    const el = document.createElement('div')
    const app = createApp(Host)
    app.mount(el)
    try {
      cams.value = ['CAM123456']
      tubes.value = ['FS90000001']
      await nextTick()
      expect(apiMock).not.toHaveBeenCalled()

      await vi.advanceTimersByTimeAsync(60)
      expect(apiMock).toHaveBeenCalledTimes(2)
      expect(apiHandle.serverUsed.get('CAM123456')).toContain('Collection_data')
      expect(apiHandle.serverUsed.get('FS90000001')).toBeNull()
    } finally {
      app.unmount()
    }
  })

  it('formats shared sample validation problems consistently', () => {
    expect(formatSampleProblem({ kind: 'missing', field: 'cam' }, 'A1D')).toBe('Falta el CAM')
    expect(formatSampleProblem({ kind: 'missing', field: 'cam' }, 'A1D', { includeIdInMissing: true })).toBe(
      'Falta el CAM de A1D',
    )
    expect(
      formatSampleProblem({ kind: 'repeated', field: 0, value: 'FS90000001', with: 'k1' }, 'B2E', {
        labelOf: key => (key === 'k1' ? 'A1D' : key),
      }),
    ).toBe('FS90000001 está en A1D y en B2E')
    expect(formatSampleProblem({ kind: 'used', field: 'cam', value: 'CAM000001', where: 'Collection_data · 4' }, 'A1D')).toBe(
      'CAM000001 ya está usado: Collection_data · 4',
    )
    expect(
      formatSampleProblem({ kind: 'form', field: 0, value: 'CAM000001', form: { problem: 'cam' } }, 'A1D'),
    ).toBe('CAM000001 es un CAM, no un tubo')
  })
})
