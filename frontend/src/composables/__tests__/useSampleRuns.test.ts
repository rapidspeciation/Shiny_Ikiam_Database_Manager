import { afterEach, describe, expect, it, vi } from 'vitest'
import { computed, defineComponent, nextTick, ref } from 'vue'
import { createApp } from 'vue'
import { formatSampleProblem, useSampleRuns } from '../useSampleRuns'

const apiMock = vi.hoisted(() => vi.fn())
vi.mock('../../lib/api', () => ({ api: apiMock }))

afterEach(() => {
  apiMock.mockReset()
  vi.useRealTimers()
})

describe('useSampleRuns', () => {
  it('returns localRun immediately, caches server sequence, and resets cleanly', async () => {
    apiMock.mockResolvedValueOnce({ sequence: ['FS90000010', 'FS90000012', 'FS90000013'] })
    const locallyUsed = new Set(['FS90000011'])
    const runs = useSampleRuns({ isLocallyUsed: id => locallyUsed.has(id) })

    // First call uses localRun while requesting the server run.
    expect(runs.run('FS90000010', 2)).toEqual(['FS90000010', 'FS90000012'])
    expect(apiMock).toHaveBeenCalledTimes(1)
    expect(apiMock).toHaveBeenCalledWith('ids?kind=tube&start=FS90000010&count=20')

    await Promise.resolve()
    await Promise.resolve()

    // Cached server run serves subsequent requests without re-fetching.
    expect(runs.run('FS90000010', 2)).toEqual(['FS90000010', 'FS90000012', 'FS90000013'])
    expect(apiMock).toHaveBeenCalledTimes(1)

    runs.resetRuns()
    apiMock.mockResolvedValueOnce({ sequence: ['FS90000020', 'FS90000021'] })
    runs.run('FS90000010', 2)
    expect(apiMock).toHaveBeenCalledTimes(2)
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
