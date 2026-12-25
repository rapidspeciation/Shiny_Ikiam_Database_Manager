import { beforeEach, describe, expect, it, vi } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'

// Every request, answered by the test in the order it chooses.
const asked: { path: string; answer: (body: unknown) => void; refuse: (e: Error) => void }[] = []
vi.mock('../../lib/api', () => ({
  api: (path: string) => new Promise((answer, refuse) => asked.push({ path, answer, refuse })),
}))
const { useTables } = await import('../tables')
const { buildOptions, listColumn } = await import('../../lib/options')

const wire = (module: string, revision: string, ids: string[] = []) => ({
  module,
  revision,
  latest: revision,
  columns: [{ key: 'ID', label: 'ID', type: 'text' }],
  headerProblems: [],
  rows: ids.map((id, i) => ({ id, row: i + 2, version: 1, observed: true, v: [id], f: [] })),
})
const flush = () => new Promise(r => setTimeout(r, 0))

beforeEach(() => {
  setActivePinia(createPinia())
  asked.length = 0
})

describe('sheets asked for at the same time', () => {
  it('share one request, and a failed one is asked again', async () => {
    const tables = useTables()
    const both = [tables.load('SamplingDay_data'), tables.load('SamplingDay_data')]
    expect(asked).toHaveLength(1)
    expect(tables.loading.SamplingDay_data).toBe(true)
    asked[0].refuse(new Error('offline'))
    await expect(Promise.allSettled(both)).resolves.toMatchObject([{ status: 'rejected' }, { status: 'rejected' }])
    expect(tables.loading.SamplingDay_data).toBe(false)
    const again = tables.load('SamplingDay_data')
    asked[1].answer(wire('SamplingDay_data', 'r1', ['a']))
    expect((await again).rows).toHaveLength(1)
    await tables.load('SamplingDay_data')
    expect(asked).toHaveLength(2)
  })

  it('a forced one is asked again, and an older answer arriving last does not replace it', async () => {
    const tables = useTables()
    const first = tables.load('Lists')
    const forced = tables.load('Lists', true)
    expect(asked).toHaveLength(2)
    asked[1].answer(wire('Lists', 'new', ['a', 'b']))
    await forced
    expect(tables.loading.Lists).toBe(false)
    asked[0].answer(wire('Lists', 'old', ['a']))
    expect((await first).revision).toBe('new')
    expect(tables.tables.Lists.revision).toBe('new')
  })

  it('an answer asked for by the last person never reaches the next one', async () => {
    const tables = useTables()
    const before = tables.load('Lists')
    tables.$reset()
    const after = tables.load('Lists')
    expect(asked).toHaveLength(2)
    asked[0].answer(wire('Lists', 'theirs', ['a']))
    await before
    expect(tables.tables.Lists).toBeUndefined()
    expect(tables.loading.Lists).toBe(true)
    asked[1].answer(wire('Lists', 'mine', ['b']))
    await after
    expect(tables.tables.Lists.revision).toBe('mine')
  })
})

describe('parts of sheets', () => {
  const choices = { Abbr_name: ['FC - Franz', 'AA - Alex'], Research_purpose: ['Stock'] }
  it('the choices of Lists read as the sheet does, apart from the whole sheets', async () => {
    const tables = useTables()
    const load = tables.loadOptions('Lists')
    expect(asked[0].path).toBe('table?module=Lists&view=options')
    asked[0].answer({ module: 'Lists', revision: 'r1', choices })
    await load
    expect(tables.tables).toEqual({})
    expect(listColumn(tables.choices('Lists'), 'Abbr_name')).toEqual(choices.Abbr_name)
    const table = { module: 'X', revision: '', columns: [{ key: 'Collector', label: '', type: 'text' as const }], rows: [], headerProblems: [] }
    expect(buildOptions(table, tables.choices('Lists')).Collector).toEqual(choices.Abbr_name)
    // The whole sheet, once here, is what is read, and nothing more is asked for.
    const whole = tables.load('Lists')
    asked[1].answer(wire('Lists', 'w'))
    await whole
    expect(tables.choices('Lists')?.revision).toBe('w')
    await tables.loadOptions('Lists')
    expect(asked).toHaveLength(2)
  })

  it('are read again after a save to their sheet, only when their part changed', async () => {
    const tables = useTables()
    const load = tables.loadOptions('Lists')
    asked[0].answer({ module: 'Lists', revision: 'r1', choices })
    await load
    const saved = [{ id: 'x', sheet: 'Lists', row: 9, version: 2, values: {}, formulas: {} }]
    tables.merge(saved)
    expect(asked[1].path).toBe('table/changes?module=Lists&view=options')
    asked[1].answer({ revision: 'r1' })
    await flush()
    expect(asked).toHaveLength(2)
    tables.merge(saved)
    asked[2].answer({ revision: 'r2' })
    await flush()
    asked[3].answer({ module: 'Lists', revision: 'r2', choices: { Abbr_name: ['MJS - Maria'] } })
    await flush()
    expect(listColumn(tables.choices('Lists'), 'Abbr_name')).toEqual(['MJS - Maria'])
    // Another sheet's save asks for nothing.
    tables.merge([{ ...saved[0], sheet: 'Insectary_data' }])
    expect(asked).toHaveLength(4)
  })
})
