import { beforeEach, describe, expect, it, vi } from 'vitest'

const asked: string[] = []
const answers: Record<string, unknown> = {}
vi.mock('../../lib/api', () => ({
  api: async (path: string) => {
    asked.push(path)
    const key = path.split('?')[0]
    if (!(key in answers)) throw new Error('offline')
    return answers[key]
  },
}))
const { loadSpecimens, specimen, updateSpecimens } = await import('../../lib/specimens')
const flush = () => new Promise(r => setTimeout(r, 0))

beforeEach(() => {
  loadSpecimens(false)
  asked.length = 0
  for (const key of Object.keys(answers)) delete answers[key]
  // Ids by their first two characters, as the server sends them.
  answers.specimens = {
    idLength: 2,
    ids: ['c1', 'i1', 'i2'],
    labels: ['CAM1', 'A0A', 'A1A'],
    texts: ['Oleria onega', 'Ithomia salapia', '', 'cam', 'ins'],
    name: [0, 0, 1],
    sex: [2, 2, 2],
    kind: [3, 4, 4],
  }
})

describe('the names of the butterflies', () => {
  it('are read when the first one is asked for, once, and only signed in', async () => {
    expect(specimen('c1-whole')).toBe('')
    expect(asked).toEqual([])
    loadSpecimens(true)
    await flush()
    // Nothing to look up, and sheets without butterflies, ask for nothing.
    specimen(null, null)
    specimen(null, '46284', { sheet: 'SamplingDay_data' })
    expect(asked).toEqual([])
    specimen('c1-whole')
    specimen('i1-whole')
    await flush()
    expect(asked).toEqual(['specimens?view=compact'])
    expect(specimen('c1-whole')).toBe('Oleria onega')
    loadSpecimens(false)
    expect(specimen('c1-whole')).toBe('')
    expect(asked).toHaveLength(1)
  })

  it('after a save, only the entries of its rows are asked for', async () => {
    loadSpecimens(true)
    await updateSpecimens([{ id: 'c1-whole', sheet: 'Collection_data' }])
    expect(asked).toEqual([])
    specimen('c1-whole')
    await flush()
    answers['specimens/changes'] = { ids: ['c1-whole', 'i1-whole'], rows: [['c1-whole', 'CAM9', 'Oleria gunilla', '', 'cam']] }
    await updateSpecimens([{ id: 'c1-whole', sheet: 'Collection_data' }, { id: 's', sheet: 'Insectary_stocks' }])
    expect(asked[1]).toBe('specimens/changes?ids=c1-whole&cams=CAM1&idLength=2')
    expect(specimen('c1-whole')).toBe('Oleria gunilla')
    expect(specimen(null, 'CAM9')).toBe('Oleria gunilla')
    expect(specimen(null, 'CAM1')).toBe('')
    expect(specimen('i1-whole')).toBe('')
    expect(specimen('i2')).toBe('Ithomia salapia')
    // A nameless collection record (not in entries) or a reload hint reloads the compact index.
    await updateSpecimens([{ id: 'c9-nameless', sheet: 'Collection_data' }])
    expect(asked[2]).toBe('specimens?view=compact')
    answers['specimens/changes'] = { reload: true, ids: [], rows: [] }
    await updateSpecimens([{ id: 'i1-whole', sheet: 'Insectary_data' }])
    expect(asked.slice(3, 5)).toEqual(['specimens/changes?ids=i1-whole&idLength=2', 'specimens?view=compact'])
    // Unknown records, or a failed answer: all of them again.
    await updateSpecimens(null)
    expect(asked[5]).toBe('specimens?view=compact')
    delete answers['specimens/changes']
    await updateSpecimens([{ id: 'i1-whole', sheet: 'Insectary_data' }])
    expect(asked.slice(6)).toEqual(['specimens/changes?ids=i1-whole&idLength=2', 'specimens?view=compact'])
    expect(specimen('i1-whole')).toBe('Oleria onega')
  })
})
