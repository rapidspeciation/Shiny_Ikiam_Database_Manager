import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { effectScope, markRaw } from 'vue'
import { createPinia, disposePinia, getActivePinia, setActivePinia } from 'pinia'
import type { Field, TableRow } from '../../lib/types'
import { setStagedSaving } from '../../lib/stagedSwitch'
import { verificationsFor } from '../../lib/verifications'
import { isStaged, usePending } from '../pending'
import { useSession } from '../session'
import { useTables } from '../tables'

// Pending changes on their way to the sheet: checked first, written (POST /api/records/batch), kept in
// the app for everyone (Emergidos and Clutches, POST /api/staged), or kept by the server while Google
// cannot take them (status queued) and settled when it answers.

const columns: Field[] = [
  { key: 'Insectary_ID', label: 'Insectary ID', type: 'text' },
  { key: 'Sex', label: 'Sex', type: 'text' },
  { key: 'CAM_ID', label: 'CAM ID', type: 'text' },
  { key: 'Tube_1_id', label: 'Tube 1 id', type: 'text' },
  { key: 'Death_date', label: 'Death date', type: 'date' },
  { key: 'Death_cause', label: 'Death cause', type: 'text' },
  { key: 'Preserved_Dead_Alive', label: 'Preserved Dead Alive', type: 'text' },
]
const row = (id: string, n: number, values: TableRow['values']): TableRow => ({ id, row: n, version: 1, observed: true, values, formulas: [] })
const rows = [
  row('r1', 13384, { Insectary_ID: 'N2D', Sex: 'female', CAM_ID: 'CAM078274', Tube_1_id: 'FS90415320' }),
  row('r2', 13385, { Insectary_ID: 'N3D', Sex: 'male' }),
  row('r3', 13386, { Insectary_ID: 'N4D' }),
]

/** What the app sent (url and body; GETs have none), and the server's answer per URL prefix. */
let calls: { url: string; body: Record<string, unknown> | null }[] = []
let answers: Record<string, () => unknown> = {}
const sent = () => calls.filter(c => c.body).map(c => c.body as { edits: unknown[]; partial?: boolean; purpose?: string })

beforeEach(async () => {
  setActivePinia(createPinia())
  // Only someone who may edit has an automatic save.
  useSession().user = { username: 'ana', role: 'editor' } as never
  // The store's check and automatic-save timers are the module's, one of each: the last test's would still fire on
  // its own store, and a store's action makes its pinia the active one again, so a usePending() after it (late on a
  // busy machine) got the last test's changes. Scheduling them on the new store replaces them first.
  const fresh = usePending()
  fresh.scheduleCheck()
  fresh.scheduleAutoSave()
  localStorage.clear()
  calls = []
  answers = {}
  vi.stubGlobal(
    'fetch',
    vi.fn(async (url: string, init?: RequestInit) => {
      if (url.startsWith('api/verifications'))
        return new Response(
          JSON.stringify({
            unique: ['Insectary_ID', 'CAM_ID', 'Tube_1_id'],
            lists: { Preserved_Dead_Alive: { strict: true, source: 'x', values: ['Dead', 'Alive', 'NA'] } },
          }),
        )
      calls.push({ url, body: init?.body ? JSON.parse(String(init.body)) : null })
      const answer = Object.entries(answers).find(([prefix]) => url.startsWith(prefix))?.[1]
      const given = answer ? answer() : { records: [], skipped: [], created: [] }
      return given instanceof Response ? given : new Response(JSON.stringify(given))
    }),
  )
  useTables().tables.Insectary_data = markRaw({ module: 'Insectary_data', revision: '1', columns, rows, headerProblems: [] })
  verificationsFor('Insectary_data')
  await new Promise(resolve => setTimeout(resolve, 0))
})
afterEach(() => {
  location.hash = ''
})

describe('saving pending changes', () => {
  it('saves every other change and keeps a repeated CAM and a broken date pending, with the reason', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM078274')
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Death_date', 46292)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_date', 32_902_000)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    const result = await pending.save('')
    expect(sent()).toHaveLength(1)
    expect(sent()[0].partial).toBe(true)
    expect(sent()[0].edits).toEqual([
      { id: 'r2', values: { Death_date: 46292 }, expected: { Death_date: null } },
      { id: 'r3', values: { Death_cause: 'Unknown' }, expected: { Death_cause: null } },
    ])
    expect(result).toEqual({ saved: 2, left: 2 })
    expect(Object.keys(pending.edits.r2.values)).toEqual(['CAM_ID'])
    expect(Object.keys(pending.edits.r3.values)).toEqual(['Death_date'])
    expect(pending.issues['r2:CAM_ID']).toBe('CAM078274 ya está usado en Insectary_data fila 13384 (N2D)')
    expect(pending.issues['r3:Death_date']).toMatch(/Fecha no válida/)
  })

  it('keeps what the server left out red, and automatic saving does not send it again until it is edited', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    answers['api/records/batch'] = () => ({
      records: [],
      created: [],
      skipped: [{ id: 'r2', field: 'CAM_ID', code: 'DUPLICATE_ID', message: 'CAM079001 ya está usado en Collection_data fila 9000' }],
    })
    pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM079001')
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    expect(await pending.save('')).toEqual({ saved: 1, left: 1 })
    expect(pending.errors['r2:CAM_ID']).toMatch(/Collection_data fila 9000/)
    expect(pending.edits.r3).toBeUndefined()
    // Another change: automatic saving sends it, not the refused CAM.
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Sex', 'male')
    delete answers['api/records/batch']
    await pending.save('', { retryRefused: false })
    expect(sent()[1].edits).toEqual([{ id: 'r3', values: { Sex: 'male' }, expected: { Sex: null } }])
    expect(pending.errors['r2:CAM_ID']).toBeDefined()
    // Nothing else to send: no request at all.
    expect(await pending.save('', { retryRefused: false })).toEqual({ saved: 0, left: 1 })
    expect(sent()).toHaveLength(2)
  })

  it('sends the tab most changes were typed in, as the purpose of the save (Historial)', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    location.hash = '#/tubos'
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Sex', 'male')
    location.hash = '#/muertes'
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Death_cause', 'Unknown')
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    location.hash = '#/historial'
    await pending.save('')
    expect(sent()[0].purpose).toBe('muertes')
  })

  it("leaves a walk's new rows for Guardar: automatic saving sends only the other changes", async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.addCreate('Insectary_data', 'captura', { Insectary_ID: 'Z9Z' }, { manual: true })
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    await pending.save('', { retryRefused: false, auto: true })
    expect(sent()[0].edits).toEqual([{ id: 'r3', values: { Death_cause: 'Unknown' }, expected: { Death_cause: null } }])
    expect(JSON.stringify(sent()[0])).not.toContain('Z9Z')
    expect(pending.creates).toHaveLength(1)
    // Guardar sends it.
    await pending.save('')
    expect(JSON.stringify(sent()[1])).toContain('Z9Z')
  })
})

describe('where pending changes go', () => {
  it('a change typed in Emergidos is kept in the app; one typed in another tab is written', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    location.hash = '#/emergidos'
    pending.setCell('Insectary_data', rows[0], 'N2D', 'Sex', 'male')
    location.hash = '#/tablas'
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    answers['api/staged'] = () => ({ status: 'staged', entryId: 'e1', records: [], created: [], skipped: [] })
    const out = await pending.save('')
    const posts = calls.filter(c => c.body)
    expect(posts.map(c => c.url)).toEqual(['api/staged', 'api/records/batch'])
    expect(posts[0].body).toMatchObject({ purpose: 'emergidos', edits: [{ id: 'r1', values: { Sex: 'male' } }] })
    expect(posts[1].body).toMatchObject({ purpose: 'tablas', edits: [{ id: 'r2', values: { Sex: 'female' } }] })
    expect(out).toMatchObject({ saved: 1, staged: 1, stagedEntry: 'e1', left: 0 })
    expect(pending.lastSaved?.where).toBe('sheet')
  })

  it('the staged-saving switch off: Emergidos and Clutches go straight to the sheet, except rows entered in the app', () => {
    try {
      expect(isStaged('emergidos')).toBe(true)
      expect(isStaged('clutches')).toBe(true)
      expect(isStaged('muertes')).toBe(false)
      setStagedSaving(false)
      expect(isStaged('emergidos')).toBe(false)
      expect(isStaged('clutches')).toBe(false)
      // A row entered in the app before the switch was turned off still goes through the app.
      expect(isStaged('emergidos', 'staged:abc')).toBe(true)
    } finally {
      setStagedSaving(true)
    }
  })

  it('a save Google cannot take now stays pending, marked as waiting, is not sent twice, and leaves once written', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    answers['api/records/batch'] = () => ({ status: 'queued', outboxId: 'o1', records: [], created: [], skipped: [] })
    expect(await pending.save('')).toMatchObject({ saved: 0, queued: 1, left: 1 })
    expect(pending.isQueued('r2', 'Sex')).toBe(true)
    expect(pending.queuedCount).toBe(1)
    // Not sent again while it waits.
    expect(await pending.save('')).toEqual({ saved: 0, left: 1 })
    expect(sent()).toHaveLength(1)
    // Still waiting: nothing changes.
    answers['api/outbox/o1'] = () => ({ outbox: { status: 'queued' } })
    await pending.resolveQueued()
    expect(pending.queuedCount).toBe(1)
    // Written.
    answers['api/outbox/o1'] = () => ({ outbox: { status: 'done' }, status: 'verified', records: [], created: [], skipped: [], action: { id: 'a1' } })
    await pending.resolveQueued()
    expect(pending.queuedCount).toBe(0)
    expect(pending.edits.r2).toBeUndefined()
  })

  it('a waiting save asked about in the other version (Stable or Lab: 409) stays waiting', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    answers['api/records/batch'] = () => ({ status: 'queued', outboxId: 'o3' })
    await pending.save('')
    answers['api/outbox/o3'] = () => new Response(JSON.stringify({ error: { code: 'CHANNEL_CHANGED', message: 'x' } }), { status: 409 })
    await pending.resolveQueued()
    expect(pending.queuedCount).toBe(1)
    expect(pending.edits.r2.values.Sex).toBe('female')
  })

  it('a waiting save the sheet refused keeps its cells, red with why', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    answers['api/records/batch'] = () => ({ status: 'queued', outboxId: 'o2' })
    await pending.save('')
    answers['api/outbox/o2'] = () => ({
      outbox: { status: 'conflict' },
      error: { code: 'BATCH_CONFLICT', message: 'x', details: { items: [{ id: 'r2', field: 'Sex', code: 'EXTERNAL_CONFLICT', message: 'Otra persona cambió Sex en la hoja' }] } },
    })
    await pending.resolveQueued()
    expect(pending.queuedCount).toBe(0)
    expect(pending.edits.r2.values.Sex).toBe('female')
    expect(pending.issues['r2:Sex']).toBe('Otra persona cambió Sex en la hoja')
  })
})

describe('the check and automatic-save timers after a sign-out or a disposed store', () => {
  afterEach(() => {
    vi.useRealTimers()
  })
  /** A change typed with automatic saving on: it schedules the check (200 ms) and the save (2.5 s). */
  const typed = (pending: ReturnType<typeof usePending>) => {
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    expect(vi.getTimerCount()).toBe(2)
  }
  const actions = (pending: ReturnType<typeof usePending>) => {
    const names: string[] = []
    pending.$onAction(({ name }) => void names.push(name))
    return names
  }

  it('signing out stops both, the change is not saved, and it stays on this device for that person', async () => {
    vi.useFakeTimers()
    const pending = usePending()
    pending.restore()
    typed(pending)
    const ran = actions(pending)
    // AppHeader's logout: stopTimers() before auth/logout, clear() after it.
    pending.stopTimers()
    expect(vi.getTimerCount()).toBe(0)
    useSession().user = null
    pending.clear()
    await vi.advanceTimersByTimeAsync(120_000)
    expect(ran).not.toContain('check')
    expect(ran).not.toContain('runAutoSave')
    expect(sent()).toEqual([])
    expect(JSON.parse(localStorage.getItem('ithomiini:pending:ana')!).edits.r2.values).toEqual({ Sex: 'female' })
    // Signing in again brings the change back (and the check), and the next edit saves it.
    useSession().user = { username: 'ana' } as never
    pending.restore()
    expect(pending.changeCount).toBe(1)
  })

  it('clear() (sign-out) stops both on its own', async () => {
    vi.useFakeTimers()
    const pending = usePending()
    typed(pending)
    pending.clear()
    expect(vi.getTimerCount()).toBe(0)
    await vi.advanceTimersByTimeAsync(10_000)
    expect(sent()).toEqual([])
  })

  it('an automatic save on its way when the person signs out schedules no retry', async () => {
    vi.useFakeTimers()
    let answer: (r: Response) => void = () => {}
    vi.stubGlobal(
      'fetch',
      vi.fn((url: string) => {
        calls.push({ url, body: {} })
        return new Promise<Response>(resolve => (answer = resolve))
      }),
    )
    const pending = usePending()
    typed(pending)
    await vi.advanceTimersByTimeAsync(2_500)
    expect(calls.map(c => c.url)).toEqual(['api/records/batch'])
    pending.stopTimers()
    answer(new Response(JSON.stringify({ error: { code: 'SERVER_ERROR', message: 'x' } }), { status: 500 }))
    await vi.advanceTimersByTimeAsync(0)
    expect(vi.getTimerCount()).toBe(0)
    expect(pending.autoBlocked).toBe('')
    await vi.advanceTimersByTimeAsync(120_000)
    expect(calls).toHaveLength(1)
  })

  it('the same failed save still retries when nobody signed out', async () => {
    vi.useFakeTimers()
    let answer: (r: Response) => void = () => {}
    vi.stubGlobal(
      'fetch',
      vi.fn((url: string) => {
        calls.push({ url, body: {} })
        return new Promise<Response>(resolve => (answer = resolve))
      }),
    )
    const pending = usePending()
    typed(pending)
    await vi.advanceTimersByTimeAsync(2_500)
    answer(new Response(JSON.stringify({ error: { code: 'SERVER_ERROR', message: 'x' } }), { status: 500 }))
    await vi.advanceTimersByTimeAsync(0)
    expect(vi.getTimerCount()).toBe(1)
    expect(pending.autoBlocked).toBe('No se pudo guardar; se reintentará')
  })

  for (const how of ['store.$dispose()', 'disposePinia()'] as const)
    it(`after ${how}, the old store's timers do not touch the new store`, async () => {
      vi.useFakeTimers()
      const old = usePending()
      const oldPinia = getActivePinia()!
      typed(old)
      const ran = actions(old)
      if (how === 'store.$dispose()') old.$dispose()
      else disposePinia(oldPinia)
      expect(vi.getTimerCount()).toBe(0)
      const pinia = createPinia()
      setActivePinia(pinia)
      useTables().tables.Insectary_data = markRaw({ module: 'Insectary_data', revision: '1', columns, rows, headerProblems: [] })
      const fresh = usePending()
      await vi.advanceTimersByTimeAsync(120_000)
      expect(ran).toEqual([])
      expect(getActivePinia()).toBe(pinia)
      expect(fresh.problems).toEqual({})
      expect(sent()).toEqual([])
    })

  it('$reset() run in another scope does not tie the timers to that scope', () => {
    vi.useFakeTimers()
    const pending = usePending()
    const scope = effectScope()
    scope.run(() => pending.$reset())
    typed(pending)
    scope.stop()
    expect(vi.getTimerCount()).toBe(2)
    pending.clear()
  })
})

describe('a save on its way, or of unclear outcome', () => {
  /** The mocked fetch, with the next records/batch answer held until `release()`, or answered with `status`. */
  function hold({ status = 200 } = {}) {
    const mocked = globalThis.fetch
    let release: () => void = () => {}
    const gate = new Promise<void>(resolve => (release = resolve))
    let reached = false
    vi.stubGlobal('fetch', async (url: string, init?: RequestInit) => {
      if (!url.startsWith('api/records/batch')) return mocked(url, init)
      reached = true
      await gate
      const out = await mocked(url, init)
      vi.stubGlobal('fetch', mocked)
      return status === 200 ? out : new Response(JSON.stringify({ error: { code: 'WRITE_UNCERTAIN', message: 'Google did not answer' } }), { status })
    })
    return { release, reached: () => reached }
  }
  const tick = async (until: () => boolean) => {
    for (let i = 0; i < 50 && !until(); i++) await new Promise(resolve => setTimeout(resolve, 0))
  }

  it('keeps a cell typed again while its save was on its way; the next save expects the value saved', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    const gate = hold()
    const first = pending.save('')
    await tick(gate.reached)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Fungus')
    gate.release()
    await first
    expect(pending.edits.r3?.values).toEqual({ Death_cause: 'Fungus' })
    await pending.save('')
    expect(sent()[1].edits).toEqual([{ id: 'r3', values: { Death_cause: 'Fungus' }, expected: { Death_cause: 'Unknown' } }])
  })

  it('a save of unclear outcome is sent again with the same request ID after a reload (never written twice)', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    const gate = hold({ status: 503 })
    gate.release()
    await expect(pending.save('')).rejects.toMatchObject({ code: 'WRITE_UNCERTAIN' })
    // The page reloaded: a new store reads what this device kept.
    setActivePinia(createPinia())
    useSession().user = { username: 'ana', role: 'editor' } as never
    const again = usePending()
    again.holdAutoSave(true)
    again.restore()
    await again.save('')
    const [a, b] = calls.filter(c => c.url.startsWith('api/records/batch')).map(c => c.body as { requestId: string; edits: unknown })
    expect(b.requestId).toBe(a.requestId)
    expect(b.edits).toEqual(a.edits)
  })
})

describe('field save boundaries', () => {
  it('resumes a restored draft after the drawer and review both close', async () => {
    vi.useFakeTimers()
    useSession().user = { username: 'ana', role: 'editor' } as never
    const pending = usePending()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    pending.stopTimers()
    pending.restore()
    pending.holdAutoSave(true)
    pending.holdAutoSave(true)
    await vi.advanceTimersByTimeAsync(3000)
    pending.holdAutoSave(false)
    await vi.advanceTimersByTimeAsync(3000)
    expect(sent()).toHaveLength(0)
    pending.holdAutoSave(false)
    await vi.advanceTimersByTimeAsync(3000)
    expect(sent()).toHaveLength(1)
    vi.useRealTimers()
  })

  it('keeps paired invalid fields together and saves only selected IDs', async () => {
    const pending = usePending()
    pending.holdAutoSave(true)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM078274')
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Death_date', 46292)
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Death_cause', 'Unknown')
    await pending.save('', { ids: ['r2'], atomic: true })
    expect(sent()).toHaveLength(0)
    expect(pending.savableCount).toBe(2)
    await pending.save('', { ids: ['r3'], atomic: true })
    expect(sent()[0].partial).toBe(false)
    expect(sent()[0].edits).toHaveLength(1)
    expect(pending.changeCount).toBe(2)
  })
})

it('keeps a frozen tube batch out of the shared save after reload and retries all cells together', async () => {
  const pending = usePending()
  pending.holdAutoSave(true)
  location.hash = '#/tubos'
  pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM067899')
  pending.setCell('Insectary_data', rows[1], 'N3D', 'Tube_1_id', 'FS90415325')
  pending.tubeBatch = { rows: ['r2'], ids: ['N3D'], labels: [], typed: {}, own: {} }
  pending.persist(false)
  pending.clear()
  location.hash = '#/tablas'
  pending.restore()
  pending.setCell('Insectary_data', rows[1], 'N3D', 'Tube_1_id', null)
  expect(pending.savableCount).toBe(0)
  expect(pending.edits.r2.values.Tube_1_id).toBe('FS90415325')
  pending.setCell('Insectary_data', rows[2], 'N4D', 'Sex', 'male')
  expect(pending.savableCount).toBe(1)
  await pending.save('')
  expect(sent()[0].edits).toEqual([{ id: 'r3', values: { Sex: 'male' }, expected: { Sex: null } }])
  await pending.save('', { ids: ['r2'], atomic: true })
  expect(sent()).toHaveLength(1)
  // Another editor assigned this tube while this phone was disconnected.
  const other = row('other', 13387, { Insectary_ID: 'N5D', Tube_1_id: 'FS90415325' })
  useTables().tables.Insectary_data.rows = [...rows, other]
  await pending.save('')
  await pending.save('', { tubes: true, atomic: true })
  expect(sent()).toHaveLength(1)
  expect(pending.changeCount).toBe(2)
  useTables().tables.Insectary_data.rows = rows
  await pending.save('', { tubes: true, atomic: true })
  expect(sent()[1].partial).toBe(false)
  expect(sent()[1].edits).toEqual([{ id: 'r2', values: { CAM_ID: 'CAM067899', Tube_1_id: 'FS90415325' }, expected: { CAM_ID: null, Tube_1_id: null } }])
  expect(pending.tubeBatch).toBeNull()
})

describe('automatic saving is always on', () => {
  beforeEach(() => {
    vi.useFakeTimers()
    // What the switch older versions had left on this device when it was turned off.
    localStorage.setItem('ithomiini:pending:ana:auto', '0')
    useSession().user = { username: 'ana', role: 'editor' } as never
  })
  afterEach(() => {
    usePending().stopTimers()
    vi.useRealTimers()
    vi.restoreAllMocks()
  })
  /** Reloads the page: the store is empty and reads what this device kept. */
  const reload = (pending: ReturnType<typeof usePending>) => {
    pending.stopTimers()
    pending.restore()
  }

  it('an old «off» choice is ignored: an edit, and a change kept from before, are saved on their own', async () => {
    const pending = usePending()
    pending.restore()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    await vi.advanceTimersByTimeAsync(3000)
    expect(sent().map(b => b.edits)).toEqual([[{ id: 'r2', values: { Sex: 'female' }, expected: { Sex: 'male' } }]])
    expect(pending.changeCount).toBe(0)

    pending.setCell('Insectary_data', rows[2], 'N4D', 'Sex', 'male')
    reload(pending)
    await vi.advanceTimersByTimeAsync(3000)
    expect(sent()).toHaveLength(2)
    expect(pending.changeCount).toBe(0)
  })

  it('what waits for a person still waits, after a reload too, and Guardar sends it', async () => {
    const pending = usePending()
    pending.restore()
    pending.addCreate('Insectary_data', 'captura', { Insectary_ID: 'Z9Z' }, { manual: true })
    location.hash = '#/monitoreo'
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Death_cause', 'Unknown')
    location.hash = '#/tubos'
    pending.setCell('Insectary_data', rows[2], 'N4D', 'CAM_ID', 'CAM067899')
    await vi.advanceTimersByTimeAsync(120_000)
    reload(pending)
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toEqual([])
    expect(pending.changeCount).toBe(3)
    await pending.save('')
    expect(JSON.stringify(sent())).toMatch(/CAM067899.*Z9Z/)
  })

  it('a tube batch waits for its own save in Tubos', async () => {
    const pending = usePending()
    pending.restore()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Tube_1_id', 'FS90415325')
    pending.tubeBatch = { rows: ['r2'], ids: ['N3D'], labels: [], typed: {}, own: {} }
    pending.persist()
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toEqual([])
    expect(pending.edits.r2.values).toEqual({ Tube_1_id: 'FS90415325' })
  })

  it('a cell the checks refuse is not sent; the others are', async () => {
    const pending = usePending()
    pending.restore()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM078274')
    pending.setCell('Insectary_data', rows[2], 'N4D', 'Sex', 'male')
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent().map(b => b.edits)).toEqual([[{ id: 'r3', values: { Sex: 'male' }, expected: { Sex: null } }]])
    expect(Object.keys(pending.issues)).toEqual(['r2:CAM_ID'])
  })

  it('without a connection nothing is sent and the bar has the reason; the change stays on this device', async () => {
    const pending = usePending()
    pending.restore()
    vi.spyOn(navigator, 'onLine', 'get').mockReturnValue(false)
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toEqual([])
    expect(pending.autoBlocked).toBe('Sin conexión: se guardará al volver la conexión')
    expect(JSON.parse(localStorage.getItem('ithomiini:pending:ana')!).edits.r2.values).toEqual({ Sex: 'female' })
  })

  it('a kept change of someone who may no longer edit is not sent', async () => {
    const pending = usePending()
    pending.restore()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    useSession().user = { username: 'ana', role: 'observer' } as never
    reload(pending)
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toEqual([])
    expect(pending.changeCount).toBe(1)
    // Nor when the bar asks for it (back online), nor after the changes are stored again.
    await pending.runAutoSave()
    pending.persist()
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toEqual([])
    expect(pending.autoBlocked).toBe('')
  })

  const refused = { id: 'r2', field: 'CAM_ID', code: 'DUPLICATE_ID', message: 'CAM079001 ya está usado' }
  const refusals = {
    'left out of a partial save': () => ({ records: [], created: [], skipped: [refused] }),
    'refusing the whole save (409)': () =>
      new Response(JSON.stringify({ error: { code: 'BATCH_CONFLICT', message: 'x', details: { items: [refused] } } }), { status: 409 }),
  }
  for (const [how, answer] of Object.entries(refusals))
    it(`a cell the server refused, ${how}, waits after a reload too, until it is edited or Guardar`, async () => {
      const pending = usePending()
      pending.restore()
      answers['api/records/batch'] = answer
      pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM079001')
      await vi.advanceTimersByTimeAsync(3000)
      expect(sent()).toHaveLength(1)

      reload(pending)
      expect(pending.errors).toEqual({ 'r2:CAM_ID': refused.message })
      await vi.advanceTimersByTimeAsync(120_000)
      expect(sent()).toHaveLength(1)

      // A change beside it, in the same row, is saved; the refused cell is not sent with it.
      delete answers['api/records/batch']
      pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
      reload(pending)
      await vi.advanceTimersByTimeAsync(3000)
      expect(sent()[1].edits).toEqual([{ id: 'r2', values: { Sex: 'female' }, expected: { Sex: 'male' } }])
      expect(Object.keys(pending.edits.r2.values)).toEqual(['CAM_ID'])

      // Guardar tries it again.
      answers['api/records/batch'] = answer
      await pending.save('').catch(() => {})
      expect(sent()).toHaveLength(3)
      expect(pending.errors['r2:CAM_ID']).toBe(refused.message)

      // Edited: no longer refused, on this device either, and saved on its own.
      delete answers['api/records/batch']
      pending.setCell('Insectary_data', rows[1], 'N3D', 'CAM_ID', 'CAM079002')
      reload(pending)
      expect(pending.errors).toEqual({})
      await vi.advanceTimersByTimeAsync(3000)
      expect(sent()[3].edits).toEqual([{ id: 'r2', values: { CAM_ID: 'CAM079002' }, expected: { CAM_ID: null } }])
      expect(pending.changeCount).toBe(0)
    })

  it('a refusal of a whole row, or of a new row, is kept over a reload until that row is edited', async () => {
    const pending = usePending()
    pending.restore()
    answers['api/records/batch'] = () => ({
      skipped: [{ id: 'r2', code: 'RECORD_NOT_FOUND', message: 'fila' }, { clientId: 'n1', code: 'CLAIMED', message: 'nueva' }],
    })
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    pending.addCreate('Insectary_data', 'nueva', { Sex: 'male' }, { clientId: 'n1' })
    await vi.advanceTimersByTimeAsync(3000)
    reload(pending)
    expect(pending.errors).toEqual({ 'r2:*': 'fila', 'n1:*': 'nueva' })
    await vi.advanceTimersByTimeAsync(120_000)
    expect(sent()).toHaveLength(1)
    answers['api/records/batch'] = () => ({ created: [{ clientId: 'n1' }] })
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Death_cause', 'Unknown')
    pending.updateCreate('n1', 'Death_cause', 'Unknown')
    await vi.advanceTimersByTimeAsync(3000)
    expect(sent()).toHaveLength(2)
    expect(pending.changeCount).toBe(0)
  })

  it('a kept refusal of nothing still pending is dropped on loading, as is an unreadable one', () => {
    const pending = usePending()
    pending.setCell('Insectary_data', rows[1], 'N3D', 'Sex', 'female')
    pending.errors = { 'r2:Sex': 'a', 'r2:CAM_ID': 'b', 'r3:*': 'c', 'gone:Sex': 'd', 'null:*': 'e', 'r2:*': 5 as never }
    pending.persist(false)
    reload(pending)
    expect(pending.errors).toEqual({ 'r2:Sex': 'a' })
    // Discarded: nothing is left on this device.
    pending.discard()
    expect(JSON.parse(localStorage.getItem('ithomiini:pending:ana')!)).toMatchObject({ edits: {}, creates: [], errors: {} })
  })
})
