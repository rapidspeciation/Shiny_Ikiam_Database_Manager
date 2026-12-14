import { t, tn } from '../../lib/i18n'
import { expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia } from 'pinia'
import { usePending } from '../../stores/pending'
import { useSession } from '../../stores/session'
import { useDeathsState } from '../../composables/useDeathsState'
import DeathsCards from '../deaths/DeathsCards.vue'

vi.mock('../../lib/api', () => ({ api: async () => ({ actions: [] }), setCsrf: () => {} }))

it('adds consecutive IDs locally and saves both deaths together, even with one card open', async () => {
  const host = document.createElement('div')
  document.body.append(host)
  const rows = ['F7H', 'F8H'].map((id, i) => ({
    id, row: i + 2, observed: true, formulas: [], version: 1,
    values: { Insectary_ID: id, SPECIES: 'Mechanitis polymnia proceriformis' },
  }))
  const app = createApp(DeathsCards, {
    table: { module: 'Insectary_data', revision: '1', columns: [], headerProblems: [], rows },
    mode: 'cards', ready: true, options: { Death_cause: ['Unknown'] }, collectors: [],
  })
  app.use(createPinia())
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  useSession().user = { id: 'u', username: 'test', displayName: 'Test', role: 'editor' } as never
  const state = useDeathsState()
  state.cause.value = 'Unknown'
  const pending = usePending()
  const batches: string[][] = []
  const save = vi.spyOn(pending, 'save').mockImplementation(async () => {
    batches.push(Object.keys(pending.edits).sort())
    if (batches.length === 1) throw new Error('offline')
    pending.edits = {}
    return { saved: 2, left: 0 }
  })
  app.mount(host)
  try {
    const input = host.querySelector<HTMLInputElement>('[data-search-bar] input')!
    const primary = () => host.querySelector<HTMLButtonElement>('[data-primary]')!
    async function search(id: string) {
      input.focus()
      input.value = id
      input.dispatchEvent(new Event('input'))
      await nextTick()
    }
    await search('F7H')
    expect(host.querySelector('[role=option]')?.textContent).toContain('Mechanitis polymnia proceriformis')
    host.querySelector<HTMLButtonElement>('[role=option]')!.click()
    await nextTick()
    await search('F7H')
    expect(primary().disabled).toBe(true)
    await search('F8')
    expect(primary()).toBeNull()
    await search('F8H')
    expect(primary().textContent).toContain('F8H')
    primary().click()
    await nextTick()
    expect(state.cards.value.map(c => c.id)).toEqual(['F7H', 'F8H'])
    expect(save).not.toHaveBeenCalled()
    expect(Object.keys(pending.edits)).toEqual([])
    state.selected.value = ['F8H']
    await nextTick()
    expect(primary().textContent).toContain('2')
    primary().click()
    await nextTick()
    expect(save).toHaveBeenCalledTimes(1)
    expect(batches[0]).toEqual(['F7H', 'F8H'])
    await vi.waitFor(() => expect(primary().textContent).toContain('Reintentar'))
    expect(state.cards.value.map(c => c.id)).toEqual(['F7H', 'F8H'])
    expect(pending.edits).toEqual({})
    primary().click()
    await vi.waitFor(() => expect(state.cards.value).toEqual([]))
    expect(batches).toEqual([['F7H', 'F8H'], ['F7H', 'F8H']])
  } finally {
    app.unmount()
    host.remove()
  }
})

it('keeps a failed whole-body assignment read-only in recorded deaths', async () => {
  const host = document.createElement('div')
  document.body.append(host)
  const row = { id: 'r2', row: 4, observed: true, formulas: [], version: 1, values: { Insectary_ID: 'F9H' } }
  const app = createApp(DeathsCards, {
    table: { module: 'Insectary_data', revision: '1', columns: [], headerProblems: [], rows: [row] },
    mode: 'cards', ready: true, options: { Death_cause: ['Killed_Preserved'] }, collectors: [],
  })
  app.use(createPinia())
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  useSession().user = { id: 'u', username: 'test', displayName: 'Test', role: 'editor' } as never
  const pending = usePending()
  pending.setAutoSave(false)
  pending.setCell('Insectary_data', row, 'F9H', 'Death_date', 46369)
  pending.setCell('Insectary_data', row, 'F9H', 'Death_cause', 'Killed_Preserved')
  pending.tubeBatch = { rows: [row.id], ids: ['F9H'], labels: [], typed: {}, own: {} }
  app.mount(host)
  try {
    await nextTick()
    const item = host.querySelector('[data-recorded-id="F9H"]')
    expect(item?.querySelector('a[href="/tubos"]')).toBeTruthy()
    expect(item?.querySelector('button')).toBeNull()
  } finally {
    app.unmount()
    host.remove()
    pending.stopTimers()
    localStorage.clear()
  }
})
