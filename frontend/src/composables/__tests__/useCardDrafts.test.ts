import { beforeEach, describe, expect, it } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { effectScope, nextTick, ref } from 'vue'
import { searchKey } from '../../lib/deaths'
import { useSession } from '../../stores/session'
import {
  defineScopedState,
  readStored,
  removeStored,
  scopedDraftRef,
  useCardDrafts,
  writeStored,
} from '../useCardDrafts'

beforeEach(() => {
  setActivePinia(createPinia())
  sessionStorage.clear()
  localStorage.clear()
})

describe('storage helpers and scoped singletons', () => {
  it('reads, writes, removes prefixed JSON keys and ignores malformed JSON', () => {
    writeStored(localStorage, 'test:draft', { ids: ['A1D'] })
    expect(localStorage.getItem('ithomiini:test:draft')).toBe('{"ids":["A1D"]}')
    expect(readStored<{ ids: string[] }>(localStorage, 'test:draft')).toEqual({ ids: ['A1D'] })

    localStorage.setItem('ithomiini:test:corrupt', '{bad-json')
    expect(readStored(localStorage, 'test:corrupt')).toBeUndefined()

    removeStored(localStorage, 'test:draft')
    expect(readStored(localStorage, 'test:draft')).toBeUndefined()
  })

  it('isolates scopedDraftRef per user/workbook and runs normalize on load', async () => {
    const session = useSession()
    session.user = { id: 'u1', username: 'ana', displayName: 'Ana', role: 'editor' } as never
    session.settings = { sheetUrl: 'https://sheets/1' } as never

    writeStored(localStorage, 'demo:batch:u1:https://sheets/1', { medium: 'Ethanol' })
    const batch = scopedDraftRef<{ medium: string; purpose: string }>(
      'demo:batch',
      { medium: 'Flash frozen', purpose: 'Cross' },
      {
        lasting: true,
        scoped: true,
        normalize: saved => ({ medium: 'Flash frozen', purpose: 'Cross', ...saved }),
      },
    )
    expect(batch.value).toEqual({ medium: 'Ethanol', purpose: 'Cross' })

    batch.value = { medium: 'DMSO', purpose: 'Cross' }
    await nextTick()
    expect(readStored(localStorage, 'demo:batch:u1:https://sheets/1')).toEqual({ medium: 'DMSO', purpose: 'Cross' })

    // Switching user sees an isolated default draft instead of u1's draft.
    session.user = { id: 'u2', username: 'luis', displayName: 'Luis', role: 'editor' } as never
    const other = scopedDraftRef<{ medium: string; purpose: string }>(
      'demo:batch',
      { medium: 'Flash frozen', purpose: 'Cross' },
      { lasting: true, scoped: true },
    )
    expect(other.value).toEqual({ medium: 'Flash frozen', purpose: 'Cross' })
  })

  it('defineScopedState reuses one instance per scope and resets on account change', () => {
    const session = useSession()
    session.user = { id: 'u1', username: 'ana', displayName: 'Ana', role: 'editor' } as never
    let calls = 0
    const useDemo = defineScopedState(() => ({ token: ++calls }))

    const first = useDemo()
    expect(useDemo()).toBe(first)
    expect(calls).toBe(1)

    session.user = { id: 'u2', username: 'luis', displayName: 'Luis', role: 'editor' } as never
    const second = useDemo()
    expect(second).not.toBe(first)
    expect(second.token).toBe(2)
  })

  it('defineScopedState keeps storage watchers alive across sibling unmounts and recreates cleanly after full remount under the same account', async () => {
    const session = useSession()
    session.user = { id: 'u1', username: 'ana', displayName: 'Ana', role: 'editor' } as never
    session.settings = { sheetUrl: 'https://sheets/1' } as never

    const useDemo = defineScopedState(() => ({
      note: scopedDraftRef('demo:remount', '', { lasting: true, scoped: true }),
    }))

    // First tree mounts with two sibling consumers (e.g. View + Cards).
    const scopeA = effectScope()
    const scopeB = effectScope()
    const stateA = scopeA.run(() => useDemo())!
    const stateB = scopeB.run(() => useDemo())!
    expect(stateA).toBe(stateB)

    // Unmounting one sibling leaves the shared detached scope alive.
    scopeA.stop()
    stateB.note.value = 'first-edit'
    await nextTick()
    expect(readStored(localStorage, 'demo:remount:u1:https://sheets/1')).toBe('first-edit')

    // Unmounting the last consumer (e.g. logout destroying KeepAlive) disposes the detached scope.
    scopeB.stop()

    // Remounting under the exact same user + workbook recreates live watchers and loads stored state.
    const scopeC = effectScope()
    const stateC = scopeC.run(() => useDemo())!
    expect(stateC).not.toBe(stateB)
    expect(stateC.note.value).toBe('first-edit')

    stateC.note.value = 'second-edit'
    await nextTick()
    expect(readStored(localStorage, 'demo:remount:u1:https://sheets/1')).toBe('second-edit')
    scopeC.stop()
  })
})

describe('useCardDrafts', () => {
  it('persists panelOpen, tracks selection case-insensitively, and prunes removed items', async () => {
    const items = ref<{ id: string; note: string }[]>([
      { id: 'A1D', note: 'one' },
      { id: 'B2E', note: 'two' },
    ])
    const drafts = useCardDrafts({
      items,
      panelKey: 'cards:test-panel',
      keyOf: d => d.id,
      normalizeKey: searchKey,
    })

    drafts.panelOpen.value = true
    await nextTick()

    expect(drafts.has('a1d')).toBe(true)
    expect(drafts.has('Z9Z')).toBe(false)
    expect(readStored(sessionStorage, 'cards:test-panel')).toBe(true)

    drafts.toggleSelect('A1D')
    drafts.toggleSelect('B2E')
    expect(drafts.isSelected('a1d')).toBe(true)
    expect(drafts.selected.value).toEqual(['A1D', 'B2E'])

    // Removing a draft via items mutation automatically prunes selection.
    items.value = [{ id: 'B2E', note: 'two' }]
    await nextTick()
    expect(drafts.selected.value).toEqual(['B2E'])

    drafts.toggleSelect('b2e')
    expect(drafts.selected.value).toEqual([])
  })

  it('prunes drafts missing from the loaded sheet and supports undoable clearAll', () => {
    const items = ref([{ id: 'A1D' }, { id: 'B2E' }, { id: 'GONE' }])
    const selected = ref(['A1D', 'GONE'])
    const drafts = useCardDrafts({
      items,
      selected,
      keyOf: d => d.id,
      normalizeKey: searchKey,
    })

    const dropped = drafts.pruneMissing(new Set(['A1D', 'B2E']))
    expect(dropped).toEqual([{ id: 'GONE' }])
    expect(items.value).toEqual([{ id: 'A1D' }, { id: 'B2E' }])
    expect(selected.value).toEqual(['A1D'])

    drafts.clearAll()
    expect(items.value).toEqual([])
    expect(selected.value).toEqual([])
    expect(drafts.cleared.value).toEqual([{ id: 'A1D' }, { id: 'B2E' }])

    // Adding a new draft before undo keeps both previous and newly added without duplicates.
    items.value = [{ id: 'a1d' }, { id: 'C3F' }]
    drafts.undoClear()
    expect(items.value).toEqual([{ id: 'A1D' }, { id: 'B2E' }, { id: 'C3F' }])
    expect(drafts.cleared.value).toBeNull()
  })
})
