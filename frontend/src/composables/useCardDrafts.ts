import { effectScope, getCurrentScope, onScopeDispose, ref, watch, type EffectScope, type Ref } from 'vue'
import { fieldScope } from '../lib/fieldDraft'
import { persistentRef } from '../lib/persist'

const STORAGE_PREFIX = 'ithomiini:'

/** Reads a JSON-serialized value stored under the app's `ithomiini:` prefix. */
export function readStored<T = unknown>(storage: Storage, key: string): T | undefined {
  try {
    const saved = storage.getItem(STORAGE_PREFIX + key)
    return saved === null ? undefined : (JSON.parse(saved) as T)
  } catch {
    return undefined
  }
}

/** Writes a JSON-serialized value under the app's `ithomiini:` prefix. */
export function writeStored(storage: Storage, key: string, value: unknown): void {
  storage.setItem(STORAGE_PREFIX + key, JSON.stringify(value))
}

/** Removes a key stored under the app's `ithomiini:` prefix. */
export function removeStored(storage: Storage, key: string): void {
  storage.removeItem(STORAGE_PREFIX + key)
}

interface ScopedEntry<T> {
  owner: string
  scope: EffectScope
  value: T
  consumers: number
}

/**
 * Keeps one shared state instance per active `fieldScope()` (user + workbook) inside
 * its own detached `EffectScope`. Watchers survive sibling view unmounts (cards ↔ table),
 * stop cleanly when `fieldScope()` changes or all owning Vue scopes dispose (e.g. logout),
 * and recreate cleanly on re-login under the same account.
 */
export function defineScopedState<T>(factory: () => T): () => T {
  let current: ScopedEntry<T> | null = null

  function disposeEntry(entry: ScopedEntry<T>) {
    entry.scope.stop()
    if (current === entry) current = null
  }

  return () => {
    const owner = fieldScope()
    if (!current || current.owner !== owner) {
      if (current) disposeEntry(current)
      const scope = effectScope(true)
      const value = scope.run(factory) as T
      current = { owner, scope, value, consumers: 0 }
    }
    const entry = current
    if (getCurrentScope()) {
      entry.consumers++
      onScopeDispose(() => {
        entry.consumers--
        if (entry.consumers <= 0 && current === entry) disposeEntry(entry)
      })
    }
    return entry.value
  }
}

export interface ScopedDraftOptions<T> {
  /** Persist in localStorage (survives tab close) instead of sessionStorage. */
  lasting?: boolean
  /** Suffix the key with `fieldScope()` to isolate per-user/workbook drafts. */
  scoped?: boolean
  /** Optional normalizer run once after loading persisted data (e.g. backfill new fields). */
  normalize?: (saved: Partial<T>) => T
}

/** Persistent ref with optional `fieldScope()` isolation and schema-default normalization. */
export function scopedDraftRef<T>(key: string, initial: T, options: ScopedDraftOptions<T> = {}): Ref<T> {
  const fullKey = options.scoped ? key + fieldScope() : key
  const state = persistentRef<T>(fullKey, initial, { lasting: options.lasting })
  if (options.normalize) state.value = options.normalize(state.value as Partial<T>)
  return state
}

export interface CardDraftsOptions<T> {
  /** Existing drafts ref (from a shared tab state composable). */
  items: Ref<T[]>
  /** Optional existing selection ref (otherwise an internal ref is created). */
  selected?: Ref<string[]>
  /** Optional storage key for the mobile options panel open/closed state. */
  panelKey?: string
  /** Extracts the unique key of a draft item (e.g. `c.id`). */
  keyOf: (item: T) => string
  /** Optional key normalizer (e.g. `searchKey` for case-insensitive Insectary IDs). */
  normalizeKey?: (key: string) => string
}

/**
 * Shared draft-list, selection-pruning, panel-open, and undoable-clear
 * helper for insectary card workflows (`DeathsCards`, `TubesCards`).
 */
export function useCardDrafts<T>(options: CardDraftsOptions<T>) {
  const normalize = options.normalizeKey ?? ((k: string) => k)
  const items = options.items
  const selected = options.selected ?? ref<string[]>([])
  const panelOpen = options.panelKey ? persistentRef(options.panelKey, false) : ref(false)
  const cleared = ref<T[] | null>(null) as Ref<T[] | null>

  const keySet = () => new Set(items.value.map(item => normalize(options.keyOf(item))))

  // Keep selected keys in sync whenever drafts are removed or saved.
  watch(items, () => {
    if (!selected.value.length) return
    const valid = keySet()
    const kept = selected.value.filter(k => valid.has(normalize(k)))
    if (kept.length !== selected.value.length) selected.value = kept
  })

  const has = (key: string) => {
    const target = normalize(key)
    return items.value.some(item => normalize(options.keyOf(item)) === target)
  }

  const isSelected = (key: string) => {
    const target = normalize(key)
    return selected.value.some(k => normalize(k) === target)
  }

  function toggleSelect(key: string) {
    const target = normalize(key)
    selected.value = isSelected(key)
      ? selected.value.filter(k => normalize(k) !== target)
      : [...selected.value, key]
  }

  function clearSelection() {
    selected.value = []
  }

  function removeKeys(keys: Iterable<string>): T[] {
    const drop = new Set(Array.from(keys, normalize))
    if (!drop.size) return []
    const removed: T[] = []
    const kept: T[] = []
    for (const item of items.value) {
      if (drop.has(normalize(options.keyOf(item)))) removed.push(item)
      else kept.push(item)
    }
    if (removed.length) items.value = kept
    if (selected.value.length) {
      const nextSelected = selected.value.filter(k => !drop.has(normalize(k)))
      if (nextSelected.length !== selected.value.length) selected.value = nextSelected
    }
    return removed
  }

  /** Drops any draft whose normalized key is absent from `validKeys` and returns the dropped items. */
  function pruneMissing(validKeys: Pick<ReadonlySet<string>, 'has'>): T[] {
    const gone = items.value.filter(item => !validKeys.has(normalize(options.keyOf(item))))
    if (!gone.length) return []
    return removeKeys(gone.map(options.keyOf))
  }

  function clearAll() {
    cleared.value = [...items.value]
    items.value = []
    selected.value = []
  }

  function undoClear(merge?: (previous: T[], current: T[]) => T[]) {
    if (!cleared.value) return
    const previous = cleared.value
    if (merge) {
      items.value = merge(previous, items.value)
    } else {
      const existing = new Set(previous.map(item => normalize(options.keyOf(item))))
      items.value = [...previous, ...items.value.filter(item => !existing.has(normalize(options.keyOf(item))))]
    }
    cleared.value = null
  }

  return {
    items,
    selected,
    panelOpen,
    cleared,
    has,
    isSelected,
    toggleSelect,
    clearSelection,
    removeKeys,
    pruneMissing,
    clearAll,
    undoClear,
  }
}
