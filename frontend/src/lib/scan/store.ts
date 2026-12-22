/**
 * The scans being made, kept on this device: IndexedDB database `ithomiini-scans`, one record per scan, each under the
 * person and workbook it belongs to (fieldScope: lab phones are shared). As lib/contribIdb.ts: one reopen when iOS
 * closed the connection in the background; without IndexedDB they live in memory and `persistent` says so.
 */
import { fieldScope } from '../fieldDraft'
import type { ScanRecord } from './types'

export { clearLookupCache } from './lookup'

const DB = 'ithomiini-scans'
const STORE = 'scans'

interface Kept {
  key: string
  scope: string
  scan: ScanRecord
}
export interface ScanStore {
  /** false: the scans are lost when the page closes. */
  persistent: boolean
  /** This person's scans of this workbook, last changed first. */
  list(): Promise<ScanRecord[]>
  /** `scope`: whose it was when it changed (a save that waits may outlive the session). */
  save(scan: ScanRecord, scope?: string): Promise<void>
  remove(id: string): Promise<void>
}

const done = <T>(r: IDBRequest<T>) =>
  new Promise<T>((ok, no) => {
    r.onsuccess = () => ok(r.result)
    r.onerror = () => no(r.error)
  })
function open(): Promise<IDBDatabase> {
  const r = indexedDB.open(DB, 1)
  r.onupgradeneeded = () => {
    if (!r.result.objectStoreNames.contains(STORE)) r.result.createObjectStore(STORE, { keyPath: 'key' }).createIndex('scope', 'scope')
  }
  return done(r)
}
/** Resolves once the write is on disk, not only asked for. */
const written = (tx: IDBTransaction) =>
  new Promise<void>((ok, no) => {
    tx.oncomplete = () => ok()
    tx.onerror = tx.onabort = () => no(tx.error)
  })

const newest = (scans: ScanRecord[]) => scans.sort((a, b) => b.updated.localeCompare(a.updated))

// The page's one copy when there is no IndexedDB: the tab closed and opened again still finds its scans.
const memory = new Map<string, Kept>()
export const clearScanMemory = () => void memory.clear()
const memoryStore = (): ScanStore => ({
  persistent: false,
  list: async () => newest([...memory.values()].filter(k => k.scope === fieldScope()).map(k => k.scan)),
  save: async (scan, scope = fieldScope()) => void memory.set(`${scope}|${scan.id}`, { key: scan.id, scope, scan }),
  remove: async id => void memory.delete(`${fieldScope()}|${id}`),
})

export async function openScanStore(): Promise<ScanStore> {
  let db: IDBDatabase
  try {
    if (typeof indexedDB === 'undefined') throw new Error('no IndexedDB')
    db = await open()
  } catch {
    return memoryStore()
  }
  // iOS Safari can close the connection while the page is in the background: one reopen, then the call again.
  const run = async <T>(op: (db: IDBDatabase) => Promise<T>): Promise<T> => {
    try {
      return await op(db)
    } catch {
      db = await open()
      return op(db)
    }
  }
  const write = (change: (s: IDBObjectStore) => void) =>
    run(d => {
      const tx = d.transaction(STORE, 'readwrite')
      change(tx.objectStore(STORE))
      return written(tx)
    })
  return {
    persistent: true,
    list: async () => {
      const kept = await run(d => done(d.transaction(STORE).objectStore(STORE).index('scope').getAll(fieldScope()) as IDBRequest<Kept[]>))
      return newest(kept.map(k => k.scan))
    },
    save: (scan, scope = fieldScope()) => write(s => s.put({ key: `${scope}|${scan.id}`, scope, scan } satisfies Kept)),
    remove: id => {
      const key = `${fieldScope()}|${id}`
      return write(s => s.delete(key))
    },
  }
}
