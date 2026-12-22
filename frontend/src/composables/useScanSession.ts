import { computed, onBeforeUnmount, onDeactivated, onMounted, ref, shallowRef } from 'vue'
import { applyCommand, applyLive, keyed, newScan, undo as undone } from '../lib/scan/doc'
import type { CommandResult } from '../lib/scan/doc'
import { deleteServerScan, fromServer, listServerScans, loadServerScan, saveServerScan } from '../lib/scan/handoff'
import type { ScanListed, ServerScan } from '../lib/scan/handoff'
import type { LiveRackSnapshot } from '../lib/scan/live'
import type { LiveMerge } from '../lib/scan/liveMerge'
import { fieldScope } from '../lib/fieldDraft'
import { openScanStore } from '../lib/scan/store'
import type { ScanStore } from '../lib/scan/store'
import type { ScanCommand, ScanRecord, ScanSection } from '../lib/scan/types'

const SAVE_WAIT = 300

/**
 * The scan being made and this person's others: every change is a command (lib/scan/doc.ts) and is kept on the device
 * a moment later, so a reload or a closed browser loses nothing. The server gets it only when it is sent on.
 */
export function useScanSession() {
  const scan = shallowRef<ScanRecord | null>(null)
  const drafts = shallowRef<ScanRecord[]>([])
  const onServer = shallowRef<ScanListed[]>([])
  /** false: this browser keeps nothing; the scans go when the page closes. */
  const kept = ref(true)
  const loading = ref(false)
  let store: Promise<ScanStore> | null = null
  const opened = () => (store ??= openScanStore())

  const section = computed<ScanSection | null>(() => scan.value?.doc.sections[scan.value.active] ?? null)
  /**
   * Goes up whenever what is being read goes somewhere else: another section on screen (also one that took the place
   * of a removed one), a step taken back, another scan or the server's copy. What was read before is then dropped.
   */
  const generation = ref(0)

  let timer: ReturnType<typeof setTimeout> | undefined
  /** What is waiting to be kept, and whose: signing out just after a change must not lose or misplace it. */
  let waiting: { record: ScanRecord; scope: string } | null = null
  async function flush() {
    clearTimeout(timer)
    timer = undefined
    const now = waiting
    waiting = null
    if (!now) return
    try {
      const s = await opened()
      await s.save(now.record, now.scope)
      kept.value = s.persistent
    } catch {
      kept.value = false
    }
  }
  function set(next: ScanRecord) {
    if (next === scan.value) return
    scan.value = next
    waiting = { record: next, scope: fieldScope() }
    timer ??= setTimeout(flush, SAVE_WAIT)
  }

  function run(command: ScanCommand): CommandResult | null {
    if (!scan.value) return null
    const before = section.value?.key
    const out = applyCommand(scan.value, command)
    set(out.scan)
    if (section.value?.key !== before) generation.value++
    return out
  }
  function live(snapshot: LiveRackSnapshot): LiveMerge | null {
    if (!scan.value) return null
    const out = applyLive(scan.value, snapshot)
    if (out) set(out.scan)
    return out?.merge ?? null
  }
  /** The last step taken back; true when it was the camera's. */
  function undo(): boolean {
    if (!scan.value) return false
    const byCamera = scan.value.undo.at(-1)?.live !== undefined
    set(undone(scan.value))
    generation.value++
    return byCamera
  }
  /** What is asked for beside the document (its name, who deposits), not a step of «Deshacer». */
  function patch(change: Partial<Pick<ScanRecord, 'name' | 'responsable' | 'ultracongelador'>>) {
    if (!scan.value) return
    const renamed = change.name !== undefined && change.name !== scan.value.name
    set({ ...scan.value, ...change, ...(renamed ? { synced: false, updated: new Date().toISOString() } : {}) })
  }

  async function refresh() {
    loading.value = true
    try {
      const s = await opened()
      kept.value = s.persistent
      drafts.value = await s.list().catch(() => [])
      // Without a connection: this device's only.
      onServer.value = await listServerScans().catch(() => onServer.value)
    } finally {
      loading.value = false
    }
  }
  /** Another scan on screen, or none; `kept`: as it is on this device already. */
  function show(next: ScanRecord | null, kept = true) {
    if (kept || !next) scan.value = next
    else set(next)
    generation.value++
  }
  const start = (first: ScanSection) => show(newScan(first))
  /** A scan opened again: this device's copy, unless the server has a later one and nothing here is unsaved. */
  async function open(id: string) {
    await flush()
    const local = drafts.value.find(d => d.id === id)
    const listed = onServer.value.find(s => s.id === id)
    if (local && !(local.synced && listed && listed.rev > (local.rev ?? 0))) return show(keyed(local))
    try {
      show(fromServer(await loadServerScan(id)), false)
    } catch (e) {
      if (!local) throw e
      show(keyed(local))
    }
  }
  async function close() {
    await flush()
    show(null)
    await refresh()
  }
  /** Deletes a scan here and on the server. */
  async function remove(id: string) {
    if (onServer.value.some(s => s.id === id)) await deleteServerScan(id)
    await (await opened()).remove(id)
    onServer.value = onServer.value.filter(s => s.id !== id)
    drafts.value = drafts.value.filter(d => d.id !== id)
  }

  /** The scan saved on the server and its revision there, or the server's own copy when another device changed it. */
  async function save(over?: number): Promise<{ conflict: ServerScan | null; rev: number | null }> {
    const sent = scan.value
    if (!sent) return { conflict: null, rev: null }
    if (sent.synced && over === undefined) return { conflict: null, rev: sent.rev }
    const out = await saveServerScan(sent, over)
    if (out.conflict) return { conflict: out.conflict, rev: null }
    // Changed while it was being sent: the revision is known, the change still to save.
    if (scan.value?.id === sent.id) set({ ...scan.value, rev: out.saved.rev, synced: scan.value.doc === sent.doc && scan.value.name === sent.name })
    return { conflict: null, rev: out.saved.rev }
  }
  /** The other device's copy instead of this one. */
  const take = (server: ServerScan) => show(fromServer(server), false)

  const hidden = () => void (document.visibilityState === 'hidden' && flush())
  onMounted(() => {
    document.addEventListener('visibilitychange', hidden)
    window.addEventListener('pagehide', flush)
  })
  onDeactivated(flush)
  onBeforeUnmount(() => {
    document.removeEventListener('visibilitychange', hidden)
    window.removeEventListener('pagehide', flush)
    void flush()
  })
  return { scan, section, generation, drafts, onServer, kept, loading, run, live, undo, patch, refresh, start, open, close, remove, save, take, flush }
}
export type ScanSession = ReturnType<typeof useScanSession>
