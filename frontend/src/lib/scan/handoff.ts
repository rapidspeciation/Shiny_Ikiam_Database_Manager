// A scan sent on: saved on the server, as an .xlsx, as a deposit in «Cambios propuestos», or to a chat. Nothing here
// writes the workbook.

import type { Router } from 'vue-router'
import { ApiError, api } from '../api'
import { askClaude } from '../askClaude'
import { t } from '../i18n'
import type { Msg } from '../i18n'
import { scanReference } from './export'
import { keyed } from './doc'
import type { ScanDoc, ScanRecord } from './types'

export interface ServerScan {
  id: string
  owner_id: string
  owner_name: string
  name: string
  rev: number
  doc: ScanDoc
  created_at: string
  updated_at: string
}
export interface ScanListed {
  id: string
  name: string
  rev: number
  kind: 'rack' | 'list' | 'mixed'
  counts: { racks: number; lists: number; tubes: number; empty: number }
  updated_at: string
  owner_name: string
}
export interface ScanIssue {
  section: number
  message: string
  messageMsg?: Msg
}

export const listServerScans = async () => (await api<{ scans: ScanListed[] }>('scans')).scans
export const loadServerScan = async (id: string) => (await api<{ scan: ServerScan }>(`scans/${id}`)).scan
export const deleteServerScan = (id: string) => api<{ ok: boolean }>(`scans/${id}`, { method: 'DELETE' })

/** The server's copy as this device keeps scans. */
export const fromServer = (s: ServerScan): ScanRecord => keyed({
  id: s.id,
  // The server names a scan by its ID when nothing else does.
  name: s.name === s.id ? '' : s.name,
  created: s.created_at,
  updated: s.updated_at,
  doc: s.doc,
  active: 0,
  undo: [],
  rev: s.rev,
  synced: true,
})

/** The server's copy in a refusal because another device changed the scan since (`null`: refused for something else). */
export const conflictOf = (e: unknown): ServerScan | null =>
  (e instanceof ApiError && e.code === 'CONFLICT' && (e.details as { server?: ServerScan } | undefined)?.server) || null

export type SaveResult = { saved: ServerScan; conflict?: never } | { conflict: ServerScan; saved?: never }
/** Saves the scan; `conflict`: another device changed it since, nothing was saved (`over`: save over that revision). */
export async function saveServerScan(scan: ScanRecord, over?: number): Promise<SaveResult> {
  const rev = over ?? scan.rev
  try {
    const out = await api<{ scan: ServerScan }>(`scans/${scan.id}`, { method: 'PUT', body: { ...(rev === null ? {} : { rev }), name: scan.name, doc: scan.doc } })
    return { saved: out.scan }
  } catch (e) {
    const server = conflictOf(e)
    if (!server) throw e
    return { conflict: server }
  }
}

/** What a refused export or proposal still needs, in the person's words. */
export function issuesOf(e: unknown): ScanIssue[] {
  const d = e instanceof ApiError ? (e.details as { issues?: ScanIssue[]; problems?: string[] } | undefined) : undefined
  if (d?.issues?.length) return d.issues
  return (d?.problems ?? []).map(message => ({ section: 0, message }))
}

/** The kept file's address on this site (the download needs the person signed in). */
const localFile = (url: string) => {
  const m = /\/api\/(rack-reports\/[a-f0-9]{24}\/[\w.-]+\.xlsx)$/.exec(url)
  return m ? `api/${m[1]}` : url
}
export interface XlsxFields {
  responsable?: string
  ultracongelador?: string
  estanteria?: string
  fila_de_rack?: string
  caja?: string
}
/**
 * The saved scan's .xlsx, downloaded; the file's name and address, to take it again. `expected_rev`, here and in the
 * proposal: the revision on this screen, so that a later one from another device is refused (conflictOf), not sent on.
 */
export async function downloadXlsx(id: string, body: { kind: 'anexo1' | 'list'; expected_rev: number | null; sectionIndex?: number; fields?: XlsxFields }): Promise<{ file: string; url: string }> {
  const out = await api<{ file: string; download: string }>(`scans/${id}/xlsx`, { method: 'POST', body })
  const url = localFile(out.download)
  const a = document.createElement('a')
  a.href = url
  a.download = out.file
  document.body.appendChild(a)
  a.click()
  a.remove()
  return { file: out.file, url }
}

/** The saved scan's confirmed racks as a deposit in «Cambios propuestos»; the same scan again updates its own. */
export const proposeDeposit = (body: { scan: string; expected_rev: number | null; proposalId?: string; responsable?: string; ultracongelador?: string }) =>
  api<{ proposal_id: string; link: string; issues: ScanIssue[] }>('chat/proposals/from-scan', { method: 'POST', body })

/** A new chat about the saved scan, opened in Asistente. Without T3 the request comes back to be pasted. */
export async function sendToChat(scan: ScanRecord, router: Pick<Router, 'push'>): Promise<{ chat: string | null; prompt: string }> {
  const reference = scanReference(scan)
  const out = await askClaude(t('Trabaja con este escaneo de tubos: {reference}. Léelo con scan_get y dime qué falta o no coincide con el libro.', { reference }), reference)
  if (out.chat) await router.push({ path: '/asistente', query: { chat: out.chat } })
  return { chat: out.chat, prompt: out.prompt }
}
