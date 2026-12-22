// The scan being made: its sections and which is on screen, changed only by commands (applyCommand), each one step of
// «Deshacer». Everything here is pure; useScanSession keeps the result.

import { normalizeId } from '../rack/wells.ts'
import type { LiveRackSnapshot } from './live.ts'
import { addListDivider, appendTube, editListItem, indexOfTube, insertListItemBefore, isTube, listToRacks, moveListItem, newList, removeListItem } from './listEdit.ts'
import { applyLiveRackSnapshot } from './liveMerge.ts'
import type { LiveMerge } from './liveMerge.ts'
import {
  clearWell,
  confirmOrientation,
  editWellId,
  flipOrientation,
  insertAndShiftWell,
  isConflict,
  isRelative,
  markUnseenEmpty,
  markWellEmpty,
  missingWells,
  moveOrSwapWell,
  newRack,
  placeTube,
  removeAndShiftWell,
  setCornerAnchor,
  setFillOrder,
  setNextWell,
  settleWell,
  wellOfTube,
} from './rackEdit.ts'
import { makeKey, makeScanId } from './types.ts'
import type { Edit, EditProblem, ListSection, RackSection, ScanBy, ScanCommand, ScanDoc, ScanRecord, ScanSection } from './types.ts'

export { addListDivider, editListItem, insertListItemBefore, moveListItem, removeListItem } from './listEdit.ts'
export { applyLiveRackSnapshot } from './liveMerge.ts'
export {
  clearWell,
  confirmOrientation,
  editWellId,
  flipOrientation,
  insertAndShiftWell,
  markUnseenEmpty,
  markWellEmpty,
  moveOrSwapWell,
  nextWell,
  removeAndShiftWell,
  setCornerAnchor,
  setFillOrder,
  setNextWell,
  settleWell,
} from './rackEdit.ts'

export const MAX_UNDO = 100
/** The server's limits (server/scans.mjs). */
const [MAX_RACKS, MAX_SECTIONS, MAX_ITEMS] = [20, 40, 2000]

export function newScan(first: ScanSection | null = null, now = new Date()): ScanRecord {
  const at = now.toISOString()
  return { id: makeScanId(), name: '', created: at, updated: at, doc: { sections: first ? [first] : [] }, active: 0, undo: [], rev: null, synced: false }
}

/** One tube into the section on screen: a rack's next well, or the end of a list; one already there is not added again. */
export function scanOneTube(section: ScanSection, tubeId: string, by: ScanBy): Edit<ScanSection> {
  return section.kind === 'rack' ? placeTube(section, tubeId, by) : appendTube(section, tubeId, by)
}

/** The scan with a list's tubes in racks instead of the list. */
export function convertListToRack(doc: ScanDoc, index: number, order: 'columns' | 'rows'): ScanDoc {
  const list = doc.sections[index]
  if (list?.kind !== 'list') return doc
  const racks = listToRacks(list, order)
  return racks.length ? { sections: doc.sections.toSpliced(index, 1, ...racks) } : doc
}

/** Where a tube is in the whole scan, or null. */
export function findTube(doc: ScanDoc, tubeId: string): { section: number; at: string | number } | null {
  const id = normalizeId(tubeId)
  for (const [section, s] of doc.sections.entries()) {
    const at = s.kind === 'rack' ? wellOfTube(s, id) : indexOfTube(s, id)
    if (at !== null && at !== -1) return { section, at }
  }
  return null
}
/** Every tube of the scan, once each. */
export const tubeIds = (doc: ScanDoc): string[] => [
  ...new Set(doc.sections.flatMap(s => (s.kind === 'rack' ? Object.values(s.cells).map(c => c.id) : s.items.map(i => (isTube(i) ? i.id : null)))).filter((id): id is string => !!id)),
]
/** Tubes in two places of the scan (one ID read in two wells, a tube in two racks). */
export function repeatedTubes(doc: ScanDoc): Set<string> {
  const seen = new Set<string>()
  const twice = new Set<string>()
  for (const s of doc.sections)
    for (const id of s.kind === 'rack' ? Object.values(s.cells).map(c => c.id) : s.items.map(i => (isTube(i) ? i.id : null)))
      if (id) (seen.has(id) ? twice : seen).add(id)
  return twice
}

export interface SectionCounts {
  tubes: number
  empty: number
  /** Wells with no tube and not said empty: 96 less the rest while the rack's wells are not known. */
  missing: number
  conflicts: number
}
export function sectionCounts(s: ScanSection): SectionCounts {
  if (s.kind === 'list') return { tubes: s.items.filter(isTube).length, empty: 0, missing: 0, conflicts: 0 }
  const cells = Object.values(s.cells)
  const tubes = cells.filter(c => c.id).length
  const empty = cells.filter(c => c.empty).length
  return { tubes, empty, missing: isRelative(s) ? 96 - tubes - empty : missingWells(s).length, conflicts: cells.filter(isConflict).length }
}
export const scanTubeCount = (doc: ScanDoc) => doc.sections.reduce((n, s) => n + sectionCounts(s).tubes, 0)

export interface CommandResult {
  scan: ScanRecord
  ok: boolean
  problem?: EditProblem | 'limit'
  at?: string | number
  /** The section where a duplicate is, when it is another one. */
  section?: number
}

/** The scan after a change, with the step before it kept; `live`: the camera's burst it belongs to. */
function changed(scan: ScanRecord, sections: ScanSection[], active: number, now: Date, live?: number): ScanRecord {
  const last = scan.undo.at(-1)
  const burst = live !== undefined && last?.live === live
  const undo = burst ? scan.undo : [...scan.undo.slice(1 - MAX_UNDO), { sections: scan.doc.sections, active: scan.active, ...(live === undefined ? {} : { live }) }]
  return { ...scan, doc: { sections }, active, undo, updated: now.toISOString(), synced: false }
}

/** The scan with a key for every section (one kept by an earlier version, or sent by another program, has none). */
export function keyed(scan: ScanRecord): ScanRecord {
  if (scan.doc.sections.every(s => s.key)) return scan
  return { ...scan, doc: { sections: scan.doc.sections.map(s => (s.key ? s : { ...s, key: makeKey() })) } }
}

/**
 * The other section whose rack is the one in view: the same code or, while one of the two is not known, three tubes or
 * more in common (a few tubes moved from a rack to another do not make it the same one).
 */
function rackElsewhere({ doc, active }: ScanRecord, snapshot: LiveRackSnapshot): number | null {
  const code = snapshot.rackId
  const read = new Set(Object.values(snapshot.cells).flatMap(c => c.id ?? []))
  const at = doc.sections.findIndex((s, k) => {
    if (k === active || s.kind !== 'rack') return false
    if (code && s.rackId) return s.rackId === code
    return Object.values(s.cells).filter(c => c.id && read.has(c.id)).length >= 3
  })
  return at < 0 ? null : at
}

/** What the camera read of the rack on screen. */
export function applyLive(scan: ScanRecord, snapshot: LiveRackSnapshot, now = new Date()): { scan: ScanRecord; merge: LiveMerge } | null {
  const section = scan.doc.sections[scan.active]
  if (section?.kind !== 'rack') return null
  // The camera still on the rack before, after «+ Rack»: it is not read into the new one.
  const ownedBy = rackElsewhere(scan, snapshot)
  if (ownedBy !== null) return { scan, merge: { section, changed: false, added: [], seen: [], otherRack: null, contradiction: null, unplaced: false, ownedBy } }
  const merge = applyLiveRackSnapshot(section, snapshot)
  if (!merge.changed) return { scan, merge }
  return { scan: changed(scan, scan.doc.sections.with(scan.active, merge.section), scan.active, now, scan.active), merge }
}

function editRack(s: RackSection, c: ScanCommand): Edit<RackSection> | null {
  const plain = (section: RackSection): Edit<RackSection> => ({ section, ok: section !== s })
  switch (c.type) {
    case 'rackInfo': {
      const next = { ...s, ...c.patch }
      for (const key of ['estanteria', 'fila_de_rack', 'caja'] as const) if (!next[key]) delete next[key]
      return plain(next)
    }
    case 'move': return moveOrSwapWell(s, c.from, c.to)
    case 'insert': return insertAndShiftWell(s, c.well, c.id, c.by)
    case 'removeShift': return removeAndShiftWell(s, c.well)
    case 'empty': return c.wells.length === 1 ? markWellEmpty(s, c.wells[0]!) : plain(markUnseenEmpty(s, c.wells))
    case 'clear': return clearWell(s, c.well)
    case 'edit': return editWellId(s, c.well, c.id)
    case 'settle': return settleWell(s, c.well, c.id)
    case 'next': return setNextWell(s, c.well)
    case 'order': return plain(setFillOrder(s, c.order))
    case 'confirm': return plain(confirmOrientation(s))
    case 'flip': return plain(flipOrientation(s))
    case 'corner': return setCornerAnchor(s, c.well, c.id)
    default: return null
  }
}
function editList(s: ListSection, c: ScanCommand): Edit<ListSection> | null {
  switch (c.type) {
    case 'moveItem': return moveListItem(s, c.from, c.to)
    case 'insertItem': return insertListItemBefore(s, c.index, c.id, c.by)
    case 'divider': return addListDivider(s, c.label)
    case 'editItem': return editListItem(s, c.index, c.id)
    case 'removeItem': return removeListItem(s, c.index)
    default: return null
  }
}

/** A command on the scan. Refused: the same scan and why (`problem`), and where a repeated tube is. */
export function applyCommand(scan: ScanRecord, c: ScanCommand, now = new Date()): CommandResult {
  const { sections } = scan.doc
  const refuse = (problem?: CommandResult['problem'], more: Partial<CommandResult> = {}): CommandResult => ({ scan, ok: false, ...(problem ? { problem } : {}), ...more })
  const accept = (list: ScanSection[], active = scan.active, at?: string | number): CommandResult => ({
    scan: changed(scan, list, Math.min(Math.max(0, active), Math.max(0, list.length - 1)), now),
    ok: true,
    ...(at === undefined ? {} : { at }),
  })
  const racks = sections.filter(s => s.kind === 'rack').length
  switch (c.type) {
    case 'switch':
      return sections[c.section] ? { scan: { ...scan, active: c.section }, ok: true } : refuse('notFound')
    case 'addRack':
    case 'addList': {
      if (sections.length >= MAX_SECTIONS || (c.type === 'addRack' && racks >= MAX_RACKS)) return refuse('limit')
      return accept([...sections, c.type === 'addRack' ? newRack(c.order, c.rackId ?? null) : newList(c.name)], sections.length)
    }
    case 'rename': {
      const section = sections[c.section]
      if (!section) return refuse('notFound')
      const { name: _name, ...rest } = section
      const name = c.name.trim().slice(0, 120)
      return accept(sections.with(c.section, { ...rest, ...(name ? { name } : {}) }))
    }
    case 'removeSection':
      return sections[c.section] ? accept(sections.toSpliced(c.section, 1), scan.active > c.section ? scan.active - 1 : scan.active) : refuse('notFound')
    case 'toRack': {
      const doc = convertListToRack(scan.doc, scan.active, c.order)
      if (doc === scan.doc) return refuse('notFound')
      return doc.sections.filter(s => s.kind === 'rack').length > MAX_RACKS ? refuse('limit') : accept(doc.sections)
    }
  }
  const section = sections[scan.active]
  if (!section) return refuse('notFound')
  // A tube is once in the whole scan, not only in its section.
  const typed = c.type === 'tube' || c.type === 'insertItem' || c.type === 'editItem' || c.type === 'edit' || c.type === 'insert' ? c.id : undefined
  const there = typed ? findTube(scan.doc, typed) : null
  if (there && there.section !== scan.active) return refuse('duplicate', { at: there.at, section: there.section })
  if (section.kind === 'list' && (c.type === 'tube' || c.type === 'insertItem') && section.items.length >= MAX_ITEMS) return refuse('limit')
  const out: Edit<ScanSection> | null =
    c.type === 'tube' ? scanOneTube(section, c.id, c.by) : section.kind === 'rack' ? editRack(section, c) : editList(section, c)
  if (!out) return refuse()
  const at = out.at === undefined ? {} : { at: out.at }
  return out.ok ? accept(sections.with(scan.active, out.section), scan.active, out.at) : refuse(out.problem, at)
}

/** The scan as it was before its last step; the same one when there is none. */
export function undo(scan: ScanRecord, now = new Date()): ScanRecord {
  const last = scan.undo.at(-1)
  if (!last) return scan
  return { ...scan, doc: { sections: last.sections }, active: last.active, undo: scan.undo.slice(0, -1), updated: now.toISOString(), synced: false }
}
