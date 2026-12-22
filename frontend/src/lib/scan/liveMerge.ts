// What the camera reads of a rack's bottom (live.ts snapshots) put into the rack section, without changing anything
// the person set. The camera's frame is placed by the tubes both already have, so a scan resumed with a fresh worker,
// or a rack the person turned, keeps its wells whatever orientation the worker assumes.

import { COLS, CORNER_WELLS, FLUIDX_RACK_ID, ROWS, turnedWell } from '../rack/wells.ts'
import type { LiveRackSnapshot, LiveWellState } from './live.ts'
import { cellOf, coordOf, inRack, isByHand, isRelative, keyOf, looksTurned, parseCell, tubesOf, turnCoord } from './rackEdit.ts'
import type { Coord } from './rackEdit.ts'
import type { CodeCorner, RackSection, ScanCell } from './types.ts'

export interface LiveMerge {
  section: RackSection
  changed: boolean
  /** Wells that got their tube now. */
  added: string[]
  /** Wells whose tube the camera sees but cannot read (glare). */
  seen: string[]
  /** Another rack is in view (its code, or 'unknown'): nothing was merged. */
  otherRack: string | null
  /** The code is beside another corner than this rack's (that well): nothing was turned. */
  contradiction: string | null
  /** The rack is in view, but nothing says yet where its wells are. */
  unplaced: boolean
  /** The rack in view is another section's of this scan (which one): nothing was merged (doc.ts applyLive). */
  ownedBy?: number
}
type Fit = { turn: boolean; shift: Coord }
const place = ({ turn, shift }: Fit, at: Coord): Coord => {
  const [c, r] = turn ? turnCoord(at) : at
  return [c + shift[0], r + shift[1]]
}
const unplace = ({ turn, shift }: Fit, [c, r]: Coord): Coord => {
  const at: Coord = [c - shift[0], r - shift[1]]
  return turn ? turnCoord(at) : at
}

/** The snapshot's cells by their place in the camera's frame. */
function frameOf(snap: LiveRackSnapshot): [Coord, LiveWellState][] {
  return Object.entries(snap.cells).map(([label, cell]) => {
    if (!snap.mapping) return [parseCell(label), cell]
    return [snap.mapping === 'm1' ? cellOf(label) : turnCoord(cellOf(label)), cell]
  })
}

/**
 * Where the frame falls on the section by the tubes both have: two or more agreeing, and more than any other way.
 * `placed`: the wells are known on both sides, so it can only be turned; tubes that are a column or a row off were put
 * in the wrong well, and do not move the rack.
 */
function fitBySharedTubes(s: RackSection, frame: [Coord, LiveWellState][], placed: boolean): { fit: Fit | null; shared: number } {
  const relative = isRelative(s)
  const known = new Map(Object.entries(s.cells).flatMap(([key, c]) => (c.id ? [[c.id, coordOf(relative, key)] as const] : [])))
  const votes = new Map<string, { fit: Fit; n: number }>()
  let shared = 0
  for (const [at, cell] of frame) {
    const to = cell.id ? known.get(cell.id) : undefined
    if (!to) continue
    shared++
    for (const turn of [false, true]) {
      const [c, r] = turn ? turnCoord(at) : at
      const shift: Coord = [to[0] - c, to[1] - r]
      if (placed && (shift[0] || shift[1])) continue
      const key = `${turn}:${shift.join()}`
      const vote = votes.get(key) ?? { fit: { turn, shift }, n: 0 }
      vote.n++
      votes.set(key, vote)
    }
  }
  const [first, second] = [...votes.values()].sort((a, b) => b.n - a.n)
  return { fit: first && first.n >= 2 && first.n > (second?.n ?? 0) ? first.fit : null, shared }
}

const sameList = (a: readonly string[] = [], b: readonly string[] = []) => a.length === b.length && a.every((v, k) => v === b[k])
const sameCell = (a: ScanCell | undefined, b: ScanCell) => !!a && a.id === b.id && a.empty === b.empty && a.locked === b.locked && a.by === b.by && sameList(a.rivals, b.rivals) && sameList(a.not, b.not)

/**
 * One well with what the camera reads there now; the same cell when nothing changes. `before`: the other tubes read
 * there that still stand; they stay until the person chooses, also when the camera now reads only one.
 */
function mergeCell(cell: ScanCell | undefined, before: string[], ids: string[], votes: number): ScanCell | undefined {
  const [id, ...others] = ids
  if (!id) return cell
  const { rivals: _before, ...kept } = cell ?? { id: null }
  const withRivals = (base: ScanCell, more: string[]): ScanCell => {
    const rivals = [...new Set([...before, ...more])].filter(r => r !== base.id)
    return { ...base, ...(rivals.length ? { rivals } : {}) }
  }
  let next: ScanCell
  if (cell?.locked || cell?.empty) {
    // The person's word stays; a tube read twice that says otherwise is shown beside it.
    if (id !== cell.id && votes < 2) return cell
    next = withRivals(kept, [id])
  } else if (!cell?.id) next = withRivals({ ...kept, id, by: 'rack' }, others)
  else if (ids.includes(cell.id)) next = withRivals({ ...kept, id, by: 'rack' }, others)
  // Read otherwise in an earlier pass: both stay until the person chooses.
  else next = withRivals(kept, ids)
  return sameCell(cell, next) ? cell : next
}

export function applyLiveRackSnapshot(s: RackSection, snap: LiveRackSnapshot): LiveMerge {
  const still: LiveMerge = { section: s, changed: false, added: [], seen: [], otherRack: null, contradiction: null, unplaced: false }
  if (snap.otherRackDetected) return { ...still, otherRack: snap.otherRackDetected }
  if (s.rackId && snap.rackId && s.rackId !== snap.rackId) return { ...still, otherRack: snap.rackId }

  const frame = frameOf(snap)
  const mapped: Fit | null = snap.mapping ? { turn: snap.mapping === 'm2', shift: [0, 0] } : null
  const has = Object.keys(s.cells).length > 0
  const byHand = isByHand(s)
  const { fit: shared, shared: common } = fitBySharedTubes(s, frame, !!mapped && !isRelative(s))
  let fit = shared
  if (!fit && isRelative(s) && !has) fit = { turn: false, shift: [0, 0] }
  let handAgrees = false
  if (!fit) {
    const read = frame.filter(([, c]) => c.id).length
    if (!common && read >= 8 && tubesOf(s) >= 8) return { ...still, otherRack: snap.rackId ?? 'unknown' }
    // The wells are known on both sides; else nothing says where this frame goes.
    if (isRelative(s) || !mapped) return { ...still, unplaced: read > 0 }
    fit = mapped
    const turned: Fit = { turn: !mapped.turn, shift: [0, 0] }
    // The person turned this rack: its code is where the reader has it, but the other way round.
    const codeAt = snap.codeCorner && keyOf(false, place(mapped, snap.codeCorner))
    if (s.codeSeen && s.codeBeside && codeAt === turnedWell(s.codeBeside)) fit = turned
    if (byHand) {
      // Wells filled by hand prove which way the camera holds the rack only when two or more agree. One can only say
      // which of the two ways is likelier: the person has to confirm it, unless a FluidX code says the same way and
      // every tube they set is read in its well.
      const agrees = (way: Fit) => frame.some(([at, c]) => c.id && s.cells[keyOf(false, place(way, at))]?.id === c.id)
      if (!agrees(mapped) && agrees(turned)) fit = turned
      handAgrees = common > 0 && common === tubesOf(s) && fit === mapped && frame.every(([at, c]) => {
        const key = keyOf(false, place(mapped, at))
        const set = s.cells[key]
        return !c.id || (set ? set.id === c.id : !Object.values(s.cells).some(o => o.id === c.id))
      })
    }
  }

  let section: RackSection = snap.rackId && !s.rackId ? { ...s, rackId: snap.rackId } : s
  // How a snapshot's own placing is kept: one confirmed by the rack's code is not the person's word.
  const placing = snap.placement === 'confirmed' ? ({ orientation: 'confirmed', byCode: true } as const) : { orientation: snap.placement }
  if (byHand && fit !== shared) section = { ...section, ...(handAgrees ? placing : { orientation: 'assumed' as const }) }
  if (isRelative(s)) {
    // The section goes to the frame's wells once those are known; until then both keep one box starting at 0,0.
    let move: (at: Coord) => Coord = at => at
    if (mapped) {
      const from = fit
      move = at => place(mapped, unplace(from, at))
      fit = mapped
    } else {
      const all = [...Object.keys(s.cells).map(parseCell), ...frame.map(([at]) => place(fit!, at))]
      const low: Coord = [Math.min(...all.map(a => a[0])), Math.min(...all.map(a => a[1]))]
      const high: Coord = [Math.max(...all.map(a => a[0])), Math.max(...all.map(a => a[1]))]
      if (all.length && (high[0] - low[0] >= COLS || high[1] - low[1] >= ROWS)) return { ...still, unplaced: true }
      // Only as far as needed: the tubes on screen do not jump about.
      const nudge = (lo: number, hi: number, n: number) => (lo < 0 ? -lo : hi >= n ? n - 1 - hi : 0)
      const by: Coord = all.length ? [nudge(low[0], high[0], COLS), nudge(low[1], high[1], ROWS)] : [0, 0]
      if (by[0] || by[1]) {
        move = ([c, r]) => [c + by[0], r + by[1]]
        fit = { turn: fit.turn, shift: [fit.shift[0] + by[0], fit.shift[1] + by[1]] }
      }
    }
    if (mapped || (fit !== shared && has)) {
      const cells = Object.entries(s.cells).map(([key, cell]) => [move(parseCell(key)), cell] as const)
      section = {
        ...section,
        ...(mapped ? placing : {}),
        cells: Object.fromEntries(cells.filter(([at]) => inRack(at)).map(([at, cell]) => [keyOf(!mapped, at), cell])),
      }
    }
  }

  const relative = isRelative(section)
  let contradiction: string | null = snap.contradiction ? (snap.codeBeside ?? '?') : null
  if (!relative && snap.codeCorner) {
    const at = place(fit, snap.codeCorner)
    const corner = inRack(at) ? keyOf(false, at) : null
    if (corner && (CORNER_WELLS as readonly string[]).includes(corner)) {
      const fluidx = FLUIDX_RACK_ID.test(section.rackId ?? '')
      const expected = section.codeSeen ? corner === section.codeBeside : corner === 'A12' || (fluidx && corner === 'H12')
      if (!expected && section.orientation === 'confirmed') contradiction = corner
      if (!section.codeSeen) section = { ...section, codeSeen: true, codeBeside: corner as CodeCorner }
      // Probable from the first tubes, and now the code says it for certain (the same corner): nothing to ask, unless
      // the person set a well, whose tube may be read elsewhere.
      const sure = fluidx && snap.placement === 'confirmed' && corner === snap.codeBeside && corner === section.codeBeside && corner.endsWith('12')
      if (sure && section.orientation === 'assumed' && !looksTurned(section) && !Object.values(section.cells).some(c => c.locked)) section = { ...section, ...placing }
    }
  }

  const lockedAt = new Map(Object.entries(section.cells).flatMap(([key, c]) => (c.id && c.locked ? [[c.id, key] as const] : [])))
  const cells = { ...section.cells }
  const added: string[] = []
  const seen: string[] = []
  let changed = section !== s
  for (const [from, live] of frame) {
    const at = place(fit, from)
    if (!inRack(at)) continue
    const key = keyOf(relative, at)
    const cell = cells[key]
    // Neither what the person refused here, nor a tube they put in another well.
    const stands = (id: string | null): id is string => !!id && !cell?.not?.includes(id) && (lockedAt.get(id) ?? key) === key
    const ids = [live.id, ...(live.rivals ?? [])].filter(stands)
    if (!ids.length) {
      if (!live.id && live.seen && (!cell || (!cell.id && !cell.empty))) seen.push(key)
      continue
    }
    const next = mergeCell(cell, (cell?.rivals ?? []).filter(stands), ids, live.votes)
    if (!next || next === cell) continue
    if (next.id && !cell?.id) added.push(key)
    cells[key] = next
    changed = true
  }
  let merged: RackSection = changed ? { ...section, cells } : s
  // More tubes read, and in sequence the other way: what the code alone confirmed is asked about after all.
  if (merged.byCode && merged.orientation === 'confirmed' && looksTurned(merged)) {
    const { byCode: _byCode, ...rest } = merged
    merged = { ...rest, orientation: 'assumed' }
    changed = true
  }
  return { section: merged, changed, added, seen, otherRack: null, contradiction, unplaced: false }
}
