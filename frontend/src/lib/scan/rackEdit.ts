// A rack section's edits, each a pure function: wells filled one by one, moved, shifted, said empty, and the rack
// turned. While the orientation is relative the cells are keyed "column,row" as the camera sees them.

import { COLS, CORNER_WELLS, RACK_ID, ROWS, ROW_LETTERS, WELLS, fillOrder, isTubeId, normalizeId, parseWell, rowFillOrder, sequenceSaysTurned, turnedWell, wellOf } from '../rack/wells.ts'
import { makeKey } from './types.ts'
import type { CodeCorner, Edit, FillOrder, RackSection, ScanBy, ScanCell } from './types.ts'

export type Coord = readonly [number, number]
export const newRack = (order: FillOrder = 'columns', rackId: string | null = null): RackSection => ({
  kind: 'rack',
  key: makeKey(),
  rackId,
  order,
  orientation: 'relative',
  codeSeen: false,
  cells: {},
})

const ORDERED: Record<FillOrder, string[]> = {
  columns: [...WELLS].sort((a, b) => fillOrder(a) - fillOrder(b)),
  rows: [...WELLS].sort((a, b) => rowFillOrder(a) - rowFillOrder(b)),
}
/** The 96 wells in the order they are filled. */
export const orderedWells = (order: FillOrder): readonly string[] => ORDERED[order]

export const inRack = ([c, r]: Coord) => c >= 0 && c < COLS && r >= 0 && r < ROWS
export const turnCoord = ([c, r]: Coord): Coord => [COLS - 1 - c, ROWS - 1 - r]
/** A well's place in the camera's view under 'm1' (wellOf the other way round). */
export const cellOf = (well: string): Coord => [COLS - Number(well.slice(1)), ROW_LETTERS.indexOf(well[0]!)]
export const parseCell = (key: string): Coord => key.split(',').map(Number) as unknown as Coord
/** A cell's place whatever its key is, and the key of a place. */
export const coordOf = (relative: boolean, key: string): Coord => (relative ? parseCell(key) : cellOf(key))
export const keyOf = (relative: boolean, [c, r]: Coord): string => (relative ? `${c},${r}` : wellOf('m1', c, r))

export const isRelative = (s: RackSection) => s.orientation === 'relative'
/** The tubes' IDs run in sequence only with the rack turned: it may be the wrong way round. */
export const looksTurned = (s: RackSection) => !isRelative(s) && sequenceSaysTurned(new Map(Object.entries(s.cells).flatMap(([w, c]) => (c.id ? [[w, c.id] as const] : []))))
/** Nothing read nor said about the rack yet. */
export const isPristine = (s: RackSection) => isRelative(s) && !Object.keys(s.cells).length
/**
 * Its wells are known only from the person filling them one by one, looking from above: the camera, which sees the rack
 * from below, has not been matched to them (confirming a camera's rack, or its code, says more).
 */
export const isByHand = (s: RackSection) => s.orientation === 'confirmed' && !s.codeSeen && !Object.values(s.cells).some(c => c.by === 'rack')
/** An untouched rack once the person says something of a well: they look at it from above, so its wells are known. */
const fromAbove = (s: RackSection): RackSection => (isPristine(s) ? { ...s, orientation: 'confirmed' } : s)
/** The same, with the well: the grid of an untouched rack may have named it "column,row", as it is drawn. */
function wellFromAbove(s: RackSection, at: string): [RackSection, string] {
  if (!isPristine(s)) return [s, at]
  const drawn = /^(\d+),(\d)$/.exec(at)
  return [fromAbove(s), drawn ? `${ROW_LETTERS[Number(drawn[2])]}${Number(drawn[1]) + 1}` : at]
}
/** Nothing said about the well yet: a tube can go there. */
export const isOpen = (cell: ScanCell | undefined) => !cell || (!cell.id && !cell.empty && !cell.rivals?.length)
export const isConflict = (cell: ScanCell | undefined) => !!cell?.rivals?.length
export const tubesOf = (s: RackSection) => Object.values(s.cells).filter(c => c.id).length
/** The well holding a tube, or null. */
export const wellOfTube = (s: RackSection, id: string): string | null => Object.keys(s.cells).find(k => s.cells[k]!.id === id) ?? null
/** Wells still without a tube and not said empty, in the filling order (none known while relative). */
export const missingWells = (s: RackSection) => (isRelative(s) ? [] : orderedWells(s.order).filter(w => isOpen(s.cells[w])))

/** The first open well after `from` in the filling order, going round once; null: the rack is full. */
function openAfter(s: RackSection, from: string | null): string | null {
  const wells = orderedWells(s.order)
  const start = from ? wells.indexOf(from) + 1 : 0
  for (let k = 0; k < wells.length; k++) {
    const well = wells[(start + k) % wells.length]!
    if (isOpen(s.cells[well])) return well
  }
  return null
}
/** Where the next tube goes; null while the rack's wells are not known, or when it is full. */
export function nextWell(s: RackSection): string | null {
  if (isRelative(s) && !isPristine(s)) return null
  return s.next && isOpen(s.cells[s.next]) ? s.next : openAfter(s, s.next ?? null)
}

const same = <T>(section: T, problem: Edit<T>['problem'], at?: string | number): Edit<T> => ({ section, ok: false, problem, ...(at === undefined ? {} : { at }) })
const done = <T>(section: T, at?: string | number): Edit<T> => ({ section, ok: true, ...(at === undefined ? {} : { at }) })
/** The section with some wells changed (undefined: nothing there any more). */
function withCells(s: RackSection, changes: Record<string, ScanCell | undefined>, next?: string | null): RackSection {
  const cells = { ...s.cells }
  for (const [key, cell] of Object.entries(changes)) {
    if (cell) cells[key] = cell
    else delete cells[key]
  }
  const { next: before, ...rest } = s
  const cursor = next === undefined ? before : next
  return { ...rest, ...(cursor ? { next: cursor } : {}), cells }
}
/**
 * A cell as it goes to another well: set by the person now, still in conflict when it was (moving it does not say which
 * tube it is). What was refused is about a well, so it stays with it.
 */
const carried = (cell: ScanCell, to: ScanCell | undefined): ScanCell => {
  const { not: _not, ...rest } = cell
  const not = to?.not?.filter(id => id !== cell.id)
  return { ...rest, locked: true, ...(not?.length ? { not } : {}) }
}
/** What is left of a well once its tube or its mark is taken out. */
const vacated = (cell: ScanCell | undefined): ScanCell | undefined => (cell?.not?.length ? { id: null, not: cell.not } : undefined)
const checkId = (value: string) => {
  const id = normalizeId(value)
  return { id, problem: RACK_ID.test(id) ? ('rackCode' as const) : isTubeId(id) ? null : ('invalid' as const) }
}
/** A key of this section, tidied: a well, or "column,row" while relative. */
function keyIn(s: RackSection, value: string): string | null {
  if (!isRelative(s)) return parseWell(value)
  return /^\d+,\d+$/.test(value) && inRack(parseCell(value)) ? value : null
}

/** A tube read on its own goes to the next well; one already in the rack is not added (`at`: where it is). */
export function placeTube(s: RackSection, tubeId: string, by: ScanBy): Edit<RackSection> {
  const { id, problem } = checkId(tubeId)
  if (problem) return same(s, problem)
  const there = wellOfTube(s, id)
  if (there) return same(s, 'duplicate', there)
  if (isRelative(s) && !isPristine(s)) return same(s, 'needsOrientation')
  const well = nextWell(s)
  if (!well) return same(s, 'full')
  const filled = withCells(fromAbove(s), { [well]: { id, by, locked: true } })
  return done(withCells(filled, {}, openAfter(filled, well)), well)
}

export function moveOrSwapWell(s: RackSection, from: string, to: string): Edit<RackSection> {
  const [a, b] = [keyIn(s, from), keyIn(s, to)]
  if (!a || !b || a === b || !s.cells[a]) return same(s, 'notFound')
  const target = s.cells[b]
  return done(withCells(s, { [b]: carried(s.cells[a]!, target), [a]: target && !isOpen(target) ? carried(target, s.cells[a]) : vacated(s.cells[a]) }), b)
}

/**
 * Makes room at a well: what is there and after it, up to the first open well, goes one well further in the filling
 * order. Without an ID the well stays open and is the next one (for a tube that was skipped).
 */
export function insertAndShiftWell(s: RackSection, at: string, tubeId?: string, by: ScanBy = 'typed'): Edit<RackSection> {
  const well = isRelative(s) ? null : keyIn(s, at)
  if (!well) return same(s, isRelative(s) ? 'needsOrientation' : 'notFound')
  let id: string | null = null
  if (tubeId !== undefined) {
    const checked = checkId(tubeId)
    if (checked.problem) return same(s, checked.problem)
    id = checked.id
    const there = wellOfTube(s, id)
    if (there) return same(s, 'duplicate', there)
  }
  const wells = orderedWells(s.order)
  const start = wells.indexOf(well)
  const gap = wells.findIndex((w, k) => k >= start && isOpen(s.cells[w]))
  if (gap < 0) return same(s, 'full')
  const changes: Record<string, ScanCell | undefined> = {}
  for (let k = gap; k > start; k--) changes[wells[k]!] = carried(s.cells[wells[k - 1]!]!, s.cells[wells[k]!])
  changes[well] = id ? carried({ id, by }, s.cells[well]) : vacated(s.cells[well])
  const after = withCells(s, changes)
  return done(withCells(after, {}, id ? openAfter(after, wells[gap]!) : well), well)
}

/** Takes a well's content out; what follows, up to the first open well, comes one well back. */
export function removeAndShiftWell(s: RackSection, at: string): Edit<RackSection> {
  const well = isRelative(s) ? null : keyIn(s, at)
  if (!well) return same(s, isRelative(s) ? 'needsOrientation' : 'notFound')
  if (isOpen(s.cells[well])) return same(s, 'notFound')
  const wells = orderedWells(s.order)
  const start = wells.indexOf(well)
  let last = start
  while (last + 1 < wells.length && !isOpen(s.cells[wells[last + 1]!])) last++
  const changes: Record<string, ScanCell | undefined> = {}
  for (let k = start; k < last; k++) changes[wells[k]!] = carried(s.cells[wells[k + 1]!]!, s.cells[wells[k]!])
  // Its tube, when it is the one taken out, does not come back by itself.
  changes[wells[last]!] = last === start ? clearWell(s, well).section.cells[well] : vacated(s.cells[wells[last]!])
  return done(withCells(s, changes, wells[last]!), well)
}

/** The wells said to hold no tube. Those with a tube are left as they are when several are given. */
export function markUnseenEmpty(s: RackSection, wells: readonly string[]): RackSection {
  const keys = wells.map(w => keyIn(s, w)).filter((k): k is string => !!k && isOpen(s.cells[k]))
  const after = withCells(s, Object.fromEntries(keys.map(k => [k, { id: null, empty: true, locked: true } as ScanCell])))
  return !isRelative(after) && s.next && keys.includes(s.next) ? withCells(after, {}, openAfter(after, s.next)) : after
}
export function markWellEmpty(before: RackSection, at: string): Edit<RackSection> {
  const [s, named] = wellFromAbove(before, at)
  const key = keyIn(s, named)
  if (!key) return same(before, 'notFound')
  const next = nextWell(s)
  const not = refused(s.cells[key])
  const after = withCells(s, { [key]: { id: null, empty: true, locked: true, ...(not.length ? { not } : {}) } })
  return done(next === key ? withCells(after, {}, openAfter(after, key)) : after, key)
}
/** Every ID a well had or was read with: refused once the person says something else. */
const refused = (cell: ScanCell | undefined, keep?: string | null) =>
  [...new Set([cell?.id, ...(cell?.rivals ?? []), ...(cell?.not ?? [])])].filter((id): id is string => !!id && id !== keep)

/** The well open again; the camera does not put the same tube back. */
export function clearWell(s: RackSection, at: string): Edit<RackSection> {
  const key = keyIn(s, at)
  if (!key || !s.cells[key]) return same(s, 'notFound')
  const not = refused(s.cells[key])
  return done(withCells(s, { [key]: not.length ? { id: null, not } : undefined }), key)
}
export function editWellId(before: RackSection, at: string, tubeId: string, by: ScanBy = 'typed'): Edit<RackSection> {
  const [s, named] = wellFromAbove(before, at)
  const key = keyIn(s, named)
  if (!key) return same(before, 'notFound')
  const { id, problem } = checkId(tubeId)
  if (problem) return same(before, problem)
  const there = wellOfTube(s, id)
  if (there && there !== key) return same(s, 'duplicate', there)
  const not = refused(s.cells[key], id)
  const next = nextWell(s)
  const after = withCells(s, { [key]: { id, by, locked: true, ...(not.length ? { not } : {}) } })
  return done(next === key ? withCells(after, {}, openAfter(after, key)) : after, key)
}
/** Which of the tubes read in a well it is (null: none of them, it is empty as said). */
export function settleWell(s: RackSection, at: string, tubeId: string | null): Edit<RackSection> {
  const key = keyIn(s, at)
  if (!key || !s.cells[key]) return same(s, 'notFound')
  if (tubeId === null) return markWellEmpty(s, key)
  return editWellId(s, key, tubeId, s.cells[key]!.id === normalizeId(tubeId) ? s.cells[key]!.by : 'rack')
}

export function setNextWell(s: RackSection, at: string): Edit<RackSection> {
  const well = parseWell(at)
  if (!well || (isRelative(s) && !isPristine(s))) return same(s, 'needsOrientation')
  const next = isOpen(s.cells[well]) ? well : openAfter(s, well)
  return next ? done(withCells(s, {}, next), next) : same(s, 'full')
}
export const setFillOrder = (s: RackSection, order: FillOrder): RackSection => (s.order === order ? s : { ...s, order })

export const confirmOrientation = (s: RackSection): RackSection => (s.orientation === 'assumed' ? { ...s, orientation: 'confirmed' } : s)
/** The rack turned 180° (a photo's only other mirror): every well with what it holds, the next one, and the code's corner. */
export function flipOrientation({ byCode: _byCode, ...s }: RackSection): RackSection {
  const relative = isRelative(s)
  const turn = (key: string) => (relative ? keyOf(true, turnCoord(parseCell(key))) : turnedWell(key))
  return {
    ...s,
    ...(s.codeBeside ? { codeBeside: turnedWell(s.codeBeside) as CodeCorner } : {}),
    ...(s.next ? { next: turnedWell(s.next) } : {}),
    cells: Object.fromEntries(Object.entries(s.cells).map(([key, cell]) => [turn(key), cell])),
  }
}
/**
 * A tube the person says is in a corner well (seen from above) settles a rack whose code was not seen. Refused when
 * the tubes read do not fit in the rack with it there: its corner is another one.
 */
export function setCornerAnchor(s: RackSection, corner: string, tubeId: string): Edit<RackSection> {
  const well = parseWell(corner)
  const at = wellOfTube(s, normalizeId(tubeId))
  if (!well || !at) return same(s, 'notFound')
  if (!(CORNER_WELLS as readonly string[]).includes(well)) return same(s, 'notCorner')
  if (!isRelative(s)) return same(s, 'notFound')
  const target = cellOf(well)
  for (const turned of [false, true]) {
    const place = (key: string) => (turned ? turnCoord(parseCell(key)) : parseCell(key))
    const from = place(at)
    const moved = Object.entries(s.cells).map(([key, cell]) => {
      const [c, r] = place(key)
      return [[c + target[0] - from[0], r + target[1] - from[1]] as Coord, cell] as const
    })
    if (moved.every(([to]) => inRack(to)))
      return done({ ...s, orientation: 'confirmed', cells: Object.fromEntries(moved.map(([to, cell]) => [keyOf(false, to), cell])) }, well)
  }
  return same(s, 'notCorner')
}
