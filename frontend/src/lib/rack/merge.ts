// Pure multi-frame alignment, merging, and orientation resolution for 8x12 racks.
// Erasable TypeScript only (loaded natively by Node 24 via server/rack-reader.mjs).

import { rotate } from './lattice.ts'
import type { Point2D } from './lattice.ts'
import { COLS, CORNER_WELLS, FLUIDX_RACK_ID, ROWS, fluidxCodeWell, photoName, sequenceFit, strongSequence, wellOf } from './wells.ts'
import type { Mapping } from './wells.ts'

export interface RackMarker {
  text: string
  at: Point2D
  corner: Point2D
}

export interface RackReading {
  tubes: Map<string, string>
  seen: Set<string>
  rack: RackMarker | null
  lattice?: boolean
  codes?: number
  loose?: string[]
  extent?: { lo: Point2D; hi: Point2D }
}

export interface Alignment {
  turn: number
  shift: Point2D
  agree: number
}

export interface FrameAlignment extends Alignment {
  runnerUp: number
  shared: number
  nonCollinear: boolean
}

export interface MergedCell {
  id: string | null
  photos: number
  seen?: boolean
}

export interface MergeConflict {
  tube_id?: string
  also_at?: string
  kept_at?: string
  photo_position?: string
  tube_ids?: string[]
}

export interface CornerTubeInput {
  well: string
  id: string
}

export interface MergeOptions {
  a1Tube?: string | null
  codeAt?: string | null
  cornerTubes?: CornerTubeInput[]
  defaultCodeAt?: string | null
}

export interface OrientationResult {
  mapping: Mapping | null
  basis: string[]
  assumed: boolean
  checked_by_ids: boolean
  sequence_suggests: string | null
  a1_photo_position: string | null
  rack_code_beside: string | null
  tube_sequence: { m1: { pairs: number; fit: number }; m2: { pairs: number; fit: number } }
  problems: string[]
  not_read: Array<{ well: string; id: string }>
  note: string | null
}

export interface MergedRack {
  photos_used: number
  photos_left_out: number[]
  rack_id: string | null
  rack_id_photos: number
  other_rack_codes: string[]
  frame: {
    origin: Point2D
    turn: boolean
    span: Point2D
    rack_code_photo_position: string | null
    code_corner: Point2D | null
  } | null
  cells: Map<string, MergedCell>
  conflicts: MergeConflict[]
  orientation: OrientationResult
  notes: string[]
}

export type PlacementState = 'relative' | 'assumed' | 'confirmed'

export const key = (i: number, j: number): string => `${i},${j}`
export const unkey = (k: string): Point2D => {
  const [i, j] = k.split(',').map(Number)
  return [i, j]
}

export function move(p: { turn: number; shift: readonly [number, number] }, c: readonly [number, number]): Point2D {
  const t = rotate(c, p.turn)
  return [t[0] + p.shift[0], t[1] + p.shift[1]]
}

/** The opposite mirror mapping (180-degree flip of the rack). */
export function flipMapping(mapping: Mapping): Mapping {
  return mapping === 'm1' ? 'm2' : 'm1'
}

/** The two wells the rack code corner can sit beside (e.g. A12 <-> H1 for [0, 0], A1 <-> H12 for [11, 0]). */
export function codeOptions(codeCorner: readonly [number, number] | null): string[] {
  return codeCorner ? [wellOf('m1', codeCorner[0], codeCorner[1]), wellOf('m2', codeCorner[0], codeCorner[1])] : []
}

/** Derive the UI placement state from an OrientationResult. */
export function placementStateOf(orientation: Pick<OrientationResult, 'mapping' | 'assumed'>): PlacementState {
  if (!orientation.mapping) return 'relative'
  return orientation.assumed ? 'assumed' : 'confirmed'
}

function areNonCollinear(pts: readonly Point2D[]): boolean {
  if (pts.length < 3) return false
  const [x0, y0] = pts[0]
  for (let a = 1; a < pts.length; a++) {
    const dx1 = pts[a][0] - x0
    const dy1 = pts[a][1] - y0
    if (dx1 === 0 && dy1 === 0) continue
    for (let b = a + 1; b < pts.length; b++) {
      const dx2 = pts[b][0] - x0
      const dy2 = pts[b][1] - y0
      if (dx1 * dy2 - dy1 * dx2 !== 0) return true
    }
  }
  return false
}

/**
 * Find the quarter-turn + integer shift aligning a single frame's tubes ("i,j" -> id) against
 * a canonical reference (id -> "i,j"), reporting agreement, runner-up count, and non-collinearity.
 */
export function alignFrame(
  tubes: Map<string, string>,
  reference: Map<string, string>,
  { minAgree = 3, requireNonCollinear = false }: { minAgree?: number; requireNonCollinear?: boolean } = {},
): FrameAlignment | null {
  let shared = 0
  const candidates: Array<{ turn: number; shift: Point2D; agree: number; pts: Point2D[] }> = []
  for (const turn of [0, 1, 2, 3]) {
    const votes = new Map<string, Point2D[]>()
    let turnShared = 0
    for (const [k, id] of tubes) {
      const there = reference.get(id)
      if (!there) continue
      turnShared++
      const c = rotate(unkey(k), turn)
      const [ti, tj] = unkey(there)
      const s = key(ti - c[0], tj - c[1])
      const list = votes.get(s)
      if (list) list.push([ti, tj])
      else votes.set(s, [[ti, tj]])
    }
    if (turn === 0) shared = turnShared
    for (const [s, pts] of votes) {
      candidates.push({ turn, shift: unkey(s), agree: pts.length, pts })
    }
  }
  candidates.sort((a, b) => b.agree - a.agree)
  const best = candidates[0]
  if (!best || best.agree < minAgree) return null
  const runnerUp = candidates[1]?.agree ?? 0
  if (best.agree === runnerUp) return null
  const nonCollinear = areNonCollinear(best.pts)
  if (requireNonCollinear && !nonCollinear && best.agree < 5) return null
  return { turn: best.turn, shift: best.shift, agree: best.agree, runnerUp, shared, nonCollinear }
}

/**
 * The photos' lattices put on the first one's: for each photo, the quarter turns and shift that make the
 * most of its tube IDs land where the merged photos have them. A photo sharing fewer than 2 IDs is left out.
 */
export function alignReadings(readings: RackReading[]): Array<Alignment | null> {
  const placed: Array<Alignment | null> = []
  const merged = new Map<string, string>() // id -> "i,j" in the reference frame
  const order = readings.map((r, n) => ({ r, n })).sort((a, b) => b.r.tubes.size - a.r.tubes.size)
  for (const { r, n } of order) {
    if (!r.lattice || !r.tubes.size) {
      placed[n] = null
      continue
    }
    if (!merged.size) {
      placed[n] = { turn: 0, shift: [0, 0], agree: r.tubes.size }
    } else {
      let best: Alignment | null = null
      for (const turn of [0, 1, 2, 3]) {
        const votes = new Map<string, number>()
        for (const [k, id] of r.tubes) {
          const there = merged.get(id)
          if (!there) continue
          const c = rotate(unkey(k), turn)
          const [ti, tj] = unkey(there)
          const s = key(ti - c[0], tj - c[1])
          votes.set(s, (votes.get(s) ?? 0) + 1)
        }
        for (const [s, agree] of votes) if (!best || agree > best.agree) best = { turn, shift: unkey(s), agree }
      }
      placed[n] = best && best.agree >= 2 ? best : null
    }
    const p = placed[n]
    if (!p) continue
    for (const [k, id] of r.tubes) if (!merged.has(id)) merged.set(id, key(...move(p, unkey(k))))
  }
  return placed
}

export interface OrientOptions {
  named?: Array<{ well: string; id: string }>
  codeCorner?: Point2D | null
  codeAt?: string | null
  defaultCodeAt?: string | null
  /** The rack's code: a FluidX one (FK, FH, FE) says by itself which corner it is beside. */
  rackId?: string | null
  placedEdges?: boolean
  notes?: string[]
}

/**
 * Resolve which mirror ('m1' or 'm2') a merged rack frame is from ranked evidence:
 * named corner tubes, confirmed code corner, default code corner, and sequence diagnostic.
 *
 * The default corner of a FluidX rack is the one of its two at column 12 (A12 or H12: no other is made), so it needs
 * nobody's word, unless the tubes' IDs clearly follow a sequence the other way: then the rack is still placed by its
 * code, but `assumed` and with the disagreement in `problems`. It takes a tube read farther than the short side reaches from the
 * code: with all of them nearer, the rack could as well lie a quarter turn away, where A12 looks like H12. Any other rack's default (`defaultCodeAt`) is `assumed`.
 */
export function orient(
  cells: Map<string, MergedCell>,
  { named = [], codeCorner = null, codeAt = null, defaultCodeAt = 'A12', rackId = null, placedEdges = true, notes = [] }: OrientOptions = {},
): OrientationResult {
  const byWell = (mapping: Mapping) =>
    new Map([...cells].filter(([, v]) => v.id).map(([k, v]) => [wellOf(mapping, ...unkey(k)), v.id!]))
  const votesFor = new Map<Mapping, string[]>()
  const say = (mapping: Mapping, basis: string) => votesFor.set(mapping, [...(votesFor.get(mapping) ?? []), basis])
  const problems: string[] = []
  const notRead: Array<{ well: string; id: string }> = []
  for (const t of named) {
    const hit = [...cells].find(([, v]) => v.id === t.id)
    if (!hit) {
      notRead.push(t)
      notes.push(`${t.id} (given as ${t.well}) was not read in these photos: it does not place the rack.`)
      continue
    }
    const f = unkey(hit[0])
    const m = (['m1', 'm2'] as const).find(mm => wellOf(mm, ...f) === t.well)
    if (m) say(m, t.well === 'A1' ? 'a1_tube' : 'corner_tube')
    else problems.push(`${t.id} (given as ${t.well}) is at photo position ${photoName(f)}, not a corner where ${t.well} can be in a photo of the bottom.`)
  }
  if (codeAt && codeCorner) {
    const m = (['m1', 'm2'] as const).find(mm => wellOf(mm, ...codeCorner) === codeAt)
    if (m) say(m, 'rack_code')
    else problems.push(`The rack code is beside photo position ${photoName(codeCorner)}, which cannot be ${codeAt} in a photo of the bottom.`)
  }
  const personSaid = votesFor.size > 0
  const longSideSeen = !!codeCorner && [...cells].some(([k, v]) => v.id && Math.abs(unkey(k)[0] - codeCorner[0]) >= ROWS)
  const fluidxWell = longSideSeen && defaultCodeAt && FLUIDX_RACK_ID.test(rackId ?? '') ? fluidxCodeWell(codeCorner!) : null
  let fluidx: Mapping | null = null
  if (!personSaid && codeCorner && defaultCodeAt) {
    const m = (['m1', 'm2'] as const).find(mm => wellOf(mm, ...codeCorner) === (fluidxWell ?? defaultCodeAt))
    if (m) say(m, 'rack_code_default')
    if (m && fluidxWell) fluidx = m
  }
  const fits = { m1: sequenceFit(byWell('m1')), m2: sequenceFit(byWell('m2')) }
  const strong = (m: Mapping) => strongSequence(fits[m])
  const sequence: Mapping | null = strong('m1') !== strong('m2') ? (strong('m1') ? 'm1' : 'm2') : null
  if (sequence) say(sequence, 'tube_sequence')
  let mapping: Mapping | null = null
  const decided = [...votesFor].filter(([, b]) => b.some(x => x !== 'tube_sequence'))
  if (votesFor.size === 1 && decided.length === 1 && !problems.length && placedEdges) mapping = decided[0][0]
  // Against the IDs, a FluidX code still places the rack for the person to look at, and confirm or turn.
  const disputed = !!fluidx && votesFor.size > 1
  if (disputed && !problems.length && placedEdges) mapping = fluidx
  if (!placedEdges) {
    problems.push(
      'The rack is not filled edge to edge and its code was not read beside a corner: which well is which is not known. Send a photo where the rack code shows, or say which tube is in A1 (a1_tube), or in A12 or H1 (corner_tube).',
    )
  }
  if (votesFor.size > 1) {
    problems.push(
      `The evidence disagrees: ${[...votesFor]
        .map(([m, b]) => `${b.join(' and ')} say A1 is at photo position ${photoName(m === 'm1' ? [COLS - 1, 0] : [0, ROWS - 1])}`)
        .join('; ')}.`,
    )
  }
  const basis = mapping ? (votesFor.get(mapping) ?? []) : []
  return {
    mapping,
    basis,
    // A tube the person named that was not read could not be checked: theirs to confirm still.
    assumed: basis.includes('rack_code_default') && (!fluidx || disputed || named.length > 0),
    checked_by_ids: basis.includes('tube_sequence'),
    sequence_suggests: sequence && sequence !== mapping ? photoName(sequence === 'm1' ? [COLS - 1, 0] : [0, ROWS - 1]) : null,
    a1_photo_position: mapping ? photoName(mapping === 'm1' ? [COLS - 1, 0] : [0, ROWS - 1]) : null,
    rack_code_beside: mapping && codeCorner ? wellOf(mapping, ...codeCorner) : null,
    tube_sequence: { m1: fits.m1, m2: fits.m2 },
    problems,
    not_read: notRead.map(t => ({ well: t.well, id: t.id })),
    note: mapping
      ? null
      : 'A1 is not known for these photos: a photo of the bottom is a mirror, and A1 is either at photo position ' +
        `${photoName([COLS - 1, 0])} or ${photoName([0, ROWS - 1])}. ` +
        (codeCorner ? '' : "The rack's code (the printed square at a corner) was not read beside a corner in any photo: ask for a photo where it shows, or ") +
        (sequence ? `(The tubes' IDs follow a sequence that puts A1 at ${photoName(sequence === 'm1' ? [COLS - 1, 0] : [0, ROWS - 1])}: a hint, not proof.) ` : '') +
        (notRead.length
          ? `${notRead.map(t => `${t.id} (given as ${t.well})`).join(' and ')} was not read in these photos. Ask the person for the ID of the tube in ${['A12', 'H1'].filter(w => !notRead.some(t => t.well === w)).join(' or ') || 'H12'} instead (look at the rack from above, where the wells are printed) and read it again with corner_tube.`
          : 'Ask the person which tube is in A1 (look at the rack from above, where A1 is printed) and read it again with a1_tube; if the A1 tube was not read, the tube in A12 or H1 with corner_tube' +
            (codeCorner ? `, or whether the rack code is beside A12 or H12 (here it would be ${wellOf('m1', ...codeCorner)} or ${wellOf('m2', ...codeCorner)}).` : '.')),
  }
}

export interface OriginResult {
  origin: Point2D
  turn: boolean
  placedEdges: boolean
  codeCorner: Point2D | null
  codeOutsideNote: boolean
}

/** The places a 12x8 rack holding the tubes (`lo` to `hi`) can have with its code at `rackAt`, just outside a corner. */
function codePlacements(lo: Point2D, hi: Point2D, rackAt: Point2D): Array<{ origin: Point2D; corner: Point2D; turn: boolean }> {
  const fits = ([oi, oj]: Point2D) => oi <= lo[0] && oi + COLS - 1 >= hi[0] && oj <= lo[1] && oj + ROWS - 1 >= hi[1]
  const outside = ([oi, oj]: Point2D) =>
    rackAt[0] < oi - 0.5 || rackAt[0] > oi + COLS - 0.5 || rackAt[1] < oj - 0.5 || rackAt[1] > oj + ROWS - 0.5
  const placements: Array<{ origin: Point2D; corner: Point2D; turn: boolean }> = []
  for (const axis of [0, 1] as const) {
    const n: Point2D = [COLS, ROWS]
    for (const toward of [1, -1] as const) {
      const corner: Point2D = [Math.round(rackAt[0]), Math.round(rackAt[1])]
      corner[axis] = Math.round(rackAt[axis] + toward * 0.95)
      const other: 0 | 1 = axis === 0 ? 1 : 0
      const onAxis = toward > 0 ? corner[axis] : corner[axis] - (n[axis] - 1)
      for (const o of [corner[other], corner[other] - (n[other] - 1)]) {
        const cand: Point2D = axis === 0 ? [onAxis, o] : [o, onAxis]
        if (fits(cand) && outside(cand)) placements.push({ origin: cand, corner, turn: axis === 0 && toward < 0 })
      }
    }
  }
  return [...new Map(placements.map(pl => [pl.origin.join(','), pl])).values()]
}

/**
 * Whether a frame has to be turned a quarter for the rack's 12 columns to run across it. Its tubes longer down than
 * across say so, unless the rack's code fits only the other way: a tube 8 or more wells from it is on the long side.
 */
export function needsQuarterTurn(coords: readonly Point2D[], rackAt: Point2D | null): boolean {
  if (!coords.length) return false
  const box = (list: readonly Point2D[]): [Point2D, Point2D] => [
    [Math.min(...list.map(c => c[0])), Math.min(...list.map(c => c[1]))],
    [Math.max(...list.map(c => c[0])), Math.max(...list.map(c => c[1]))],
  ]
  const [lo, hi] = box(coords)
  const taller = hi[1] - lo[1] > hi[0] - lo[0]
  if (!rackAt) return taller
  const asIs = codePlacements(lo, hi, rackAt).length > 0
  const turned = codePlacements(...box([rotate(lo, 1), rotate(hi, 1)]), rotate(rackAt, 1)).length > 0
  return asIs === turned ? taller : turned
}

/**
 * Determine the 12x8 rack origin, 180-degree normalization turn, and code corner from tube extent,
 * optional exterior rack code coordinates, and optional named corner tube anchors.
 */
export function resolveOrigin(
  lo: Point2D,
  hi: Point2D,
  rackAt: Point2D | null,
  namedAnchors: ReadonlyArray<{ well: string; at: Point2D }>,
): OriginResult {
  const span: Point2D = [hi[0] - lo[0] + 1, hi[1] - lo[1] + 1]
  let origin: Point2D | null = span[0] === COLS && span[1] === ROWS ? lo : null
  let turn = false
  let codeCorner: Point2D | null = null
  let codeOutsideNote = false
  const fits = ([oi, oj]: Point2D) => oi <= lo[0] && oi + COLS - 1 >= hi[0] && oj <= lo[1] && oj + ROWS - 1 >= hi[1]

  if (rackAt) {
    const distinct = codePlacements(lo, hi, rackAt)
    if (distinct.length === 1) {
      codeCorner = distinct[0].corner
      turn = distinct[0].turn
      if (!origin) origin = distinct[0].origin
    } else {
      codeOutsideNote = true
    }
  }

  for (const t of namedAnchors) {
    if (origin) break
    const [i, j] = t.at
    const options: Point2D[] =
      t.well === 'A1' || t.well === 'H12'
        ? [
            [i - (COLS - 1), j],
            [i, j - (ROWS - 1)],
          ]
        : [
            [i, j],
            [i - (COLS - 1), j - (ROWS - 1)],
          ]
    const valid = options.filter(fits)
    if (valid.length === 1) origin = valid[0]
  }

  return { origin: origin ?? lo, turn, placedEdges: !!origin, codeCorner, codeOutsideNote }
}

/**
 * The photos read (readOne's), merged into one rack. Returns merged positions, orientation with what decided it,
 * conflicts, and the rack's code.
 */
export function mergeReadings(
  readings: RackReading[],
  { a1Tube = null, codeAt = null, cornerTubes = [], defaultCodeAt = 'A12' }: MergeOptions = {},
): MergedRack {
  const cornerSet = new Set<string>(CORNER_WELLS)
  const named = [...(a1Tube ? [{ well: 'A1', id: a1Tube }] : []), ...cornerTubes]
    .map(t => ({ well: String(t?.well ?? '').toUpperCase(), id: String(t?.id ?? '').trim().toUpperCase() }))
    .filter(t => cornerSet.has(t.well) && t.id)
    .filter((t, k, all) => all.findIndex(o => o.well === t.well && o.id === t.id) === k)
  const placed = alignReadings(readings)
  const votes = new Map<string, Map<string, number>>() // "i,j" -> Map(id -> photos)
  const seen = new Set<string>()
  const rackReads = new Map<string, { photos: number; at: Point2D; corner: Point2D | null }>()
  readings.forEach((r, n) => {
    const p = placed[n]
    if (!p) return
    for (const [k, id] of r.tubes) {
      const at = key(...move(p, unkey(k)))
      let m = votes.get(at)
      if (!m) {
        m = new Map()
        votes.set(at, m)
      }
      m.set(id, (m.get(id) ?? 0) + 1)
    }
    for (const k of r.seen) seen.add(key(...move(p, unkey(k))))
    if (r.rack) {
      const at = move(p, r.rack.at)
      const corner = move(p, r.rack.corner)
      let e = rackReads.get(r.rack.text)
      if (!e) {
        e = { photos: 0, at, corner }
        rackReads.set(r.rack.text, e)
      }
      e.photos++
    }
  })
  // The rack's long side across: else a quarter turn (a reference photo of part of the rack).
  const mostRead = [...rackReads.values()].sort((a, b) => b.photos - a.photos)[0]
  if (needsQuarterTurn([...votes.keys(), ...seen].map(unkey), mostRead?.at ?? null)) {
    const turned = new Map([...votes].map(([k, v]) => [key(...rotate(unkey(k), 1)), v]))
    votes.clear()
    for (const [k, v] of turned) votes.set(k, v)
    const seenTurned = [...seen].map(k => key(...rotate(unkey(k), 1)))
    seen.clear()
    for (const k of seenTurned) seen.add(k)
    for (const e of rackReads.values()) {
      e.at = rotate(e.at, 1)
      if (e.corner) e.corner = rotate(e.corner, 1)
    }
  }
  // An ID read at two places: kept where most photos put it.
  const where = new Map<string, { at: string; n: number }>()
  for (const [at, m] of votes) for (const [id, n] of m) if (!where.has(id) || where.get(id)!.n < n) where.set(id, { at, n })
  const conflicts: MergeConflict[] = []
  for (const [at, m] of votes) {
    for (const [id] of m) {
      if (where.get(id)!.at !== at) {
        conflicts.push({ tube_id: id, also_at: at, kept_at: where.get(id)!.at })
        m.delete(id)
      }
    }
  }
  const coords = [...(votes.size ? votes.keys() : seen)].map(unkey)
  const rackCode = [...rackReads].sort((a, b) => b[1].photos - a[1].photos)[0] ?? null
  const out = {
    photos_used: placed.filter(Boolean).length,
    photos_left_out: placed.map((p, n) => (p ? null : n)).filter((n): n is number => n !== null),
    rack_id: rackCode?.[0] ?? null,
    rack_id_photos: rackCode?.[1].photos ?? 0,
    other_rack_codes: [...rackReads.keys()].filter(t => t !== rackCode?.[0]),
  }
  if (!coords.length) {
    return {
      ...out,
      frame: null,
      cells: new Map(),
      conflicts,
      notes: [],
      orientation: {
        mapping: null,
        basis: [],
        assumed: false,
        checked_by_ids: false,
        sequence_suggests: null,
        a1_photo_position: null,
        rack_code_beside: null,
        tube_sequence: { m1: { pairs: 0, fit: 0 }, m2: { pairs: 0, fit: 0 } },
        problems: [],
        not_read: [],
        note: 'No tubes read on a grid.',
      },
    }
  }
  const lo: Point2D = [Math.min(...coords.map(c => c[0])), Math.min(...coords.map(c => c[1]))]
  const hi: Point2D = [Math.max(...coords.map(c => c[0])), Math.max(...coords.map(c => c[1]))]
  const span: Point2D = [hi[0] - lo[0] + 1, hi[1] - lo[1] + 1]
  const notes: string[] = []
  const namedAnchors = named.filter(t => where.has(t.id)).map(t => ({ well: t.well, at: unkey(where.get(t.id)!.at) }))
  const resolved = resolveOrigin(lo, hi, rackCode ? rackCode[1].at : null, namedAnchors)
  if (rackCode) {
    rackCode[1].corner = resolved.codeCorner
    if (resolved.codeOutsideNote) notes.push('The rack code was read but where it sits does not place the rack: it is not used for positions.')
  }
  if (span[0] > COLS || span[1] > ROWS) notes.push(`The tubes spread over ${span[0]} × ${span[1]} places, more than a rack's 12 × 8: one photo may be misplaced.`)
  const placedEdges = resolved.placedEdges
  if (!placedEdges) {
    notes.push('The tubes do not reach every edge of the rack and its code was not placed: photo positions are relative, no wells.')
  }
  const resolvedOrigin = resolved.origin
  const turn = resolved.turn
  const toFrame = (k: string): Point2D => {
    const [i, j] = unkey(k)
    const c = i - resolvedOrigin[0]
    const r = j - resolvedOrigin[1]
    return turn ? [COLS - 1 - c, ROWS - 1 - r] : [c, r]
  }
  const cells = new Map<string, MergedCell>()
  for (const [at, m] of votes) {
    const [id, n] = [...m].sort((a, b) => b[1] - a[1])[0] ?? []
    const f = toFrame(at)
    if (m.size > 1) conflicts.push({ photo_position: photoName(f), tube_ids: [...m.keys()] })
    if (id) cells.set(key(...f), { id, photos: n })
  }
  for (const s of seen) {
    const [c, r] = toFrame(s)
    if (c >= 0 && c < COLS && r >= 0 && r < ROWS && !cells.has(key(c, r))) cells.set(key(c, r), { id: null, photos: 0, seen: true })
  }
  for (const c of conflicts) {
    if (c.also_at && c.kept_at) {
      c.also_at = photoName(toFrame(c.also_at))
      c.kept_at = photoName(toFrame(c.kept_at))
    }
  }
  const codeCorner = rackCode?.[1].corner ? toFrame(key(...rackCode[1].corner)) : null
  const orientation = orient(cells, { named, codeCorner, codeAt, defaultCodeAt, rackId: out.rack_id, placedEdges, notes })
  return {
    ...out,
    frame: {
      origin: resolvedOrigin,
      turn,
      span,
      rack_code_photo_position: codeCorner ? photoName(codeCorner) : null,
      code_corner: codeCorner,
    },
    cells,
    conflicts,
    orientation,
    notes,
  }
}
