// Pure helpers for live rack frame probing, clustered sentinel selection, exterior marker search, and view resolution.

import { apply, rotate } from '../rack/lattice.ts'
import type { LatticeFit, Point2D } from '../rack/lattice.ts'
import { key, move, orient, resolveOrigin, unkey } from '../rack/merge.ts'
import type { MergedCell, OrientationResult } from '../rack/merge.ts'
import { findSquares } from '../rack/squares.ts'
import type { GrayImage, Square } from '../rack/squares.ts'
import { COLS, RACK_ID, ROWS, WELLS, fillOrder, isTubeId, wellOf } from '../rack/wells.ts'
import type { Mapping } from '../rack/wells.ts'
import { codeOptions, placementStateOf } from '../rack/merge.ts'
import type { PlacementState } from '../rack/merge.ts'
import { decodeSquareWithRecipe } from './sample.ts'
import type { DecodeFn, SquareRecipe } from './sample.ts'

export interface OverlayDot {
  x: number
  y: number
  status: 'solved' | 'unread' | 'rack'
}

/** A code on the picture just read, in its pixels (frameWidth × frameHeight). */
export interface FrameBox {
  x: number
  y: number
  w: number
  h: number
  /** Exact 4 corners [tl, tr, br, bl] when the code may be rotated (single-tube barcodes). */
  quad?: readonly [Point2D, Point2D, Point2D, Point2D]
  status: 'solved' | 'unread' | 'rack'
  id?: string
  /** Not read in this picture: `id` is what the pictures before gave for its well. */
  cached?: true
}

export type QualityHint = 'closer' | 'tilt' | 'ok'

export interface LiveWellState {
  id: string | null
  votes: number
  corroborated: boolean
  seen: boolean
  rivals?: string[]
}

export interface LiveRackSnapshot {
  framesProcessed: number
  framesAligned: number
  latticeFitted: boolean
  placement: PlacementState
  mapping: Mapping | null
  rackId: string | null
  codeCorner: Point2D | null
  codeBeside: string | null
  codeOptions: string[]
  wells: Record<string, string>
  cells: Record<string, LiveWellState>
  solvedCount: number
  corroboratedCount: number
  missingWells: string[]
  conflicts: Array<{ cell: string; ids: string[] }>
  duplicateIds: Array<{ id: string; cells: string[] }>
  overlay: OverlayDot[]
  /** The picture just read, and every code seen in it. */
  frameWidth: number
  frameHeight: number
  frameBoxes: FrameBox[]
  hint: QualityHint
  contradiction: string | null
  otherRackDetected: string | null
  checkedByIds: boolean
  mirrored: boolean
  frameCells: Record<string, string>
  seenCells: string[]
}

export interface RackRead {
  frames: number
  at: Point2D
}

export interface ResolvedLiveView {
  origin: Point2D
  turn: boolean
  placedEdges: boolean
  rackId: string | null
  codeCorner: Point2D | null
  mapping: Mapping | null
  frameCells: Map<string, { id: string | null; votes: number; seen: boolean; rivals?: string[] }>
  conflicts: Array<{ cell: string; ids: string[] }>
  duplicateIds: Array<{ id: string; cells: string[] }>
  orientation: OrientationResult
}

export function invMove(p: { turn: number; shift: Point2D }, c: readonly [number, number]): Point2D {
  return rotate([c[0] - p.shift[0], c[1] - p.shift[1]], (4 - (p.turn % 4)) % 4)
}

/**
 * Pick spatially spread clusters of adjacent squares (5 anchor regions × ~6 nearby squares).
 * Adjacent neighbors ensure fitLattice always sees both horizontal and vertical 1-pitch steps
 * while wide cluster spread keeps the fitted homography well-conditioned.
 */
export function selectSentinelClusters(squares: Square[], clusterSize = 6): Square[][] {
  if (squares.length <= clusterSize) return [squares.slice()]
  const xs = squares.map(s => s.x)
  const ys = squares.map(s => s.y)
  const minX = Math.min(...xs)
  const maxX = Math.max(...xs)
  const minY = Math.min(...ys)
  const maxY = Math.max(...ys)
  const targets: Point2D[] = [
    [minX + (maxX - minX) * 0.5, minY + (maxY - minY) * 0.5],
    [minX + (maxX - minX) * 0.25, minY + (maxY - minY) * 0.3],
    [minX + (maxX - minX) * 0.75, minY + (maxY - minY) * 0.7],
    [minX + (maxX - minX) * 0.75, minY + (maxY - minY) * 0.3],
    [minX + (maxX - minX) * 0.25, minY + (maxY - minY) * 0.7],
  ]
  const used = new Set<Square>()
  const clusters: Square[][] = []
  for (const [tx, ty] of targets) {
    const byDist = [...squares].sort((a, b) => Math.hypot(a.x - tx, a.y - ty) - Math.hypot(b.x - tx, b.y - ty))
    const seed = byDist.find(s => !used.has(s))
    if (!seed) continue
    const cluster = [...squares]
      .sort((a, b) => Math.hypot(a.x - seed.x, a.y - seed.y) - Math.hypot(b.x - seed.x, b.y - seed.y))
      .filter(s => !used.has(s))
      .slice(0, clusterSize)
    if (cluster.length) {
      for (const s of cluster) used.add(s)
      clusters.push(cluster)
    }
  }
  const rest = squares.filter(s => !used.has(s))
  if (rest.length) clusters.push(rest)
  return clusters
}

export function detectSquares(img: GrayImage, primarySide = 640, fallbackSide = 1000): Square[] {
  const sq = findSquares(img, primarySide)
  return sq.length >= 20 ? sq : findSquares(img, fallbackSide)
}

export function medianOf(nums: number[]): number {
  if (!nums.length) return 0
  const s = [...nums].sort((a, b) => a - b)
  return s[s.length >> 1]
}

export function extractEdgeRackNode(lattice: LatticeFit): { text: string | null; at: Point2D; x: number; y: number } | null {
  const all = [...lattice.nodes.keys()].map(unkey)
  if (!all.length) return null
  const lo0: Point2D = [Math.min(...all.map(c => c[0])), Math.min(...all.map(c => c[1]))]
  const hi0: Point2D = [Math.max(...all.map(c => c[0])), Math.max(...all.map(c => c[1]))]
  const checks: Array<[0 | 1, number, number]> = [
    [0, lo0[0], COLS],
    [0, hi0[0], COLS],
    [1, lo0[1], ROWS],
    [1, hi0[1], ROWS],
  ]
  for (const [axis, at, limit] of checks) {
    if (hi0[axis] - lo0[axis] + 1 <= limit) continue
    const line = [...lattice.nodes].filter(([k]) => unkey(k)[axis] === at)
    if (line.length !== 1) continue
    const [k, p] = line[0]
    lattice.nodes.delete(k)
    return { text: p.text ?? null, at: unkey(k), x: p.x, y: p.y }
  }
  return null
}

export async function probeRackMarker(
  work: GrayImage,
  lattice: LatticeFit,
  align: { turn: number; shift: Point2D },
  side: number,
  recipes: readonly SquareRecipe[],
  decode: DecodeFn,
): Promise<{ text: string; at: Point2D; x: number; y: number } | null> {
  const decoded = [...lattice.nodes.entries()].filter(([, sq]) => sq.text && isTubeId(sq.text)).map(([k]) => unkey(k))
  const coords = decoded.length >= 6 ? decoded : [...lattice.nodes.keys()].map(unkey)
  if (!coords.length) return null
  const lo: Point2D = [Math.min(...coords.map(c => c[0])), Math.min(...coords.map(c => c[1]))]
  const hi: Point2D = [Math.max(...coords.map(c => c[0])), Math.max(...coords.map(c => c[1]))]
  const sites: Array<[number, number, number, number]> = [
    [lo[0], lo[1], -1, 0],
    [hi[0], hi[1], 1, 0],
    [hi[0], lo[1], 1, 0],
    [lo[0], hi[1], -1, 0],
    [lo[0], lo[1], 0, -1],
    [hi[0], hi[1], 0, 1],
    [hi[0], lo[1], 0, -1],
    [lo[0], hi[1], 0, 1],
  ]
  const nudges: Point2D[] = recipes.length > 3 ? [[0, 0], [0.08, 0.08], [-0.08, -0.08], [0.08, -0.08], [-0.08, 0.08]] : [[0, 0]]
  for (const [i, j, di, dj] of sites) {
    for (const [ni, nj] of nudges) {
      const localAt: Point2D = [i + di * 0.95 + ni, j + dj * 0.95 + nj]
      const [x, y] = apply(lattice.H, localAt)
      if (x < 0 || y < 0 || x >= work.width || y >= work.height) continue
      for (const r of recipes) {
        const hit = await decodeSquareWithRecipe(work, x, y, side, r, decode)
        if (hit && RACK_ID.test(hit.text)) return { text: hit.text, at: move(align, localAt), x, y }
      }
    }
  }
  return null
}

export function missingCanonicalCells(
  votes: Map<string, Map<string, number>>,
  frameTubes: Map<string, string>,
): string[] {
  const allCoords = [...votes.keys(), ...frameTubes.keys()].map(unkey)
  if (!allCoords.length) return []
  const lo: Point2D = [Math.min(...allCoords.map(c => c[0])), Math.min(...allCoords.map(c => c[1]))]
  const hi: Point2D = [Math.max(...allCoords.map(c => c[0])), Math.max(...allCoords.map(c => c[1]))]
  if (hi[0] - lo[0] + 1 > COLS || hi[1] - lo[1] + 1 > ROWS) return []
  const missing: string[] = []
  for (let i = lo[0]; i <= hi[0]; i++) {
    for (let j = lo[1]; j <= hi[1]; j++) {
      const ck = key(i, j)
      if (!frameTubes.has(ck) && !votes.has(ck)) missing.push(ck)
    }
  }
  return missing
}

export function buildAnchorMap(votes: Map<string, Map<string, number>>): Map<string, string> {
  const byId = new Map<string, Set<string>>()
  for (const [ck, m] of votes) {
    if (m.size !== 1) continue
    const id = m.keys().next().value!
    let s = byId.get(id)
    if (!s) byId.set(id, (s = new Set()))
    s.add(ck)
  }
  const anchors = new Map<string, string>()
  for (const [id, cells] of byId) if (cells.size === 1) anchors.set(id, cells.values().next().value!)
  return anchors
}

export function resolveLiveView(params: {
  votes: Map<string, Map<string, number>>
  seen: Set<string>
  rackReads: Map<string, RackRead>
  cornerTubes: ReadonlyArray<{ well: string; id: string }>
  defaultCodeAt: string | null
  confirmedMapping: Mapping | null
  lockedFrame: { origin: Point2D; turn: boolean } | null
  useConfirmed: boolean
}): ResolvedLiveView {
  const { votes, seen, rackReads, cornerTubes, defaultCodeAt, confirmedMapping, lockedFrame, useConfirmed } = params
  const coords = [...(votes.size ? votes.keys() : seen)].map(unkey)
  const rackEntry = [...rackReads].sort((a, b) => b[1].frames - a[1].frames)[0] ?? null
  const rackId = rackEntry?.[0] ?? null
  if (!coords.length) {
    return {
      origin: [0, 0],
      turn: false,
      placedEdges: false,
      rackId,
      codeCorner: null,
      mapping: null,
      frameCells: new Map(),
      conflicts: [],
      duplicateIds: [],
      orientation: orient(new Map(), { placedEdges: false }),
    }
  }

  const lo: Point2D = [Math.min(...coords.map(c => c[0])), Math.min(...coords.map(c => c[1]))]
  const hi: Point2D = [Math.max(...coords.map(c => c[0])), Math.max(...coords.map(c => c[1]))]
  const anchors = buildAnchorMap(votes)
  const namedAnchors = cornerTubes.filter(t => anchors.has(t.id)).map(t => ({ well: t.well, at: unkey(anchors.get(t.id)!) }))

  const res = resolveOrigin(lo, hi, rackEntry ? rackEntry[1].at : null, namedAnchors)
  const origin = useConfirmed && lockedFrame ? lockedFrame.origin : res.origin
  const turn = useConfirmed && lockedFrame ? lockedFrame.turn : res.turn
  const placedEdges = useConfirmed && lockedFrame ? true : res.placedEdges

  const toFrame = (k: string): Point2D => {
    const [i, j] = unkey(k)
    const c = i - origin[0]
    const r = j - origin[1]
    return turn ? [COLS - 1 - c, ROWS - 1 - r] : [c, r]
  }

  const frameCells = new Map<string, { id: string | null; votes: number; seen: boolean; rivals?: string[] }>()
  const orientCells = new Map<string, MergedCell>()
  const conflicts: Array<{ cell: string; ids: string[] }> = []
  const idPositions = new Map<string, string[]>()

  for (const [ck, m] of votes) {
    const sorted = [...m].sort((a, b) => b[1] - a[1])
    const [topId, topVotes] = sorted[0]
    const fk = key(...toFrame(ck))
    const rivals = sorted.length > 1 ? sorted.slice(1).map(([id]) => id) : undefined
    frameCells.set(fk, { id: topId, votes: topVotes, seen: true, ...(rivals ? { rivals } : {}) })
    orientCells.set(fk, { id: topId, photos: topVotes })
    if (sorted.length > 1) conflicts.push({ cell: fk, ids: sorted.map(([id]) => id) })
    const list = idPositions.get(topId) ?? []
    list.push(fk)
    idPositions.set(topId, list)
  }
  for (const sk of seen) {
    const [c, r] = toFrame(sk)
    const fk = key(c, r)
    if (c >= 0 && c < COLS && r >= 0 && r < ROWS && !frameCells.has(fk)) {
      frameCells.set(fk, { id: null, votes: 0, seen: true })
      orientCells.set(fk, { id: null, photos: 0, seen: true })
    }
  }

  const codeCorner = res.codeCorner ? toFrame(key(...res.codeCorner)) : null
  const orientation = orient(orientCells, { named: [...cornerTubes], codeCorner, defaultCodeAt, rackId, placedEdges })
  const mapping = useConfirmed && confirmedMapping ? confirmedMapping : orientation.mapping
  const labelOf = (fk: string) => (mapping ? wellOf(mapping, ...unkey(fk)) : fk)

  const duplicateIds = [...idPositions].filter(([, list]) => list.length > 1).map(([id, list]) => ({ id, cells: list.map(labelOf) }))

  return {
    origin,
    turn,
    placedEdges,
    rackId,
    codeCorner,
    mapping,
    frameCells,
    conflicts: conflicts.map(c => ({ cell: labelOf(c.cell), ids: c.ids })),
    duplicateIds,
    orientation,
  }
}

export function buildLiveSnapshot(params: {
  view: ResolvedLiveView
  framesProcessed: number
  framesAligned: number
  hasVotes: boolean
  confirmedMapping: Mapping | null
  corroborateTarget: number
  overlay: OverlayDot[]
  frame: { width: number; height: number; boxes: FrameBox[] }
  hint: QualityHint
  contradiction: string | null
  otherRackDetected: string | null
  mirrored: boolean
}): LiveRackSnapshot {
  const { view, framesProcessed, framesAligned, hasVotes, confirmedMapping, corroborateTarget, overlay, frame, hint, contradiction, otherRackDetected, mirrored } = params
  const placement = confirmedMapping && view.mapping ? 'confirmed' : placementStateOf(view.orientation)
  const wells: Record<string, string> = {}
  const cells: Record<string, LiveWellState> = {}
  const frameCells: Record<string, string> = {}
  const seenCells: string[] = []
  let solvedCount = 0
  let corroboratedCount = 0

  for (const [fk, cell] of view.frameCells) {
    const label = view.mapping ? wellOf(view.mapping, ...unkey(fk)) : fk
    if (cell.id) {
      frameCells[fk] = cell.id
      solvedCount++
      if (cell.votes >= corroborateTarget && !cell.rivals?.length) corroboratedCount++
      if (view.mapping) wells[label] = cell.id
    } else if (cell.seen) {
      seenCells.push(fk)
    }
    cells[label] = {
      id: cell.id,
      votes: cell.votes,
      corroborated: !!cell.id && cell.votes >= corroborateTarget && !cell.rivals?.length,
      seen: cell.seen,
      ...(cell.rivals?.length ? { rivals: cell.rivals } : {}),
    }
  }

  const missingWells = view.mapping ? WELLS.filter(w => !wells[w]).sort((a, b) => fillOrder(a) - fillOrder(b)) : []
  return {
    framesProcessed,
    framesAligned,
    latticeFitted: hasVotes,
    placement,
    mapping: view.mapping,
    rackId: view.rackId,
    codeCorner: view.codeCorner,
    codeBeside: view.mapping && view.codeCorner ? wellOf(view.mapping, ...view.codeCorner) : null,
    codeOptions: codeOptions(view.codeCorner),
    wells,
    cells,
    solvedCount,
    corroboratedCount,
    missingWells,
    conflicts: view.conflicts,
    duplicateIds: view.duplicateIds,
    overlay,
    frameWidth: frame.width,
    frameHeight: frame.height,
    frameBoxes: frame.boxes,
    hint,
    contradiction,
    otherRackDetected,
    checkedByIds: view.orientation.checked_by_ids,
    mirrored,
    frameCells,
    seenCells,
  }
}
