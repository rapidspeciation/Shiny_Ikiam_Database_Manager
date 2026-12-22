// Pure 2D lattice fitting and projective homography for 8x12 rack bottoms.
// Erasable TypeScript only (loaded natively by Node 24 via server/rack-reader.mjs).

import type { Square } from './squares.ts'
import { COLS, ROWS } from './wells.ts'

export type Point2D = [number, number]
export type Matrix3 = [
  [number, number, number],
  [number, number, number],
  [number, number, number],
]

export interface LatticeFit {
  nodes: Map<string, Square>
  H: Matrix3
  pitch: number
}

/** A lattice point turned by q quarter turns (never mirrored). */
export function rotate(pt: readonly [number, number], q: number): Point2D {
  const [i, j] = pt
  const idx = ((q % 4) + 4) % 4
  if (idx === 0) return [i, j]
  if (idx === 1) return [-j, i]
  if (idx === 2) return [-i, -j]
  return [j, -i]
}

/** Least-squares homography taking the points `from` to `to` ([[x, y]]), normalised; null with fewer than 4. */
export function homography(from: readonly Point2D[], to: readonly Point2D[]): Matrix3 | null {
  if (from.length < 4) return null
  const norm = (pts: readonly Point2D[]) => {
    const mx = pts.reduce((s, p) => s + p[0], 0) / pts.length
    const my = pts.reduce((s, p) => s + p[1], 0) / pts.length
    const d = pts.reduce((s, p) => s + Math.hypot(p[0] - mx, p[1] - my), 0) / pts.length || 1
    const k = Math.SQRT2 / d
    return { k, mx, my, pts: pts.map(p => [(p[0] - mx) * k, (p[1] - my) * k] as Point2D) }
  }
  const a = norm(from)
  const b = norm(to)
  // h33 = 1: 8 unknowns, normal equations.
  const M = Array.from({ length: 8 }, () => new Float64Array(9))
  const add = (row: readonly number[], rhs: number) => {
    for (let i = 0; i < 8; i++) {
      for (let j = 0; j < 8; j++) M[i][j] += row[i] * row[j]
      M[i][8] += row[i] * rhs
    }
  }
  a.pts.forEach(([x, y], i) => {
    const [u, v] = b.pts[i]
    add([x, y, 1, 0, 0, 0, -u * x, -u * y], u)
    add([0, 0, 0, x, y, 1, -v * x, -v * y], v)
  })
  for (let c = 0; c < 8; c++) {
    let p = c
    for (let r = c + 1; r < 8; r++) if (Math.abs(M[r][c]) > Math.abs(M[p][c])) p = r
    if (Math.abs(M[p][c]) < 1e-12) return null
    ;[M[c], M[p]] = [M[p], M[c]]
    for (let r = 0; r < 8; r++) {
      if (r === c) continue
      const f = M[r][c] / M[c][c]
      for (let j = c; j < 9; j++) M[r][j] -= f * M[c][j]
    }
  }
  const h = M.map((row, i) => row[8] / row[i])
  if (h.some(v => !Number.isFinite(v))) return null
  // Undo the normalisations: H = Tb^-1 * Hn * Ta.
  const Hn: Matrix3 = [
    [h[0], h[1], h[2]],
    [h[3], h[4], h[5]],
    [h[6], h[7], 1],
  ]
  const Ta: Matrix3 = [
    [a.k, 0, -a.k * a.mx],
    [0, a.k, -a.k * a.my],
    [0, 0, 1],
  ]
  const TbInv: Matrix3 = [
    [1 / b.k, 0, b.mx],
    [0, 1 / b.k, b.my],
    [0, 0, 1],
  ]
  const mul = (P: Matrix3, Q: Matrix3): Matrix3 =>
    P.map((r, i) =>
      Q[0].map((_, j) => r.reduce((s, _v, k) => s + P[i][k] * Q[k][j], 0)) as [number, number, number],
    ) as Matrix3
  return mul(mul(TbInv, Hn), Ta)
}

/** Apply projective transform H to a 2D point. */
export function apply(H: Matrix3, pt: readonly [number, number]): Point2D {
  const [x, y] = pt
  const w = H[2][0] * x + H[2][1] * y + H[2][2]
  return [(H[0][0] * x + H[0][1] * y + H[0][2]) / w, (H[1][0] * x + H[1][1] * y + H[1][2]) / w]
}

/** Invert a 3x3 matrix. */
export function invert(H: Matrix3): Matrix3 {
  const [[a, b, c], [d, e, f], [g, h, i]] = H
  const A = e * i - f * h
  const B = -(d * i - f * g)
  const C = d * h - e * g
  const det = a * A + b * B + c * C
  return [
    [A / det, -(b * i - c * h) / det, (b * f - c * e) / det],
    [B / det, (a * i - c * g) / det, -(a * f - c * d) / det],
    [C / det, -(a * h - b * g) / det, (a * e - b * d) / det],
  ]
}

function isFiniteMatrix(M: Matrix3): boolean {
  return M.every(row => row.every(v => Number.isFinite(v)))
}

/** 6-DOF least-squares affine transform taking `from` to `to`; null with fewer than 3 non-collinear points. */
function affineFit(from: readonly Point2D[], to: readonly Point2D[]): Matrix3 | null {
  const n = from.length
  if (n < 3) return null
  let sxx = 0
  let sxy = 0
  let sx = 0
  let syy = 0
  let sy = 0
  let rx = 0
  let ry = 0
  let r1 = 0
  let qx = 0
  let qy = 0
  let q1 = 0
  for (let k = 0; k < n; k++) {
    const [x, y] = from[k]
    const [u, v] = to[k]
    sxx += x * x
    sxy += x * y
    sx += x
    syy += y * y
    sy += y
    rx += x * u
    ry += y * u
    r1 += u
    qx += x * v
    qy += y * v
    q1 += v
  }
  const det =
    sxx * (syy * n - sy * sy) -
    sxy * (sxy * n - sy * sx) +
    sx * (sxy * sy - syy * sx)
  if (!Number.isFinite(det) || Math.abs(det) < 1e-9) return null
  const Si = invert([
    [sxx, sxy, sx],
    [sxy, syy, sy],
    [sx, sy, n],
  ])
  if (!isFiniteMatrix(Si)) return null
  const M: Matrix3 = [
    [
      Si[0][0] * rx + Si[0][1] * ry + Si[0][2] * r1,
      Si[1][0] * rx + Si[1][1] * ry + Si[1][2] * r1,
      Si[2][0] * rx + Si[2][1] * ry + Si[2][2] * r1,
    ],
    [
      Si[0][0] * qx + Si[0][1] * qy + Si[0][2] * q1,
      Si[1][0] * qx + Si[1][1] * qy + Si[1][2] * q1,
      Si[2][0] * qx + Si[2][1] * qy + Si[2][2] * q1,
    ],
    [0, 0, 1],
  ]
  return isFiniteMatrix(M) ? M : null
}

/**
 * Fit an 8-DOF homography when at least 6 points span >=3 unique columns and >=3 unique rows;
 * otherwise fall back to a 6-DOF affine fit so 2-column/2-row anchors never suffer degenerate projective extrapolation.
 */
function fitTransform(pairs: readonly (readonly [Point2D, Point2D])[]): Matrix3 | null {
  if (pairs.length < 3) return null
  const xs = new Set<number>()
  const ys = new Set<number>()
  for (const [[x, y]] of pairs) {
    xs.add(x)
    ys.add(y)
  }
  if (xs.size < 2 || ys.size < 2) return null
  const from = pairs.map(([c]) => c)
  const to = pairs.map(([, xy]) => xy)
  if (pairs.length >= 6 && xs.size >= 3 && ys.size >= 3) {
    const H = homography(from, to)
    if (H && isFiniteMatrix(H)) return H
  }
  return affineFit(from, to)
}

function withinRackBounds(spanX: number, spanY: number): boolean {
  return Math.max(spanX, spanY) <= COLS && Math.min(spanX, spanY) <= ROWS
}

/**
 * Whether H can be a photo of a rack: every tube in front of the camera, not mirrored, and in the middle of the tubes
 * a grid step about as long as the other and near perpendicular to it. A diagonal step is sqrt(2) times a straight
 * one, and 45 degrees from it, so neither bound lets a grid skewed onto the diagonals through.
 */
function isValidRackTransform(H: Matrix3, coords: readonly Point2D[], midI: number, midJ: number): boolean {
  let sign = 0
  for (const [x, y] of coords) {
    const w = H[2][0] * x + H[2][1] * y + H[2][2]
    if (!Number.isFinite(w) || Math.abs(w) < 1e-6) return false
    const s = w > 0 ? 1 : -1
    if (sign === 0) sign = s
    else if (s !== sign) return false
  }
  const [p0x, p0y] = apply(H, [midI, midJ])
  const [pix, piy] = apply(H, [midI + 1, midJ])
  const [pjx, pjy] = apply(H, [midI, midJ + 1])
  const dIx = pix - p0x
  const dIy = piy - p0y
  const dJx = pjx - p0x
  const dJy = pjy - p0y
  const stepI = Math.hypot(dIx, dIy)
  const stepJ = Math.hypot(dJx, dJy)
  if (!Number.isFinite(stepI) || !Number.isFinite(stepJ) || stepI <= 0 || stepJ <= 0) return false
  if (Math.max(stepI, stepJ) / Math.min(stepI, stepJ) > MAX_STEP_RATIO) return false
  if (Math.abs(dIx * dJx + dIy * dJy) > MAX_AXIS_COS * stepI * stepJ) return false
  return dIx * dJy - dIy * dJx > 0
}

const MAX_STEP_RATIO = 1.32
/** cos 60 degrees: the grid's two directions are at least that far apart. */
const MAX_AXIS_COS = 0.5
/**
 * A rack's pitch over the side of a tube's code: 2.4 to 3.0 on the photos measured. Farther apart, the tubes read are
 * two wells or a diagonal from each other (3.4 and more), and which wells lie between them cannot be told.
 */
const PITCH_PER_SIZE = [1.6, 3.3] as const
/** Farthest a square may be from its well, in pitches. */
const MAX_OFF = 0.3
/** How much more the tubes must spread at the second best place of a group for the best one to be taken. */
const CLEARLY_BETTER = 1.2
/** Fewest of the tubes read that must be on the grid. */
const MIN_PLACED = 0.7
/** Spread (standard error per axis, in pitches) of the tubes about a grid that is right: up to 0.05 on the photos measured. */
const MAX_SPREAD = 0.09

const median = (list: readonly number[]): number => [...list].sort((a, b) => a - b)[list.length >> 1]
const cellKey = (c: Point2D): string => `${c[0]},${c[1]}`

function boundsOf(coords: readonly Point2D[]): { lo: Point2D; hi: Point2D } {
  const [xs, ys] = [coords.map(c => c[0]), coords.map(c => c[1])]
  return { lo: [Math.min(...xs), Math.min(...ys)], hi: [Math.max(...xs), Math.max(...ys)] }
}

/** The bounds with `c` in them; null when the rack is not that large. */
function widened(b: { lo: Point2D; hi: Point2D }, c: Point2D): { lo: Point2D; hi: Point2D } | null {
  const lo: Point2D = [Math.min(b.lo[0], c[0]), Math.min(b.lo[1], c[1])]
  const hi: Point2D = [Math.max(b.hi[0], c[0]), Math.max(b.hi[1], c[1])]
  return withinRackBounds(hi[0] - lo[0] + 1, hi[1] - lo[1] + 1) ? { lo, hi } : null
}

/** How far squares lie from their cells: the largest distance and the standard error per axis, both in pitches. */
function residuals(H: Matrix3, pairs: readonly (readonly [Point2D, Point2D])[]): { max: number; spread: number } | null {
  const Hi = invert(H)
  if (!isFiniteMatrix(Hi)) return null
  let max = 0
  let sum = 0
  for (const [c, xy] of pairs) {
    const [a, b] = apply(Hi, xy)
    const e = Math.hypot(a - c[0], b - c[1])
    if (!Number.isFinite(e)) return null
    max = Math.max(max, e)
    sum += e * e
  }
  // Few tubes bend the grid to themselves: what is left over counts per degree of freedom left.
  return { max, spread: Math.sqrt(sum / Math.max(1, 2 * pairs.length - 8)) }
}

interface GridSteps {
  pitch: number
  u: Point2D
  v: Point2D
}

/** Pitch and the two directions of the grid the points lie on, from the steps of about one pitch between them. */
function gridSteps(points: readonly Square[]): GridSteps | null {
  if (points.length < 6) return null
  const steps = points.map(p =>
    points
      .filter(q => q !== p)
      .map(q => ({ d: Math.hypot(q.x - p.x, q.y - p.y), a: (Math.atan2(q.y - p.y, q.x - p.x) + Math.PI) % Math.PI }))
      .sort((a, b) => a.d - b.d)
      .slice(0, 6),
  )
  const pitch = median(steps.map(s => s[0].d))
  if (!(pitch > 0)) return null
  const near = steps.flat().filter(s => s.d > 0.7 * pitch && s.d < 1.3 * pitch)
  if (near.length < 4) return null
  // Signed difference of two directions (mod 180 degrees).
  const turn = (a: number, b: number) => ((a - b + Math.PI * 1.5) % Math.PI) - Math.PI / 2
  const dominant = (list: typeof near) => {
    let best: typeof near = []
    let at = 0
    for (const s of list) {
      const close = list.filter(t => Math.abs(turn(t.a, s.a)) < 0.2)
      if (close.length > best.length) [best, at] = [close, s.a]
    }
    if (!best.length) return null
    return { a: at + best.reduce((sum, t) => sum + turn(t.a, at), 0) / best.length, d: median(best.map(t => t.d)) }
  }
  const one = dominant(near)!
  // The other direction, never a diagonal (45 degrees off), so its steps may be longer: seen at an angle, those of the
  // first are shortened. When all the points lie on one line there is none.
  const two = dominant(steps.flat().filter(s => s.d > 0.7 * pitch && s.d < 1.5 * pitch && Math.abs(turn(s.a, one.a)) >= Math.PI / 3))
  if (!two) return null
  const u: Point2D = [Math.cos(one.a) * one.d, Math.sin(one.a) * one.d]
  let v: Point2D = [Math.cos(two.a) * two.d, Math.sin(two.a) * two.d]
  if (u[0] * v[1] - u[1] * v[0] < 0) v = [-v[0], -v[1]]
  return { pitch, u, v }
}

interface Cluster {
  entries: Array<[Square, Point2D]>
  sx: number
  sy: number
  cx: number
  cy: number
}

/** The points joined to each other by single steps of the grid, each group with coordinates of its own. */
function walkClusters(points: readonly Square[], { u, v }: GridSteps): Cluster[] {
  const det = u[0] * v[1] - u[1] * v[0]
  const reach = 1.45 * Math.max(Math.hypot(...u), Math.hypot(...v))
  const visited = new Set<Square>()
  const clusters: Cluster[] = []
  for (const seed of points) {
    if (visited.has(seed)) continue
    visited.add(seed)
    const entries: Cluster['entries'] = [[seed, [0, 0]]]
    const used = new Set(['0,0'])
    for (let n = 0; n < entries.length; n++) {
      const [p, [i, j]] = entries[n]
      const near = points
        .filter(q => !visited.has(q))
        .map(q => ({ q, dx: q.x - p.x, dy: q.y - p.y }))
        .filter(s => Math.hypot(s.dx, s.dy) <= reach)
        .sort((s, t) => Math.hypot(s.dx, s.dy) - Math.hypot(t.dx, t.dy))
      for (const { q, dx, dy } of near) {
        const a = (dx * v[1] - dy * v[0]) / det
        const b = (u[0] * dy - u[1] * dx) / det
        const [ra, rb] = [Math.round(a), Math.round(b)]
        if (Math.abs(ra) + Math.abs(rb) !== 1 || Math.abs(a - ra) > 0.28 || Math.abs(b - rb) > 0.28) continue
        const c: Point2D = [i + ra, j + rb]
        if (used.has(cellKey(c))) continue
        used.add(cellKey(c))
        visited.add(q)
        entries.push([q, c])
      }
    }
    const { lo, hi } = boundsOf(entries.map(([, c]) => c))
    clusters.push({
      entries,
      sx: hi[0] - lo[0] + 1,
      sy: hi[1] - lo[1] + 1,
      cx: entries.reduce((s, [p]) => s + p.x, 0) / entries.length,
      cy: entries.reduce((s, [p]) => s + p.y, 0) / entries.length,
    })
  }
  return clusters
}

/** Tubes with the same ID closer than two wells apart: one of them is a neighbour's code read in a blob beside it. */
function doubled(read: readonly Square[], pitch: number): Set<Square> {
  return new Set(read.filter(p => read.some(q => q !== p && q.text === p.text && Math.hypot(q.x - p.x, q.y - p.y) < 1.5 * pitch)))
}

/**
 * Lattice coordinates for the squares. The grid is measured and walked on the tubes only: the squares read, and those
 * `isTube` says are a tube's although not read (a code's texture; an empty hole, which parallax shifts, has none).
 * Groups of tubes with empty wells between them are put on one grid one at a time, those of two tubes or more before
 * single ones and the nearest first, where the whole grid stays straightest, never larger than 12 x 8. Other squares
 * are then placed where the grid has a well. Null when the tubes read do not settle one grid: they lie on one line,
 * are never next to each other, or many of them do not fit.
 * The frame is turned so its first axis is the longer one and is never a mirror of the photo (first axis to the
 * right means second axis down). Returns { nodes: Map("i,j" -> square), H, pitch } or null.
 */
export function fitLattice(squares: Square[], isTube?: (sq: Square) => boolean): LatticeFit | null {
  const read = squares.filter(s => s.text)
  if (read.length < 6) return null
  const tubes = isTube ? squares.filter(s => s.text || isTube(s)) : read
  const first = gridSteps(tubes)
  if (!first) return null
  const twins = doubled(read, first.pitch)
  const walked = tubes.filter(s => !twins.has(s))
  const grid = twins.size ? gridSteps(walked) : first
  if (!grid) return null
  const { pitch } = grid
  // Seen at an angle, one of the two steps is shortened: only the longer one can be too short for a rack.
  const size = median(read.map(s => s.size))
  if (Math.max(Math.hypot(...grid.u), Math.hypot(...grid.v)) < PITCH_PER_SIZE[0] * size || pitch > PITCH_PER_SIZE[1] * size) return null

  let clusters = walkClusters(walked, grid)
  // Seen at a steep angle, the steps on the far side are much shorter than on the near one: what was not joined is
  // measured again by itself, and joined when its grid has the same directions and about the same pitch.
  const loose = clusters.filter(c => c.sx < 2 || c.sy < 2)
  const again = gridSteps(loose.flatMap(c => c.entries.map(([p]) => p)))
  if (again && again.pitch > 0.6 * pitch && again.pitch < 1.7 * pitch) {
    const aligned = (a: Point2D, b: Point2D) => Math.abs(a[0] * b[0] + a[1] * b[1]) > Math.cos(0.26) * Math.hypot(...a) * Math.hypot(...b)
    // The first direction of one can be the second of the other.
    const same = aligned(again.u, grid.u) && aligned(again.v, grid.v)
    const crossed = aligned(again.u, grid.v) && aligned(again.v, grid.u)
    if (same || crossed) {
      const flip = (p: Point2D, like: Point2D): Point2D => (p[0] * like[0] + p[1] * like[1] < 0 ? [-p[0], -p[1]] : p)
      const [u, v] = same ? [again.u, again.v] : [again.v, again.u]
      const steps = { pitch: again.pitch, u: flip(u, grid.u), v: flip(v, grid.v) }
      clusters = [...clusters.filter(c => !loose.includes(c)), ...walkClusters(loose.flatMap(c => c.entries.map(([p]) => p)), steps)]
    }
  }
  clusters = clusters.filter(c => c.entries.some(([p]) => p.text))

  const mid: Point2D = [walked.reduce((s, p) => s + p.x, 0) / walked.length, walked.reduce((s, p) => s + p.y, 0) / walked.length]
  const flat = (c: Cluster) => c.sx >= 2 && c.sy >= 2
  clusters.sort(
    (a, b) =>
      +flat(b) - +flat(a) ||
      b.sx * b.sy - a.sx * a.sy ||
      b.entries.length - a.entries.length ||
      Math.hypot(a.cx - mid[0], a.cy - mid[1]) - Math.hypot(b.cx - mid[0], b.cy - mid[1]),
  )
  const anchor = clusters.shift()
  if (!anchor || !flat(anchor)) return null

  const placed = new Map<Square, Point2D>(anchor.entries)
  const unsure = new Set<Square>()
  const pairsOf = (cells: Iterable<[Square, Point2D]>) => [...cells].map(([p, c]) => [c, [p.x, p.y] as Point2D] as const)
  // Only tubes read say how far the rack goes: a square not read can be the rack's own code, outside the wells.
  const readCells = () => [...placed].filter(([p]) => p.text).map(([, c]) => c)
  while (clusters.length) {
    const current = pairsOf(placed)
    const H = fitTransform(current)
    const Hi = H && invert(H)
    if (!Hi || !isFiniteMatrix(Hi)) break
    const cells = [...placed.values()]

    let next: { cluster: Cluster; gap: number; shift: Point2D } | null = null
    for (const cluster of clusters) {
      const at = cluster.entries.map(([p, c]) => {
        const [a, b] = apply(Hi, [p.x, p.y])
        return [a - c[0], b - c[1]] as Point2D
      })
      if (!at.every(([a, b]) => Number.isFinite(a) && Number.isFinite(b))) continue
      const shift: Point2D = [Math.round(median(at.map(s => s[0]))), Math.round(median(at.map(s => s[1])))]
      let gap = Infinity
      for (const [, c] of cluster.entries) {
        for (const p of cells) gap = Math.min(gap, Math.max(Math.abs(c[0] + shift[0] - p[0]), Math.abs(c[1] + shift[1] - p[1])))
      }
      const size = cluster.entries.length
      const than = next?.cluster.entries.length ?? 0
      const single = +(size < 2) - +(than < 2)
      if (!next || single < 0 || (single === 0 && (gap < next.gap || (gap === next.gap && size > than)))) next = { cluster, gap, shift }
    }
    if (!next) break
    const { cluster, gap, shift } = next
    clusters.splice(clusters.indexOf(cluster), 1)

    const reach = gap >= 4 ? Math.min(5, Math.ceil(gap * 0.45)) : 1
    const occupied = new Set(cells.map(cellKey))
    const fits: Array<{ entries: Cluster['entries']; spread: number; valid: boolean }> = []
    for (let oi = -reach; oi <= reach; oi++) {
      for (let oj = -reach; oj <= reach; oj++) {
        const entries = cluster.entries.map(([p, c]) => [p, [c[0] + shift[0] + oi, c[1] + shift[1] + oj]] as [Square, Point2D])
        if (entries.some(([, c]) => occupied.has(cellKey(c)))) continue
        const b = boundsOf([...readCells(), ...entries.filter(([p]) => p.text).map(([, c]) => c)])
        if (!withinRackBounds(b.hi[0] - b.lo[0] + 1, b.hi[1] - b.lo[1] + 1)) continue
        const pairs = [...current, ...pairsOf(entries)]
        const Hc = fitTransform(pairs)
        const off = Hc && residuals(Hc, pairs)
        if (!Hc || !off || off.max > MAX_OFF) continue
        fits.push({ entries, spread: off.spread, valid: isValidRackTransform(Hc, pairs.map(([c]) => c), (b.lo[0] + b.hi[0]) / 2, (b.lo[1] + b.hi[1]) / 2) })
      }
    }
    fits.sort((a, b) => a.spread - b.spread)
    // Two places that fit about as well, or a best one no rack can be seen in: where it goes cannot be told, and its
    // tubes are left out.
    if (fits.length && (!fits[0].valid || (fits.length > 1 && fits[1].spread < CLEARLY_BETTER * fits[0].spread))) for (const [p] of cluster.entries) unsure.add(p)
    else if (fits.length) for (const [p, c] of fits[0].entries) placed.set(p, c)
  }

  // Every square on the grid of the tubes joined: those read first, then the others, only where it has a well.
  let H = fitTransform(pairsOf(placed))
  let bounds = boundsOf(readCells())
  let nodes = new Map<string, Square>()
  for (const last of [false, true]) {
    const Hi = H && invert(H)
    if (!Hi || !isFiniteMatrix(Hi)) return null
    const onGrid = (list: readonly Square[]) =>
      list
        .flatMap(p => {
          const [a, b] = apply(Hi, [p.x, p.y])
          const c: Point2D = [Math.round(a), Math.round(b)]
          const off = Math.hypot(a - c[0], b - c[1])
          return off <= MAX_OFF ? [{ p, c, off }] : []
        })
        .sort((a, b) => a.off - b.off)
    nodes = new Map()
    const snap = (list: ReturnType<typeof onGrid>) => {
      for (const { p, c, off } of list) {
        if (nodes.has(cellKey(c))) continue
        // Suppress a ghost edge-blob copy of a neighbour's ID, while keeping two well-centered tubes with the same ID
        // in distinct adjacent wells so duplicateIds still warns the user.
        if (twins.has(p) && [...nodes.values()].some(q => twins.has(q) && q.text === p.text && (off > 0.15 || Math.hypot(p.x - q.x, p.y - q.y) < 0.75 * pitch))) continue
        const wider = widened(bounds, c)
        if (!wider) continue
        bounds = wider
        nodes.set(cellKey(c), p)
      }
    }
    snap(onGrid(read.filter(s => !unsure.has(s))))
    if (last) {
      // A square alone in its row or column beyond the tubes can be the rack's own code: it goes last, so that it
      // never takes the room of a column of tubes on the other side.
      const others = onGrid(squares.filter(s => !s.text))
      const lined = (k: 0 | 1, at: number) => others.filter(o => o.c[k] === at).length + [...nodes.keys()].filter(n => +n.split(',')[k] === at).length
      const alone = new Set(others.filter(o => Math.min(lined(0, o.c[0]), lined(1, o.c[1])) < 2))
      snap(others.filter(o => !alone.has(o)))
      snap([...alone])
    } else {
      H = fitTransform([...nodes].map(([k, p]) => [k.split(',').map(Number) as Point2D, [p.x, p.y] as Point2D] as const))
    }
  }

  // The longer side first (12 columns), the frame not mirrored, and pointing right in the photo (down when the rack
  // stands upright in it).
  const cells = [...nodes].filter(([, p]) => p.text).map(([k, p]) => [k.split(',').map(Number) as Point2D, p] as const)
  if (cells.length < Math.max(6, MIN_PLACED * (read.length - twins.size / 2))) return null
  const { lo, hi } = boundsOf(cells.map(([c]) => c))
  const refit = (q: number): LatticeFit | null => {
    const pairs = cells.map(([c, p]) => [rotate(c, q), [p.x, p.y] as Point2D] as const)
    const T = fitTransform(pairs)
    const off = T && residuals(T, pairs)
    if (!T || !off || off.spread > MAX_SPREAD) return null
    const b = boundsOf(pairs.map(([c]) => c))
    if (!isValidRackTransform(T, pairs.map(([c]) => c), (b.lo[0] + b.hi[0]) / 2, (b.lo[1] + b.hi[1]) / 2)) return null
    return { nodes: new Map([...nodes].map(([k, p]) => [cellKey(rotate(k.split(',').map(Number) as Point2D, q)), p])), H: T, pitch }
  }
  const quarter = hi[1] - lo[1] > hi[0] - lo[0] ? 1 : 0
  const fit = refit(quarter)
  if (!fit) return null
  const [x0, y0] = apply(fit.H, [0, 0])
  const [x1, y1] = apply(fit.H, [1, 0])
  return (Math.abs(x1 - x0) >= Math.abs(y1 - y0) ? x1 < x0 : y1 < y0) ? refit(quarter + 2) : fit
}
