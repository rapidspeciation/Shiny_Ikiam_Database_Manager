// Pure 2D lattice fitting and projective homography for 8x12 rack bottoms.
// Erasable TypeScript only (loaded natively by Node 24 via server/rack-reader.mjs).

import type { Square } from './squares.ts'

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

/**
 * Lattice coordinates for the squares: neighbours one pitch apart along the grid's two directions, walked from
 * the square nearest the middle, then a homography from lattice to image fitted on the decoded ones and every
 * square put on its nearest node. The frame is turned so its first axis is the longer one and is never a mirror
 * of the photo (first axis to the right means second axis down). Returns { nodes: Map("i,j" -> square), H, pitch } or null.
 */
export function fitLattice(squares: Square[]): LatticeFit | null {
  const read = squares.filter(s => s.text)
  if (read.length < 6) return null
  const near = (p: Square) =>
    squares
      .filter(q => q !== p)
      .map(q => ({ q, dx: q.x - p.x, dy: q.y - p.y, d: Math.hypot(q.x - p.x, q.y - p.y) }))
      .sort((a, b) => a.d - b.d)
  const pitch = read.map(p => near(p)[0]?.d ?? Infinity).sort((a, b) => a - b)[read.length >> 1]
  if (!Number.isFinite(pitch) || pitch <= 0) return null
  // The grid's directions: the angles (mod 180 deg) of the steps of about one pitch between read squares.
  const angles: number[] = []
  for (const p of read) {
    for (const n of near(p).slice(0, 6)) {
      if (n.q.text && n.d > 0.7 * pitch && n.d < 1.3 * pitch) {
        angles.push(((Math.atan2(n.dy, n.dx) % Math.PI) + Math.PI) % Math.PI)
      }
    }
  }
  if (angles.length < 4) return null
  const dominant = (list: number[]): number | null => {
    if (!list.length) return null
    let best: { a: number; close: number[] } | null = null
    for (const a of list) {
      const close = list.filter(b => Math.abs(((b - a + Math.PI * 1.5) % Math.PI) - Math.PI / 2) < 0.2)
      if (!best || close.length > best.close.length) best = { a, close }
    }
    if (!best) return null
    // The mean of the close ones, wrapped around a.
    const m = best.close.reduce((s, b) => s + (((b - best!.a + Math.PI * 1.5) % Math.PI) - Math.PI / 2), 0) / best.close.length
    return best.a + m
  }
  const a1 = dominant(angles)
  if (a1 === null) return null
  // Guard: when all read codes lie on one line, the second direction list is empty -> return null cleanly.
  const a2 = dominant(angles.filter(b => Math.abs(((b - a1 + Math.PI * 1.5) % Math.PI) - Math.PI / 2) > 0.6))
  if (a2 === null) return null
  const u: Point2D = [Math.cos(a1) * pitch, Math.sin(a1) * pitch]
  let v: Point2D = [Math.cos(a2) * pitch, Math.sin(a2) * pitch]
  if (u[0] * v[1] - u[1] * v[0] < 0) v = [-v[0], -v[1]]
  const det = u[0] * v[1] - u[1] * v[0]
  if (!Number.isFinite(det) || Math.abs(det) < 1e-9) return null
  const toUV = (dx: number, dy: number): Point2D => [(dx * v[1] - dy * v[0]) / det, (u[0] * dy - u[1] * dx) / det]
  // Walk: each step from a placed square to one about +/-u or +/-v away.
  const mid = read.reduce<Point2D>((m, p) => [m[0] + p.x / read.length, m[1] + p.y / read.length], [0, 0])
  const start = read.reduce((b, p) => (Math.hypot(p.x - mid[0], p.y - mid[1]) < Math.hypot(b.x - mid[0], b.y - mid[1]) ? p : b))
  const placed = new Map<Square, Point2D>([[start, [0, 0]]])
  const queue: Square[] = [start]
  while (queue.length) {
    const p = queue.shift()!
    const [i, j] = placed.get(p)!
    for (const n of near(p).slice(0, 12)) {
      if (placed.has(n.q) || n.d > 1.45 * pitch) continue
      const [a, b] = toUV(n.dx, n.dy)
      const ra = Math.round(a)
      const rb = Math.round(b)
      if (Math.abs(ra) + Math.abs(rb) !== 1 || Math.abs(a - ra) > 0.25 || Math.abs(b - rb) > 0.25) continue
      placed.set(n.q, [i + ra, j + rb])
      queue.push(n.q)
    }
  }
  // Lattice -> image, refitted twice with every square on its nearest node.
  let H: Matrix3 | null = null
  let nodes = new Map<string, Square>()
  for (let pass = 0; pass < 3; pass++) {
    const pairs = [...placed].filter(([p]) => p.text)
    H = homography(
      pairs.map(([, c]) => c),
      pairs.map(([p]) => [p.x, p.y] as Point2D),
    )
    if (!H) return null
    const Hi = invert(H)
    if (!isFiniteMatrix(Hi)) return null
    nodes = new Map()
    placed.clear()
    for (const p of squares) {
      const [a, b] = apply(Hi, [p.x, p.y])
      if (!Number.isFinite(a) || !Number.isFinite(b)) continue
      const c: Point2D = [Math.round(a), Math.round(b)]
      if (Math.hypot(a - c[0], b - c[1]) > 0.3) continue
      const k = c.join(',')
      const had = nodes.get(k)
      if (had && (had.text || !p.text)) continue
      nodes.set(k, p)
      placed.set(p, c)
    }
  }
  if (!placed.size) return null
  // The longer side first (12 columns), the frame not mirrored.
  const span = (k: 0 | 1) => {
    const vals = [...placed.values()].map(c => c[k])
    return Math.max(...vals) - Math.min(...vals)
  }
  // ...and pointing right in the photo (down when the rack stands upright in it).
  const quarter = span(1) > span(0) ? 1 : 0
  const refit = (q: number) => {
    const turned = new Map<string, Square>()
    for (const [p, c] of placed) turned.set(rotate(c, q).join(','), p)
    const pairs = [...turned]
      .filter(([, p]) => p.text)
      .map(([k, p]) => [k.split(',').map(Number) as Point2D, [p.x, p.y] as Point2D] as const)
    return {
      nodes: turned,
      H: homography(
        pairs.map(([c]) => c),
        pairs.map(([, xy]) => xy),
      ),
    }
  }
  let fit = refit(quarter)
  if (!fit.H) return null
  const [x0, y0] = apply(fit.H, [0, 0])
  const [x1, y1] = apply(fit.H, [1, 0])
  if (Math.abs(x1 - x0) >= Math.abs(y1 - y0) ? x1 < x0 : y1 < y0) fit = refit(quarter + 2)
  return fit.H ? { nodes: fit.nodes, H: fit.H, pitch } : null
}
