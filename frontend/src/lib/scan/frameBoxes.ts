// Where each code is on the picture just read, in that picture's own pixels, so a photo kept can show what was read
// in it (components/scanner/ScanPhotoViewer.vue). Pure, DOM-free.

import { apply, invert } from '../rack/lattice.ts'
import type { LatticeFit, Point2D } from '../rack/lattice.ts'
import { move, unkey } from '../rack/merge.ts'
import type { Square } from '../rack/squares.ts'
import { COLS, ROWS, isTubeId } from '../rack/wells.ts'
import type { FrameBox } from './liveProbe.ts'
import type { DecodedBarcode } from './sample.ts'

export type FramedBox = FrameBox & { frameWidth: number; frameHeight: number }
export interface Mark {
  x: number
  y: number
  size: number
  text: string
}

/**
 * Whether a square is where the rack has a well, by the lattice fitted to the picture and the wells read so far
 * (`cells`): the reader also finds squares in glare, on a keyboard or on what lies behind the rack.
 */
export function atWell(lattice: LatticeFit, align: { turn: number; shift: Point2D }, cells: Iterable<string>): (sq: Square) => boolean {
  const back = invert(lattice.H)
  const at = [...cells].map(unkey)
  const [xs, ys] = [at.map(c => c[0]), at.map(c => c[1])]
  const fits = (v: number, all: number[], limit: number) => Math.max(v, ...all) - Math.min(v, ...all) < limit
  return sq => {
    const p = apply(back, [sq.x, sq.y])
    const node: Point2D = [Math.round(p[0]), Math.round(p[1])]
    if (Math.hypot(p[0] - node[0], p[1] - node[1]) > 0.3) return false
    const [c, r] = move(align, node)
    return fits(c, xs, COLS) && fits(r, ys, ROWS)
  }
}

export function frameBoxes(o: {
  frame: { width: number; height: number }
  squares: readonly Square[]
  /** The picture was turned before it was read: its boxes are turned back. */
  mirrored: boolean
  /** Tubes read where the lattice said there was one, with no square found there. */
  found?: readonly Mark[]
  /** Squares not read again because their tube is known from the pictures before (by where they are in the rack). */
  known?: ReadonlyMap<Square, string>
  rack?: Mark | null
  /** Which squares not read are a tube's; all of them when nothing says so. */
  isWell?: (sq: Square) => boolean
}): FrameBox[] {
  const { width, height } = o.frame
  const box = (m: { x: number; y: number; size: number }, status: FrameBox['status'], id?: string): FrameBox => {
    const x = o.mirrored ? width - 1 - m.x : m.x
    const left = Math.max(0, x - m.size / 2)
    const top = Math.max(0, m.y - m.size / 2)
    return { x: left, y: top, w: Math.min(width, x + m.size / 2) - left, h: Math.min(height, m.y + m.size / 2) - top, status, ...(id ? { id } : {}) }
  }
  const over = (a: Mark, b: Square) => Math.hypot(a.x - b.x, a.y - b.y) < Math.max(a.size, b.size) * 0.6
  const found = [...(o.found ?? [])]
  const out: FrameBox[] = []
  for (const sq of o.squares) {
    // The rack's code has one box, whichever way it was read.
    if (o.rack && (sq.text === o.rack.text || over(o.rack, sq))) continue
    const read = sq.text && isTubeId(sq.text) ? sq.text : undefined
    const known = o.known?.get(sq)
    if (read) out.push(box(sq, 'solved', read))
    else if (known) out.push({ ...box(sq, 'solved', known), cached: true })
    else if ((o.isWell?.(sq) ?? true) && !found.some(m => over(m, sq))) out.push(box(sq, 'unread'))
  }
  for (const m of found) if (!out.some(b => b.id === m.text && !b.cached)) out.push(box(m, 'solved', m.text))
  if (o.rack) out.push(box(o.rack, 'rack', o.rack.text))
  return out
}

/** A crop's pixel (the reader's answer) as a pixel of the whole picture. */
export type ToFrame = (x: number, y: number) => [number, number]

/** The box round a code read in a crop of the picture; undefined when the reader did not say where it was. */
export function boxOfCode(position: DecodedBarcode['position'], toFrame: ToFrame, frame: { width: number; height: number }, status: FrameBox['status'], id?: string): FramedBox | undefined {
  if (!position) return undefined
  const clamp = ([x, y]: Point2D): Point2D => [Math.max(0, Math.min(frame.width, x)), Math.max(0, Math.min(frame.height, y))]
  let quad: [Point2D, Point2D, Point2D, Point2D] = [
    toFrame(position.topLeft.x, position.topLeft.y),
    toFrame(position.topRight.x, position.topRight.y),
    toFrame(position.bottomRight.x, position.bottomRight.y),
    toFrame(position.bottomLeft.x, position.bottomLeft.y),
  ]
  const [tl, tr, br, bl] = quad
  const [ux, uy] = [(tr[0] - tl[0] + br[0] - bl[0]) / 2, (tr[1] - tl[1] + br[1] - bl[1]) / 2]
  const lu = Math.hypot(ux, uy)
  // How far apart the first and last lines read are, across them.
  const lv = lu && Math.abs(ux * (bl[1] - tl[1] + br[1] - tr[1]) - uy * (bl[0] - tl[0] + br[0] - tr[0])) / 2 / lu
  // Corners measured are kept as they are, however thin; a side barcode found on one single line has no height at all,
  // and gets some.
  if (lu > 1 && lv < 0.05) {
    const [cx, cy] = [(tl[0] + tr[0] + br[0] + bl[0]) / 4, (tl[1] + tr[1] + br[1] + bl[1]) / 4]
    const half = Math.max(6, lu * 0.15) / 2
    const [nx, ny] = [(-uy / lu) * half, (ux / lu) * half]
    quad = [
      [cx - ux / 2 - nx, cy - uy / 2 - ny],
      [cx + ux / 2 - nx, cy + uy / 2 - ny],
      [cx + ux / 2 + nx, cy + uy / 2 + ny],
      [cx - ux / 2 + nx, cy - uy / 2 + ny],
    ]
  }
  const clamped: [Point2D, Point2D, Point2D, Point2D] = [clamp(quad[0]), clamp(quad[1]), clamp(quad[2]), clamp(quad[3])]
  const xs = clamped.map(p => p[0])
  const ys = clamped.map(p => p[1])
  const [x0, x1] = [Math.min(...xs), Math.max(...xs)]
  const [y0, y1] = [Math.min(...ys), Math.max(...ys)]
  if (!(x1 > x0 && y1 > y0)) return undefined
  return { x: x0, y: y0, w: x1 - x0, h: y1 - y0, quad: clamped, status, ...(id ? { id } : {}), frameWidth: frame.width, frameHeight: frame.height }
}
