import { describe, expect, it } from 'vitest'
import {
  COLS,
  CORNER_WELLS,
  RACK_ID,
  ROW_LETTERS,
  ROWS,
  TUBE_ID,
  WELLS,
  alignFrame,
  alignReadings,
  apply,
  codeOptions,
  fillOrder,
  fitLattice,
  flipMapping,
  grayFromRgba,
  homography,
  invert,
  isTubeId,
  looksLikeDataMatrix,
  mergeReadings,
  orient,
  parseWell,
  photoName,
  placementStateOf,
  rotate,
  rowFillOrder,
  sequenceFit,
  turnedWell,
  unkey,
  wellOf,
} from '../index.ts'
import type { GrayImage, MergedRack, RackReading, Square } from '../index.ts'

describe('rack wells and fill orders', () => {
  it('defines 8x12 rack geometry and ID regexes', () => {
    expect(ROWS).toBe(8)
    expect(COLS).toBe(12)
    expect(ROW_LETTERS).toBe('ABCDEFGH')
    expect(WELLS).toHaveLength(96)
    expect(WELLS[0]).toBe('A1')
    expect(WELLS[95]).toBe('H12')
    expect(CORNER_WELLS).toEqual(['A1', 'A12', 'H1', 'H12'])

    expect(RACK_ID.test('FK00274230')).toBe(true)
    expect(RACK_ID.test('FH12345678')).toBe(true)
    expect(RACK_ID.test('FE00000001')).toBe(true)
    expect(RACK_ID.test('SA99999999')).toBe(true)
    expect(RACK_ID.test('FS50849233')).toBe(false)

    expect(TUBE_ID.test('FS50849233')).toBe(true)
    expect(isTubeId('fs50849233')).toBe(true)
    expect(isTubeId('FK00274230')).toBe(false)
    expect(isTubeId('bad')).toBe(false)
  })

  it('parses and normalizes well names', () => {
    expect(parseWell('a01')).toBe('A1')
    expect(parseWell(' H 12 ')).toBe('H12')
    expect(parseWell('c05')).toBe('C5')
    expect(parseWell('I1')).toBeNull()
    expect(parseWell('A13')).toBeNull()
    expect(parseWell('A0')).toBeNull()
  })

  it('maps bottom mirror coordinates and 180-degree turns with exact double-flip restoration', () => {
    expect(wellOf('m1', 0, 0)).toBe('A12')
    expect(wellOf('m1', 11, 0)).toBe('A1')
    expect(wellOf('m1', 0, 7)).toBe('H12')
    expect(wellOf('m1', 11, 7)).toBe('H1')

    expect(wellOf('m2', 0, 0)).toBe('H1')
    expect(wellOf('m2', 11, 0)).toBe('H12')
    expect(wellOf('m2', 0, 7)).toBe('A1')
    expect(wellOf('m2', 11, 7)).toBe('A12')

    expect(turnedWell('A1')).toBe('H12')
    expect(turnedWell('A12')).toBe('H1')
    expect(turnedWell('H1')).toBe('A12')
    expect(turnedWell('H12')).toBe('A1')
    for (const w of WELLS) {
      expect(turnedWell(turnedWell(w))).toBe(w)
    }
    expect(photoName([0, 0])).toBe('R1C1')
    expect(photoName([4, 2])).toBe('R3C5')
  })

  it('orders wells column-major (fillOrder) and row-major (rowFillOrder)', () => {
    const byCol = [...WELLS].sort((a, b) => fillOrder(a) - fillOrder(b))
    expect(byCol.slice(0, 10)).toEqual(['A1', 'B1', 'C1', 'D1', 'E1', 'F1', 'G1', 'H1', 'A2', 'B2'])
    expect(byCol[95]).toBe('H12')

    const byRow = [...WELLS].sort((a, b) => rowFillOrder(a) - rowFillOrder(b))
    expect(byRow.slice(0, 14)).toEqual(['A1', 'A2', 'A3', 'A4', 'A5', 'A6', 'A7', 'A8', 'A9', 'A10', 'A11', 'A12', 'B1', 'B2'])
    expect(byRow[95]).toBe('H12')
  })

  it('converts RGBA to BT.601 grayscale', () => {
    const rgba = new Uint8ClampedArray([255, 255, 255, 255, 0, 0, 0, 255])
    const gray = grayFromRgba(rgba, 2, 1)
    expect(gray.width).toBe(2)
    expect(gray.height).toBe(1)
    expect(gray.data[0]).toBe(255)
    expect(gray.data[1]).toBe(0)
  })
})

describe('lattice fitting and collinear non-crash', () => {
  it('returns null cleanly (no crash) when all read codes lie on a single line', () => {
    const oneRow: Square[] = Array.from({ length: 8 }, (_, i) => ({
      x: 100 + i * 50,
      y: 200,
      size: 20,
      text: `FS508492${30 + i}`,
    }))
    expect(() => fitLattice(oneRow)).not.toThrow()
    expect(fitLattice(oneRow)).toBeNull()

    const oneCol: Square[] = Array.from({ length: 8 }, (_, j) => ({
      x: 300,
      y: 80 + j * 45,
      size: 18,
      text: `FS508493${10 + j}`,
    }))
    expect(() => fitLattice(oneCol)).not.toThrow()
    expect(fitLattice(oneCol)).toBeNull()
  })

  it('fits a 2D synthetic grid accurately and handles homography round-trip', () => {
    const squares: Square[] = []
    for (let r = 0; r < 8; r++) {
      for (let c = 0; c < 12; c++) {
        squares.push({
          x: 120 + c * 60 + r * 2,
          y: 90 + r * 58 - c * 1.5,
          size: 22,
          text: `FS5084${1000 + r * 12 + c}`,
        })
      }
    }
    const fit = fitLattice(squares)
    expect(fit).not.toBeNull()
    expect(fit!.nodes.size).toBe(96)
    const H = homography(
      [[0, 0], [11, 0], [11, 7], [0, 7]],
      [[100, 50], [760, 50], [760, 470], [100, 470]],
    )
    expect(H).not.toBeNull()
    const Hi = invert(H!)
    const [u, v] = apply(Hi, apply(H!, [5, 3]))
    expect(u).toBeCloseTo(5, 5)
    expect(v).toBeCloseTo(3, 5)
    expect(rotate([2, 3], 1)).toEqual([-3, 2])
    expect(rotate([2, 3], 4)).toEqual([2, 3])
  })

  function projectPerspectiveRack(
    c: number,
    r: number,
    opts: { yawDeg: number; pitchDeg: number; focal?: number; dist?: number; pitchWorld?: number; cx?: number; cy?: number },
  ): [number, number] {
    const yaw = (opts.yawDeg * Math.PI) / 180
    const pitch = (opts.pitchDeg * Math.PI) / 180
    const f = opts.focal ?? 1500
    const dist = opts.dist ?? 1500
    const step = opts.pitchWorld ?? 100
    const x0 = (c - 5.5) * step
    const y0 = (r - 3.5) * step
    // Rotate around Y (yaw), then around X (pitch)
    const x1 = x0 * Math.cos(yaw)
    const z1 = -x0 * Math.sin(yaw)
    const y2 = y0 * Math.cos(pitch) - z1 * Math.sin(pitch)
    const z2 = y0 * Math.sin(pitch) + z1 * Math.cos(pitch) + dist
    return [(opts.cx ?? 1000) + (f * x1) / z2, (opts.cy ?? 600) + (f * y2) / z2]
  }

  it('stitches 3 disconnected clusters under 30 deg yaw + 10 deg pitch despite parallax empty-hole blobs', () => {
    const proj = { yawDeg: 30, pitchDeg: 10, focal: 1500, dist: 1500, pitchWorld: 100 }
    const occupied: Array<[number, number]> = []
    for (let r = 0; r < 8; r++) occupied.push([0, r], [1, r])
    for (let r = 4; r < 8; r++) occupied.push([2, r])
    for (let r = 0; r < 4; r++) occupied.push([7, r])
    for (let r = 0; r < 8; r++) occupied.push([8, r])
    for (let r = 2; r < 7; r++) occupied.push([11, r])

    const squares: Square[] = occupied.map(([c, r], idx) => {
      const [x, y] = projectPerspectiveRack(c, r, proj)
      return { x, y, size: 42, text: `FA2176${2668 + idx}` }
    })

    // Inject parallax-shifted unread empty-hole blobs in gaps (cols 3..6, 9..10) + edge slivers near col 7 + outside blobs.
    for (const c of [3, 4, 5, 6, 9, 10]) {
      for (let r = 0; r < 8; r++) {
        const [x, y] = projectPerspectiveRack(c - 0.35, r, proj)
        squares.push({ x, y, size: 58, text: null })
      }
    }
    for (let r = 4; r < 8; r++) {
      const [x, y] = projectPerspectiveRack(7 - 0.38, r, proj)
      squares.push({ x, y, size: 56, text: null })
    }
    // Outside-rack background blobs that must not expand span beyond 12x8.
    for (const [c, r] of [[-2, 3], [13, 4], [5, -2], [5, 9]] as const) {
      const [x, y] = projectPerspectiveRack(c, r, proj)
      squares.push({ x, y, size: 44, text: null })
    }

    const fit = fitLattice(squares)
    expect(fit).not.toBeNull()
    const readEntries = [...fit!.nodes].filter(([, sq]) => sq.text)
    expect(readEntries).toHaveLength(occupied.length)

    const coords = readEntries.map(([k]) => k.split(',').map(Number) as [number, number])
    const minX = Math.min(...coords.map(c => c[0]))
    const maxX = Math.max(...coords.map(c => c[0]))
    const minY = Math.min(...coords.map(c => c[1]))
    const maxY = Math.max(...coords.map(c => c[1]))
    expect(maxX - minX + 1).toBe(12)
    expect(maxY - minY + 1).toBe(8)

    const cols = [...new Set(coords.map(c => c[0] - minX))].sort((a, b) => a - b)
    expect(cols).toEqual([0, 1, 2, 7, 8, 11])

    // Every tube must land on its exact ground-truth (c, r) relative to the rack origin.
    const byId = new Map(readEntries.map(([k, sq]) => {
      const [i, j] = k.split(',').map(Number)
      return [sq.text!, `${i - minX},${j - minY}`]
    }))
    occupied.forEach(([c, r], idx) => {
      expect(byId.get(`FA2176${2668 + idx}`)).toBe(`${c},${r}`)
    })

    // Total lattice span (including any snapped unread squares) must never exceed 12x8.
    const allCoords = [...fit!.nodes.keys()].map(k => k.split(',').map(Number) as [number, number])
    expect(Math.max(...allCoords.map(c => c[0])) - Math.min(...allCoords.map(c => c[0])) + 1).toBeLessThanOrEqual(12)
    expect(Math.max(...allCoords.map(c => c[1])) - Math.min(...allCoords.map(c => c[1])) + 1).toBeLessThanOrEqual(8)
  })

  it('stitches a 2-column anchor across a 7-column gap under 25 deg yaw using affine extrapolation', () => {
    const proj = { yawDeg: 25, pitchDeg: 6, focal: 1500, dist: 1500, pitchWorld: 100 }
    const occupied: Array<[number, number]> = []
    for (let r = 0; r < 8; r++) occupied.push([0, r], [1, r])
    for (let r = 1; r < 7; r++) occupied.push([9, r], [10, r])

    const squares: Square[] = occupied.map(([c, r], idx) => {
      const [x, y] = projectPerspectiveRack(c, r, proj)
      return { x, y, size: 42, text: `FA2176${3000 + idx}` }
    })

    const fit = fitLattice(squares)
    expect(fit).not.toBeNull()
    const readEntries = [...fit!.nodes].filter(([, sq]) => sq.text)
    expect(readEntries).toHaveLength(occupied.length)

    const coords = readEntries.map(([k]) => k.split(',').map(Number) as [number, number])
    const minX = Math.min(...coords.map(c => c[0]))
    const maxX = Math.max(...coords.map(c => c[0]))
    const minY = Math.min(...coords.map(c => c[1]))
    const maxY = Math.max(...coords.map(c => c[1]))
    expect(maxX - minX + 1).toBe(11)
    expect(maxY - minY + 1).toBe(8)
    const cols = [...new Set(coords.map(c => c[0] - minX))].sort((a, b) => a - b)
    expect(cols).toEqual([0, 1, 9, 10])
  })

  type Cell = readonly [number, number]
  const cellsWhere = (fn: (c: number, r: number) => boolean): Cell[] =>
    Array.from({ length: 96 }, (_, k) => [k % 12, Math.floor(k / 12)] as const).filter(([c, r]) => fn(c, r))
  const idOf = ([c, r]: Cell) => `FA${21760000 + r * 12 + c}`
  const tubesAt = (cells: readonly Cell[], at: (c: number, r: number) => [number, number], size: number): Square[] =>
    cells.map(cell => {
      const [x, y] = at(...cell)
      return { x, y, size, text: idOf(cell) }
    })
  /** The tubes placed, and how many of them are not where the others say the rack is (turned and shifted, never mirrored). */
  const placement = (fit: ReturnType<typeof fitLattice>, cells: readonly Cell[]) => {
    const at = new Map(cells.map(c => [idOf(c), c]))
    const placed = [...(fit?.nodes ?? [])].filter(([, s]) => s.text).map(([k, s]) => [k.split(',').map(Number), at.get(s.text!)!] as const)
    let agree = 0
    for (const q of [0, 1, 2, 3]) {
      const votes = new Map<string, number>()
      for (const [k, cell] of placed) {
        const [i, j] = rotate(cell, q)
        const shift = `${k[0] - i},${k[1] - j}`
        votes.set(shift, (votes.get(shift) ?? 0) + 1)
      }
      agree = Math.max(agree, ...votes.values())
    }
    return { placed: placed.length, wrong: placed.length - agree }
  }
  const flat = (c: number, r: number): [number, number] => [100 + 100 * c, 100 + 100 * r]
  /** Numbers in 0..1, the same ones every run. */
  const random = (seed: number) => () => (seed = (seed * 1664525 + 1013904223) >>> 0) / 2 ** 32

  it('stitches two groups under 30 deg yaw alone, the far steps about half as long as the near ones', () => {
    const cells = cellsWhere((c, r) => c < 2 || ((c === 9 || c === 10) && r > 0 && r < 7))
    for (const yawDeg of [30, -30]) {
      const fit = fitLattice(tubesAt(cells, (c, r) => projectPerspectiveRack(c, r, { yawDeg, pitchDeg: 0 }), 42))
      expect(placement(fit, cells), `yaw ${yawDeg}`).toEqual({ placed: cells.length, wrong: 0 })
    }
  })

  it('never skews the grid of a full rack with 20 to 30 % of its tubes read', () => {
    const all = cellsWhere(() => true)
    const rnd = random(1)
    let fitted = 0
    let wrong = 0
    for (let n = 0; n < 120; n++) {
      const tilt = n % 2 ? 5 : 20
      const pose = { yawDeg: (rnd() * 2 - 1) * tilt, pitchDeg: (rnd() * 2 - 1) * tilt }
      const share = n % 4 < 2 ? 0.2 : 0.3
      const squares = tubesAt(all, (c, r) => {
        const [x, y] = projectPerspectiveRack(c, r, pose)
        return [x + (rnd() - 0.5) * 5, y + (rnd() - 0.5) * 5]
      }, 42).map(s => ({ ...s, text: rnd() < share ? s.text : null }))
      const reads = squares.filter(s => s.text).length
      // The tubes not read known to be tubes: always the right grid.
      if (reads >= 6) expect(placement(fitLattice(squares, () => true), all), `rack ${n}`).toEqual({ placed: reads, wrong: 0 })
      // Not known: the right one or none.
      const alone = fitLattice(squares)
      if (alone) fitted++
      if (alone && placement(alone, all).wrong) wrong++
    }
    expect(fitted).toBeGreaterThan(60)
    expect(wrong).toBeLessThanOrEqual(1)
  }, 30_000)

  it('gives no grid when the tubes read are all two wells apart, instead of closing the empty rows and columns', () => {
    expect(fitLattice(tubesAt(cellsWhere((c, r) => c % 2 === 0 && r % 2 === 0), flat, 38))).toBeNull()
    expect(fitLattice(tubesAt(cellsWhere(c => c % 2 === 0), flat, 38))).toBeNull()
    expect(fitLattice(tubesAt(cellsWhere((c, r) => (c + r) % 2 === 0), flat, 40))).toBeNull()
  })

  it('gives no grid for separate single columns: how many wells lie between them is not known', () => {
    expect(fitLattice(tubesAt(cellsWhere(c => c === 0 || c === 11), flat, 38))).toBeNull()
    expect(fitLattice(tubesAt(cellsWhere(c => c === 0 || c === 4 || c === 11), flat, 38))).toBeNull()
  })

  it('keeps every group of a rack with gaps when one ID is read twice, the second time in a blob beside its tube', () => {
    // Columns 12, 11 and part of 10, then 5 and 4, then 1, and the top left tube not read.
    const cells = cellsWhere((c, r) => (c < 2 && c + r > 0) || (c === 2 && r > 3) || (c === 7 && r < 4) || c === 8 || (c === 11 && r > 1 && r < 7))
    const tubes = tubesAt(cells, flat, 40)
    for (const [dx, dy] of [[-28, -55], [0, -60], [45, -40], [-5, -95]]) {
      const ghost: Square = { x: 200 + dx, y: 100 + dy, size: 40, text: idOf([1, 0]) }
      for (const squares of [[ghost, ...tubes], [...tubes, ghost]]) {
        const fit = fitLattice(squares)
        const { placed, wrong } = placement(fit, cells)
        expect({ placed, wrong }, `ghost at ${dx},${dy}`).toEqual({ placed: cells.length, wrong: 0 })
        const at = [...fit!.nodes.keys()].map(k => k.split(',').map(Number))
        expect(Math.max(...at.map(c => c[1])) - Math.min(...at.map(c => c[1]))).toBe(7)
      }
    }
  })

  it('keeps one ID read in two distinct wells (both far apart and directly adjacent) so duplicates are warned', () => {
    const full = cellsWhere(() => true)
    const far = tubesAt(full, flat, 38)
    far[95].text = far[0].text
    const farIds = [...fitLattice(far)!.nodes.values()].map(s => s.text)
    expect(farIds.filter(id => id === far[0].text)).toHaveLength(2)

    // Adjacent wells on a 6x4 rack with the exact same ID: both stay placed so duplicateIds triggers.
    const small = cellsWhere((c, r) => c < 6 && r < 4)
    const adj = tubesAt(small, flat, 38)
    adj[8].text = adj[7].text
    const adjFit = fitLattice(adj)!
    expect(adjFit.nodes.size).toBe(24)
    expect([...adjFit.nodes.values()].filter(s => s.text === adj[7].text)).toHaveLength(2)
  })
})

describe('looksLikeDataMatrix', () => {
  const makeGray = (w: number, h: number, fn: (x: number, y: number) => number): GrayImage => {
    const data = new Uint8Array(w * h)
    for (let y = 0; y < h; y++) {
      for (let x = 0; x < w; x++) data[y * w + x] = Math.max(0, Math.min(255, Math.round(fn(x, y))))
    }
    return { width: w, height: h, data }
  }

  it('rejects flat white, smooth gradient, and single-edge empty holes', () => {
    const flat = makeGray(120, 120, () => 240)
    expect(looksLikeDataMatrix(flat, { x: 60, y: 60, size: 48 }, 48)).toBe(false)

    const smooth = makeGray(120, 120, (x, y) => 170 + 0.5 * x + 0.3 * y)
    expect(looksLikeDataMatrix(smooth, { x: 60, y: 60, size: 48 }, 48)).toBe(false)

    // Single sharp vertical edge across an empty hole (high hp along X only, zero along Y)
    const singleEdge = makeGray(120, 120, x => (x < 60 ? 235 : 80))
    expect(looksLikeDataMatrix(singleEdge, { x: 60, y: 60, size: 48 }, 48)).toBe(false)
  })

  it('accepts high-frequency Data Matrix checkerboards (clean and glare-washed) and enforces refSize ratio', () => {
    const clean = makeGray(120, 120, (x, y) => {
      const mx = Math.floor((x - 36) / 3.5)
      const my = Math.floor((y - 36) / 3.5)
      return (mx + my) % 2 === 0 ? 225 : 40
    })
    expect(looksLikeDataMatrix(clean, { x: 60, y: 60, size: 48 }, 48)).toBe(true)

    // Severe specular glare pedestal (mean ~220, low module contrast ~30) still passes both axes
    const glared = makeGray(120, 120, (x, y) => {
      const mx = Math.floor((x - 36) / 3.5)
      const my = Math.floor((y - 36) / 3.5)
      return (mx + my) % 2 === 0 ? 235 : 200
    })
    expect(looksLikeDataMatrix(glared, { x: 60, y: 60, size: 58 }, 48)).toBe(true)

    // Size ratio outside [0.60, 1.55] rejected when refSize is provided
    expect(looksLikeDataMatrix(clean, { x: 60, y: 60, size: 24 }, 48)).toBe(false)
    expect(looksLikeDataMatrix(clean, { x: 60, y: 60, size: 80 }, 48)).toBe(false)
  })
})

describe('looksLikeDataMatrix on a blurred code', () => {
  /** Modules of `contrast` on a tube's dark disc, or with light on one side of them as in an empty hole. */
  const square = (contrast: number, light: boolean): GrayImage => {
    const data = new Uint8Array(160 * 160)
    for (let y = 0; y < 160; y++) {
      for (let x = 0; x < 160; x++) {
        const inside = Math.abs(x - 80) <= 24 && Math.abs(y - 80) <= 24
        const wave = Math.sin(((x - 56) * Math.PI) / 7) * Math.sin(((y - 56) * Math.PI) / 7)
        data[y * 160 + x] = inside ? 130 + contrast * wave : light && x > 80 ? 200 : 30
      }
    }
    return { width: 160, height: 160, data }
  }
  it('is a code on the dark disc of a tube, and not beside the light of an empty hole', () => {
    const sq = { x: 80, y: 80, size: 48 }
    expect(looksLikeDataMatrix(square(6, false), sq, 48)).toBe(true)
    expect(looksLikeDataMatrix(square(6, true), sq, 48)).toBe(false)
    expect(looksLikeDataMatrix(square(0, false), sq, 48)).toBe(false)
  })
})

describe('merge, orientation, and double-flip restoration', () => {
  const seqId = (c: number, r: number) => `FS${50849233 + (11 - c) * 8 + r}`
  const makeFullReading = (withCode = true): RackReading => {
    const tubes = new Map<string, string>()
    for (let c = 0; c < 12; c++) {
      for (let r = 0; r < 8; r++) tubes.set(`${c},${r}`, seqId(c, r))
    }
    return {
      tubes,
      seen: new Set(),
      rack: withCode ? { text: 'FK00274230', at: [-0.95, 0], corner: [0, 0] } : null,
      lattice: true,
    }
  }

  /** A full rack whose code is `rackId` beside a corner of the photo; its IDs in the sequence `mapping` has, or in none. */
  const coded = (rackId: string, corner: readonly [number, number], mapping: 'm1' | 'm2' | null): RackReading => {
    const tubes = new Map<string, string>()
    for (let c = 0; c < 12; c++)
      for (let r = 0; r < 8; r++) tubes.set(`${c},${r}`, mapping ? `FS${50849233 + fillOrder(wellOf(mapping, c, r))}` : `FS${63886000 + (((r * 12 + c) * 37) % 96) * 3}`)
    return { tubes, seen: new Set(), rack: { text: rackId, at: [corner[0] ? 11.95 : -0.95, corner[1]], corner: [...corner] }, lattice: true }
  }
  const at = (m: MergedRack, id: string) => wellOf(m.orientation.mapping!, ...unkey([...m.cells].find(([, v]) => v.id === id)![0]))

  it.each(['FK00274230', 'FH00274230', 'FE00274230'])('a FluidX rack (%s) is confirmed by its code at A12 or at H12, and turns to H1 or A1', rackId => {
    for (const [corner, well, turned] of [[[0, 0], 'A12', 'H1'], [[11, 7], 'A12', 'H1'], [[0, 7], 'H12', 'A1'], [[11, 0], 'H12', 'A1']] as const) {
      const m = mergeReadings([coded(rackId, corner, null)])
      expect(m.orientation, `${corner}`).toMatchObject({ rack_code_beside: well, assumed: false, problems: [], checked_by_ids: false })
      expect(placementStateOf(m.orientation)).toBe('confirmed')
      expect(wellOf(flipMapping(m.orientation.mapping!), ...m.frame!.code_corner!)).toBe(turned)
      // The person's word goes over it.
      expect(mergeReadings([coded(rackId, corner, null)], { codeAt: turned }).orientation).toMatchObject({ rack_code_beside: turned, basis: ['rack_code'], assumed: false })
    }
  })

  it('a FluidX rack whose tubes run in sequence the other way is placed by its code, but to be confirmed', () => {
    for (const [corner, well, opposite] of [[[0, 0], 'A12', 'm2'], [[0, 7], 'H12', 'm2']] as const) {
      const m = mergeReadings([coded('FK00274230', corner, opposite)])
      expect(m.orientation).toMatchObject({ rack_code_beside: well, assumed: true, checked_by_ids: false })
      expect(m.orientation.problems.join()).toMatch(/^The evidence disagrees/)
      expect(m.orientation.sequence_suggests).toBeTruthy()
      expect(placementStateOf(m.orientation)).toBe('assumed')
      // In sequence the same way, they check it.
      const agrees = mergeReadings([coded('FK00274230', corner, flipMapping(opposite))])
      expect(agrees.orientation).toMatchObject({ rack_code_beside: well, assumed: false, checked_by_ids: true, sequence_suggests: null })
      expect(at(agrees, 'FS50849233')).toBe('A1')
    }
    // Few pairs prove nothing.
    const few = coded('FK00274230', [0, 0], 'm2')
    for (const k of few.tubes.keys()) if (!['0,0', '1,0', '5,3', '5,4', '11,7'].includes(k)) few.tubes.delete(k)
    expect(mergeReadings([few]).orientation).toMatchObject({ rack_code_beside: 'A12', assumed: false })
  })

  it('tubes all near the code do not say which side of the rack is the long one: a FluidX rack is not confirmed', () => {
    const near = (keep: (c: number, r: number) => boolean) => {
      const reading = coded('FK00274230', [0, 0], null)
      for (const k of reading.tubes.keys()) if (!keep(...unkey(k))) reading.tubes.delete(k)
      return mergeReadings([reading]).orientation
    }
    // Column 12 down to F: taken for a row, the code would seem to be at H12.
    expect(near((c, r) => c === 0 && r < 6).mapping).toBeNull()
    expect(near((c, r) => c < 8 && r < 6)).toMatchObject({ rack_code_beside: 'A12', assumed: true })
    expect(near((c, r) => c < 9 && r < 6)).toMatchObject({ rack_code_beside: 'A12', assumed: false })
  })

  it('a rack filled in columns 1 to 5 keeps the long side its code proves, whatever way the photo is', () => {
    const part = (corner: readonly [number, number], keep: (c: number) => boolean, quarter: boolean) => {
      const reading = coded('FK00274230', corner, null)
      const turn = (p: readonly [number, number]) => (quarter ? rotate(p, 1) : ([...p] as [number, number]))
      const rack = reading.rack!
      return mergeReadings([{
        ...reading,
        tubes: new Map([...reading.tubes].filter(([k]) => keep(unkey(k)[0])).map(([k, id]) => [turn(unkey(k)).join(), id])),
        rack: { ...rack, at: turn(rack.at), corner: turn(rack.corner) },
      }])
    }
    const full = (corner: readonly [number, number]) => mergeReadings([coded('FK00274230', corner, null)])
    for (const quarter of [false, true])
      for (const [corner, well] of [[[0, 0], 'A12'], [[0, 7], 'H12']] as const) {
        const m = part(corner, c => c >= 7, quarter)
        expect(m.orientation, `${well} ${quarter}`).toMatchObject({ rack_code_beside: well, assumed: false, problems: [] })
        expect(m.cells.size).toBe(40)
        for (const { id } of m.cells.values()) expect(at(m, id!)).toBe(at(full(corner), id!))
        // Columns 12 to 8: every tube within reach of the code either way.
        const near = part(corner, c => c < 5, quarter)
        expect(placementStateOf(near.orientation), `near ${well} ${quarter}`).not.toBe('confirmed')
      }
  })

  it('a Sanger rack is only assumed at A12, and not placed elsewhere; a tube named and not read leaves a FluidX one to confirm', () => {
    expect(mergeReadings([coded('SA00274230', [0, 0], null)]).orientation).toMatchObject({ rack_code_beside: 'A12', assumed: true })
    expect(mergeReadings([coded('SA00274230', [0, 7], null)]).orientation.mapping).toBeNull()
    expect(mergeReadings([coded('SA00274230', [0, 0], 'm2')]).orientation.mapping).toBeNull()
    expect(mergeReadings([coded('FK00274230', [0, 0], null)], { a1Tube: 'FS11111111' }).orientation).toMatchObject({ rack_code_beside: 'A12', assumed: true })
  })

  it('distinguishes relative, assumed, and confirmed orientation and exact codeOptions', () => {
    const noCode = mergeReadings([makeFullReading(false)])
    expect(noCode.orientation.mapping).toBeNull()
    expect(placementStateOf(noCode.orientation)).toBe('relative')

    const withCode = mergeReadings([makeFullReading(true)])
    expect(withCode.orientation.mapping).toBe('m1')
    expect(withCode.orientation.assumed).toBe(false)
    expect(placementStateOf(withCode.orientation)).toBe('confirmed')
    expect(codeOptions(withCode.frame!.code_corner)).toEqual(['A12', 'H1'])
    expect(codeOptions([11, 0])).toEqual(['A1', 'H12'])

    const confirmed = mergeReadings([makeFullReading(true)], { codeAt: 'A12' })
    expect(confirmed.orientation.mapping).toBe('m1')
    expect(confirmed.orientation.assumed).toBe(false)
    expect(placementStateOf(confirmed.orientation)).toBe('confirmed')

    // Double flip restores exact well assignments.
    const m0 = confirmed.orientation.mapping!
    const m1 = flipMapping(m0)
    const m2 = flipMapping(m1)
    expect(m1).toBe('m2')
    expect(m2).toBe(m0)
    for (const [k] of confirmed.cells) {
      const [c, r] = k.split(',').map(Number)
      expect(wellOf(m2, c, r)).toBe(wellOf(m0, c, r))
      expect(wellOf(m1, c, r)).toBe(turnedWell(wellOf(m0, c, r)))
    }
  })

  it('aligns rotated frames via alignReadings and alignFrame with non-collinear check', () => {
    const r1 = makeFullReading(true)
    const r2Tubes = new Map<string, string>()
    for (const [k, id] of r1.tubes) {
      const [i, j] = k.split(',').map(Number)
      const [ri, rj] = rotate([i, j], 1)
      r2Tubes.set(`${ri + 5},${rj - 2}`, id)
    }
    const aligned = alignReadings([r1, { tubes: r2Tubes, seen: new Set(), rack: null, lattice: true }])
    expect(aligned[0]).toEqual({ turn: 0, shift: [0, 0], agree: 96 })
    expect(aligned[1]?.agree).toBe(96)

    const ref = new Map<string, string>()
    for (const [k, id] of r1.tubes) ref.set(id, k)
    const frameMatch = alignFrame(r2Tubes, ref, { minAgree: 3, requireNonCollinear: true })
    expect(frameMatch).not.toBeNull()
    expect(frameMatch!.agree).toBe(96)
    expect(frameMatch!.nonCollinear).toBe(true)

    // sequenceFit is diagnostic only
    const byWell = new Map([...r1.tubes].map(([k, id]) => [wellOf('m1', ...(k.split(',').map(Number) as [number, number])), id]))
    expect(sequenceFit(byWell)).toEqual({ pairs: 172, fit: 172 })
    const relOrient = orient(new Map([...r1.tubes].map(([k, id]) => [k, { id, photos: 1 }])), { codeCorner: null, placedEdges: true })
    expect(relOrient.mapping).toBeNull()
    expect(relOrient.sequence_suggests).toBe('R1C12')
  })
})
