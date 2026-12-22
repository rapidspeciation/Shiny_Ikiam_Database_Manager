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
  mergeReadings,
  orient,
  parseWell,
  photoName,
  placementStateOf,
  rotate,
  rowFillOrder,
  sequenceFit,
  turnedWell,
  wellOf,
} from '../index.ts'
import type { RackReading, Square } from '../index.ts'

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

  it('distinguishes relative, assumed, and confirmed orientation and exact codeOptions', () => {
    const noCode = mergeReadings([makeFullReading(false)])
    expect(noCode.orientation.mapping).toBeNull()
    expect(placementStateOf(noCode.orientation)).toBe('relative')

    const withCode = mergeReadings([makeFullReading(true)])
    expect(withCode.orientation.mapping).toBe('m1')
    expect(withCode.orientation.assumed).toBe(true)
    expect(placementStateOf(withCode.orientation)).toBe('assumed')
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
