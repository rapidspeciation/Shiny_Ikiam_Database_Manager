// Pure rack well coordinates, ID patterns, fill orders, and sequence diagnostics.
// Erasable TypeScript only (loaded natively by Node 24 via server/rack-reader.mjs).

/**
 * Rack IDs (the prefixes of the workbook's Rack_ID and Tube_N_rack columns: FluidX FK, FH, FE and Sanger's SA;
 * no tube column holds them). A code like this is the rack's, never a tube's.
 */
export const RACK_ID = /^(?:FK|FH|FE|SA)\d{8}$/

/** FluidX (Azenta) racks: their code is always beside column 12, at A12 (68-0300-21) or at H12 (68-0300-20). */
export const FLUIDX_RACK_ID = /^(?:FK|FH|FE)\d{8}$/

/** Tube IDs: two uppercase letters followed by 6 to 10 digits (excluding RACK_ID prefixes). */
export const TUBE_ID = /^[A-Z]{2}\d{6,10}$/

export const ROWS = 8
export const COLS = 12
export const ROW_LETTERS = 'ABCDEFGH'

/** The rack's corner wells. */
export const CORNER_WELLS = ['A1', 'A12', 'H1', 'H12'] as const

export type Mapping = 'm1' | 'm2'
export type CornerWell = (typeof CORNER_WELLS)[number]

/** All 96 well names, row-major (A1..A12, B1..B12, ..., H12). */
export const WELLS: readonly string[] = [...ROW_LETTERS].flatMap(l => Array.from({ length: COLS }, (_, k) => `${l}${k + 1}`))

/** Normalize a barcode or typed ID to trimmed uppercase. */
export function normalizeId(value: unknown): string {
  return value === null || value === undefined ? '' : String(value).trim().toUpperCase()
}

/** True when value is a valid tube ID and not a rack ID. */
export function isTubeId(value: unknown): boolean {
  const s = normalizeId(value)
  return TUBE_ID.test(s) && !RACK_ID.test(s)
}

/** Parse and tidy a well name (e.g. "a01" -> "A1"), or null if invalid. */
export function parseWell(value: unknown): string | null {
  const s = value === null || value === undefined ? '' : String(value).trim()
  const m = /^([A-Ha-h])\s*0?(\d{1,2})$/.exec(s)
  return m && Number(m[2]) >= 1 && Number(m[2]) <= COLS ? `${m[1].toUpperCase()}${Number(m[2])}` : null
}

/** "R3C5": a photo position in the merged frame, rows from the top, 1-based. */
export function photoName(pos: readonly [number, number]): string {
  return `R${pos[1] + 1}C${pos[0] + 1}`
}

/**
 * The two ways a photo position (frame column c 0..11, row r 0..7) can be a well, the photo being a mirror:
 * 'm1' row A at the frame's top and column 1 at its right; 'm2' row A at the bottom and column 1 at the left.
 */
export function wellOf(mapping: Mapping, c: number, r: number): string {
  return mapping === 'm1' ? `${ROW_LETTERS[r]}${COLS - c}` : `${ROW_LETTERS[ROWS - 1 - r]}${c + 1}`
}

/** A well as the rack turned 180° (the photo's other mirror): A1 <-> H12, A12 <-> H1. */
export function turnedWell(well: string): string {
  const w = parseWell(well)
  return w ? `${ROW_LETTERS[ROWS - 1 - ROW_LETTERS.indexOf(w[0])]}${COLS + 1 - Number(w.slice(1))}` : well
}

/** Of the two wells a corner of the photo can be, the one where a FluidX rack has its code: A12 or H12 (null: not a corner). */
export function fluidxCodeWell(corner: readonly [number, number]): 'A12' | 'H12' | null {
  const wells = [wellOf('m1', ...corner), wellOf('m2', ...corner)]
  return (['A12', 'H12'] as const).find(w => wells.includes(w)) ?? null
}

/** Column-major order of a rack's filling: A1, B1 ... H1, A2 ... */
export function fillOrder(well: string): number {
  return (Number(well.slice(1)) - 1) * ROWS + ROW_LETTERS.indexOf(well[0])
}

/** Row-major order of a rack's filling: A1, A2 ... A12, B1 ... */
export function rowFillOrder(well: string): number {
  return ROW_LETTERS.indexOf(well[0]) * COLS + (Number(well.slice(1)) - 1)
}

function serial(id: string | undefined | null): { prefix: string; n: number } | null {
  const m = /^([A-Z]{2})(\d{6,})$/.exec(id ?? '')
  return m ? { prefix: m[1], n: Number(m[2]) } : null
}

/**
 * How well a mapping fits pre-loaded sequential tubes: of the neighbour pairs with IDs of one series, how many
 * go +1 from a row to the next (A->B) and +8 from a column to the next. Never decides the orientation; it can only
 * keep a FluidX rack's from being taken without the person (sequenceSaysTurned, orient).
 */
export function sequenceFit(byWell: Map<string, string>): { pairs: number; fit: number } {
  let pairs = 0
  let fit = 0
  for (const [well, id] of byWell) {
    const a = serial(id)
    if (!a) continue
    const r = ROW_LETTERS.indexOf(well[0])
    const c = Number(well.slice(1))
    const neighbors: Array<[string | null, number]> = [
      [r + 1 < ROWS ? `${ROW_LETTERS[r + 1]}${c}` : null, 1],
      [c + 1 <= COLS ? `${well[0]}${c + 1}` : null, ROWS],
    ]
    for (const [other, step] of neighbors) {
      const b = other ? serial(byWell.get(other)) : null
      if (!b || b.prefix !== a.prefix || Math.abs(b.n - a.n) > 200) continue
      pairs++
      if (b.n - a.n === step) fit++
    }
  }
  return { pairs, fit }
}

/** Enough neighbour pairs (10), and nearly all of them (80 %) in sequence. */
export const strongSequence = ({ pairs, fit }: { pairs: number; fit: number }): boolean => pairs >= 10 && fit >= 0.8 * pairs

/** The tubes' IDs follow a sequence only with the rack turned 180°: strong evidence that it is the wrong way round. */
export function sequenceSaysTurned(byWell: Map<string, string>): boolean {
  if (strongSequence(sequenceFit(byWell))) return false
  return strongSequence(sequenceFit(new Map([...byWell].map(([w, id]) => [turnedWell(w), id]))))
}
