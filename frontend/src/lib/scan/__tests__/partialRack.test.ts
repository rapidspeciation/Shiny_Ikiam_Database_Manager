import { execFile } from 'node:child_process'
import { existsSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { promisify } from 'node:util'
import { prepareZXingModule, readBarcodes } from '@zxing-wasm/reader'
import { describe, expect, it } from 'vitest'
import { wellOf } from '../../rack/wells.ts'
import type { GrayImage } from '../../rack/squares.ts'
import { LiveRackSession } from '../live.ts'
import { flipGrayX } from '../sample.ts'
import type { DecodeFn, DecodeOptions, ImageDataLike } from '../sample.ts'

const REPO_ROOT = resolve(import.meta.dirname, '../../../../..')
const WORK_FIXTURES = resolve(REPO_ROOT, '.work/tube-scanner-20261222/fixtures')
const SAVED_READING_PATH = resolve(REPO_ROOT, 'tests/fixtures/rack-reading-fk00274230.json')
const PARTIAL = 'rack_partial_FK01585079.jpg'
const FULL = ['rack_bottom_1.png', 'rack_bottom_2.png', 'rack_bottom_3_partial.png', 'rack_bottom_4.png']
/** Each test runs where all of its own photos are (they are not in the repository). */
const has = (...files: string[]) => files.every(f => existsSync(resolve(WORK_FIXTURES, f)))

const execFileAsync = promisify(execFile)

async function loadRealZxing(): Promise<DecodeFn> {
  const wasmBytes = readFileSync(resolve(REPO_ROOT, 'server/vendor/zxing-wasm/reader/zxing_reader.wasm'))
  await prepareZXingModule({ overrides: { wasmBinary: wasmBytes }, fireImmediately: true })
  return async (image: ImageDataLike, options: DecodeOptions) => readBarcodes(image, options)
}

async function loadFixtureGray(filename: string, filter?: string): Promise<GrayImage> {
  const { stdout } = await execFileAsync(
    'ffmpeg',
    ['-v', 'error', '-i', resolve(WORK_FIXTURES, filename), ...(filter ? ['-vf', filter] : []), '-frames:v', '1', '-f', 'image2pipe', '-vcodec', 'pgm', '-'],
    { encoding: 'buffer', maxBuffer: 1 << 26 },
  )
  const head = stdout.subarray(0, 64).toString('latin1')
  const m = /^P5\s+(\d+)\s+(\d+)\s+(\d+)\s/.exec(head)
  if (!m) throw new Error(`Failed to parse PGM for ${filename}`)
  const width = Number(m[1])
  const height = Number(m[2])
  const start = m[0].length
  return { width, height, data: new Uint8Array(stdout.subarray(start, start + width * height)) }
}

function expectedPartialWells(): Record<string, string> {
  const wells: Record<string, string> = {}
  const rows = 'ABCDEFGH'
  const assign = (col: number, startRow: number, endRow: number, startSerial: number) => {
    let serial = startSerial
    for (let r = startRow; r <= endRow; r++) {
      wells[`${rows[r]}${col}`] = `FA${serial}`
      serial++
    }
  }
  // Ground-truth physical layout of rack_partial_FK01585079.jpg (37 FluidX tubes, FA21762668..704)
  assign(1, 2, 6, 21762668) // C1..G1
  assign(4, 0, 7, 21762673) // A4..H4
  assign(5, 0, 3, 21762681) // A5..D5
  assign(10, 4, 7, 21762685) // E10..H10
  assign(11, 0, 7, 21762689) // A11..H11
  assign(12, 0, 7, 21762697) // A12..H12
  return wells
}

describe('Partial-rack lattice & empty-hole false-positive regression', () => {
  it.skipIf(!has(PARTIAL))('solves all 37 tubes on rack_partial_FK01585079.jpg with 0 false seen wells and 0 unread boxes', async () => {
    const decode = await loadRealZxing()
    const session = new LiveRackSession(decode)
    const img = await loadFixtureGray(PARTIAL)
    const snap = await session.ingestStill(img)

    expect(snap.rackId).toBe('FK01585079')
    expect(snap.placement).toBe('confirmed')
    expect(snap.codeBeside).toBe('A12')
    expect(snap.solvedCount).toBe(37)
    expect(snap.wells).toEqual(expectedPartialWells())
    expect(snap.seenCells).toHaveLength(0)
    expect(snap.missingWells).toHaveLength(59)
    expect(snap.frameBoxes.filter(b => b.status === 'unread')).toHaveLength(0)
    expect(snap.conflicts).toHaveLength(0)
    expect(snap.duplicateIds).toHaveLength(0)
    // Nothing is left to read, so the phone need not be tilted.
    expect(snap.hint).toBe('ok')
  }, 60_000)

  it.skipIf(!has(PARTIAL))('solves the same 37 tubes frame by frame, plain and mirrored', async () => {
    const decode = await loadRealZxing()
    const img = await loadFixtureGray(PARTIAL, 'scale=1280:-2')
    for (const frame of [img, flipGrayX(img)]) {
      const session = new LiveRackSession(decode)
      let snap = await session.ingestFrame(frame)
      for (let f = 0; f < 3; f++) {
        for (const [well, id] of Object.entries(snap.wells)) expect(expectedPartialWells()[well], well).toBe(id)
        expect(snap.hint).toBe('ok')
        snap = await session.ingestFrame(frame)
      }
      expect(snap.wells).toEqual(expectedPartialWells())
      expect(snap.seenCells).toHaveLength(0)
    }
  }, 60_000)

  it.skipIf(!has(PARTIAL))('boxes tubes, not the empty holes, when the picture is too small to place the rack', async () => {
    const decode = await loadRealZxing()
    for (const filter of ['scale=800:-2', 'scale=640:360']) {
      const snap = await new LiveRackSession(decode).ingestFrame(await loadFixtureGray(PARTIAL, filter))
      expect(snap.latticeFitted).toBe(false)
      const unread = snap.frameBoxes.filter(b => b.status === 'unread')
      expect(unread.length, filter).toBeGreaterThan(30)
      // 37 tubes and the rack's own code.
      expect(unread.length, filter).toBeLessThanOrEqual(38)
      expect(snap.overlay.length, filter).toBeLessThanOrEqual(38)
    }
  }, 60_000)

  it.skipIf(!has(FULL[3]!))('puts no tube in a wrong well when few codes of a full rack are read', async () => {
    const decode = await loadRealZxing()
    const { reading } = JSON.parse(readFileSync(SAVED_READING_PATH, 'utf8'))
    const at = new Map((reading.tubes as Array<[string, string]>).map(([k, id]) => [id, k.split(',').map(Number)] as const))
    for (const filter of ['scale=1120:-2', 'scale=1600:-2,rotate=-4*PI/180']) {
      const img = await loadFixtureGray(FULL[3]!, filter)
      const session = new LiveRackSession(decode)
      for (let f = 0; f < 4; f++) {
        const snap = await session.ingestFrame(img)
        const cells = Object.entries(snap.frameCells).flatMap(([k, id]) => (at.has(id) ? [[k.split(',').map(Number), at.get(id)!] as const] : []))
        expect(cells.length).toBeGreaterThan(10)
        // The photo is upright, or upside down, beside the saved reading.
        const agree = [1, -1].map(q => {
          const shifts = cells.map(([k, c]) => `${k[0]! - q * c[0]!},${k[1]! - q * c[1]!}`)
          return Math.max(...shifts.map(s => shifts.filter(t => t === s).length))
        })
        expect(Math.max(...agree), `${filter}, frame ${f + 1}`).toBe(cells.length)
        expect(snap.conflicts).toHaveLength(0)
        expect(snap.duplicateIds).toHaveLength(0)
      }
    }
  }, 60_000)

  it.skipIf(!has(PARTIAL))('is read the same by the server: as it is, mirrored, and with the A12 tube not read', async () => {
    const path = resolve(REPO_ROOT, 'server/rack-reader.mjs')
    const server = await import(/* @vite-ignore */ path)
    const img = await loadFixtureGray(PARTIAL)
    expect([img.width, img.height]).toEqual([2000, 1125])
    const hidden = { ...img, data: Uint8Array.from(img.data) }
    for (let y = 145; y <= 205; y++) hidden.data.fill(40, y * img.width + 185, y * img.width + 252)
    for (const [name, photo] of Object.entries({ plain: img, mirrored: flipGrayX(img), hidden })) {
      const reading = await server.readOne(photo)
      expect(reading.rack?.text, name).toBe('FK01585079')
      const merged = server.mergeReadings([reading])
      expect(merged.orientation, name).toMatchObject({ rack_code_beside: 'A12', assumed: false })
      const wells = Object.fromEntries(
        [...merged.cells].flatMap(([k, cell]) => (cell.id ? [[wellOf(merged.orientation.mapping, ...(k.split(',').map(Number) as [number, number])), cell.id]] : [])),
      )
      const { A12, ...others } = expectedPartialWells()
      expect(wells, name).toEqual(name === 'hidden' ? others : { A12, ...others })
      expect(reading.seen.size, name).toBe(0)
    }
  }, 120_000)

  it.skipIf(!has(...FULL))('keeps real glare-washed unread tubes in seen on rack_bottom_1/2 and matches all 94 reference wells', async () => {
    const decode = await loadRealZxing()
    const img1 = await loadFixtureGray('rack_bottom_1.png')
    const img2 = await loadFixtureGray('rack_bottom_2.png')
    const img3 = await loadFixtureGray('rack_bottom_3_partial.png')
    const img4 = await loadFixtureGray('rack_bottom_4.png')

    const saved = JSON.parse(readFileSync(SAVED_READING_PATH, 'utf8')).reading
    const loX = saved.extent.lo[0] as number
    const loY = saved.extent.lo[1] as number
    const refByWell = new Map<string, string>()
    for (const [k, id] of saved.tubes as Array<[string, string]>) {
      const [i, j] = k.split(',').map(Number)
      refByWell.set(wellOf('m1', i - loX, j - loY), id)
    }

    // Individual stills on rack_bottom_1 and rack_bottom_2 preserve real glared tubes in seen + unread boxes
    for (const img of [img1, img2]) {
      const single = await new LiveRackSession(decode).ingestStill(img)
      expect(single.rackId).toBe('FK00274230')
      expect(single.seenCells.length).toBeGreaterThan(0)
      expect(single.frameBoxes.filter(b => b.status === 'unread').length).toBeGreaterThan(0)
      expect(single.conflicts).toHaveLength(0)
      for (const [well, id] of Object.entries(single.wells)) {
        const expected = refByWell.get(well)
        if (expected) expect(id, `mismatch at ${well}`).toBe(expected)
      }
    }

    // Multi-frame session across all 4 rack fixtures solves 96/96 and matches 94/94 reference wells with 0 conflicts
    const session = new LiveRackSession(decode)
    for (const img of [img1, img2, img3, img4]) await session.ingestFrame(img)
    let merged = session.snapshot()
    if (merged.solvedCount < 96) merged = await session.deepPass(img1)

    expect(merged.rackId).toBe('FK00274230')
    expect(merged.solvedCount).toBe(96)
    expect(merged.conflicts).toHaveLength(0)
    expect(merged.duplicateIds).toHaveLength(0)

    let matched = 0
    for (const [well, id] of refByWell) {
      expect(merged.wells[well], `mismatch at ${well}`).toBe(id)
      matched++
    }
    expect(matched).toBe(94)
  }, 90_000)
})
