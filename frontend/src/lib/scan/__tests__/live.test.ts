import { execFile } from 'node:child_process'
import { existsSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { promisify } from 'node:util'
import { prepareZXingModule, readBarcodes } from '@zxing-wasm/reader'
import { describe, expect, it } from 'vitest'
import { wellOf } from '../../rack/wells.ts'
import type { GrayImage } from '../../rack/squares.ts'
import { boxOfCode, frameBoxes } from '../frameBoxes.ts'
import { LiveRackSession } from '../live.ts'
import type { FrameBox, LiveRackSnapshot } from '../live.ts'
import type { DecodeFn, DecodedBarcode, DecodeOptions, ImageDataLike } from '../sample.ts'
import { estimateBarcodeOrientations, flipGrayX, rotateGray90 } from '../sample.ts'
import { SingleTubeDecoder } from '../single.ts'
import { ScanWorkerClient } from '../workerClient.ts'
import type { WorkerLike } from '../workerClient.ts'
import type { WorkerRequest, WorkerResponse } from '../worker.ts'

const REPO_ROOT = resolve(import.meta.dirname, '../../../../..')
const WORK_FIXTURES = resolve(REPO_ROOT, '.work/tube-scanner-20261222/fixtures')
const SAVED_READING_PATH = resolve(REPO_ROOT, 'tests/fixtures/rack-reading-fk00274230.json')
const HAS_WORK_FIXTURES = existsSync(resolve(WORK_FIXTURES, 'rack_bottom_1.png'))

const inside = (b: FrameBox, frame: { width: number; height: number }) =>
  b.w > 0 && b.h > 0 && b.x >= 0 && b.y >= 0 && b.x + b.w <= frame.width && b.y + b.h <= frame.height
const centre = (b: FrameBox) => [b.x + b.w / 2, b.y + b.h / 2] as const

async function loadRealZxing(): Promise<DecodeFn> {
  const wasmBytes = readFileSync(resolve(REPO_ROOT, 'server/vendor/zxing-wasm/reader/zxing_reader.wasm'))
  await prepareZXingModule({ overrides: { wasmBinary: wasmBytes }, fireImmediately: true })
  return async (image: ImageDataLike, options: DecodeOptions) => readBarcodes(image, options)
}

function rotateDeg(img: GrayImage, deg: number): GrayImage {
  const { width: w, height: h, data } = img
  const out = new Uint8Array(w * h)
  const rad = (deg * Math.PI) / 180
  const [cos, sin] = [Math.cos(rad), Math.sin(rad)]
  const [cx, cy] = [w / 2, h / 2]
  for (let y = 0; y < h; y++) {
    for (let x = 0; x < w; x++) {
      const sx = cx + (x - cx) * cos + (y - cy) * sin
      const sy = cy - (x - cx) * sin + (y - cy) * cos
      const ix = Math.floor(sx)
      const iy = Math.floor(sy)
      if (ix < 0 || iy < 0 || ix >= w - 1 || iy >= h - 1) {
        out[y * w + x] = 40
        continue
      }
      const [tx, ty] = [sx - ix, sy - iy]
      const o = iy * w + ix
      const a = data[o]! + (data[o + 1]! - data[o]!) * tx
      const b = data[o + w]! + (data[o + w + 1]! - data[o + w]!) * tx
      out[y * w + x] = Math.round(a + (b - a) * ty)
    }
  }
  return { width: w, height: h, data: out }
}

/** FS50849233 in Code 128, as bar and space widths in modules: start B, F, S, code C, 50, 84, 92, 33, checksum, stop. */
const CODE128 = ['211214', '132311', '213113', '113141', '231131', '124112', '111143', '111323', '214121', '2331112']

/** A picture of `CODE128` at a tilt, `length` px long, a fifth of that high, on a white label on a dark table. */
function tiltedCode(width: number, height: number, length: number, deg: number): GrayImage {
  const dark: boolean[] = []
  for (const symbol of CODE128) for (const [k, n] of [...symbol].entries()) for (let i = 0; i < +n; i++) dark.push(k % 2 === 0)
  const module = length / dark.length
  const rad = (deg * Math.PI) / 180
  const [cos, sin] = [Math.cos(rad), Math.sin(rad)]
  const data = new Uint8Array(width * height).fill(60)
  const reach = Math.ceil(length * 0.7)
  for (let y = height / 2 - reach; y < height / 2 + reach; y++) {
    for (let x = width / 2 - reach; x < width / 2 + reach; x++) {
      if (x < 0 || y < 0 || x >= width || y >= height) continue
      let sum = 0
      for (let s = 0; s < 16; s++) {
        const [dx, dy] = [x + ((s & 3) - 1.5) / 4 - width / 2, y + ((s >> 2) - 1.5) / 4 - height / 2]
        const [u, v] = [dx * cos + dy * sin, dy * cos - dx * sin]
        if (Math.abs(u) > length / 2 + 10 * module || Math.abs(v) > length / 10) sum += 60
        else sum += dark[Math.floor((u + length / 2) / module)] ? 35 : 215
      }
      data[y * width + x] = sum / 16
    }
  }
  return { width, height, data }
}

/** Degrees between a quad's top side and a barcode's tilt; a barcode read backwards has the same tilt. */
function tiltError(quad: NonNullable<FrameBox['quad']>, deg: number): number {
  const [tl, tr] = quad
  const off = (((Math.atan2(tr[1] - tl[1], tr[0] - tl[0]) * 180) / Math.PI - deg) % 180 + 180) % 180
  return Math.min(off, 180 - off)
}

/** The five tries a photo gets (useScanner.ts, readSingle), after `before` frames with nothing on them. */
async function readPhoto(decode: DecodeFn, photo: GrayImage, before = 0) {
  const decoder = new SingleTubeDecoder(decode)
  const blank: GrayImage = { width: 64, height: 64, data: new Uint8Array(64 * 64).fill(128) }
  for (let k = 0; k < before; k++) await decoder.decodeFrame(blank)
  for (let k = 0; k < 5; k++) {
    const res = await decoder.decodeFrame(photo)
    if (res.status === 'accepted') return res
  }
  return null
}

describe('boxes on the picture read', () => {
  const frame = { width: 400, height: 200 }
  it('a tube read, one hidden by glare, one known from before, one with no square and the rack code: one box each', () => {
    const [read, glare, known, code] = [
      { x: 100, y: 100, size: 20, text: 'FS50849233' },
      { x: 150, y: 100, size: 20, text: null },
      { x: 200, y: 100, size: 20 },
      { x: 50, y: 100, size: 20, text: null },
    ]
    const found = [{ x: 250, y: 100, size: 20, text: 'FS50849241' }]
    const rack = { x: 51, y: 100, size: 20, text: 'FK00274230' }
    const o = { frame, squares: [read, glare, known, code], found, known: new Map([[known, 'FS50849240']]), rack }
    const out = frameBoxes({ ...o, mirrored: false })
    expect(out.map(b => [b.status, b.id])).toEqual([['solved', 'FS50849233'], ['unread', undefined], ['solved', 'FS50849240'], ['solved', 'FS50849241'], ['rack', 'FK00274230']])
    // The one known from before was not read in this picture, and its box says so.
    expect(out.map(b => !!b.cached)).toEqual([false, false, true, false, false])
    // Read here somewhere else, a tube has its own box, whatever was known before.
    const moved = frameBoxes({ ...o, found: [{ ...found[0]!, text: 'FS50849240' }], mirrored: false }).filter(b => b.id === 'FS50849240')
    expect(moved.map(b => !!b.cached)).toEqual([true, false])
    expect(out[0]).toMatchObject({ x: 90, y: 90, w: 20, h: 20 })
    // Read turned round: the boxes are where they are on the picture itself.
    expect(frameBoxes({ ...o, mirrored: true })[0]).toMatchObject({ x: 289, y: 90, w: 20, h: 20 })
  })
  it('a square at the edge is cut there, and a line of a side barcode has some height', () => {
    expect(frameBoxes({ frame, squares: [{ x: 5, y: 195, size: 20 }], mirrored: false })[0]).toMatchObject({ x: 0, y: 185, w: 15, h: 15 })
    const at = (x: number, y: number) => ({ x, y })
    const box = boxOfCode({ topLeft: at(100, 50), topRight: at(200, 50), bottomLeft: at(100, 50), bottomRight: at(200, 50) }, (x, y) => [x, y], frame, 'solved', 'FS50849233')!
    expect(box).toMatchObject({ x: 100, w: 100, h: 15, frameWidth: 400, frameHeight: 200 })
    expect(centre(box)[1]).toBe(50)
    expect(boxOfCode(undefined, (x, y) => [x, y], frame, 'solved')).toBeUndefined()
  })
  it('keeps the four corners measured, and gives height only to a single line, across its tilt', () => {
    const at = (x: number, y: number) => ({ x, y })
    // The corners the reader gave for the real side tube, in a strip four times as wide.
    const measured = { topLeft: at(862, 39), topRight: at(1321, 39), bottomRight: at(1321, 55), bottomLeft: at(859, 55) }
    const box = boxOfCode(measured, (x, y) => [x / 4 - 100, y + 60], frame, 'solved')!
    expect(box.quad).toEqual([[115.5, 99], [230.25, 99], [230.25, 115], [114.75, 115]])
    expect(box).toMatchObject({ x: 114.75, y: 99, w: 115.5, h: 16 })

    // The same corners in a strip leveled from 30 degrees: turned, not redrawn.
    const [cos, sin] = [Math.cos(Math.PI / 6), Math.sin(Math.PI / 6)]
    const turned = (x: number, y: number): [number, number] => [100 + x * cos - y * sin, 40 + x * sin + y * cos]
    const thin = { topLeft: at(0, 0), topRight: at(100, 0), bottomRight: at(101, 3), bottomLeft: at(-1, 3) }
    expect(boxOfCode(thin, turned, frame, 'solved')!.quad).toEqual([turned(0, 0), turned(100, 0), turned(101, 3), turned(-1, 3)])

    // Lines measured less than two pixels apart are measured all the same.
    for (const high of [0.5, 1]) {
      const strip = { topLeft: at(0, 0), topRight: at(100, 0), bottomRight: at(100, high), bottomLeft: at(0, high) }
      expect(boxOfCode(strip, turned, frame, 'solved')!.quad, `${high} px`).toEqual([turned(0, 0), turned(100, 0), turned(100, high), turned(0, high)])
    }

    // One line only, also with its ends askew along it: 15 high, across the tilt.
    for (const slip of [0, 4]) {
      const line = { topLeft: at(0, 0), topRight: at(100, 0), bottomRight: at(100 + slip, 0), bottomLeft: at(slip, 0) }
      const quad = boxOfCode(line, turned, frame, 'solved')!.quad!
      const want = [turned(slip / 2, -7.5), turned(100 + slip / 2, -7.5), turned(100 + slip / 2, 7.5), turned(slip / 2, 7.5)]
      for (const [k, p] of quad.entries()) for (const c of [0, 1] as const) expect(p[c]).toBeCloseTo(want[k]![c], 6)
    }
  })
})

describe('SingleTubeDecoder (synthetic)', () => {
  const blankFrame: GrayImage = { width: 200, height: 120, data: new Uint8Array(200 * 120) }

  it('accepts bottom Data Matrix on 1 valid read and rejects rack IDs as tube IDs', async () => {
    const queue: Array<DecodedBarcode[]> = [
      [{ text: 'FS50849233', isValid: true, format: 'DataMatrix' }],
      [{ text: 'FK00274230', isValid: true, format: 'DataMatrix' }],
    ]
    const decode: DecodeFn = async (_img, opts) => (opts.formats.includes('DataMatrix') ? (queue.shift() ?? []) : [])
    const dec = new SingleTubeDecoder(decode)

    const first = await dec.decodeFrame(blankFrame)
    expect(first.status).toBe('accepted')
    expect(first.tubeId).toBe('FS50849233')
    expect(first.source).toBe('bottom')

    const second = await dec.decodeFrame(blankFrame)
    expect(second.status).toBe('rack')
    expect(second.tubeId).toBeNull()
    expect(second.rackCode).toBe('FK00274230')
  })

  it('requires 2 consecutive agreeing frames for side Code 128 and rejects mismatches/rack IDs', async () => {
    let sideValue: string | null = 'FS50849233'
    const decode: DecodeFn = async (_img, opts) => {
      if (!opts.formats.includes('Code128') || !sideValue) return []
      return [{ text: sideValue, isValid: true, format: 'Code128' }]
    }
    const dec = new SingleTubeDecoder(decode)

    const f1 = await dec.decodeFrame(blankFrame)
    expect(f1.status).toBe('candidate')
    expect(f1.tubeId).toBeNull()
    expect(f1.candidateId).toBe('FS50849233')

    // Different ID resets agreement
    sideValue = 'FS50849299'
    const f2 = await dec.decodeFrame(blankFrame)
    expect(f2.status).toBe('candidate')
    expect(f2.tubeId).toBeNull()
    expect(f2.candidateId).toBe('FS50849299')

    // Second consecutive matching frame accepts
    const f3 = await dec.decodeFrame(blankFrame)
    expect(f3.status).toBe('accepted')
    expect(f3.tubeId).toBe('FS50849299')
    expect(f3.source).toBe('side')

    // Rack code on side is emitted as rack, never tubeId
    sideValue = 'FK00274230'
    const f4 = await dec.decodeFrame(blankFrame)
    expect(f4.status).toBe('rack')
    expect(f4.tubeId).toBeNull()
    expect(f4.rackCode).toBe('FK00274230')
  })

  it('looks again where a side barcode was read, and lets two frames without it pass', async () => {
    // Only the strip of the picture turned 90 degrees (24 px wide instead of 24 px high) has the code.
    let blurred = false
    const decode: DecodeFn = async (img, opts) =>
      opts.formats.includes('Code128') && !blurred && img.width === 60 * 4 ? [{ text: 'FS50849233', isValid: true, format: 'Code128' }] : []
    const read = async (frames: string) => {
      const dec = new SingleTubeDecoder(decode)
      const out: string[] = []
      for (const f of frames) {
        blurred = f === 'x'
        out.push((await dec.decodeFrame(blankFrame)).status)
      }
      return out
    }
    expect(await read('oooo')).toEqual(['none', 'candidate', 'accepted', 'none'])
    expect(await read('ooxxo')).toEqual(['none', 'candidate', 'none', 'none', 'accepted'])
    // Three without it: it starts again (next upright turn is idx 5 = 1 mod 4).
    expect(await read('ooxxxoo').then(s => s.slice(5))).toEqual(['candidate', 'accepted'])
  })
})

describe('tilted side barcodes (drawn here, read by the real reader)', () => {
  it.each([
    [1280, 720, 220],
    [2560, 1920, 220],
    [2560, 1920, 280],
  ])('reads any tilt on a %ix%i picture, the code %i px long, and outlines it at that tilt', async (width, height, length) => {
    const decode = await loadRealZxing()
    for (const deg of [20, 45, 70, 135]) {
      const photo = tiltedCode(width, height, length, deg)
      const [peak] = estimateBarcodeOrientations(photo)
      expect(Math.abs((((peak!.angle * 180) / Math.PI - deg + 270) % 180) - 90), `tilt found at ${deg} deg`).toBeLessThan(2)
      const read = await readPhoto(decode, photo)
      expect(read?.tubeId, `${deg} deg`).toBe('FS50849233')
      expect(tiltError(read!.box!.quad!, deg), `outline at ${deg} deg`).toBeLessThan(4)
      const [x, y] = centre(read!.box!)
      expect(Math.hypot(x - width / 2, y - height / 2), `centre at ${deg} deg`).toBeLessThan(length * 0.1)
    }
  }, 30_000)
})

describe('LiveRackSession orientation & state machine (synthetic)', () => {
  it('tracks relative -> confirmed by a FluidX code (assumed with a Sanger one), exact double-flip restoration, and skips corroborated wells', async () => {
    const width = 960
    const height = 640
    const data = new Uint8Array(width * height)
    data.fill(20)
    const pitch = 64
    const ox = 130
    const oy = 96
    // Draw each cell as a bright 28x28 square with a 2px dark guide frame inside and 7 wide 3x8 dark/bright bars
    for (let r = 0; r < 8; r++) {
      for (let c = 0; c < 12; c++) {
        const cx = ox + c * pitch
        const cy = oy + r * pitch
        for (let dy = -14; dy <= 14; dy++) {
          for (let dx = -14; dx <= 14; dx++) data[(cy + dy) * width + (cx + dx)] = 235
        }
        const code = r * 12 + c + 1
        // Top & bottom finder bars at y = cy - 6 and y = cy + 6 to anchor scale regardless of recipe halfScale
        for (let dx = -10; dx <= 10; dx++) {
          data[(cy - 7) * width + (cx + dx)] = 40
          data[(cy + 7) * width + (cx + dx)] = 40
        }
        for (let b = 0; b < 7; b++) {
          if ((code >> b) & 1) {
            const bx = cx - 9 + b * 3
            for (let dy = -3; dy <= 3; dy++) {
              data[(cy + dy) * width + bx] = 30
              data[(cy + dy) * width + bx + 1] = 30
            }
          }
        }
      }
    }
    // Exterior rack marker at (ox - pitch * 0.95, oy) encoded as code 127 (all 7 bits set)
    const rackX = ox - Math.round(pitch * 0.95)
    const rackY = oy
    for (let dy = -14; dy <= 14; dy++) for (let dx = -14; dx <= 14; dx++) data[(rackY + dy) * width + (rackX + dx)] = 190
    for (let b = 0; b < 7; b++) {
      const bx = rackX - 9 + b * 3
      for (let dy = -3; dy <= 3; dy++) {
        data[(rackY + dy) * width + bx] = 10
        data[(rackY + dy) * width + bx + 1] = 10
      }
    }
    const img: GrayImage = { width, height, data }
    let decodeCalls = 0
    let emitRackCode = false
    let rackCode = 'FK00274230'
    const decoded = new Set<string>()

    const decode: DecodeFn = async (crop: ImageDataLike, _opts: DecodeOptions) => {
      decodeCalls++
      const cx = Math.floor(crop.width / 2)
      const cy = Math.floor(crop.height / 2)
      // Locate top & bottom edges of the bright square (dy = -14..+14) along x = cx
      let topY = -1
      let botY = -1
      for (let y = 2; y < cy; y++) {
        if (crop.data[(y * crop.width + cx) * 4] > 140) {
          topY = y
          break
        }
      }
      for (let y = crop.height - 3; y > cy; y--) {
        if (crop.data[(y * crop.width + cx) * 4] > 140) {
          botY = y
          break
        }
      }
      if (topY < 0 || botY < 0 || botY - topY < 40) return []
      // Bright square spans 28 source px vertically
      const pxPerSrc = (botY - topY) / 28
      const midY = Math.round((topY + botY) / 2)
      let code = 0
      for (let b = 0; b < 7; b++) {
        const sx = Math.round(cx + (-9 + b * 3 + 0.5) * pxPerSrc)
        let sum = 0
        for (let dx = -1; dx <= 1; dx++) sum += crop.data[(midY * crop.width + Math.max(0, Math.min(crop.width - 1, sx + dx))) * 4]
        if (sum / 3 < 130) code |= 1 << b
      }
      if (code === 127) return emitRackCode ? [{ text: rackCode, isValid: true }] : []
      if (code >= 1 && code <= 96) {
        const k = code - 1
        const r = Math.floor(k / 12)
        const c = k % 12
        const id = `FS${50849233 + (11 - c) * 8 + r}`
        decoded.add(id)
        return [{ text: id, isValid: true }]
      }
      return []
    }

    const session = new LiveRackSession(decode)
    // Frame 1 without rack code -> relative state, no A1..H12 labels!
    const snap1 = await session.ingestFrame(img)
    expect(snap1.latticeFitted).toBe(true)
    expect(snap1.placement).toBe('relative')
    expect(snap1.mapping).toBeNull()
    expect(Object.keys(snap1.wells)).toHaveLength(0)
    expect(snap1.solvedCount).toBeGreaterThanOrEqual(90)

    expect([snap1.frameWidth, snap1.frameHeight]).toEqual([width, height])
    expect(snap1.frameBoxes.filter(b => b.status === 'solved').length).toBeGreaterThanOrEqual(90)
    expect(snap1.frameBoxes.some(b => b.cached)).toBe(false)

    // Frame 2 with rack code -> confirmed A12, codeOptions ['A12', 'H1']
    emitRackCode = true
    const snap2 = await session.ingestFrame(img)
    expect(snap2.framesAligned).toBe(2)
    expect(snap2.rackId).toBe('FK00274230')
    expect(snap2.placement).toBe('confirmed')
    expect(snap2.codeBeside).toBe('A12')
    expect(snap2.codeOptions).toEqual(['A12', 'H1'])
    expect(snap2.wells.A1).toBe('FS50849233')

    // Frame 3: corroborated wells are skipped, so decode calls drop drastically!
    const callsBefore = decodeCalls
    decoded.clear()
    const snap3 = await session.ingestFrame(img)
    const callsFrame3 = decodeCalls - callsBefore
    expect(snap3.framesAligned).toBe(3)
    expect(callsFrame3).toBeLessThan(40)
    // The wells skipped are not said to be unread: their tubes are known.
    expect(snap3.frameBoxes.filter(b => b.status === 'unread')).toHaveLength(0)
    // Nor to be read in this picture: only those the reader did read in it are.
    const [cached, fresh] = [true, false].map(was => snap3.frameBoxes.filter(b => b.status === 'solved' && !!b.cached === was).map(b => b.id!))
    expect(fresh!.sort()).toEqual([...decoded].sort())
    expect(cached!.length).toBeGreaterThan(50)
    expect(cached!.some(id => decoded.has(id))).toBe(false)
    const a1 = snap3.frameBoxes.find(b => b.id === 'FS50849233')!
    expect(Math.abs(centre(a1)[0] - (ox + 11 * pitch))).toBeLessThan(4)
    expect(Math.abs(centre(a1)[1] - oy)).toBeLessThan(4)

    // Turned without confirming first, and back.
    expect(session.flipOrientation()).toMatchObject({ placement: 'confirmed', codeBeside: 'H1' })
    expect(session.flipOrientation()).toMatchObject({ placement: 'confirmed', codeBeside: 'A12' })
    // The same rack with a Sanger code: the person's to confirm.
    rackCode = 'SA00274230'
    const sanger = new LiveRackSession(decode)
    expect(await sanger.ingestFrame(img)).toMatchObject({ rackId: 'SA00274230', placement: 'assumed', codeBeside: 'A12' })
    expect(sanger.confirmOrientation().placement).toBe('confirmed')
    rackCode = 'FK00274230'

    // Only columns 1 to 5 filled: taller than wide in the picture, but the code says which side is the long one.
    const part: GrayImage = { width, height, data: data.slice() }
    for (let y = 0; y < height; y++) part.data.fill(20, y * width + ox - 20, y * width + ox + 6 * pitch + 20)
    const partly = await new LiveRackSession(decode).ingestFrame(part)
    expect(partly).toMatchObject({ rackId: 'FK00274230', placement: 'confirmed', codeBeside: 'A12', solvedCount: 40 })
    expect(partly.wells).toMatchObject({ A1: 'FS50849233', H1: 'FS50849240', H5: 'FS50849272' })

    // Confirm & setCornerTube validation
    const confirmed = session.confirmOrientation()
    expect(confirmed.placement).toBe('confirmed')
    const badCorner = session.setCornerTube('A1', 'FS99999999')
    expect(badCorner.ok).toBe(false)
    const goodCorner = session.setCornerTube('A1', 'FS50849233')
    expect(goodCorner.ok).toBe(true)
    expect(goodCorner.snapshot.wells.A1).toBe('FS50849233')

    // Flip twice restores exact wells and locks confirmed orientation
    const flipped = session.flipOrientation()
    expect(flipped.placement).toBe('confirmed')
    expect(flipped.codeBeside).toBe('H1')
    expect(flipped.wells.H12).toBe('FS50849233')

    const restored = session.flipOrientation()
    expect(restored.placement).toBe('confirmed')
    expect(restored.codeBeside).toBe('A12')
    expect(restored.wells.A1).toBe('FS50849233')
    expect(restored.wells).toEqual(snap2.wells)

    // Reset clears everything
    session.reset()
    const empty = session.snapshot()
    expect(empty.solvedCount).toBe(0)
    expect(empty.placement).toBe('relative')
    expect(empty.rackId).toBeNull()
    expect(empty.frameBoxes).toEqual([])
  })
})

describe('ScanWorkerClient backpressure and epoch cancellation', () => {
  it('enforces 1-frame-in-flight backpressure and drops stale epoch frames', async () => {
    const posted: WorkerRequest[] = []
    let listener: ((ev: MessageEvent<WorkerResponse>) => void) | null = null
    let terminated = false

    const fakeWorker: WorkerLike = {
      postMessage(msg: unknown) {
        posted.push(msg as WorkerRequest)
      },
      terminate() {
        terminated = true
      },
      addEventListener(type, fn) {
        if (type === 'message') listener = fn as (ev: MessageEvent<WorkerResponse>) => void
      },
      removeEventListener() {
        listener = null
      },
    }

    const client = new ScanWorkerClient(() => fakeWorker)
    const initP = client.init()
    expect(posted[0].type).toBe('init')
    listener!({ data: { id: posted[0].id, type: 'ready', ok: true } } as MessageEvent<WorkerResponse>)
    await initP

    // Send frame 1 (in flight)
    const frame1P = client.sendFrame('single', { gray: { width: 4, height: 4, data: new ArrayBuffer(16) } })
    expect(client.isBusy).toBe(true)

    // Concurrent frame 2 must be dropped immediately without posting to worker
    let closed = false
    const fakeBitmap = {
      width: 4,
      height: 4,
      close() {
        closed = true
      },
    } as unknown as ImageBitmap
    const dropped = await client.sendFrame('single', { image: fakeBitmap })
    expect(dropped).toBeNull()
    expect(closed).toBe(true)
    expect(posted).toHaveLength(2)

    // Bump epoch while frame 1 is still in flight -> frame 1 reply resolves as dropped
    const req1 = posted[1] as Extract<WorkerRequest, { type: 'frame' }>
    client.bumpEpoch()
    listener!({
      data: {
        id: req1.id,
        type: 'single',
        epoch: req1.epoch,
        frameId: req1.frameId,
        elapsedMs: 1,
        result: { status: 'accepted', tubeId: 'FS50849233', candidateId: 'FS50849233', rackCode: null, source: 'bottom', isMirrored: false, hint: 'ok' },
      },
    } as MessageEvent<WorkerResponse>)
    const res1 = await frame1P
    expect(res1?.type).toBe('dropped')
    expect(client.isBusy).toBe(false)

    client.terminate()
    expect(terminated).toBe(true)
  })
})

describe.skipIf(!HAS_WORK_FIXTURES)('Real-fixture regression (FK00274230 + FS50849233)', () => {
  const execFileAsync = promisify(execFile)

  async function loadPngGray(filename: string): Promise<GrayImage> {
    const { stdout } = await execFileAsync(
      'ffmpeg',
      ['-v', 'error', '-i', resolve(WORK_FIXTURES, filename), '-frames:v', '1', '-f', 'image2pipe', '-vcodec', 'pgm', '-'],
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

  it('recovers 96/96 wells and FK00274230 across the 4 rack fixtures matching 94/94 saved wells with 0 conflicts', async () => {
    const decode = await loadRealZxing()
    const session = new LiveRackSession(decode)
    const files = ['rack_bottom_1.png', 'rack_bottom_2.png', 'rack_bottom_3_partial.png', 'rack_bottom_4.png']
    let snap = session.snapshot()
    const shots: LiveRackSnapshot[] = []
    for (const f of files) {
      snap = await session.ingestFrame(await loadPngGray(f))
      shots.push(snap)
    }
    if (snap.solvedCount < 96) {
      snap = await session.deepPass(await loadPngGray('rack_bottom_1.png'))
    }

    expect(snap.rackId).toBe('FK00274230')
    expect(snap.placement).toBe('confirmed')
    expect(snap.codeBeside).toBe('A12')
    expect(snap.codeOptions).toEqual(['A12', 'H1'])
    expect(snap.solvedCount).toBe(96)
    expect(Object.keys(snap.wells)).toHaveLength(96)
    expect(snap.conflicts).toHaveLength(0)
    expect(snap.duplicateIds).toHaveLength(0)

    // Each picture has its own boxes, all inside it: the tubes read, once each, and the rack's code where it is seen.
    const ids = new Set(Object.values(snap.wells))
    for (const shot of shots) {
      const size = { width: shot.frameWidth, height: shot.frameHeight }
      expect(size).toEqual({ width: 1280, height: 720 })
      expect(shot.frameBoxes.every(b => inside(b, size))).toBe(true)
      const read = shot.frameBoxes.filter(b => b.status === 'solved').map(b => b.id!)
      expect(read.length).toBeGreaterThan(30)
      expect(new Set(read).size).toBe(read.length)
      expect(read.every(id => ids.has(id))).toBe(true)
      // What the reader takes for a square on the table behind is not a tube still to read: a box for each well at most.
      expect(shot.frameBoxes.filter(b => b.status !== 'rack').length).toBeLessThanOrEqual(96)
    }
    const codes = shots.flatMap(s => s.frameBoxes.filter(b => b.status === 'rack'))
    expect(codes.length).toBeGreaterThan(0)
    expect(codes.every(b => b.id === 'FK00274230')).toBe(true)
    // The code is beside A12, further from A1: also on the picture.
    const shot = shots.find(s => s.frameBoxes.some(b => b.status === 'rack') && [snap.wells.A1, snap.wells.A12].every(id => s.frameBoxes.some(b => b.id === id)))!
    const [code, a1, a12] = ['FK00274230', snap.wells.A1, snap.wells.A12].map(id => centre(shot.frameBoxes.find(b => b.id === id)!))
    const far = (p: readonly [number, number], q: readonly [number, number]) => Math.hypot(p[0] - q[0], p[1] - q[1])
    expect(far(code, a12)).toBeLessThan(far(a1, a12) / 6)

    // Cross-check every single one of the 94 saved wells in tests/fixtures/rack-reading-fk00274230.json
    const saved = JSON.parse(readFileSync(SAVED_READING_PATH, 'utf8')).reading
    const loX = saved.extent.lo[0] as number
    const loY = saved.extent.lo[1] as number
    let matched = 0
    for (const [k, id] of saved.tubes as Array<[string, string]>) {
      const [i, j] = k.split(',').map(Number)
      const well = wellOf('m1', i - loX, j - loY)
      expect(snap.wells[well], `mismatch at ${well}`).toBe(id)
      matched++
    }
    expect(matched).toBe(94)
  }, 60_000)

  it('reads the far corner of a whole rack that follows a partial photo, and does not ask to tilt what it knows', async () => {
    const session = new LiveRackSession(await loadRealZxing())
    await session.ingestStill(await loadPngGray('rack_bottom_3_partial.png'))
    const whole = await loadPngGray('rack_bottom_1.png')
    const snap = await session.ingestStill(whole)
    expect([snap.wells.A1, snap.wells.A2]).toEqual(['FS50849233', 'FS50849241'])
    expect(snap.conflicts).toHaveLength(0)
    expect((await session.ingestStill(whole)).hint).toBe('ok')
  }, 60_000)

  it('decodes tube_bottom_FS50849233.png on 1 frame and tube_side_FS50849233.png on 2 consecutive frames', async () => {
    const decode = await loadRealZxing()
    const decoder = new SingleTubeDecoder(decode)

    const bottomImg = await loadPngGray('tube_bottom_FS50849233.png')
    const bottomRes = await decoder.decodeFrame(bottomImg)
    expect(bottomRes.status).toBe('accepted')
    expect(bottomRes.tubeId).toBe('FS50849233')
    expect(bottomRes.source).toBe('bottom')
    expect(bottomRes.box).toMatchObject({ status: 'solved', id: 'FS50849233', frameWidth: 1280, frameHeight: 720 })
    expect(inside(bottomRes.box!, bottomImg)).toBe(true)
    // The same code, on the picture turned round: its box is turned with it.
    const [x, y] = centre(bottomRes.box!)
    const turned = centre((await new SingleTubeDecoder(decode).decodeFrame(flipGrayX(bottomImg))).box!)
    expect(Math.abs(turned[0] - (1280 - x))).toBeLessThan(6)
    expect(Math.abs(turned[1] - y)).toBeLessThan(6)

    decoder.reset()
    const sideImg = await loadPngGray('tube_side_FS50849233.png')
    const side1 = await decoder.decodeFrame(sideImg)
    expect(side1.status).toBe('candidate')
    expect(side1.tubeId).toBeNull()
    expect(side1.candidateId).toBe('FS50849233')
    expect(side1.source).toBe('side')
    // Read once is not read yet.
    expect(side1.box).toMatchObject({ status: 'unread' })
    expect(side1.box!.id).toBeUndefined()

    const side2 = await decoder.decodeFrame(sideImg)
    expect(side2.status).toBe('accepted')
    expect(side2.tubeId).toBe('FS50849233')
    expect(side2.source).toBe('side')
    expect(side2.box).toMatchObject({ status: 'solved', id: 'FS50849233', frameWidth: 1280, frameHeight: 720 })
    expect(inside(side2.box!, sideImg)).toBe(true)
    expect(side2.box!.w).toBeGreaterThan(side2.box!.h)

    // Held upright: the box stands too, where the label is.
    const upright = rotateGray90(sideImg)
    const standing = new SingleTubeDecoder(decode)
    let box: FrameBox | undefined
    for (let k = 0; k < 9 && box?.status !== 'solved'; k++) box = (await standing.decodeFrame(upright)).box ?? box
    expect(box!.h).toBeGreaterThan(box!.w)
    const [sx, sy] = centre(side2.box!)
    expect(Math.abs(centre(box!)[0] - (720 - sy))).toBeLessThan(25)
    expect(Math.abs(centre(box!)[1] - sx)).toBeLessThan(25)
  }, 30_000)

  it('accepts tube_side_FS50849233.png held upright, either way up and with blurred frames between', async () => {
    const decode = await loadRealZxing()
    const upright = rotateGray90(await loadPngGray('tube_side_FS50849233.png'))
    const blurred: GrayImage = { ...upright, data: new Uint8Array(upright.data.length).fill(128) }
    for (const view of [upright, rotateGray90(rotateGray90(upright))])
      for (const between of [0, 1, 2]) {
        const decoder = new SingleTubeDecoder(decode)
        let accepted = 0
        for (let k = 0; k < 9 && !accepted; k++) {
          const out = await decoder.decodeFrame(view)
          if (out.status === 'accepted') accepted = k + 1
          else if (out.status === 'candidate') for (let m = 0; m < between; m++) expect((await decoder.decodeFrame(blurred)).hint).toBe('hold')
          expect(out.tubeId ?? 'FS50849233').toBe('FS50849233')
        }
        expect(accepted, `${between} blurred between`).toBeGreaterThan(0)
        expect(accepted).toBeLessThanOrEqual(5)
      }
  }, 60_000)

  it('decodes tilted side barcodes (45° and 135°) and returns a matching tilted quad', async () => {
    const decode = await loadRealZxing()
    const orig = await loadPngGray('tube_side_FS50849233.png')
    for (const deg of [45, 135]) {
      const tilted = rotateDeg(orig, deg)
      const accepted = await readPhoto(decode, tilted)
      expect(accepted?.tubeId, `${deg} deg`).toBe('FS50849233')
      expect(accepted?.box?.quad).toHaveLength(4)
      expect(tiltError(accepted!.box!.quad!, deg), `${deg} deg`).toBeLessThan(8)
    }
  }, 30_000)

  it('reads a mirrored 45° picture in the five tries of a photo, whichever turn they start at', async () => {
    const decode = await loadRealZxing()
    const mirrored = flipGrayX(rotateDeg(await loadPngGray('tube_side_FS50849233.png'), 45))
    for (const before of [0, 1, 2, 3]) expect((await readPhoto(decode, mirrored, before))?.tubeId, `after ${before} frames`).toBe('FS50849233')
  }, 30_000)

  it('does not stall on a soft 45° picture it cannot read', async () => {
    const real = await loadRealZxing()
    const sharp = rotateDeg(await loadPngGray('tube_side_FS50849233.png'), 45)
    const soft: GrayImage = { ...sharp, data: sharp.data.slice() }
    const { width, height } = sharp
    for (let y = 1; y < height - 1; y++) {
      for (let x = 1; x < width - 1; x++) {
        let sum = 0
        for (const dy of [-1, 0, 1]) for (const dx of [-1, 0, 1]) sum += sharp.data[(y + dy) * width + x + dx]!
        soft.data[y * width + x] = sum / 9
      }
    }
    let calls = 0
    const decoder = new SingleTubeDecoder((image, options) => (calls++, real(image, options)))
    const perFrame: number[] = []
    const ms: number[] = []
    for (let k = 0; k < 12; k++) {
      calls = 0
      const t0 = performance.now()
      expect((await decoder.decodeFrame(soft)).status).toBe('none')
      ms.push(performance.now() - t0)
      perFrame.push(calls)
    }
    // Two for the bottom, the guide strip and at most three tilted ones; the other turns stay at the four they had.
    expect(Math.max(...perFrame)).toBeLessThanOrEqual(6)
    expect(perFrame.filter((_, k) => k % 2).every(n => n <= 4)).toBe(true)
    // Calls are what is held; the time is a guard against a stall only, wide for a busy computer.
    expect(ms.sort((a, b) => a - b)[6]!).toBeLessThan(250)
  }, 30_000)
})
