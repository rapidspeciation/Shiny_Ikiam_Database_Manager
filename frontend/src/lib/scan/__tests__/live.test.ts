import { execFile } from 'node:child_process'
import { existsSync, readFileSync } from 'node:fs'
import { resolve } from 'node:path'
import { promisify } from 'node:util'
import { prepareZXingModule, readBarcodes } from '@zxing-wasm/reader'
import { describe, expect, it } from 'vitest'
import { wellOf } from '../../rack/wells.ts'
import type { GrayImage } from '../../rack/squares.ts'
import { LiveRackSession } from '../live.ts'
import type { DecodeFn, DecodedBarcode, DecodeOptions, ImageDataLike } from '../sample.ts'
import { rotateGray90 } from '../sample.ts'
import { SingleTubeDecoder } from '../single.ts'
import { ScanWorkerClient } from '../workerClient.ts'
import type { WorkerLike } from '../workerClient.ts'
import type { WorkerRequest, WorkerResponse } from '../worker.ts'

const REPO_ROOT = resolve(import.meta.dirname, '../../../../..')
const WORK_FIXTURES = resolve(REPO_ROOT, '.work/tube-scanner-20261222/fixtures')
const SAVED_READING_PATH = resolve(REPO_ROOT, 'tests/fixtures/rack-reading-fk00274230.json')
const HAS_WORK_FIXTURES = existsSync(resolve(WORK_FIXTURES, 'rack_bottom_1.png'))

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
    expect(await read('ooooo')).toEqual(['none', 'none', 'candidate', 'accepted', 'none'])
    expect(await read('oooxxo')).toEqual(['none', 'none', 'candidate', 'none', 'none', 'accepted'])
    // Three without it: it starts again.
    expect(await read('oooxxxooo').then(s => s.slice(6))).toEqual(['none', 'none', 'candidate'])
  })
})

describe('LiveRackSession orientation & state machine (synthetic)', () => {
  it('tracks relative -> assumed -> confirmed, exact double-flip restoration, and skips corroborated wells', async () => {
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
      if (code === 127) return emitRackCode ? [{ text: 'FK00274230', isValid: true }] : []
      if (code >= 1 && code <= 96) {
        const k = code - 1
        const r = Math.floor(k / 12)
        const c = k % 12
        return [{ text: `FS${50849233 + (11 - c) * 8 + r}`, isValid: true }]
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

    // Frame 2 with rack code -> assumed A12, codeOptions ['A12', 'H1']
    emitRackCode = true
    const snap2 = await session.ingestFrame(img)
    expect(snap2.framesAligned).toBe(2)
    expect(snap2.rackId).toBe('FK00274230')
    expect(snap2.placement).toBe('assumed')
    expect(snap2.codeBeside).toBe('A12')
    expect(snap2.codeOptions).toEqual(['A12', 'H1'])
    expect(snap2.wells.A1).toBe('FS50849233')

    // Frame 3: corroborated wells are skipped, so decode calls drop drastically!
    const callsBefore = decodeCalls
    const snap3 = await session.ingestFrame(img)
    const callsFrame3 = decodeCalls - callsBefore
    expect(snap3.framesAligned).toBe(3)
    expect(callsFrame3).toBeLessThan(40)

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

  async function loadRealZxing(): Promise<DecodeFn> {
    const wasmBytes = readFileSync(resolve(REPO_ROOT, 'server/vendor/zxing-wasm/reader/zxing_reader.wasm'))
    await prepareZXingModule({ overrides: { wasmBinary: wasmBytes }, fireImmediately: true })
    return async (image: ImageDataLike, options: DecodeOptions) => readBarcodes(image, options)
  }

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
    for (const f of files) {
      snap = await session.ingestFrame(await loadPngGray(f))
    }
    if (snap.solvedCount < 96) {
      snap = await session.deepPass(await loadPngGray('rack_bottom_1.png'))
    }

    expect(snap.rackId).toBe('FK00274230')
    expect(snap.placement).toBe('assumed')
    expect(snap.codeBeside).toBe('A12')
    expect(snap.codeOptions).toEqual(['A12', 'H1'])
    expect(snap.solvedCount).toBe(96)
    expect(Object.keys(snap.wells)).toHaveLength(96)
    expect(snap.conflicts).toHaveLength(0)
    expect(snap.duplicateIds).toHaveLength(0)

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

    decoder.reset()
    const sideImg = await loadPngGray('tube_side_FS50849233.png')
    const side1 = await decoder.decodeFrame(sideImg)
    expect(side1.status).toBe('candidate')
    expect(side1.tubeId).toBeNull()
    expect(side1.candidateId).toBe('FS50849233')
    expect(side1.source).toBe('side')

    const side2 = await decoder.decodeFrame(sideImg)
    expect(side2.status).toBe('accepted')
    expect(side2.tubeId).toBe('FS50849233')
    expect(side2.source).toBe('side')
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
})
