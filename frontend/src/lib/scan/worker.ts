// Web Worker for on-device barcode & 8x12 rack decoding using vendored zxing-wasm.
// Loads zxing_reader.wasm strictly from same-origin app assets (never jsDelivr / CDN).

import { prepareZXingModule, readBarcodes } from '@zxing-wasm/reader'
import wasmUrl from '@zxing-wasm/wasm?url'
import { grayFromRgba } from '../rack/squares.ts'
import type { GrayImage } from '../rack/squares.ts'
import { LiveRackSession } from './live.ts'
import type { LiveRackSnapshot } from './live.ts'
import type { DecodeFn, DecodeOptions, ImageDataLike } from './sample.ts'
import { SingleTubeDecoder } from './single.ts'
import type { SingleDecodeResult } from './single.ts'

export type ScanMode = 'rack' | 'single'

export interface GrayPayload {
  width: number
  height: number
  data: ArrayBuffer
}

export type WorkerRequest =
  | { id: number; type: 'init' }
  | { id: number; type: 'ping' }
  | { id: number; type: 'setMode'; mode: ScanMode }
  | {
      id: number
      type: 'frame'
      epoch: number
      frameId: number
      mode: ScanMode
      image?: ImageBitmap
      gray?: GrayPayload
      rgba?: GrayPayload
    }
  | { id: number; type: 'deepPass'; epoch: number; image?: ImageBitmap; gray?: GrayPayload; rgba?: GrayPayload }
  | { id: number; type: 'still'; epoch: number; image?: ImageBitmap; gray?: GrayPayload; rgba?: GrayPayload }
  | { id: number; type: 'confirmOrientation' }
  | { id: number; type: 'flipOrientation' }
  | { id: number; type: 'setCornerTube'; well: string; tubeId: string }
  | { id: number; type: 'reset'; epoch?: number }

export type WorkerResponse =
  | { id: number; type: 'ready'; ok: true }
  | { id: number; type: 'pong'; ok: true; wasmReady: boolean }
  | { id: number; type: 'mode'; mode: ScanMode }
  | { id: number; type: 'dropped'; epoch: number; frameId?: number }
  | { id: number; type: 'rack'; epoch: number; frameId?: number; elapsedMs: number; snapshot: LiveRackSnapshot }
  | { id: number; type: 'single'; epoch: number; frameId: number; elapsedMs: number; result: SingleDecodeResult }
  | { id: number; type: 'corner'; ok: boolean; error?: string; snapshot: LiveRackSnapshot }
  | { id: number; type: 'error'; error: string }

let wasmReadyPromise: Promise<void> | null = null
let wasmReady = false
let currentEpoch = 0
let currentMode: ScanMode = 'rack'
let scratchCanvas: OffscreenCanvas | null = null
let scratchCtx: OffscreenCanvasRenderingContext2D | null = null

async function ensureWasm(): Promise<void> {
  if (wasmReady) return
  if (!wasmReadyPromise) {
    wasmReadyPromise = (async () => {
      const resp = await fetch(wasmUrl, { credentials: 'same-origin' })
      if (!resp.ok) throw new Error(`Failed to fetch zxing_reader.wasm (${resp.status})`)
      const wasmBinary = await resp.arrayBuffer()
      await prepareZXingModule({ overrides: { wasmBinary }, fireImmediately: true })
      wasmReady = true
    })().catch(err => {
      wasmReadyPromise = null
      throw err
    })
  }
  await wasmReadyPromise
}

const decodeWithZxing: DecodeFn = async (image: ImageDataLike, options: DecodeOptions) => {
  await ensureWasm()
  return readBarcodes(image, options)
}

// Replaced, not emptied, by a reset: a picture still being read then goes to the one before.
let rackSession = new LiveRackSession(decodeWithZxing)
let singleDecoder = new SingleTubeDecoder(decodeWithZxing)

function bitmapToGray(bitmap: ImageBitmap, maxSide = 2560): GrayImage {
  const longest = Math.max(bitmap.width, bitmap.height)
  const scale = longest > maxSide ? maxSide / longest : 1
  const w = Math.max(1, Math.round(bitmap.width * scale))
  const h = Math.max(1, Math.round(bitmap.height * scale))
  if (!scratchCanvas || scratchCanvas.width !== w || scratchCanvas.height !== h) {
    scratchCanvas = new OffscreenCanvas(w, h)
    scratchCtx = scratchCanvas.getContext('2d', { willReadFrequently: true })
  }
  if (!scratchCtx) throw new Error('OffscreenCanvas 2D context unavailable')
  scratchCtx.drawImage(bitmap, 0, 0, w, h)
  const imgData = scratchCtx.getImageData(0, 0, w, h)
  return grayFromRgba(imgData.data, w, h)
}

function extractGray(msg: { image?: ImageBitmap; gray?: GrayPayload; rgba?: GrayPayload }): GrayImage {
  if (msg.gray) return { width: msg.gray.width, height: msg.gray.height, data: new Uint8Array(msg.gray.data) }
  if (msg.rgba) return grayFromRgba(new Uint8ClampedArray(msg.rgba.data), msg.rgba.width, msg.rgba.height)
  if (msg.image) return bitmapToGray(msg.image)
  throw new Error('Missing image payload')
}

function closeBitmap(msg: { image?: ImageBitmap }): void {
  try {
    msg.image?.close()
  } catch {
    // Ignore already-closed ImageBitmap.
  }
}

function reply(res: WorkerResponse): void {
  self.postMessage(res)
}

async function handleMessage(msg: WorkerRequest): Promise<void> {
  try {
    switch (msg.type) {
      case 'init': {
        await ensureWasm()
        reply({ id: msg.id, type: 'ready', ok: true })
        return
      }
      case 'ping': {
        await ensureWasm()
        // Self-test: invoke reader on an 8x8 blank buffer to confirm WASM runtime responds.
        await readBarcodes(
          { width: 8, height: 8, data: new Uint8ClampedArray(8 * 8 * 4) },
          { formats: ['DataMatrix'], tryHarder: false, maxNumberOfSymbols: 1 },
        )
        reply({ id: msg.id, type: 'pong', ok: true, wasmReady })
        return
      }
      case 'setMode': {
        currentMode = msg.mode
        singleDecoder.reset()
        reply({ id: msg.id, type: 'mode', mode: currentMode })
        return
      }
      case 'reset': {
        if (typeof msg.epoch === 'number') currentEpoch = Math.max(currentEpoch, msg.epoch)
        rackSession = new LiveRackSession(decodeWithZxing)
        singleDecoder = new SingleTubeDecoder(decodeWithZxing)
        reply({ id: msg.id, type: 'rack', epoch: currentEpoch, elapsedMs: 0, snapshot: rackSession.snapshot() })
        return
      }
      case 'confirmOrientation': {
        reply({ id: msg.id, type: 'rack', epoch: currentEpoch, elapsedMs: 0, snapshot: rackSession.confirmOrientation() })
        return
      }
      case 'flipOrientation': {
        reply({ id: msg.id, type: 'rack', epoch: currentEpoch, elapsedMs: 0, snapshot: rackSession.flipOrientation() })
        return
      }
      case 'setCornerTube': {
        const res = rackSession.setCornerTube(msg.well, msg.tubeId)
        reply({ id: msg.id, type: 'corner', ok: res.ok, error: res.error, snapshot: res.snapshot })
        return
      }
      case 'frame': {
        try {
          if (msg.epoch < currentEpoch) {
            reply({ id: msg.id, type: 'dropped', epoch: msg.epoch, frameId: msg.frameId })
            return
          }
          currentEpoch = msg.epoch
          const t0 = performance.now()
          const gray = extractGray(msg)
          if (msg.mode === 'single') {
            const result = await singleDecoder.decodeFrame(gray)
            if (msg.epoch < currentEpoch) {
              reply({ id: msg.id, type: 'dropped', epoch: msg.epoch, frameId: msg.frameId })
              return
            }
            reply({ id: msg.id, type: 'single', epoch: msg.epoch, frameId: msg.frameId, elapsedMs: performance.now() - t0, result })
          } else {
            const snapshot = await rackSession.ingestFrame(gray)
            if (msg.epoch < currentEpoch) {
              reply({ id: msg.id, type: 'dropped', epoch: msg.epoch, frameId: msg.frameId })
              return
            }
            reply({ id: msg.id, type: 'rack', epoch: msg.epoch, frameId: msg.frameId, elapsedMs: performance.now() - t0, snapshot })
          }
        } finally {
          closeBitmap(msg)
        }
        return
      }
      case 'deepPass':
      case 'still': {
        try {
          if (msg.epoch < currentEpoch) {
            reply({ id: msg.id, type: 'dropped', epoch: msg.epoch })
            return
          }
          currentEpoch = msg.epoch
          const t0 = performance.now()
          const gray = extractGray(msg)
          const snapshot = msg.type === 'deepPass' ? await rackSession.deepPass(gray) : await rackSession.ingestStill(gray)
          reply({ id: msg.id, type: 'rack', epoch: msg.epoch, elapsedMs: performance.now() - t0, snapshot })
        } finally {
          closeBitmap(msg)
        }
        return
      }
    }
  } catch (err) {
    reply({ id: msg.id, type: 'error', error: err instanceof Error ? err.message : String(err) })
  }
}

self.addEventListener('message', (event: MessageEvent<WorkerRequest>) => {
  void handleMessage(event.data)
})
