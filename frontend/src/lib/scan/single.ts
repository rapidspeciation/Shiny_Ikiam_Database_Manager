// Pure single-tube decoder (bottom Data Matrix on 1 valid read; side Code 128 on 2 agreeing reads, a few frames apart at most).
// Rejects rack IDs (FK/FH/FE/SA) as tube IDs and emits them separately as rackCode.

import { RACK_ID, isTubeId, normalizeId } from '../rack/wells.ts'
import type { GrayImage } from '../rack/squares.ts'
import { estimateBarcodeOrientations, flipGrayX, prepareCenterCrop, prepareRotatedSideStrip, prepareSideStrip, rotateGray90 } from './sample.ts'
import type { BarcodeOrientation, CropRect, DecodeFn, DecodedBarcode, PlacedCrop } from './sample.ts'
import { boxOfCode } from './frameBoxes.ts'
import type { FramedBox, ToFrame } from './frameBoxes.ts'

export interface SingleDecodeResult {
  status: 'none' | 'candidate' | 'accepted' | 'rack'
  tubeId: string | null
  candidateId: string | null
  rackCode: string | null
  source: 'bottom' | 'side' | null
  isMirrored: boolean
  hint: 'closer' | 'hold' | 'ok'
  /** Where the code is on the picture read; 'unread' while a side barcode still waits for its second read. */
  box?: FramedBox
}

export interface SingleTubeOptions {
  /** Number of agreeing reads required for Code 128 side barcodes (minimum 2), with at most MAX_MISSED frames between. */
  requiredSideFrames?: number
}

const DM_OPTS = {
  formats: ['DataMatrix'],
  tryHarder: true,
  tryRotate: true,
  tryInvert: true,
  tryDownscale: false,
  maxNumberOfSymbols: 2,
} as const

const C128_OPTS = {
  formats: ['Code128'],
  tryHarder: true,
  tryInvert: true,
  tryDownscale: false,
  tryRotate: false,
  maxNumberOfSymbols: 2,
  minLineCount: 3,
} as const

/** Frames without a read that a side barcode still waiting for its second one survives. */
const MAX_MISSED = 2

/** The ways a side barcode is looked for: along the guide, leveled to any tilt, upright, or tighter. */
type SideCrop = 'strip' | 'angled' | 'tight' | 'upright'
/**
 * The one other than 'strip' tried on each frame, in turn. Any four frames have two 'angled' turns, so the five tries of
 * a photo (useScanner.ts) see both ANGLED_TRIES and have one left to confirm. A mirrored barcode needs no turn: the
 * reader reads each line both ways.
 */
const FALLBACKS = ['angled', 'upright', 'angled', 'tight'] as const
/**
 * Which orientation found (0 the strongest) and how many degrees from it, on alternate angled turns; each try costs a
 * decode. Bars too fine for their own tilt leave that of the label's edge, across them and a few degrees off.
 */
const ANGLED_TRIES = [
  [[0, 0], [0, 90], [1, 0]],
  [[0, 86], [0, 94], [1, 90]],
] as const
type Hit = { text: string; isMirrored: boolean; position?: DecodedBarcode['position']; toFrame: ToFrame }
type SideHit = Hit & { crop: SideCrop; angled?: BarcodeOrientation }

const inCrop = ({ x0, y0, kx, ky }: PlacedCrop): ToFrame => (x, y) => [x0 + x * kx, y0 + y * ky]

function centerRect(w: number, h: number, fracW: number, fracH: number): CropRect {
  const rw = Math.round(w * fracW)
  const rh = Math.round(h * fracH)
  return { x: Math.floor((w - rw) / 2), y: Math.floor((h - rh) / 2), width: rw, height: rh }
}

function pickValid(hits: DecodedBarcode[]): Omit<Hit, 'toFrame'> | null {
  for (const h of hits) {
    if (h.isValid === false || !h.text) continue
    const text = normalizeId(h.text)
    if (isTubeId(text) || RACK_ID.test(text)) return { text, isMirrored: !!h.isMirrored, position: h.position }
  }
  return null
}

/**
 * Stateful single-tube decoder for live camera streams (handles bottom Data Matrix and side Code 128).
 * Pure and DOM-free: takes grayscale frames and an injected zxing decode function.
 */
export class SingleTubeDecoder {
  private readonly decode: DecodeFn
  private readonly requiredSideFrames: number
  private pendingSideId: string | null = null
  private pendingSideCount = 0
  /** Where the side barcode waiting for its second read was found: the next frames look there first. */
  private pendingCrop: SideCrop | null = null
  private pendingAngled: BarcodeOrientation | null = null
  private angledTurn = 0
  private missed = 0
  private mirrored = false
  private frameIndex = 0

  constructor(decode: DecodeFn, options: SingleTubeOptions = {}) {
    this.decode = decode
    this.requiredSideFrames = Math.max(2, options.requiredSideFrames ?? 2)
  }

  private forgetSide(): void {
    this.pendingSideId = null
    this.pendingSideCount = 0
    this.pendingCrop = null
    this.pendingAngled = null
    this.missed = 0
  }

  reset(): void {
    this.forgetSide()
    this.mirrored = false
    this.frameIndex = 0
    this.angledTurn = 0
  }

  async decodeFrame(frame: GrayImage): Promise<SingleDecodeResult> {
    const idx = this.frameIndex++
    const flipped = this.mirrored
    const work = flipped ? flipGrayX(frame) : frame
    const boxOf = (hit: Hit, status: FramedBox['status']) => {
      const toFrame: ToFrame = (x, y) => {
        const [u, v] = hit.toFrame(x, y)
        return [flipped ? frame.width - u : u, v]
      }
      const box = boxOfCode(hit.position, toFrame, frame, status, status === 'unread' ? undefined : hit.text)
      return box ? { box } : {}
    }

    // 1. Bottom Data Matrix (2x centered crop, 1 valid read accepts immediately).
    const dmHit = await this.tryBottom(work, idx)
    if (dmHit) {
      if (dmHit.isMirrored && !this.mirrored) this.mirrored = true
      this.forgetSide()
      if (RACK_ID.test(dmHit.text)) {
        return {
          status: 'rack',
          tubeId: null,
          candidateId: null,
          rackCode: dmHit.text,
          source: 'bottom',
          isMirrored: this.mirrored || dmHit.isMirrored,
          hint: 'ok',
          ...boxOf(dmHit, 'rack'),
        }
      }
      return {
        status: 'accepted',
        tubeId: dmHit.text,
        candidateId: dmHit.text,
        rackCode: null,
        source: 'bottom',
        isMirrored: this.mirrored || dmHit.isMirrored,
        hint: 'ok',
        ...boxOf(dmHit, 'solved'),
      }
    }

    // 2. Side Code 128 (horizontal 1D sharpen + 4x upscale; requires 2-frame agreement).
    const sideHit = await this.trySide(work, idx)
    if (sideHit) {
      if (sideHit.isMirrored && !this.mirrored) this.mirrored = true
      if (RACK_ID.test(sideHit.text)) {
        this.forgetSide()
        return {
          status: 'rack',
          tubeId: null,
          candidateId: null,
          rackCode: sideHit.text,
          source: 'side',
          isMirrored: this.mirrored || sideHit.isMirrored,
          hint: 'ok',
          ...boxOf(sideHit, 'rack'),
        }
      }
      if (this.pendingSideId === sideHit.text) {
        this.pendingSideCount++
      } else {
        this.pendingSideId = sideHit.text
        this.pendingSideCount = 1
      }
      this.pendingCrop = sideHit.crop
      this.pendingAngled = sideHit.angled ?? null
      this.missed = 0
      if (this.pendingSideCount >= this.requiredSideFrames) {
        const accepted = this.pendingSideId
        this.forgetSide()
        return {
          status: 'accepted',
          tubeId: accepted,
          candidateId: accepted,
          rackCode: null,
          source: 'side',
          isMirrored: this.mirrored || sideHit.isMirrored,
          hint: 'ok',
          ...boxOf(sideHit, 'solved'),
        }
      }
      return {
        status: 'candidate',
        tubeId: null,
        candidateId: sideHit.text,
        rackCode: null,
        source: 'side',
        isMirrored: this.mirrored || sideHit.isMirrored,
        hint: 'hold',
        ...boxOf(sideHit, 'unread'),
      }
    }

    // No valid hit: a blurred frame or two between the agreeing reads is usual; more, and it starts again, so
    // sporadic noise cannot accumulate.
    if (this.pendingSideId && ++this.missed > MAX_MISSED) this.forgetSide()
    return {
      status: 'none',
      tubeId: null,
      candidateId: this.pendingSideId,
      rackCode: null,
      source: null,
      isMirrored: this.mirrored,
      hint: this.pendingSideId ? 'hold' : 'closer',
    }
  }

  private async tryBottom(img: GrayImage, idx: number): Promise<Hit | null> {
    const binarizer = idx % 2 === 0 ? 'LocalAverage' : 'GlobalHistogram'
    // Primary 45% x 45% center crop enlarged 2x (fast, covers typical bottom framing).
    const primary = prepareCenterCrop(img, 0.45, 0.45, 2, 1.0)
    const hit1 = pickValid(await this.decode(primary, { ...DM_OPTS, formats: [...DM_OPTS.formats], binarizer }))
    if (hit1) return { ...hit1, toFrame: inCrop(primary) }

    // Secondary tighter 25% x 25% center crop enlarged 2x with stronger sharpen for distant tubes.
    const tight = prepareCenterCrop(img, 0.25, 0.25, 2, 1.4)
    const hit2 = pickValid(await this.decode(tight, { ...DM_OPTS, formats: [...DM_OPTS.formats], binarizer: 'LocalAverage' }))
    if (hit2) return { ...hit2, toFrame: inCrop(tight) }

    return null
  }

  private async trySide(img: GrayImage, idx: number): Promise<SideHit | null> {
    // The guide strip on every frame and one fallback in turn, to keep latency low; the crop a barcode was just
    // read in goes first, or its second read would wait for that crop's turn.
    if (this.pendingAngled) {
      const hit = await this.readAngled(img, this.pendingAngled)
      if (hit) return hit
    }
    const crops = new Set<SideCrop>([...(this.pendingCrop && !this.pendingAngled ? [this.pendingCrop] : []), 'strip', FALLBACKS[idx % 4]!])
    for (const crop of crops) {
      if (crop === 'angled') {
        const hit = await this.tryAngledSide(img, this.pendingAngled ? 2 : 3)
        if (hit) return hit
        continue
      }
      const strip = this.sideCrop(img, crop)
      const hit = pickValid(await this.decode(strip, { ...C128_OPTS, formats: [...C128_OPTS.formats] }))
      if (!hit) continue
      const there = inCrop(strip)
      // Back from the picture turned for this crop (rotateGray90).
      const toFrame: ToFrame = (x, y) => {
        const [u, v] = there(x, y)
        return crop === 'upright' ? [v, img.height - u] : [u, v]
      }
      return { ...hit, crop, toFrame }
    }
    return null
  }

  /** At most `most` strips (their decodes are what an unreadable frame costs): levels tilted side barcodes using local bar orientation so any angle (including 45°) decodes cleanly. */
  private async tryAngledSide(img: GrayImage, most: number): Promise<SideHit | null> {
    const peaks = estimateBarcodeOrientations(img)
    if (!peaks.length) return null
    for (const [k, deg] of ANGLED_TRIES[this.angledTurn++ % ANGLED_TRIES.length]!.slice(0, most)) {
      const peak = peaks[k]
      const hit = peak && (await this.readAngled(img, { ...peak, angle: peak.angle + (deg * Math.PI) / 180 }))
      if (hit) return hit
    }
    return null
  }

  private async readAngled(img: GrayImage, at: BarcodeOrientation): Promise<SideHit | null> {
    const shortSide = Math.min(img.width, img.height)
    const strip = prepareRotatedSideStrip(img, at.cx, at.cy, shortSide * 0.72, shortSide * 0.16, at.angle, 1.4, 4)
    const hit = pickValid(await this.decode(strip, { ...C128_OPTS, formats: [...C128_OPTS.formats] }))
    return hit && { ...hit, crop: 'angled', angled: at, toFrame: strip.toFrame }
  }

  /** A crop with 1D horizontal sharpen + 4x horizontal upscale: 50% width x 20% height, or a tighter, sharper one. */
  private sideCrop(img: GrayImage, crop: Exclude<SideCrop, 'angled'>): PlacedCrop {
    if (crop === 'tight') return prepareSideStrip(img, centerRect(img.width, img.height, 0.34, 0.18), 1.2, 4)
    const from = crop === 'upright' ? rotateGray90(img) : img
    return prepareSideStrip(from, centerRect(from.width, from.height, 0.5, 0.2), 1.0, 4)
  }
}
