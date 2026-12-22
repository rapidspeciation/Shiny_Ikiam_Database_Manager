// Pure single-tube decoder (bottom Data Matrix on 1 valid read; side Code 128 on 2 agreeing reads, a few frames apart at most).
// Rejects rack IDs (FK/FH/FE/SA) as tube IDs and emits them separately as rackCode.

import { RACK_ID, isTubeId, normalizeId } from '../rack/wells.ts'
import type { GrayImage } from '../rack/squares.ts'
import { flipGrayX, prepareCenterCrop, prepareSideStrip, rotateGray90 } from './sample.ts'
import type { CropRect, DecodeFn, DecodedBarcode } from './sample.ts'

export interface SingleDecodeResult {
  status: 'none' | 'candidate' | 'accepted' | 'rack'
  tubeId: string | null
  candidateId: string | null
  rackCode: string | null
  source: 'bottom' | 'side' | null
  isMirrored: boolean
  hint: 'closer' | 'hold' | 'ok'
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

/** The ways a side barcode is looked for: along the guide, a tighter strip, a tube held upright, a mirrored picture. */
type SideCrop = 'strip' | 'tight' | 'upright' | 'mirrored'
type SideHit = { text: string; isMirrored: boolean; crop: SideCrop }

function centerRect(w: number, h: number, fracW: number, fracH: number): CropRect {
  const rw = Math.round(w * fracW)
  const rh = Math.round(h * fracH)
  return { x: Math.floor((w - rw) / 2), y: Math.floor((h - rh) / 2), width: rw, height: rh }
}

function pickValid(hits: DecodedBarcode[]): { text: string; isMirrored: boolean } | null {
  for (const h of hits) {
    if (h.isValid === false || !h.text) continue
    const text = normalizeId(h.text)
    if (isTubeId(text) || RACK_ID.test(text)) return { text, isMirrored: !!h.isMirrored }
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
    this.missed = 0
  }

  reset(): void {
    this.forgetSide()
    this.mirrored = false
    this.frameIndex = 0
  }

  async decodeFrame(frame: GrayImage): Promise<SingleDecodeResult> {
    const idx = this.frameIndex++
    const work = this.mirrored ? flipGrayX(frame) : frame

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
        }
      }
      if (this.pendingSideId === sideHit.text) {
        this.pendingSideCount++
      } else {
        this.pendingSideId = sideHit.text
        this.pendingSideCount = 1
      }
      // A mirrored picture is turned before it is read from now on: then the plain strip finds the same code.
      this.pendingCrop = sideHit.crop === 'mirrored' ? 'strip' : sideHit.crop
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

  private async tryBottom(img: GrayImage, idx: number): Promise<{ text: string; isMirrored: boolean } | null> {
    const binarizer = idx % 2 === 0 ? 'LocalAverage' : 'GlobalHistogram'
    // Primary 45% x 45% center crop enlarged 2x (fast, covers typical bottom framing).
    const primary = prepareCenterCrop(img, 0.45, 0.45, 2, 1.0)
    const hit1 = pickValid(await this.decode(primary, { ...DM_OPTS, formats: [...DM_OPTS.formats], binarizer }))
    if (hit1) return hit1

    // Secondary tighter 25% x 25% center crop enlarged 2x with stronger sharpen for distant tubes.
    const tight = prepareCenterCrop(img, 0.25, 0.25, 2, 1.4)
    const hit2 = pickValid(await this.decode(tight, { ...DM_OPTS, formats: [...DM_OPTS.formats], binarizer: 'LocalAverage' }))
    if (hit2) return hit2

    return null
  }

  private async trySide(img: GrayImage, idx: number): Promise<SideHit | null> {
    // The guide strip on every frame and one of the others in turn, to keep latency low; the crop a barcode was just
    // read in goes first, or its second read would wait for that crop's turn.
    const crops = new Set<SideCrop>([...(this.pendingCrop ? [this.pendingCrop] : []), 'strip', (['mirrored', 'tight', 'upright'] as const)[idx % 3]])
    for (const crop of crops) {
      const hit = pickValid(await this.decode(this.sideCrop(img, crop), { ...C128_OPTS, formats: [...C128_OPTS.formats] }))
      if (hit) return { text: hit.text, isMirrored: crop === 'mirrored' || hit.isMirrored, crop }
    }
    return null
  }

  /** A crop with 1D horizontal sharpen + 4x horizontal upscale: 50% width x 20% height, or a tighter, sharper one. */
  private sideCrop(img: GrayImage, crop: SideCrop) {
    if (crop === 'tight') return prepareSideStrip(img, centerRect(img.width, img.height, 0.34, 0.18), 1.2, 4)
    const from = crop === 'upright' ? rotateGray90(img) : crop === 'mirrored' ? flipGrayX(img) : img
    return prepareSideStrip(from, centerRect(from.width, from.height, 0.5, 0.2), 1.0, 4)
  }
}
