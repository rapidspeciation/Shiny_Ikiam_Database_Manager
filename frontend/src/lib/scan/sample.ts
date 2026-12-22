// Fast image cropping, bicubic enlargement, unsharp masking, and side-barcode resampling
// for on-device Data Matrix and Code 128 decoding. Pure, DOM-free.

import type { GrayImage } from '../rack/squares.ts'

export { flipGrayX } from '../rack/squares.ts'

export interface ImageDataLike {
  width: number
  height: number
  data: Uint8ClampedArray
}

export interface DecodedBarcode {
  text: string
  format?: string
  isValid?: boolean
  isMirrored?: boolean
  position?: {
    topLeft: { x: number; y: number }
    topRight: { x: number; y: number }
    bottomLeft: { x: number; y: number }
    bottomRight: { x: number; y: number }
  }
}

export interface DecodeOptions {
  formats: string[]
  binarizer?: 'LocalAverage' | 'GlobalHistogram'
  tryHarder?: boolean
  tryRotate?: boolean
  tryInvert?: boolean
  tryDownscale?: boolean
  maxNumberOfSymbols?: number
  minLineCount?: number
}

export type DecodeFn = (image: ImageDataLike, options: DecodeOptions) => Promise<DecodedBarcode[]>

export interface SquareRecipe {
  name: string
  outSize: number
  halfScale: number
  sharpen: number
  binarizer: 'LocalAverage' | 'GlobalHistogram'
  stretch?: boolean
}

export interface CropRect {
  x: number
  y: number
  width: number
  height: number
}

/** Rotating recipes for live rack decoding (varies sharpen gain, binarizer, and crop margin). */
export const LIVE_RECIPES: readonly SquareRecipe[] = [
  { name: 's1.2-200-0.8-local', outSize: 200, halfScale: 0.8, sharpen: 1.2, binarizer: 'LocalAverage', stretch: true },
  { name: 's2.0-200-0.8-local', outSize: 200, halfScale: 0.8, sharpen: 2.0, binarizer: 'LocalAverage', stretch: true },
  { name: 's1.2-200-0.8-global', outSize: 200, halfScale: 0.8, sharpen: 1.2, binarizer: 'GlobalHistogram', stretch: true },
  { name: 's1.2-200-1.05-local', outSize: 200, halfScale: 1.05, sharpen: 1.2, binarizer: 'LocalAverage', stretch: true },
  { name: 's2.0-200-0.8-global', outSize: 200, halfScale: 0.8, sharpen: 2.0, binarizer: 'GlobalHistogram', stretch: true },
  { name: 's2.0-200-1.05-local', outSize: 200, halfScale: 1.05, sharpen: 2.0, binarizer: 'LocalAverage', stretch: true },
]

/** Deeper recipes used on stubborn missing wells (deepPass / still photo capture). */
export const DEEP_RECIPES: readonly SquareRecipe[] = [
  ...LIVE_RECIPES,
  { name: 's2.0-200-1.05-global', outSize: 200, halfScale: 1.05, sharpen: 2.0, binarizer: 'GlobalHistogram', stretch: true },
  { name: 's1.2-300-0.9-local', outSize: 300, halfScale: 0.9, sharpen: 1.2, binarizer: 'LocalAverage', stretch: true },
  { name: 's1.2-300-0.9-global', outSize: 300, halfScale: 0.9, sharpen: 1.2, binarizer: 'GlobalHistogram', stretch: true },
  { name: 's0-200-0.8-local', outSize: 200, halfScale: 0.8, sharpen: 0, binarizer: 'LocalAverage', stretch: true },
  { name: 's0-300-1.2-global', outSize: 300, halfScale: 1.2, sharpen: 0, binarizer: 'GlobalHistogram', stretch: true },
  { name: 's2.0-300-0.75-local', outSize: 300, halfScale: 0.75, sharpen: 2.0, binarizer: 'LocalAverage', stretch: true },
]

/** Extract a clamped square grayscale crop centered at (cx, cy). */
export function cropSquare(img: GrayImage, cx: number, cy: number, half: number): { s: number; x0: number; y0: number; data: Uint8Array } {
  const s = Math.max(8, 2 * Math.round(half))
  const x0 = Math.round(cx - s / 2)
  const y0 = Math.round(cy - s / 2)
  const data = new Uint8Array(s * s)
  const maxX = img.width - 1
  const maxY = img.height - 1
  for (let y = 0; y < s; y++) {
    const sy = Math.min(maxY, Math.max(0, y0 + y)) * img.width
    const dy = y * s
    for (let x = 0; x < s; x++) {
      data[dy + x] = img.data[sy + Math.min(maxX, Math.max(0, x0 + x))]
    }
  }
  return { s, x0, y0, data }
}

/** Separable Catmull-Rom bicubic resize of a single-channel image. */
export function bicubicResize(src: Uint8Array | Uint8ClampedArray | Float32Array, sw: number, sh: number, dw: number, dh: number): Float32Array {
  const tmp = new Float32Array(sh * dw)
  const kx = sw / dw
  const maxSx = sw - 1
  const xIdx = new Int32Array(dw * 4)
  const xW = new Float32Array(dw * 4)
  for (let x = 0; x < dw; x++) {
    const fx = (x + 0.5) * kx - 0.5
    const ix = Math.floor(fx)
    const t = fx - ix
    const t2 = t * t
    const t3 = t2 * t
    const o = x * 4
    xIdx[o] = Math.min(maxSx, Math.max(0, ix - 1))
    xIdx[o + 1] = Math.min(maxSx, Math.max(0, ix))
    xIdx[o + 2] = Math.min(maxSx, Math.max(0, ix + 1))
    xIdx[o + 3] = Math.min(maxSx, Math.max(0, ix + 2))
    xW[o] = -0.5 * t3 + t2 - 0.5 * t
    xW[o + 1] = 1.5 * t3 - 2.5 * t2 + 1
    xW[o + 2] = -1.5 * t3 + 2 * t2 + 0.5 * t
    xW[o + 3] = 0.5 * t3 - 0.5 * t2
  }
  for (let y = 0; y < sh; y++) {
    const sRow = y * sw
    const tRow = y * dw
    for (let x = 0; x < dw; x++) {
      const o = x * 4
      tmp[tRow + x] =
        src[sRow + xIdx[o]] * xW[o] +
        src[sRow + xIdx[o + 1]] * xW[o + 1] +
        src[sRow + xIdx[o + 2]] * xW[o + 2] +
        src[sRow + xIdx[o + 3]] * xW[o + 3]
    }
  }

  const out = new Float32Array(dw * dh)
  const ky = sh / dh
  const maxSy = sh - 1
  for (let y = 0; y < dh; y++) {
    const fy = (y + 0.5) * ky - 0.5
    const iy = Math.floor(fy)
    const t = fy - iy
    const t2 = t * t
    const t3 = t2 * t
    const r0 = Math.min(maxSy, Math.max(0, iy - 1)) * dw
    const r1 = Math.min(maxSy, Math.max(0, iy)) * dw
    const r2 = Math.min(maxSy, Math.max(0, iy + 1)) * dw
    const r3 = Math.min(maxSy, Math.max(0, iy + 2)) * dw
    const w0 = -0.5 * t3 + t2 - 0.5 * t
    const w1 = 1.5 * t3 - 2.5 * t2 + 1
    const w2 = -1.5 * t3 + 2 * t2 + 0.5 * t
    const w3 = 0.5 * t3 - 0.5 * t2
    const oRow = y * dw
    for (let x = 0; x < dw; x++) {
      out[oRow + x] = tmp[r0 + x] * w0 + tmp[r1 + x] * w1 + tmp[r2 + x] * w2 + tmp[r3 + x] * w3
    }
  }
  return out
}

/** Apply unsharp mask (4-neighbor cross at offset `radius`) and min..max contrast stretch into RGBA. */
export function unsharpToRgba(buf: Float32Array, w: number, h: number, gain: number, radius: number, stretch = true): Uint8ClampedArray {
  const n = w * h
  const sharp = gain > 0 ? new Float32Array(n) : buf
  if (gain > 0) {
    const r = Math.max(1, Math.round(radius))
    const maxX = w - 1
    const maxY = h - 1
    for (let y = 0; y < h; y++) {
      const row = y * w
      const up = Math.max(0, y - r) * w
      const dn = Math.min(maxY, y + r) * w
      for (let x = 0; x < w; x++) {
        const v = buf[row + x]
        const mean = 0.25 * (buf[up + x] + buf[dn + x] + buf[row + Math.max(0, x - r)] + buf[row + Math.min(maxX, x + r)])
        sharp[row + x] = v + gain * (v - mean)
      }
    }
  }

  let lo = 0
  let hi = 255
  if (stretch) {
    lo = Infinity
    hi = -Infinity
    for (let i = 0; i < n; i++) {
      const v = sharp[i]
      if (v < lo) lo = v
      if (v > hi) hi = v
    }
    if (!Number.isFinite(lo) || hi <= lo) {
      lo = 0
      hi = 255
    }
  }
  const scale = stretch ? 255 / Math.max(1, hi - lo) : 1
  const out = new Uint8ClampedArray(n * 4)
  for (let i = 0, o = 0; i < n; i++, o += 4) {
    const v = stretch ? (sharp[i] - lo) * scale : sharp[i]
    out[o] = out[o + 1] = out[o + 2] = v
    out[o + 3] = 255
  }
  return out
}

/** A crop with where it is in its picture: a pixel (x, y) of it is (x0 + x * kx, y0 + y * ky) there. */
export type PlacedCrop = ImageDataLike & { x0: number; y0: number; kx: number; ky: number }

/** Prepare a square Data Matrix crop around (cx, cy) according to a recipe. */
export function prepareSquareCrop(
  img: GrayImage,
  cx: number,
  cy: number,
  size: number,
  recipe: SquareRecipe,
): ImageDataLike & { x0: number; y0: number; scale: number } {
  const crop = cropSquare(img, cx, cy, size * recipe.halfScale)
  const resized = bicubicResize(crop.data, crop.s, crop.s, recipe.outSize, recipe.outSize)
  const k = recipe.outSize / crop.s
  const data = unsharpToRgba(resized, recipe.outSize, recipe.outSize, recipe.sharpen, k, recipe.stretch ?? true)
  return { width: recipe.outSize, height: recipe.outSize, data, x0: crop.x0, y0: crop.y0, scale: crop.s / recipe.outSize }
}

/** Decode a single square crop using one SquareRecipe. */
export async function decodeSquareWithRecipe(
  img: GrayImage,
  cx: number,
  cy: number,
  size: number,
  recipe: SquareRecipe,
  decode: DecodeFn,
): Promise<{ text: string; isMirrored: boolean; x: number; y: number } | null> {
  const prepared = prepareSquareCrop(img, cx, cy, size, recipe)
  const found = await decode(
    { width: prepared.width, height: prepared.height, data: prepared.data },
    {
      formats: ['DataMatrix'],
      binarizer: recipe.binarizer,
      tryHarder: true,
      tryRotate: true,
      tryInvert: true,
      tryDownscale: false,
      maxNumberOfSymbols: 1,
    },
  )
  const hit = found.find(r => (r.isValid ?? true) && r.text)
  if (!hit) return null
  const p = hit.position
  const mx = p ? (p.topLeft.x + p.topRight.x + p.bottomLeft.x + p.bottomRight.x) / 4 : prepared.width / 2
  const my = p ? (p.topLeft.y + p.topRight.y + p.bottomLeft.y + p.bottomRight.y) / 4 : prepared.height / 2
  return {
    text: hit.text.trim().toUpperCase(),
    isMirrored: !!hit.isMirrored,
    x: prepared.x0 + mx * prepared.scale,
    y: prepared.y0 + my * prepared.scale,
  }
}

/**
 * 1D horizontal unsharp mask + integer horizontal upscale (default 4x) for narrow-bar Code 128 side labels.
 * Uses source pixels outside the crop boundary where available; preserves height.
 */
export function prepareSideStrip(img: GrayImage, rect: CropRect, gain = 1.0, scaleX = 4): PlacedCrop {
  const x0 = Math.max(0, Math.min(img.width - 1, Math.round(rect.x)))
  const y0 = Math.max(0, Math.min(img.height - 1, Math.round(rect.y)))
  const w = Math.max(2, Math.min(img.width - x0, Math.round(rect.width)))
  const h = Math.max(2, Math.min(img.height - y0, Math.round(rect.height)))
  const outW = w * scaleX
  const out = new Uint8ClampedArray(outW * h * 4)
  const rowBuf = new Float32Array(w + 1)
  const maxX = img.width - 1
  const halfGain = gain * 0.5
  const invScale = 1 / scaleX

  for (let y = 0; y < h; y++) {
    const sRow = (y0 + y) * img.width
    for (let i = 0; i <= w; i++) {
      const sx = Math.min(maxX, x0 + i)
      const prev = img.data[sRow + Math.max(0, sx - 1)]
      const cur = img.data[sRow + sx]
      const next = img.data[sRow + Math.min(maxX, sx + 1)]
      rowBuf[i] = (1 + gain) * cur - halfGain * (prev + next)
    }
    let o = y * outW * 4
    for (let i = 0; i < w; i++) {
      const a0 = rowBuf[i]
      const da = rowBuf[i + 1] - a0
      for (let r = 0; r < scaleX; r++, o += 4) {
        const v = a0 + da * (r * invScale)
        out[o] = out[o + 1] = out[o + 2] = v
        out[o + 3] = 255
      }
    }
  }
  return { width: outW, height: h, data: out, x0, y0, kx: 1 / scaleX, ky: 1 }
}

/** Extract a centered crop enlarged by `scale` (default 2x) with bicubic + mild unsharp for bottom Data Matrix. */
export function prepareCenterCrop(img: GrayImage, fracW: number, fracH: number, scale = 2, sharpen = 1.0): PlacedCrop {
  const cw = Math.max(16, Math.min(img.width, Math.round(img.width * fracW)))
  const ch = Math.max(16, Math.min(img.height, Math.round(img.height * fracH)))
  const x0 = Math.floor((img.width - cw) / 2)
  const y0 = Math.floor((img.height - ch) / 2)
  const sub = new Uint8Array(cw * ch)
  for (let y = 0; y < ch; y++) {
    const sRow = (y0 + y) * img.width + x0
    const dRow = y * cw
    for (let x = 0; x < cw; x++) sub[dRow + x] = img.data[sRow + x]
  }
  const maxOut = 640
  const effScale = Math.min(scale, maxOut / Math.max(cw, ch))
  const dw = Math.max(16, Math.round(cw * effScale))
  const dh = Math.max(16, Math.round(ch * effScale))
  const resized = bicubicResize(sub, cw, ch, dw, dh)
  const data = unsharpToRgba(resized, dw, dh, sharpen, Math.max(1, effScale), true)
  return { width: dw, height: dh, data, x0, y0, kx: cw / dw, ky: ch / dh }
}

/** Rotate a grayscale image 90 degrees clockwise (turns vertical side barcodes horizontal). */
export function rotateGray90(img: GrayImage): GrayImage {
  const { width, height, data } = img
  const out = new Uint8Array(width * height)
  for (let y = 0; y < height; y++) {
    const sRow = y * width
    const dx = height - 1 - y
    for (let x = 0; x < width; x++) out[x * height + dx] = data[sRow + x]
  }
  return { width: height, height: width, data: out }
}

/** One dominant bar-orientation peak found in the central area of a grayscale frame. */
export interface BarcodeOrientation {
  /** Gradient direction in radians (barcode scanline is along `angle` or `angle + pi/2`). */
  angle: number
  cx: number
  cy: number
}

/** A rotated side-barcode strip with its exact inverse mapping back to source-frame pixels. */
export type RotatedStrip = ImageDataLike & { toFrame: (x: number, y: number) => [number, number] }

/**
 * Estimates up to 2 dominant high-coherence stripe orientations in the center of `img` (~1 ms).
 * Uses overlapping tiles filtered by edge density and anisotropy so fingers and curved backgrounds
 * do not pull the estimated tilt angle away from a 1D barcode's parallel bars.
 */
export function estimateBarcodeOrientations(img: GrayImage): BarcodeOrientation[] {
  const { width: w, height: h, data } = img
  if (w < 40 || h < 40) return []
  const rx0 = Math.max(2, Math.floor(w * 0.12))
  const ry0 = Math.max(2, Math.floor(h * 0.12))
  const rx1 = Math.min(w - 3, Math.ceil(w * 0.88))
  const ry1 = Math.min(h - 3, Math.ceil(h * 0.88))
  const tile = Math.max(16, Math.round(Math.min(w, h) * 0.04))
  const step = Math.max(8, tile >> 1)
  const skip = Math.max(2, tile >> 4) // as many samples of a tile on a large frame as on a small one
  const BINS = 36 // 5 deg per bin over [0, 180)
  const bins = Array.from({ length: BINS }, () => ({ w: 0, jxx: 0, jyy: 0, jxy: 0, cx: 0, cy: 0 }))

  for (let by = ry0; by + tile <= ry1; by += step) {
    for (let bx = rx0; bx + tile <= rx1; bx += step) {
      let jxx = 0
      let jyy = 0
      let jxy = 0
      let strong = 0
      let total = 0
      for (let y = by; y < by + tile; y += skip) {
        const row = y * w
        const up = (y - 1) * w
        const dn = (y + 1) * w
        for (let x = bx; x < bx + tile; x += skip) {
          // Scharr: a plain central difference pulls the tilt of narrow bars towards 45 degrees.
          const main = data[dn + x + 1] - data[up + x - 1]
          const anti = data[dn + x - 1] - data[up + x + 1]
          const gx = (3 * (main - anti) + 10 * (data[row + x + 1] - data[row + x - 1])) / 16
          const gy = (3 * (main + anti) + 10 * (data[dn + x] - data[up + x])) / 16
          total++
          if (gx * gx + gy * gy > 1200) strong++
          jxx += gx * gx
          jyy += gy * gy
          jxy += gx * gy
        }
      }
      const density = strong / (total || 1)
      if (density < 0.25) continue
      const trace = jxx + jyy
      const coh = Math.hypot(jxx - jyy, 2 * jxy) / (trace || 1)
      if (coh < 0.55) continue
      const score = coh * coh * coh * density * trace
      let ang = 0.5 * Math.atan2(2 * jxy, jxx - jyy)
      if (ang < 0) ang += Math.PI
      const idx = Math.min(BINS - 1, Math.floor((ang / Math.PI) * BINS))
      const slot = bins[idx]!
      slot.w += score
      slot.jxx += jxx * coh
      slot.jyy += jyy * coh
      slot.jxy += jxy * coh
      slot.cx += (bx + tile / 2) * score
      slot.cy += (by + tile / 2) * score
    }
  }

  const scored = bins
    .map((b, i) => ({ i, s: b.w + 0.5 * bins[(i + BINS - 1) % BINS]!.w + 0.5 * bins[(i + 1) % BINS]!.w }))
    .filter(x => x.s > 0)
    .sort((a, b) => b.s - a.s)
  if (!scored.length) return []

  const refine = (center: number): BarcodeOrientation => {
    let sxx = 0
    let syy = 0
    let sxy = 0
    let sw = 0
    let cx = 0
    let cy = 0
    for (const d of [-1, 0, 1]) {
      const slot = bins[(center + d + BINS) % BINS]!
      sxx += slot.jxx
      syy += slot.jyy
      sxy += slot.jxy
      sw += slot.w
      cx += slot.cx
      cy += slot.cy
    }
    return { angle: 0.5 * Math.atan2(2 * sxy, sxx - syy), cx: cx / sw, cy: cy / sw }
  }

  const first = scored[0]!
  const out = [refine(first.i)]
  const second = scored.find(x => Math.min(Math.abs(x.i - first.i), BINS - Math.abs(x.i - first.i)) >= 3)
  if (second) out.push(refine(second.i))
  return out
}

function sampleBicubic(data: GrayImage['data'], iw: number, ih: number, fx: number, fy: number): number {
  const ix = Math.floor(fx)
  const iy = Math.floor(fy)
  const tx = fx - ix
  const ty = fy - iy
  const t2x = tx * tx
  const t3x = t2x * tx
  const t2y = ty * ty
  const t3y = t2y * ty
  const wx0 = -0.5 * t3x + t2x - 0.5 * tx
  const wx1 = 1.5 * t3x - 2.5 * t2x + 1
  const wx2 = -1.5 * t3x + 2 * t2x + 0.5 * tx
  const wx3 = 0.5 * t3x - 0.5 * t2x
  const wy0 = -0.5 * t3y + t2y - 0.5 * ty
  const wy1 = 1.5 * t3y - 2.5 * t2y + 1
  const wy2 = -1.5 * t3y + 2 * t2y + 0.5 * ty
  const wy3 = 0.5 * t3y - 0.5 * t2y
  const maxX = iw - 1
  const maxY = ih - 1
  const x0 = Math.min(maxX, Math.max(0, ix - 1))
  const x1 = Math.min(maxX, Math.max(0, ix))
  const x2 = Math.min(maxX, Math.max(0, ix + 1))
  const x3 = Math.min(maxX, Math.max(0, ix + 2))
  const y0 = Math.min(maxY, Math.max(0, iy - 1)) * iw
  const y1 = Math.min(maxY, Math.max(0, iy)) * iw
  const y2 = Math.min(maxY, Math.max(0, iy + 1)) * iw
  const y3 = Math.min(maxY, Math.max(0, iy + 2)) * iw
  const r0 = data[y0 + x0]! * wx0 + data[y0 + x1]! * wx1 + data[y0 + x2]! * wx2 + data[y0 + x3]! * wx3
  const r1 = data[y1 + x0]! * wx0 + data[y1 + x1]! * wx1 + data[y1 + x2]! * wx2 + data[y1 + x3]! * wx3
  const r2 = data[y2 + x0]! * wx0 + data[y2 + x1]! * wx1 + data[y2 + x2]! * wx2 + data[y2 + x3]! * wx3
  const r3 = data[y3 + x0]! * wx0 + data[y3 + x1]! * wx1 + data[y3 + x2]! * wx2 + data[y3 + x3]! * wx3
  return r0 * wy0 + r1 * wy1 + r2 * wy2 + r3 * wy3
}

/**
 * Extracts a leveled strip along `angleRad` centered at `(cx, cy)` using Catmull-Rom bicubic sampling,
 * 1D scanline sharpening, and `scaleX` horizontal upscaling. Caps sampled length/height so high-res
 * phone photos stay fast while keeping full coverage and dense vertical scanlines.
 */
export function prepareRotatedSideStrip(
  img: GrayImage,
  cx: number,
  cy: number,
  lenPx: number,
  thickPx: number,
  angleRad: number,
  gain = 1.4,
  scaleX = 4,
): RotatedStrip {
  const { width: iw, height: ih, data } = img
  const uStep = Math.max(1, lenPx / 1400)
  const vStep = Math.max(0.5, thickPx / 260)
  const w = Math.max(8, Math.round(lenPx / uStep))
  const h = Math.max(8, Math.round(thickPx / vStep))
  const cos = Math.cos(angleRad)
  const sin = Math.sin(angleRad)
  const duX = cos * uStep
  const duY = sin * uStep
  const outW = w * scaleX
  const out = new Uint8ClampedArray(outW * h * 4)
  const raw = new Float32Array(w + 3)
  const sharp = new Float32Array(w + 1)
  const halfGain = gain * 0.5
  const invS = 1 / scaleX

  for (let v = 0; v < h; v++) {
    const dv = (v - h / 2) * vStep
    const bx = cx - dv * sin - (w / 2 + 1) * duX
    const by = cy + dv * cos - (w / 2 + 1) * duY
    for (let i = 0; i <= w + 2; i++) raw[i] = sampleBicubic(data, iw, ih, bx + i * duX, by + i * duY)
    for (let i = 0; i <= w; i++) sharp[i] = (1 + gain) * raw[i + 1]! - halfGain * (raw[i]! + raw[i + 2]!)
    let o = v * outW * 4
    for (let i = 0; i < w; i++) {
      const a0 = sharp[i]!
      const da = sharp[i + 1]! - a0
      for (let r = 0; r < scaleX; r++, o += 4) {
        const val = a0 + da * (r * invS)
        out[o] = out[o + 1] = out[o + 2] = val
        out[o + 3] = 255
      }
    }
  }

  const toFrame = (x: number, y: number): [number, number] => {
    const u = (x / scaleX - w / 2) * uStep
    const dv = (y - h / 2) * vStep
    return [cx + u * cos - dv * sin, cy + u * sin + dv * cos]
  }
  return { width: outW, height: h, data: out, toFrame }
}
