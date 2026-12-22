// Fast image cropping, bicubic enlargement, unsharp masking, and side-barcode resampling
// for on-device Data Matrix and Code 128 decoding. Pure, DOM-free.

import type { GrayImage } from '../rack/squares.ts'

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

/** Mirror a grayscale image horizontally (used when camera stream is mirrored). */
export function flipGrayX(img: GrayImage): GrayImage {
  const { width, height, data } = img
  const out = new Uint8Array(width * height)
  for (let y = 0; y < height; y++) {
    const row = y * width
    for (let x = 0; x < width; x++) out[row + x] = data[row + (width - 1 - x)]
  }
  return { width, height, data: out }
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
