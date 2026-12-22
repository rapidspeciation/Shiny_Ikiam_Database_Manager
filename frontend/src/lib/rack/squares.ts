// Pure pixel-level square detection for rack bottom photos and video frames.
// Erasable TypeScript only (loaded natively by Node 24 via server/rack-reader.mjs).

export interface GrayImage {
  width: number
  height: number
  data: Uint8Array | Uint8ClampedArray
}

export interface Square {
  x: number
  y: number
  size: number
  text?: string | null
  isMirrored?: boolean
}

export interface Component {
  n: number
  x: number
  y: number
  bw: number
  bh: number
}

/** Convert an RGBA buffer into a single-channel 8-bit grayscale image (BT.601 integer luma). */
export function grayFromRgba(rgba: Uint8ClampedArray | Uint8Array, width: number, height: number): GrayImage {
  const n = width * height
  const data = new Uint8Array(n)
  for (let i = 0, o = 0; i < n; i++, o += 4) {
    data[i] = (77 * rgba[o] + 150 * rgba[o + 1] + 29 * rgba[o + 2] + 128) >> 8
  }
  return { width, height, data }
}

/** Separable box blur of radius `r` on a single-channel image. */
export function boxBlur(src: Float32Array | Uint8Array | Uint8ClampedArray, w: number, h: number, r: number): Float32Array {
  const tmp = new Float32Array(w * h)
  const out = new Float32Array(w * h)
  const n = 2 * r + 1
  for (let y = 0; y < h; y++) {
    const row = y * w
    let acc = 0
    for (let x = -r; x <= r; x++) acc += src[row + Math.min(w - 1, Math.max(0, x))]
    for (let x = 0; x < w; x++) {
      tmp[row + x] = acc / n
      acc += src[row + Math.min(w - 1, x + r + 1)] - src[row + Math.max(0, x - r)]
    }
  }
  for (let x = 0; x < w; x++) {
    let acc = 0
    for (let y = -r; y <= r; y++) acc += tmp[Math.min(h - 1, Math.max(0, y)) * w + x]
    for (let y = 0; y < h; y++) {
      out[y * w + x] = acc / n
      acc += tmp[Math.min(h - 1, y + r + 1) * w + x] - tmp[Math.max(0, y - r) * w + x]
    }
  }
  return out
}

/** Otsu threshold for 0..255 intensity values. */
export function otsu(values: Float32Array | Uint8Array | Uint8ClampedArray): number {
  const hist = new Float64Array(256)
  for (let i = 0; i < values.length; i++) hist[Math.max(0, Math.min(255, values[i] | 0))]++
  let sum = 0
  for (let i = 0; i < 256; i++) sum += i * hist[i]
  let sb = 0
  let wb = 0
  let best = -1
  let th = 128
  for (let t = 0; t < 256; t++) {
    wb += hist[t]
    if (!wb) continue
    const wf = values.length - wb
    if (!wf) break
    sb += t * hist[t]
    const between = wb * wf * (sb / wb - (sum - sb) / wf) ** 2
    if (between > best) {
      best = between
      th = t
    }
  }
  return th
}

/** 4-connected foreground components in a binary mask. */
export function components(mask: Uint8Array, w: number, h: number): Component[] {
  const label = new Uint8Array(w * h)
  const out: Component[] = []
  const stack: number[] = []
  for (let i = 0; i < w * h; i++) {
    if (!mask[i] || label[i]) continue
    label[i] = 1
    stack.push(i)
    let n = 0
    let sx = 0
    let sy = 0
    let x0 = w
    let y0 = h
    let x1 = 0
    let y1 = 0
    while (stack.length) {
      const j = stack.pop()!
      const x = j % w
      const y = (j - x) / w
      n++
      sx += x
      sy += y
      if (x < x0) x0 = x
      if (x > x1) x1 = x
      if (y < y0) y0 = y
      if (y > y1) y1 = y
      if (x > 0 && mask[j - 1] && !label[j - 1]) {
        label[j - 1] = 1
        stack.push(j - 1)
      }
      if (x < w - 1 && mask[j + 1] && !label[j + 1]) {
        label[j + 1] = 1
        stack.push(j + 1)
      }
      if (y > 0 && mask[j - w] && !label[j - w]) {
        label[j - w] = 1
        stack.push(j - w)
      }
      if (y < h - 1 && mask[j + w] && !label[j + w]) {
        label[j + w] = 1
        stack.push(j + w)
      }
    }
    out.push({ n, x: sx / n, y: sy / n, bw: x1 - x0 + 1, bh: y1 - y0 + 1 })
  }
  return out
}

/**
 * The bright squares of the tubes' codes: blobs of a blurred, Otsu-thresholded copy about `side` px across.
 * Returns [{ x, y, size }] in the image's pixels.
 */
export function findSquares(img: GrayImage, side = 1000): Square[] {
  const { width: W, height: H } = img
  const f = Math.max(1, Math.round(Math.max(W, H) / side))
  const w = Math.floor(W / f)
  const h = Math.floor(H / f)
  if (w < 4 || h < 4) return []
  const small = new Float32Array(w * h)
  for (let y = 0; y < h; y++) {
    for (let x = 0; x < w; x++) {
      let s = 0
      for (let dy = 0; dy < f; dy++) {
        for (let dx = 0; dx < f; dx++) s += img.data[(y * f + dy) * W + x * f + dx]
      }
      small[y * w + x] = s / (f * f)
    }
  }
  let blurred: Float32Array = small
  for (let i = 0; i < 3; i++) blurred = boxBlur(blurred, w, h, 2)
  // Brighter than their surroundings (a bright bench around the rack must not count): the blurred photo less
  // its local mean over a few tubes, thresholded by Otsu.
  const L = Math.max(w, h)
  const around = boxBlur(blurred, w, h, Math.max(4, Math.round(L / 30)))
  const diff = new Float32Array(w * h)
  for (let i = 0; i < w * h; i++) diff[i] = Math.max(0, Math.min(255, 64 + blurred[i] - around[i]))
  const th = Math.max(otsu(diff), 80)
  const mask = new Uint8Array(w * h)
  for (let i = 0; i < w * h; i++) mask[i] = diff[i] > th ? 1 : 0
  let found = components(mask, w, h).filter(
    c => c.n > (L / 150) ** 2 && c.n < (L / 15) ** 2 && c.bw < 2 * c.bh && c.bh < 2 * c.bw && c.n / (c.bw * c.bh) > 0.45,
  )
  if (!found.length) return []
  const median = found.map(c => c.n).sort((a, b) => a - b)[found.length >> 1]
  found = found.filter(c => c.n > median * 0.3 && c.n < median * 3)
  return found.map(c => ({ x: c.x * f + f / 2, y: c.y * f + f / 2, size: Math.sqrt(c.n) * f }))
}
