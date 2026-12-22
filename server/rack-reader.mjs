// Tube racks read from photos of their bottoms (docs/assistant-tools-rack-reader.md): every tube's Data Matrix
// (FluidX-style 2D codes, IDs like FS50849233), the rack's own code, and the 8 × 12 grid they sit in, from one
// or more photos merged by tube ID.
//
// Pure geometry, square detection, lattice fitting, and merging live in ../frontend/src/lib/rack/ (shared with
// the browser scanner, loaded natively by Node 24). This file keeps ffmpeg pixel loading, vendored zxing-wasm
// setup, and the exhaustive single-photo reader (`readOne`), while re-exporting every shared helper unchanged.

import { execFile } from 'node:child_process';
import { readFileSync } from 'node:fs';
import { promisify } from 'node:util';
import { prepareZXingModule, readBarcodes } from './vendor/zxing-wasm/es/reader/index.js';
import {
  COLS,
  CORNER_WELLS,
  FLUIDX_RACK_ID,
  RACK_ID,
  ROW_LETTERS,
  ROWS,
  TUBE_ID,
  WELLS,
  alignFrame,
  alignReadings,
  apply,
  boxBlur,
  codeOptions,
  components,
  fillOrder,
  findSquares,
  fitLattice,
  flipGrayX,
  flipMapping,
  grayFromRgba,
  homography,
  invert,
  isTubeId,
  key,
  looksLikeDataMatrix,
  mergeReadings,
  move,
  normalizeId,
  orient,
  otsu,
  parseWell,
  photoName,
  placementStateOf,
  rotate,
  rowFillOrder,
  sequenceFit,
  turnedWell,
  unkey,
  wellOf,
} from '../frontend/src/lib/rack/index.ts';

export {
  COLS,
  CORNER_WELLS,
  FLUIDX_RACK_ID,
  RACK_ID,
  ROW_LETTERS,
  ROWS,
  TUBE_ID,
  WELLS,
  alignFrame,
  alignReadings,
  apply,
  boxBlur,
  codeOptions,
  components,
  fillOrder,
  findSquares,
  fitLattice,
  flipMapping,
  grayFromRgba,
  homography,
  invert,
  isTubeId,
  looksLikeDataMatrix,
  mergeReadings,
  move,
  normalizeId,
  orient,
  otsu,
  parseWell,
  photoName,
  placementStateOf,
  rotate,
  rowFillOrder,
  sequenceFit,
  turnedWell,
  wellOf,
};

const run = promisify(execFile);
const WASM = new URL('./vendor/zxing-wasm/reader/zxing_reader.wasm', import.meta.url);
let ready = null;
function zxing() {
  ready ??= prepareZXingModule({ overrides: { wasmBinary: readFileSync(WASM) }, fireImmediately: true });
  return ready;
}

/** Longest side the photos are read at (a 12 MP phone photo is kept whole). */
const MAX_SIDE = 4096;

// ---------------------------------------------------------------- pixels

/** Grey images from PGM bytes (ffmpeg's image2pipe; several frames back to back). */
export function parsePgm(buf) {
  const out = [];
  let at = 0;
  while (at < buf.length) {
    const head = buf.subarray(at, at + 64).toString('latin1');
    const m = head.match(/^P5\s+(\d+)\s+(\d+)\s+(\d+)\s/);
    if (!m) break;
    const width = +m[1];
    const height = +m[2];
    const start = at + m[0].length;
    out.push({ width, height, data: buf.subarray(start, start + width * height) });
    at = start + width * height;
  }
  return out;
}

const SCALE = `scale='if(gt(iw,ih),min(${MAX_SIDE},iw),-2)':'if(gt(iw,ih),-2,min(${MAX_SIDE},ih))'`;

/** A photo's pixels, grey, its longest side at most MAX_SIDE. */
export async function loadPhoto(path) {
  const { stdout } = await run('ffmpeg', ['-v', 'error', '-i', path, '-frames:v', '1', '-vf', SCALE, '-f', 'image2pipe', '-vcodec', 'pgm', '-'], {
    encoding: 'buffer',
    maxBuffer: 1 << 26,
  });
  const [img] = parsePgm(stdout);
  if (!img) throw new Error('not an image ffmpeg can read');
  return img;
}

// ---------------------------------------------------------------- decoding

function crop(img, cx, cy, half) {
  const s = Math.max(8, 2 * Math.round(half));
  const x0 = Math.round(cx - s / 2);
  const y0 = Math.round(cy - s / 2);
  const data = new Uint8Array(s * s);
  for (let y = 0; y < s; y++) {
    const Y = Math.min(img.height - 1, Math.max(0, y0 + y)) * img.width;
    for (let x = 0; x < s; x++) data[y * s + x] = img.data[Y + Math.min(img.width - 1, Math.max(0, x0 + x))];
  }
  return { s, data, x0, y0 };
}

function stretch(c) {
  const sorted = Uint8Array.from(c.data).sort();
  const lo = sorted[Math.floor(sorted.length * 0.05)];
  const hi = sorted[Math.floor(sorted.length * 0.98)];
  const k = 255 / Math.max(1, hi - lo);
  const data = new Uint8Array(c.data.length);
  for (let i = 0; i < data.length; i++) data[i] = Math.max(0, Math.min(255, (c.data[i] - lo) * k));
  return { ...c, data };
}

/**
 * Bilinear enlargement to S × S, as the RGBA pixels zxing-wasm takes. Each column's source pixel and weight are
 * the same on every row: worked out once (the same arithmetic per pixel as before, so the same bytes).
 */
function enlarge(c, S) {
  const out = new Uint8ClampedArray(S * S * 4);
  const k = c.s / S;
  const last = c.s - 1.001;
  const xs = new Int32Array(S);
  const axs = new Float64Array(S);
  for (let x = 0; x < S; x++) {
    const fx = Math.min(last, Math.max(0, (x + 0.5) * k - 0.5));
    xs[x] = fx | 0;
    axs[x] = fx - xs[x];
  }
  const d = c.data;
  for (let y = 0; y < S; y++) {
    const fy = Math.min(last, Math.max(0, (y + 0.5) * k - 0.5));
    const y0 = fy | 0;
    const ay = fy - y0;
    const row = y0 * c.s;
    let o = y * S * 4;
    for (let x = 0; x < S; x++, o += 4) {
      const ax = axs[x];
      const i0 = row + xs[x];
      const v = (d[i0] * (1 - ax) + d[i0 + 1] * ax) * (1 - ay) + (d[i0 + c.s] * (1 - ax) + d[i0 + c.s + 1] * ax) * ay;
      out[o] = out[o + 1] = out[o + 2] = v;
      out[o + 3] = 255;
    }
  }
  return { width: S, height: S, data: out };
}

const OPTIONS = { formats: ['DataMatrix'], tryHarder: true, tryRotate: true, tryInvert: true, tryDownscale: false };

/**
 * Data Matrix codes in a square around (cx, cy), the square `half`·2 px wide, enlarged to each size in turn,
 * plain then contrast-stretched, with both of zxing's binarizers, until one reads. `many`: all codes in the
 * square (the rack's code beside tubes), with their centres in the image's pixels.
 */
export async function decodeAround(img, cx, cy, half, { sizes = [300, 450, 200, 600], halves = [0.8, 1, 1.4], many = false } = {}) {
  await zxing();
  for (const hk of halves) {
    const plain = crop(img, cx, cy, half * hk);
    for (const pre of [plain, null]) {
      const c = pre ?? stretch(plain);
      for (const S of sizes) {
        // One enlargement for both binarizers.
        const image = enlarge(c, S);
        for (const binarizer of ['LocalAverage', 'GlobalHistogram']) {
          const found = await readBarcodes(image, { ...OPTIONS, binarizer, maxNumberOfSymbols: many ? 8 : 1 });
          const valid = found.filter(r => r.isValid && r.text);
          if (!valid.length) continue;
          const k = c.s / S;
          return valid.map(r => {
            const p = r.position;
            const mx = (p.topLeft.x + p.topRight.x + p.bottomLeft.x + p.bottomRight.x) / 4;
            const my = (p.topLeft.y + p.topRight.y + p.bottomLeft.y + p.bottomRight.y) / 4;
            return { text: r.text.trim(), x: c.x0 + mx * k, y: c.y0 + my * k, isMirrored: !!r.isMirrored };
          });
        }
      }
    }
  }
  return [];
}

/**
 * One photo read: its tubes' codes on a lattice, the rack's code if seen, and the photo's window of 8 × 12
 * when its extent is certain. `img`: grey pixels. Returns { tubes: Map("i,j" → id), seen: Set("i,j" with a code
 * square not read), rack: { text, at: [i, j] } | null, codes: number }.
 */
export async function readOne(img) {
  let squares = findSquares(img, 1000);
  if (squares.length < 20) squares = findSquares(img, 2000);
  const hits = [];
  for (const s of squares) {
    const [hit] = await decodeAround(img, s.x, s.y, s.size);
    s.text = null;
    if (hit) hits.push({ s, hit, off: Math.hypot(hit.x - s.x, hit.y - s.y) / s.size });
  }
  // A code goes to the square it is in, once: a blob beside a tube (an edge, glare) can give that tube's code too.
  // The same ID read in another place stays: two wells with one ID are for the person to see.
  const isIn = (s, hit) => Math.hypot(hit.x - s.x, hit.y - s.y) <= s.size;
  for (const { s, hit } of hits.sort((a, b) => a.off - b.off)) {
    if (squares.some(q => q.text === hit.text && isIn(q, hit))) continue;
    let at = isIn(s, hit) ? s : squares.find(q => !q.text && isIn(q, hit));
    if (!at) squares.push((at = { x: hit.x, y: hit.y, size: s.size }));
    at.text = hit.text;
  }
  // A mirrored photo is turned back, as the browser does: its grid is then the one of a plain photo.
  if (hits.length >= 4 && hits.filter(h => h.hit.isMirrored).length > hits.length / 2) {
    img = flipGrayX(img);
    for (const s of squares) s.x = img.width - 1 - s.x;
  }
  // A code shaped like a rack's ID is the rack's, wherever it sits (a photo of part of the rack).
  const rackSquare = squares.find(s => RACK_ID.test(s.text ?? ''));
  if (rackSquare) squares = squares.filter(s => s !== rackSquare);
  const readSizes = squares.filter(s => s.text).map(s => s.size).sort((a, b) => a - b);
  const lattice = fitLattice(squares, s => looksLikeDataMatrix(img, s, readSizes[readSizes.length >> 1]));
  if (!lattice) {
    // Too few for a grid (a photo of one tube, or of a few): the codes read, without places; the whole photo too.
    // A tube's side barcode (Code 128, the same ID) is read too.
    const loose = new Set(squares.filter(s => s.text).map(s => s.text));
    await zxing();
    const rgba = new Uint8ClampedArray(img.width * img.height * 4);
    for (let i = 0; i < img.data.length; i++) rgba[4 * i] = rgba[4 * i + 1] = rgba[4 * i + 2] = img.data[i];
    const whole = { ...OPTIONS, formats: ['DataMatrix', 'Code128'], tryDownscale: true, maxNumberOfSymbols: 8 };
    for (const r of await readBarcodes({ width: img.width, height: img.height, data: rgba }, whole)) if (r.isValid && r.text) loose.add(r.text.trim());
    if (rackSquare) loose.add(rackSquare.text);
    return { tubes: new Map(), seen: new Set(), rack: null, loose: [...loose], codes: loose.size, lattice: false };
  }
  const { nodes, H, pitch } = lattice;
  // The rack's own code sits one pitch beyond a corner tube, so it can land on the lattice as a 13th column (or a
  // 9th row) holding only it: taken off the grid as the rack's code.
  let rack = null;
  for (let pass = 0; pass < 2 && !rackSquare; pass++) {
    const all = [...nodes.keys()].map(unkey);
    const lo0 = [Math.min(...all.map(c => c[0])), Math.min(...all.map(c => c[1]))];
    const hi0 = [Math.max(...all.map(c => c[0])), Math.max(...all.map(c => c[1]))];
    for (const [axis, at, inward, limit] of [
      [0, lo0[0], 1, COLS],
      [0, hi0[0], -1, COLS],
      [1, lo0[1], 1, ROWS],
      [1, hi0[1], -1, ROWS],
    ]) {
      if (hi0[axis] - lo0[axis] + 1 <= limit) continue;
      const line = [...nodes].filter(([k]) => unkey(k)[axis] === at);
      if (line.length !== 1) continue;
      const [k, p] = line[0];
      const c = unkey(k);
      const corner = [...c];
      corner[axis] += inward;
      nodes.delete(k);
      rack ??= { text: p.text, at: c, corner, x: p.x, y: p.y, size: p.size };
      break;
    }
  }
  const tubes = new Map();
  const seen = new Set();
  const decodedSizes = [...nodes.values()].filter(p => p.text).map(p => p.size).sort((a, b) => a - b);
  const allSizes = [...nodes.values()].map(p => p.size).sort((a, b) => a - b);
  const side = decodedSizes[decodedSizes.length >> 1] || allSizes[allSizes.length >> 1] || pitch * 0.36;
  for (const [k, p] of nodes)
    if (p.text) tubes.set(k, p.text);
    else if (looksLikeDataMatrix(img, p, side)) seen.add(k);
  // The nodes inside the tubes' extent not read: a second, harder look where the grid says the code is (a
  // square seen first; nodes with nothing seen, a hole or glare, only when few: each costs ~60 decodes).
  const coords = [...(tubes.size || seen.size ? [...tubes.keys(), ...seen] : nodes.keys())].map(unkey);
  const lo = [Math.min(...coords.map(c => c[0])), Math.min(...coords.map(c => c[1]))];
  const hi = [Math.max(...coords.map(c => c[0])), Math.max(...coords.map(c => c[1]))];
  const holes = [];
  for (let i = lo[0]; i <= hi[0]; i++) for (let j = lo[1]; j <= hi[1]; j++) if (!tubes.has(key(i, j)) && !seen.has(key(i, j))) holes.push(key(i, j));
  for (const k of [...seen, ...(holes.length <= 12 ? holes : [])]) {
    const [x, y] = apply(H, unkey(k));
    const [hit] = await decodeAround(img, x, y, side, { sizes: [250, 350, 500, 700], halves: [0.7, 0.9, 1.2, 1.6] });
    if (!hit || Math.hypot(hit.x - x, hit.y - y) > side) continue;
    seen.delete(k);
    // The rack's code read only now, on a node of its own beyond the tubes.
    if (RACK_ID.test(hit.text)) {
      const c = unkey(k);
      rack ??= { text: hit.text, at: c };
    } else tubes.set(k, hit.text);
  }
  if (rack && seen.has(key(...rack.at))) seen.delete(key(...rack.at));
  // The tubes' extent without the rack's code, and the corner tube the code is beside.
  const held = [...tubes.keys(), ...seen].map(unkey);
  if (held.length) {
    lo[0] = Math.min(...held.map(c => c[0]));
    lo[1] = Math.min(...held.map(c => c[1]));
    hi[0] = Math.max(...held.map(c => c[0]));
    hi[1] = Math.max(...held.map(c => c[1]));
  }
  const cornerOf = at => at.map((v, a) => Math.max(lo[a], Math.min(hi[a], Math.round(v))));
  if (rack) rack.corner = cornerOf(rack.at);
  // The rack's code: beyond a corner of the extent, one pitch out along either side.
  const ids = new Set(tubes.values());
  if (rackSquare) rack = { text: rackSquare.text, at: apply(invert(H), [rackSquare.x, rackSquare.y]), corner: cornerOf(apply(invert(H), [rackSquare.x, rackSquare.y])) };
  if (!rack) {
    // Undecoded detected square ~1 pitch beyond a corner (excluded from lattice.nodes by 12x8 bounds).
    const Hi = invert(H);
    const cornerSites = [
      [lo[0] - 0.95, lo[1]],
      [hi[0] + 0.95, hi[1]],
      [hi[0] + 0.95, lo[1]],
      [lo[0] - 0.95, hi[1]],
      [lo[0], lo[1] - 0.95],
      [hi[0], hi[1] + 0.95],
      [hi[0], lo[1] - 0.95],
      [lo[0], hi[1] + 0.95],
    ];
    for (const s of squares) {
      if (s.text) continue;
      const at = apply(Hi, [s.x, s.y]);
      if (!Number.isFinite(at[0]) || !Number.isFinite(at[1])) continue;
      if (cornerSites.some(([si, sj]) => Math.hypot(at[0] - si, at[1] - sj) <= 0.35)) {
        rack = { text: null, at, corner: cornerOf(at), x: s.x, y: s.y, size: s.size };
        break;
      }
    }
  }
  // The rack's code where its square is (printed on the rack, often less sharp than the tubes').
  if (rack && !rack.text) {
    // Its print is blurrier than the tubes': the square's centre nudged a little each way too.
    // Where the grid puts it first: its square's own centre is pulled off by the label it is printed on.
    const d = pitch * 0.08;
    const [gx, gy] = apply(H, rack.at);
    const tries = [[gx, gy], [rack.x, rack.y], ...[[d, d], [-d, -d], [d, -d], [-d, d]].map(([dx, dy]) => [gx + dx, gy + dy])];
    for (const [x, y] of tries) {
      const [hit] = await decodeAround(img, x, y, side, { sizes: [250, 350, 500, 700], halves: [0.7, 0.9, 1.2, 1.6] });
      if (hit && !ids.has(hit.text)) {
        rack.text = hit.text;
        break;
      }
    }
  }
  if (rack) {
    for (const k of ['x', 'y', 'size']) delete rack[k];
    if (!rack.text) rack = null;
  }
  // Not seen yet: one pitch out from each corner, along the long side first (where it was on the racks seen),
  // the spot nudged a little each way.
  const corners = [
    [lo[0], lo[1], -1, 0],
    [hi[0], hi[1], 1, 0],
    [hi[0], lo[1], 1, 0],
    [lo[0], hi[1], -1, 0],
    [lo[0], lo[1], 0, -1],
    [hi[0], hi[1], 0, 1],
    [hi[0], lo[1], 0, -1],
    [lo[0], hi[1], 0, 1],
  ];
  const d = 0.08;
  if (!rack)
    search: for (const [i, j, di, dj] of corners)
      for (const [ni, nj] of [[0, 0], [d, d], [-d, -d], [d, -d], [-d, d]]) {
        const at = [i + di * 0.95 + ni, j + dj * 0.95 + nj];
        const [x, y] = apply(H, at);
        if (x < 0 || y < 0 || x >= img.width || y >= img.height) continue;
        const [hit] = await decodeAround(img, x, y, side, { sizes: [250, 350, 500, 700], halves: [0.7, 0.9, 1.2, 1.6] });
        if (!hit || ids.has(hit.text)) continue;
        rack = { text: hit.text, at, corner: [i, j] };
        break search;
      }
  return { tubes, seen, rack, codes: tubes.size, lattice: true, extent: { lo, hi } };
}
