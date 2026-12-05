import { execFileSync } from 'node:child_process'
import { createHash } from 'node:crypto'
import { existsSync, readFileSync } from 'node:fs'
import { deflateSync } from 'node:zlib'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { parseImmatureId, type ImmatureIdResult } from '../identifyResult'
import { serverRanking, type ServerAnswer } from '../identifyOnline'
import {
  center70Crop,
  center70CropBox,
  center70EncoderInput,
  compositeRgbaOnBlack,
  decodeImmatureLogits,
  evalImmatureBeta,
  IMMATURE_MODEL_VERSION,
  IMMATURE_ROLES,
  l2NormalizeBioFeature,
  LIFESTAGE_CLASSES,
  parseImmatureBundle,
  parseLifeStageHead,
  routeImmatureLifeStage,
  runLifeStageHead,
  type HeadMeta,
  type ImmatureCalibratorMeta,
  type ImmatureHierarchyMeta,
  type ImmatureTaxonomyMeta,
} from '../offlineId'
import { createEngine } from '../offlineEngine'

const STAGE_DIR = '/home/manuel/agent-work/immature_deploy_20261205/hf_stage/immature_v1'
const GOLDEN_PATH = '/home/manuel/agent-work/immature_deploy_20261205/test_fixtures/immature_golden_20.json'
const LIFESTAGE_BIN_PATH = `${STAGE_DIR}/lifestage_head_cs6t_fp16.bin`
const LIFESTAGE_GOLDEN_PATH = '/home/manuel/agent-work/immature_deploy_20261205/test_fixtures/lifestage_golden_20.json'
const HAS_STAGE = existsSync(`${STAGE_DIR}/head_immature_c1_s101_int8.onnx`) && existsSync(GOLDEN_PATH)
const HAS_LIFESTAGE_STAGE = existsSync(LIFESTAGE_BIN_PATH) && existsSync(LIFESTAGE_GOLDEN_PATH)

/** Encode a finite float32 as IEEE-754 float16 (for compact synthetic life-stage binary fixtures). */
function f32ToF16(val: number): number {
  const u32 = new Uint32Array(new Float32Array([val]).buffer)[0]
  const sign = (u32 >>> 16) & 0x8000
  const exp = ((u32 >>> 23) & 0xff) - 127 + 15
  const mant = u32 & 0x7fffff
  if (val === 0) return sign
  if (exp <= 0) return sign
  if (exp >= 31) return sign | 0x7c00
  return sign | (exp << 10) | ((mant + 0x1000) >>> 13)
}

/** Build a valid wings-lifestage-fp16-bin/1 binary buffer for unit/engine tests. */
function makeSyntheticLifeStageBin(opts: {
  dim: number
  hidden: number
  temperature?: number
  threshold?: number
  mu: number[]
  sd: number[]
  b0: number[]
  b1: number[]
  w0: number[]
  w1: number[]
}): Uint8Array {
  const hdrObj = {
    schema: 'wings-lifestage-fp16-bin/1',
    version: 'lifestage-cs6t-20261014',
    source_sha256: '0'.repeat(64),
    classes: [...LIFESTAGE_CLASSES],
    dim: opts.dim,
    hidden: opts.hidden,
    temperature: opts.temperature ?? 1.0,
    threshold_not_adult: opts.threshold ?? 0.51,
  }
  const hdrBytes = new TextEncoder().encode(JSON.stringify(hdrObj))
  const pad = (4 - ((8 + hdrBytes.length) % 4)) % 4
  const hdrPadded = new Uint8Array(hdrBytes.length + pad)
  hdrPadded.set(hdrBytes)
  hdrPadded.fill(0x20, hdrBytes.length)
  const payloadBytes = (opts.mu.length + opts.sd.length + opts.b0.length + opts.b1.length) * 4 + (opts.w0.length + opts.w1.length) * 2
  const out = new Uint8Array(8 + hdrPadded.length + payloadBytes)
  out.set([0x4c, 0x53, 0x31, 0x00], 0)
  new DataView(out.buffer).setUint32(4, hdrPadded.length, true)
  out.set(hdrPadded, 8)
  let off = 8 + hdrPadded.length
  const putF32 = (arr: number[]) => {
    new Float32Array(out.buffer, off, arr.length).set(arr)
    off += arr.length * 4
  }
  const putF16 = (arr: number[]) => {
    const u16 = new Uint16Array(out.buffer, off, arr.length)
    for (let i = 0; i < arr.length; i++) u16[i] = f32ToF16(arr[i])
    off += arr.length * 2
  }
  putF32(opts.mu)
  putF32(opts.sd)
  putF32(opts.b0)
  putF32(opts.b1)
  putF16(opts.w0)
  putF16(opts.w1)
  return out
}

afterEach(() => {
  vi.unstubAllGlobals()
  vi.restoreAllMocks()
})

describe('ImmLep-v1 center-70% crop, routing, Smooth Beta & parsing', () => {
  it('center70CropBox and center70Crop match Python round(w*0.70) and grey-128 square letterbox', () => {
    expect(center70CropBox(200, 100)).toEqual([30, 15, 170, 85])
    expect(center70CropBox(1024, 768)).toEqual([153, 115, 870, 653])
    expect(center70CropBox(1, 1)).toEqual([0, 0, 1, 1])

    const W = 200, H = 100
    const rgba = new Uint8ClampedArray(W * H * 4)
    for (let i = 0; i < W * H; i++) {
      rgba[i * 4] = 255
      rgba[i * 4 + 1] = 0
      rgba[i * 4 + 2] = 0
      rgba[i * 4 + 3] = 255
    }
    const rgb = center70Crop({ width: W, height: H, data: rgba })
    expect(rgb.length).toBe(224 * 224 * 3)
    // Top row is grey (128, 128, 128) letterbox padding
    expect([rgb[112 * 3], rgb[112 * 3 + 1], rgb[112 * 3 + 2]]).toEqual([128, 128, 128])
    // Center pixel is red (255, 0, 0)
    const c = (112 * 224 + 112) * 3
    expect([rgb[c], rgb[c + 1], rgb[c + 2]]).toEqual([255, 0, 0])

    const x = center70EncoderInput({ width: W, height: H, data: rgba })
    expect(x.length).toBe(3 * 224 * 224)
    expect(x[112]).toBeCloseTo((128 / 255 - 0.48145466) / 0.26862954, 5)
    expect(x[112 * 224 + 112]).toBeCloseTo((1 - 0.48145466) / 0.26862954, 5)
  })

  it('transparent PNG alpha-composites onto black (0,0,0) before center-70% crop with Python parity while keeping grey-128 letterbox', () => {
    // 60x40 RGBA test image with transparent red (255,0,0,0), Sol's semi-transparent pixel (201,41,77,13),
    // semi-transparent green (20,200,80,64), and opaque blue (10,40,220,255).
    const W = 60, H = 40
    const rgba = new Uint8ClampedArray(W * H * 4)
    for (let y = 0; y < H; y++) {
      for (let x = 0; x < W; x++) {
        const i = (y * W + x) * 4
        if (y < H / 2 && x < W / 2) {
          rgba[i] = 255; rgba[i + 1] = 0; rgba[i + 2] = 0; rgba[i + 3] = 0
        } else if (y < H / 2) {
          rgba[i] = 201; rgba[i + 1] = 41; rgba[i + 2] = 77; rgba[i + 3] = 13
        } else if (x < W / 2) {
          rgba[i] = 20; rgba[i + 1] = 200; rgba[i + 2] = 80; rgba[i + 3] = 64
        } else {
          rgba[i] = 10; rgba[i + 1] = 40; rgba[i + 2] = 220; rgba[i + 3] = 255
        }
      }
    }
    const comp = compositeRgbaOnBlack({ width: W, height: H, data: rgba })
    const px = (x: number, y: number) => {
      const i = (y * W + x) * 4
      return [comp.data[i], comp.data[i + 1], comp.data[i + 2], comp.data[i + 3]]
    }
    expect(px(15, 10)).toEqual([0, 0, 0, 255])
    expect(px(45, 10)).toEqual([10, 2, 4, 255])
    expect(px(15, 30)).toEqual([5, 50, 20, 255])
    expect(px(45, 30)).toEqual([10, 40, 220, 255])

    const tsTensor = center70EncoderInput({ width: W, height: H, data: rgba })
    // Letterbox padding at top row stays neutral grey (128,128,128)
    const greyR = (128 / 255 - 0.48145466) / 0.26862954
    expect(tsTensor[112]).toBeCloseTo(greyR, 4)
    // Sample inside TL quadrant (row 70, col 56) -> black (0,0,0), never red 255
    const blkR = (0 - 0.48145466) / 0.26862954
    const blkG = (0 - 0.4578275) / 0.26130258
    const blkB = (0 - 0.40821073) / 0.27577711
    expect(tsTensor[70 * 224 + 56]).toBeCloseTo(blkR, 4)
    expect(tsTensor[224 * 224 + 70 * 224 + 56]).toBeCloseTo(blkG, 4)
    expect(tsTensor[2 * 224 * 224 + 70 * 224 + 56]).toBeCloseTo(blkB, 4)

    // Same-file transparent PNG cross-language parity with Python tools/identifier/immature_id.py when venv is present
    const pyBin = '/home/manuel/agent-work/offline_fusion_20261126/.venv/bin/python'
    if (existsSync(pyBin)) {
      const crc32 = (buf: Uint8Array) => {
        let c = 0xffffffff
        for (let i = 0; i < buf.length; i++) {
          c ^= buf[i]
          for (let k = 0; k < 8; k++) c = (c >>> 1) ^ (0xedb88320 & -(c & 1))
        }
        return (c ^ 0xffffffff) >>> 0
      }
      const chunk = (type: string, data: Uint8Array) => {
        const out = new Uint8Array(12 + data.length)
        const dv = new DataView(out.buffer)
        dv.setUint32(0, data.length, false)
        for (let i = 0; i < 4; i++) out[4 + i] = type.charCodeAt(i)
        out.set(data, 8)
        dv.setUint32(8 + data.length, crc32(out.subarray(4, 8 + data.length)), false)
        return out
      }
      const ihdr = new Uint8Array(13)
      const idv = new DataView(ihdr.buffer)
      idv.setUint32(0, W, false)
      idv.setUint32(4, H, false)
      ihdr[8] = 8; ihdr[9] = 6 // 8-bit RGBA
      const rawScan = new Uint8Array(H * (1 + W * 4))
      for (let y = 0; y < H; y++) {
        rawScan[y * (1 + W * 4)] = 0
        rawScan.set(rgba.subarray(y * W * 4, (y + 1) * W * 4), y * (1 + W * 4) + 1)
      }
      const pngBytes = Buffer.concat([
        Buffer.from([0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]),
        chunk('IHDR', ihdr),
        chunk('IDAT', deflateSync(rawScan)),
        chunk('IEND', new Uint8Array(0)),
      ])
      const pyScript = [
        'import sys, base64',
        'sys.path.insert(0, "/home/manuel/agent-work/immature_deploy_20261205/ithomiini_database/tools/identifier")',
        'import immature_id as m',
        'raw = base64.b64decode(sys.stdin.read())',
        'x = m.crop_center70_tensor(m.open_exif_rgb(raw))',
        'sys.stdout.buffer.write(x.astype("<f4").tobytes())',
      ].join('\n')
      const pyBuf = execFileSync(pyBin, ['-c', pyScript], { input: pngBytes.toString('base64') })
      const pyTensor = new Float32Array(pyBuf.buffer, pyBuf.byteOffset, pyBuf.byteLength / 4)
      expect(pyTensor.length).toBe(tsTensor.length)
      let maxDiff = 0
      for (let i = 0; i < tsTensor.length; i++) {
        const d = Math.abs(tsTensor[i] - pyTensor[i])
        if (d > maxDiff) maxDiff = d
      }
      expect(maxDiff).toBeLessThanOrEqual(1e-4)
    }
  })

  it('routeImmatureLifeStage handles adult, larva, pupa, combined threshold, tie-break, egg, label, and prep', () => {
    expect(routeImmatureLifeStage([0.96, 0.01, 0.01, 0.01, 0.005, 0.005])).toEqual({ action: 'skip', result: null })
    const rLarva = routeImmatureLifeStage([0.02, 0.92, 0.03, 0.01, 0.01, 0.01])
    expect(rLarva.action).toBe('run')
    if (rLarva.action === 'run') {
      expect(rLarva.stage).toBe('larva')
      expect(rLarva.routeScore).toBeCloseTo(0.95, 6)
    }
    const rPupa = routeImmatureLifeStage([0.02, 0.04, 0.88, 0.02, 0.02, 0.02])
    expect(rPupa.action).toBe('run')
    if (rPupa.action === 'run') {
      expect(rPupa.stage).toBe('pupa')
      expect(rPupa.routeScore).toBeCloseTo(0.92, 6)
    }
    // Combined >= 0.85 triggers, < 0.85 skips
    expect(routeImmatureLifeStage([0.05, 0.43, 0.42, 0.05, 0.03, 0.02]).action).toBe('run')
    expect(routeImmatureLifeStage([0.1, 0.5, 0.34, 0.02, 0.02, 0.02])).toEqual({ action: 'skip', result: null })
    // Tie-break: larva before pupa
    const rTie = routeImmatureLifeStage([0.04, 0.45, 0.45, 0.02, 0.02, 0.02])
    expect(rTie.action).toBe('run')
    if (rTie.action === 'run') {
      expect(rTie.stage).toBe('larva')
      expect(rTie.routeScore).toBeCloseTo(0.9, 6)
    }
    // Egg above threshold -> unsupported_stage
    expect(routeImmatureLifeStage([0.08, 0.03, 0.01, 0.85, 0.01, 0.02], 0.51)).toEqual({
      action: 'unsupported_egg',
      result: {
        triggered: false,
        stage: 'egg',
        decision_rank: 'unsupported_stage',
        model_version: IMMATURE_MODEL_VERSION,
        abstain_reason: 'unsupported_stage',
      },
    })
    // Egg below threshold -> skip
    expect(routeImmatureLifeStage([0.45, 0.01, 0.01, 0.49, 0.02, 0.02], 0.6)).toEqual({ action: 'skip', result: null })
    // Label and prep -> skip
    expect(routeImmatureLifeStage({ adult: 0.01, larva: 0.01, pupa: 0.01, egg: 0.01, label: 0.95, prep: 0.01 })).toEqual({ action: 'skip', result: null })
    expect(routeImmatureLifeStage({ adult: 0.01, larva: 0.01, pupa: 0.01, egg: 0.01, label: 0.01, prep: 0.95 })).toEqual({ action: 'skip', result: null })
  })

  it('parseImmatureId and serverRanking expose typed ImmatureIdResult cleanly and reject malformed payloads', () => {
    const validTriggered: ImmatureIdResult = {
      triggered: true,
      stage: 'larva',
      route_score: 0.9812,
      decision_rank: 'species',
      family: { name: 'Erebidae', prob: 0.9987, raw_prob: 0.9884 },
      genus: { name: 'Syntomeida', prob: 0.9917, raw_prob: 0.9859 },
      species: { name: 'Syntomeida epilais', prob: 0.9387, raw_prob: 0.9859 },
      top3_genera: [{ name: 'Syntomeida', family: 'Erebidae', prob: 0.9917, raw_prob: 0.9859 }],
      cutoffs: { species: 0.9, genus: 0.85, family: 0.85 },
      model_version: IMMATURE_MODEL_VERSION,
      abstain_reason: null,
    }
    const validEgg: ImmatureIdResult = {
      triggered: false,
      stage: 'egg',
      decision_rank: 'unsupported_stage',
      model_version: IMMATURE_MODEL_VERSION,
      abstain_reason: 'unsupported_stage',
    }
    expect(parseImmatureId(validTriggered)).toEqual(validTriggered)
    expect(parseImmatureId(validEgg)).toEqual(validEgg)
    const inconsistentAbstain: ImmatureIdResult = {
      ...validTriggered,
      decision_rank: 'abstain',
      family: null,
      genus: null,
      species: null,
      abstain_reason: 'inconsistent_taxonomy',
    }
    expect(parseImmatureId(inconsistentAbstain)).toEqual(inconsistentAbstain)
    // Non-abstain payloads MUST carry non-null family/genus/species
    expect(parseImmatureId({ ...validTriggered, family: null })).toBeNull()
    expect(parseImmatureId(null)).toBeNull()
    expect(parseImmatureId({ triggered: true, stage: 'adult' })).toBeNull()
    expect(parseImmatureId({ triggered: false, stage: 'larva', decision_rank: 'unsupported_stage', model_version: 'x' })).toBeNull()

    const baseAnswer: ServerAnswer = {
      species: [['Mechanitis polymnia', 0.8]],
      subspecies: [],
      genus: [['Mechanitis', 0.85]],
      crop: 'success',
      wingBox: null,
      prior: null,
      ms: 500,
      immature_id: validTriggered,
    }
    expect(serverRanking(baseAnswer).immatureId).toEqual(validTriggered)
    expect(serverRanking({ ...baseAnswer, immature_id: null }).immatureId).toBeNull()
  })

  it('evalImmatureBeta is strictly monotonic', () => {
    const params = { a: 1.079031, b: 0.728683, c: -0.362136 }
    let prev = -1
    for (let i = 1; i < 200; i++) {
      const y = evalImmatureBeta(i / 200, params)
      expect(y).toBeGreaterThan(prev)
      prev = y
    }
  })
})

describe.skipIf(!HAS_STAGE)('WASM onnxruntime-web 20/20 golden parity on head_immature_c1_s101_int8.onnx', () => {
  it('reproduces all 20 DEV golden vectors with max |prob diff| <= 1e-4 and 20/20 exact decision_rank & taxa', async () => {
    const ort = await import('onnxruntime-web/wasm')
    ort.env.wasm.numThreads = 1
    const modelBytes = readFileSync(`${STAGE_DIR}/head_immature_c1_s101_int8.onnx`)
    const hier = JSON.parse(readFileSync(`${STAGE_DIR}/w2_hierarchy_meta.json`, 'utf8')) as ImmatureHierarchyMeta
    const cal = JSON.parse(readFileSync(`${STAGE_DIR}/w2_calibrator_frozen.json`, 'utf8')) as ImmatureCalibratorMeta
    const tax = JSON.parse(readFileSync(`${STAGE_DIR}/immature_taxonomy_names.json`, 'utf8')) as ImmatureTaxonomyMeta
    const bundle = parseImmatureBundle(hier, cal, tax)
    const golden = JSON.parse(readFileSync(GOLDEN_PATH, 'utf8')) as {
      n: number
      items: {
        dev_idx: number
        stage: 'larva' | 'pupa'
        feat: number[]
        expected: {
          decision_rank: 'species' | 'genus' | 'family' | 'abstain'
          family: string
          genus: string
          species: string
          raw_p_fam: number
          raw_p_gen: number
          raw_p_sp: number
          cal_p_fam: number
          cal_p_gen: number
          cal_p_sp: number
          top3_genera: string[]
        }
      }[]
    }

    const sess = await ort.InferenceSession.create(modelBytes, { executionProviders: ['wasm'], graphOptimizationLevel: 'all' })
    try {
      expect(golden.items).toHaveLength(20)
      let maxDiff = 0
      const ranks = new Set<string>()
      for (const it of golden.items) {
        const feat = l2NormalizeBioFeature(it.feat)
        const out = await sess.run({ [sess.inputNames[0]]: new ort.Tensor('float32', feat, [1, 1024]) })
        const outTensor = out[sess.outputNames[0]]
        const res = decodeImmatureLogits(outTensor.data as Float32Array, bundle, it.stage, 0.96)
        ;(outTensor as { dispose?: () => void }).dispose?.()

        const exp = it.expected
        ranks.add(res.decision_rank)
        expect(res.triggered).toBe(true)
        expect(res.stage).toBe(it.stage)
        expect(res.decision_rank).toBe(exp.decision_rank)
        expect(res.family).not.toBeNull()
        expect(res.genus).not.toBeNull()
        expect(res.species).not.toBeNull()
        expect(res.family!.name).toBe(exp.family)
        expect(res.genus!.name).toBe(exp.genus)
        expect(res.species!.name).toBe(exp.species)
        expect(res.top3_genera.map(g => g.name)).toEqual(exp.top3_genera)
        expect(res.top3_genera[0].prob).toBe(res.genus!.prob)
        expect(res.top3_genera[0].family).toBe(res.family!.name)
        expect(res.abstain_reason).toBe(exp.decision_rank === 'abstain' ? 'below_family_threshold' : null)
        expect(res.species!.prob).toBeLessThanOrEqual(res.genus!.prob)
        expect(res.genus!.prob).toBeLessThanOrEqual(res.family!.prob)

        const diff = Math.max(
          Math.abs(res.family!.raw_prob - exp.raw_p_fam),
          Math.abs(res.genus!.raw_prob - exp.raw_p_gen),
          Math.abs(res.species!.raw_prob - exp.raw_p_sp),
          Math.abs(res.family!.prob - exp.cal_p_fam),
          Math.abs(res.genus!.prob - exp.cal_p_gen),
          Math.abs(res.species!.prob - exp.cal_p_sp),
        )
        expect(diff).toBeLessThanOrEqual(1e-4)
        if (diff > maxDiff) maxDiff = diff
      }
      expect(ranks).toEqual(new Set(['species', 'genus', 'family', 'abstain']))
      expect(maxDiff).toBeLessThanOrEqual(1e-4)
    } finally {
      await sess.release()
    }
  })

  it('audits 847/852 taxonomy coherence and suppresses all 5 conflicting leaves [649,719,784,806,851] and incompatible genera', () => {
    const hier = JSON.parse(readFileSync(`${STAGE_DIR}/w2_hierarchy_meta.json`, 'utf8')) as ImmatureHierarchyMeta
    const cal = JSON.parse(readFileSync(`${STAGE_DIR}/w2_calibrator_frozen.json`, 'utf8')) as ImmatureCalibratorMeta
    const tax = JSON.parse(readFileSync(`${STAGE_DIR}/immature_taxonomy_names.json`, 'utf8')) as ImmatureTaxonomyMeta
    const bundle = parseImmatureBundle(hier, cal, tax)

    expect(bundle.nLeaves).toBe(852)
    expect([...bundle.incompatibleLeaves].sort((a, b) => a - b)).toEqual([649, 719, 784, 806, 851])
    expect(bundle.nLeaves - bundle.incompatibleLeaves.size).toBe(847)
    const incompatGenNames = new Set([...bundle.incompatibleGenera].map(g => bundle.genNames[g]))
    expect(incompatGenNames).toEqual(new Set(['Sesia', 'Psara', 'Hygrochroa', 'Anastrus']))

    for (const leaf of [649, 719, 784, 806, 851]) {
      const logits = new Float64Array(bundle.nLeaves).fill(-20)
      logits[leaf] = 20
      const res = decodeImmatureLogits(logits, bundle, 'larva', 0.96)
      expect(res.decision_rank).toBe('abstain')
      expect(res.abstain_reason).toBe('inconsistent_taxonomy')
      expect(res.family).toBeNull()
      expect(res.genus).toBeNull()
      expect(res.species).toBeNull()
      expect(res.top3_genera).toHaveLength(3)
      for (const g of res.top3_genera) expect(incompatGenNames.has(g.name)).toBe(false)
    }

    // Mixed-mass Sol F1 test: 0.33 on conflicting leaf 649 (Sesiidae/Biblis hyperia) + 0.34 on coherent
    // Sesiidae leaf 839 + 0.33 on leaf 0 -> conflicting mass must NOT support confirmed Sesiidae (0.34 -> 75.29% < 85%)
    const mixedLogits = new Float64Array(bundle.nLeaves).fill(-100)
    mixedLogits[649] = Math.log(0.33)
    mixedLogits[839] = Math.log(0.34)
    mixedLogits[0] = Math.log(0.33)
    const resMixed = decodeImmatureLogits(mixedLogits, bundle, 'larva', 0.95)
    expect(resMixed.decision_rank).toBe('abstain')
    expect(resMixed.abstain_reason).toBe('below_family_threshold')
    expect(resMixed.family?.name).toBe('Sesiidae')
    expect(resMixed.family?.raw_prob).toBeCloseTo(0.34, 4)
    expect(resMixed.family?.prob).toBeCloseTo(0.7529, 4)
    expect(resMixed.family!.prob).toBeLessThan(0.85)
    expect(resMixed.top3_genera.map(g => g.name)).not.toContain('Sesia')

    // Conflicting mass must NOT pick the winning family: 0.06 leaf 649 + 0.46 Sesiidae leaf 839 + 0.48 Cossidae leaf 0
    const flipLogits = new Float64Array(bundle.nLeaves).fill(-100)
    flipLogits[649] = Math.log(0.06)
    flipLogits[839] = Math.log(0.46)
    flipLogits[0] = Math.log(0.48)
    const resFlip = decodeImmatureLogits(flipLogits, bundle, 'larva', 0.95)
    expect(resFlip.decision_rank).toBe('family')
    expect(resFlip.family?.name).toBe('Cossidae')
    expect(resFlip.family?.raw_prob).toBeCloseTo(0.48, 4)
    expect(resFlip.family?.prob).toBeCloseTo(0.8716, 4)

    // Even as runner-up behind a coherent species, Sesia (leaf 649) must never appear in top3_genera
    const runnerLogits = new Float64Array(bundle.nLeaves).fill(-20)
    runnerLogits[0] = 20
    runnerLogits[649] = 15
    const resRunner = decodeImmatureLogits(runnerLogits, bundle, 'pupa', 0.95)
    expect(resRunner.decision_rank).toBe('species')
    expect(resRunner.abstain_reason).toBeNull()
    expect(resRunner.top3_genera).toHaveLength(3)
    expect(resRunner.top3_genera.map(g => g.name)).not.toContain('Sesia')
  })
})

describe.skipIf(!HAS_LIFESTAGE_STAGE)('FP16 life-stage MLP 20/20 golden parity on lifestage_head_cs6t_fp16.bin', () => {
  it('reproduces all 20 golden vectors within max |prob diff| <= 1e-4 and L2-normalizes raw encoder features', () => {
    const raw = readFileSync(LIFESTAGE_BIN_PATH)
    const buf = raw.buffer.slice(raw.byteOffset, raw.byteOffset + raw.byteLength) as ArrayBuffer
    const head = parseLifeStageHead(buf)
    expect(head.schema).toBe('wings-lifestage-fp16-bin/1')
    expect(head.dim).toBe(1024)
    expect(head.hidden).toBe(512)
    expect(head.thresholdNotAdult).toBeCloseTo(0.510004, 5)

    const golden = JSON.parse(readFileSync(LIFESTAGE_GOLDEN_PATH, 'utf8')) as {
      items: { feat: number[]; probs: number[] }[]
    }
    expect(golden.items).toHaveLength(20)
    let maxDiff = 0
    for (const it of golden.items) {
      const f = Float32Array.from(it.feat)
      const out = runLifeStageHead(head, f)
      const got = LIFESTAGE_CLASSES.map(c => out.probs[c])
      expect(out.notAdult).toBeCloseTo(1 - out.probs.adult, 10)
      let expTop = 0, gotTop = 0
      for (let k = 0; k < 6; k++) {
        if (it.probs[k] > it.probs[expTop]) expTop = k
        if (got[k] > got[gotTop]) gotTop = k
        const d = Math.abs(got[k] - it.probs[k])
        if (d > maxDiff) maxDiff = d
        expect(d).toBeLessThanOrEqual(1e-4)
      }
      expect(gotTop).toBe(expTop)
    }
    expect(maxDiff).toBeLessThanOrEqual(1e-4)

    // Raw un-normalized BioCLIP feature (e.g. scaled by 17.5x) produces identical probabilities
    const scaled = Float32Array.from(golden.items[0].feat, v => v * 17.5)
    const outScaled = runLifeStageHead(head, scaled)
    const outUnit = runLifeStageHead(head, Float32Array.from(golden.items[0].feat))
    for (const c of LIFESTAGE_CLASSES) expect(outScaled.probs[c]).toBeCloseTo(outUnit.probs[c], 6)

    // Malformed buffers fail closed
    expect(() => parseLifeStageHead(new ArrayBuffer(4))).toThrow(/truncated/)
    expect(() => parseLifeStageHead(new Uint8Array([0, 0, 0, 0, 0, 0, 0, 0]).buffer)).toThrow(/magic/)
  })
})

describe('offlineEngine ImmLep-v1 lifecycle and full-BioCLIP-only guard', () => {
  const BASE = 'https://immature.test/prueba-offline/'
  const sha = (b: Uint8Array) => createHash('sha256').update(b).digest('hex')

  const legacyMeta: HeadMeta = {
    schema: 'ithomiini-offline-head/2',
    head_sha256: 'legacy',
    weights: 'head_6fa6ab78_fp16.bin',
    rows: 2,
    dim: 2,
    K: 1,
    s: 30,
    ln_eps: 1e-5,
    ln_w: [1, 1],
    ln_b: [0, 0],
    species: ['Sp a', 'Sp b'],
    leaf2sp: [0, 1],
    leaves: ['Sp a', 'Sp b'],
    is_ssp: '00',
    geo: null,
    full_photo_overrides: [],
  }
  const legacyBin = new Uint8Array(new Uint16Array([0x3c00, 0, 0, 0x3c00]).buffer)

  const miniHier: ImmatureHierarchyMeta = {
    schema: 'immlep_hierarchy_meta/1',
    n_leaves: 3,
    n_sp: 3,
    n_gen: 3,
    n_fam: 2,
    leaf_to_fam: [0, 0, 1],
    leaf_to_gen: [0, 1, 2],
    fam_to_gen_idx: { '0': [0, 1], '1': [2] },
    gen_to_sp_idx: { '0': [0], '1': [1], '2': [2] },
  }
  const miniCal: ImmatureCalibratorMeta = {
    schema: 'immlep_w2_calibrator_frozen/1',
    winning_method: 'smooth_beta_3dof',
    calibrator_params: {
      fam: { a: 1.5, b: 1.0, c: 2.0 },
      gen: { a: 1.0, b: 1.0, c: 0.2 },
      sp: { a: 1.0, b: 0.8, c: -0.2 },
    },
    cutoffs: { tau_sp: 0.9, tau_gen: 0.85, tau_fam: 0.85 },
    tau_route_star: 0.85,
  }
  const miniTax: ImmatureTaxonomyMeta = {
    schema: 'immlep_taxonomy_names/1',
    n_sp: 3,
    n_gen: 3,
    n_fam: 2,
    sp_names: ['Syntomeida epilais', 'Heliconius erato', 'Morpho helenor'],
    gen_names: ['Syntomeida', 'Heliconius', 'Morpho'],
    fam_names: ['Erebidae', 'Nymphalidae'],
    gen_to_fam_idx: [0, 0, 1],
  }

  // Synthetic dim=2, hidden=3 FP16 life-stage MLP:
  //   feat ~ [1, 0]  -> h = [gelu(6), 0, 0] -> adult (~0.999)
  //   feat ~ [0, 1]  -> h = [0, gelu(6), 0] -> larva (~0.999)
  //   feat ~ [-1, 0] -> h = [0, 0, gelu(6)] -> egg   (~0.999)
  const miniLifeStageBin = makeSyntheticLifeStageBin({
    dim: 2,
    hidden: 3,
    temperature: 1.0,
    threshold: 0.51,
    mu: [0, 0],
    sd: [1, 1],
    b0: [0, 0, 0],
    b1: [0, 0, 0, 0, 0, 0],
    // w0: [3, 2] -> row0=[6,0], row1=[0,6], row2=[-6,0]
    w0: [6, 0, 0, 6, -6, 0],
    // w1: [6, 3] -> adult=[2,0,0], larva=[0,2,0], pupa=[0,0,0], egg=[0,0,2], label=[0,0,0], prep=[0,0,0]
    w1: [2, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0, 2, 0, 0, 0, 0, 0, 0],
  })

  const BYTES: Record<string, Uint8Array> = {
    'wing_seg_s2.onnx': new Uint8Array([1, 2, 3, 4]),
    'bioclip25h_visual_int8.onnx': new Uint8Array([10, 11, 12, 13]),
    'student_W2_int8.onnx': new Uint8Array([20, 21, 22, 23]),
    'head_6fa6ab78.json': new TextEncoder().encode(JSON.stringify(legacyMeta)),
    'head_6fa6ab78_fp16.bin': legacyBin,
    'head_immature_c1_s101_int8.onnx': new Uint8Array([77, 78, 79, 80]),
    'w2_hierarchy_meta.json': new TextEncoder().encode(JSON.stringify(miniHier)),
    'w2_calibrator_frozen.json': new TextEncoder().encode(JSON.stringify(miniCal)),
    'immature_taxonomy_names.json': new TextEncoder().encode(JSON.stringify(miniTax)),
    'lifestage_head_cs6t_fp16.bin': miniLifeStageBin,
  }

  function memoryEnv() {
    const store = new Map<string, { body: ArrayBuffer; headers: Headers }>()
    const cache = {
      match: async (k: string) => (store.has(k) ? new Response(store.get(k)!.body, { headers: store.get(k)!.headers }) : undefined),
      put: async (k: string, r: Response) => void store.set(k, { body: await r.arrayBuffer(), headers: r.headers }),
      delete: async (k: string | { url: string }) => store.delete(typeof k === 'string' ? k : k.url),
      keys: async () => [...store.keys()].map(url => ({ url })),
    }
    vi.stubGlobal('self', { crossOriginIsolated: false })
    vi.stubGlobal('caches', { open: async () => cache, delete: async () => true })
    vi.stubGlobal('navigator', { onLine: true })
    const W = 16, H = 16
    const rgba = new Uint8ClampedArray(W * H * 4).fill(128)
    vi.stubGlobal('URL', Object.assign(URL, { createObjectURL: () => 'blob:mock', revokeObjectURL: () => {} }))
    vi.stubGlobal('Image', class { naturalWidth = W; naturalHeight = H; decoding = 'async'; src = ''; async decode() {} })
    vi.stubGlobal('document', {
      createElement: () => ({ width: 0, height: 0, getContext: () => ({ drawImage: () => {}, getImageData: () => ({ width: W, height: H, data: rgba }) }) }),
    })
    return store
  }

  function makeList() {
    const mk = (name: string, role: string) => ({
      name,
      role,
      etag: `"${name}"`,
      bytes: BYTES[name].length,
      wire: BYTES[name].length,
      sha256: sha(BYTES[name]),
      parts: [sha(BYTES[name])],
      version: role.startsWith('immature-') ? IMMATURE_MODEL_VERSION : undefined,
      ...(role === 'student' ? { input: { size: 182, values: 'clip' } } : {}),
    })
    return [
      mk('wing_seg_s2.onnx', 'detector'),
      mk('bioclip25h_visual_int8.onnx', 'encoder'),
      mk('student_W2_int8.onnx', 'student'),
      mk('head_6fa6ab78.json', 'head-meta'),
      mk('head_6fa6ab78_fp16.bin', 'head'),
      mk('head_immature_c1_s101_int8.onnx', 'immature-head'),
      mk('w2_hierarchy_meta.json', 'immature-hierarchy'),
      mk('w2_calibrator_frozen.json', 'immature-calibrator'),
      mk('immature_taxonomy_names.json', 'immature-taxonomy'),
      mk('lifestage_head_cs6t_fp16.bin', 'immature-lifestage'),
    ] as never[]
  }

  it('automatically routes via lifestage_head_cs6t_fp16.bin in run(photo, "full"): adult skip (0 extra), larva trigger (1 extra), egg unsupported (0 extra), never on student', async () => {
    memoryEnv()
    const list = makeList()
    vi.stubGlobal('fetch', async (url: string) => {
      const u = String(url)
      if (u.includes('/ort/')) return new Response('')
      const f = (list as { name: string; etag: string }[]).find(x => u.includes(`/models/${x.name}?`))
      if (!f) return new Response('', { status: 404 })
      const b = BYTES[f.name]
      return new Response(b.slice(), { status: 200, headers: { etag: `W/${f.etag.slice(0, -1)}-p0"`, 'x-part-bytes': String(b.length) } })
    })

    let nextBioFeat = new Float32Array([10, 0]) // un-normalized adult vector (tests internal L2-norm too!)
    const runCounts: Record<number, number> = {}
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: {
        create: async (b: Uint8Array) => {
          const tag = b[0]
          return {
            inputNames: [tag === 77 ? 'feat_bio' : 'pixel_values'],
            outputNames: tag === 1 ? ['output0', 'output1'] : [tag === 77 ? 'logits' : 'out'],
            release: async () => {},
            run: async () => {
              runCounts[tag] = (runCounts[tag] ?? 0) + 1
              if (tag === 1) {
                return {
                  output0: { data: new Float32Array(38), dims: [1, 1, 38], dispose: () => {} },
                  output1: { data: new Float32Array(32 * 160 * 160), dims: [1, 32, 160, 160], dispose: () => {} },
                }
              }
              if (tag === 77) {
                return { logits: { data: new Float32Array([10, 0, -2]), dims: [1, 3], dispose: () => {} } }
              }
              return { out: { data: new Float32Array(nextBioFeat), dims: [1, 2], dispose: () => {} } }
            },
          }
        },
      },
      Tensor: class {
        constructor(public type: string, public data: Float32Array, public dims: number[]) {}
      },
    }) as never

    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    const photo = { blob: new Blob([]), bytes: new ArrayBuffer(4), name: 'p.jpg', type: 'image/jpeg', size: 4 }

    // 1. Small (student) ONLY: immatureReady is false, NEVER runs lifestage or immature even with larva lifeStageProbs!
    await engine.download('small', list, () => {})
    expect(await engine.immatureReady()).toBe(false)
    nextBioFeat = new Float32Array([0, 10])
    const smallRes = await engine.run(photo, 'small', { lifeStageProbs: [0.01, 0.96, 0.01, 0.01, 0.005, 0.005] })
    expect(smallRes.immatureId).toBeUndefined()
    expect(runCounts[77] ?? 0).toBe(0)

    // 2. Full (BioCLIP) download includes all 5 immature files (including lifestage_head_cs6t_fp16.bin)
    await engine.download('full', list, () => {})
    expect(await engine.immatureReady()).toBe(true)

    // 3. Automatic adult skip (NO opts passed!): BioCLIP runs ONCE, immature head runs 0 times
    nextBioFeat = new Float32Array([10, 0])
    runCounts[10] = 0
    runCounts[77] = 0
    const adultRes = await engine.run(photo, 'full')
    expect(adultRes.immatureId).toBeNull()
    expect(runCounts[10]).toBe(1)
    expect(runCounts[77]).toBe(0)

    // 4. Automatic egg unsupported (NO opts passed!): BioCLIP runs ONCE, immature head runs 0 times
    nextBioFeat = new Float32Array([-10, 0])
    runCounts[10] = 0
    runCounts[77] = 0
    const eggRes = await engine.run(photo, 'full')
    expect(eggRes.immatureId).toEqual({
      triggered: false,
      stage: 'egg',
      decision_rank: 'unsupported_stage',
      model_version: IMMATURE_MODEL_VERSION,
      abstain_reason: 'unsupported_stage',
    })
    expect(runCounts[10]).toBe(1)
    expect(runCounts[77]).toBe(0)

    // 5. Automatic larva trigger (NO opts passed!): BioCLIP runs TWICE (wing + center-70%), immature head runs ONCE
    nextBioFeat = new Float32Array([0, 10])
    runCounts[10] = 0
    runCounts[77] = 0
    const larvaRes = await engine.run(photo, 'full')
    expect(runCounts[10]).toBe(2)
    expect(runCounts[77]).toBe(1)
    expect(larvaRes.immatureId?.triggered).toBe(true)
    if (larvaRes.immatureId?.triggered) {
      expect(larvaRes.immatureId.stage).toBe('larva')
      expect(larvaRes.immatureId.route_score).toBeGreaterThanOrEqual(0.85)
      expect(larvaRes.immatureId.decision_rank).toBe('species')
      expect(larvaRes.immatureId.species?.name).toBe('Syntomeida epilais')
    }

    // 6. Removing 'full' cleans up all 5 immature files while keeping 'small' intact
    await engine.removeModel('full')
    expect(await engine.immatureReady()).toBe(false)
    const st = await engine.stored()
    for (const r of IMMATURE_ROLES) {
      expect(Object.values(st?.files ?? {}).some(f => f.role === r)).toBe(false)
    }
    expect(st?.files['student_W2_int8.onnx']).toBeDefined()
  })
})
