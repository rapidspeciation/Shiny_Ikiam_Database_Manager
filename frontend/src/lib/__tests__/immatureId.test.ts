import { createHash } from 'node:crypto'
import { existsSync, readFileSync } from 'node:fs'
import { afterEach, describe, expect, it, vi } from 'vitest'
import { parseImmatureId, type ImmatureIdResult } from '../identifyResult'
import { serverRanking, type ServerAnswer } from '../identifyOnline'
import {
  center70Crop,
  center70CropBox,
  center70EncoderInput,
  decodeImmatureLogits,
  evalImmatureBeta,
  IMMATURE_MODEL_VERSION,
  IMMATURE_ROLES,
  l2NormalizeBioFeature,
  parseImmatureBundle,
  routeImmatureLifeStage,
  type HeadMeta,
  type ImmatureCalibratorMeta,
  type ImmatureHierarchyMeta,
  type ImmatureTaxonomyMeta,
} from '../offlineId'
import { createEngine } from '../offlineEngine'

const STAGE_DIR = '/home/manuel/agent-work/immature_deploy_20261205/hf_stage/immature_v1'
const GOLDEN_PATH = '/home/manuel/agent-work/immature_deploy_20261205/test_fixtures/immature_golden_20.json'
const HAS_STAGE = existsSync(`${STAGE_DIR}/head_immature_c1_s101_int8.onnx`) && existsSync(GOLDEN_PATH)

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
        expect(res.family.name).toBe(exp.family)
        expect(res.genus.name).toBe(exp.genus)
        expect(res.species.name).toBe(exp.species)
        expect(res.top3_genera.map(g => g.name)).toEqual(exp.top3_genera)
        expect(res.top3_genera[0].prob).toBe(res.genus.prob)
        expect(res.top3_genera[0].family).toBe(res.family.name)
        expect(res.abstain_reason).toBe(exp.decision_rank === 'abstain' ? 'below_family_threshold' : null)
        expect(res.species.prob).toBeLessThanOrEqual(res.genus.prob)
        expect(res.genus.prob).toBeLessThanOrEqual(res.family.prob)

        const diff = Math.max(
          Math.abs(res.family.raw_prob - exp.raw_p_fam),
          Math.abs(res.genus.raw_prob - exp.raw_p_gen),
          Math.abs(res.species.raw_prob - exp.raw_p_sp),
          Math.abs(res.family.prob - exp.cal_p_fam),
          Math.abs(res.genus.prob - exp.cal_p_gen),
          Math.abs(res.species.prob - exp.cal_p_sp),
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
    ] as never[]
  }

  it('runs ImmLep-v1 ONLY on full BioCLIP encoder when triggered, zero extra passes on adults/eggs, and never on student', async () => {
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
              return { out: { data: new Float32Array([1, 0]), dims: [1, 2], dispose: () => {} } }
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

    // 1. Small (student) ONLY: immatureReady is false, never runs immature even with larva probs!
    await engine.download('small', list, () => {})
    expect(await engine.immatureReady()).toBe(false)
    const smallRes = await engine.run(photo, 'small', { lifeStageProbs: [0.01, 0.96, 0.01, 0.01, 0.005, 0.005] })
    expect(smallRes.immatureId).toBeUndefined()
    expect(runCounts[77] ?? 0).toBe(0)
    expect(await engine.runImmature(photo, { stage: 'larva' })).toBeNull()

    // 2. Full (BioCLIP) download includes the 4 immature files
    await engine.download('full', list, () => {})
    expect(await engine.immatureReady()).toBe(true)

    // Adult photo: BioCLIP runs ONCE, immature head runs 0 times
    runCounts[10] = 0
    runCounts[77] = 0
    const adultRes = await engine.run(photo, 'full', { lifeStageProbs: [0.97, 0.01, 0.005, 0.005, 0.005, 0.005] })
    expect(adultRes.immatureId).toBeNull()
    expect(runCounts[10]).toBe(1)
    expect(runCounts[77]).toBe(0)

    // Egg photo: BioCLIP runs ONCE, immature head runs 0 times, returns unsupported egg object
    runCounts[10] = 0
    runCounts[77] = 0
    const eggRes = await engine.run(photo, 'full', { lifeStageProbs: [0.05, 0.01, 0.01, 0.91, 0.01, 0.01] })
    expect(eggRes.immatureId).toEqual({
      triggered: false,
      stage: 'egg',
      decision_rank: 'unsupported_stage',
      model_version: IMMATURE_MODEL_VERSION,
      abstain_reason: 'unsupported_stage',
    })
    expect(runCounts[10]).toBe(1)
    expect(runCounts[77]).toBe(0)

    // Larva photo (>= 0.85): BioCLIP runs TWICE (wing + center-70%), immature head runs ONCE
    runCounts[10] = 0
    runCounts[77] = 0
    const larvaRes = await engine.run(photo, 'full', { lifeStageProbs: [0.01, 0.95, 0.02, 0.01, 0.005, 0.005] })
    expect(runCounts[10]).toBe(2)
    expect(runCounts[77]).toBe(1)
    expect(larvaRes.immatureId?.triggered).toBe(true)
    if (larvaRes.immatureId?.triggered) {
      expect(larvaRes.immatureId.stage).toBe('larva')
      expect(larvaRes.immatureId.decision_rank).toBe('species')
      expect(larvaRes.immatureId.species.name).toBe('Syntomeida epilais')
    }

    // Removing 'full' cleans up all 4 immature files while keeping 'small' intact
    await engine.removeModel('full')
    expect(await engine.immatureReady()).toBe(false)
    const st = await engine.stored()
    for (const r of IMMATURE_ROLES) {
      expect(Object.values(st?.files ?? {}).some(f => f.role === r)).toBe(false)
    }
    expect(st?.files['student_W2_int8.onnx']).toBeDefined()
  })
})
