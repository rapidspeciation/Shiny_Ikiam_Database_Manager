import { createHash } from 'node:crypto'
import { afterEach, describe, expect, it, vi } from 'vitest'
import type { HeadMeta } from '../offlineId'

vi.resetModules()
const { createEngine, LIST_PATH } = await import('../offlineEngine')

const BASE = 'https://fusion.test/prueba-offline/'
const sha = (b: Uint8Array) => createHash('sha256').update(b).digest('hex')

function memoryCaches() {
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
  return store
}

const storedJson = (store: Map<string, { body: ArrayBuffer }>) => JSON.parse(new TextDecoder().decode(store.get(`${BASE}models/stored.json`)!.body))
const partKeys = (store: Map<string, unknown>) => [...store.keys()].filter(k => k.includes('?part=')).map(k => k.slice(BASE.length)).sort()

// Minimal valid legacy & fusion head fixtures
const legacyMeta: HeadMeta = {
  schema: 'ithomiini-offline-head/2', head_sha256: 'legacy', weights: 'head_6fa6ab78_fp16.bin',
  rows: 2, dim: 2, K: 1, s: 30, ln_eps: 1e-5, ln_w: [1, 1], ln_b: [0, 0],
  species: ['Sp a', 'Sp b'], leaf2sp: [0, 1], leaves: ['Sp a', 'Sp b'], is_ssp: '00', geo: null, full_photo_overrides: [],
}
const legacyBin = new Uint8Array(new Uint16Array([0x3c00, 0, 0, 0x3c00]).buffer)

// Fusion bin: 3 branches (bio dim=2 b=1, w1c dim=2 b=1, w1d dim=2 b=1), each: down_w(1x2=4B), up_w(2x1=4B), W(2x2=8B) => 16B/branch = 48B
const fusionBin = new Uint8Array(48)
{
  const u16 = new Uint16Array(fusionBin.buffer)
  for (const bIdx of [0, 1, 2]) {
    const o = bIdx * 8
    u16[o + 0] = 0x3c00; u16[o + 1] = 0
    u16[o + 2] = 0x3c00; u16[o + 3] = 0
    u16[o + 4] = 0x3c00; u16[o + 5] = 0; u16[o + 6] = 0; u16[o + 7] = 0x3c00
  }
}
const fusionMeta: HeadMeta = {
  schema: 'ithomiini-offline-fusion-head/1', slot: 'slot1', head_sha256: 'slot1test',
  weights: 'head_slot1_7d54b54f_fp16.bin', weights_bytes: fusionBin.byteLength,
  rows: 2, K: 1, blend_mode: 'prob', T_disp: 0.97,
  branches: [
    { name: 'bio', role: 'encoder', input_size: 224, norm: 'clip', l2_normalize_input: true, weight: 0.5, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16', offsets: { down_w: [0, 1, 2], up_w: [4, 2, 1], W: [8, 2, 2] }, down_b: [0], up_b: [0, 0], ln_w: [1, 1], ln_b: [0, 0] },
    { name: 'w1c', role: 'dino_w1c', input_size: 224, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16', offsets: { down_w: [16, 1, 2], up_w: [20, 2, 1], W: [24, 2, 2] }, down_b: [0], up_b: [0, 0], ln_w: [1, 1], ln_b: [0, 0] },
    { name: 'w1d', role: 'dino_w1d', input_size: 208, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16', offsets: { down_w: [32, 1, 2], up_w: [36, 2, 1], W: [40, 2, 2] }, down_b: [0], up_b: [0, 0], ln_w: [1, 1], ln_b: [0, 0] },
  ],
  species: ['Sp a', 'Sp b'], leaf2sp: [0, 1], leaves: ['Sp a', 'Sp b'], is_ssp: '00', geo: null, full_photo_overrides: [],
}

const BYTES: Record<string, Uint8Array> = {
  'wing_seg_s2.onnx': new Uint8Array([1, 2, 3, 4]),
  'bioclip25h_visual_int8.onnx': new Uint8Array([10, 11, 12, 13, 14, 15, 16, 17]),
  'student_W2_int8.onnx': new Uint8Array([20, 21, 22, 23]),
  'head_6fa6ab78.json': new TextEncoder().encode(JSON.stringify(legacyMeta)),
  'head_6fa6ab78_fp16.bin': legacyBin,
  'w1c_pre384_fp16.onnx': new Uint8Array([30, 31, 32, 33, 34, 35]),
  'w1d_pre384_fp16.onnx': new Uint8Array([40, 41, 42, 43, 44, 45, 46]),
  'head_slot1_7d54b54f.json': new TextEncoder().encode(JSON.stringify(fusionMeta)),
  'head_slot1_7d54b54f_fp16.bin': fusionBin,
}

const FUSION_NOTES = { es: '93,4 % vs 88,6 % (+4,8 pp).', en: '93.4 % vs 88.6 % (+4.8 pp).' }

function makeList(includeFusion: boolean) {
  const base = [
    { name: 'wing_seg_s2.onnx', role: 'detector' as const, etag: '"det"', bytes: BYTES['wing_seg_s2.onnx'].length, wire: BYTES['wing_seg_s2.onnx'].length, sha256: sha(BYTES['wing_seg_s2.onnx']), parts: [sha(BYTES['wing_seg_s2.onnx'])] },
    { name: 'bioclip25h_visual_int8.onnx', role: 'encoder' as const, etag: '"bio"', bytes: BYTES['bioclip25h_visual_int8.onnx'].length, wire: BYTES['bioclip25h_visual_int8.onnx'].length, sha256: sha(BYTES['bioclip25h_visual_int8.onnx']), parts: [sha(BYTES['bioclip25h_visual_int8.onnx'])] },
    { name: 'head_6fa6ab78.json', role: 'head-meta' as const, etag: '"hm"', bytes: BYTES['head_6fa6ab78.json'].length, wire: BYTES['head_6fa6ab78.json'].length, sha256: sha(BYTES['head_6fa6ab78.json']), parts: [sha(BYTES['head_6fa6ab78.json'])] },
    { name: 'head_6fa6ab78_fp16.bin', role: 'head' as const, etag: '"hb"', bytes: BYTES['head_6fa6ab78_fp16.bin'].length, wire: BYTES['head_6fa6ab78_fp16.bin'].length, sha256: sha(BYTES['head_6fa6ab78_fp16.bin']), parts: [sha(BYTES['head_6fa6ab78_fp16.bin'])] },
    { name: 'student_W2_int8.onnx', role: 'student' as const, etag: '"st"', bytes: BYTES['student_W2_int8.onnx'].length, wire: BYTES['student_W2_int8.onnx'].length, sha256: sha(BYTES['student_W2_int8.onnx']), parts: [sha(BYTES['student_W2_int8.onnx'])], input: { size: 182, values: 'clip' } },
  ]
  if (!includeFusion) return base
  return [
    ...base,
    { name: 'w1c_pre384_fp16.onnx', role: 'dino-w1c' as const, etag: '"w1c"', bytes: BYTES['w1c_pre384_fp16.onnx'].length, wire: 4, sha256: sha(BYTES['w1c_pre384_fp16.onnx']), parts: [sha(BYTES['w1c_pre384_fp16.onnx'])], version: 'slot1-3bb-20261126' },
    { name: 'w1d_pre384_fp16.onnx', role: 'dino-w1d' as const, etag: '"w1d"', bytes: BYTES['w1d_pre384_fp16.onnx'].length, wire: 5, sha256: sha(BYTES['w1d_pre384_fp16.onnx']), parts: [sha(BYTES['w1d_pre384_fp16.onnx'])], version: 'slot1-3bb-20261126' },
    { name: 'head_slot1_7d54b54f.json', role: 'fusion-head-meta' as const, etag: '"fhm"', bytes: BYTES['head_slot1_7d54b54f.json'].length, wire: 100, sha256: sha(BYTES['head_slot1_7d54b54f.json']), parts: [sha(BYTES['head_slot1_7d54b54f.json'])], version: 'slot1-3bb-20261126', notes: FUSION_NOTES },
    { name: 'head_slot1_7d54b54f_fp16.bin', role: 'fusion-head' as const, etag: '"fhb"', bytes: BYTES['head_slot1_7d54b54f_fp16.bin'].length, wire: 40, sha256: sha(BYTES['head_slot1_7d54b54f_fp16.bin']), parts: [sha(BYTES['head_slot1_7d54b54f_fp16.bin'])], version: 'slot1-3bb-20261126' },
  ]
}

function mockFetch(list: ReturnType<typeof makeList>) {
  const asked: string[] = []
  vi.stubGlobal('fetch', async (url: string) => {
    const u = String(url)
    asked.push(u)
    if (u.includes('/ort/')) return new Response('')
    if (u.includes('list.json')) return Response.json({ files: list, partBytes: 32 * 1024 * 1024 })
    const f = list.find(x => u.includes(`/models/${x.name}?`))
    if (!f) return new Response('', { status: 404 })
    const b = BYTES[f.name]
    return new Response(b.slice(), { status: 200, headers: { etag: `W/${f.etag.slice(0, -1)}-p0"`, 'x-part-bytes': String(b.length) } })
  })
  return asked
}

afterEach(() => {
  vi.unstubAllGlobals()
  vi.restoreAllMocks()
})

describe('offlineEngine Slot 1 fusion lifecycle', () => {
  it('requests caps=versions,fusion,fusion2,immature1,attn1, upgrades legacy More accurate by downloading ONLY the 4 delta files (not BioCLIP), retains legacy head for older tabs/saved results, and reuses the loaded BioCLIP session', async () => {
    expect(LIST_PATH).toBe('models/list.json?caps=versions,fusion,fusion2,immature1,attn1')
    const store = memoryCaches()
    const legacyList = makeList(false)
    const fusionList = makeList(true)
    mockFetch(legacyList)

    // Stub runtime to count InferenceSession.create calls per model byte signature
    const createdByTag: number[] = []
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: {
        create: async (b: Uint8Array) => {
          createdByTag.push(b[0])
          return { inputNames: ['x'], outputNames: ['y'], release: async () => {}, run: async () => ({}) }
        },
      },
      Tensor: class { constructor(public type: string, public data: Float32Array, public dims: number[]) {} },
    }) as never

    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    await engine.download('full', legacyList, () => {})
    await engine.load('full')
    expect((await engine.ready(legacyList)).full).toBe(true)
    expect(createdByTag).toEqual([1, 10]) // detector + BioCLIP

    // Now server offers Slot 1 fusion: phone keeps working and sees a delta 'update' (not 'missing').
    const before = await engine.stored()
    const off = engine.offer('full', fusionList, before)
    expect(off.state).toBe('update')
    expect(off.to).toBe('slot1-3bb-20261126')
    expect(off.notes).toEqual(FUSION_NOTES)
    const expectedDeltaPlain = BYTES['w1c_pre384_fp16.onnx'].length + BYTES['w1d_pre384_fp16.onnx'].length + BYTES['head_slot1_7d54b54f.json'].length + BYTES['head_slot1_7d54b54f_fp16.bin'].length
    expect(off.plain).toBe(expectedDeltaPlain)
    expect(off.wire).toBe(4 + 5 + 100 + 40)
    expect((await engine.ready(fusionList)).full).toBe(true)

    // Download the upgrade: BioCLIP and wing_seg are NOT fetched again!
    const asked = mockFetch(fusionList)
    await engine.download('full', fusionList, () => {})
    expect(asked.some(u => u.includes('bioclip25h_visual_int8.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('wing_seg_s2.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('w1c_pre384_fp16.onnx'))).toBe(true)
    expect(asked.some(u => u.includes('w1d_pre384_fp16.onnx'))).toBe(true)
    expect(asked.some(u => u.includes('head_slot1_7d54b54f.json'))).toBe(true)
    expect(asked.some(u => u.includes('head_slot1_7d54b54f_fp16.bin'))).toBe(true)

    // Legacy head_6fa6ab78 is RETAINED so older open tabs sharing the cache and saved pre-fusion history entries stay readable!
    const after = storedJson(store)
    expect(Object.keys(after.files).sort()).toEqual([
      'bioclip25h_visual_int8.onnx',
      'head_6fa6ab78.json',
      'head_6fa6ab78_fp16.bin',
      'head_slot1_7d54b54f.json',
      'head_slot1_7d54b54f_fp16.bin',
      'w1c_pre384_fp16.onnx',
      'w1d_pre384_fp16.onnx',
      'wing_seg_s2.onnx',
    ])
    // A saved legacy result can still revive with loadHead('small') (legacy head) AND fusion loads via loadHead('full')!
    expect((await engine.loadHead('small')).fusion).toBeNull()
    expect((await engine.loadHead('full')).fusion).not.toBeNull()

    // Loading 'full' after the delta upgrade loads ONLY w1c (30) and w1d (40) — BioCLIP (10) & detector (1) are reused in memory!
    expect(engine.loaded('full')).toBe(false)
    await engine.load('full')
    expect(engine.loaded('full')).toBe(true)
    expect(createdByTag).toEqual([1, 10, 30, 40])

    expect(engine.offer('full', fusionList, after).state).toBe('current')
    // Viewing a non-fusion listing (e.g. signed-out HF) does NOT nag to downgrade!
    expect(engine.offer('full', legacyList, after).state).toBe('current')
    expect(engine.toDownload('full', legacyList, after).plain).toBe(0)

    // Installing Fast and then removing Fast must retain the legacy head while fusion More accurate stays installed!
    await engine.download('small', fusionList, () => {})
    await engine.removeModel('small')
    expect(storedJson(store).files['head_6fa6ab78.json']).toBeDefined()
    expect(storedJson(store).files['head_6fa6ab78_fp16.bin']).toBeDefined()
    expect((await engine.loadHead('small')).fusion).toBeNull()

    // Removing 'full' when 'small' is absent cleans up BOTH fusion files and the retained legacy head!
    await engine.removeModel('full')
    expect(Object.keys(storedJson(store).files)).toEqual([])
    expect(partKeys(store)).toEqual([])
  })

  it('preserves Fast (student + head_6fa6ab78) on fusion upgrade and when removeModel("full") removes Slot 1 files', async () => {
    const store = memoryCaches()
    const fusionList = makeList(true)
    mockFetch(fusionList)

    const engine = createEngine(BASE, () => [], { signedIn: () => false })
    await engine.download('small', fusionList, () => {})
    await engine.download('full', fusionList, () => {})
    expect(await engine.ready(fusionList)).toEqual({ full: true, small: true })
    // Both legacy head (for Fast) and fusion head (for More accurate) are stored together
    expect(storedJson(store).files['head_6fa6ab78_fp16.bin']).toBeDefined()
    expect(storedJson(store).files['head_slot1_7d54b54f_fp16.bin']).toBeDefined()

    // Removing 'full' deletes encoder + all 4 fusion files while leaving Fast 100% intact!
    await engine.removeModel('full')
    const left = storedJson(store)
    expect(Object.keys(left.files).sort()).toEqual([
      'head_6fa6ab78.json',
      'head_6fa6ab78_fp16.bin',
      'student_W2_int8.onnx',
      'wing_seg_s2.onnx',
    ])
    expect(await engine.ready(fusionList)).toEqual({ full: false, small: true })
    expect(partKeys(store).some(k => k.includes('w1c') || k.includes('w1d') || k.includes('head_slot1'))).toBe(false)
  })

  it('runs detector -> BioCLIP -> w1c (224) -> w1d (208) and returns feature (bio) + fusionFeatures, with fusion head loaded', async () => {
    memoryCaches()
    const fusionList = makeList(true)
    mockFetch(fusionList)

    // Stub Image + Canvas for decode()
    const W = 16, H = 16
    const rgba = new Uint8ClampedArray(W * H * 4).fill(128)
    vi.stubGlobal('URL', Object.assign(URL, { createObjectURL: () => 'blob:mock', revokeObjectURL: () => {} }))
    vi.stubGlobal('Image', class { naturalWidth = W; naturalHeight = H; decoding = 'async'; src = ''; async decode() {} })
    vi.stubGlobal('document', {
      createElement: () => ({ width: 0, height: 0, getContext: () => ({ drawImage: () => {}, getImageData: () => ({ width: W, height: H, data: rgba }) }) }),
    })

    const calls: { bytes0: number; dims: number[] }[] = []
    const makeSess = (bytes0: number) => ({
      inputNames: ['pixel_values'],
      outputNames: bytes0 === 1 ? ['output0', 'output1'] : ['out'],
      release: async () => {},
      run: async (feeds: Record<string, { dims: number[] }>) => {
        const dims = feeds.pixel_values.dims
        calls.push({ bytes0, dims })
        if (bytes0 === 1) {
          return {
            output0: { data: new Float32Array(38), dims: [1, 1, 38], dispose: () => {} },
            output1: { data: new Float32Array(32 * 160 * 160), dims: [1, 32, 160, 160], dispose: () => {} },
          }
        }
        return { out: { data: new Float32Array([bytes0, bytes0 + 1]), dims: [1, 2], dispose: () => {} } }
      },
    })
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: { create: async (b: Uint8Array) => makeSess(b[0]) },
      Tensor: class { constructor(public type: string, public data: Float32Array, public dims: number[]) {} },
    }) as never

    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    await engine.download('full', fusionList, () => {})
    const out = await engine.run({ blob: new Blob([new Uint8Array([0x89, 0x50, 0x4e, 0x47])]), bytes: new Uint8Array([0x89, 0x50, 0x4e, 0x47]).buffer, name: 'x.png' } as never, 'full')

    expect(engine.loaded('full')).toBe(true)
    expect(engine.head('full')?.fusion).not.toBeNull()
    expect(calls).toEqual([
      { bytes0: 1, dims: [1, 3, 640, 640] },
      { bytes0: 10, dims: [1, 3, 224, 224] },
      { bytes0: 30, dims: [1, 3, 224, 224] },
      { bytes0: 40, dims: [1, 3, 208, 208] },
    ])
    expect(Array.from(out.feature)).toEqual([10, 11])
    expect(out.fusionFeatures).toBeDefined()
    expect(Array.from(out.fusionFeatures!.bio)).toEqual([10, 11])
    expect(Array.from(out.fusionFeatures!.w1c)).toEqual([30, 31])
    expect(Array.from(out.fusionFeatures!.w1d)).toEqual([40, 41])
    expect(out.mergedLeafP).toBeDefined()
    expect(out.mergedLeafP!.length).toBe(2)
    expect(out.head?.fusion).toBeTruthy()
    expect(out.headFile).toBe('head_slot1_7d54b54f.json')
  })

  it('delta-upgrades v1 Slot 1 -> Option A (fusion2) downloading ONLY head_slot1_v3_26_int8.json + head_slot1_v3_26_mmi.onnx (zero BioCLIP/DINO re-download) and runs ONNX head + scoreFusion()', async () => {
    const store = memoryCaches()
    const v1List = makeList(true)
    const v2Meta: HeadMeta = {
      schema: 'ithomiini-offline-fusion-head/2',
      slot: 'slot1',
      head_sha256: 'slot1test',
      weights: 'head_slot1_v3_26_int8.bin',
      onnx_head_mmi: 'head_slot1_v3_26_mmi.onnx',
      v3_11_beta_display_cal: {
        species_slot1_frozen: { a: 0.88064, b: 0.979115, c: 0.944051 },
        genus_slot1_frozen: { a: 1.167092, b: 1.144634, c: 2.180142 },
      },
      rows: 2,
      K: 1,
      blend_mode: 'prob',
      T_disp: 0.97,
      branches: [
        { name: 'bio', role: 'encoder', input_size: 224, norm: 'clip', l2_normalize_input: true, weight: 0.5, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
        { name: 'w1c', role: 'dino_w1c', input_size: 224, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
        { name: 'w1d', role: 'dino_w1d', input_size: 208, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
      ],
      species: ['Sp a', 'Sp b'],
      leaf2sp: [0, 1],
      leaves: ['Sp a', 'Sp b'],
      is_ssp: '00',
      geo: null,
      full_photo_overrides: [],
    }
    const v2MetaBytes = new TextEncoder().encode(JSON.stringify(v2Meta))
    const v2OnnxBytes = new Uint8Array([50, 51, 52, 53, 54])
    const allBytes: Record<string, Uint8Array> = {
      ...BYTES,
      'head_slot1_v3_26_int8.json': v2MetaBytes,
      'head_slot1_v3_26_mmi.onnx': v2OnnxBytes,
    }
    const v2List = [
      ...makeList(false),
      { ...v1List.find(f => f.role === 'dino-w1c')!, version: 'slot1-3bb-20261204' },
      { ...v1List.find(f => f.role === 'dino-w1d')!, version: 'slot1-3bb-20261204' },
      { name: 'head_slot1_v3_26_int8.json', role: 'fusion-v2-head-meta' as const, etag: '"fhm2"', bytes: v2MetaBytes.length, wire: 90, sha256: sha(v2MetaBytes), parts: [sha(v2MetaBytes)], version: 'slot1-3bb-20261204', notes: FUSION_NOTES },
      { name: 'head_slot1_v3_26_mmi.onnx', role: 'fusion-v2-head' as const, etag: '"fhb2"', bytes: v2OnnxBytes.length, wire: 32, sha256: sha(v2OnnxBytes), parts: [sha(v2OnnxBytes)], version: 'slot1-3bb-20261204' },
    ]

    const fetchWith = (list: typeof v2List) => {
      const asked: string[] = []
      vi.stubGlobal('fetch', async (url: string) => {
        const u = String(url)
        asked.push(u)
        if (u.includes('/ort/')) return new Response('')
        if (u.includes('list.json')) return Response.json({ files: list, partBytes: 32 * 1024 * 1024 })
        const f = list.find(x => u.includes(`/models/${x.name}?`))
        if (!f) return new Response('', { status: 404 })
        const b = allBytes[f.name]
        return new Response(b.slice(), { status: 200, headers: { etag: `W/${f.etag.slice(0, -1)}-p0"`, 'x-part-bytes': String(b.length) } })
      })
      return asked
    }

    const createdByTag: number[] = []
    let disposedHead = 0
    let releasedHeadSessions = 0
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: {
        create: async (b: Uint8Array) => {
          createdByTag.push(b[0])
          if (b[0] === 50) await Promise.resolve()
          return {
            inputNames: b[0] === 50 ? ['feat_bio', 'feat_w1c', 'feat_w1d'] : ['pixel_values'],
            outputNames: b[0] === 50 ? ['logits_bio', 'logits_w1c', 'logits_w1d'] : ['out'],
            release: async () => {
              if (b[0] === 50) releasedHeadSessions++
            },
            run: async () =>
              b[0] === 50
                ? {
                    logits_bio: { data: new Float32Array([3.0, 0.5]), dims: [1, 2], dispose: () => disposedHead++ },
                    logits_w1c: { data: new Float32Array([2.5, 0.4]), dims: [1, 2], dispose: () => disposedHead++ },
                    logits_w1d: { data: new Float32Array([2.8, 0.6]), dims: [1, 2], dispose: () => disposedHead++ },
                  }
                : { out: { data: new Float32Array([1, 0]), dims: [1, 2], dispose: () => {} } },
          }
        },
      },
      Tensor: class { constructor(public type: string, public data: Float32Array, public dims: number[]) {} },
    }) as never

    // 1. Start on v1 Slot 1 and load all sessions into memory
    fetchWith(v1List)
    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    await engine.download('full', v1List, () => {})
    await engine.load('full')
    expect(createdByTag).toEqual([1, 10, 30, 40])

    // 2. Server upgrades to Option A (v2): delta offer is ONLY the 2 new head files!
    const before = await engine.stored()
    const off = engine.offer('full', v2List, before)
    expect(off.state).toBe('update')
    expect(off.from).toBe('slot1-3bb-20261126')
    expect(off.to).toBe('slot1-3bb-20261204')
    expect(off.plain).toBe(v2MetaBytes.length + v2OnnxBytes.length)
    expect(off.wire).toBe(90 + 32)

    // 3. Download delta upgrade: ZERO BioCLIP, wing_seg, w1c, or w1d re-download!
    const asked = fetchWith(v2List)
    await engine.download('full', v2List, () => {})
    expect(asked.some(u => u.includes('bioclip25h_visual_int8.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('wing_seg_s2.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('w1c_pre384_fp16.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('w1d_pre384_fp16.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('head_slot1_v3_26_int8.json'))).toBe(true)
    expect(asked.some(u => u.includes('head_slot1_v3_26_mmi.onnx'))).toBe(true)

    // Distinct v2 roles: v2 head stored AND v1 head retained intact so rollback builds identify offline in airplane mode!
    const after = storedJson(store)
    expect(after.files['head_slot1_v3_26_int8.json']?.role).toBe('fusion-v2-head-meta')
    expect(after.files['head_slot1_v3_26_mmi.onnx']?.role).toBe('fusion-v2-head')
    expect(after.files['head_slot1_7d54b54f.json']?.role).toBe('fusion-head-meta')
    expect(after.files['head_slot1_7d54b54f_fp16.bin']?.role).toBe('fusion-head')

    // 4. Overlapping loadHead('full') calls share ONE in-flight ONNX session creation (zero leak)!
    const [hA, hB] = await Promise.all([engine.loadHead('full'), engine.loadHead('full')])
    expect(hA).toBe(hB)
    expect(createdByTag).toEqual([1, 10, 30, 40, 50])
    expect(hA.fusion?.onnx).toBe(true)
    expect(hA.betaCal).not.toBeNull()

    // 5. Targeted exactHeadFile loads v1 head (no betaCal) for v1 history entries without mutating scores,
    //    rejects unmerged legacy head_6fa6ab78.json (distinct from +merges48), and rejects missing versions cleanly with zero unhandledrejection!
    const hV1 = await engine.loadHead('full', { exactHeadFile: 'head_slot1_7d54b54f.json' })
    expect(hV1.fusion?.onnx).toBe(false)
    expect(hV1.betaCal).toBeNull()
    await expect(engine.loadHead('small', { exactHeadFile: 'head_6fa6ab78.json' })).rejects.toThrow(/head-version-missing/)
    await expect(engine.loadHead('full', { exactHeadFile: 'head_nonexistent.json' })).rejects.toThrow(/head-version-missing/)

    // 6. scoreFusion() runs ONNX head, disposes all 3 output tensors, and returns calibrated-ready merged probabilities!
    const merged = await engine.scoreFusion({
      bio: new Float32Array([1, 0]),
      w1c: new Float32Array([1, 0]),
      w1d: new Float32Array([1, 0]),
    })
    expect(merged.length).toBe(2)
    expect(merged[0]).toBeGreaterThan(0.8)
    expect(merged[0] + merged[1]).toBeCloseTo(1, 6)
    expect(disposedHead).toBe(3)

    // 7. removeModel('full') cleans up BOTH v2 and retained v1 head files and releases the ONNX head session!
    await engine.removeModel('full')
    expect(releasedHeadSessions).toBeGreaterThanOrEqual(1)
    const afterRemove = storedJson(store)
    expect(afterRemove.files['head_slot1_v3_26_mmi.onnx']).toBeUndefined()
    expect(afterRemove.files['head_slot1_7d54b54f_fp16.bin']).toBeUndefined()
  })

  it('degrades fail-closed to immatureId: null when runLifeStageHead or immatureSession.run throws, without breaking adult run()', async () => {
    memoryCaches()
    const immHier = new TextEncoder().encode(
      JSON.stringify({
        schema: 'immlep_hierarchy_meta/1',
        n_leaves: 2,
        n_sp: 2,
        n_gen: 2,
        n_fam: 1,
        leaf_to_fam: [0, 0],
        leaf_to_gen: [0, 1],
        fam_to_gen_idx: { '0': [0, 1] },
        gen_to_sp_idx: { '0': [0], '1': [1] },
      }),
    )
    const immCal = new TextEncoder().encode(
      JSON.stringify({
        schema: 'immlep_w2_calibrator_frozen/1',
        winning_method: 'smooth_beta_3dof',
        calibrator_params: {
          fam: { a: 1, b: 1, c: 0 },
          gen: { a: 1, b: 1, c: 0 },
          sp: { a: 1, b: 1, c: 0 },
        },
        cutoffs: { tau_sp: 0.9, tau_gen: 0.85, tau_fam: 0.85 },
      }),
    )
    const immTax = new TextEncoder().encode(
      JSON.stringify({
        schema: 'immlep_taxonomy_names/1',
        n_sp: 2,
        n_gen: 2,
        n_fam: 1,
        sp_names: ['Syntomeida epilais', 'Heliconius erato'],
        gen_names: ['Syntomeida', 'Heliconius'],
        fam_names: ['Erebidae'],
        gen_to_fam_idx: [0, 0],
      }),
    )
    const immHeadOnnx = new Uint8Array([77, 78, 79, 80])
    // Valid wings-lifestage-fp16-bin/1 header with dim=4 so runLifeStageHead throws on 2-D mock feature!
    const badDimHdr = new TextEncoder().encode(
      JSON.stringify({
        schema: 'wings-lifestage-fp16-bin/1',
        version: 'lifestage-cs6t-20261014',
        source_sha256: '0'.repeat(64),
        classes: ['adult', 'larva', 'pupa', 'egg', 'label', 'prep'],
        dim: 4,
        hidden: 1,
        temperature: 1,
        threshold_not_adult: 0.51,
      }),
    )
    const pad = (4 - ((8 + badDimHdr.length) % 4)) % 4
    const hdrLen = badDimHdr.length + pad
    const lsBytes = new Uint8Array(8 + hdrLen + (4 + 4 + 1 + 6) * 4 + (4 + 6) * 2)
    lsBytes.set([0x4c, 0x53, 0x31, 0x00], 0)
    new DataView(lsBytes.buffer).setUint32(4, hdrLen, true)
    lsBytes.set(badDimHdr, 8)
    lsBytes.fill(0x20, 8 + badDimHdr.length, 8 + hdrLen)

    const allBytes: Record<string, Uint8Array> = {
      ...BYTES,
      'head_immature_c1_s101_int8.onnx': immHeadOnnx,
      'w2_hierarchy_meta.json': immHier,
      'w2_calibrator_frozen.json': immCal,
      'immature_taxonomy_names.json': immTax,
      'lifestage_head_cs6t_fp16.bin': lsBytes,
    }
    const mkImm = (name: string, role: string) => ({
      name,
      role,
      etag: `"${name}"`,
      bytes: allBytes[name].length,
      wire: allBytes[name].length,
      sha256: sha(allBytes[name]),
      parts: [sha(allBytes[name])],
      version: 'immlep_v1_c1_s101_int8',
    })
    const list = [
      ...makeList(true),
      mkImm('head_immature_c1_s101_int8.onnx', 'immature-head'),
      mkImm('w2_hierarchy_meta.json', 'immature-hierarchy'),
      mkImm('w2_calibrator_frozen.json', 'immature-calibrator'),
      mkImm('immature_taxonomy_names.json', 'immature-taxonomy'),
      mkImm('lifestage_head_cs6t_fp16.bin', 'immature-lifestage'),
    ] as never[]

    vi.stubGlobal('fetch', async (url: string) => {
      const u = String(url)
      if (u.includes('/ort/')) return new Response('')
      const f = (list as { name: string; etag: string }[]).find(x => u.includes(`/models/${x.name}?`))
      if (!f) return new Response('', { status: 404 })
      const b = allBytes[f.name]
      return new Response(b.slice(), { status: 200, headers: { etag: `W/${f.etag.slice(0, -1)}-p0"`, 'x-part-bytes': String(b.length) } })
    })

    const W = 16, H = 16
    const rgba = new Uint8ClampedArray(W * H * 4).fill(128)
    vi.stubGlobal('URL', Object.assign(URL, { createObjectURL: () => 'blob:mock', revokeObjectURL: () => {} }))
    vi.stubGlobal('Image', class { naturalWidth = W; naturalHeight = H; decoding = 'async'; src = ''; async decode() {} })
    vi.stubGlobal('document', {
      createElement: () => ({ width: 0, height: 0, getContext: () => ({ drawImage: () => {}, getImageData: () => ({ width: W, height: H, data: rgba }) }) }),
    })

    let immRunCalls = 0
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: {
        create: async (b: Uint8Array) => ({
          inputNames: [b[0] === 77 ? 'feat_bio' : 'pixel_values'],
          outputNames: b[0] === 1 ? ['output0', 'output1'] : [b[0] === 77 ? 'logits' : 'out'],
          release: async () => {},
          run: async () => {
            if (b[0] === 77) {
              immRunCalls++
              throw new Error('simulated immature ONNX failure')
            }
            if (b[0] === 1) {
              return {
                output0: { data: new Float32Array(38), dims: [1, 1, 38], dispose: () => {} },
                output1: { data: new Float32Array(32 * 160 * 160), dims: [1, 32, 160, 160], dispose: () => {} },
              }
            }
            return { out: { data: new Float32Array([b[0], b[0] + 1]), dims: [1, 2], dispose: () => {} } }
          },
        }),
      },
      Tensor: class { constructor(public type: string, public data: Float32Array, public dims: number[]) {} },
    }) as never

    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    await engine.download('full', list, () => {})
    const photo = { blob: new Blob([new Uint8Array([0x89, 0x50, 0x4e, 0x47])]), bytes: new Uint8Array([0x89, 0x50, 0x4e, 0x47]).buffer, name: 'x.png', type: 'image/png', size: 4 }

    // 1. runLifeStageHead throws (dim=4 vs feature.length=2) -> degrades cleanly to immatureId: null, adult result intact
    const out1 = await engine.run(photo, 'full')
    expect(out1.immatureId).toBeNull()
    expect(Array.from(out1.feature)).toEqual([10, 11])
    expect(out1.mergedLeafP?.length).toBe(2)

    // 2. immatureSession.run throws on triggered larva -> degrades cleanly to immatureId: null, adult result intact
    const out2 = await engine.run(photo, 'full', { lifeStageProbs: [0.01, 0.96, 0.01, 0.01, 0.005, 0.005] })
    expect(immRunCalls).toBe(1)
    expect(out2.immatureId).toBeNull()
    expect(Array.from(out2.feature)).toEqual([10, 11])
    expect(out2.mergedLeafP?.length).toBe(2)
  })

  it('delta-upgrades Option A (v2) -> M3 (attn1) downloading ONLY w1c_pre384_attn_fp16.onnx, retains dino-w1c for rollback, runs cls_attn_map ONLY on centre_crop_fallback, and never nags to downgrade', async () => {
    const store = memoryCaches()
    const v1List = makeList(true)
    const v2Meta: HeadMeta = {
      schema: 'ithomiini-offline-fusion-head/2',
      slot: 'slot1',
      head_sha256: 'slot1test',
      weights: 'head_slot1_v3_26_int8.bin',
      onnx_head_mmi: 'head_slot1_v3_26_mmi.onnx',
      v3_11_beta_display_cal: {
        species_slot1_frozen: { a: 0.88064, b: 0.979115, c: 0.944051 },
        genus_slot1_frozen: { a: 1.167092, b: 1.144634, c: 2.180142 },
      },
      rows: 2,
      K: 1,
      blend_mode: 'prob',
      T_disp: 0.97,
      branches: [
        { name: 'bio', role: 'encoder', input_size: 224, norm: 'clip', l2_normalize_input: true, weight: 0.5, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
        { name: 'w1c', role: 'dino_w1c', input_size: 224, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
        { name: 'w1d', role: 'dino_w1d', input_size: 208, norm: 'imagenet', l2_normalize_input: false, weight: 0.25, arch: 'res_adapter', dim: 2, bottleneck: 1, residual_scale: 0.2, s: 25, ln_eps: 1e-5, dtype: 'float16' },
      ],
      species: ['Sp a', 'Sp b'],
      leaf2sp: [0, 1],
      leaves: ['Sp a', 'Sp b'],
      is_ssp: '00',
      geo: null,
      full_photo_overrides: [],
    }
    const v2MetaBytes = new TextEncoder().encode(JSON.stringify(v2Meta))
    const v2OnnxBytes = new Uint8Array([50, 51, 52, 53, 54])
    const w1cAttnBytes = new Uint8Array([60, 61, 62, 63, 64, 65, 66])
    const allBytes: Record<string, Uint8Array> = {
      ...BYTES,
      'head_slot1_v3_26_int8.json': v2MetaBytes,
      'head_slot1_v3_26_mmi.onnx': v2OnnxBytes,
      'w1c_pre384_attn_fp16.onnx': w1cAttnBytes,
    }
    const v2List = [
      ...makeList(false),
      { ...v1List.find(f => f.role === 'dino-w1c')!, version: 'slot1-3bb-20261204' },
      { ...v1List.find(f => f.role === 'dino-w1d')!, version: 'slot1-3bb-20261204' },
      { name: 'head_slot1_v3_26_int8.json', role: 'fusion-v2-head-meta' as const, etag: '"fhm2"', bytes: v2MetaBytes.length, wire: 90, sha256: sha(v2MetaBytes), parts: [sha(v2MetaBytes)], version: 'slot1-3bb-20261204', notes: FUSION_NOTES },
      { name: 'head_slot1_v3_26_mmi.onnx', role: 'fusion-v2-head' as const, etag: '"fhb2"', bytes: v2OnnxBytes.length, wire: 32, sha256: sha(v2OnnxBytes), parts: [sha(v2OnnxBytes)], version: 'slot1-3bb-20261204' },
    ]
    const v3Notes = { es: 'Reencuadre por atención.', en: 'Attention recrop.' }
    const v3List = [
      ...makeList(false),
      { name: 'w1c_pre384_attn_fp16.onnx', role: 'dino-w1c-attn' as const, etag: '"w1ca"', bytes: w1cAttnBytes.length, wire: 6, sha256: sha(w1cAttnBytes), parts: [sha(w1cAttnBytes)], version: 'slot1-3bb-20261211' },
      { ...v1List.find(f => f.role === 'dino-w1d')!, version: 'slot1-3bb-20261211' },
      { name: 'head_slot1_v3_26_int8.json', role: 'fusion-v2-head-meta' as const, etag: '"fhm2"', bytes: v2MetaBytes.length, wire: 90, sha256: sha(v2MetaBytes), parts: [sha(v2MetaBytes)], version: 'slot1-3bb-20261211', notes: v3Notes },
      { name: 'head_slot1_v3_26_mmi.onnx', role: 'fusion-v2-head' as const, etag: '"fhb2"', bytes: v2OnnxBytes.length, wire: 32, sha256: sha(v2OnnxBytes), parts: [sha(v2OnnxBytes)], version: 'slot1-3bb-20261211' },
    ]

    const fetchWith = (list: { name: string; etag: string }[]) => {
      const asked: string[] = []
      vi.stubGlobal('fetch', async (url: string) => {
        const u = String(url)
        asked.push(u)
        if (u.includes('/ort/')) return new Response('')
        if (u.includes('list.json')) return Response.json({ files: list, partBytes: 32 * 1024 * 1024 })
        const f = list.find(x => u.includes(`/models/${x.name}?`))
        if (!f) return new Response('', { status: 404 })
        const b = allBytes[f.name]
        return new Response(b.slice(), { status: 200, headers: { etag: `W/${f.etag.slice(0, -1)}-p0"`, 'x-part-bytes': String(b.length) } })
      })
      return asked
    }

    const W = 32, H = 24
    const rgba = new Uint8ClampedArray(W * H * 4)
    for (let i = 0; i < W * H; i++) { rgba[i * 4] = 200; rgba[i * 4 + 1] = 100; rgba[i * 4 + 2] = 50; rgba[i * 4 + 3] = 255 }
    vi.stubGlobal('URL', Object.assign(URL, { createObjectURL: () => 'blob:mock', revokeObjectURL: () => {} }))
    vi.stubGlobal('Image', class { naturalWidth = W; naturalHeight = H; decoding = 'async'; src = ''; async decode() {} })
    vi.stubGlobal('document', {
      createElement: () => ({ width: 0, height: 0, getContext: () => ({ drawImage: () => {}, getImageData: () => ({ width: W, height: H, data: rgba }) }) }),
    })

    let detectHit = false
    let failAttn = false
    const createdByTag: number[] = []
    const w1cRunCalls: { dims: number[]; fetches?: string[] }[] = []
    let attnDisposed = 0
    let pre384Disposed = 0
    const runtime = async () => ({
      env: { wasm: {}, logLevel: 'error' },
      InferenceSession: {
        create: async (b: Uint8Array) => {
          createdByTag.push(b[0])
          return {
            inputNames: b[0] === 50 ? ['feat_bio', 'feat_w1c', 'feat_w1d'] : ['pixel_values'],
            outputNames:
              b[0] === 1
                ? ['output0', 'output1']
                : b[0] === 50
                  ? ['logits_bio', 'logits_w1c', 'logits_w1d']
                  : b[0] === 60
                    ? ['pre384', 'cls_attn_map']
                    : ['out'],
            release: async () => {},
            run: async (feeds: Record<string, { dims: number[] }>, fetches?: string[]) => {
              if (b[0] === 1) {
                const det = new Float32Array(38)
                const proto = new Float32Array(32 * 160 * 160)
                if (detectHit) {
                  det[0] = 100; det[1] = 100; det[2] = 500; det[3] = 500; det[4] = 0.92; det[6] = 1
                  proto.fill(1, 0, 160 * 160)
                }
                return {
                  output0: { data: det, dims: [1, 1, 38], dispose: () => {} },
                  output1: { data: proto, dims: [1, 32, 160, 160], dispose: () => {} },
                }
              }
              if (b[0] === 60) {
                w1cRunCalls.push({ dims: feeds.pixel_values.dims, fetches })
                if (fetches?.includes('cls_attn_map')) {
                  if (failAttn) throw new Error('simulated 336px WASM OOM')
                  const sal = new Float32Array(24 * 24)
                  sal[10 * 24 + 12] = 5
                  sal[10 * 24 + 13] = 4
                  return { cls_attn_map: { data: sal, dims: [1, 24, 24], dispose: () => attnDisposed++ } }
                }
                return { pre384: { data: new Float32Array([60, 61]), dims: [1, 2], dispose: () => pre384Disposed++ } }
              }
              if (b[0] === 50) {
                return {
                  logits_bio: { data: new Float32Array([3.0, 0.5]), dims: [1, 2], dispose: () => {} },
                  logits_w1c: { data: new Float32Array([2.5, 0.4]), dims: [1, 2], dispose: () => {} },
                  logits_w1d: { data: new Float32Array([2.8, 0.6]), dims: [1, 2], dispose: () => {} },
                }
              }
              return { out: { data: new Float32Array([b[0], b[0] + 1]), dims: [1, 2], dispose: () => {} } }
            },
          }
        },
      },
      Tensor: class { constructor(public type: string, public data: Float32Array, public dims: number[]) {} },
    }) as never

    // 1. Install V2 and load into memory
    fetchWith(v2List)
    const engine = createEngine(BASE, () => [], { signedIn: () => false, runtime })
    await engine.download('full', v2List, () => {})
    await engine.load('full')
    expect(createdByTag).toEqual([1, 10, 30, 40, 50])

    // 2. Upgrade to V3: ONLY w1c_pre384_attn_fp16.onnx is fetched; legacy dino-w1c stays stored for rollback!
    const before = await engine.stored()
    const off = engine.offer('full', v3List, before)
    expect(off.state).toBe('update')
    expect(off.from).toBe('slot1-3bb-20261204')
    expect(off.to).toBe('slot1-3bb-20261211')
    expect(off.plain).toBe(w1cAttnBytes.length)
    expect(off.wire).toBe(6)
    expect(off.notes).toEqual(v3Notes)

    const asked = fetchWith(v3List)
    await engine.download('full', v3List, () => {})
    expect(asked.some(u => u.includes('w1c_pre384_attn_fp16.onnx'))).toBe(true)
    expect(asked.some(u => u.includes('bioclip25h_visual_int8.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('w1d_pre384_fp16.onnx'))).toBe(false)
    expect(asked.some(u => u.includes('head_slot1_v3_26_mmi.onnx'))).toBe(false)

    const after = storedJson(store)
    expect(after.files['w1c_pre384_attn_fp16.onnx']?.role).toBe('dino-w1c-attn')
    expect(after.files['w1c_pre384_fp16.onnx']?.role).toBe('dino-w1c')
    // Viewing an older V2 listing never nags to downgrade!
    expect(engine.offer('full', v2List, after).state).toBe('current')
    expect(engine.toDownload('full', v2List, after).plain).toBe(0)

    const photo = { blob: new Blob([new Uint8Array([0x89, 0x50, 0x4e, 0x47])]), bytes: new Uint8Array([0x89, 0x50, 0x4e, 0x47]).buffer, name: 'x.png', type: 'image/png', size: 4 }

    // 3. On success crop: loads ONLY w1c_attn (reusing BioCLIP/w1d/head!) and runs ONLY ['pre384'] (0 cls_attn_map calls!)
    detectHit = true
    const outSucc = await engine.run(photo, 'full')
    expect(createdByTag).toEqual([1, 10, 30, 40, 50, 60])
    expect(outSucc.status).toBe('success')
    expect(outSucc.attnRecrop).toBeUndefined()
    expect(w1cRunCalls).toEqual([{ dims: [1, 3, 224, 224], fetches: ['pre384'] }])
    expect(attnDisposed).toBe(0)
    expect(pre384Disposed).toBe(1)

    // 4. On centre_crop_fallback: fires 336px ['cls_attn_map'] -> 224px recrop -> single-pass ['pre384'], disposes both!
    detectHit = false
    w1cRunCalls.length = 0
    const outFb = await engine.run(photo, 'full')
    expect(outFb.status).toBe('centre_crop_fallback')
    expect(outFb.attnRecrop).toBe(true)
    expect(w1cRunCalls).toEqual([
      { dims: [1, 3, 336, 336], fetches: ['cls_attn_map'] },
      { dims: [1, 3, 224, 224], fetches: ['pre384'] },
    ])
    expect(attnDisposed).toBe(1)
    expect(pre384Disposed).toBe(2)

    // 4b. If the optional 336px cls_attn_map call rejects (e.g. low-RAM phone WASM error), fail open to cutSquare!
    failAttn = true
    w1cRunCalls.length = 0
    const outFailOpen = await engine.run(photo, 'full')
    failAttn = false
    expect(outFailOpen.status).toBe('centre_crop_fallback')
    expect(outFailOpen.attnRecrop).toBeUndefined()
    expect(outFailOpen.mergedLeafP?.length).toBe(2)
    expect(w1cRunCalls).toEqual([
      { dims: [1, 3, 336, 336], fetches: ['cls_attn_map'] },
      { dims: [1, 3, 224, 224], fetches: ['pre384'] },
    ])
    expect(pre384Disposed).toBe(3)

    // 5. removeModel('full') removes BOTH dino-w1c-attn and retained dino-w1c!
    await engine.removeModel('full')
    const afterRemove = storedJson(store)
    expect(afterRemove.files['w1c_pre384_attn_fp16.onnx']).toBeUndefined()
    expect(afterRemove.files['w1c_pre384_fp16.onnx']).toBeUndefined()
  })
})
