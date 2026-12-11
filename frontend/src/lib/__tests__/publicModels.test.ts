import { afterEach, describe, expect, it, vi } from 'vitest'
import { fullRolesFor, FUSION_V3_FULL_ROLES, FUSION_V3_ROLES, hasFusionV3Listing, hasImmatureListing, IMMATURE_ROLES, isCurrent, MODEL_ROLES, modelReady, rolesReady, sameFile, studentSizeOf, type ListedFile, type StoredFile } from '../offlineId'
import { MODEL_PAGES, PUBLIC_FILES, PUBLIC_FUSION_FILES, PUBLIC_IMMATURE_FILES } from '../publicModels'
import { ITHOMIINI_GENERA } from '../ithomiiniGenera'
import { createEngine, PART, publicListing } from '../offlineEngine'

afterEach(() => {
  vi.unstubAllGlobals()
})

describe('the public (Hugging Face) models', () => {
  it('cover both models plus Slot 1 M3 fusion, pinned to a commit, one hash per 32 MB part', () => {
    for (const roles of Object.values(MODEL_ROLES)) for (const r of roles) expect(PUBLIC_FILES.some(f => f.role === r)).toBe(true)
    for (const r of FUSION_V3_ROLES) expect(PUBLIC_FILES.some(f => f.role === r)).toBe(true)
    for (const r of IMMATURE_ROLES) expect(PUBLIC_FILES.some(f => f.role === r)).toBe(true)
    expect(hasFusionV3Listing(PUBLIC_FILES)).toBe(true)
    expect(hasImmatureListing(PUBLIC_FILES)).toBe(true)
    expect(fullRolesFor(PUBLIC_FILES)).toEqual([...FUSION_V3_FULL_ROLES, ...IMMATURE_ROLES])
    for (const f of PUBLIC_FILES) {
      expect(f.url).toMatch(/^https:\/\/huggingface\.co\/fr4nzzch\/[\w.-]+\/resolve\/[0-9a-f]{40}\//)
      expect(f.parts.length).toBe(Math.ceil(f.bytes / PART))
      for (const h of [f.sha256, ...f.parts]) expect(h).toMatch(/^[0-9a-f]{64}$/)
      // A file of one part: its part hash is the file's.
      if (f.parts.length === 1) expect(f.parts[0]).toBe(f.sha256)
    }
    expect(MODEL_PAGES.fusion).toBe('https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx')
    expect(MODEL_PAGES.dinov3License).toBe('https://github.com/facebookresearch/dinov3/blob/main/LICENSE.md')
    expect(ITHOMIINI_GENERA).toContain('Mechanitis')
  })

  it('a model kept from the server counts as the public copy (same part hashes), and the other way round', () => {
    const pub = publicListing()
    // Pre-version stored entries (no sha256): exercises sameFile part-hash fallback in both directions.
    const fromServer: Record<string, StoredFile> = Object.fromEntries(pub.map(f => [f.name, { etag: `"server-${f.name}"`, bytes: f.bytes, role: f.role, parts: f.parts }]))
    expect(modelReady('small', fromServer, pub as ListedFile[])).toBe(true)
    expect(modelReady('full', fromServer, pub as ListedFile[])).toBe(true)
    expect(rolesReady(FUSION_V3_FULL_ROLES, fromServer, pub as ListedFile[])).toBe(true)
    for (const f of pub) expect(isCurrent(fromServer[f.name], f as ListedFile)).toBe(true)
    const server: ListedFile[] = pub.map(f => ({ name: f.name, etag: `"other-${f.name}"`, bytes: f.bytes, role: f.role, parts: f.parts }))
    const fromHf: Record<string, StoredFile> = Object.fromEntries(pub.map(f => [f.name, { etag: f.etag, bytes: f.bytes, role: f.role, parts: f.parts }]))
    expect(modelReady('small', fromHf, server)).toBe(true)
    expect(rolesReady(FUSION_V3_FULL_ROLES, fromHf, server)).toBe(true)
  })

  it('different bytes, or no hashes to compare, are not the same file', () => {
    const f = publicListing()[0] as ListedFile
    expect(sameFile({ etag: '"x"', bytes: f.bytes }, f)).toBe(false)
    expect(sameFile({ etag: '"x"', bytes: f.bytes, parts: ['0'.repeat(64)] }, f)).toBe(false)
    expect(sameFile({ etag: '"x"', bytes: f.bytes + 1, parts: f.parts }, f)).toBe(false)
    expect(sameFile({ etag: f.etag, bytes: f.bytes }, f)).toBe(true)
    expect(sameFile(undefined, f)).toBe(false)
  })
})

describe('public Slot 1 M3 fusion matches server/offline-id.mjs FUSION_MODELS_V3', () => {
  it('lists the exact same 4 M3 files, versions, bytes and SHA-256 pinned to the HF repo commit, with bilingual notes', async () => {
    const url = new URL('../../../../server/offline-id.mjs', import.meta.url).href
    const { FUSION_MODELS_V3, FUSION_V3_VERSION, FUSION_V3_NOTES } = await import(/* @vite-ignore */ url)
    expect(PUBLIC_FUSION_FILES).toHaveLength(4)
    const pub = publicListing()
    for (const srv of FUSION_MODELS_V3) {
      const f = pub.find(x => x.role === srv.role)!
      expect(f, srv.role).toBeDefined()
      expect({ name: f.name, role: f.role, bytes: f.bytes, sha256: f.sha256, version: f.version }).toEqual({
        name: srv.name,
        role: srv.role,
        bytes: srv.bytes,
        sha256: srv.sha256,
        version: FUSION_V3_VERSION,
      })
      const commit = srv.role === 'dino-w1c-attn' ? '807f00aa25b06ce4e068b0aba5a45e5c53363d72' : 'a33b02d114ddfd76969ba24a0b4bad91370f888f'
      expect(f.url).toBe(`https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/${commit}/${srv.name}`)
      if (srv.role === 'fusion-v2-head-meta') {
        expect(f.notes).toEqual(FUSION_V3_NOTES)
      }
    }
  })

  it('signed-out engine offers M3 + ImmLep-v1 for fresh phones (~776 MB), delta-updates legacy full (~127 MB, no BioCLIP), delta-updates Option A + ImmLep-v1 (43.8 MB w1c_attn only), and sees server copy as current', async () => {
    vi.stubGlobal('self', { crossOriginIsolated: false })
    vi.stubGlobal('navigator', { onLine: true })
    const engine = createEngine('https://ithomiini-ikiam.com/prueba-offline/', () => [], { signedIn: () => false })
    const listing = await engine.list()
    expect('files' in listing && listing.source).toBe('public')
    if (!('files' in listing)) throw new Error('expected public listing')
    const files = listing.files
    expect(hasFusionV3Listing(files)).toBe(true)
    expect(hasImmatureListing(files)).toBe(true)

    const IMM_BYTES = 2010908
    const W1C_ATTN_BYTES = 43821633
    const FULL_BYTES = 774232046 + IMM_BYTES
    const FULL_ROLES = [...FUSION_V3_FULL_ROLES, ...IMMATURE_ROLES]

    // Fresh signed-out phone: full is 11 files (detector + encoder + 4 M3 + 5 ImmLep-v1) = 776,242,954 B
    const freshSize = engine.toDownload('full', files, null)
    expect(freshSize).toEqual({ plain: FULL_BYTES, wire: FULL_BYTES, total: FULL_BYTES })
    const freshOffer = engine.offer('full', files, null)
    expect(freshOffer.state).toBe('missing')
    expect(freshOffer.to).toBe('slot1-3bb-20261211')
    expect(freshOffer.total).toBe(FULL_BYTES)

    // Signed-out phone holding legacy head_6fa6ab78 gets a seamless delta update (BioCLIP kept)
    const legacyStored = {
      at: '2026-11-10T00:00:00Z',
      files: Object.fromEntries(
        files
          .filter(f => MODEL_ROLES.full.includes(f.role))
          .map(f => [f.name, { etag: f.etag, bytes: f.bytes, role: f.role, parts: f.parts, sha256: f.sha256 }]),
      ),
    }
    const deltaOffer = engine.offer('full', files, legacyStored)
    expect(deltaOffer.state).toBe('update')
    expect(deltaOffer.plain).toBe(125268703 + IMM_BYTES)
    expect(deltaOffer.wire).toBe(125268703 + IMM_BYTES)
    expect(deltaOffer.total).toBe(FULL_BYTES)
    expect(deltaOffer.fromBytes).toBe(681142735)
    expect(deltaOffer.toBytes).toBe(FULL_BYTES)

    // Phone already holding Option A + ImmLep-v1 (legacy dino-w1c) gets ONLY the 43.8 MB w1c_attn delta!
    const optionAWithImm = {
      at: '2026-12-05T00:00:00Z',
      files: {
        ...Object.fromEntries(
          files
            .filter(f => FULL_ROLES.includes(f.role) && f.role !== 'dino-w1c-attn')
            .map(f => [f.name, { etag: `"server-${f.name}"`, bytes: f.bytes, role: f.role, parts: f.parts, sha256: f.sha256, version: 'slot1-3bb-20261204' }]),
        ),
        'w1c_pre384_fp16.onnx': {
          etag: '"server-w1c"',
          bytes: 43438418,
          role: 'dino-w1c',
          sha256: '7d0a9607a87a83806ef7b43b7e91869e59ce05be5937518c633801c94788beb8',
          version: 'slot1-3bb-20261204',
        },
      },
    }
    const attnDelta = engine.offer('full', files, optionAWithImm)
    expect(attnDelta.state).toBe('update')
    expect(attnDelta.plain).toBe(W1C_ATTN_BYTES)
    expect(attnDelta.from).toBe('slot1-3bb-20261204')
    expect(attnDelta.to).toBe('slot1-3bb-20261211')

    // Phone that downloaded M3 + ImmLep-v1 from the server (different ETag, identical SHA-256 & part hashes) is already current
    const serverStored = {
      at: '2026-12-11T00:00:00Z',
      files: Object.fromEntries(
        files
          .filter(f => FULL_ROLES.includes(f.role))
          .map(f => [f.name, { etag: `"server-${f.name}"`, bytes: f.bytes, role: f.role, parts: f.parts, sha256: f.sha256, version: f.version }]),
      ),
    }
    const syncedOffer = engine.offer('full', files, serverStored)
    expect(syncedOffer.state).toBe('current')
    expect(syncedOffer.plain).toBe(0)
    expect(syncedOffer.from).toBe('slot1-3bb-20261211')
    expect(engine.toDownload('full', files, serverStored).plain).toBe(0)
  })
})

describe('public ImmLep-v1 immature bundle matches server/offline-id.mjs IMMATURE_MODELS', () => {
  it('lists the exact same 5 immature_v1 files, bytes and SHA-256 pinned to HF commits 181ee211 / 8874ae58', async () => {
    const url = new URL('../../../../server/offline-id.mjs', import.meta.url).href
    const { IMMATURE_MODELS, IMMATURE_VERSION } = await import(/* @vite-ignore */ url)
    expect(PUBLIC_IMMATURE_FILES).toHaveLength(5)
    const pub = publicListing()
    for (const srv of IMMATURE_MODELS) {
      const f = pub.find(x => x.role === srv.role)!
      expect(f, srv.role).toBeDefined()
      expect({ name: f.name, role: f.role, bytes: f.bytes, sha256: f.sha256, version: f.version }).toEqual({
        name: srv.name,
        role: srv.role,
        bytes: srv.bytes,
        sha256: srv.sha256,
        version: IMMATURE_VERSION,
      })
      const commit = srv.role === 'immature-lifestage' ? '8874ae5843d7c813147b2fe195d007448934ff45' : '181ee2114c26df003a18be073e65c8eaadf6b28c'
      expect(f.url).toBe(`https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/${commit}/immature_v1/${srv.name}`)
    }
  })
})

describe('the public small model is the server\'s current one (server/offline-id.mjs STUDENT: W2, or S_B / L1 after a rollback)', () => {
  it('the same file, version, input size and note; a phone holding S_B or L1 from Hugging Face is offered W2', async () => {
    const url = new URL('../../../../server/offline-id.mjs', import.meta.url).href
    const { STUDENT } = await import(/* @vite-ignore */ url)
    const small = publicListing().find(f => f.role === 'student')!
    expect({ name: small.name, bytes: small.bytes, sha256: small.sha256, version: small.version, input: small.input, notes: small.notes }).toEqual({
      name: STUDENT.name,
      bytes: STUDENT.bytes,
      sha256: STUDENT.sha256,
      version: STUDENT.version,
      input: STUDENT.input,
      notes: STUDENT.notes,
    })
    expect(small.url).toContain(`/fr4nzzch/butterfly-id-small-onnx/resolve/`)
    if (small.name === 'student_W2_int8.onnx') {
      expect(small.url).toContain('/resolve/d56b55fab6c2f64258670a1f2e99dd187f43472b/')
      expect(small.notes?.es).toBe('Mejor en fotos nuevas de iNaturalist: acierta la especie en el 84,7 % frente al 82,7 % de la versión anterior.')
      const sb: StoredFile = { etag: '"sha256-200343ee87918fb7b8e2d2ff8433d9aa54995c9921ab5b8f942ff3ab25385762"', bytes: 23380320, role: 'student', parts: ['200343ee87918fb7b8e2d2ff8433d9aa54995c9921ab5b8f942ff3ab25385762'], version: 'small-SB-20261111', input: { size: 182 } }
      const l1: StoredFile = { etag: '"sha256-d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb"', bytes: 23565423, role: 'student', parts: ['d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb'] }
      expect(isCurrent(sb, small as ListedFile)).toBe(false)
      expect(isCurrent(l1, small as ListedFile)).toBe(false)
      expect(studentSizeOf({}, 'student_W2_int8.onnx')).toBe(182)
      expect(studentSizeOf(sb, 'student_SB_int8.onnx')).toBe(182)
      expect(studentSizeOf(l1, 'student_L1_int8.onnx')).toBe(192)
    } else if (small.name === 'student_SB_int8.onnx') {
      expect(small.url).toContain('/resolve/fb2068d595546d1a42e6c0f780afb82500b238c7/')
      expect(small.notes?.es).toBe('Mejor en fotos nuevas de iNaturalist: acierta la especie en el 81,8 % frente al 79,4 % de la versión anterior.')
      // L1 as a signed-out phone kept it (its Hugging Face ETag and part hash, no version): not current, so an update.
      const l1: StoredFile = { etag: '"sha256-d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb"', bytes: 23565423, role: 'student', parts: ['d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb'] }
      expect(isCurrent(l1, small as ListedFile)).toBe(false)
      expect(studentSizeOf(l1, 'student_L1_int8.onnx')).toBe(192)
    }
  })
})

describe('reference photo credits', () => {
  it('link each licence to its Creative Commons deed and each photo to its iNaturalist page', async () => {
    const { licenseUrl, inatPhotoPage } = await import('../identifyRefs')
    expect(licenseUrl('CC-BY-NC-ND')).toBe('https://creativecommons.org/licenses/by-nc-nd/4.0/')
    expect(licenseUrl('CC-BY')).toBe('https://creativecommons.org/licenses/by/4.0/')
    expect(licenseUrl('CC0')).toBe('https://creativecommons.org/publicdomain/zero/1.0/')
    expect(licenseUrl('')).toBeNull()
    expect(inatPhotoPage('https://inaturalist-open-data.s3.amazonaws.com/photos/27132503/small.jpg')).toBe('https://www.inaturalist.org/photos/27132503')
  })
})
