/**
 * The offline identifier's models for people without an account: the same files the server sends to the team
 * (server/offline-id.mjs MODELS and FUSION_MODELS_V2, byte for byte), published on Hugging Face and fetched from
 * there in 32 MB ranges, each part checked against its SHA-256 below (the server's parts manifest has the same
 * hashes, so a model downloaded from either source counts as the same model). URLs are pinned to a commit: a new
 * model needs a new list here. Hugging Face answers the Range preflight and sends CORS headers on both resolve/
 * redirects and its CDN (`Access-Control-Allow-Origin`), which a cross-origin-isolated page (COEP require-corp) can
 * fetch in CORS mode.
 */
import type { FileRole } from './offlineId'

/** `version`: a named version (else its content); `input`: the small model's input size (lib/offlineId.ts studentSizeOf). */
export interface PublicFile {
  name: string
  role: FileRole
  bytes: number
  sha256: string
  url: string
  parts: string[]
  version?: string
  input?: { size: number; values: 'clip' }
  /** Shown with the update in Descargas (see also server/offline-id.mjs STUDENT / FUSION_MODELS_V2). */
  notes?: { es?: string; en?: string }
}

// The small model, W2 and the previous ones: the list names one (rollback by code: SMALL_SB or SMALL_L1 here and
// STUDENT_SB or STUDENT_L1 in server/offline-id.mjs; model-versions HANDOFF.md 0b).
// Model W2 (23 Nov 2026), 182 px: the server's built-in small model too (server/offline-id.mjs STUDENT). Commit
// d56b55fa adds it beside S_B and L1.
export const SMALL_W2: PublicFile = { name: "student_W2_int8.onnx", role: "student", bytes: 26327311, sha256: "52c76bd7de48fa228be885c9fa3d1d9af112cd838b25fd2e80d7dbc63ea6cd74", version: "small-W2-20261123", input: { size: 182, values: "clip" },
  url: "https://huggingface.co/fr4nzzch/butterfly-id-small-onnx/resolve/d56b55fab6c2f64258670a1f2e99dd187f43472b/student_W2_int8.onnx",
  parts: ["52c76bd7de48fa228be885c9fa3d1d9af112cd838b25fd2e80d7dbc63ea6cd74"],
  notes: { es: "Mejor en fotos nuevas de iNaturalist: acierta la especie en el 84,7\u00a0% frente al 82,7\u00a0% de la versión anterior.", en: "Better on new iNaturalist photos: the species right in 84.7\u00a0% against 82.7\u00a0% for the previous version." } }
// Model S_B (11 Nov 2026), 182 px, at its own commit fb2068d5 (kept in the repo for rollback).
export const SMALL_SB: PublicFile = { name: "student_SB_int8.onnx", role: "student", bytes: 23380320, sha256: "200343ee87918fb7b8e2d2ff8433d9aa54995c9921ab5b8f942ff3ab25385762", version: "small-SB-20261111", input: { size: 182, values: "clip" },
  url: "https://huggingface.co/fr4nzzch/butterfly-id-small-onnx/resolve/fb2068d595546d1a42e6c0f780afb82500b238c7/student_SB_int8.onnx",
  parts: ["200343ee87918fb7b8e2d2ff8433d9aa54995c9921ab5b8f942ff3ab25385762"],
  notes: { es: "Mejor en fotos nuevas de iNaturalist: acierta la especie en el 81,8\u00a0% frente al 79,4\u00a0% de la versión anterior.", en: "Better on new iNaturalist photos: the species right in 81.8\u00a0% against 79.4\u00a0% for the previous version." } }
// Model L1 (31 Oct 2026), 192 px, at its own commit 748ceb56 (still in the repo).
export const SMALL_L1: PublicFile = { name: "student_L1_int8.onnx", role: "student", bytes: 23565423, sha256: "d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb", version: "small-L1-20261031", input: { size: 192, values: "clip" },
  url: "https://huggingface.co/fr4nzzch/butterfly-id-small-onnx/resolve/748ceb56dfe2d7caf84f75bbb4b17ae0a986dbed/student_L1_int8.onnx",
  parts: ["d6bdc3e5f8721b6ff707b4f46625cc8d8c9af86c0df757f9b2619aed1cc2f5fb"] }

// Slot 1 Option A 3-backbone offline fusion for «Más preciso» (Built with DINOv3; Meta DINOv3 License).
// Matches server/offline-id.mjs FUSION_MODELS_V2 (version follows FUSION_V2_VERSION, not the publish receipt).
// Rollback: drop `...PUBLIC_FUSION_FILES` below to revert the public download offer (installed fusion stays active).
export const PUBLIC_FUSION_FILES: PublicFile[] = [
  { name: "w1c_pre384_fp16.onnx", role: "dino-w1c", bytes: 43438418, sha256: "7d0a9607a87a83806ef7b43b7e91869e59ce05be5937518c633801c94788beb8", version: "slot1-3bb-20261204",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/a33b02d114ddfd76969ba24a0b4bad91370f888f/w1c_pre384_fp16.onnx",
    parts: ["340bda450efae2d57a59d7e36e2211703568db2e0d32aa2f08381159b39d8e46", "ae38dab85d9a944567e34c6b42d8680f71ce75299f14b33847574b12256c6a0c"] },
  { name: "w1d_pre384_fp16.onnx", role: "dino-w1d", bytes: 45535968, sha256: "e556ca8cedda24c26696b02ec2e80024e9b13f743f151f682ed4e910dd3463b4", version: "slot1-3bb-20261204",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/a33b02d114ddfd76969ba24a0b4bad91370f888f/w1d_pre384_fp16.onnx",
    parts: ["a7a2808a3025c7c432a68349c6b869306b1920f21b25413c55eafa01cd6359f8", "7bbb06a982284e03089787f9aa1eedf3b69ab8cec6133d1440c2b08d02bcac95"] },
  { name: "head_slot1_v3_26_int8.json", role: "fusion-v2-head-meta", bytes: 851730, sha256: "29da9c797eab7fe52a1c8a11140db876f42252f7e761bd7efb64e371e5b269b4", version: "slot1-3bb-20261204",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/a33b02d114ddfd76969ba24a0b4bad91370f888f/head_slot1_v3_26_int8.json",
    parts: ["29da9c797eab7fe52a1c8a11140db876f42252f7e761bd7efb64e371e5b269b4"],
    notes: {
      es: "Fusión de 3 modelos con confianza calibrada (ECE limpio 1,23\u00a0%) y cabeza INT8 ONNX (−21,7\u00a0MB en zstd y 10,5× más rápida en WASM de 4 hilos frente a Slot 1 FP16).",
      en: "3-backbone fusion with calibrated confidence (1.23\u00a0% clean ECE) and an INT8 ONNX head (−21.7\u00a0MB zstd and 10.5× faster in 4-thread WASM vs Slot 1 FP16).",
    } },
  { name: "head_slot1_v3_26_mmi.onnx", role: "fusion-v2-head", bytes: 35059372, sha256: "4c460b0ae0128763fe9841c331cc1185fee3047e302a2efb302fb6f5dfcb5a17", version: "slot1-3bb-20261204",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/a33b02d114ddfd76969ba24a0b4bad91370f888f/head_slot1_v3_26_mmi.onnx",
    parts: ["9cd7a24b053a8a08555650d1d78def86d5685f5b586201c7928d9afe3aa3fecb", "7b47129aeb1ad6eaf429f85b31f6309883711c77a82b42e0cbbc529a2ebf2bba"] },
]

// ImmLep-v1 immature-stage (caterpillar & pupa) head + life-stage router + hierarchy + Smooth Beta calibrator + taxonomy names.
// Matches server/offline-id.mjs IMMATURE_MODELS (~2.0 MB total; pinned to HF commits 181ee211 / 8874ae58).
export const PUBLIC_IMMATURE_FILES: PublicFile[] = [
  { name: "head_immature_c1_s101_int8.onnx", role: "immature-head", bytes: 885688, sha256: "bb5dccb1ad7175aadb74f0f3204eb42ab0eddded94e665b23ce2c05fa4be4b22", version: "immlep_v1_c1_s101_int8",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/181ee2114c26df003a18be073e65c8eaadf6b28c/immature_v1/head_immature_c1_s101_int8.onnx",
    parts: ["bb5dccb1ad7175aadb74f0f3204eb42ab0eddded94e665b23ce2c05fa4be4b22"] },
  { name: "w2_hierarchy_meta.json", role: "immature-hierarchy", bytes: 29305, sha256: "43f3b20f87eb3d58094ed5eb132519eb1db86aa80c8c9ebae73abc2476029f36", version: "immlep_v1_c1_s101_int8",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/181ee2114c26df003a18be073e65c8eaadf6b28c/immature_v1/w2_hierarchy_meta.json",
    parts: ["43f3b20f87eb3d58094ed5eb132519eb1db86aa80c8c9ebae73abc2476029f36"] },
  { name: "w2_calibrator_frozen.json", role: "immature-calibrator", bytes: 914, sha256: "caef746355d62ea93133fdacb91c3424b09fa934a816d324c584e367f19e44c6", version: "immlep_v1_c1_s101_int8",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/181ee2114c26df003a18be073e65c8eaadf6b28c/immature_v1/w2_calibrator_frozen.json",
    parts: ["caef746355d62ea93133fdacb91c3424b09fa934a816d324c584e367f19e44c6"] },
  { name: "immature_taxonomy_names.json", role: "immature-taxonomy", bytes: 29697, sha256: "7eaec1b6922c9bf3e95e8991962e2353d3057b2d28262483f039528a1f7dcb32", version: "immlep_v1_c1_s101_int8",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/181ee2114c26df003a18be073e65c8eaadf6b28c/immature_v1/immature_taxonomy_names.json",
    parts: ["7eaec1b6922c9bf3e95e8991962e2353d3057b2d28262483f039528a1f7dcb32"] },
  { name: "lifestage_head_cs6t_fp16.bin", role: "immature-lifestage", bytes: 1065304, sha256: "26446fa4f5fe6aa8cabc54e274ff645d8212ef68e65b91298ec433b30e424324", version: "immlep_v1_c1_s101_int8",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx/resolve/8874ae5843d7c813147b2fe195d007448934ff45/immature_v1/lifestage_head_cs6t_fp16.bin",
    parts: ["26446fa4f5fe6aa8cabc54e274ff645d8212ef68e65b91298ec433b30e424324"] },
]

export const PUBLIC_FILES: PublicFile[] = [
  { name: "wing_seg_s2.onnx", role: "detector", bytes: 11081888, sha256: "32763314aa910988a50c80569b5803075aeae5544a4cdc7e20a6524f5ea9e836",
    url: "https://huggingface.co/fr4nzzch/butterfly-wing-detector-onnx/resolve/793b7de4db0de23778cbd3cccc70fa3f3544497e/wing_seg_s2.onnx",
    parts: ["32763314aa910988a50c80569b5803075aeae5544a4cdc7e20a6524f5ea9e836"] },
  { name: "bioclip25h_visual_int8.onnx", role: "encoder", bytes: 637881455, sha256: "bf27f8e52aa74c295fb725b98fb6bd2fd467f7d4a9e1e2e7f04c610f1245cca1",
    url: "https://huggingface.co/fr4nzzch/bioclip-2.5-vith14-visual-int8-onnx/resolve/988bf8dfda58c7df8150c3d1fe3a425244641ded/bioclip25h_visual_int8.onnx",
    parts: ["9f612177342619a27ae6c23e69cb50da25ab792d11860e5dda6fc35b708171df", "4fc1094aba6be1264d29e6aa2c26c75eadcd5277143aee24ecd3fee62fceca9b", "0f42176f5fcf12bcdf098c414ad4dde11f1238b431bafa4898283ce63fc84a88", "748d384d3d86e94369fe01551c3c4dd0df6a87a3cef94a2ace05e83ba86d52ef", "1d7001ec95601f37936de9afa352698d53bf40801cc05edcdd243043b9ab2c81", "38146d6811a8bb80efa4b5ae2bd9434fb34341d2d7336a3f1305f63aa663cc04", "eda8862d04c9cd94ce0212b6501ebade23a47edc9e99b926d3b6f2feeb45a128", "58a9da120dd02a4addb4e2da35c0eb7231ed6bd35fb60433fc6fe262b3e2d815", "c33ff5f5d59bf45c9a7666cbc3b38d5c134bc8d88acff861db516277d8be12c5", "4ff7bfa2e823587217ca304f24e32de0e1d39f73d2621e448d3c676bbd5b2bf3", "a308e6cbace0acd44c3d643f802b65aa5ffdbdd4867ade72f0bc8084140f8329", "f154747ec814c9325253e1e575f97aaaf0451aa7d43bc76bcc62d5f9eddcf540", "08394c60c8871db29f0fd7c72db5c4ef0df302062c77359b00fbb10fd27ec8a6", "2c71e874f52f6c12ecf3fb96d270d8260820bae89ea39789542700020a67c352", "13217752bfa84ff31cf15f09c1237b3bb505f01d0875b7b6c272eb20948ec8a8", "e05a4da3969aacad186463b32f6692c87da53acce21353d5a81b149f6f943bd8", "fec33ed4f0e3f42e57c1e5d0a0d7aae326819dccb9624c3393cd6c006a030c1f", "894d82bbc18cb9ff2853c5e635de6ff2bd85e608f3b6451a6039011d493a2a4a", "51c94d579fc662f45a666e9a2ede41528817248204c832b98b161abb0310c1da", "06859b7555c752d749d5dfd38dc0de70296ddafc51d4e931c34c6a0e1185e81c"] },
  // Head 6fa6ab78 (5 Nov 2026: the alias recipe retrained on V5N serving crops with label fixes; same 15,347 leaves).
  { name: "head_6fa6ab78.json", role: "head-meta", bytes: 748736, sha256: "9c0845ecc74ad420ea199a168328c47470ea408f5964a3897452c57a571d3735",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-classifier/resolve/4bb06f9080809ca6b3196f49baeea78870a8d1ec/offline/head_6fa6ab78.json",
    parts: ["9c0845ecc74ad420ea199a168328c47470ea408f5964a3897452c57a571d3735"] },
  { name: "head_6fa6ab78_fp16.bin", role: "head", bytes: 31430656, sha256: "d20188e14a19a11eb6f8b82543017ef78314dd89e3e57814d101fe6373112660",
    url: "https://huggingface.co/fr4nzzch/butterfly-id-classifier/resolve/4bb06f9080809ca6b3196f49baeea78870a8d1ec/offline/head_6fa6ab78_fp16.bin",
    parts: ["d20188e14a19a11eb6f8b82543017ef78314dd89e3e57814d101fe6373112660"] },
  SMALL_W2,
  ...PUBLIC_FUSION_FILES,
  ...PUBLIC_IMMATURE_FILES,
]

/** The models' public pages (licence and model card), for «Acerca de y licencias». */
export const MODEL_PAGES = {
  detector: 'https://huggingface.co/fr4nzzch/butterfly-wing-detector-onnx',
  detectorSource: 'https://huggingface.co/fr4nzzch/butterfly-wing-detector-onnx/tree/main/source',
  encoder: 'https://huggingface.co/fr4nzzch/bioclip-2.5-vith14-visual-int8-onnx',
  upstream: 'https://huggingface.co/imageomics/bioclip-2.5-vith14',
  small: 'https://huggingface.co/fr4nzzch/butterfly-id-small-onnx',
  head: 'https://huggingface.co/fr4nzzch/butterfly-id-classifier',
  fusion: 'https://huggingface.co/fr4nzzch/butterfly-id-slot1-fusion-onnx',
  dinov3License: 'https://github.com/facebookresearch/dinov3/blob/main/LICENSE.md',
}
