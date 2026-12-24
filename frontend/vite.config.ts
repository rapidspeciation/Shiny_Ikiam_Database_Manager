/// <reference types="vitest/config" />
import { defineConfig, loadEnv } from 'vite'
import vue from '@vitejs/plugin-vue'
import tailwindcss from '@tailwindcss/vite'
import { createHash } from 'node:crypto'
import { copyFile, mkdir, readdir, readFile, rename, rm, stat, utimes, writeFile } from 'node:fs/promises'
import { availableParallelism, homedir } from 'node:os'
import { join, resolve } from 'node:path'
import { promisify } from 'node:util'
import { brotliCompress, brotliDecompress, constants } from 'node:zlib'

// The app is served under a configurable base path (default /ithomiini/), so
// production assets use relative URLs. The dev server proxies the API to a
// locally running backend (see README).
// Each build has an ID, written to version.json: an open page compares it with
// its own to tell the person a new version was deployed (lib/updates.ts).
const buildId = new Date().toISOString()
const version = {
  name: 'version-file',
  generateBundle(this: { emitFile: (file: { type: 'asset'; fileName: string; source: string }) => void }) {
    this.emitFile({ type: 'asset', fileName: 'version.json', source: JSON.stringify({ build: buildId }) })
  },
}

const compress = promisify(brotliCompress)
// With `info`, the decoder too: its bytesWritten is how much of the input it took (Node's types leave this form out).
const decompress = promisify(brotliDecompress) as unknown as (data: Buffer, options: { info: true; maxOutputLength: number }) => Promise<{ buffer: Buffer; engine: { bytesWritten: number } }>
let tmpSeq = 0
/** Kept from one build to the next, in the deploy cache (scripts/deploy.sh): the brotli copies by what they are of. */
export const brotliCacheDir = () => join(process.env.ITHOMIINI_DEPLOY_CACHE || join(homedir(), '.cache', 'ithomiini-deploy'), 'brotli')
/** Files compressed at once: ITHOMIINI_BUILD_THREADS, else UV_THREADPOOL_SIZE (the threads that compress), else the cores up to 4. */
export function buildThreads(env = process.env) {
  for (const given of [env.ITHOMIINI_BUILD_THREADS, env.UV_THREADPOOL_SIZE]) if (Number.isInteger(Number(given)) && Number(given) > 0) return Number(given)
  return Math.min(availableParallelism(), 4)
}
/**
 * `data` at brotli's highest level (11), kept in `dir` by its own hash (and brotli's version), so a file that did not
 * change is not compressed again: at this level that is most of a build's time. A kept copy counts only when it
 * unpacks to exactly `data`, to its last byte (node ignores what follows the end of the stream, a browser may not); a cache that cannot be written costs the time, never the build.
 */
export async function brotliCached(data: Buffer, dir = brotliCacheDir()): Promise<{ packed: Buffer; hit: boolean }> {
  const kept = join(dir, `${createHash('sha256').update(data).digest('hex')}.q11-${process.versions.brotli}.br`)
  try {
    const packed = await readFile(kept)
    const { buffer, engine } = await decompress(packed, { info: true, maxOutputLength: Math.max(data.length, 1) })
    if (data.equals(buffer) && engine.bytesWritten === packed.length) {
      // Its last use, for pruneBrotliCache.
      await utimes(kept, new Date(), new Date()).catch(() => {})
      return { packed, hit: true }
    }
  } catch {
    // Not kept yet, or damaged: made again.
  }
  const packed = await compress(data, { params: { [constants.BROTLI_PARAM_QUALITY]: 11, [constants.BROTLI_PARAM_SIZE_HINT]: data.length } })
  // One per call: two files with the same bytes are packed at the same time.
  const tmp = `${kept}.${process.pid}.${++tmpSeq}.tmp`
  try {
    await mkdir(dir, { recursive: true })
    await writeFile(tmp, packed)
    await rename(tmp, kept)
  } catch (error) {
    console.warn(`Brotli copy not kept (${(error as Error).message})`)
    await rm(tmp, { force: true }).catch(() => {})
  }
  return { packed, hit: false }
}
/** Drops the copies no build used for `days`. */
export async function pruneBrotliCache(dir = brotliCacheDir(), days = 30) {
  const before = Date.now() - days * 24 * 3600_000
  for (const name of await readdir(dir).catch(() => [] as string[])) {
    if (!/^[0-9a-f]{64}\.q11-.*\.(br|tmp)$/.test(name)) continue
    const path = join(dir, name)
    const { mtimeMs } = await stat(path).catch(() => ({ mtimeMs: Infinity }))
    if (mtimeMs < before) await rm(path, { force: true }).catch(() => {})
  }
}

// Every built script, style, font and page also as <file>.br, at brotli's highest level: the server
// sends that copy to browsers that take brotli (server/index.mjs serveStatic). It is about a fifth
// smaller than what the proxy compresses on the fly (zstd or gzip), and the fonts, which the proxy
// leaves alone, go from 1.5 MB to 0.5 MB.
let outDir = ''
const precompress = {
  name: 'precompress',
  apply: 'build' as const,
  configResolved(config: { root: string; build: { outDir: string } }) {
    outDir = resolve(config.root, config.build.outDir)
  },
  async closeBundle() {
    const worker = join(outDir, 'sw.js')
    const assets = (await readdir(join(outDir, 'assets'))).filter(f => /\.(js|css|wasm)$/.test(f)).map(f => './assets/' + f)
    const html = await readFile(join(outDir, 'index.html'), 'utf8')
    const core = [...html.matchAll(/(?:src|href)="(\.\/assets\/[^"]+\.(?:js|css))"/g)].map(m => m[1])
    if (!core.some(file => file.endsWith('.js'))) throw new Error('Missing offline entry script')
    await writeFile(worker, (await readFile(worker, 'utf8')).replace('__BUILD__', buildId)
      .replace('/*__CORE_ASSETS__*/', JSON.stringify(core).slice(1, -1))
      .replace('/*__TAB_ASSETS__*/', JSON.stringify(assets).slice(1, -1)))
    const files = (await readdir(outDir, { recursive: true })).filter(f => /\.(js|css|html|svg|ttf|json|webmanifest)$/.test(f))
    let made = 0
    let kept = 0
    const next = files.values()
    const take = async () => {
      for (const name of next) {
        const data = await readFile(join(outDir, name))
        if (data.length < 1024) continue
        const { packed, hit } = await brotliCached(data)
        if (hit) kept++
        else made++
        if (packed.length < data.length * 0.9) await writeFile(join(outDir, `${name}.br`), packed)
      }
    }
    await Promise.all(Array.from({ length: buildThreads() }, take))
    await pruneBrotliCache()
    console.log(`Brotli copies: ${made} compressed, ${kept} from the cache`)
  },
}

// The offline identifier test page (prueba-offline/index.html, server/offline-id.mjs) loads onnxruntime-web's
// runtime from its own folder, where the server sends it with the page's cross-origin isolation headers (its
// threads are workers): the plain WebAssembly build (the encoder) and the WebGPU one (the wing detector).
const ortFiles = [
  'ort.wasm.min.mjs', 'ort-wasm-simd-threaded.mjs', 'ort-wasm-simd-threaded.wasm',
  'ort.webgpu.min.mjs', 'ort-wasm-simd-threaded.asyncify.mjs', 'ort-wasm-simd-threaded.asyncify.wasm',
]
const offlineRuntime = {
  name: 'offline-runtime',
  apply: 'build' as const,
  async writeBundle() {
    const to = join(outDir, 'prueba-offline', 'ort')
    await mkdir(to, { recursive: true })
    await Promise.all(ortFiles.map(f => copyFile(resolve(import.meta.dirname, 'node_modules/onnxruntime-web/dist', f), join(to, f))))
  },
}

// Keep Confirmar visual card static assets out of production builds unless VITE_CONFIRM_VISUAL_CARDS=1.
function confirmarAssetsGate(enabled: boolean) {
  return {
    name: 'confirmar-assets-gate',
    apply: 'build' as const,
    async writeBundle() {
      if (!enabled) {
        await rm(join(outDir, 'identificar', 'confirmar'), { recursive: true, force: true })
      }
    },
  }
}

// Lib tests that need a page (document, window or localStorage).
const libWithPage = ['bestPhotos', 'camera', 'cellBar', 'cleanUrls', 'clipboard', 'curatedPhotos', 'disabledReason', 'docReview', 'gridKeys', 'identifyHistory', 'identifyRefs', 'oldReader', 'packBundles', 'photoCountry', 'photoPacks', 'proposalColumns', 'theme'].map(
  name => `src/lib/__tests__/${name}.test.ts`,
)

export default defineConfig(({ command, mode }) => {
  const env = loadEnv(mode, import.meta.dirname, '')
  const confirmarEnabled = env.VITE_CONFIRM_VISUAL_CARDS === '1'
  return {
  base: command === 'serve' ? '/ithomiini/' : './',
  resolve: {
    alias: [
      { find: '@zxing-wasm/reader', replacement: resolve(import.meta.dirname, '../server/vendor/zxing-wasm/es/reader/index.js') },
      // Asked for as …/wasm?url: a string only matches the whole import.
      { find: /^@zxing-wasm\/wasm(?=\?|$)/, replacement: resolve(import.meta.dirname, '../server/vendor/zxing-wasm/reader/zxing_reader.wasm') },
    ],
  },
  worker: {
    format: 'es',
  },
  plugins: [vue(), tailwindcss(), version, confirmarAssetsGate(confirmarEnabled), precompress, offlineRuntime],
  define: { __BUILD_ID__: JSON.stringify(command === 'serve' ? 'dev' : buildId) },
  build: {
    outDir: '../web',
    emptyOutDir: true,
    chunkSizeWarningLimit: 900,
    // The gzip size of each chunk, only for the printed list: no browser gets gzip from here.
    reportCompressedSize: false,
    rollupOptions: { input: { main: resolve(import.meta.dirname, 'index.html'), offline: resolve(import.meta.dirname, 'prueba-offline/index.html'), identify: resolve(import.meta.dirname, 'identificar/index.html') } },
  },
  server: {
    port: 5173,
    fs: { allow: [resolve(import.meta.dirname, '..')] },
    proxy: { '/ithomiini/api': { target: process.env.API_TARGET || 'http://127.0.0.1:8794', changeOrigin: false } },
  },
  // Tests check the Spanish texts (the keys); i18n.test.ts switches language itself.
  // Lib tests run in Node, where Vue loads natively and no page is built per file;
  // they also share loaded modules within a worker (isolate: false), so the
  // translations load once per worker — the setup file still runs per test file.
  // Components, views, composables, stores and the lib tests that use the page or
  // localStorage run in happy-dom, each file on its own.
  test: {
    // test-no-ai.mjs: no test may use a model CLI, an AI host or T3 (tests/helpers/no-ai-core.mjs).
    setupFiles: ['./src/test-setup.ts', './src/test-no-ai.mjs'],
    // Images of /public that templates name by their site path (src="/logo.svg?v=1") load as an empty module.
    alias: [{ find: /^\/[\w-]+\.svg\?v=\d+$/, replacement: resolve(import.meta.dirname, 'src/test-asset.ts') }],
    projects: [
      {
        extends: true,
        test: { name: 'node', environment: 'node', isolate: false, include: ['src/lib/**/*.test.ts'], exclude: libWithPage },
      },
      {
        extends: true,
        test: { name: 'dom', environment: 'happy-dom', include: ['src/{components,composables,stores,views}/**/*.test.ts', ...libWithPage] },
      },
    ],
  },
  }
})
