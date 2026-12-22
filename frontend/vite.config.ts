/// <reference types="vitest/config" />
import { defineConfig, loadEnv } from 'vite'
import vue from '@vitejs/plugin-vue'
import tailwindcss from '@tailwindcss/vite'
import { copyFile, mkdir, readdir, readFile, rm, writeFile } from 'node:fs/promises'
import { join, resolve } from 'node:path'
import { promisify } from 'node:util'
import { brotliCompress, constants } from 'node:zlib'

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
    const brotli = promisify(brotliCompress)
    const files = (await readdir(outDir, { recursive: true })).filter(f => /\.(js|css|html|svg|ttf|json|webmanifest)$/.test(f))
    await Promise.all(
      files.map(async name => {
        const data = await readFile(join(outDir, name))
        if (data.length < 1024) return
        const params = { [constants.BROTLI_PARAM_QUALITY]: 11, [constants.BROTLI_PARAM_SIZE_HINT]: data.length }
        const packed = await brotli(data, { params })
        if (packed.length < data.length * 0.9) await writeFile(join(outDir, `${name}.br`), packed)
      }),
    )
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
