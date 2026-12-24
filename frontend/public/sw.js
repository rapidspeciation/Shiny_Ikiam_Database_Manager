// Keeps the app usable without coverage in the field: the app files and the
// last copy of each sheet are served from cache when the network is down.
// Edits are never queued here; they stay in the page's pending changes until saved.
const CACHE = 'ithomiini-files-__BUILD__'
// The server's answers, those of Stable and of its Lab copy (the same address) apart.
// Named separately from the old shared `ithomiini-data-v1` so upgrading evicts any pre-upgrade mixed cache.
const DATA_STABLE = 'ithomiini-data-stable-v1'
const DATA_LAB = 'ithomiini-data-lab-v1'
const DATA_LEGACY = 'ithomiini-data-v1'
// Vite injects the hashed scripts and styles, including lazy tabs.
const CORE = [/*__CORE_ASSETS__*/]
const ASSETS = [/*__TAB_ASSETS__*/]
// What was shared to the installed app (a GPX file or a Wikiloc link), kept
// until the Importar screen picks it up.
const INBOX = 'ithomiini-share'
// The offline identifier test page (/prueba-offline/) and the Identificar tab's page (/identificar/): the pages, their
// scripts and runtime, and the models (put there by the page itself, in parts), and the reference photos seen or saved
// for the field (iNaturalist's, /api/identify/ref-photo). Kept on sign-out and across app versions: nothing personal,
// up to 700 MB to download.
const OFFLINE_ID = 'ithomiini-prueba-offline'
const READS = /\/api\/(auth\/session|bootstrap|table|specimens|ids|monitoring\/tracks|clutches\/(state|day)|scans\/tubes)(\?|$)/

self.addEventListener('install', event => {
  event.waitUntil(caches.open(CACHE).then(async cache => {
    // An update must be runnable before it replaces the previous working cache.
    await cache.addAll(['./', './index.html', './theme-boot.js', ...CORE])
    // An interrupted tab download must not throw away the shell or the other tabs.
    const files = ['./identificar/', ...ASSETS.filter(path => !CORE.includes(path))]
    const results = await Promise.allSettled(files.map(path => cache.add(path)))
    await Promise.allSettled(files.filter((_, i) => results[i].status === 'rejected').map(path => cache.add(path)))
  }))
  self.skipWaiting()
})

self.addEventListener('activate', event => {
  event.waitUntil(
    caches
      .keys()
      .then(keys => Promise.all(keys.filter(k => k.startsWith('ithomiini-') && k !== DATA_STABLE && k !== DATA_LAB && k !== CACHE && k !== INBOX && k !== OFFLINE_ID).map(k => caches.delete(k))))
      .then(() => self.clients.claim()),
  )
})

self.addEventListener('message', event => {
  // Sent on a switch between Stable and Lab: both versions' answers, nothing else.
  if (event.data === 'clear-data')
    event.waitUntil(Promise.all([caches.delete(DATA_LEGACY), caches.delete(DATA_STABLE), caches.delete(DATA_LAB)]))
  // Sent on sign-out so another person on this device cannot read cached sheets.
  // The offline identifier keeps its models (700 MB, nothing personal) but not the frozen-stock inventory.
  if (event.data === 'clear')
    event.waitUntil(
      Promise.all([
        caches.delete(DATA_LEGACY),
        caches.delete(DATA_STABLE),
        caches.delete(DATA_LAB),
        caches.delete(INBOX),
        caches.open(OFFLINE_ID).then(c => c.delete(new URL('prueba-offline/models/frozen-stock.json', self.registration.scope).href)),
      ]),
    )
})

const isLab = headers => headers.get('x-ithomiini-channel') === 'lab'
/**
 * The server's answers, from the network first. Kept by the version that answered (its header), given back without
 * signal by the version the page says it is of (lib/api.ts). A page that is starting does not know yet and gets
 * Stable's: Lab's answers are never taken for the team's data (so Lab does not start without signal).
 * Kept by address alone: a page's first requests carry no version and its later ones do (the answers' Vary).
 */
async function dataFirst(request) {
  try {
    const response = await fetch(request)
    if (response.ok) {
      const copy = response.clone()
      caches.open(isLab(response.headers) ? DATA_LAB : DATA_STABLE).then(cache => cache.put(request.url, copy)).catch(() => {})
    }
    return response
  } catch {
    const wantLab = isLab(request.headers)
    const cached = await (await caches.open(wantLab ? DATA_LAB : DATA_STABLE)).match(request.url)
    if (cached && isLab(cached.headers) === wantLab) return cached
    throw new Error('offline')
  }
}

async function networkFirst(request) {
  const cache = await caches.open(CACHE)
  try {
    const response = await fetch(request)
    // The current shell must keep pointing at this worker’s hashed scripts until the next install succeeds.
    if (response.ok && request.mode !== 'navigate') cache.put(request, response.clone())
    return response
  } catch {
    const cached = await cache.match(request)
    if (cached) return cached
    if (request.mode === 'navigate') {
      const shell =
        (await cache.match(new URL('./', self.registration.scope).href)) ||
        (await cache.match(new URL('./index.html', self.registration.scope).href))
      if (shell) return shell
    }
    throw new Error('offline')
  }
}

async function cacheFirst(request) {
  const cache = await caches.open(CACHE)
  // The offline test page keeps its own scripts in its cache.
  const cached = (await cache.match(request)) || (await (await caches.open(OFFLINE_ID)).match(request))
  if (cached) return cached
  const response = await fetch(request)
  // Never keep a page under a script's name (the server used to answer a missing old script with the page).
  if (response.ok && !(response.headers.get('content-type') || '').startsWith('text/html')) cache.put(request, response.clone())
  return response
}

/**
 * Android's share menu posts here (see share_target in manifest.webmanifest):
 * the shared GPX or link is kept and the app opens on Importar recorrido.
 */
async function receiveShare(request) {
  const form = await request.formData()
  const file = form.get('file')
  const shared = {
    at: Date.now(),
    title: String(form.get('title') || ''),
    text: String(form.get('text') || ''),
    url: String(form.get('url') || ''),
    file: file && typeof file !== 'string' && file.size < 20_000_000 ? { name: file.name, text: await file.text() } : null,
  }
  const inbox = await caches.open(INBOX)
  await inbox.put('./shared', new Response(JSON.stringify(shared), { headers: { 'content-type': 'application/json' } }))
  return Response.redirect(new URL('monitoreo?vista=importar&compartido=1', self.registration.scope).href, 303)
}

/** The offline test page: its runtime (ort/; onnxruntime-web pinned, a new version needs OFFLINE_ID renamed) from the cache first, the rest from the network first. */
async function offlineId(request, url) {
  const cache = await caches.open(OFFLINE_ID)
  // Its runtime (pinned) and Identificar's reference photos (the packs and the field set: files named by their photo,
  // never changed under the same name) from the phone first: a weak signal must not hold photos the phone has.
  if (url.pathname.includes('/prueba-offline/ort/') || (url.pathname.includes('/identificar/') && /\.(jpe?g|png|webp)$/i.test(url.pathname))) {
    const cached = await cache.match(request)
    if (cached) return cached
  }
  try {
    const response = await fetch(request)
    if (response.ok && response.status === 200) cache.put(request, response.clone())
    return response
  } catch {
    const cached = await cache.match(request, { ignoreSearch: request.mode === 'navigate' })
    if (cached) return cached
    const page = await (await caches.open(CACHE)).match(request, { ignoreSearch: true })
    if (page) return page
    throw new Error('offline')
  }
}

async function refPhoto(request) {
  const cache = await caches.open(OFFLINE_ID)
  const cached = await cache.match(request)
  if (cached) return cached
  const response = await fetch(request)
  if (response.ok && (response.headers.get('content-type') || '').startsWith('image/')) cache.put(request, response.clone())
  return response
}

self.addEventListener('fetch', event => {
  const { request } = event
  const url = new URL(request.url)
  if (request.method === 'POST' && url.origin === location.origin && url.pathname.endsWith('/share-target')) {
    event.respondWith(receiveShare(request))
    return
  }
  if (request.method !== 'GET' || url.origin !== location.origin) return
  // Which version answers (Stable or Lab) is asked each time.
  if (/\/api\/lab(\/|$)/.test(url.pathname)) return
  // Its models are read by the page from the cache itself; their download (ranges) goes straight to the server. So do
  // the photo packs' bundles: the page cuts them into photos and keeps those (a bundle kept here would be a second copy).
  if (url.pathname.includes('/identificar/packs/bundles/')) return
  if (url.pathname.includes('/prueba-offline/') || url.pathname.includes('/identificar/')) {
    if (!url.pathname.includes('/prueba-offline/models/')) event.respondWith(offlineId(request, url))
    return
  }
  // A reference photo never changes once published: from the phone when it has it (the field photos), kept when seen.
  if (url.pathname.endsWith('/api/identify/ref-photo')) {
    event.respondWith(refPhoto(request))
    return
  }
  const inScope = url.href.startsWith(self.registration.scope)
  const rel = inScope ? url.href.slice(self.registration.scope.length) : ''
  if (READS.test(url.pathname + url.search)) event.respondWith(dataFirst(request))
  // Assets, fonts and monitoring photos never change once published.
  else if (/\/assets\/|\/fonts\/|\/api\/monitoring\/photos\//.test(url.pathname)) event.respondWith(cacheFirst(request))
  // The page (any clean SPA route under the app's scope) and its light-or-dark boot script (it runs before the styles, so offline needs it too).
  else if (url.pathname.endsWith('/theme-boot.js') || (request.mode === 'navigate' && inScope && !rel.startsWith('api/') && !rel.startsWith('rename-app/')))
    event.respondWith(networkFirst(request))
})
