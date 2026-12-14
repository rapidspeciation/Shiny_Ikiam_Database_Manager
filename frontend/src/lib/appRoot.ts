/**
 * The app's folder (where its index.html is), as an absolute URL. The app's pages are relative to it so the app works
 * under any base path (e.g. `/` in preview or `/ithomiini/` in production); a page in a folder of its own
 * (`identificar/`) says how to get there with `<meta name="app-root" content="../">`, while `index.html` receives
 * `<base href="...">` from the server so deep routes resolve assets and API calls to the app root.
 */
export function appRoot(): string {
  if (typeof document === 'undefined' || typeof location === 'undefined') return '/'
  const meta = document.querySelector<HTMLMetaElement>('meta[name="app-root"]')?.content
  if (meta) return new URL(meta, location.href.split('#')[0]).href
  const baseHref = document.querySelector<HTMLBaseElement>('base[href]')?.getAttribute('href')
  if (baseHref) {
    const url = new URL(baseHref, `${location.origin}/`)
    if (!url.pathname.endsWith('/')) url.pathname += '/'
    return url.href
  }
  const envBase = import.meta.env?.BASE_URL
  if (
    envBase &&
    envBase.startsWith('/') &&
    (location.pathname === envBase.replace(/\/$/, '') || location.pathname.startsWith(envBase))
  ) {
    const url = new URL(envBase, `${location.origin}/`)
    if (!url.pathname.endsWith('/')) url.pathname += '/'
    return url.href
  }
  return new URL('./', location.href.split('#')[0]).href
}

/** The app's base pathname, always starting and ending with `/` (e.g. `/` or `/ithomiini/`). */
export function appBase(): string {
  if (typeof location === 'undefined') return '/'
  return new URL(appRoot()).pathname
}

/** The current route pathname relative to `appBase()`, always starting with `/` (e.g. `/sanger`). */
export function appPath(
  pathname = typeof location === 'undefined' ? '/' : location.pathname,
  base = appBase(),
): string {
  const prefix = base.endsWith('/') ? base.slice(0, -1) : base
  if (prefix && (pathname === prefix || pathname.startsWith(`${prefix}/`))) {
    return pathname.slice(prefix.length) || '/'
  }
  return pathname || '/'
}

/** Builds a clean root-relative href under `appBase()` for an in-app route (accepting `/foo` or `#/foo`). */
export function appHref(routePath: string): string {
  const clean = routePath.replace(/^#?\/+/, '')
  return `${appBase()}${clean}`
}

/** Extracts a clean in-app path+query from a legacy `#/...` hash, or null if none. */
export function legacyHashRoute(hash = typeof location === 'undefined' ? '' : location.hash): string | null {
  if (!hash.startsWith('#/')) return null
  return `/${hash.slice(1).replace(/^\/+/, '')}`
}

/**
 * Rewrites a legacy `#/...` URL (old bookmarks, emails) to its clean HTML5 history URL before the router mounts,
 * preserving query strings and base path (e.g. `/ithomiini/#/activar?t=abc` -> `/ithomiini/activar?t=abc`).
 */
export function normalizeLegacyHash(): string | null {
  if (typeof location === 'undefined' || typeof history === 'undefined') return null
  const clean = legacyHashRoute(location.hash)
  if (!clean) return null
  const prefix = appBase().replace(/\/$/, '')
  history.replaceState(history.state, '', `${prefix}${clean}`)
  return clean
}
