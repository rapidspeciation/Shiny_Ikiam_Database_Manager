import { afterEach, describe, expect, it } from 'vitest'
import { createApp } from 'vue'
import { appBase, appHref, appPath, appRoot, legacyHashRoute, normalizeLegacyHash } from '../appRoot'
import { createAppRouter } from '../../router'

function setBase(href: string | null) {
  document.head.querySelectorAll('base, meta[name="app-root"]').forEach(el => el.remove())
  if (href) {
    const el = document.createElement('base')
    el.setAttribute('href', href)
    document.head.append(el)
  }
}

function setMetaRoot(content: string) {
  document.head.querySelectorAll('base, meta[name="app-root"]').forEach(el => el.remove())
  const meta = document.createElement('meta')
  meta.name = 'app-root'
  meta.content = content
  document.head.append(meta)
}

afterEach(() => {
  setBase(null)
  history.replaceState(null, '', '/')
})

describe('dynamic base path helpers', () => {
  it('resolves appRoot, appBase, appPath and appHref at root (/) even on nested routes', () => {
    setBase('/')
    history.replaceState(null, '', '/propuestas/test-1')
    expect(appBase()).toBe('/')
    expect(appRoot()).toBe(`${location.origin}/`)
    expect(appPath()).toBe('/propuestas/test-1')
    expect(appHref('/sanger')).toBe('/sanger')
    expect(appHref('#/tubos')).toBe('/tubos')
  })

  it('resolves appRoot, appBase, appPath and appHref under /ithomiini/ on nested routes', () => {
    setBase('/ithomiini/')
    history.replaceState(null, '', '/ithomiini/propuestas/test-1')
    expect(appBase()).toBe('/ithomiini/')
    expect(appRoot()).toBe(`${location.origin}/ithomiini/`)
    expect(appPath()).toBe('/propuestas/test-1')
    expect(appHref('/sanger')).toBe('/ithomiini/sanger')
    expect(appHref('#/tubos')).toBe('/ithomiini/tubos')
  })

  it('resolves appRoot from meta[name="app-root"] on standalone pages', () => {
    setMetaRoot('../')
    history.replaceState(null, '', '/ithomiini/identificar/?vista=descargas')
    expect(appRoot()).toBe(`${location.origin}/ithomiini/`)
    expect(appBase()).toBe('/ithomiini/')
  })
})

describe('legacy /#/... hash redirect', () => {
  it('parses legacy hash routes and blocks protocol-relative URLs', () => {
    expect(legacyHashRoute('#/sanger')).toBe('/sanger')
    expect(legacyHashRoute('#/activar?t=abc')).toBe('/activar?t=abc')
    expect(legacyHashRoute('#//evil.example/foo')).toBe('/evil.example/foo')
    expect(legacyHashRoute('#section')).toBeNull()
    expect(legacyHashRoute('')).toBeNull()
  })

  it('rewrites legacy /#/sanger and /#/activar?t=abc to clean URLs at /', () => {
    setBase('/')
    history.replaceState(null, '', '/#/sanger')
    expect(normalizeLegacyHash()).toBe('/sanger')
    expect(location.pathname).toBe('/sanger')
    expect(location.hash).toBe('')

    history.replaceState(null, '', '/#/activar?t=abc')
    expect(normalizeLegacyHash()).toBe('/activar?t=abc')
    expect(location.pathname).toBe('/activar')
    expect(location.search).toBe('?t=abc')
    expect(location.hash).toBe('')
  })

  it('rewrites legacy /ithomiini/#/activar?t=abc to /ithomiini/activar?t=abc under /ithomiini/', () => {
    setBase('/ithomiini/')
    history.replaceState(null, '', '/ithomiini/#/activar?t=abc')
    expect(normalizeLegacyHash()).toBe('/activar?t=abc')
    expect(location.pathname).toBe('/ithomiini/activar')
    expect(location.search).toBe('?t=abc')
    expect(location.hash).toBe('')
  })
})

describe('createAppRouter HTML5 history', () => {
  it('mounts cleanly on deep routes at / and /ithomiini/ and redirects in-app #/... navigations', async () => {
    setBase('/')
    history.replaceState(null, '', '/propuestas/test-1')
    const rRoot = createAppRouter('/')
    createApp({ render: () => null }).use(rRoot)
    await rRoot.isReady()
    expect(rRoot.currentRoute.value.name).toBe('proposals')
    expect(rRoot.currentRoute.value.params.id).toBe('test-1')
    expect(location.pathname).toBe('/propuestas/test-1')
    expect(location.hash).toBe('')

    await rRoot.push('/#/activar?t=xyz')
    expect(rRoot.currentRoute.value.name).toBe('activate')
    expect(rRoot.currentRoute.value.query.t).toBe('xyz')
    expect(location.pathname).toBe('/activar')
    expect(location.search).toBe('?t=xyz')
    expect(location.hash).toBe('')

    setBase('/ithomiini/')
    history.replaceState(null, '', '/ithomiini/secuenciacion')
    const rSub = createAppRouter('/ithomiini/')
    createApp({ render: () => null }).use(rSub)
    await rSub.isReady()
    expect(rSub.currentRoute.value.name).toBe('sequencing')
    expect(location.pathname).toBe('/ithomiini/secuenciacion')
    expect(location.hash).toBe('')
  })
})
