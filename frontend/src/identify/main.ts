/**
 * The Identificar tab's page (identificar/index.html; server/offline-id.mjs sends it cross-origin isolated so its
 * models can use threads). The same header as the app, with the same tabs: any tab but this one opens in the app
 * (../<tab>), so this router only knows its own route.
 */
import { createApp } from 'vue'
import { createPinia } from 'pinia'
import { createRouter, createWebHistory } from 'vue-router'
import IdentifyApp from './IdentifyApp.vue'
import IdentifyView from '../views/IdentifyView.vue'
import { tabs } from '../tabs'
import { appRoot, legacyHashRoute } from '../lib/appRoot'
import '../style.css'
import '../lib/theme'
import { t, tn } from '../lib/i18n'

// Rewrite legacy `/identificar/#/identificar?vista=descargas` (or another `#/<tab>`) to clean URLs.
const legacy = legacyHashRoute()
if (legacy) {
  if (/^\/identificar(?:\?|$)/.test(legacy)) {
    const q = legacy.indexOf('?')
    history.replaceState(history.state, '', `${location.pathname}${q >= 0 ? legacy.slice(q) : location.search}`)
  } else {
    location.replace(new URL(legacy.replace(/^\/+/, ''), appRoot()).href)
  }
}

const pageBase = new URL('./', location.href.split('#')[0]).pathname
const routes = [
  { path: '/', name: 'identify', component: IdentifyView, meta: { tab: '/identificar' } },
  { path: '/identificar', redirect: '/' },
  // The app's other pages: real routes so the header's links resolve, left at once for the app.
  ...tabs.filter(tab => tab.path !== '/identificar').map(tab => ({ path: tab.path, component: IdentifyView })),
  { path: '/:pathMatch(.*)*', component: IdentifyView },
]
const router = createRouter({ history: createWebHistory(pageBase), routes })
router.beforeEach(to => {
  if (to.path === '/' || to.path === '/identificar') return true
  location.assign(new URL(to.fullPath.replace(/^\/+/, ''), appRoot()).href)
  return false
})

const app = createApp(IdentifyApp)
app.config.globalProperties.$t = t
app.config.globalProperties.$tn = tn
app.use(createPinia()).use(router).mount('#app')

if (import.meta.env.PROD && 'serviceWorker' in navigator) navigator.serviceWorker.register(new URL('sw.js', appRoot()).href).catch(() => {})
