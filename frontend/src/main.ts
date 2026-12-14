import { createApp } from 'vue'
import { createPinia } from 'pinia'
import App from './App.vue'
import { router } from './router'
import './style.css'
// Light or dark on the page (public/theme-boot.js set it before the first paint).
import './lib/theme'
import { updateAvailable, watchForUpdates } from './lib/updates'
import { t, tn } from './lib/i18n'
import { notify } from './lib/notice'
import { api, askEarly } from './lib/api'
import { appPath, appRoot } from './lib/appRoot'
import { explainDisabledTaps } from './lib/disabledReason'

// Opening on Inicio: its summary is asked now, with the session, instead of after it (HomeView takes it).
if (/^\/?(inicio)?\/?$/.test(appPath())) askEarly('summary')

const app = createApp(App)
// $t / $tn in every template: the interface in English or Spanish (lib/i18n.ts).
app.config.globalProperties.$t = t
app.config.globalProperties.$tn = tn
app.use(createPinia()).use(router).mount('#app')

function unavailable() {
  if (!navigator.onLine) notify(t('Sin conexión. Conéctate para abrir esta sección.'), 'error')
  else updateAvailable.value = true
}
// A tab whose script belongs to a build replaced since the page opened: ask to reload (lib/updates.ts).
window.addEventListener('vite:preloadError', event => {
  event.preventDefault()
  unavailable()
})
router.onError(error => {
  if (/dynamically imported module|Importing a module script failed|error loading dynamically/i.test(String(error?.message)))
    unavailable()
})
watchForUpdates()
// A tap on a switched-off button says why (its title), as hovering does with a mouse.
explainDisabledTaps()

if (import.meta.env.PROD && 'serviceWorker' in navigator) {
  // The first page asks for the session before a new worker controls it.
  if (!navigator.serviceWorker.controller) navigator.serviceWorker.addEventListener('controllerchange', async () => {
    try {
      if ((await api<{ user: unknown }>('auth/session')).user) await api('bootstrap')
    } catch { /* offline during installation */ }
  }, { once: true })
  navigator.serviceWorker.register(new URL('sw.js', appRoot()).href).catch(() => {})
}
