import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { t, tn } from '../../lib/i18n'
import { useSession } from '../../stores/session'
import ClutchesView from '../ClutchesView.vue'

// The new clutch being typed is kept while the tab is open, also through a switch between Stable and Lab: apart.

vi.mock('../../components/clutches/ClutchesCards.vue', () => ({ default: { template: '<div />' } }))
vi.mock('../../components/SheetGrid.vue', () => ({ default: { template: '<div />' } }))

let unmount = () => {}
afterEach(() => {
  unmount()
  vi.unstubAllGlobals()
  sessionStorage.clear()
  document.body.innerHTML = ''
})

/** The tab opened in `channel`: its form (what the new-clutch fields hold). */
function open(channel: 'stable' | 'lab') {
  unmount()
  vi.stubGlobal('fetch', async () => new Response('{}', { status: 404 }))
  const pinia = createPinia()
  setActivePinia(pinia)
  const session = useSession()
  session.user = { id: 'u1', username: 'franz', displayName: 'Franz', role: 'admin' } as never
  session.settings = { language: 'es', sheetUrl: null, basePath: '/', channel, labSwitchAllowed: true } as never
  const app = createApp(ClutchesView)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  const host = document.createElement('div')
  document.body.append(host)
  app.use(pinia).mount(host)
  unmount = () => app.unmount()
  return (app as unknown as { _instance: { setupState: { form: { species: string; eggs: number | null } } } })._instance.setupState.form
}

it('a clutch typed in Lab is not there in Stable, nor the other way round', async () => {
  open('stable').species = 'Mechanitis polymnia'
  await nextTick()
  const lab = open('lab')
  expect(lab.species).toBe('')
  lab.species = 'Tithorea harmonia'
  lab.eggs = 12
  await nextTick()
  expect(open('stable')).toMatchObject({ species: 'Mechanitis polymnia', eggs: null })
  expect(open('lab')).toMatchObject({ species: 'Tithorea harmonia', eggs: 12 })
  expect(Object.keys(sessionStorage).filter(k => k.includes('clutches:form')).sort()).toEqual(['ithomiini:clutches:form', 'ithomiini:lab:clutches:form'])
})
