import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { createPinia, setActivePinia } from 'pinia'
import { locale, t, tn } from '../../lib/i18n'
import { usePending } from '../../stores/pending'
import { useSession } from '../../stores/session'
import SaveBar from '../SaveBar.vue'

// The bar of unsaved changes: they are saved on their own (there is no switch), and Descartar, Revisar and Guardar
// stay for what waits for a person, a failed save or someone who does not want to wait.

const api = vi.hoisted(() => vi.fn())
vi.mock('../../lib/api', async orig => ({ ...(await orig<typeof import('../../lib/api')>()), api }))
const { ApiError } = await import('../../lib/api')

let online = true
let unmount = () => {}
beforeEach(() => {
  vi.useFakeTimers()
  online = true
  vi.spyOn(navigator, 'onLine', 'get').mockImplementation(() => online)
  api.mockImplementation(async (_path: string, { body }: { body?: { creates: { clientId: string }[] } } = {}) => ({
    records: [], skipped: [], created: (body?.creates ?? []).map(c => ({ clientId: c.clientId })),
  }))
})
afterEach(() => {
  usePending().stopTimers()
  unmount()
  document.body.innerHTML = ''
  localStorage.clear()
  locale.value = 'es'
  api.mockReset()
  vi.useRealTimers()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
})

function mount() {
  const pinia = createPinia()
  setActivePinia(pinia)
  useSession().user = { id: 'u', username: 'ana', displayName: 'Ana', role: 'editor' } as never
  localStorage.setItem('ithomiini:pending:ana:auto', '0')
  usePending().restore()
  const app = createApp(SaveBar)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.config.globalProperties.$route = { path: '/tablas' } as never
  const host = document.createElement('div')
  document.body.append(host)
  app.use(pinia).mount(host)
  unmount = () => app.unmount()
  return host
}
const add = (options = {}) => usePending().addCreate('Insectary_data', 'Nueva', { Sex: 'female' }, options)
const saves = () => api.mock.calls.filter(([path]) => path === 'records/batch')
/** A button of the wide bar (the phone's is before it, hidden by CSS). */
const button = (host: HTMLElement, name: string) =>
  [...host.querySelectorAll<HTMLButtonElement>('.sm\\:flex button')].find(b => b.textContent!.trim() === name)!
const wait = (ms: number) => vi.advanceTimersByTimeAsync(ms)

describe('SaveBar', () => {
  for (const language of ['es', 'en'] as const)
    it(`has no automatic-saving switch, in the bar or in the review (${language})`, async () => {
      const host = mount()
      locale.value = language
      await vi.waitFor(() => expect(locale.value).toBe(language))
      add()
      await nextTick()
      for (const name of ['Descartar', 'Revisar', 'Guardar']) expect(button(host, t(name)), name).toBeTruthy()
      button(host, t('Revisar')).click()
      await nextTick()
      expect(host.querySelector('h2')).not.toBeNull()
      expect(host.querySelector('input[type="checkbox"]')).toBeNull()
      expect(host.textContent).not.toMatch(/Guardar automáticamente|Save automatically/)
    })

  it('saves a change on its own, but not while the review is open', async () => {
    const host = mount()
    add()
    await nextTick()
    button(host, 'Revisar').click()
    await wait(10_000)
    expect(saves()).toHaveLength(0)
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape' }))
    await wait(3000)
    expect(saves()).toHaveLength(1)
    expect(usePending().changeCount).toBe(0)
    expect(host.textContent).toContain('Guardado en Google Sheets (1 cambio)')
  })

  it('offline: says so and keeps the change; back online it is saved', async () => {
    const host = mount()
    online = false
    window.dispatchEvent(new Event('offline'))
    add()
    await wait(5000)
    expect(saves()).toHaveLength(0)
    expect(host.textContent).toContain('Sin conexión: se guardará al volver la conexión')
    online = true
    window.dispatchEvent(new Event('online'))
    await wait(0)
    expect(saves()).toHaveLength(1)
    expect(usePending().changeCount).toBe(0)
  })

  it('back online, the kept change of someone who may no longer edit is not sent', async () => {
    mount()
    add()
    useSession().user!.role = 'observer'
    window.dispatchEvent(new Event('offline'))
    window.dispatchEvent(new Event('online'))
    await wait(120_000)
    expect(api).not.toHaveBeenCalled()
    expect(usePending().changeCount).toBe(1)
    expect(usePending().autoBlocked).toBe('')
  })

  it("a walk's row waits for Guardar and the bar says so, back online too", async () => {
    vi.stubGlobal('location', { ...location, hash: '#/monitoreo' })
    const host = mount()
    add({ manual: true })
    await wait(120_000)
    window.dispatchEvent(new Event('online'))
    await wait(120_000)
    expect(saves()).toHaveLength(0)
    expect(host.textContent).toContain('1 fila del recorrido espera a que pulses Guardar')
    button(host, 'Guardar').click()
    await wait(0)
    expect(saves()).toHaveLength(1)
    expect(usePending().changeCount).toBe(0)
  })

  it('a failed save is tried again on its own; Descartar drops the change', async () => {
    const host = mount()
    api.mockRejectedValue(new ApiError(503, { code: 'WRITE_UNCERTAIN', message: 'x' }))
    add()
    await wait(3000)
    expect(saves()).toHaveLength(1)
    expect(host.textContent).toContain('No se pudo guardar; se reintentará')
    await wait(10_000)
    expect(saves()).toHaveLength(2)
    vi.stubGlobal('confirm', () => true)
    button(host, 'Descartar').click()
    await wait(120_000)
    expect(saves()).toHaveLength(2)
    expect(usePending().changeCount).toBe(0)
  })
})
