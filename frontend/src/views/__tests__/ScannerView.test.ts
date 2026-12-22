import { createPinia, setActivePinia } from 'pinia'
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { createApp, h, KeepAlive, nextTick, ref } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { ApiError, api } from '../../lib/api'
import { askClaude } from '../../lib/askClaude'
import { t, tn } from '../../lib/i18n'
import type { LiveRackSnapshot } from '../../lib/scan/live'
import { clearLookupCache } from '../../lib/scan/store'
import { useSession } from '../../stores/session'
import ScannerView from '../ScannerView.vue'

vi.mock('../../lib/api', async original => ({ ...(await original<typeof import('../../lib/api')>()), api: vi.fn() }))
vi.mock('../../lib/askClaude', () => ({ askClaude: vi.fn() }))
/** The reader in the worker: answers the next thing put in `reads`. */
const reader = vi.hoisted(() => ({ reads: [] as unknown[], resets: 0, terminated: 0, frames: 0, hold: null as Promise<void> | null }))
vi.mock('../../lib/scan/workerClient', () => ({
  ScanWorkerClient: class {
    isBusy = false
    init = async () => {}
    ping = async () => ({ ok: true, wasmReady: true })
    setMode = async () => {}
    sendFrame = async () => (reader.frames++, reader.reads.shift() ?? null)
    deepPass = async () => null
    ingestStill = async () => {
      const read = reader.reads.shift() as { snapshot: unknown } | undefined
      await reader.hold
      return read?.snapshot ?? null
    }
    confirmOrientation = async () => {}
    flipOrientation = async () => {}
    setCornerTube = async () => {}
    reset = async () => void reader.resets++
    terminate = () => void reader.terminated++
  },
}))

const T = (n: number) => `FS5084900${n}`
let answers: Record<string, (body: unknown) => unknown>
let calls: { path: string; method: string; body: Record<string, unknown> }[]
let track: { stop: ReturnType<typeof vi.fn>; [key: string]: unknown }
const cameraStream = () => Object.assign(new MediaStream(), { getTracks: () => [track], getVideoTracks: () => [track] })
let shown = ref(true)
let unmount = () => {}
const routed = createRouter({ history: createMemoryHistory(), routes: [{ path: '/:any(.*)*', component: { render: () => null } }] })

beforeEach(() => {
  setActivePinia(createPinia())
  useSession().user = { id: 'u1', username: 'ana', displayName: 'Ana P.', role: 'editor', active: true }
  calls = []
  reader.reads = []
  reader.hold = null
  shown = ref(true)
  answers = {
    'scans': () => ({ scans: [] }),
    'scans/tubes': () => ({ tubes: {} }),
    'scans/lookup': body => ({
      results: Object.fromEntries((body as { ids: string[] }).ids.map(id => [id, id === T(9) ? { tube_id: id, found: false, rows: [], locations: [] } : { tube_id: id, found: true, rows: [{ sheet: 'Insectary_data', row: 2, cam_id: 'CAM000002', insectary_id: 'A0A', species: 'Oleria onega', sex: 'female', tissue: 'WHOLE_ORGANISM', medium: 'Flash frozen' }], locations: [] }])),
    }),
  }
  vi.mocked(api).mockImplementation((async (path: string, options: { method?: string; body?: Record<string, unknown> } = {}) => {
    const method = options.method ?? 'GET'
    calls.push({ path, method, body: options.body ?? {} })
    if (method === 'PUT') return { scan: { id: path.slice(6), rev: 1, name: '', doc: options.body!.doc, owner_id: 'u1', owner_name: 'Ana P.', created_at: '', updated_at: '' } }
    if (!answers[path]) throw new Error(`no answer for ${path}`)
    return answers[path]!(options.body)
  }) as typeof api)
  track = { stop: vi.fn(), addEventListener: vi.fn(), getSettings: () => ({ deviceId: 'c1' }), getCapabilities: () => ({ torch: true }), applyConstraints: vi.fn(async () => {}) }
  vi.stubGlobal('isSecureContext', true)
  Object.defineProperty(navigator, 'mediaDevices', {
    configurable: true,
    value: { getUserMedia: vi.fn(async () => cameraStream()), enumerateDevices: async () => [] },
  })
  Object.defineProperty(navigator, 'clipboard', { configurable: true, value: { writeText: vi.fn(async () => {}) } })
  vi.stubGlobal('createImageBitmap', async () => ({ width: 10, height: 10, close() {} }))
  vi.stubGlobal('OffscreenCanvas', class {})
})
afterEach(() => {
  unmount()
  vi.useRealTimers()
  Reflect.deleteProperty(HTMLVideoElement.prototype, 'videoWidth')
  clearLookupCache()
  document.body.innerHTML = ''
  vi.unstubAllGlobals()
  vi.clearAllMocks()
})

let host: HTMLElement
const $ = <T extends HTMLElement = HTMLElement>(selector: string) => host.querySelector<T>(selector)
async function press(selector: string) {
  const el = $(selector)
  expect(el, selector).toBeTruthy()
  el!.click()
  await nextTick()
  await nextTick()
}
async function mount(start?: 'rack' | 'list') {
  host = document.createElement('div')
  document.body.append(host)
  const app = createApp({ render: () => h(KeepAlive, null, { default: () => (shown.value ? h(ScannerView) : null) }) })
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.use(routed)
  app.mount(host)
  unmount = () => app.unmount()
  await vi.waitFor(() => expect($('[data-start="rack"]')).toBeTruthy())
  if (start) await press(`[data-start="${start}"]`)
}
async function type(id: string) {
  const input = $<HTMLInputElement>('[data-typed]')!
  input.value = id
  input.dispatchEvent(new Event('input'))
  await nextTick()
  input.closest('form')!.dispatchEvent(new Event('submit', { cancelable: true }))
  await nextTick()
  await nextTick()
}
const well = (key: string) => $(`[data-well="${key}"]`)!
/** What the reader gives of a rack seen whole, its tubes by well. */
const seen = (tubes: Record<string, string>, over: Partial<LiveRackSnapshot> = {}) => ({
  snapshot: {
    placement: 'assumed', mapping: 'm1', rackId: 'FK00274230', codeCorner: [0, 0], codeBeside: 'A12', hint: 'ok', overlay: [], contradiction: null, otherRackDetected: null, solvedCount: Object.keys(tubes).length,
    cells: Object.fromEntries(Object.entries(tubes).map(([w, id]) => [w, { id, votes: 2, seen: true, corroborated: true }])),
    ...over,
  },
})
async function photos(n: number) {
  const input = $<HTMLInputElement>('[data-photos]')!
  Object.defineProperty(input, 'files', { configurable: true, value: Array.from({ length: n }, (_, k) => new File(['x'], `rack${k}.jpg`)) })
  input.dispatchEvent(new Event('change'))
  await nextTick()
}
const tabs = () => [...host.querySelectorAll('[data-sections] .tab')].map(b => [...b.querySelectorAll('span')].map(s => s.textContent).join(' '))

it('starts with the camera off, and turning it off or leaving the tab stops every track', async () => {
  await mount('rack')
  expect(navigator.mediaDevices.getUserMedia).not.toHaveBeenCalled()
  await press('[data-camera-on]')
  await vi.waitFor(() => expect($('[data-camera-off]')).toBeTruthy())
  expect(track.stop).not.toHaveBeenCalled()
  await press('[data-camera-off]')
  expect(track.stop).toHaveBeenCalledTimes(1)
  expect($('[data-preview]')).toBeNull()

  await press('[data-camera-on]')
  await vi.waitFor(() => expect($('[data-camera-off]')).toBeTruthy())
  shown.value = false
  await nextTick()
  expect(track.stop).toHaveBeenCalledTimes(2)
  shown.value = true
  await nextTick()
  expect($('[data-camera-on]')).toBeTruthy()

  // Left while it was still opening: the camera that opens is closed at once.
  let opened = (_: unknown) => {}
  vi.mocked(navigator.mediaDevices.getUserMedia).mockImplementationOnce(() => new Promise(r => (opened = r as never)))
  await press('[data-camera-on]')
  window.dispatchEvent(new Event('pagehide'))
  opened(cameraStream())
  await vi.waitFor(() => expect(track.stop).toHaveBeenCalledTimes(3))
})

it('tubes typed or read by a USB reader fill the rack in order, looked up at once; a repeated one is shown', async () => {
  await mount('rack')
  await press('[data-mode="single"]')
  expect($('[data-next]')!.textContent).toContain('A1')
  await type(T(1))
  // The reader types the whole ID after the series left in the box.
  expect($<HTMLInputElement>('[data-typed]')!.value).toBe('FS5084')
  await type(`FS5084${T(9)}`)
  expect($('[data-next]')!.textContent).toContain('C1')
  await vi.waitFor(() => expect(well('A1').className).toContain('is-solved'))
  await vi.waitFor(() => expect(well('B1').className).toContain('is-norow'))
  expect($('[data-no-row]')!.textContent).toContain('Sin fila en el libro')
  await type(T(1))
  expect($('[data-said]')!.textContent).toContain(`${T(1)} ya está en A1`)
  await vi.waitFor(() => expect(well('A1').className).toContain('is-flash'))
  expect($('[data-count="solved"] strong')!.textContent).toBe('2')
})

it('a well is moved, two are swapped only when the person says so, and Ctrl+Z takes it back', async () => {
  await mount('rack')
  await press('[data-mode="single"]')
  await type(T(1))
  await type(T(2))
  await press('[data-well="A1"]')
  expect($('[data-well-bar]')!.textContent).toContain(T(1))
  await press('[data-act="move"]')
  await press('[data-well="B1"]')
  expect(well('A1').title).toContain(T(1))
  await press('[data-swap]')
  expect(well('B1').title).toContain(T(1))
  expect(well('A1').title).toContain(T(2))
  window.dispatchEvent(new KeyboardEvent('keydown', { key: 'z', ctrlKey: true, cancelable: true }))
  await nextTick()
  expect(well('A1').title).toContain(T(1))
  await press('[data-well="B1"]')
  window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Delete', cancelable: true }))
  await nextTick()
  expect(well('B1').title).not.toContain(T(2))
})

it('a rack read without its code has no letters until a corner or the code says where A1 is', async () => {
  await mount('rack')
  const snapshot = (over: Partial<LiveRackSnapshot>) => ({
    snapshot: {
      placement: 'relative', mapping: null, rackId: null, codeCorner: null, codeBeside: null, hint: 'ok', overlay: [], contradiction: null, otherRackDetected: null, solvedCount: 2,
      cells: { '0,0': { id: T(1), votes: 2, seen: true, corroborated: true }, '1,0': { id: T(2), votes: 2, seen: true, corroborated: true } },
      ...over,
    },
  })
  const photo = async () => {
    const input = $<HTMLInputElement>('[data-photos]')!
    Object.defineProperty(input, 'files', { configurable: true, value: [new File(['x'], 'rack.jpg')] })
    input.dispatchEvent(new Event('change'))
    await vi.waitFor(() => expect(reader.reads).toHaveLength(0))
    await nextTick()
  }
  reader.reads = [snapshot({})]
  await photo()
  await vi.waitFor(() => expect($('[data-orientation="relative"]')).toBeTruthy())
  expect($('.mark')).toBeNull()
  expect($('[data-well="A1"]')).toBeNull()

  const cells = { A12: { id: T(1), votes: 2, seen: true, corroborated: true }, A11: { id: T(2), votes: 2, seen: true, corroborated: true } }
  reader.reads = [snapshot({ placement: 'assumed', mapping: 'm1', rackId: 'FK00274230', codeCorner: [0, 0], codeBeside: 'A12', cells })]
  await photo()
  await vi.waitFor(() => expect($('[data-orientation="assumed"]')!.textContent).toContain('A12 (probable)'))
  expect(well('A12').title).toContain(T(1))
  await press('[data-flip]')
  expect(well('H1').title).toContain(T(1))
  expect($('[data-orientation="assumed"]')!.textContent).toContain('H1')
  await press('[data-flip]')
  await press('[data-confirm]')
  expect($('[data-orientation="confirmed"]')).toBeTruthy()
  expect(well('A12').title).toContain(T(1))
})

it('a list keeps its order and goes to a rack', async () => {
  await mount('list')
  for (const n of [3, 1, 2]) await type(T(n))
  expect($('[data-total]')!.textContent).toContain('3')
  expect([...host.querySelectorAll('[data-item]')].map(li => /FS\d+/.exec(li.textContent!)![0])).toEqual([T(3), T(1), T(2)])
  await press('[data-to-rack]')
  await press('[data-rack-columns]')
  expect(well('A1').title).toContain(T(3))
  expect(well('C1').title).toContain(T(2))
})

it('finishing: the table without a connection, the proposal and the chat once saved, a conflict asked about', async () => {
  answers['chat/proposals/from-scan'] = () => ({ proposal_id: 'p1', link: 'https://app.test/propuestas/p1', issues: [{ section: 0, message: 'Rack 1: falta caja' }] })
  await mount('rack')
  await press('[data-mode="single"]')
  await type(T(1))
  await press('[data-finish-open]')
  await press('[data-copy]')
  expect(vi.mocked(navigator.clipboard.writeText).mock.calls[0]![0]).toMatch(/^Orden\tRack\tPocillo\tTubo.*\n1\t\tA1\tFS50849001/)
  expect(calls.some(c => c.method === 'PUT')).toBe(false)
  expect($<HTMLButtonElement>('[data-anexo1]')!.disabled).toBe(true)
  expect($('[data-waiting]')!.textContent).toContain('95 pocillos')

  await press('[data-propose]')
  await vi.waitFor(() => expect($<HTMLAnchorElement>('[data-proposal-link]')!.href).toBe('https://app.test/propuestas/p1'))
  const id = calls.find(c => c.method === 'PUT')!.path.slice(6)
  expect(id).toMatch(/^ESC-[2-9A-HJ-NP-Z]{6}$/)
  expect(calls.find(c => c.path.endsWith('from-scan'))!.body).toEqual({ scan: id, expected_rev: 1, responsable: 'Ana P.', ultracongelador: 'LBI062' })

  vi.mocked(askClaude).mockResolvedValueOnce({ chat: 'th1', prompt: '' })
  const push = vi.spyOn(routed, 'push')
  await press('[data-chat]')
  await vi.waitFor(() => expect(push).toHaveBeenCalledWith({ path: '/asistente', query: { chat: 'th1' } }))
  expect(vi.mocked(askClaude).mock.calls[0]![0]).toContain(id)
  // Nothing changed since: it is not saved again.
  expect(calls.filter(c => c.method === 'PUT')).toHaveLength(1)

  // Without T3 the request is there to be copied.
  vi.mocked(askClaude).mockResolvedValueOnce({ chat: null, prompt: 'Pide esto' })
  await vi.waitFor(() => expect($<HTMLButtonElement>('[data-chat]')!.disabled).toBe(false))
  await press('[data-chat]')
  await vi.waitFor(() => expect($<HTMLTextAreaElement>('[data-by-hand]')!.value).toBe('Pide esto'))

  const field = $<HTMLInputElement>('[data-field="caja"]')!
  field.value = '3'
  field.dispatchEvent(new Event('change'))
  await nextTick()
  const server = { id, rev: 7, name: '', doc: { sections: [] }, owner_id: 'u1', owner_name: 'Ana P.', created_at: '', updated_at: '' }
  vi.mocked(api).mockRejectedValueOnce(new ApiError(409, { code: 'CONFLICT', message: 'x', details: { server } } as never))
  await press('[data-id]')
  await vi.waitFor(() => expect(host.textContent).toContain('cambió en otro dispositivo'))
  const mine = [...host.querySelectorAll('button')].find(b => b.textContent === 'El de aquí')!
  mine.click()
  await vi.waitFor(() => expect(calls.filter(c => c.method === 'PUT').at(-1)!.body).toMatchObject({ rev: 7 }))
  await vi.waitFor(() => expect(vi.mocked(navigator.clipboard.writeText).mock.lastCall![0]).toBe(`Escaneo ${id} (1 tubo)`))
})

it('a scan left and opened again is as it was, with its steps to take back', async () => {
  await mount('list')
  await type(T(1))
  await press('[aria-label="Todos los escaneos"]')
  await vi.waitFor(() => expect($('[data-scan]')).toBeTruthy())
  await press('[data-scan] button')
  await vi.waitFor(() => expect($('[data-item="0"]')!.textContent).toContain(T(1)))
  expect($<HTMLButtonElement>('[data-undo]')!.disabled).toBe(false)
  await press('[data-undo]')
  expect($('[data-item]')).toBeNull()
})

it('photos still being read go nowhere once their rack is removed, also when another takes its place', async () => {
  await mount('rack')
  await press('[data-add-rack]')
  await press('[data-sections] .tab')
  let release = () => {}
  reader.hold = new Promise<void>(r => (release = r))
  reader.reads = [seen({ A1: T(1) }), seen({ A1: T(1), B1: T(2) })]
  await photos(2)
  await vi.waitFor(() => expect(reader.reads).toHaveLength(1))
  expect($<HTMLButtonElement>('[data-finish-open]')!.disabled).toBe(true)
  const resets = reader.resets
  await press('[data-remove-section]')
  expect(reader.resets).toBe(resets + 1)
  release()
  await vi.waitFor(() => expect($<HTMLButtonElement>('[data-finish-open]')!.disabled).toBe(false))
  // The second photo is not read, and nobody is told that it had nothing.
  expect(reader.reads).toHaveLength(1)
  expect(tabs()[0]).toBe('Rack 1 0')
  expect($('[data-said]')).toBeNull()
})

it('«+ Rack» makes the camera wait, and the rack before, still in view, is not read into the new one', async () => {
  await mount('rack')
  await press('[data-camera-on]')
  await vi.waitFor(() => expect($('[data-camera-off]')).toBeTruthy())
  // While it reads, a phone keeps only the bar with the rack's name above the picture and the wells.
  await vi.waitFor(() => expect($('[data-rack-name]')!.textContent).toBe('Rack 1'))
  expect($('[data-sections]')!.className).toContain('max-sm:hidden')
  // `.mode` sets its own display outside Tailwind's layers: only the important form hides it.
  expect($('.mode')!.className).toContain('max-sm:hidden!')
  reader.reads = [seen({ A1: T(1), B1: T(2) })]
  await photos(1)
  await vi.waitFor(() => expect(tabs()[0]).toBe('FK00274230 2'))
  await press('[data-add-rack]')
  expect($('[data-hint]')!.textContent).toBe('En pausa')
  expect($('[data-sections]')!.className).not.toContain('max-sm:hidden')
  expect(track.stop).not.toHaveBeenCalled()
  reader.reads = [seen({ A1: T(1), B1: T(2), C1: T(3) })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-owned-by]')!.textContent).toContain('Este rack ya está en otra sección'))
  expect(tabs().slice(0, 2)).toEqual(['FK00274230 2', 'Rack 2 0'])
  await press('[data-owned-by] button')
  expect($('[data-sections] .is-on')!.textContent).toContain('FK00274230')
  expect($('[data-owned-by]')).toBeNull()
})

it('paused, the camera still goes off after 90 s, and another camera chosen then does not start to read', async () => {
  // A picture to read (happy-dom's video has no size).
  Object.defineProperty(HTMLVideoElement.prototype, 'videoWidth', { configurable: true, value: 640 })
  navigator.mediaDevices.enumerateDevices = async () => ['c1', 'c2'].map(deviceId => ({ kind: 'videoinput', deviceId, label: deviceId })) as MediaDeviceInfo[]
  await mount('rack')
  vi.useFakeTimers()
  const button = (text: string) => [...host.querySelectorAll<HTMLButtonElement>('button')].find(b => b.textContent!.trim() === text)!
  await press('[data-camera-on]')
  await vi.advanceTimersByTimeAsync(1000)
  expect(reader.frames).toBeGreaterThan(0)
  button('Pausar').click()
  await vi.advanceTimersByTimeAsync(500)
  const read = reader.frames
  await press('[aria-label="Cambiar de cámara"]')
  await vi.advanceTimersByTimeAsync(5000)
  expect(track.stop).toHaveBeenCalledTimes(1)
  expect($('[data-hint]')!.textContent).toBe('En pausa')
  expect(reader.frames).toBe(read)
  await vi.advanceTimersByTimeAsync(80_000)
  expect($('[data-preview]')).toBeTruthy()
  await vi.advanceTimersByTimeAsync(6000)
  expect(track.stop).toHaveBeenCalledTimes(2)
  expect($('[data-preview]')).toBeNull()
  // And once it is on again and goes on, it reads.
  await press('[data-camera-on]')
  await vi.advanceTimersByTimeAsync(1000)
  expect(reader.frames).toBeGreaterThan(read)
})

it('the card of the last tube follows it to its well, and goes when it is taken back', async () => {
  answers['scans/lookup'] = body => ({
    results: Object.fromEntries((body as { ids: string[] }).ids.map(id => [id, { tube_id: id, found: true, rows: [{ sheet: 'x', row: 2, cam_id: 'CAM1', insectary_id: null, species: 'Oleria onega', sex: null, tissue: null, medium: null }], locations: [{ rack: 'FK00274230', well: 'B1' }] }])),
  })
  await mount('rack')
  await press('[data-mode="single"]')
  await type('FK00274230')
  await type(T(1))
  await type(T(2))
  await vi.waitFor(() => expect($('[data-settled]')).toBeTruthy())
  await press('[data-well="B1"]')
  await press('[data-act="move"]')
  await press('[data-well="D1"]')
  await press('[data-well="D1"]')
  expect($('[data-specimen]')).toBeTruthy()
  expect($('[data-settled]')).toBeNull()
  await press('[data-undo]')
  expect($('[data-settled]')).toBeTruthy()
  await press('[data-undo]')
  expect(well('B1').title).not.toContain(T(2))
  expect($('[data-specimen]')).toBeNull()
})

it('a tube the sheet has in two places is never said to be in its place, also without a connection', async () => {
  answers['scans/tubes'] = () => ({ tubes: { [T(1)]: { cam: 'CAM1', ins: null, sp: 'Oleria onega', sex: null, tissue: null, medium: null, rack: 'FK00274230', well: 'A1', loc_conflict: true } } })
  answers['scans/lookup'] = () => { throw new Error('offline') }
  await mount('rack')
  await press('[data-mode="single"]')
  await type('FK00274230')
  await type(T(1))
  await vi.waitFor(() => expect($('[data-place]')!.textContent).toContain('La hoja lo tiene en varios sitios: FK00274230 A1 …'))
  expect($('[data-settled]')).toBeNull()
  expect($('[data-several-places]')).toBeTruthy()
})

it('an untouched rack filled tube by tube starts with an empty A1; a well in conflict is not counted as solved', async () => {
  await mount('rack')
  await press('[data-mode="single"]')
  await press('[data-well="A1"]')
  await press('[data-act="empty"]')
  expect($('[data-next]')!.textContent).toContain('B1')
  await press('[data-well="A1"]')
  await type(T(1))
  expect(well('B1').title).toContain(T(1))
  const read = seen({ B1: T(1), C1: T(2), D1: T(3) })
  Object.assign(read.snapshot.cells.C1!, { rivals: [T(4)] })
  await press('[data-mode="rack"]')
  reader.reads = [read]
  await photos(1)
  // One tube by hand does not say which way the rack is seen: to confirm.
  await vi.waitFor(() => expect($('[data-orientation="assumed"]')).toBeTruthy())
  expect($('[data-count="solved"] strong')!.textContent).toBe('2')
  expect($('[data-count="conflict"] strong')!.textContent).toBe('1')
  await press('[data-count="solved"]')
  expect(well('C1').className).toContain('is-dim')
})

it('finishing stops the camera’s reads; a revision nobody saw here is asked about, not proposed', async () => {
  const server = { id: 'x', rev: 7, name: '', doc: { sections: [{ kind: 'list', items: [{ id: T(5) }] }] }, owner_id: 'u1', owner_name: 'Ana P.', created_at: '', updated_at: '' }
  answers['chat/proposals/from-scan'] = body => {
    if ((body as { expected_rev: number }).expected_rev !== 7) throw new ApiError(409, { code: 'CONFLICT', message: 'x', details: { server } } as never)
    return { proposal_id: 'p1', link: 'https://app.test/propuestas/p1', issues: [] }
  }
  await mount('rack')
  await press('[data-mode="single"]')
  await type(T(1))
  await press('[data-camera-on]')
  await vi.waitFor(() => expect($('[data-camera-off]')).toBeTruthy())
  await press('[data-finish-open]')
  expect($('[data-hint]')!.textContent).toBe('En pausa')
  await press('[data-propose]')
  await vi.waitFor(() => expect($('[data-finish]')!.textContent).toContain('cambió en otro dispositivo'))
  expect($('[data-proposal-link]')).toBeNull()
  const theirs = [...host.querySelectorAll('button')].find(b => b.textContent === 'El del otro dispositivo')!
  theirs.click()
  await nextTick()
  expect($('[data-item="0"]')!.textContent).toContain(T(5))
})

it('pasting an image via Ctrl+V or the Paste button decodes it locally; pasting plain text does not', async () => {
  await mount('rack')
  reader.reads = [seen({ A1: T(1), B1: T(2) })]
  const img = new File([new Uint8Array([1, 2, 3])], 'clip.png', { type: 'image/png' })
  const pasteEv = Object.assign(new Event('paste', { cancelable: true }), {
    clipboardData: { items: [{ kind: 'file', type: 'image/png', getAsFile: () => img }], files: [img] },
  })
  window.dispatchEvent(pasteEv)
  expect(pasteEv.defaultPrevented).toBe(true)
  await vi.waitFor(() => expect(well('A1').title).toContain(T(1)))

  // Plain text paste is ignored (does not preventDefault).
  const textEv = Object.assign(new Event('paste', { cancelable: true }), {
    clipboardData: { items: [{ kind: 'string', type: 'text/plain', getAsFile: () => null }], files: [] },
  })
  window.dispatchEvent(textEv)
  expect(textEv.defaultPrevented).toBe(false)

  // Clicking the Paste button reads from navigator.clipboard.read when available.
  reader.reads = [seen({ A1: T(1), B1: T(2), C1: T(3) })]
  Object.defineProperty(navigator, 'clipboard', {
    configurable: true,
    value: {
      writeText: vi.fn(async () => {}),
      read: vi.fn(async () => [{ types: ['image/png'], getType: async () => new Blob([new Uint8Array([4, 5])], { type: 'image/png' }) }]),
    },
  })
  await press('[data-paste-image]')
  await vi.waitFor(() => expect(well('C1').title).toContain(T(3)))
})
