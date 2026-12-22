import { createPinia, setActivePinia } from 'pinia'
import { afterEach, beforeEach, expect, it, vi } from 'vitest'
import { createApp, h, KeepAlive, nextTick, ref } from 'vue'
import { createMemoryHistory, createRouter } from 'vue-router'
import { ApiError, api } from '../../lib/api'
import { askClaude } from '../../lib/askClaude'
import { t, tn } from '../../lib/i18n'
import type { FrameBox, LiveRackSnapshot } from '../../lib/scan/live'
import { clearLookupCache, clearScanMemory } from '../../lib/scan/store'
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
afterEach(async () => {
  unmount()
  vi.useRealTimers()
  await new Promise(r => setTimeout(r, 0))
  Reflect.deleteProperty(HTMLVideoElement.prototype, 'videoWidth')
  clearLookupCache()
  clearScanMemory()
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
    placement: 'confirmed', mapping: 'm1', rackId: 'FK00274230', codeCorner: [0, 0], codeBeside: 'A12', hint: 'ok', overlay: [], frameWidth: 1280, frameHeight: 720, frameBoxes: [], contradiction: null, otherRackDetected: null, solvedCount: Object.keys(tubes).length,
    cells: Object.fromEntries(Object.entries(tubes).map(([w, id]) => [w, { id, votes: 2, seen: true, corroborated: true }])),
    ...over,
  },
})
/** A box of 40 px on a photo of 1280 × 720, by its centre. */
const boxAt = (x: number, y: number, status: FrameBox['status'], id?: string): FrameBox => ({ x: x - 20, y: y - 20, w: 40, h: 40, status, ...(id ? { id } : {}) })
const viewer = <T extends Element = HTMLElement>(selector: string) => document.querySelector<T>(`[data-scan-viewer] ${selector}`)
/** A finger on a place of a photo of 1280 × 720, on what is drawn there (1024 × 768 of screen: 0.8 px each, 96 px down). */
async function tapAt(x: number, y: number, on = '[data-viewer-frame]') {
  const at = { pointerId: 1, clientX: x * 0.8, clientY: y * 0.8 + 96, bubbles: true }
  for (const kind of ['pointerdown', 'pointerup', 'click']) viewer(on)!.dispatchEvent(new PointerEvent(kind, at))
  await nextTick()
}
const key = (name: string) => (window.dispatchEvent(new KeyboardEvent('keydown', { key: name, cancelable: true })), nextTick())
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
  reader.reads = [snapshot({ placement: 'assumed', mapping: 'm1', rackId: 'SA00274230', codeCorner: [0, 0], codeBeside: 'A12', cells })]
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

it('a FluidX rack is confirmed by its code: nothing to press, and it can still be turned', async () => {
  await mount('rack')
  for (const [beside, turned, codeCorner] of [['A12', 'H1', [0, 0]], ['H12', 'A1', [0, 7]]] as const) {
    if (beside === 'H12') await press('[data-add-rack]')
    const n = beside === 'A12' ? 1 : 11
    reader.reads = [seen({ A1: T(n), B1: T(n + 1) }, { rackId: beside === 'A12' ? 'FK00274230' : 'FE00274230', codeCorner: [...codeCorner], codeBeside: beside })]
    await photos(1)
    await vi.waitFor(() => expect($('[data-orientation="confirmed"]')?.textContent).toContain(`Código junto a ${beside}`))
    expect($('[data-confirm]')).toBeNull()
    await press('[data-flip]')
    expect($('[data-orientation="confirmed"]')!.textContent).toContain(`Código junto a ${turned}`)
    expect(well('H12').title).toContain(T(n))
    await press('[data-flip]')
    expect(well('A1').title).toContain(T(n))
  }
  await press('[data-finish-open]')
  expect(document.body.textContent).not.toContain('falta confirmar la orientación')
})

it('a FluidX rack whose tubes run the other way is asked about, with why', async () => {
  await mount('rack')
  // Two columns in sequence from H12 back: A1 is the last.
  const wells = [1, 2].flatMap(c => [...'ABCDEFGH'].map((r, k) => [`${r}${c}`, T(90 - (c - 1) * 8 - k)] as const))
  reader.reads = [seen(Object.fromEntries(wells), { placement: 'assumed' })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-orientation="assumed"]')).toBeTruthy())
  expect($('[data-confirm]')).toBeTruthy()
  expect($('[data-doubt]')).toBeTruthy()
  await press('[data-flip]')
  expect($('[data-doubt]')).toBeNull()
  await press('[data-confirm]')
  expect($('[data-orientation="confirmed"]')!.textContent).toContain('H1')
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
  // The tube by hand and the FluidX code say the same way: nothing to confirm.
  await vi.waitFor(() => expect($('[data-orientation="confirmed"]')!.textContent).toContain('A12'))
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

it('the photos a rack was read from open large, with a box on each code and A1 where the rack has it now', async () => {
  const revoked = vi.spyOn(URL, 'revokeObjectURL')
  await mount('rack')
  expect($('[data-photo-strip]')).toBeNull()
  const boxes = [boxAt(100, 100, 'solved', T(1)), boxAt(900, 100, 'solved', T(9)), boxAt(1000, 600, 'solved', T(3)), boxAt(500, 300, 'unread'), boxAt(1100, 100, 'rack', 'FK00274230')]
  const tubes = { A1: T(1), A11: T(9), H12: T(3) }
  reader.reads = [seen(tubes, { framesAligned: 1, frameBoxes: boxes }), seen(tubes, { framesAligned: 2, frameBoxes: boxes.slice(0, 1), codeCorner: [0, 0] })]
  await photos(2)
  await vi.waitFor(() => expect(host.querySelectorAll('[data-photo]')).toHaveLength(2))
  expect($('[data-photo-strip]')!.textContent).toContain('Fotos usadas (2)')
  const cards = [...host.querySelectorAll<HTMLElement>('[data-photo]')]
  expect(cards.map(c => c.querySelector('[data-photo-tubes]')!.textContent)).toEqual(['3', '1'])
  expect(cards.map(c => !!c.querySelector('[data-photo-code]'))).toEqual([true, false])
  expect($('[data-said]')!.textContent).toBe('2 fotos combinadas · 3 resueltos')

  cards[0]!.click()
  await nextTick()
  expect(viewer('[data-viewer-count]')!.textContent).toBe('Foto 1 de 2')
  expect(viewer('[data-boxes]')!.getAttribute('viewBox')).toBe('0 0 1280 720')
  // The photo and its boxes are in the one layer that is zoomed and moved.
  expect(viewer('[data-viewer-layer] > img')).toBeTruthy()
  expect(viewer('[data-viewer-layer] > [data-boxes]')).toBeTruthy()
  const label = (kind: string) => [...document.querySelectorAll(`[data-scan-viewer] [data-box="${kind}"]`)].map(g => g.textContent!.trim())
  expect(label('solved')).toEqual(['A11', 'H12'])
  expect(label('unread')).toEqual([''])
  expect(label('a1')).toEqual(['A1'])
  expect(viewer('[data-box="a1"]')!.dataset.id).toBe(T(1))
  expect(label('rack')).toEqual(['FK00274230 · → A12'])
  expect(viewer('[data-legend]')!.textContent).toBe('TubosSin leerCódigo del rackA1')

  // A tap on a tube says which it is, one beside every box closes that.
  await tapAt(110, 95)
  await vi.waitFor(() => expect(viewer('[data-photo-info]')!.textContent).toMatch(new RegExp(`A1.*${T(1)}.*Oleria onega.*CAM000002 · Insectario A0A`)))
  await tapAt(900, 100)
  expect(viewer('[data-photo-info]')!.textContent).toContain('Sin fila en el libro')
  await tapAt(500, 300)
  expect(viewer('[data-photo-info]')!.textContent).toContain('Visto, sin leer')
  await tapAt(300, 500)
  expect(viewer('[data-photo-info]')).toBeNull()

  viewer('[data-toggle-boxes]')!.click()
  await nextTick()
  expect(viewer('[data-boxes]')).toBeNull()
  expect(viewer('[data-toggle-boxes]')!.getAttribute('aria-pressed')).toBe('false')
  viewer('[data-toggle-boxes]')!.click()
  await key('+')
  expect(viewer('[data-viewer-layer]')!.dataset.scale).toBe('1.50')
  await key('ArrowRight')
  expect(viewer('[data-viewer-count]')!.textContent).toBe('Foto 2 de 2')
  expect(viewer('[data-viewer-layer]')!.dataset.scale).toBe('1.00')
  // Esc and Delete are the viewer's while it is open: the wells behind stay as they are.
  await key('Delete')
  await key('Escape')
  expect(document.querySelector('[data-scan-viewer]')).toBeNull()
  expect(document.querySelector('[inert]')).toBeNull()

  // The rack turned: A1 is the tube at the other corner of the same photo.
  await press('[data-flip]')
  cards[0]!.click()
  await nextTick()
  expect(viewer('[data-box="a1"]')!.dataset.id).toBe(T(3))
  expect(label('solved')).toEqual(['H12', 'H2'])
  expect(label('rack')).toEqual(['FK00274230 · → H1'])
  await key('Escape')

  await press('[data-add-list]')
  expect($('[data-photo-strip]')).toBeNull()
  expect(revoked).not.toHaveBeenCalled()
  await press('[data-sections] .tab')
  await press('[data-remove-section]')
  expect(revoked).toHaveBeenCalledTimes(2)
})

it('photos: which one is being read, and a blank one is counted as not read even after a good one', async () => {
  await mount('rack')
  let release = () => {}
  reader.hold = new Promise<void>(r => (release = r))
  const good = { framesAligned: 1 }
  reader.reads = [seen({ A1: T(1), B1: T(2) }, good), seen({ A1: T(1), B1: T(2) }, good), seen({ A1: T(1), B1: T(2), C1: T(3) }, { framesAligned: 2 })]
  await photos(3)
  await vi.waitFor(() => expect($('[data-photo-progress]')!.textContent).toContain('Leyendo foto 1 de 3…'))
  release()
  await vi.waitFor(() => expect($('[data-said]')!.textContent).toBe('2 de 3 fotos leídas · 3 resueltos'))
  expect($('[data-photo-progress]')).toBeNull()
  // The blank one is there too, to see why.
  await vi.waitFor(() => expect(host.querySelectorAll('[data-photo]')).toHaveLength(3))
})

it('a tube photographed on its own is kept with its box, also in a list', async () => {
  await mount('list')
  // A 45°-tilted thin barcode quad centered at (600, 340): bounding box spans (510..690, 250..430), while the empty
  // top-right corner (680, 260) lies inside the bounding rect but well outside the tilted polygon.
  const quad = [[510, 265], [675, 430], [690, 415], [525, 250]] as const
  const box = { x: 510, y: 250, w: 180, h: 180, quad, status: 'solved' as const, id: T(1), frameWidth: 1280, frameHeight: 720 }
  reader.reads = [{ result: { status: 'accepted', tubeId: T(1), candidateId: T(1), rackCode: null, source: 'side', isMirrored: false, hint: 'ok', box } }]
  await photos(1)
  await vi.waitFor(() => expect($('[data-photo]')).toBeTruthy())
  await press('[data-photo]')
  expect(viewer('[data-box="solved"]')!.textContent).toBe('1')
  expect(viewer('[data-box="solved"] polygon')!.getAttribute('points')).toBe('510.0,265.0 675.0,430.0 690.0,415.0 525.0,250.0')
  expect(viewer('[data-box="solved"] rect')).toBeNull()
  expect(viewer('[data-legend]')!.textContent).toBe('TubosSin leer')
  await tapAt(680, 260)
  expect(viewer('[data-photo-info]')).toBeNull()
  await tapAt(600, 340)
  expect(viewer('[data-photo-info]')!.textContent).toContain(T(1))
  await key('Escape')
})

it('the live camera keeps the pictures that gave something, and the one opened makes it wait', async () => {
  Object.defineProperty(HTMLVideoElement.prototype, 'videoWidth', { configurable: true, value: 640 })
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({ drawImage() {}, setTransform() {}, clearRect() {} } as never)
  vi.spyOn(HTMLCanvasElement.prototype, 'toBlob').mockImplementation(done => done(new Blob(['x'])))
  await mount('rack')
  const frame = (tubes: Record<string, string>, frameBoxes: FrameBox[]) => ({ type: 'rack', ...seen(tubes, { frameBoxes }) })
  const [one, code] = [boxAt(100, 100, 'solved', T(1)), boxAt(1100, 100, 'rack', 'FK00274230')]
  reader.reads = [frame({ A1: T(1) }, [one]), frame({ A1: T(1) }, [one]), frame({ A1: T(1) }, [one, code]), frame({ A1: T(1) }, [one, code])]
  await press('[data-camera-on]')
  await vi.waitFor(() => expect(reader.reads).toHaveLength(0), { timeout: 10_000 })
  await vi.waitFor(() => expect(host.querySelectorAll('[data-photo]')).toHaveLength(2))
  expect([...host.querySelectorAll('[data-photo]')].map(c => !!c.querySelector('[data-photo-code]'))).toEqual([false, true])
  // On a phone the wells need that room while it reads.
  expect($('[data-photo-strip]')!.className).toContain('max-sm:hidden')
  await press('[data-photo]')
  expect($('[data-hint]')!.textContent).toBe('En pausa')
  await key('Escape')
  await vi.waitFor(() => expect($('[data-hint]')).toBeNull())
  vi.restoreAllMocks()
})

it('a tube or the rack’s code pressed on the photo is outlined, and says what it is', async () => {
  await mount('rack')
  const boxes = [boxAt(100, 100, 'solved', T(1)), { ...boxAt(300, 100, 'solved', T(2)), cached: true as const }, boxAt(1100, 100, 'rack', 'FK00274230')]
  reader.reads = [seen({ A1: T(1), A3: T(2) }, { framesAligned: 1, frameBoxes: boxes })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-photo]')).toBeTruthy())
  // The tube known from before is on the photo, but not counted as read in it.
  expect($('[data-photo-tubes]')!.textContent).toBe('1')
  await press('[data-photo]')
  const picked = () => [...document.querySelectorAll<HTMLElement>('[data-scan-viewer] .is-picked')].map(g => g.dataset.id)
  await tapAt(1100, 100, '[data-box="rack"] rect')
  expect(picked()).toEqual(['FK00274230'])
  expect(viewer('[data-photo-info]')!.textContent).toMatch(/Rack.*FK00274230.*Código junto a A12/)
  await tapAt(100, 100, '[data-box="a1"] rect')
  expect(picked()).toEqual([T(1)])
  expect(viewer('[data-photo-info]')!.textContent).toMatch(new RegExp(`A1.*${T(1)}`))
  expect(viewer('[data-photo-info]')!.textContent).not.toContain('foto anterior')
  await tapAt(300, 100, '[data-box="solved"] rect')
  expect(picked()).toEqual([T(2)])
  expect(viewer('[data-box="solved"]')!.getAttribute('class')).toContain('is-cached')
  expect(viewer('[data-photo-info]')!.textContent).toContain('Confirmado en una foto anterior')
  expect(viewer('[data-legend]')!.textContent).toContain('Leídos antes')
  // Only a finger on the frame picks: a click by itself, as after a drag, does not.
  viewer('[data-box="a1"] rect')!.dispatchEvent(new MouseEvent('click', { bubbles: true }))
  await nextTick()
  expect(picked()).toEqual([T(2)])
  await key('Escape')
})

it('a tube read in a photo that could not be placed is looked up when it is pressed', async () => {
  await mount('rack')
  reader.reads = [seen({}, { framesAligned: 0, rackId: null, frameBoxes: [boxAt(100, 100, 'solved', T(1))] })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-photo]')).toBeTruthy())
  expect(calls.some(c => c.path === 'scans/lookup')).toBe(false)
  await press('[data-photo]')
  await tapAt(100, 100)
  expect(viewer('[data-photo-info]')!.textContent).toContain('Buscando en el libro…')
  await vi.waitFor(() => expect(viewer('[data-photo-info]')!.textContent).toContain('CAM000002'))
  expect(calls.filter(c => c.path === 'scans/lookup').map(c => c.body)).toEqual([{ ids: [T(1)] }])
  await key('Escape')
})

it('photos of another rack are not counted as read nor kept with this one', async () => {
  await mount('rack')
  await press('[data-mode="single"]')
  await type('FK00000001')
  await press('[data-mode="rack"]')
  const other = (n: number) => seen({ A1: T(1), B1: T(2) }, { framesAligned: n, frameBoxes: [boxAt(100, 100, 'solved', T(1))] })
  reader.reads = [other(1), other(2)]
  await photos(2)
  await vi.waitFor(() => expect($('[data-other-rack]')!.textContent).toContain('Se ve otro rack: FK00274230'))
  await vi.waitFor(() => expect($<HTMLButtonElement>('[data-finish-open]')!.disabled).toBe(false))
  expect($('[data-said]')?.textContent ?? '').not.toContain('combinadas')
  expect($('[data-photo-strip]')).toBeNull()

  // Partially filled rack (1 typed tube): a wrong photo anchors a fresh reader to the wrong rack, so refusing it
  // must reset the reader without aborting the batch — whereas a foreign frame against an already-valid anchor keeps it.
  await press('[data-mode="single"]')
  await type(T(4))
  await press('[data-mode="rack"]')
  let anchored: string | null = null
  const resetsStart = reader.resets
  const wrongThenRight = (want: 'FK00274230' | 'FK00000001') => {
    if (reader.resets > resetsStart) anchored = null
    if (!anchored) anchored = want
    if (anchored !== want) return seen({ A1: T(1) }, { framesAligned: 1, rackId: anchored, otherRackDetected: want })
    return seen(want === 'FK00000001' ? { A1: T(4), B1: T(5) } : { A1: T(1), B1: T(2) }, { framesAligned: 1, rackId: want })
  }
  // Feed stateful snapshots: photo 1 anchors worker to FK00274230 -> reset runs -> photo 2 reads FK00000001 cleanly.
  reader.reads = [
    { get snapshot() { return wrongThenRight('FK00274230').snapshot } },
    { get snapshot() { return wrongThenRight('FK00000001').snapshot } },
  ]
  await photos(2)
  await vi.waitFor(() => expect($('[data-said]')!.textContent).toBe('1 de 2 fotos leídas · 2 resueltos'))
  await vi.waitFor(() => expect(host.querySelectorAll('[data-photo]')).toHaveLength(1))
  expect(reader.resets).toBe(resetsStart + 1)

  // Now the worker holds the valid anchor (FK00000001): a foreign frame (otherRackDetected set) must NOT reset it.
  const resetsAnchored = reader.resets
  reader.reads = [seen({ A1: T(4), B1: T(5) }, { framesAligned: 1, rackId: 'FK00000001', otherRackDetected: 'FK00274230' })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-other-rack]')!.textContent).toContain('Se ve otro rack: FK00274230'))
  expect(reader.resets).toBe(resetsAnchored)

  // Nor one of a rack that is in another section.
  await press('[data-add-rack]')
  reader.reads = [seen({ A1: T(3) }, { framesAligned: 1, rackId: 'FK00000001', frameBoxes: [boxAt(100, 100, 'solved', T(3))] })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-owned-by]')).toBeTruthy())
  await vi.waitFor(() => expect($<HTMLButtonElement>('[data-finish-open]')!.disabled).toBe(false))
  expect($('[data-photo-strip]')).toBeNull()
})

it('a photo opened while the camera is still starting: it waits behind it, and reads once that is closed', async () => {
  Object.defineProperty(HTMLVideoElement.prototype, 'videoWidth', { configurable: true, value: 640 })
  await mount('rack')
  reader.reads = [seen({ A1: T(1) }, { framesAligned: 1 })]
  await photos(1)
  await vi.waitFor(() => expect($('[data-photo]')).toBeTruthy())
  const opens: (() => void)[] = []
  vi.mocked(navigator.mediaDevices.getUserMedia).mockImplementation(() => new Promise(r => opens.push(() => r(cameraStream()))))
  const pause = () => new Promise(r => setTimeout(r, 400))
  await press('[data-camera-on]')
  await vi.waitFor(() => expect(opens).toHaveLength(1))
  await press('[data-photo]')
  const before = reader.frames
  opens[0]!()
  await vi.waitFor(() => expect($('[data-hint]')?.textContent).toBe('En pausa'))
  await pause()
  expect(reader.frames).toBe(before)
  await key('Escape')
  await vi.waitFor(() => expect(reader.frames).toBeGreaterThan(before))

  // Closed before the camera is open: it is not asked for twice, and reads when it opens.
  await press('[data-camera-off]')
  await press('[data-camera-on]')
  await vi.waitFor(() => expect(opens).toHaveLength(2))
  await press('[data-photo]')
  await key('Escape')
  const then = reader.frames
  opens[1]!()
  await vi.waitFor(() => expect(reader.frames).toBeGreaterThan(then))
  expect(opens).toHaveLength(2)

  // Turned off and on again, nothing is left of that wait.
  await press('[data-camera-off]')
  await press('[data-camera-on]')
  await vi.waitFor(() => expect(opens).toHaveLength(3))
  await press('[data-photo]')
  window.dispatchEvent(new Event('pagehide'))
  await key('Escape')
  await vi.waitFor(() => expect($('[data-camera-on]')).toBeTruthy())
  await press('[data-camera-on]')
  await vi.waitFor(() => expect(opens).toHaveLength(4))
  const last = reader.frames
  opens[3]!()
  await vi.waitFor(() => expect(reader.frames).toBeGreaterThan(last))
})

it('the photo that is open stays the same while more are read and the oldest go', async () => {
  await mount('rack')
  const six = (from: number) => Array.from({ length: 6 }, (_, k) => seen({ A1: T(1) }, { framesAligned: from + k }))
  const srcs = () => [...host.querySelectorAll<HTMLImageElement>('[data-photo] img')].map(i => i.src)
  reader.reads = six(1)
  await photos(6)
  await vi.waitFor(() => expect(srcs()).toHaveLength(6))
  const [first, second] = srcs()
  await press('[data-photo]')
  await key('+')
  reader.reads = six(7)
  await photos(6)
  await vi.waitFor(() => expect(viewer('[data-viewer-count]')!.textContent).toBe('Foto 1 de 8'))
  await vi.waitFor(() => expect(srcs()).not.toContain(second))
  expect(viewer<HTMLImageElement>('[data-viewer-layer] > img')!.src).toBe(first)
  expect(viewer('[data-viewer-layer]')!.dataset.scale).toBe('1.50')
  await key('ArrowRight')
  expect(viewer('[data-viewer-count]')!.textContent).toBe('Foto 2 de 8')
  expect(viewer<HTMLImageElement>('[data-viewer-layer] > img')!.src).toBe(srcs()[1])
  await key('Escape')
})
