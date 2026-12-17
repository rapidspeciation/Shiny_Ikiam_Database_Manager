import { afterEach, expect, it, vi } from 'vitest'
import { createApp, defineComponent, h, nextTick, reactive } from 'vue'
import { t } from '../../lib/i18n'
import { MAX_SCALE } from '../../lib/zoomPan'
import SangerPhotos, { type SangerEnvelope } from '../SangerPhotos.vue'

const get = (selector: string) => document.querySelector<HTMLElement>(selector)!
const frame = () => get('dialog .touch-none')
const transform = () => get('dialog .photo').style.transform
const fit = 'translate(0px, 0px) scale(1)'
const click = async (selector: string) => {
  get(selector).click()
  await nextTick()
}
const key = async (key: string) => {
  document.body.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true, shiftKey: key === '+' }))
  await nextTick()
}
const pointer = (type: string, x: number, id = 1, pointerType = 'mouse') =>
  frame().dispatchEvent(new PointerEvent('pointer' + type, { clientX: x, clientY: 100, pointerId: id, pointerType }))
let unmount: () => void
async function mount(label = true) {
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(10, 20, 400, 300))
  vi.spyOn(HTMLImageElement.prototype, 'naturalWidth', 'get').mockReturnValue(800)
  vi.spyOn(HTMLImageElement.prototype, 'naturalHeight', 'get').mockReturnValue(600)
  const app = createApp(SangerPhotos, { cam: 'CAM123456', views: { d: [.25, 0, .75, .5], v: null } })
  app.config.globalProperties.$t = t
  app.mount(document.body.appendChild(document.createElement('div')))
  unmount = () => app.unmount()
  const img = get('[data-sanger-photos] img')
  const opener = label ? '[data-sanger-photos] + button' : '[data-sanger-photos] button'
  get(opener).focus()
  await click(opener)
  return { img, opener }
}
afterEach(() => {
  unmount()
  document.body.replaceChildren()
  vi.restoreAllMocks()
  vi.unstubAllGlobals()
})

it('frames the wing, cycles through uncropped ventral and label, and returns the same node and focus', async () => {
  const { img, opener } = await mount(false)
  expect(transform()).toBe('translate(-200px, 0px) scale(2)')
  expect(get('dialog img')).toBe(img)
  expect(img.draggable).toBe(false)
  await key('ArrowRight')
  expect(transform()).toBe(fit)
  expect(get('dialog img')).not.toBe(img)
  await key('+')
  await key('ArrowRight')
  expect(get('dialog img')).toBe(img)
  expect(transform()).toBe(fit)
  await key('Escape')
  await vi.waitFor(() => expect(get('[data-sanger-photos] img')).toBe(img))
  expect(document.activeElement).toBe(get(opener))
})

it('zooms at the cursor, drags within bounds, and toggles detail at the double click', async () => {
  await mount()
  expect(transform()).toBe(fit)
  const wheel = new WheelEvent('wheel', { clientX: 110, clientY: 100, deltaY: -Math.log(2) / .0015, cancelable: true })
  // happy-dom WheelEvent does not inherit MouseEvent coordinates.
  Object.defineProperties(wheel, { clientX: { value: 110 }, clientY: { value: 100 } })
  frame().dispatchEvent(wheel)
  await nextTick()
  expect(wheel.defaultPrevented).toBe(true)
  expect(transform()).toBe('translate(-100px, -80px) scale(2)')
  pointer('down', 110)
  pointer('move', 145)
  pointer('up', 145)
  pointer('move', 180)
  await nextTick()
  expect(transform()).toBe('translate(-65px, -80px) scale(2)')
  for (const expected of [fit, 'translate(-150px, -120px) scale(2.5)']) {
    frame().dispatchEvent(new MouseEvent('dblclick', { clientX: 110, clientY: 100 }))
    await nextTick()
    expect(transform()).toBe(expected)
  }
})

it('supports toolbar and keyboard zoom, limits and fit', async () => {
  await mount()
  await click('dialog [aria-label="Ampliar"]')
  expect(transform()).toContain('scale(1.5)')
  await click('dialog [aria-label="Reducir"]')
  expect(transform()).toBe(fit)
  await key('=')
  await key('+')
  await key('-')
  expect(transform()).toContain('scale(1.5)')
  await key('0')
  expect(transform()).toBe(fit)
  for (let i = 0; i < 8; i++) await key('+')
  expect(transform()).toContain('scale(' + MAX_SCALE + ')')
  await click('dialog [aria-label="Reducir"] + button')
  expect(transform()).toBe(fit)
})

it('pinches, continues panning with the remaining finger and double taps to fit', async () => {
  await mount()
  pointer('down', 100, 1, 'touch')
  pointer('down', 200, 2, 'touch')
  pointer('move', 300, 2, 'touch')
  pointer('up', 300, 2, 'touch')
  await nextTick()
  expect(transform()).toBe('translate(-90px, -80px) scale(2)')
  pointer('move', 120, 1, 'touch')
  pointer('up', 120, 1, 'touch')
  await nextTick()
  expect(transform()).toBe('translate(-70px, -80px) scale(2)')
  for (let i = 0; i < 2; i++) {
    pointer('down', 120, 1, 'touch')
    pointer('up', 120, 1, 'touch')
  }
  await nextTick()
  expect(transform()).toBe(fit)
})

it('keeps body-level shortcuts after either zoom button disables and leaves button activation native', async () => {
  await mount()
  const plus = 'dialog [aria-label="Ampliar"]'
  const minus = 'dialog [aria-label="Reducir"]'
  for (const k of [' ', 'Enter']) {
    const event = new KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true })
    get(plus).dispatchEvent(event)
    expect(event.defaultPrevented).toBe(false)
    expect(get('dialog[open]')).toBeTruthy()
  }
  for (const selector of [plus, minus]) {
    get(selector).focus()
    for (let i = 0; i < 6 && !get(selector).hasAttribute('disabled'); i++) await click(selector)
    expect(get(selector).hasAttribute('disabled')).toBe(true)
    if (selector === plus) {
      expect(transform()).toContain('scale(6)')
      await key('-')
      expect(transform()).toContain('scale(4)')
    } else {
      expect(transform()).toBe(fit)
      await key('+')
      expect(transform()).toContain('scale(1.5)')
    }
  }
  await key('0')
  expect(transform()).toBe(fit)
  await key('ArrowRight')
  expect(get('dialog [aria-pressed=true]').textContent).toBe('Dorsal')
  await key('z')
  expect(get('dialog[open]')).toBeNull()
})

it('preserves manual zoom and pan on duplicate observer notifications and dimension changes', async () => {
  let resize!: () => void
  vi.stubGlobal('ResizeObserver', class {
    constructor(callback: () => void) { resize = callback }
    observe() {}
    disconnect() {}
  })
  await mount(false)
  await key('+')
  pointer('down', 100)
  pointer('move', 125)
  pointer('up', 125)
  await nextTick()
  const before = transform()
  expect(before).toContain('scale(3)')
  resize()
  await nextTick()
  expect(transform()).toBe(before)
  vi.mocked(HTMLElement.prototype.getBoundingClientRect).mockReturnValue(new DOMRect(10, 20, 400, 280))
  resize()
  await nextTick()
  expect(transform()).toBe(before)
  await key('0')
  vi.mocked(HTMLElement.prototype.getBoundingClientRect).mockReturnValue(new DOMRect(10, 20, 400, 300))
  resize()
  await nextTick()
  expect(transform()).toBe(fit)
})

it('ignores a synthetic double click following a touch double tap and accelerates trackpad pinch', async () => {
  await mount()
  for (let i = 0; i < 2; i++) {
    pointer('down', 110, 1, 'touch')
    pointer('up', 110, 1, 'touch')
  }
  frame().dispatchEvent(new MouseEvent('dblclick', { clientX: 110, clientY: 100 }))
  await nextTick()
  expect(transform()).toContain('scale(2.5)')
  await key('0')
  const wheel = new WheelEvent('wheel', { deltaY: -Math.log(2) / .0075 })
  Object.defineProperties(wheel, { clientX: { value: 110 }, clientY: { value: 100 }, ctrlKey: { value: true } })
  frame().dispatchEvent(wheel)
  await nextTick()
  expect(transform()).toContain('scale(2)')
})

it('renders one clickable envelope opener without extra fetches, zooms dorsal/ventral envelopes and respects 90/180/270 + flip orientation in lightbox', async () => {
  const images: HTMLImageElement[] = []
  const NativeImage = window.Image
  vi.stubGlobal('Image', class extends NativeImage {
    constructor() { super(); images.push(this) }
  })
  const calls: { canvas: HTMLCanvasElement; op: string; args: unknown[] }[] = []
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockImplementation(function (this: HTMLCanvasElement) {
    const canvas = this
    return {
      imageSmoothingEnabled: true,
      imageSmoothingQuality: 'high',
      clearRect: (...args: unknown[]) => calls.push({ canvas, op: 'clearRect', args }),
      save: () => calls.push({ canvas, op: 'save', args: [] }),
      translate: (...args: unknown[]) => calls.push({ canvas, op: 'translate', args }),
      rotate: (...args: unknown[]) => calls.push({ canvas, op: 'rotate', args }),
      drawImage: (...args: unknown[]) => calls.push({ canvas, op: 'drawImage', args }),
      restore: () => calls.push({ canvas, op: 'restore', args: [] }),
    } as unknown as CanvasRenderingContext2D
  })
  vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(10, 20, 400, 300))
  vi.spyOn(HTMLImageElement.prototype, 'naturalWidth', 'get').mockReturnValue(800)
  vi.spyOn(HTMLImageElement.prototype, 'naturalHeight', 'get').mockReturnValue(600)

  const state = reactive<{ cam: string; envelope: SangerEnvelope }>({
    cam: 'CAM123456',
    envelope: { side: 'd', box: [0, .5, .5, 1], turned: 0, wide: true },
  })
  const Host = defineComponent({
    setup: () => () => h(SangerPhotos, {
      cam: state.cam,
      views: { d: [.25, 0, .75, .5], v: [.2, .1, .8, .7] },
      envelope: state.envelope,
    }),
  })
  const app = createApp(Host)
  app.config.globalProperties.$t = t
  app.mount(document.body.appendChild(document.createElement('div')))
  unmount = () => app.unmount()
  await nextTick()

  // Exactly 2 Image fetches (d + v), 0 extra for the envelope crop
  expect(images).toHaveLength(2)
  expect(get('[data-sanger-photos]').classList.contains('lg:grid-cols-3')).toBe(true)
  // Single opener button covering crop + caption, plus sibling Girar button
  expect(document.querySelectorAll('[data-sanger-envelope] button')).toHaveLength(2)
  expect(get('[data-envelope-open]').textContent).toContain('Sobre')
  const thumbCanvas = get('[data-sanger-envelope] canvas') as HTMLCanvasElement
  expect(thumbCanvas.getAttribute('role')).toBe('img')
  expect(thumbCanvas.getAttribute('aria-label')).toContain('CAM123456')

  // Dorsal envelope (0°) opens lightbox zoomed onto envelope.box using dorsal image (even with dorsal wing box)
  await click('[data-envelope-open]')
  expect(get('dialog[open]')).toBeTruthy()
  expect(get('dialog [aria-pressed=true]').textContent).toBe('Etiqueta')
  expect(get('dialog img')).toBe(images[0])
  expect(get('dialog [data-envelope-lightbox]')).toBeNull()
  expect(transform()).toBe('translate(0px, -300px) scale(2)')
  await key('0')
  expect(transform()).toBe(fit)
  await key('Escape')
  await nextTick()

  // Flipping 180° does NOT open lightbox; opening Sobre now renders upright 180° rotated canvas in lightbox
  calls.length = 0
  const flipBtn = get('[data-envelope-flip]')
  flipBtn.click()
  await nextTick()
  expect(flipBtn.getAttribute('aria-pressed')).toBe('true')
  expect(get('dialog[open]')).toBeNull()
  expect(calls.find(c => c.canvas === thumbCanvas && c.op === 'rotate')?.args[0]).toBeCloseTo(-Math.PI, 5)

  calls.length = 0
  await click('[data-envelope-open]')
  const lbCanvas180 = get('dialog [data-envelope-lightbox]') as HTMLCanvasElement
  expect(lbCanvas180).toBeTruthy()
  expect(lbCanvas180.width).toBe(400)
  expect(lbCanvas180.height).toBe(300)
  expect(calls.find(c => c.canvas === lbCanvas180 && c.op === 'rotate')?.args[0]).toBeCloseTo(-Math.PI, 5)
  expect(calls.find(c => c.canvas === lbCanvas180 && c.op === 'drawImage')?.args[0]).toBe(images[0])
  expect(images).toHaveLength(2)
  // Pressing 0 switches back to full unrotated <img> at scale(1)
  await key('0')
  await nextTick()
  expect(get('dialog [data-envelope-lightbox]')).toBeNull()
  expect(get('dialog img')).toBe(images[0])
  expect(transform()).toBe(fit)
  await key('Escape')
  await nextTick()

  // Two 180° half turns (turned: 180 + flip=true) cancel to 0° -> zooms full <img> on ventral side
  state.envelope = { side: 'v', box: [0, .5, .5, 1], turned: 180, wide: true }
  await nextTick()
  await click('[data-envelope-open]')
  expect(get('dialog [data-envelope-lightbox]')).toBeNull()
  expect(get('dialog img')).toBe(images[1])
  expect(transform()).toBe('translate(0px, -300px) scale(2)')
  await key('Escape')
  await nextTick()

  // Quarter turns (90° and 270°) with and without flip render rotated canvas with swapped dimensions (300x400)
  for (const [turned, flip, expectedDeg] of [
    [90, false, 90],
    [90, true, 270],
    [270, false, 270],
    [270, true, 90],
  ] as const) {
    state.envelope = { side: 'v', box: [0, .5, .5, 1], turned, wide: true }
    await nextTick()
    if ((get('[data-envelope-flip]').getAttribute('aria-pressed') === 'true') !== flip) {
      get('[data-envelope-flip]').click()
      await nextTick()
    }
    calls.length = 0
    await click('[data-envelope-open]')
    const lbCanvas = get('dialog [data-envelope-lightbox]') as HTMLCanvasElement
    expect(lbCanvas).toBeTruthy()
    expect(lbCanvas.width).toBe(300) // sh = 0.5 * 600
    expect(lbCanvas.height).toBe(400) // sw = 0.5 * 800
    expect(calls.find(c => c.canvas === lbCanvas && c.op === 'rotate')?.args[0]).toBeCloseTo((-expectedDeg * Math.PI) / 180, 5)
    expect(calls.find(c => c.canvas === lbCanvas && c.op === 'drawImage')?.args[0]).toBe(images[1])
    // Clicking Ajustar returns to full unrotated <img>
    await click('dialog [aria-label="Reducir"] + button')
    expect(get('dialog [data-envelope-lightbox]')).toBeNull()
    expect(get('dialog img')).toBe(images[1])
    expect(transform()).toBe(fit)
    await key('Escape')
    await nextTick()
  }

  // Opening via "Ver foto completa y etiqueta" stays at full unrotated fit (scale 1)
  await click('[data-sanger-photos] + button')
  expect(get('dialog [data-envelope-lightbox]')).toBeNull()
  expect(get('dialog img')).toBe(images[1])
  expect(transform()).toBe(fit)
  expect(images).toHaveLength(2)
})

it('cleans up listeners and observers on cam change, and hides envelope on wide mismatch or image error', async () => {
  const images: HTMLImageElement[] = []
  const NativeImage = window.Image
  vi.stubGlobal('Image', class extends NativeImage {
    constructor() { super(); images.push(this) }
  })
  let disconnects = 0
  vi.stubGlobal('ResizeObserver', class {
    observe() {}
    disconnect() { disconnects++ }
  })
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue(null)
  vi.spyOn(HTMLImageElement.prototype, 'naturalWidth', 'get').mockReturnValue(800)
  vi.spyOn(HTMLImageElement.prototype, 'naturalHeight', 'get').mockReturnValue(600)

  const state = reactive<{ cam: string; nextCam?: string; envelope: SangerEnvelope }>({
    cam: 'CAM123457',
    nextCam: undefined,
    envelope: { side: 'd', box: [0, 0, .5, 1], turned: 90, wide: true },
  })
  const Host = defineComponent({
    setup: () => () => h(SangerPhotos, {
      cam: state.cam,
      nextCam: state.nextCam,
      views: { d: null, v: null },
      envelope: state.envelope,
    }),
  })
  const app = createApp(Host)
  app.config.globalProperties.$t = t
  app.mount(document.body.appendChild(document.createElement('div')))
  unmount = () => app.unmount()
  await nextTick()

  const canvas = get('[data-sanger-envelope] canvas') as HTMLCanvasElement
  // sw=400, sh=600 -> rotated 90° aspect is sh/sw = 1.5
  expect(canvas.style.getPropertyValue('--crop-aspect')).toBe('1.5')

  const removeSpy = vi.spyOn(images[0], 'removeEventListener')
  get('[data-envelope-flip]').click()
  await nextTick()
  expect(get('[data-envelope-flip]').getAttribute('aria-pressed')).toBe('true')

  // Advancing cam cleans up previous load/error listeners, disconnects observer, and resets flip
  const beforeDisconnects = disconnects
  state.cam = 'CAM123458'
  await nextTick()
  expect(removeSpy).toHaveBeenCalledWith('load', expect.any(Function))
  expect(removeSpy).toHaveBeenCalledWith('error', expect.any(Function))
  expect(disconnects).toBeGreaterThan(beforeDisconnects)
  expect(get('[data-envelope-flip]').getAttribute('aria-pressed')).toBe('false')

  // wide mismatch (photo 800x600 is wide=true, envelope expects wide=false) hides the envelope tile
  state.envelope = { side: 'd', box: [0, 0, .5, 1], turned: 0, wide: false }
  await nextTick()
  expect(document.querySelector('[data-sanger-envelope]')).toBeNull()
  expect(get('[data-sanger-photos]').classList.contains('lg:grid-cols-3')).toBe(false)

  // Valid envelope restores tile, then image error event hides it cleanly
  state.envelope = { side: 'd', box: [0, 0, .5, 1], turned: 0, wide: true }
  await nextTick()
  expect(document.querySelector('[data-sanger-envelope]')).toBeTruthy()
  images[2].dispatchEvent(new Event('error'))
  await nextTick()
  expect(document.querySelector('[data-sanger-envelope]')).toBeNull()

  // Preloaded photo that failed before cam becomes current hides the tile on advance
  state.nextCam = 'CAM123459'
  await nextTick()
  const preloadedDorsal = images.find(img => img.getAttribute('src')?.includes('CAM123459d.jpg'))!
  preloadedDorsal.dispatchEvent(new Event('error'))
  state.cam = 'CAM123459'
  state.nextCam = undefined
  await nextTick()
  expect(document.querySelector('[data-sanger-envelope]')).toBeNull()
})
