import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { t } from '../../lib/i18n'
import { MAX_SCALE } from '../../lib/zoomPan'
import SangerPhotos from '../SangerPhotos.vue'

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
