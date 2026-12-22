import { computed, onBeforeUnmount, onMounted, ref } from 'vue'
import type { Ref } from 'vue'
import { IDENTITY, panBy, pinch, toggleAt, wheel, zoomAt, type View } from '../lib/zoomPan'

/**
 * The gestures on a photo inside `frame` (lib/zoomPan.ts has the arithmetic): pinch, wheel and double tap zoom, a drag
 * moves a zoomed photo and swipes a whole one. `tap` is told at once, with the place in the frame: a second tap there
 * zooms too.
 */
export function usePhotoZoom(frame: Ref<HTMLElement | null>, on: { tap: (x: number, y: number) => void; swipe: (step: 1 | -1) => void }) {
  const view = ref<View>(IDENTITY)
  const zoomed = computed(() => view.value.s > 1.01)
  /** The frame's size, for what is drawn at a fixed size on screen. */
  const size = ref({ w: 1, h: 1 })
  function measure() {
    const r = frame.value?.getBoundingClientRect()
    const now = { w: r?.width || innerWidth, h: r?.height || innerHeight }
    if (now.w !== size.value.w || now.h !== size.value.h) {
      size.value = now
      view.value = IDENTITY
    }
  }
  const at = (e: { clientX: number; clientY: number }) => {
    const r = frame.value?.getBoundingClientRect()
    return [e.clientX - (r?.left ?? 0), e.clientY - (r?.top ?? 0)] as const
  }
  const reset = () => void (view.value = IDENTITY)
  function zoomBy(k: number) {
    const { w, h } = size.value
    view.value = k < 1 && view.value.s * k < 1.2 ? IDENTITY : zoomAt(view.value, view.value.s * k, w / 2, h / 2, w, h)
  }

  const pointers = new Map<number, { clientX: number; clientY: number }>()
  let one: { x: number; y: number; view: View; moved: boolean } | null = null
  let two: { d: number; view: View } | null = null
  let last: { t: number; x: number; y: number } | null = null
  const fingers = () => {
    const [a, b] = [...pointers.values()].map(at)
    return { d: Math.hypot(a![0] - b![0], a![1] - b![1]), x: (a![0] + b![0]) / 2, y: (a![1] + b![1]) / 2 }
  }
  function pointerdown(e: PointerEvent) {
    if ((e.target as HTMLElement).closest('button, [data-over-photo]')) return
    frame.value?.setPointerCapture?.(e.pointerId)
    pointers.set(e.pointerId, e)
    const [x, y] = at(e)
    one = pointers.size === 1 ? { x, y, view: view.value, moved: false } : null
    two = pointers.size === 2 ? { d: fingers().d, view: view.value } : null
  }
  function pointermove(e: PointerEvent) {
    if (!pointers.has(e.pointerId)) return
    pointers.set(e.pointerId, e)
    const { w, h } = size.value
    if (two) {
      const now = fingers()
      view.value = pinch(two.view, two.d, now.d, now.x, now.y, w, h)
    } else if (one) {
      const [x, y] = at(e)
      if (Math.hypot(x - one.x, y - one.y) > 8) one.moved = true
      if (one.moved && one.view.s > 1.01) view.value = panBy(one.view, x - one.x, y - one.y, w, h)
    }
  }
  function pointerup(e: PointerEvent) {
    if (!pointers.delete(e.pointerId)) return
    const [was, pinched] = [one, two]
    one = two = null
    if (pinched) {
      // One finger left after a pinch: it moves the photo from here, and neither taps nor swipes.
      const [rest] = [...pointers.values()].map(at)
      if (rest) one = { x: rest[0], y: rest[1], view: view.value, moved: true }
      return
    }
    if (!was) return
    const [x, y] = at(e)
    if (was.moved) {
      const [dx, dy] = [x - was.x, y - was.y]
      if (was.view.s <= 1.01 && Math.abs(dx) > 40 && Math.abs(dx) > Math.abs(dy)) on.swipe(dx < 0 ? 1 : -1)
      return
    }
    const now = performance.now()
    if (last && now - last.t < 320 && Math.hypot(x - last.x, y - last.y) < 30) {
      view.value = toggleAt(view.value, x, y, size.value.w, size.value.h)
      last = null
      return
    }
    last = { t: now, x, y }
    on.tap(x, y)
  }
  function pointercancel(e: PointerEvent) {
    pointers.delete(e.pointerId)
    one = two = null
  }
  function onWheel(e: WheelEvent) {
    e.preventDefault()
    const [x, y] = at(e)
    view.value = wheel(view.value, e.deltaY, x, y, size.value.w, size.value.h)
  }

  let sizes: ResizeObserver | undefined
  onMounted(() => {
    measure()
    if (typeof ResizeObserver === 'undefined' || !frame.value) return
    sizes = new ResizeObserver(measure)
    sizes.observe(frame.value)
  })
  onBeforeUnmount(() => sizes?.disconnect())
  return { view, zoomed, size, reset, zoomBy, gestures: { pointerdown, pointermove, pointerup, pointercancel, wheel: onWheel } }
}
