<script setup lang="ts">
import { onBeforeUnmount, ref, watch, type ObjectDirective } from 'vue'
import { Expand, X, Minus, Plus } from 'lucide-vue-next'
import { IDENTITY, MAX_SCALE, panBy, pinch, toggleAt, wheel, zoomAt, type View } from '../lib/zoomPan'
import { apiRoot } from '../lib/api'
import { cropStyle, type Box } from '../lib/review'

const props = defineProps<{ cam: string; nextCam?: string; views: Record<'d' | 'v', Box | null> }>()
const sides = { d: 'Dorsal', v: 'Ventral' }
type Side = keyof typeof sides
const source = (side: Side, cam = props.cam) => `${apiRoot}api/research/photos/${cam}${side}.jpg`

// Photos are served with no-store. Reuse the actual decoded image nodes so advancing
// never needs a second GET. Only the current and next pairs stay in memory.
const pairs = new Map<string, Record<Side, HTMLImageElement>>()
function photo(cam: string, side: Side) {
  const img = new Image()
  img.draggable = false
  img.src = source(side, cam)
  void img.decode?.().catch(() => {})
  return img
}
watch([() => props.cam, () => props.nextCam], cams => {
  for (const cam of pairs.keys()) if (!cams.includes(cam)) pairs.delete(cam)
  for (const cam of cams) {
    if (cam && !pairs.has(cam)) pairs.set(cam, { d: photo(cam, 'd'), v: photo(cam, 'v') })
  }
}, { immediate: true })

const vWing: ObjectDirective<HTMLElement, Side> = {
  mounted(el, { value }) {
    const img = pairs.get(props.cam)![value]
    const box = props.views[value]
    img.alt = props.cam + ' · ' + sides[value]
    function fit() {
      if (!img.naturalHeight) return
      if (!box) {
        img.className = 'max-h-28 object-contain sm:max-h-40'
        return
      }
      const crop = cropStyle(box, img.naturalWidth / img.naturalHeight)
      el.style.aspectRatio = crop.frame.aspectRatio
      el.style.setProperty('--crop-aspect', crop.frame.aspectRatio)
      Object.assign(img.style, crop.image, { position: 'absolute', maxWidth: 'none' })
    }
    img.onload = fit
    if (img.complete) fit()
    el.replaceChildren(img)
  },
}
const dialog = ref<HTMLDialogElement>()
const frame = ref<HTMLElement>()
const panels = { ...sides, label: 'Etiqueta' }
type Panel = keyof typeof panels
const panel = ref<Panel>('d')
const opened = ref(false)
const view = ref<View>(IDENTITY)
const dragging = ref(false)
let opener: HTMLElement | null = null
let insetX = 0
let insetY = 0
const size = () => frame.value!.getBoundingClientRect()

// zoomPan bounds the transformed frame. Also exclude the letterbox margins
// so dragging on a portrait phone cannot move the whole photograph offscreen.
function apply(v: View) {
  const { width, height } = size()
  const bound = (offset: number, length: number, inset: number) => {
    const center = length * (1 - v.s) / 2
    const travel = Math.max(0, (length - 2 * inset) * v.s - length) / 2
    return Math.max(center - travel, Math.min(center + travel, offset))
  }
  view.value = { s: v.s, x: bound(v.x, width, insetX), y: bound(v.y, height, insetY) }
}

let userAdjusted = false
function adjust(v: View) {
  userAdjusted = true
  apply(v)
}

function layout(img: HTMLImageElement, w: number, h: number) {
  const fit = Math.min(w / img.naturalWidth, h / img.naturalHeight)
  const iw = img.naturalWidth * fit
  const ih = img.naturalHeight * fit
  insetX = (w - iw) / 2
  insetY = (h - ih) / 2
  if (userAdjusted) return apply(view.value)
  const box = panel.value !== 'label' && props.views[panel.value]
  if (!box) return
  const [left, top, right, bottom] = box
  const s = Math.min(MAX_SCALE, Math.max(1, Math.min(w / (iw * (right - left)), h / (ih * (bottom - top)))))
  apply({ s, x: w / 2 - s * (insetX + iw * (left + right) / 2),
    y: h / 2 - s * (insetY + ih * (top + bottom) / 2) })
}

// Borrow the decoded node from its thumbnail, including when the label
// and dorsal tabs share a photo. The thumbnail's crop stays on the node.
let restore: (() => void) | undefined
const vPhoto: ObjectDirective<HTMLElement, Panel> = {
  mounted(el, { value }) {
    const img = pairs.get(props.cam)![value === 'label' ? 'd' : value]
    const home = img.parentElement!
    el.append(img)
    userAdjusted = false
    insetX = insetY = 0
    view.value = IDENTITY
    let width = 0
    let height = 0
    const fit = () => {
      const r = size()
      if (!img.naturalWidth || !img.naturalHeight || !r.width || !r.height) return
      if (width === r.width && height === r.height) return
      width = r.width
      height = r.height
      layout(img, width, height)
    }
    fit()
    img.addEventListener('load', fit)
    const observer = new ResizeObserver(fit)
    observer.observe(frame.value!)
    restore = () => {
      observer.disconnect()
      img.removeEventListener('load', fit)
      home.append(img)
    }
  },
  beforeUnmount() { restore?.() },
}
function show(key: Panel) {
  if (!dialog.value?.open) {
    opener = document.activeElement as HTMLElement
    dialog.value?.showModal()
    // At either zoom limit Chromium can move focus from a disabled button to body.
    window.addEventListener('keydown', onKey, true)
  }
  resetGesture()
  opened.value = true
  panel.value = key
}
const stopKeys = () => window.removeEventListener('keydown', onKey, true)
onBeforeUnmount(stopKeys)
function closed() {
  if (dialog.value?.open) return
  stopKeys()
  opened.value = false
  resetGesture()
  opener?.focus({ preventScroll: true })
  opener = null
}
defineExpose({ open: () => show('d') })
function zoomBy(k: number) {
  const { width: w, height: h } = size()
  adjust(zoomAt(view.value, view.value.s * k, w / 2, h / 2, w, h))
}
function onKey(e: KeyboardEvent) {
  if (!dialog.value?.open || e.ctrlKey || e.metaKey || e.altKey || e.isComposing) return
  if (e.key === ' ' && e.target instanceof HTMLButtonElement && dialog.value.contains(e.target)) return
  const key = e.key.toLowerCase()
  const order = Object.keys(panels) as Panel[]
  if (key === 'arrowleft' || key === 'arrowright') {
    show(order[(order.indexOf(panel.value) + (key === 'arrowleft' ? -1 : 1) + order.length) % order.length])
  } else if (key === '+' || key === '=') zoomBy(1.5)
  else if (key === '-') zoomBy(1 / 1.5)
  else if (key === '0') adjust(IDENTITY)
  else if (key === 'escape' || key === ' ' || key === 'z') {
    if (!e.repeat) dialog.value.close()
  } else return
  e.preventDefault()
  e.stopPropagation()
}
function onWheel(e: WheelEvent) {
  const r = size()
  const unit = e.deltaMode === 1 ? 16 : e.deltaMode === 2 ? r.height : 1
  adjust(wheel(view.value, e.deltaY * unit * (e.ctrlKey ? 5 : 1), e.clientX - r.left, e.clientY - r.top, r.width, r.height))
}
function toggle(e: MouseEvent) {
  const r = size()
  adjust(toggleAt(view.value, e.clientX - r.left, e.clientY - r.top, r.width, r.height))
}

let lastPointerType = ''
function doubleClick(e: MouseEvent) {
  if (lastPointerType !== 'touch') toggle(e)
}

const pointers = new Map<number, PointerEvent>()
let tapStart: PointerEvent | null = null
let lastTap: PointerEvent | null = null
const distance = (a: PointerEvent, b: PointerEvent) => Math.hypot(a.clientX - b.clientX, a.clientY - b.clientY)
function resetGesture() {
  lastPointerType = ''
  pointers.clear()
  dragging.value = false
  tapStart = lastTap = null
}
function down(e: PointerEvent) {
  if (e.button !== 0 || pointers.size >= 2) return
  lastPointerType = e.pointerType
  frame.value?.setPointerCapture?.(e.pointerId)
  pointers.set(e.pointerId, e)
  dragging.value = true
  tapStart = pointers.size === 1 && e.pointerType === 'touch' ? e : null
  if (!tapStart) lastTap = null
}
function move(e: PointerEvent) {
  const prev = pointers.get(e.pointerId)
  if (!prev) return
  if (tapStart && distance(tapStart, e) > 8) tapStart = lastTap = null
  const { width: w, height: h, left, top } = size()
  const dx = e.clientX - prev.clientX
  const dy = e.clientY - prev.clientY
  const other = [...pointers.values()].find(p => p.pointerId !== e.pointerId)
  pointers.set(e.pointerId, e)
  if (other) {
    const scaled = pinch(view.value, distance(prev, other), distance(e, other),
      (prev.clientX + other.clientX) / 2 - left, (prev.clientY + other.clientY) / 2 - top, w, h)
    adjust(panBy(scaled, dx / 2, dy / 2, w, h))
  } else adjust(panBy(view.value, dx, dy, w, h))
}
function up(e: PointerEvent) {
  if (!pointers.delete(e.pointerId)) return
  dragging.value = pointers.size > 0
  if (e.type === 'pointerup' && tapStart && distance(tapStart, e) <= 8) {
    if (lastTap && e.timeStamp - lastTap.timeStamp < 320 && distance(lastTap, e) < 30) {
      toggle(e)
      lastTap = null
    } else lastTap = e
  } else lastTap = null
  tapStart = null
}
</script>

<template>
  <div class="my-2 grid grid-cols-2 gap-2" data-sanger-photos>
    <button v-for="(name,key) in sides" :key="key" class="group min-w-0 rounded-lg border border-control dark:border-stone-400 bg-surface-sunken p-1" @click="show(key)">
      <div class="grid h-28 place-items-center overflow-hidden sm:h-[clamp(10rem,23vh,15rem)] [container-type:size]">
        <div :key="cam" v-wing="key" class="relative overflow-hidden rounded"
          :class="views[key] ? 'wing-frame' : 'max-h-full'" />
      </div>
      <span class="mt-1 flex items-center justify-center gap-2 text-xs font-medium text-brand-text">{{ $t(name) }} <Expand :size="14" /></span>
    </button>
  </div>
  <button class="btn-ghost w-full text-sm" @click="show('label')">{{ $t('Ver foto completa y etiqueta') }}</button>
  <dialog ref="dialog" class="m-auto h-dvh max-h-none w-screen max-w-none bg-black p-0 text-white [--focus:#fff] backdrop:bg-black/90" :aria-label="cam" @close="closed">
    <div v-if="opened" class="flex h-full flex-col">
      <div class="grid grid-cols-[1fr_auto] items-center gap-1 p-1 text-sm sm:flex">
        <strong class="mr-auto px-2 text-xs sm:text-base">{{ cam }}</strong>
        <div class="col-span-2 row-start-2 flex justify-center gap-1">
          <button v-for="(name,key) in panels" :key="key" :aria-pressed="panel === key" class="min-h-11 rounded-md px-3 aria-[pressed=false]:hover:bg-white/15 aria-pressed:bg-white aria-pressed:text-black" @click="show(key)">{{ $t(name) }}</button>
        </div>
        <div class="flex items-center">
          <button class="grid size-11 place-items-center rounded-md enabled:hover:bg-white/15 disabled:opacity-40" :disabled="view.s <= 1" :aria-label="$t('Reducir')" @click="zoomBy(1 / 1.5)"><Minus /></button>
          <button class="min-h-11 min-w-20 rounded-md px-2 tabular-nums hover:bg-white/15" @click="adjust(IDENTITY)">{{ $t('Ajustar') }} {{ +view.s.toFixed(1) }}×</button>
          <button class="grid size-11 place-items-center rounded-md enabled:hover:bg-white/15 disabled:opacity-40" :disabled="view.s >= MAX_SCALE" :aria-label="$t('Ampliar')" @click="zoomBy(1.5)"><Plus /></button>
          <button class="grid size-11 place-items-center rounded-md enabled:hover:bg-white/15" :aria-label="$t('Cerrar')" @click="dialog?.close()"><X /></button>
        </div>
      </div>
      <div ref="frame" class="min-h-0 flex-1 touch-none overflow-hidden overscroll-contain select-none"
        :class="view.s > 1 ? (dragging ? 'cursor-grabbing' : 'cursor-grab') : ''"
        @wheel.prevent="onWheel" @dblclick="doubleClick" @pointerdown.prevent="down" @pointermove="move"
        @pointerup="up" @pointercancel="up" @lostpointercapture="up">
        <div :key="panel" v-photo="panel" class="photo h-full origin-top-left"
          :style="{ transform: 'translate(' + view.x + 'px, ' + view.y + 'px) scale(' + view.s + ')' }" />
      </div>
    </div>
  </dialog>
</template>

<style scoped>
/* Preserve the original proportions even when a wide wing pair hits the column edge. */
.wing-frame {
  width: min(100cqw, calc(100cqh * var(--crop-aspect)));
}
.photo :deep(img) {
  position: static !important;
  width: 100% !important;
  height: 100% !important;
  max-height: none;
  object-fit: contain;
  pointer-events: none;
}
</style>
