<script setup lang="ts">
import { computed, onBeforeUnmount, ref, watch, type ObjectDirective } from 'vue'
import { Expand, RotateCw, X, Minus, Plus } from 'lucide-vue-next'
import { IDENTITY, MAX_SCALE, panBy, pinch, toggleAt, wheel, zoomAt, type View } from '../lib/zoomPan'
import { apiRoot } from '../lib/api'
import { t } from '../lib/i18n'
import { cropStyle, type Box } from '../lib/review'

export interface SangerEnvelope {
  side: 'd' | 'v'
  box: Box
  turned?: number
  wide?: boolean
}

const props = defineProps<{
  cam: string
  nextCam?: string
  views: Record<'d' | 'v', Box | null>
  envelope?: SangerEnvelope | null
}>()
const sides = { d: 'Dorsal', v: 'Ventral' }
type Side = keyof typeof sides
const source = (side: Side, cam = props.cam) => `${apiRoot}api/research/photos/${cam}${side}.jpg`

// Photos are served with no-store. Reuse the actual decoded image nodes so advancing
// never needs a second GET. Only the current and next pairs stay in memory.
const pairs = new Map<string, Record<Side, HTMLImageElement>>()
const failedPhotos = new WeakSet<HTMLImageElement>()
function photo(cam: string, side: Side) {
  const img = new Image()
  img.draggable = false
  img.addEventListener('error', () => failedPhotos.add(img), { once: true })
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

const wingCleanups = new WeakMap<HTMLElement, () => void>()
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
    img.addEventListener('load', fit)
    wingCleanups.set(el, () => img.removeEventListener('load', fit))
    if (img.complete) fit()
    el.replaceChildren(img)
  },
  beforeUnmount(el) {
    wingCleanups.get(el)?.()
    wingCleanups.delete(el)
  },
}

const envelopeCanvas = ref<HTMLCanvasElement>()
const envelopeFlipped = ref(false)
const envelopeHidden = ref(false)
watch(() => props.cam, () => { envelopeFlipped.value = false })
watch([() => props.cam, () => props.envelope], () => { envelopeHidden.value = false })

const showEnvelope = computed(() => !!props.envelope && !envelopeHidden.value)
const envelopeAngle = computed(() => {
  if (!props.envelope) return 0
  const raw = (props.envelope.turned ?? 0) + (envelopeFlipped.value ? 180 : 0)
  const norm = ((raw % 360) + 360) % 360
  return [0, 90, 180, 270].includes(norm) ? norm : 0
})

function envelopeCropRect(img: HTMLImageElement, env: SangerEnvelope, deg: number) {
  const [bx0, by0, bx1, by1] = env.box.map(n => Math.min(Math.max(n, 0), 1)) as Box
  const sx = bx0 * img.naturalWidth
  const sy = by0 * img.naturalHeight
  const sw = Math.max(1, (bx1 - bx0) * img.naturalWidth)
  const sh = Math.max(1, (by1 - by0) * img.naturalHeight)
  const quarter = deg === 90 || deg === 270
  return { sx, sy, sw, sh, quarter, rawW: quarter ? sh : sw, rawH: quarter ? sw : sh }
}

function paintRotatedCrop(
  canvas: HTMLCanvasElement,
  img: HTMLImageElement,
  crop: ReturnType<typeof envelopeCropRect>,
  deg: number,
  cw: number,
  ch: number,
) {
  const ctx = canvas.getContext('2d')
  if (!ctx) return
  if (canvas.width !== cw || canvas.height !== ch) {
    canvas.width = cw
    canvas.height = ch
  }
  ctx.imageSmoothingEnabled = true
  ctx.imageSmoothingQuality = 'high'
  ctx.clearRect(0, 0, cw, ch)
  ctx.save()
  ctx.translate(cw / 2, ch / 2)
  ctx.rotate((-deg * Math.PI) / 180)
  const dw = crop.quarter ? ch : cw
  const dh = crop.quarter ? cw : ch
  ctx.drawImage(img, crop.sx, crop.sy, crop.sw, crop.sh, -dw / 2, -dh / 2, dw, dh)
  ctx.restore()
}

function drawEnvelope(canvas: HTMLCanvasElement, img: HTMLImageElement, env: SangerEnvelope, deg: number) {
  if (!img.naturalWidth || !img.naturalHeight) return
  if (env.wide !== undefined && img.naturalWidth !== img.naturalHeight && (img.naturalWidth > img.naturalHeight) !== env.wide) {
    envelopeHidden.value = true
    return
  }
  const crop = envelopeCropRect(img, env, deg)
  const ratio = String(Math.round((crop.rawW / crop.rawH) * 1000) / 1000)
  canvas.style.aspectRatio = ratio
  canvas.style.setProperty('--crop-aspect', ratio)
  const rect = canvas.getBoundingClientRect()
  const dpr = Math.min(window.devicePixelRatio || 1, 3)
  const cw = Math.max(1, Math.round(rect.width > 0 && rect.height > 0 ? rect.width * dpr : Math.min(crop.rawW, 1200)))
  const ch = Math.max(1, Math.round(rect.width > 0 && rect.height > 0 ? rect.height * dpr : Math.min(crop.rawH, 1200)))
  paintRotatedCrop(canvas, img, crop, deg, cw, ch)
}

watch(
  [envelopeCanvas, () => props.cam, () => props.envelope, envelopeAngle],
  ([canvas, cam, env, deg], _, onCleanup) => {
    if (!canvas || !env || envelopeHidden.value) return
    const img = pairs.get(cam)?.[env.side]
    if (!img) return
    const render = () => drawEnvelope(canvas, img, env, deg)
    const onError = () => { envelopeHidden.value = true }
    if (failedPhotos.has(img)) {
      onError()
      return
    }
    if (img.naturalWidth && img.naturalHeight) render()
    img.addEventListener('load', render)
    img.addEventListener('error', onError)
    let observer: ResizeObserver | undefined
    if (typeof ResizeObserver !== 'undefined') {
      observer = new ResizeObserver(render)
      observer.observe(canvas.parentElement ?? canvas)
    }
    onCleanup(() => {
      img.removeEventListener('load', render)
      img.removeEventListener('error', onError)
      observer?.disconnect()
    })
  },
  { immediate: true, flush: 'post' },
)

const dialog = ref<HTMLDialogElement>()
const frame = ref<HTMLElement>()
const panels = { ...sides, label: 'Etiqueta' }
type Panel = keyof typeof panels
const panel = ref<Panel>('d')
const opened = ref(false)
const focusEnvelope = ref(false)
const rotatedEnvelopeActive = computed(() =>
  panel.value === 'label' && focusEnvelope.value && !!props.envelope && envelopeAngle.value !== 0,
)
const photoKey = computed(() => panel.value + (rotatedEnvelopeActive.value ? `:env-${envelopeAngle.value}` : ''))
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

function resetView() {
  if (rotatedEnvelopeActive.value) {
    focusEnvelope.value = false
    return
  }
  adjust(IDENTITY)
}

function layout(natW: number, natH: number, w: number, h: number, box: Box | null | false) {
  const fit = Math.min(w / natW, h / natH)
  const iw = natW * fit
  const ih = natH * fit
  insetX = (w - iw) / 2
  insetY = (h - ih) / 2
  if (userAdjusted) return apply(view.value)
  if (!box) return
  const [left, top, right, bottom] = box
  const s = Math.min(MAX_SCALE, Math.max(1, Math.min(w / (iw * (right - left)), h / (ih * (bottom - top)))))
  apply({ s, x: w / 2 - s * (insetX + iw * (left + right) / 2),
    y: h / 2 - s * (insetY + ih * (top + bottom) / 2) })
}

// Borrow the decoded node from its thumbnail, including when Etiqueta shares a
// photo with Dorsal or Ventral (`envelope.side`). When enlarging a rotated or
// flipped envelope, draw a full-resolution upright crop canvas from the same
// decoded image so handwriting stays readable without an extra fetch.
let restore: (() => void) | undefined
const vPhoto: ObjectDirective<HTMLElement, Panel> = {
  mounted(el, { value }) {
    const side: Side = value === 'label' ? (props.envelope?.side ?? 'd') : value
    const img = pairs.get(props.cam)![side]
    const rotated = rotatedEnvelopeActive.value ? { env: props.envelope!, deg: envelopeAngle.value } : null
    userAdjusted = false
    insetX = insetY = 0
    view.value = IDENTITY
    let width = 0
    let height = 0

    if (rotated) {
      const canvas = document.createElement('canvas')
      canvas.setAttribute('role', 'img')
      canvas.setAttribute('data-envelope-lightbox', '')
      canvas.setAttribute('aria-label', props.cam + ' · ' + t('Sobre'))
      el.replaceChildren(canvas)
      let painted = false
      const fit = () => {
        const r = size()
        if (!img.naturalWidth || !img.naturalHeight || !r.width || !r.height) return
        const crop = envelopeCropRect(img, rotated.env, rotated.deg)
        const cw = Math.max(1, Math.round(crop.rawW))
        const ch = Math.max(1, Math.round(crop.rawH))
        if (!painted) {
          canvas.width = cw
          canvas.height = ch
          paintRotatedCrop(canvas, img, crop, rotated.deg, cw, ch)
          painted = true
        }
        if (width === r.width && height === r.height) return
        width = r.width
        height = r.height
        layout(cw, ch, width, height, null)
      }
      fit()
      img.addEventListener('load', fit)
      const observer = new ResizeObserver(fit)
      observer.observe(frame.value!)
      restore = () => {
        observer.disconnect()
        img.removeEventListener('load', fit)
      }
      return
    }

    const home = img.parentElement!
    el.append(img)
    const fit = () => {
      const r = size()
      if (!img.naturalWidth || !img.naturalHeight || !r.width || !r.height) return
      if (width === r.width && height === r.height) return
      width = r.width
      height = r.height
      const box = panel.value === 'label'
        ? (focusEnvelope.value ? props.envelope?.box ?? null : null)
        : props.views[panel.value]
      layout(img.naturalWidth, img.naturalHeight, width, height, box)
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
function show(key: Panel, zoomEnvelope = false) {
  const wantEnvelope = key === 'label' && zoomEnvelope && showEnvelope.value
  const resettingLabel = !!dialog.value?.open && opened.value && panel.value === 'label' && focusEnvelope.value && !wantEnvelope
  if (!dialog.value?.open) {
    opener = document.activeElement as HTMLElement
    dialog.value?.showModal()
    // At either zoom limit Chromium can move focus from a disabled button to body.
    window.addEventListener('keydown', onKey, true)
  }
  resetGesture()
  const wasRotated = rotatedEnvelopeActive.value
  focusEnvelope.value = wantEnvelope
  opened.value = true
  panel.value = key
  if (resettingLabel && !wasRotated) adjust(IDENTITY)
}
const stopKeys = () => window.removeEventListener('keydown', onKey, true)
onBeforeUnmount(stopKeys)
function closed() {
  if (dialog.value?.open) return
  stopKeys()
  opened.value = false
  focusEnvelope.value = false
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
  else if (key === '0') resetView()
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
  <div class="my-2 grid grid-cols-2 gap-2" :class="{ 'lg:grid-cols-3': showEnvelope }" data-sanger-photos>
    <button
      v-for="(name,key) in sides"
      :key="key"
      type="button"
      class="photo-tile group flex min-w-0 cursor-zoom-in flex-col rounded-lg border border-control bg-surface-sunken p-1 dark:border-stone-400"
      @click="show(key)"
    >
      <div class="grid h-28 w-full place-items-center overflow-hidden sm:h-[clamp(9.5rem,calc(32vh-76px),17.5rem)] [container-type:size]">
        <div :key="cam" v-wing="key" class="relative overflow-hidden rounded transition-transform duration-150 group-hover:scale-[1.02]"
          :class="views[key] ? 'wing-frame' : 'max-h-full'" />
      </div>
      <span class="mt-1 flex min-h-7 w-full items-center justify-center gap-1.5 text-xs font-medium text-brand-text">{{ $t(name) }} <Expand :size="14" /></span>
    </button>
    <div
      v-if="showEnvelope"
      data-sanger-envelope
      class="envelope-tile relative col-span-2 flex min-w-0 lg:col-span-1"
    >
      <button
        type="button"
        data-envelope-open
        class="photo-tile group flex w-full min-w-0 cursor-zoom-in flex-col rounded-lg border border-control bg-surface-sunken p-1 dark:border-stone-400"
        @click="show('label', true)"
      >
        <div class="grid w-full place-items-center overflow-hidden sm:h-[clamp(9.5rem,calc(32vh-76px),17.5rem)] sm:[container-type:size]">
          <canvas
            :key="cam"
            ref="envelopeCanvas"
            role="img"
            :aria-label="cam + ' · ' + $t('Sobre')"
            class="envelope-canvas block rounded bg-stone-200/70 transition-transform duration-150 group-hover:scale-[1.02] dark:bg-stone-800/70"
          />
        </div>
        <span class="mt-1 flex min-h-9 w-full items-center justify-center gap-1.5 px-20 text-xs font-medium text-brand-text sm:min-h-7 sm:px-16">
          {{ $t('Sobre') }} <Expand :size="14" />
        </span>
      </button>
      <button
        type="button"
        data-envelope-flip
        class="absolute right-1.5 bottom-1 inline-flex min-h-9 items-center gap-1 rounded border px-2 py-0.5 text-xs font-medium transition-[color,border-color,background-color,transform] duration-150 active:translate-y-px sm:min-h-7 sm:px-1.5 sm:text-[11px]"
        :class="envelopeFlipped
          ? 'border-brand-text bg-brand-soft text-brand-text'
          : 'border-border-strong bg-surface text-fg-muted hover:border-brand-text hover:text-brand-text'"
        :aria-pressed="envelopeFlipped"
        :title="$t('Girar el recorte 180°')"
        :aria-label="$t('Girar 180°')"
        @click="envelopeFlipped = !envelopeFlipped"
      >
        <RotateCw :size="12" /> {{ $t('Girar') }}
      </button>
    </div>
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
          <button class="min-h-11 min-w-20 rounded-md px-2 tabular-nums hover:bg-white/15" @click="resetView">{{ $t('Ajustar') }} {{ +view.s.toFixed(1) }}×</button>
          <button class="grid size-11 place-items-center rounded-md enabled:hover:bg-white/15 disabled:opacity-40" :disabled="view.s >= MAX_SCALE" :aria-label="$t('Ampliar')" @click="zoomBy(1.5)"><Plus /></button>
          <button class="grid size-11 place-items-center rounded-md enabled:hover:bg-white/15" :aria-label="$t('Cerrar')" @click="dialog?.close()"><X /></button>
        </div>
      </div>
      <div ref="frame" class="min-h-0 flex-1 touch-none overflow-hidden overscroll-contain select-none"
        :class="view.s > 1 ? (dragging ? 'cursor-grabbing' : 'cursor-grab') : ''"
        @wheel.prevent="onWheel" @dblclick="doubleClick" @pointerdown.prevent="down" @pointermove="move"
        @pointerup="up" @pointercancel="up" @lostpointercapture="up">
        <div :key="photoKey" v-photo="panel" class="photo h-full origin-top-left"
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
.envelope-canvas {
  width: min(100%, calc(7rem * var(--crop-aspect, 1)));
  max-height: 7rem;
}
@media (min-width: 640px) {
  .envelope-canvas {
    width: min(100cqw, calc(100cqh * var(--crop-aspect, 1)));
    max-height: none;
  }
}
.photo-tile {
  transition: border-color 140ms ease, transform 140ms ease, box-shadow 140ms ease;
}
@media (hover: hover) {
  .photo-tile:hover {
    border-color: var(--brand-text);
    transform: translateY(-1px);
    box-shadow: 0 3px 10px -4px rgb(0 0 0 / 0.18);
  }
  .envelope-tile:has([data-envelope-open]:hover) [data-envelope-flip] {
    transform: translateY(-1px);
  }
}
.photo-tile:active {
  transform: translateY(1px) scale(0.995);
}
.envelope-tile:has([data-envelope-open]:active) [data-envelope-flip] {
  transform: translateY(1px);
}
.photo :deep(img),
.photo :deep(canvas) {
  position: static !important;
  width: 100% !important;
  height: 100% !important;
  max-height: none;
  object-fit: contain;
  pointer-events: none;
}
</style>
