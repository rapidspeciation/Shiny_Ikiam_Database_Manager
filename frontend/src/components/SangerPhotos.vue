<script setup lang="ts">
import { nextTick, ref, watch, type ObjectDirective } from 'vue'
import { Expand, X, ZoomIn, ZoomOut } from 'lucide-vue-next'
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
const side = ref<Side>('d')
const panels = { ...sides, label: 'Etiqueta' }
type Panel = keyof typeof panels
const panel = ref<Panel>('d')
const fittedWidth = ref('')
const zoom = ref(false)
const opened = ref(false)
// The label is part of the full dorsal photograph, not a third file.
const detail = ref(false)
function show(key: Panel) {
  if (!opened.value || panel.value !== key) fittedWidth.value = ''
  opened.value = true
  panel.value = key
  side.value = key === 'label' ? 'd' : key
  detail.value = key !== 'label' && !!props.views[side.value]
  zoom.value = detail.value
  if (!dialog.value?.open) dialog.value?.showModal()
}
defineExpose({ open: () => show('d') })
function onKey(e: KeyboardEvent) {
  if (!dialog.value?.open || e.ctrlKey || e.metaKey || e.shiftKey || e.altKey || e.isComposing) return
  const key = e.key.toLowerCase()
  const order = Object.keys(panels) as Panel[]
  if (key === 'arrowleft' || key === 'arrowright') {
    show(order[(order.indexOf(panel.value) + (key === 'arrowleft' ? -1 : 1) + order.length) % order.length])
  } else if (key === 'escape' || key === ' ' || key === 'z') {
    if (!e.repeat) dialog.value?.close()
  } else return
  e.preventDefault()
  e.stopPropagation()
}
async function focusPhoto(event: Event) {
  const box = props.views[side.value]
  const el = frame.value
  if (!el) return
  if (!detail.value || !box) { el.scrollTo(0, 0); return }
  const img = event.target as HTMLImageElement
  // Fit both axes of the wing crop in the viewport, including on wide monitors.
  const width = Math.min(el.clientWidth / (box[2] - box[0]),
    el.clientHeight * img.naturalWidth / img.naturalHeight / (box[3] - box[1]))
  fittedWidth.value = width + 'px'
  await nextTick()
  el.scrollTo(el.scrollWidth * (box[0] + box[2]) / 2 - el.clientWidth / 2,
    el.scrollHeight * (box[1] + box[3]) / 2 - el.clientHeight / 2)
}
function photoWidth() {
  const box = props.views[side.value]
  if (detail.value && box) return fittedWidth.value || 100 / (box[2] - box[0]) + '%'
  return zoom.value ? 'max(150%, 1400px)' : '100%'
}
async function toggleZoom(e?: MouseEvent) {
  detail.value = false
  const el = frame.value!
  const bounds = (e?.currentTarget as HTMLElement | undefined)?.getBoundingClientRect()
  const x = bounds && e?.detail ? (e.clientX - bounds.left) / bounds.width : .5
  const y = bounds && e?.detail ? (e.clientY - bounds.top) / bounds.height : .5
  zoom.value = !zoom.value
  await nextTick()
  el.scrollTo(el.scrollWidth * x - el.clientWidth / 2, el.scrollHeight * y - el.clientHeight / 2)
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
  <dialog ref="dialog" class="m-auto h-dvh max-h-none w-screen max-w-none bg-black p-0 text-white backdrop:bg-black/90" :aria-label="cam" @keydown="onKey" @close="opened = false; dialog?.blur()">
    <div v-if="opened" class="flex h-full flex-col">
      <div class="flex flex-wrap items-center justify-center gap-1 p-1 text-sm">
        <strong class="mr-auto px-1 text-xs sm:text-base">{{ cam }}</strong>
        <button v-for="(name,key) in panels" :key="key" :aria-pressed="panel === key" class="min-h-11 rounded-md px-2 aria-pressed:bg-white aria-pressed:text-black" @click="show(key)">{{ $t(name) }}</button>
        <button class="grid size-11 place-items-center" :aria-label="zoom ? $t('Reducir') : $t('Ampliar')" @click="toggleZoom()"><ZoomOut v-if="zoom"/><ZoomIn v-else/></button>
        <button class="grid size-11 place-items-center" :aria-label="$t('Cerrar')" @click="dialog?.close()"><X /></button>
      </div>
      <div ref="frame" class="min-h-0 flex-1 overflow-auto overscroll-contain">
        <button class="mx-auto flex min-h-full items-center justify-center" :style="{ width: photoWidth() }" :class="zoom ? 'cursor-zoom-out' : 'h-full cursor-zoom-in'" @click="toggleZoom">
          <img :key="panel" @load="focusPhoto" :src="source(side)" :alt="cam + ' · ' + $t(sides[side])" class="w-full object-contain" :class="zoom ? 'h-auto' : 'h-full'"/>
        </button>
      </div>
    </div>
  </dialog>
</template>

<style scoped>
/* Preserve the original proportions even when a wide wing pair hits the column edge. */
.wing-frame {
  width: min(100cqw, calc(100cqh * var(--crop-aspect)));
}
</style>
