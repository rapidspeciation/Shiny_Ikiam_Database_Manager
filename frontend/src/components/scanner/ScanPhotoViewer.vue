<script setup lang="ts">
import { computed, ref, shallowRef, watch } from 'vue'
import { ChevronLeft, ChevronRight, Maximize, Minus, Plus, Square, SquareCheck, X } from 'lucide-vue-next'
import type { ScanPhoto } from '../../composables/scanPhotos'
import { useLightbox } from '../../composables/useLightbox'
import { usePhotoZoom } from '../../composables/usePhotoZoom'
import { isRelative } from '../../lib/scan/rackEdit'
import type { FrameBox } from '../../lib/scan/live'
import type { LookupState, ScanSection } from '../../lib/scan/types'
import { t } from '../../lib/i18n'

/**
 * A photo the section was read from, full screen, with a box on every code found in it: a tube's in green with its
 * well (dotted when it was read in a photo before and not in this one), A1's in violet, the rack's own code in cyan,
 * one seen and not read in amber. The wells are those of the section now, so a rack turned 180° shows A1 at its other
 * corner. Boxes and photo share one zoomed layer.
 */
const props = defineProps<{ photos: readonly ScanPhoto[]; section: ScanSection; states: ReadonlyMap<string, LookupState> }>()
/** The photo on screen: by its ID, as those before it can go while it is open. */
const activePhotoId = defineModel<number>('activePhotoId', { required: true })
/** `lookup`: a tube pressed that is not in the scan, so nothing has asked the workbook for it. */
const emit = defineEmits<{ close: []; lookup: [id: string] }>()

const at = computed(() => Math.max(0, props.photos.findIndex(p => p.id === activePhotoId.value)))
const photo = computed(() => props.photos[at.value])
const step = (d: number) => void (activePhotoId.value = props.photos[(at.value + d + props.photos.length) % props.photos.length]!.id)
const boxesShown = ref(true)
/** Shallow: it is compared with the photo's own boxes. */
const picked = shallowRef<FrameBox | null>(null)

const root = ref<HTMLElement | null>(null)
const frame = ref<HTMLElement | null>(null)
const closeButton = ref<HTMLElement | null>(null)
const { view, zoomed, size, reset, zoomBy, gestures } = usePhotoZoom(frame, { tap, swipe: step })
useLightbox(root, {
  focus: closeButton,
  close: () => emit('close'),
  key: e => {
    if (e.key === 'ArrowRight') step(1)
    else if (e.key === 'ArrowLeft') step(-1)
    else if (e.key === '+' || e.key === '=') zoomBy(1.5)
    else if (e.key === '-') zoomBy(1 / 1.5)
    else if (e.key === '0') reset()
  },
})
watch(photo, () => {
  reset()
  picked.value = null
})
watch(boxesShown, () => (picked.value = null))

// ---------------------------------------------------------------- what each box is
/** Each tube's place in the section as it is now; none while the rack's wells are not known. */
const places = computed(() => {
  const s = props.section
  if (s.kind === 'list') return new Map(s.items.flatMap((item, k) => ('id' in item ? [[item.id, String(k + 1)] as const] : [])))
  return new Map(isRelative(s) ? [] : Object.entries(s.cells).flatMap(([well, cell]) => (cell.id ? [[cell.id, well] as const] : [])))
})
const placeOf = (b: FrameBox) => (b.status === 'solved' && b.id ? (places.value.get(b.id) ?? '') : '')
const isA1 = (b: FrameBox) => props.section.kind === 'rack' && placeOf(b) === 'A1'
const boxes = computed(() => photo.value?.boxes ?? [])
const plain = computed(() => boxes.value.filter(b => b.status !== 'rack' && !isA1(b)))
/** The rack's code and A1: drawn over the rest, each with its label outside the rack. */
const marked = computed(() =>
  boxes.value.filter(b => b.status === 'rack' || isA1(b)).map(b => {
    const s = props.section
    const beside = s.kind === 'rack' && s.codeSeen && s.rackId === b.id && !isRelative(s) ? s.codeBeside : undefined
    const text = b.status !== 'rack' ? 'A1' : beside ? `${b.id} · → ${beside}` : (b.id ?? '')
    return { box: b, kind: b.status === 'rack' ? 'rack' : 'a1', text, ...labelAt(b, text) }
  }),
)

// ---------------------------------------------------------------- sizes: photo pixels and screen pixels
/** How large the whole photo is drawn in the frame, and where it starts there. */
const fit = computed(() => {
  const { frameWidth: fw, frameHeight: fh } = photo.value ?? { frameWidth: 1, frameHeight: 1 }
  const k = Math.min(size.value.w / fw, size.value.h / fh)
  return { k, x: (size.value.w - fw * k) / 2, y: (size.value.h - fh * k) / 2 }
})
/** A screen pixel in photo pixels, at the zoom there is: lines and labels keep their thickness. */
const px = computed(() => 1 / (fit.value.k * view.value.s))
/** A well's letters: half its box, but never too small to read nor larger than the page's text. */
const lettersOf = (b: FrameBox) => Math.min(px.value * 14, Math.max(b.h * 0.5, Math.min(px.value * 9, b.h * 0.95)))
/** A label's plate: above or below its box, on the side away from the tubes (over the black round the photo too). */
function labelAt(b: FrameBox, text: string) {
  const font = px.value * 13
  const [w, h] = [text.length * font * 0.62 + font, font * 1.5]
  const tubes = boxes.value.filter(o => o.status === 'solved')
  const middle = tubes.reduce((sum, o) => sum + o.y, 0) / (tubes.length || 1)
  const gap = px.value * 4
  const [above, below] = [b.y - gap - h, b.y + b.h + gap]
  const { frameWidth, frameHeight } = photo.value!
  const band = fit.value.y / fit.value.k
  const down = (b.y > middle && below + h <= frameHeight + band) || above < -band
  return { font, w, h, y: down ? below : above, x: Math.max(0, Math.min(frameWidth - w, b.x + b.w / 2 - w / 2)) }
}

const pointsOf = (quad: NonNullable<FrameBox['quad']>) => quad.map(([x, y]) => `${x.toFixed(1)},${y.toFixed(1)}`).join(' ')

/** Distance from point (px, py) to a convex/simple 4-corner polygon (0 when inside). */
function distToQuad(px: number, py: number, q: NonNullable<FrameBox['quad']>): number {
  let inside = false
  let best = Infinity
  for (let i = 0, j = q.length - 1; i < q.length; j = i++) {
    const [xi, yi] = q[i]!
    const [xj, yj] = q[j]!
    if ((yi > py) !== (yj > py) && px < ((xj - xi) * (py - yi)) / (yj - yi) + xi) inside = !inside
    const dx = xj - xi
    const dy = yj - yi
    const len2 = dx * dx + dy * dy
    const t = len2 > 0 ? Math.max(0, Math.min(1, ((px - xi) * dx + (py - yi) * dy) / len2)) : 0
    best = Math.min(best, Math.hypot(px - (xi + t * dx), py - (yi + t * dy)))
  }
  return inside ? 0 : best
}

/** The box under a finger, or the nearest one a fingertip away. */
function tap(x: number, y: number) {
  if (!boxesShown.value) return
  const [u, v] = [(x - view.value.x) / view.value.s, (y - view.value.y) / view.value.s]
  const [bx, by] = [(u - fit.value.x) / fit.value.k, (v - fit.value.y) / fit.value.k]
  const away = (b: FrameBox) => (b.quad ? distToQuad(bx, by, b.quad) : Math.hypot(Math.max(b.x - bx, 0, bx - b.x - b.w), Math.max(b.y - by, 0, by - b.y - b.h)))
  const near = boxes.value.map(b => ({ b, d: away(b) })).sort((p, q) => p.d - q.d)[0]
  const b = near && near.d <= px.value * 16 ? near.b : null
  picked.value = b
  if (b?.status === 'solved' && b.id && !props.states.has(b.id)) emit('lookup', b.id)
}

const info = computed(() => {
  const b = picked.value
  if (!b) return null
  if (b.status === 'unread') return { place: '', id: '', about: t('Visto, sin leer (brillo o desenfoque)'), species: '' }
  if (b.status === 'rack') {
    const beside = marked.value.find(m => m.box === b)?.text.split('→ ')[1]
    return { place: 'Rack', id: b.id, about: beside ? t('Código junto a {well}', { well: beside }) : t('Código del rack'), species: '' }
  }
  const s = props.states.get(b.id!)
  const row = s?.rows[0]
  const about = !s || s.status === 'pending' ? t('Buscando en el libro…')
    : s.status === 'offline_unchecked' ? t('Sin comprobar (sin conexión)')
    : !row ? t('Sin fila en el libro')
    : [row.cam_id, row.insectary_id && `${t('Insectario')} ${row.insectary_id}`].filter(Boolean).join(' · ')
  return { place: placeOf(b), id: b.id, about: b.cached ? `${about} · ${t('Confirmado en una foto anterior, no leído en esta')}` : about, species: row?.species ?? '' }
})
/** The box pressed is in the lower part of the screen: what it is goes to the top, off its row. */
const infoOnTop = computed(() => {
  const b = picked.value
  return !!b && fit.value.y * view.value.s + view.value.y + (b.y + b.h) / px.value > size.value.h * 0.75
})
const summary = computed(() => {
  const n = (status: FrameBox['status']) => boxes.value.filter(b => b.status === status && !b.cached).length
  return t('{solved} tubos leídos, {unread} sin leer', { solved: n('solved'), unread: n('unread') })
})
const legend = computed(() => [
  { key: 'solved', label: t('Tubos') },
  ...(boxes.value.some(b => b.cached) ? [{ key: 'cached', label: t('Leídos antes') }] : []),
  { key: 'unread', label: t('Sin leer') },
  ...(props.section.kind === 'rack' ? [{ key: 'rack', label: t('Código del rack') }, { key: 'a1', label: 'A1' }] : []),
])
</script>

<template>
  <Teleport to="body">
    <div v-if="photo" ref="root" class="fixed inset-0 z-[60] flex flex-col bg-black text-white" role="dialog" aria-modal="true" :aria-label="$t('Foto {n} de {total}', { n: at + 1, total: photos.length })" data-scan-viewer>
      <div class="flex items-center gap-2 px-2 py-1.5">
        <span class="flex-1 px-2 text-sm text-white/85 tabular-nums" data-viewer-count>{{ $t('Foto {n} de {total}', { n: at + 1, total: photos.length }) }}</span>
        <button type="button" class="toggle" :class="{ 'is-on': boxesShown }" :aria-pressed="boxesShown" data-toggle-boxes @click="boxesShown = !boxesShown">
          <component :is="boxesShown ? SquareCheck : Square" :size="18" /> {{ $t('Mostrar cuadros') }}
        </button>
        <button ref="closeButton" type="button" class="round" :aria-label="$t('Cerrar')" data-viewer-close @click="emit('close')"><X :size="24" /></button>
      </div>

      <div ref="frame" class="photo relative min-h-0 flex-1 overflow-hidden select-none" :class="zoomed ? 'cursor-grab' : 'cursor-zoom-in'" data-viewer-frame v-on="gestures">
        <div class="absolute inset-0 origin-top-left" :style="{ transform: `translate(${view.x}px, ${view.y}px) scale(${view.s})` }" :data-scale="view.s.toFixed(2)" data-viewer-layer>
          <img :key="photo.id" :src="photo.url" alt="" class="absolute inset-0 size-full object-contain" draggable="false" />
          <svg v-if="boxesShown" class="absolute inset-0 size-full overflow-visible" :viewBox="`0 0 ${photo.frameWidth} ${photo.frameHeight}`" :style="{ '--px': px }" role="img" :aria-label="summary" data-boxes>
            <g v-for="(b, k) in plain" :key="k" :class="['box', `is-${b.status}`, { 'is-picked': picked === b, 'is-cached': b.cached }]" :data-box="b.status" :data-id="b.id">
              <polygon v-if="b.quad" :points="pointsOf(b.quad)" />
              <rect v-else :x="b.x" :y="b.y" :width="b.w" :height="b.h" />
              <text v-if="placeOf(b)" :x="b.x + b.w / 2" :y="b.y - lettersOf(b) * 0.3" :font-size="lettersOf(b)" text-anchor="middle">{{ placeOf(b) }}</text>
            </g>
            <g v-for="m in marked" :key="m.kind + m.text" :class="['box', `is-${m.kind}`, { 'is-picked': picked === m.box, 'is-cached': m.box.cached }]" :data-box="m.kind" :data-id="m.box.id">
              <polygon v-if="m.box.quad" :points="pointsOf(m.box.quad)" />
              <rect v-else :x="m.box.x" :y="m.box.y" :width="m.box.w" :height="m.box.h" />
              <rect class="plate" :x="m.x" :y="m.y" :width="m.w" :height="m.h" :rx="m.h / 4" />
              <text class="on-plate" :x="m.x + m.w / 2" :y="m.y + m.h * 0.7" :font-size="m.font" text-anchor="middle">{{ m.text }}</text>
            </g>
          </svg>
        </div>
        <div v-if="info" class="info" :class="{ 'is-top': infoOnTop }" role="status" data-over-photo data-photo-info>
          <strong v-if="info.place" class="rounded-md bg-white px-2 py-0.5 text-base">{{ info.place }}</strong>
          <span class="min-w-0">
            <span v-if="info.id" class="mr-2 font-mono text-base font-semibold">{{ info.id }}</span><i v-if="info.species" class="text-base">{{ info.species }}</i>
            <span class="block text-sm text-white/85">{{ info.about }}</span>
          </span>
        </div>
      </div>

      <div class="flex flex-wrap items-center justify-between gap-x-4 gap-y-1.5 px-3 pt-2 pb-[max(0.5rem,env(safe-area-inset-bottom))]">
        <ul class="flex flex-wrap items-center gap-x-3.5 gap-y-1 text-[13px] text-white/90" :class="{ 'opacity-40': !boxesShown }" data-legend>
          <li v-for="l in legend" :key="l.key" class="flex items-center gap-1.5"><span class="key" :class="`is-${l.key}`" />{{ l.label }}</li>
        </ul>
        <div class="flex flex-1 items-center justify-end gap-1.5">
          <template v-if="photos.length > 1">
            <button type="button" class="round" :aria-label="$t('Foto anterior')" data-viewer-prev @click="step(-1)"><ChevronLeft :size="24" /></button>
            <button type="button" class="round mr-auto sm:mr-3" :aria-label="$t('Foto siguiente')" data-viewer-next @click="step(1)"><ChevronRight :size="24" /></button>
          </template>
          <button type="button" class="round" :aria-label="$t('Alejar')" :disabled="!zoomed" data-zoom-out @click="zoomBy(1 / 1.5)"><Minus :size="22" /></button>
          <button type="button" class="round" :aria-label="$t('Ver la foto entera')" :title="$t('Ver la foto entera')" :disabled="!zoomed" data-zoom-reset @click="reset()"><Maximize :size="20" /></button>
          <button type="button" class="round" :aria-label="$t('Acercar')" data-zoom-in @click="zoomBy(1.5)"><Plus :size="22" /></button>
        </div>
      </div>
    </div>
  </Teleport>
</template>

<style scoped src="./scanViewer.css"></style>
