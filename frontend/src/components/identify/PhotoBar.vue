<script setup lang="ts">
/**
 * The top of Identificar (as the Wings Gallery's AI Identifier): the photos of this visit as thumbnails (tap one to
 * see its result again), «Añadir fotos» (the phone's chooser, several at once), the camera, and «Borrar fotos». With
 * no photo yet, the same box is the start: take or choose a photo, paste or drop one. The view keeps the photos and
 * the file inputs; this only shows them and says what was tapped.
 *
 * Layout (4 Dec 2026, ui-loop: Franz found the strip «a very small space» on his phone): on a phone the thumbnails get
 * the whole width of the box, the buttons a row of their own under a hairline (five 48 px photos in sight at 360 px, and
 * the same two rows from the first photo, so nothing jumps when the second comes); from `sm` up, one row, the strip
 * taking the room the buttons leave. The strip is a ScrollRow: the photo shown is scrolled into sight, a hidden edge
 * fades and a › button beside it (as Monitoreo's tabs, never over a photo) says more photos wait to the right and scrolls on; it
 * shows only when the photos do not fit the room without it, and at the strip's end it stays, greyed and inert. The thumbnails are only taps that choose: the
 * shown photo is removed with its own 44 px button in the buttons' row (an × over the thumbnail caught taps meant for
 * the photo), and only with two photos or more (with one, «Borrar fotos» already does it).
 */
import { computed, nextTick, onBeforeUnmount, onMounted, ref, watch } from 'vue'
import { Camera, Check, ChevronRight, ImageMinus, ImagePlus, LoaderCircle, X } from 'lucide-vue-next'
import PhotoThumb from './PhotoThumb.vue'
import ScrollRow from '../ScrollRow.vue'
import type { MoreSide } from '../../lib/scrollRow'

const props = defineProps<{
  shots: { at: string; thumb: string }[]
  current: string | null
  /** What is happening now (preparing, sending, analysing), or null. */
  busy: string | null
  cancellable?: boolean
  hint?: string | null
  disabled: boolean
  /** Paste and drop work here (a mouse and keyboard): the start says so. */
  pasteKeys: string | null
}>()
defineEmits<{ select: [at: string]; remove: [at: string]; files: []; camera: []; clear: []; cancel: [] }>()

const stripRow = ref<InstanceType<typeof ScrollRow>>()
const stripMore = ref<MoreSide>('none')
const stripWrap = ref<HTMLElement>()
/**
 * The › is there whenever the thumbnails are wider than the whole room beside it would give them (measured without
 * the ›, so the cue never makes its own overflow: six photos at 390 px fit whether the count starts at six or falls to
 * six). It stays in place at the end of the strip, only inert, so the strip never widens under the finger and a
 * keyboard user keeps focus on it.
 */
const needsMoreNav = ref(false)
const canScrollMore = computed(() => stripMore.value === 'end' || stripMore.value === 'both')
function measureNav() {
  const strip = stripRow.value?.$el as HTMLElement | undefined
  const wrap = stripWrap.value
  needsMoreNav.value = !!strip && !!wrap && strip.scrollWidth > wrap.clientWidth + 1
}
function onMore(side: MoreSide) {
  stripMore.value = side
  measureNav()
}
let navObserver: ResizeObserver | null = null
function observeNav() {
  navObserver?.disconnect()
  navObserver = null
  if (typeof ResizeObserver === 'undefined') return
  const strip = stripRow.value?.$el as HTMLElement | undefined
  if (!strip && !stripWrap.value) return
  navObserver = new ResizeObserver(measureNav)
  if (stripWrap.value) navObserver.observe(stripWrap.value)
  if (strip) navObserver.observe(strip)
}
onMounted(() => {
  observeNav()
  measureNav()
})
onBeforeUnmount(() => navObserver?.disconnect())
watch(
  () => props.shots.length,
  () =>
    nextTick(() => {
      observeNav()
      measureNav()
    }),
)
</script>

<template>
  <section class="rounded-lg border border-border bg-surface p-2" data-testid="photo-bar" :aria-label="$t('Sus fotos')">
    <div v-if="shots.length" class="flex flex-col sm:flex-row sm:items-center sm:gap-2">
      <!-- the thumbnails: the box's whole width on a phone, the room the buttons leave from sm up; the padding keeps the
           selected photo's ring and the focus outline inside the scrolling row -->
      <div ref="stripWrap" class="flex min-w-0 items-center gap-1 sm:flex-1">
        <ScrollRow
          ref="stripRow"
          :active="current"
          class="flex min-w-0 flex-1 items-center gap-2 p-0.5 sm:py-1 [&_.thumb:focus-visible]:outline-offset-0"
          data-testid="photo-bar-thumbs"
          @more="onMore"
        >
          <span v-for="(s, i) in shots" :key="s.at" class="shrink-0" :data-active="s.at === current ? '' : undefined">
            <PhotoThumb :src="s.thumb" :size="48" :selected="s.at === current" :label="$t('Foto {n}', { n: i + 1 })" @select="$emit('select', s.at)" />
          </span>
        </ScrollRow>
        <!-- beside the strip, never over it: every photo pixel in sight stays a tap on that photo; at the strip's end it
             keeps its place, greyed and inert (aria-disabled, not disabled, so keyboard focus stays on it) -->
        <button
          v-if="needsMoreNav"
          type="button"
          class="btn-ghost size-11 shrink-0 sm:size-12"
          :class="canScrollMore ? 'text-fg-muted' : 'cursor-default opacity-35 hover:bg-transparent'"
          :aria-label="$t('Más fotos')"
          :title="$t('Más fotos')"
          :aria-disabled="!canScrollMore ? 'true' : undefined"
          data-testid="photo-bar-more"
          @click="canScrollMore && stripRow?.scrollOn()"
        >
          <ChevronRight :size="20" />
        </button>
      </div>
      <!-- the buttons: their own row under a hairline on a phone, at the end of the one row from sm up -->
      <div class="mt-1 flex items-center gap-1.5 border-t border-border pt-1.5 sm:mt-0 sm:shrink-0 sm:gap-2 sm:border-t-0 sm:pt-0">
        <button class="btn min-h-11 shrink-0 border-brand px-2.5 text-brand-text sm:min-h-12" :disabled="disabled" data-testid="add-photos" @click="$emit('files')">
          <ImagePlus :size="18" />{{ $t('Añadir fotos') }}
        </button>
        <button class="btn size-11 shrink-0 px-0 sm:size-12" :disabled="disabled" :aria-label="$t('Tomar foto')" data-testid="take-photo" @click="$emit('camera')">
          <Camera :size="20" />
        </button>
        <!-- the photo shown off the strip (Mis identificaciones keeps it); with one photo «Borrar fotos» does the same -->
        <button
          v-if="current && shots.length > 1"
          class="btn size-11 shrink-0 px-0 sm:size-12"
          :disabled="disabled"
          :aria-label="$t('Quitar esta foto')"
          :title="$t('Quitar esta foto')"
          data-testid="remove-photo"
          @click="$emit('remove', current)"
        >
          <ImageMinus :size="18" />
        </button>
        <span v-if="busy && !cancellable" class="hidden shrink-0 items-center gap-1 text-sm text-fg-muted sm:flex" role="status"><LoaderCircle :size="16" class="animate-spin" />{{ busy }}</span>
        <span v-else-if="current && !busy" class="hidden shrink-0 items-center gap-1 text-sm text-success-text sm:flex"><Check :size="16" />{{ $t('Identificada') }}</span>
        <button
          class="ml-auto flex min-h-11 shrink-0 items-center gap-1 rounded-md px-1.5 sm:min-h-12 text-sm font-medium text-brand-text underline-offset-2 hover:underline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-focus"
          data-testid="clear-photos"
          @click="$emit('clear')"
        >
          <X :size="16" /><span class="max-[389px]:hidden">{{ $t('Borrar fotos') }}</span><span class="hidden max-[389px]:inline">{{ $t('Borrar') }}</span>
        </button>
      </div>
      <p v-if="busy && !cancellable" class="mt-1 flex items-center gap-1 px-1 text-sm text-fg-muted sm:hidden" role="status"><LoaderCircle :size="16" class="animate-spin" />{{ busy }}</p>
    </div>

    <div v-else class="p-2" data-testid="photo-start">
      <h1 class="text-xl font-semibold">{{ $t('Identificar una mariposa') }}</h1>
      <p class="mt-1 text-sm text-fg-muted">{{ $t('Alas abiertas, de cerca, que la mariposa llene la foto.') }}</p>
      <div class="mt-3 flex flex-wrap gap-2">
        <button class="btn-primary min-h-12 px-5 text-base" :disabled="disabled" data-testid="take-photo" @click="$emit('camera')"><Camera :size="20" />{{ $t('Tomar foto') }}</button>
        <button class="btn min-h-12 border-brand px-5 text-base text-brand-text" :disabled="disabled" data-testid="add-photos" @click="$emit('files')"><ImagePlus :size="20" />{{ $t('Añadir fotos') }}</button>
      </div>
      <p v-if="pasteKeys" class="mt-2 text-sm text-fg-subtle">{{ $t('También puede pegar una imagen ({keys}) o arrastrarla a la página.', { keys: pasteKeys }) }}</p>
      <p v-if="busy && !cancellable" class="mt-2 flex items-center gap-1 text-sm" role="status"><LoaderCircle :size="16" class="animate-spin" />{{ busy }}</p>
    </div>
    <div v-if="busy && cancellable" class="mt-1 text-sm text-fg-muted" :class="shots.length ? 'px-1' : 'px-2'">
      <div class="flex flex-wrap items-center gap-2">
        <span class="flex items-center gap-1" role="status"><LoaderCircle :size="16" class="shrink-0 animate-spin" />{{ busy }}</span>
        <button type="button" class="btn min-h-11 shrink-0 px-2" data-testid="cancel-online" @click="$emit('cancel')">{{ $t('Cancelar') }}</button>
      </div>
      <p class="hint mt-1 empty:mt-0" role="status">{{ hint }}</p>
    </div>
  </section>
</template>
