<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import {
  CheckCircle2,
  ChevronLeft,
  ChevronRight,
  Info,
  Sparkles,
  ZoomIn,
} from 'lucide-vue-next'
import PhotoViewer, { type ViewerPhoto } from '../identify/PhotoViewer.vue'
import {
  guideImageUrl,
  splitTaxonName,
  type ConfirmarGuide,
  type GuideLocaleCopy,
} from '../../lib/confirmarGuides'
import type { ConfirmarLocale } from '../../lib/confirmarVisualRouter'
import { appRoot } from '../../lib/appRoot'
import { locale, t } from '../../lib/i18n'

export type PreviewLangMode = 'en' | 'es' | 'both'

const LANG_OPTIONS: { id: PreviewLangMode; label: string }[] = [
  { id: 'en', label: 'EN' },
  { id: 'es', label: 'ES' },
  { id: 'both', label: 'EN + ES' },
]

const props = defineProps<{
  guide: ConfirmarGuide
  siblings: ConfirmarGuide[]
  hasPrev: boolean
  hasNext: boolean
}>()

const emit = defineEmits<{
  select: [cardId: string]
  prev: []
  next: []
}>()

const langMode = ref<PreviewLangMode>(locale.value === 'es' ? 'es' : 'en')
const bilingualPlateLang = ref<ConfirmarLocale>(locale.value === 'es' ? 'es' : 'en')

// Follow the header's EN/ES switch whenever the user toggles global language.
watch(locale, next => {
  const mapped: ConfirmarLocale = next === 'es' ? 'es' : 'en'
  if (langMode.value !== 'both') langMode.value = mapped
  bilingualPlateLang.value = mapped
})

const plateLang = computed<ConfirmarLocale>(() =>
  langMode.value === 'both' ? bilingualPlateLang.value : langMode.value,
)

const activeCopy = computed<GuideLocaleCopy>(() => props.guide[plateLang.value])
const groupLabel = computed(() =>
  plateLang.value === 'en' ? props.guide.group_en : props.guide.group_es,
)

const pair = computed(() => {
  const a = splitTaxonName(props.guide.taxon_a)
  const b = splitTaxonName(props.guide.taxon_b)
  return { a, b, byForm: !!a.form && !!b.form && a.species === b.species }
})

const rootHref = appRoot()

const activeAsset = computed(() => props.guide.assets[plateLang.value])
const imageUrl = computed(() => guideImageUrl(props.guide, plateLang.value, rootHref))
const altText = computed(() =>
  t('Guía visual de campo para comparar {a} y {b} ({region})', {
    a: props.guide.taxon_a,
    b: props.guide.taxon_b,
    region: activeCopy.value.region,
  }),
)

const lightboxOpen = ref(false)
const imgLoaded = ref(false)
const imgError = ref(false)
const imgEl = ref<HTMLImageElement | null>(null)

watch(imageUrl, () => {
  imgLoaded.value = false
  imgError.value = false
})
watch(imgEl, el => {
  if (el?.complete && el.naturalWidth > 0) imgLoaded.value = true
})

const viewerPhotos = computed<ViewerPhoto[]>(() => [
  {
    src: imageUrl.value,
    name: `${props.guide.taxon_a} vs. ${props.guide.taxon_b}`,
    caption: t('Guía visual'),
    kicker: [activeCopy.value.region, activeCopy.value.view_badge].filter(Boolean).join(' · ') || undefined,
    credit: '',
    license: '',
    source: null,
  },
])

function openLightbox() {
  if (imgError.value) return
  lightboxOpen.value = true
}

const showRegionDetail = computed(() => {
  const detail = activeCopy.value.region_detail
  return !!detail && detail !== activeCopy.value.region
})

const otherSiblings = computed(() =>
  [...props.siblings].sort((a, b) => a.card_id.localeCompare(b.card_id)),
)

const langsToShow = computed<ConfirmarLocale[]>(() =>
  langMode.value === 'both' ? ['en', 'es'] : [langMode.value],
)

const stepCount = computed(() => props.guide.en.steps.length)
</script>

<template>
  <article class="mx-auto max-w-5xl space-y-4 p-3 sm:p-5 lg:p-6" data-testid="guide-preview-pane" :data-card-id="guide.card_id">
    <!-- Top header card: taxonomy, region, language switcher, taxon heading, regional siblings & actions -->
    <header class="rounded-lg border border-brand/50 bg-surface p-3.5 shadow-xs sm:p-4">
      <div class="flex flex-wrap items-center gap-1.5 text-xs">
        <span class="rounded bg-brand-soft px-2 py-0.5 font-semibold text-brand-text" data-testid="guide-taxonomy-badge">
          {{ groupLabel }}
        </span>
        <span class="rounded bg-stone-200 px-2 py-0.5 font-medium text-fg" data-testid="guide-region-badge">
          {{ activeCopy.region }}
        </span>
        <span v-if="activeCopy.view_badge" class="rounded bg-stone-200 px-2 py-0.5 font-medium text-fg" data-testid="guide-view-badge">
          {{ activeCopy.view_badge }}
        </span>

        <!-- Per-guide EN / ES / Bilingual preview switch -->
        <div
          class="ml-auto inline-flex rounded-md border border-control bg-surface-sunken p-0.5"
          role="group"
          :aria-label="$t('Idioma de la guía')"
          data-testid="guide-lang-switch"
        >
          <button
            v-for="opt in LANG_OPTIONS"
            :key="opt.id"
            type="button"
            :aria-pressed="langMode === opt.id"
            class="rounded px-2 py-0.5 text-xs font-semibold transition-colors"
            :class="
              langMode === opt.id
                ? 'bg-brand text-on-brand shadow-2xs'
                : 'text-fg-muted hover:text-fg'
            "
            :data-testid="`guide-lang-${opt.id}`"
            @click="langMode = opt.id"
          >
            {{ opt.label }}
          </button>
        </div>
      </div>

      <h1
        class="guide-pair-heading mt-2.5 text-lg leading-snug text-fg sm:text-xl"
        :class="{ 'by-form': pair.byForm }"
        data-testid="guide-pair-title"
      >
        <span class="max-sm:block">
          <i class="species">{{ pair.a.species }}</i>
          <template v-if="pair.a.form">{{ ' ' }}<i class="form">{{ pair.a.form }}</i></template>
        </span>
        {{ ' ' }}
        <span class="max-sm:block">
          <span class="text-sm font-normal text-fg-muted">vs.</span>{{ ' ' }}
          <i class="species">{{ pair.b.species }}</i>
          <template v-if="pair.b.form">{{ ' ' }}<i class="form">{{ pair.b.form }}</i></template>
        </span>
      </h1>

      <p v-if="showRegionDetail" class="mt-1 text-sm text-fg-muted" data-testid="guide-region-detail">
        {{ activeCopy.region_detail }}
      </p>

      <!-- Actions row: Enlarge, Switch plate language (in bilingual mode), Other region switcher, Prev/Next -->
      <div class="mt-2.5 flex flex-wrap items-center gap-2 border-t border-border pt-2.5">
        <button
          v-if="!imgError"
          type="button"
          class="btn min-h-9 px-2.5 text-xs font-medium text-brand-text"
          data-testid="guide-zoom-button"
          @click="openLightbox"
        >
          <ZoomIn :size="14" aria-hidden="true" />
          {{ $t('Ampliar la guía') }}
        </button>
        <button
          v-if="langMode === 'both'"
          type="button"
          class="btn min-h-9 px-2.5 text-xs font-medium"
          data-testid="guide-plate-lang-toggle"
          @click="bilingualPlateLang = bilingualPlateLang === 'en' ? 'es' : 'en'"
        >
          {{ bilingualPlateLang === 'en' ? $t('Ver lámina en español') : $t('Ver lámina en inglés') }}
        </button>

        <!-- Other regional guide(s) for this pair (shows only the other region, never repeating the current one) -->
        <div
          v-if="otherSiblings.length > 0"
          class="inline-flex flex-wrap items-center gap-1.5"
          role="group"
          :aria-label="$t('Otra región de este par')"
          data-testid="guide-sibling-switcher"
        >
          <span class="text-xs font-medium text-fg-muted">{{ $t('Otra región de este par') }}:</span>
          <button
            v-for="sib in otherSiblings"
            :key="sib.card_id"
            type="button"
            class="btn min-h-9 px-2.5 text-xs font-medium text-brand-text"
            :data-testid="`guide-sibling-${sib.card_id}`"
            @click="emit('select', sib.card_id)"
          >
            {{ plateLang === 'en' ? sib.en.region : sib.es.region }}
          </button>
        </div>

        <div class="ml-auto inline-flex items-center gap-1">
          <button
            type="button"
            class="btn min-h-9 px-2 text-xs"
            :disabled="!hasPrev"
            :aria-label="$t('Guía anterior')"
            :title="$t('Guía anterior')"
            data-testid="guide-prev-button"
            @click="emit('prev')"
          >
            <ChevronLeft :size="15" aria-hidden="true" />
          </button>
          <button
            type="button"
            class="btn min-h-9 px-2 text-xs"
            :disabled="!hasNext"
            :aria-label="$t('Guía siguiente')"
            :title="$t('Guía siguiente')"
            data-testid="guide-next-button"
            @click="emit('next')"
          >
            <ChevronRight :size="15" aria-hidden="true" />
          </button>
        </div>
      </div>
    </header>

    <!-- Full-width readable visual comparison plate directly below the compact header -->
    <section class="overflow-hidden rounded-lg border border-border-strong bg-surface shadow-xs">
      <button
        v-if="!imgError"
        type="button"
        class="guide-plate-trigger group block w-full bg-surface-sunken text-left sm:p-3"
        :aria-label="$t('Ampliar guía visual')"
        data-testid="guide-plate-trigger"
        @click="openLightbox"
      >
        <span
          class="relative block overflow-hidden bg-surface-sunken sm:rounded-md sm:border sm:border-border-strong"
          :style="{ aspectRatio: `${activeAsset.width} / ${activeAsset.height}` }"
        >
          <span
            v-if="!imgLoaded"
            class="absolute inset-0 grid place-items-center text-sm text-fg-muted"
            role="status"
          >
            {{ $t('Cargando guía…') }}
          </span>
          <img
            ref="imgEl"
            :key="imageUrl"
            :src="imageUrl"
            :alt="altText"
            :width="activeAsset.width"
            :height="activeAsset.height"
            loading="eager"
            decoding="async"
            class="relative block h-auto w-full"
            :class="{ 'opacity-0': !imgLoaded }"
            data-testid="guide-plate-image"
            @load="imgLoaded = true"
            @error="imgError = true"
          />
        </span>
      </button>
      <p v-else class="p-4 text-sm text-fg-muted" role="status" data-testid="guide-plate-error">
        {{ $t('No se pudo cargar la guía visual.') }}
      </p>
    </section>

    <!-- Concise highlighted Field Tip (field-tested improvements, directly above Diagnostic Cues) -->
    <section
      v-if="guide.en.field_tip || guide.es.field_tip"
      class="rounded-lg border border-brand/40 border-l-4 border-l-brand bg-brand-soft/75 px-4 py-3 text-sm text-fg shadow-2xs"
      data-testid="guide-field-tip"
    >
      <div class="space-y-2">
        <div
          v-for="lang in langsToShow"
          :key="`tip:${lang}`"
          class="flex items-start gap-2.5"
        >
          <Sparkles :size="16" class="mt-0.5 shrink-0 text-brand-text" aria-hidden="true" />
          <div class="min-w-0 flex-1">
            <p class="font-semibold leading-snug text-brand-text">
              <span
                v-if="langMode === 'both'"
                class="mr-1.5 inline-block rounded bg-surface px-1 py-0.5 text-[10px] font-bold uppercase tracking-wide text-brand-text"
              >{{ lang }}</span>
              {{ guide[lang].field_tip?.title }}
            </p>
            <p class="mt-1 leading-relaxed text-fg">{{ guide[lang].field_tip?.body }}</p>
          </div>
        </div>
      </div>
    </section>

    <!-- Structured diagnostic cues (numbered steps matching the visual plate) -->
    <section class="space-y-3" data-testid="guide-diagnostic-steps">
      <h2 class="text-sm font-semibold uppercase tracking-wide text-fg-muted">
        {{ $t('Rasgos diagnósticos') }}
      </h2>

      <ol class="space-y-3">
        <li
          v-for="stepIdx in stepCount"
          :key="`${guide.card_id}:step:${stepIdx}`"
          class="overflow-hidden rounded-lg border border-border-strong bg-surface shadow-2xs"
          :data-testid="`guide-step-${stepIdx}`"
        >
          <!-- Step header -->
          <div class="border-b border-border bg-surface-sunken/60 px-3.5 py-2.5">
            <div class="flex flex-wrap items-center gap-2">
              <span class="inline-flex size-6 shrink-0 items-center justify-center rounded-full bg-brand text-xs font-semibold text-on-brand">
                {{ stepIdx }}
              </span>
              <div class="min-w-0 flex-1 space-y-0.5">
                <p
                  v-for="lang in langsToShow"
                  :key="`title:${stepIdx}:${lang}`"
                  class="text-sm font-semibold leading-snug text-fg"
                >
                  <span
                    v-if="langMode === 'both'"
                    class="mr-1.5 inline-block rounded bg-stone-200 px-1 py-0.5 text-[10px] font-bold uppercase text-fg-muted"
                  >{{ lang }}</span>
                  {{ guide[lang].steps[stepIdx - 1]?.title }}
                </p>
              </div>
              <span
                v-if="guide[plateLang].steps[stepIdx - 1]?.view"
                class="shrink-0 rounded bg-stone-200 px-2 py-0.5 text-xs font-medium text-fg-muted"
              >
                {{ guide[plateLang].steps[stepIdx - 1]?.view }}
              </span>
            </div>

            <div
              v-if="guide[plateLang].steps[stepIdx - 1]?.caution"
              class="mt-2 flex items-start gap-1.5 rounded bg-cell-pending px-2.5 py-1.5 text-xs font-medium text-pending-text"
            >
              <Info :size="14" class="mt-0.5 shrink-0" aria-hidden="true" />
              <div class="space-y-0.5">
                <p v-for="lang in langsToShow" :key="`caution:${stepIdx}:${lang}`">
                  <span v-if="langMode === 'both'" class="mr-1 font-bold uppercase">{{ lang }}:</span>
                  {{ guide[lang].steps[stepIdx - 1]?.caution }}
                </p>
              </div>
            </div>
          </div>

          <!-- Side A vs Side B boxed comparison -->
          <div class="grid grid-cols-1 divide-y divide-border sm:grid-cols-2 sm:divide-x sm:divide-y-0">
            <div class="p-3.5">
              <p class="flex items-center gap-1.5 text-xs font-semibold text-brand-text">
                <CheckCircle2 :size="14" class="shrink-0" aria-hidden="true" />
                <i>{{ guide.taxon_a }}</i>
              </p>
              <div class="mt-1.5 space-y-1.5 text-sm leading-relaxed text-fg">
                <p v-for="lang in langsToShow" :key="`a:${stepIdx}:${lang}`">
                  <span
                    v-if="langMode === 'both'"
                    class="mr-1.5 inline-block rounded bg-brand-soft px-1 py-0.5 text-[10px] font-bold uppercase text-brand-text"
                  >{{ lang }}</span>
                  {{ guide[lang].steps[stepIdx - 1]?.side_a }}
                </p>
              </div>
            </div>

            <div class="p-3.5">
              <p class="flex items-center gap-1.5 text-xs font-semibold text-pending-text">
                <CheckCircle2 :size="14" class="shrink-0" aria-hidden="true" />
                <i>{{ guide.taxon_b }}</i>
              </p>
              <div class="mt-1.5 space-y-1.5 text-sm leading-relaxed text-fg">
                <p v-for="lang in langsToShow" :key="`b:${stepIdx}:${lang}`">
                  <span
                    v-if="langMode === 'both'"
                    class="mr-1.5 inline-block rounded bg-cell-pending px-1 py-0.5 text-[10px] font-bold uppercase text-pending-text"
                  >{{ lang }}</span>
                  {{ guide[lang].steps[stepIdx - 1]?.side_b }}
                </p>
              </div>
            </div>
          </div>
        </li>
      </ol>
    </section>

    <!-- Field note box -->
    <section
      v-if="guide.en.field_note || guide.es.field_note"
      class="rounded-lg border border-pending-edge/60 bg-cell-pending px-4 py-3 text-sm text-fg"
      data-testid="guide-field-note"
    >
      <div class="space-y-2.5">
        <div
          v-for="lang in langsToShow"
          :key="`note:${lang}`"
          class="flex items-start gap-2.5"
        >
          <Info :size="16" class="mt-0.5 shrink-0 text-pending-text" aria-hidden="true" />
          <div class="min-w-0 flex-1">
            <p class="font-semibold leading-snug text-pending-text">
              <span
                v-if="langMode === 'both'"
                class="mr-1.5 inline-block rounded bg-surface px-1 py-0.5 text-[10px] font-bold uppercase text-pending-text"
              >{{ lang }}</span>
              {{ guide[lang].field_note?.title || $t('Nota de campo') }}
            </p>
            <p class="mt-1 leading-relaxed text-fg">{{ guide[lang].field_note?.body }}</p>
          </div>
        </div>
      </div>
    </section>

    <PhotoViewer
      v-if="lightboxOpen && viewerPhotos.length"
      :photos="viewerPhotos"
      :start="0"
      back
      @close="lightboxOpen = false"
    />
  </article>
</template>

<style scoped>
.guide-pair-heading .species {
  font-weight: 600;
}
.guide-pair-heading .form {
  font-weight: 400;
}
.guide-pair-heading.by-form .species {
  font-weight: 400;
}
.guide-pair-heading.by-form .form {
  font-weight: 600;
}
.guide-plate-trigger {
  cursor: zoom-in;
}
.guide-plate-trigger img {
  transition:
    transform 160ms ease,
    opacity 160ms ease;
}
@media (hover: hover) {
  .guide-plate-trigger:hover img {
    transform: scale(1.015);
  }
}
.guide-plate-trigger:focus-visible {
  outline: 2px solid var(--focus);
  outline-offset: -2px;
}
@media (prefers-reduced-motion: reduce) {
  .guide-plate-trigger img {
    transition: none;
    transform: none;
  }
}
</style>
