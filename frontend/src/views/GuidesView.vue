<script setup lang="ts">
import { computed, onBeforeUnmount, onMounted, ref, watch } from 'vue'
import { useRoute, useRouter } from 'vue-router'
import { BookOpen, Camera, ChevronDown, ChevronUp, RotateCcw, Search, X } from 'lucide-vue-next'
import GuideTaxonomicTree from '../components/guides/GuideTaxonomicTree.vue'
import GuidePreviewPane from '../components/guides/GuidePreviewPane.vue'
import {
  buildTaxonomicTree,
  fetchGuidesCatalog,
  filterGuides,
  shortGuideTaxon,
  type ConfirmarGuide,
  type ConfirmarGuidesCatalog,
  type RegionFilter,
} from '../lib/confirmarGuides'
import type { ConfirmarLocale } from '../lib/confirmarVisualRouter'
import { appRoot } from '../lib/appRoot'
import { identifyPage } from '../tabs'
import { locale } from '../lib/i18n'

const route = useRoute()
const router = useRouter()

const catalog = ref<ConfirmarGuidesCatalog | null>(null)
const loading = ref(true)
const loadError = ref(false)

const query = ref('')
const region = ref<RegionFilter>('all')
const selectedCardId = ref<string | null>(
  typeof route.query.guia === 'string' && route.query.guia.trim() ? route.query.guia.trim() : null,
)
const mobileTreeOpen = ref(false)
const previewScroller = ref<HTMLElement | null>(null)

const displayLocale = computed<ConfirmarLocale>(() => (locale.value === 'es' ? 'es' : 'en'))
const identifyHref = identifyPage()

let controller: AbortController | null = null

async function load() {
  controller?.abort()
  controller = new AbortController()
  loading.value = true
  loadError.value = false
  try {
    catalog.value = await fetchGuidesCatalog(appRoot(), controller.signal)
  } catch (err) {
    if (err instanceof DOMException && err.name === 'AbortError') return
    loadError.value = true
  } finally {
    loading.value = false
  }
}

onMounted(load)
onBeforeUnmount(() => controller?.abort())

const allGuides = computed<ConfirmarGuide[]>(() => catalog.value?.guides ?? [])

const filteredGuides = computed<ConfirmarGuide[]>(() =>
  filterGuides(allGuides.value, query.value, region.value),
)

/** Live counts for the region filter pills, reflecting the current search query. */
const regionCounts = computed(() => {
  const byQuery = filterGuides(allGuides.value, query.value, 'all')
  return {
    all: byQuery.length,
    East: byQuery.filter(g => g.side_andes.includes('East')).length,
    West: byQuery.filter(g => g.side_andes.includes('West')).length,
  }
})

const treeGroups = computed(() => buildTaxonomicTree(filteredGuides.value, displayLocale.value))

watch(
  () => route.query.guia,
  guia => {
    if (typeof guia === 'string' && guia.trim() && guia.trim() !== selectedCardId.value) {
      selectedCardId.value = guia.trim()
    }
  },
)

/** Keep a valid selection whenever the catalog loads or filters change. */
watch(
  filteredGuides,
  list => {
    if (!list.length) return
    if (!selectedCardId.value || !list.some(g => g.card_id === selectedCardId.value)) {
      selectedCardId.value = list[0].card_id
    }
  },
  { immediate: true },
)

const selectedIndex = computed(() =>
  filteredGuides.value.findIndex(g => g.card_id === selectedCardId.value),
)

const selectedGuide = computed<ConfirmarGuide | null>(() => {
  if (selectedIndex.value >= 0) return filteredGuides.value[selectedIndex.value]
  return filteredGuides.value[0] ?? null
})

const siblingGuides = computed<ConfirmarGuide[]>(() => {
  const cur = selectedGuide.value
  if (!cur || !cur.sibling_card_ids.length) return []
  const byId = new Map(allGuides.value.map(g => [g.card_id, g]))
  return cur.sibling_card_ids
    .map(id => byId.get(id))
    .filter((g): g is ConfirmarGuide => Boolean(g))
})

function selectGuide(cardId: string) {
  selectedCardId.value = cardId
  mobileTreeOpen.value = false
  // If the user explicitly picked a sibling guide excluded by the active search or region filter, relax only what hides it.
  if (!filteredGuides.value.some(g => g.card_id === cardId)) {
    const target = allGuides.value.find(g => g.card_id === cardId)
    if (target) {
      if (region.value !== 'all' && !target.side_andes.includes(region.value)) region.value = 'all'
      if (query.value.trim() && !filterGuides([target], query.value, 'all').length) query.value = ''
    }
  }
  if (route.path === '/guias' && route.query.guia !== cardId) {
    void router.replace({ path: '/guias', query: { ...route.query, guia: cardId } })
  }
  previewScroller.value?.scrollTo({ top: 0, behavior: 'auto' })
}

function stepSelection(delta: -1 | 1) {
  const idx = selectedIndex.value
  if (idx < 0) return
  const next = filteredGuides.value[idx + delta]
  if (next) selectGuide(next.card_id)
}

function resetFilters() {
  query.value = ''
  region.value = 'all'
}

const REGION_OPTIONS: { id: RegionFilter; label: string }[] = [
  { id: 'all', label: 'Todas' },
  { id: 'East', label: 'Oriente' },
  { id: 'West', label: 'Occidente' },
]
</script>

<template>
  <div class="flex h-full min-h-0 flex-col overflow-x-hidden bg-canvas" data-testid="guides-view">
    <!-- Top search & filter bar -->
    <div class="shrink-0 border-b border-border-strong bg-surface px-3 py-2.5 sm:px-4">
      <div class="mx-auto flex max-w-[1600px] flex-wrap items-center gap-2">
        <div class="hidden items-center gap-2 sm:flex">
          <BookOpen :size="18" class="shrink-0 text-brand-text" aria-hidden="true" />
          <span class="text-sm font-semibold text-fg">{{ $t('Guías de campo') }}</span>
        </div>

        <!-- Instant bilingual search -->
        <div class="relative min-w-0 flex-1 basis-56">
          <Search
            :size="15"
            class="pointer-events-none absolute top-1/2 left-2.5 -translate-y-1/2 text-fg-subtle"
            aria-hidden="true"
          />
          <input
            v-model="query"
            type="search"
            class="w-full min-h-10 rounded-md border border-control bg-surface-sunken py-1.5 pr-8 pl-8 text-sm text-fg placeholder:text-fg-subtle focus:border-brand focus:bg-surface focus:outline-none focus:ring-2 focus:ring-focus/30"
            :placeholder="$t('Buscar especie, subespecie, género, tribu, región o rasgo…')"
            :aria-label="$t('Buscar especie, subespecie, género, tribu, región o rasgo…')"
            data-testid="guides-search-input"
          />
          <button
            v-if="query"
            type="button"
            class="absolute top-1/2 right-1.5 inline-flex size-7 -translate-y-1/2 items-center justify-center rounded text-fg-muted hover:bg-surface-sunken hover:text-fg"
            :aria-label="$t('Limpiar búsqueda')"
            data-testid="guides-search-clear"
            @click="query = ''"
          >
            <X :size="14" aria-hidden="true" />
          </button>
        </div>

        <!-- Region filter pills -->
        <div
          class="inline-flex shrink-0 rounded-md border border-control bg-surface-sunken p-0.5"
          role="group"
          :aria-label="$t('Filtrar por región')"
          data-testid="guides-region-filter"
        >
          <button
            v-for="opt in REGION_OPTIONS"
            :key="opt.id"
            type="button"
            :aria-pressed="region === opt.id"
            class="min-h-8 rounded px-2.5 text-xs font-medium transition-colors"
            :class="
              region === opt.id
                ? 'bg-brand text-on-brand shadow-2xs'
                : 'text-fg-muted hover:text-fg'
            "
            :data-testid="`guides-region-${opt.id}`"
            @click="region = opt.id"
          >
            {{ $t(opt.label) }}
            <span class="ml-1 opacity-80">{{ regionCounts[opt.id] }}</span>
          </button>
        </div>

        <a
          :href="identifyHref"
          class="btn ml-auto inline-flex min-h-9 shrink-0 px-2.5 text-xs font-medium text-brand-text sm:ml-0"
          data-testid="guides-top-identify-link"
        >
          <Camera :size="14" aria-hidden="true" />
          {{ $t('Identificar una foto') }}
        </a>
      </div>

      <!-- Mobile collapsible drawer trigger (< lg) -->
      <div v-if="!loading && !loadError && allGuides.length" class="mt-2 lg:hidden">
        <button
          type="button"
          class="flex min-h-11 w-full items-center justify-between gap-2 rounded-md border border-brand/50 bg-brand-soft/60 px-3 py-2 text-left text-sm transition-colors hover:bg-brand-soft"
          :aria-expanded="mobileTreeOpen"
          aria-controls="mobile-guides-tree"
          data-testid="guides-mobile-drawer-toggle"
          @click="mobileTreeOpen = !mobileTreeOpen"
        >
          <span class="min-w-0 flex-1 truncate">
            <span class="font-semibold text-brand-text">{{ $t('Explorar guías') }}</span>
            <span v-if="selectedGuide" class="ml-1.5 text-xs text-fg-muted">
              · <i>{{ shortGuideTaxon(selectedGuide.taxon_a) }}</i> vs. <i>{{ shortGuideTaxon(selectedGuide.taxon_b) }}</i>
            </span>
          </span>
          <span class="inline-flex shrink-0 items-center gap-1 text-xs font-semibold text-brand-text">
            <span>{{ filteredGuides.length }}</span>
            <ChevronUp v-if="mobileTreeOpen" :size="16" aria-hidden="true" />
            <ChevronDown v-else :size="16" aria-hidden="true" />
          </span>
        </button>
      </div>
    </div>

    <!-- Loading / error states -->
    <div v-if="loading" class="grid flex-1 place-items-center p-6 text-sm text-fg-muted" role="status" data-testid="guides-loading">
      {{ $t('Cargando guías de campo…') }}
    </div>
    <div v-else-if="loadError" class="grid flex-1 place-content-center gap-3 p-6 text-center text-sm text-fg-muted" data-testid="guides-error">
      <p>{{ $t('No se pudo cargar el catálogo de guías.') }}</p>
      <button type="button" class="btn mx-auto px-3 py-1.5" @click="load">{{ $t('Reintentar') }}</button>
    </div>

    <!-- Main workspace: left taxonomic tree (desktop) / collapsible drawer (mobile) + right preview pane -->
    <div v-else class="flex min-h-0 flex-1 flex-col lg:flex-row">
      <!-- Mobile collapsible taxonomic tree drawer -->
      <div
        v-if="mobileTreeOpen"
        id="mobile-guides-tree"
        class="max-h-[60vh] shrink-0 overflow-hidden border-b border-border-strong bg-surface shadow-sm lg:hidden"
        data-testid="guides-mobile-drawer"
      >
        <div v-if="filteredGuides.length" class="h-[min(60vh,420px)]">
          <GuideTaxonomicTree
            :groups="treeGroups"
            :selected-card-id="selectedGuide?.card_id ?? null"
            :display-locale="displayLocale"
            :total-matching="filteredGuides.length"
            :total-all="allGuides.length"
            :search-query="query"
            @select="selectGuide"
          />
        </div>
        <div v-else class="flex flex-col items-center gap-2 p-5 text-center text-sm text-fg-muted">
          <p>{{ $t('Ninguna guía coincide con la búsqueda.') }}</p>
          <button type="button" class="btn px-3 py-1 text-xs" @click="resetFilters">
            <RotateCcw :size="13" aria-hidden="true" />
            {{ $t('Restablecer filtros') }}
          </button>
        </div>
      </div>

      <!-- Desktop left taxonomic tree sidebar -->
      <aside
        class="hidden min-h-0 shrink-0 border-r border-border-strong bg-surface lg:block lg:w-[340px] xl:w-[370px]"
        data-testid="guides-desktop-sidebar"
      >
        <GuideTaxonomicTree
          v-if="filteredGuides.length"
          :groups="treeGroups"
          :selected-card-id="selectedGuide?.card_id ?? null"
          :display-locale="displayLocale"
          :total-matching="filteredGuides.length"
          :total-all="allGuides.length"
          :search-query="query"
          @select="selectGuide"
        />
        <div v-else class="flex h-full flex-col items-center justify-center gap-2.5 p-6 text-center text-sm text-fg-muted">
          <p>{{ $t('Ninguna guía coincide con la búsqueda.') }}</p>
          <button type="button" class="btn px-3 py-1.5 text-xs" @click="resetFilters">
            <RotateCcw :size="13" aria-hidden="true" />
            {{ $t('Restablecer filtros') }}
          </button>
        </div>
      </aside>

      <!-- Right / Main bilingual preview pane -->
      <div ref="previewScroller" class="min-h-0 min-w-0 flex-1 overflow-y-auto bg-canvas">
        <GuidePreviewPane
          v-if="selectedGuide"
          :guide="selectedGuide"
          :siblings="siblingGuides"
          :has-prev="selectedIndex > 0"
          :has-next="selectedIndex >= 0 && selectedIndex < filteredGuides.length - 1"
          @select="selectGuide"
          @prev="stepSelection(-1)"
          @next="stepSelection(1)"
        />
        <div
          v-else
          class="flex h-full flex-col items-center justify-center gap-3 p-8 text-center text-sm text-fg-muted"
          data-testid="guides-empty-state"
        >
          <p>{{ $t('Ninguna guía coincide con la búsqueda.') }}</p>
          <button type="button" class="btn px-3 py-1.5 text-xs" data-testid="guides-reset-button" @click="resetFilters">
            <RotateCcw :size="14" aria-hidden="true" />
            {{ $t('Restablecer filtros') }}
          </button>
        </div>
      </div>
    </div>
  </div>
</template>
