<script setup lang="ts">
import { computed, nextTick, ref, watch } from 'vue'
import { ChevronDown, ChevronRight, ChevronsDownUp, ChevronsUpDown } from 'lucide-vue-next'
import { shortGuideTaxon, type ConfirmarGuide, type TaxonomicGroupNode } from '../../lib/confirmarGuides'
import type { ConfirmarLocale } from '../../lib/confirmarVisualRouter'

const props = defineProps<{
  groups: TaxonomicGroupNode[]
  selectedCardId: string | null
  displayLocale: ConfirmarLocale
  totalMatching: number
  totalAll: number
  searchQuery: string
}>()

const emit = defineEmits<{
  select: [cardId: string]
}>()

const treeRoot = ref<HTMLElement | null>(null)
/** Expanded Subfamily/Tribe keys and Genus keys when not searching (searching auto-expands all matches). */
const openGroups = ref<Set<string>>(new Set())
const openGenera = ref<Set<string>>(new Set())

/** Ensure the selected card's group and genus are visible when selection changes programmatically. */
function revealSelected(cardId: string | null) {
  if (!cardId) return
  for (const group of props.groups) {
    for (const genus of group.genera) {
      if (genus.guides.some(g => g.card_id === cardId)) {
        const nextGroups = new Set(openGroups.value)
        const nextGenera = new Set(openGenera.value)
        nextGroups.add(group.key)
        nextGenera.add(genus.key)
        openGroups.value = nextGroups
        openGenera.value = nextGenera
        void nextTick(() => {
          const el = treeRoot.value?.querySelector<HTMLElement>(`[data-testid="tree-card-${cardId}"]`)
          if (el && typeof el.scrollIntoView === 'function') el.scrollIntoView({ block: 'nearest' })
        })
        return
      }
    }
  }
}

watch(
  [() => props.selectedCardId, () => props.groups],
  ([cardId]) => revealSelected(cardId),
  { immediate: true },
)

// When the search query changes (or when the tree mounts with an active query, e.g. mobile drawer),
// auto-expand matching branches; subsequent clicks can still collapse them.
watch(
  () => props.searchQuery.trim(),
  q => {
    if (!q) return
    openGroups.value = new Set(props.groups.map(g => g.key))
    openGenera.value = new Set(props.groups.flatMap(g => g.genera.map(gen => gen.key)))
  },
  { immediate: true },
)

const isGroupOpen = (key: string) => openGroups.value.has(key)
const isGenusOpen = (key: string) => openGenera.value.has(key)

function toggleGroup(key: string) {
  const next = new Set(openGroups.value)
  if (next.has(key)) next.delete(key)
  else next.add(key)
  openGroups.value = next
}

function toggleGenus(key: string) {
  const next = new Set(openGenera.value)
  if (next.has(key)) next.delete(key)
  else next.add(key)
  openGenera.value = next
}

const allExpanded = computed(() => {
  if (!props.groups.length) return false
  return props.groups.every(
    g => openGroups.value.has(g.key) && g.genera.every(gen => openGenera.value.has(gen.key)),
  )
})

function toggleExpandAll() {
  if (allExpanded.value) {
    openGroups.value = new Set()
    openGenera.value = new Set()
    return
  }
  openGroups.value = new Set(props.groups.map(g => g.key))
  openGenera.value = new Set(props.groups.flatMap(g => g.genera.map(gen => gen.key)))
}

function regionShort(guide: ConfirmarGuide): string {
  const raw = props.displayLocale === 'en' ? guide.en.region : guide.es.region
  return raw.replace(' Ecuador', '')
}
</script>

<template>
  <nav ref="treeRoot" class="flex h-full flex-col bg-surface" :aria-label="$t('Árbol taxonómico')" data-testid="guides-taxonomic-tree">
    <div class="flex items-center justify-between gap-2 border-b border-border bg-surface-sunken/70 px-3 py-2 text-xs">
      <span class="font-medium text-fg-muted" data-testid="guides-tree-count">
        <template v-if="totalMatching === totalAll">
          {{ $tn(totalMatching, '{n} guía', '{n} guías') }}
        </template>
        <template v-else>
          {{ $t('{shown} de {total} guías', { shown: totalMatching, total: totalAll }) }}
        </template>
      </span>
      <button
        v-if="groups.length > 0"
        type="button"
        class="inline-flex items-center gap-1 rounded px-1.5 py-1 font-medium text-brand-text transition-colors hover:bg-brand-soft"
        data-testid="guides-tree-expand-toggle"
        @click="toggleExpandAll"
      >
        <ChevronsDownUp v-if="allExpanded" :size="13" aria-hidden="true" />
        <ChevronsUpDown v-else :size="13" aria-hidden="true" />
        <span>{{ allExpanded ? $t('Contraer todo') : $t('Expandir todo') }}</span>
      </button>
    </div>

    <div class="min-h-0 flex-1 overflow-y-auto divide-y divide-border">
      <div
        v-for="group in groups"
        :key="group.key"
        class="bg-surface"
        :data-testid="`tree-group-${group.key}`"
      >
        <button
          type="button"
          class="flex min-h-10 w-full items-center gap-2 px-3 py-2 text-left transition-colors hover:bg-surface-sunken focus-visible:-outline-offset-2 pointer-coarse:min-h-11"
          :aria-expanded="isGroupOpen(group.key)"
          :data-testid="`tree-group-toggle-${group.key}`"
          @click="toggleGroup(group.key)"
        >
          <ChevronDown v-if="isGroupOpen(group.key)" :size="15" class="shrink-0 text-brand-text" aria-hidden="true" />
          <ChevronRight v-else :size="15" class="shrink-0 text-fg-muted" aria-hidden="true" />
          <span class="min-w-0 flex-1 text-sm font-semibold leading-snug text-fg">{{ group.label }}</span>
          <span class="shrink-0 rounded-full bg-brand-soft px-2 py-0.5 text-xs font-semibold text-brand-text">
            {{ group.count }}
          </span>
        </button>

        <div v-if="isGroupOpen(group.key)" class="border-t border-border/70 bg-surface-sunken/35 pb-1 pl-3 pr-1.5">
          <div
            v-for="genusNode in group.genera"
            :key="genusNode.key"
            class="border-l border-border-strong/70 pl-2"
            :data-testid="`tree-genus-${genusNode.genus}`"
          >
            <button
              type="button"
              class="flex min-h-9 w-full items-center gap-1.5 rounded-r px-2 py-1.5 text-left transition-colors hover:bg-surface-sunken focus-visible:-outline-offset-2 pointer-coarse:min-h-10"
              :aria-expanded="isGenusOpen(genusNode.key)"
              :data-testid="`tree-genus-toggle-${genusNode.genus}`"
              @click="toggleGenus(genusNode.key)"
            >
              <ChevronDown v-if="isGenusOpen(genusNode.key)" :size="14" class="shrink-0 text-fg-muted" aria-hidden="true" />
              <ChevronRight v-else :size="14" class="shrink-0 text-fg-muted" aria-hidden="true" />
              <span class="min-w-0 flex-1 truncate text-sm font-medium text-fg">
                <i>{{ genusNode.genus }}</i>
              </span>
              <span class="shrink-0 rounded bg-stone-200 px-1.5 py-0.5 text-[11px] font-medium text-fg-muted">
                {{ genusNode.count }}
              </span>
            </button>

            <ul v-if="isGenusOpen(genusNode.key)" class="mb-1 ml-2.5 space-y-0.5 border-l border-border pl-2">
              <li v-for="guide in genusNode.guides" :key="`${genusNode.key}:${guide.card_id}`">
                <button
                  type="button"
                  class="guide-tree-item group flex min-h-10 w-full flex-col gap-0.5 rounded-md border px-2.5 py-1.5 text-left transition-all focus-visible:-outline-offset-2 pointer-coarse:min-h-11"
                  :class="
                    guide.card_id === selectedCardId
                      ? 'border-brand bg-select text-brand-text shadow-2xs'
                      : 'border-transparent bg-transparent text-fg hover:border-border-strong hover:bg-surface'
                  "
                  :aria-current="guide.card_id === selectedCardId ? 'true' : undefined"
                  :data-testid="`tree-card-${guide.card_id}`"
                  @click="emit('select', guide.card_id)"
                >
                  <span class="text-[13px] leading-snug">
                    <i class="font-medium">{{ shortGuideTaxon(guide.taxon_a) }}</i>
                    <span class="mx-1 text-xs text-fg-muted">vs.</span>
                    <i class="font-medium">{{ shortGuideTaxon(guide.taxon_b) }}</i>
                  </span>
                  <span class="flex flex-wrap items-center gap-1.5 text-[11px] text-fg-muted">
                    <span>{{ regionShort(guide) }}</span>
                    <span
                      v-if="guide.en.field_tip"
                      class="inline-block size-1.5 rounded-full bg-brand"
                      aria-hidden="true"
                    />
                  </span>
                </button>
              </li>
            </ul>
          </div>
        </div>
      </div>
    </div>
  </nav>
</template>

<style scoped>
@media (hover: hover) {
  .guide-tree-item:hover {
    transform: translateX(1px);
  }
}
.guide-tree-item:active {
  transform: scale(0.99);
}
@media (prefers-reduced-motion: reduce) {
  .guide-tree-item:hover,
  .guide-tree-item:active {
    transform: none;
  }
}
</style>
