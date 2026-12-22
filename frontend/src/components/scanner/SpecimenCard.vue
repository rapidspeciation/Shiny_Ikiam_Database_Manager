<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import { AlertTriangle, Check, ChevronDown, CloudOff, Loader2, MapPin } from 'lucide-vue-next'
import SexBadge from '../SexBadge.vue'
import { isElsewhere, placeText } from '../../lib/scan/export'
import type { LookupState, TubePlace, TubeSampleRow } from '../../lib/scan/types'

/**
 * A tube's specimen as the workbook has it: species and sex, CAM and Insectary ID, tissue and medium, and the place
 * the tube-locations sheet gives it, against `here` (its well in the scan). A tube with several rows shows them all.
 */
const props = defineProps<{ id: string; state?: LookupState; here?: TubePlace | null }>()
const all = ref(false)
watch(() => props.id, () => (all.value = false))
const rows = computed(() => props.state?.rows ?? [])
const shown = computed(() => (all.value ? rows.value : rows.value.slice(0, 1)))
const more = computed(() => rows.value.length - 1)
const elsewhere = computed(() => isElsewhere(props.state, props.here ?? null))
/** The sheet has it in several places: being in one of them settles nothing. */
const several = computed(() => !!props.state?.locConflict)
const settled = computed(() => !!props.here?.rack && !!props.here.well && !!props.state?.places.length && !elsewhere.value && !several.value)
const kept = (r: TubeSampleRow) => [r.tissue, r.medium].filter(Boolean).join(' · ')
</script>

<template>
  <article class="overflow-hidden rounded-lg border border-border-strong bg-surface text-sm" data-specimen>
    <p v-if="!state || state.status === 'pending'" class="flex items-center gap-2 px-3 py-2.5 text-fg-muted">
      <Loader2 :size="16" class="animate-spin" /> {{ $t('Buscando en el libro…') }}
    </p>
    <p v-else-if="state.status === 'offline_unchecked'" class="flex items-center gap-2 px-3 py-2.5 text-fg-muted" data-unchecked>
      <CloudOff :size="16" class="shrink-0" /> {{ $t('Sin comprobar (sin conexión)') }}
    </p>
    <p v-else-if="state.status === 'no_row'" class="flex items-center gap-2 bg-amber-50 px-3 py-2.5 font-medium text-amber-900" data-no-row>
      <AlertTriangle :size="16" class="shrink-0" /> {{ $t('Sin fila en el libro') }}
    </p>
    <template v-else>
      <div v-for="(r, k) in shown" :key="k" :class="{ 'border-t border-border': k }">
        <div class="flex items-center gap-2 px-3 pt-2 pb-1.5">
          <span class="min-w-0 flex-1 truncate text-base font-medium text-fg" :class="{ italic: r.species }">{{ r.species ?? $t('Sin especie') }}</span>
          <SexBadge :sex="r.sex" />
        </div>
        <dl class="grid grid-cols-2 divide-x divide-border border-t border-border">
          <div class="px-3 py-1.5">
            <dt class="text-xs text-fg-subtle">CAM</dt>
            <dd class="truncate font-mono text-fg">{{ r.cam_id ?? '—' }}</dd>
          </div>
          <div class="px-3 py-1.5">
            <dt class="text-xs text-fg-subtle">{{ $t('Insectario') }}</dt>
            <dd class="truncate font-mono text-fg">{{ r.insectary_id ?? '—' }}</dd>
          </div>
        </dl>
        <p v-if="kept(r)" class="truncate border-t border-border px-3 py-1.5 text-fg-muted" :title="kept(r)">{{ kept(r) }}</p>
      </div>
      <button v-if="more > 0" type="button" class="flex min-h-11 w-full items-center gap-1.5 border-t border-border bg-amber-50 px-3 text-left text-amber-900 hover:bg-amber-100" :aria-expanded="all" @click="all = !all">
        <ChevronDown :size="16" class="transition-transform" :class="{ 'rotate-180': all }" />
        {{ all ? $t('Ver una fila') : $tn(more, 'Está en otra fila más', 'Está en {n} filas más') }}
      </button>
      <p v-else-if="state.count > 1" class="border-t border-border bg-amber-50 px-3 py-1.5 text-amber-900">{{ $t('Está en {n} filas del libro', { n: state.count }) }}</p>
    </template>
    <p
      v-if="state?.places.length || several"
      class="flex items-start gap-1.5 border-t border-border px-3 py-1.5"
      :class="elsewhere || several ? 'bg-amber-50 text-amber-900' : 'text-fg-muted'"
      data-place
    >
      <Check v-if="settled" :size="16" class="mt-0.5 shrink-0 text-success-text" data-settled />
      <AlertTriangle v-else-if="several" :size="16" class="mt-0.5 shrink-0" data-several-places />
      <MapPin v-else :size="16" class="mt-0.5 shrink-0" />
      <span>{{ settled ? $t('La hoja ya lo tiene aquí') : several ? $t('La hoja lo tiene en varios sitios') : $t('En la hoja') }}<template v-if="!settled && state?.places.length">: <span class="font-mono">{{ state.places.map(placeText).join(' · ') }}{{ several && !state.live ? ' …' : '' }}</span></template></span>
    </p>
  </article>
</template>
