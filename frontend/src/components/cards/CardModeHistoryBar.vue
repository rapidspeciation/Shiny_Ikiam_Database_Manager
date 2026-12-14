<script setup lang="ts">
import { History } from 'lucide-vue-next'
import EntryModeToggle from '../EntryModeToggle.vue'
import type { EntryMode } from '../../composables/useEntryMode'

/**
 * Shared cards/table mode switch + tab history button used in the top toolbar
 * of insectary card workflows (`DeathsCards`, `EmergedCards`, `TubesCards`).
 */
const mode = defineModel<EntryMode>({ required: true })
withDefaults(
  defineProps<{
    roomy: boolean
    historyTitle: string
    /** Tall search-bar height (`h-13 short:h-11`, Muertes/Tubos) vs compact header height (`h-11`, Emergidos). */
    tall?: boolean
  }>(),
  { tall: true },
)
const emit = defineEmits<{ history: [] }>()
</script>

<template>
  <EntryModeToggle v-model="mode" :compact="!roomy" :class="tall ? 'h-13 shrink-0 short:h-11 *:min-w-11' : 'h-11 *:min-w-11'" />
  <button
    class="flex min-w-11 shrink-0 items-center justify-center gap-1 rounded-md border border-stone-300 bg-surface px-2 text-sm text-stone-700 active:bg-stone-100"
    :class="tall ? 'h-13 short:h-11' : 'h-11'"
    :aria-label="historyTitle"
    :title="historyTitle"
    @click="emit('history')"
  >
    <History :size="18" /> <span v-if="roomy">{{ $t('Historial') }}</span>
  </button>
</template>
