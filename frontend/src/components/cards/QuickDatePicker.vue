<script setup lang="ts">
import DateField from '../DateField.vue'
import type { QuickDate } from '../../composables/useSpecimenLookup'

/**
 * Shared Hoy / Ayer quick-pick buttons paired with `DateField`,
 * used by `DeathsCards`, `EmergedCards`, and `TubesCards`.
 */
withDefaults(
  defineProps<{
    modelValue: string
    quickDates: QuickDate[]
    /** Accessible label applied to the DateField input. */
    label: string
    /** Compact header bar sizing (Emergidos) vs taller panel sizing (Muertes, Tubos). */
    compact?: boolean
  }>(),
  { compact: false },
)
const emit = defineEmits<{ 'update:modelValue': [value: string] }>()
const choice = (on: boolean) =>
  on ? 'border-brand bg-brand text-white' : 'border-stone-300 bg-surface text-stone-800 active:bg-stone-100'
</script>

<template>
  <div
    :class="
      compact
        ? 'grid min-w-0 flex-[1_1_20rem] grid-cols-[auto_auto_minmax(8.5rem,1fr)] gap-1.5'
        : 'grid grid-cols-[1fr_1fr_minmax(9rem,1.4fr)] gap-2'
    "
  >
    <button
      v-for="d in quickDates"
      :key="d.iso"
      class="rounded-lg border text-base font-medium"
      :class="[compact ? 'h-11 px-3' : 'h-12', choice(modelValue === d.iso)]"
      :aria-pressed="modelValue === d.iso"
      @click="emit('update:modelValue', d.iso)"
    >
      {{ d.name }}
    </button>
    <DateField
      :model-value="modelValue"
      class="field-input text-base"
      :class="compact ? 'h-11' : 'h-12'"
      :aria-label="label"
      @update:model-value="emit('update:modelValue', $event)"
    />
  </div>
</template>
