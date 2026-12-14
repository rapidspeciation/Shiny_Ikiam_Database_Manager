<script setup lang="ts">
import { computed } from 'vue'
import { MEDIUMS } from '../../lib/emerged'
import { choiceButtonClass } from './cardStyles'

/**
 * 3-button preservation medium selector (`Flash frozen`, `Ethanol`, `DMSO`)
 * shared across `DeathsCards`, `TubesCards`, and `YoungPanel`.
 */
const props = withDefaults(
  defineProps<{
    modelValue: string | undefined
    mediums?: string[]
    /** Compact height (`min-h-11`, Muertes / Emergidos) vs standard panel height (`min-h-12`, Tubos). */
    compact?: boolean
    /** Narrower grid gap (`gap-1.5`, YoungPanel) vs default (`gap-2`). */
    tight?: boolean
  }>(),
  { mediums: undefined, compact: false, tight: false },
)
const emit = defineEmits<{ 'update:modelValue': [value: string] }>()
const options = computed(() => props.mediums ?? MEDIUMS)
</script>

<template>
  <div class="grid grid-cols-3" :class="tight ? 'gap-1.5' : 'gap-2'">
    <button
      v-for="m in options"
      :key="m"
      class="rounded-lg border px-1 text-sm font-medium"
      :class="[compact ? 'min-h-11' : 'min-h-12', choiceButtonClass(modelValue === m)]"
      :aria-pressed="modelValue === m"
      @click="emit('update:modelValue', m)"
    >
      {{ m }}
    </button>
  </div>
</template>
