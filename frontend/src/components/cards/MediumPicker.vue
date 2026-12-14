<script setup lang="ts">
/**
 * 3-button preservation medium selector (`Flash frozen`, `Ethanol`, `DMSO`)
 * shared across `DeathsCards`, `TubesCards`, and `YoungPanel`.
 */
withDefaults(
  defineProps<{
    modelValue: string | undefined
    mediums?: string[]
    /** Compact height (`min-h-11`, Muertes / Emergidos) vs standard panel height (`min-h-12`, Tubos). */
    compact?: boolean
    /** Narrower grid gap (`gap-1.5`, YoungPanel) vs default (`gap-2`). */
    tight?: boolean
  }>(),
  { mediums: () => ['Flash frozen', 'Ethanol', 'DMSO'], compact: false, tight: false },
)
const emit = defineEmits<{ 'update:modelValue': [value: string] }>()
const choice = (on: boolean) =>
  on ? 'border-brand bg-brand text-white' : 'border-stone-300 bg-surface text-stone-800 active:bg-stone-100'
</script>

<template>
  <div class="grid grid-cols-3" :class="tight ? 'gap-1.5' : 'gap-2'">
    <button
      v-for="m in mediums"
      :key="m"
      class="rounded-lg border px-1 text-sm font-medium"
      :class="[compact ? 'min-h-11' : 'min-h-12', choice(modelValue === m)]"
      :aria-pressed="modelValue === m"
      @click="emit('update:modelValue', m)"
    >
      {{ m }}
    </button>
  </div>
</template>
