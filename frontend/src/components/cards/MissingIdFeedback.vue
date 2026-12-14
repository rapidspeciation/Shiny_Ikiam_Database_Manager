<script setup lang="ts">
import { computed } from 'vue'
import type { TypedMissing } from '../../composables/useSpecimenLookup'

/**
 * "No encontrado" message and "¿Quisiste decir?" look-alike ID suggestions
 * shared by the specimen search bars in `DeathsCards` and `TubesCards`.
 */
const props = defineProps<{
  typedMissing: TypedMissing | null
  missing: string[]
  missingAlike: string[]
}>()
const emit = defineEmits<{ choose: [id: string] }>()

const alike = computed(() => (props.typedMissing ? props.typedMissing.alike : props.missingAlike))
const missingText = computed(() => (props.typedMissing ? props.typedMissing.typed.toUpperCase() : props.missing.join(', ')))
</script>

<template>
  <div class="mt-1.5 text-sm">
    <p class="text-red-700">
      {{ $t('No encontrado: {ids}', { ids: missingText }) }}
    </p>
    <div v-if="alike.length" class="mt-1 flex flex-wrap items-center gap-2">
      <span class="text-stone-600">{{ $t('¿Quisiste decir?') }}</span>
      <button
        v-for="id in alike"
        :key="id"
        class="h-11 rounded-lg border border-brand-600 bg-surface px-4 font-semibold text-brand-800"
        @mousedown.prevent
        @click="emit('choose', id)"
      >
        {{ id }}
      </button>
    </div>
  </div>
</template>
