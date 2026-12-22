<script setup lang="ts">
import { computed } from 'vue'
import { specimen } from '../lib/specimens'

const props = defineProps<{ id?: string | null; label?: string | null; sheet?: string | null; fallback?: string }>()
const text = computed(() => specimen(props.id, props.label, { sheet: props.sheet }) || props.fallback)
</script>

<template>
  <span v-if="text" class="block basis-full text-sm font-normal whitespace-normal text-fg [overflow-wrap:anywhere]">{{ text }}</span>
</template>
