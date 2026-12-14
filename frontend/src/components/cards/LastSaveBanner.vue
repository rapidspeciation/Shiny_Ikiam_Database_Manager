<script setup lang="ts">
import { Check, Loader2, Undo2, X } from 'lucide-vue-next'

/**
 * Post-save confirmation strip with Undo, optional extra actions (e.g. Print
 * Labels), and Close button — shared by `TubesCards` and `EmergedCards`.
 */
defineProps<{
  title: string
  subtitle: string
  undoing: boolean
}>()
const emit = defineEmits<{ undo: []; close: [] }>()
</script>

<template>
  <div class="flex items-center gap-2" role="status">
    <Check :size="22" class="shrink-0 text-brand-700" />
    <p class="min-w-0 flex-1 text-sm">
      <span class="font-medium">{{ title }}</span>
      <span class="block truncate text-xs text-stone-500">{{ subtitle }}</span>
    </p>
    <slot name="actions" />
    <button class="btn h-12 px-4 text-base" :disabled="undoing" @click="emit('undo')">
      <Loader2 v-if="undoing" :size="18" class="animate-spin" /><Undo2 v-else :size="18" /> {{ $t('Deshacer') }}
    </button>
    <button class="btn h-12 px-3" :aria-label="$t('Cerrar')" @click="emit('close')"><X :size="18" /></button>
  </div>
</template>
