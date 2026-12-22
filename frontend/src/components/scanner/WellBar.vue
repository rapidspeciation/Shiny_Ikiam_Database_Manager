<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import { ArrowLeftRight, Ban, Check, CornerDownRight, Eraser, IndentDecrease, IndentIncrease, Move, Pencil, X } from 'lucide-vue-next'
import SpecimenCard from './SpecimenCard.vue'
import { isOpen } from '../../lib/scan/rackEdit'
import type { LookupState, RackSection, ScanCommand } from '../../lib/scan/types'
import { CORNER_WELLS, isTubeId, normalizeId } from '../../lib/rack/wells'

/**
 * The well picked in the grid: its tube, what the workbook has of it, and what can be done with it, in buttons a
 * thumb can press. «Mover» waits for the target; one that holds a tube asks before swapping the two.
 */
const props = defineProps<{ section: RackSection; well: string; states: ReadonlyMap<string, LookupState>; moving: boolean; target: string | null; prefix: string }>()
const emit = defineEmits<{ run: [command: ScanCommand]; move: [on: boolean]; swap: []; close: [] }>()

/** The wells have no names yet (ScanGrid's keys then are "column,row"). */
const relative = computed(() => props.well.includes(','))
const cell = computed(() => props.section.cells[props.well])
const open = computed(() => isOpen(cell.value))
const id = computed(() => cell.value?.id ?? null)
const other = computed(() => (props.target ? (props.section.cells[props.target]?.id ?? null) : null))
const choices = computed(() => (cell.value?.rivals?.length ? [...new Set([id.value, ...cell.value.rivals])].filter((v): v is string => !!v) : []))

const editing = ref(false)
const typed = ref('')
const valid = computed(() => isTubeId(typed.value))
watch(() => props.well, () => (editing.value = false))
function edit() {
  typed.value = id.value ?? props.prefix
  editing.value = true
}
function save() {
  if (!valid.value) return
  emit('run', { type: 'edit', well: props.well, id: normalizeId(typed.value) })
  editing.value = false
}
</script>

<template>
  <section class="flex flex-col gap-2 rounded-xl border border-border-strong bg-surface-raised p-2.5 shadow-lg lg:shadow-none" :aria-label="relative ? $t('Tubo elegido') : $t('Pocillo {well}', { well })" data-well-bar>
    <header class="flex items-center gap-2">
      <span v-if="!relative" class="rounded-md bg-brand px-2 py-0.5 font-mono text-base font-semibold text-on-brand">{{ well }}</span>
      <span v-if="id" class="truncate font-mono text-lg font-semibold text-fg">{{ id }}</span>
      <span v-else class="text-fg-muted">{{ cell?.empty ? $t('Vacío') : $t('Sin tubo') }}</span>
      <button type="button" class="ml-auto grid h-11 w-11 shrink-0 place-items-center rounded-md text-fg-muted hover:bg-surface-sunken" :aria-label="$t('Cerrar')" @click="$emit('close')"><X :size="20" /></button>
    </header>

    <!-- Moving: where to, and whether two tubes change places. -->
    <div v-if="moving" class="flex flex-wrap items-center gap-2 rounded-md bg-brand-soft px-2.5 py-2 text-sm text-fg" role="status">
      <template v-if="target">
        <ArrowLeftRight :size="18" class="text-brand-text" />
        <span class="flex-1">{{ other ? $t('{target} tiene {tube}: cambian de lugar', { target: relative ? '' : target, tube: other }) : $t('{target} está marcado vacío: cambian de lugar', { target: relative ? '' : target }) }}</span>
        <button type="button" class="btn-primary min-h-11" data-swap @click="$emit('swap')">{{ $t('Intercambiar') }}</button>
      </template>
      <template v-else><Move :size="18" class="text-brand-text" /><span class="flex-1">{{ $t('Toca el pocillo al que va') }}</span></template>
      <button type="button" class="btn min-h-11" @click="$emit('move', false)">{{ $t('Cancelar') }}</button>
    </div>

    <template v-else>
      <!-- Read as more than one tube: the person says which. -->
      <div v-if="choices.length" class="rounded-md border border-red-300 bg-red-50 p-2">
        <p class="mb-1.5 text-sm font-medium text-error-text">{{ cell?.empty ? $t('Marcado vacío, pero la cámara lee un tubo') : $t('¿Cuál es el tubo?') }}</p>
        <div class="flex flex-wrap gap-1.5">
          <button v-for="c in choices" :key="c" type="button" class="btn min-h-11 font-mono" :data-choice="c" @click="$emit('run', { type: 'settle', well, id: c })">{{ c }}</button>
          <button v-if="cell?.empty" type="button" class="btn min-h-11" @click="$emit('run', { type: 'settle', well, id: null })">{{ $t('Está vacío') }}</button>
        </div>
      </div>
      <SpecimenCard v-if="id" :id="id" :state="states.get(id)" :here="relative ? null : { rack: section.rackId, well }" />

      <form v-if="editing" class="flex gap-1.5" @submit.prevent="save">
        <input v-model="typed" class="field-input min-h-11 flex-1 font-mono text-base uppercase" autocomplete="off" autocapitalize="characters" spellcheck="false" :aria-label="$t('ID del tubo')" data-edit-id @vue:mounted="(v: { el: HTMLInputElement }) => v.el.focus()" @keydown.esc.stop="editing = false" />
        <button type="submit" class="btn-primary min-h-11" :disabled="!valid"><Check :size="18" /> {{ $t('Guardar') }}</button>
      </form>
      <div v-else class="grid grid-cols-3 gap-1.5 text-sm sm:grid-cols-4 lg:grid-cols-3">
        <button v-if="!open" type="button" class="act" data-act="move" @click="$emit('move', true)"><Move :size="17" /> {{ $t('Mover') }}</button>
        <button type="button" class="act" data-act="edit" @click="edit"><Pencil :size="17" /> {{ id ? $t('Editar ID') : $t('Escribir ID') }}</button>
        <button v-if="!cell?.empty" type="button" class="act" data-act="empty" @click="$emit('run', { type: 'empty', wells: [well] })"><Ban :size="17" /> {{ $t('Vacío') }}</button>
        <template v-if="!relative">
          <button v-if="!open" type="button" class="act" data-act="insert" :title="$t('Deja sitio para un tubo que faltó: los siguientes corren un pocillo')" @click="$emit('run', { type: 'insert', well })"><IndentIncrease :size="17" /> {{ $t('Insertar aquí') }}</button>
          <button v-if="!open" type="button" class="act" data-act="remove-shift" :title="$t('Los siguientes retroceden un pocillo')" @click="$emit('run', { type: 'removeShift', well })"><IndentDecrease :size="17" /> {{ $t('Quitar y correr') }}</button>
          <button v-if="open" type="button" class="act" data-act="next" @click="$emit('run', { type: 'next', well })"><CornerDownRight :size="17" /> {{ $t('Siguiente aquí') }}</button>
        </template>
        <button v-if="!open" type="button" class="act" data-act="clear" @click="$emit('run', { type: 'clear', well })"><Eraser :size="17" /> {{ $t('Quitar') }}</button>
      </div>
      <div v-if="relative && id" class="border-t border-border pt-2">
        <p class="mb-1.5 text-sm text-fg-muted">{{ $t('Visto desde arriba, este tubo está en la esquina:') }}</p>
        <div class="grid grid-cols-4 gap-1.5">
          <button v-for="c in CORNER_WELLS" :key="c" type="button" class="act font-mono font-semibold" :data-corner="c" @click="$emit('run', { type: 'corner', well: c, id })">{{ c }}</button>
        </div>
      </div>
    </template>
  </section>
</template>

<style scoped>
.act {
  display: flex;
  min-height: 2.75rem;
  align-items: center;
  justify-content: center;
  gap: 0.35rem;
  border: 1px solid var(--border-strong);
  border-radius: 0.45rem;
  background: var(--surface);
  padding: 0.25rem 0.4rem;
  line-height: 1.1;
  font-weight: 500;
}
.act:hover {
  border-color: var(--brand-text);
  background: var(--brand-soft);
}
.act:active {
  transform: scale(0.97);
}
</style>
