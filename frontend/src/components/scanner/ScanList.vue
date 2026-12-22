<script setup lang="ts">
import { computed, nextTick, ref, watch } from 'vue'
import { ArrowDown, ArrowUp, Check, Grid3x3, Loader2, Minus, Pencil, Plus, Search, Trash2 } from 'lucide-vue-next'
import SexBadge from '../SexBadge.vue'
import SpecimenCard from './SpecimenCard.vue'
import { isTube } from '../../lib/scan/listEdit'
import type { FillOrder, ListSection, LookupState, ScanCommand } from '../../lib/scan/types'
import { isTubeId, normalizeId } from '../../lib/rack/wells'

/**
 * Loose tubes in the order they were read, each once. The last one stays in view while scanning; a row opens to its
 * specimen and to what can be done with it. A line (a rack's code or a title) separates groups.
 */
const props = defineProps<{ section: ListSection; states: ReadonlyMap<string, LookupState>; repeated: ReadonlySet<string>; flash: number | null }>()
const emit = defineEmits<{ run: [command: ScanCommand] }>()

const query = ref('')
const picked = ref<number | null>(null)
const box = ref<HTMLElement>()
const rows = computed(() => {
  let n = 0
  return props.section.items.map((item, index) => {
    if (!isTube(item)) return { index, divider: item.divider, n: 0, id: '', state: undefined, first: undefined }
    const state = props.states.get(item.id)
    return { index, divider: null, n: ++n, id: item.id, state, first: state?.rows[0] }
  })
})
const total = computed(() => rows.value.filter(r => r.divider === null).length)
const found = computed(() => {
  const q = query.value.trim().toLowerCase()
  if (!q) return rows.value
  return rows.value.filter(r => [r.divider, r.id, ...(r.state?.rows ?? []).flatMap(s => [s.cam_id, s.insectary_id, s.species])].some(v => v?.toLowerCase().includes(q)))
})

async function show(index: number) {
  if (!found.value.some(r => r.index === index)) query.value = ''
  await nextTick()
  box.value?.querySelector(`[data-item="${index}"]`)?.scrollIntoView?.({ block: 'nearest' })
}
// A tube just read, or one read again: its row in view.
watch(() => props.section.items.length, (now, before) => {
  if (now > before) void show(now - 1)
  if (picked.value !== null && picked.value >= now) picked.value = null
})
watch(() => props.flash, index => index !== null && void show(index))

const position = ref('')
const editing = ref<'id' | 'before' | null>(null)
const typed = ref('')
watch(picked, () => ((editing.value = null), (position.value = '')))
/** The row picked follows its tube as it moves. */
function move(from: number, to: number) {
  const at = Math.min(Math.max(0, to), props.section.items.length - 1)
  emit('run', { type: 'moveItem', from, to: at })
  picked.value = at
  void show(at)
}
/** To the place of the tube that has that number now. */
function jump(from: number) {
  const n = Math.min(Math.max(1, Math.trunc(Number(position.value)) || 0), total.value)
  const to = rows.value.find(r => r.n === n)
  if (position.value && to) move(from, to.index)
}
function ask(what: 'id' | 'before', id: string) {
  editing.value = what
  typed.value = what === 'id' ? id : ''
}
function save(index: number) {
  if (!isTubeId(typed.value)) return
  const id = normalizeId(typed.value)
  emit('run', editing.value === 'id' ? { type: 'editItem', index, id } : { type: 'insertItem', index, id, by: 'typed' })
  editing.value = null
}

const titling = ref(false)
const title = ref('')
function divide() {
  if (title.value.trim()) emit('run', { type: 'divider', label: title.value })
  title.value = ''
  titling.value = false
}
const racking = ref(false)
const toRack = (order: FillOrder) => ((racking.value = false), emit('run', { type: 'toRack', order }))
</script>

<template>
  <section class="flex min-h-0 flex-1 flex-col gap-2" :aria-label="$t('Lista de tubos')">
    <div class="flex flex-wrap items-center gap-1.5">
      <strong class="text-lg tabular-nums" data-total>{{ $tn(total, '{n} tubo', '{n} tubos') }}</strong>
      <label class="relative ml-auto min-w-32 flex-1 sm:max-w-56">
        <Search :size="16" class="absolute top-3.5 left-2.5 text-fg-subtle" />
        <input v-model="query" type="search" class="field-input min-h-11 pl-8" :placeholder="$t('Buscar')" :aria-label="$t('Buscar en la lista')" />
      </label>
      <button type="button" class="btn min-h-11" @click="titling = !titling"><Minus :size="17" /> {{ $t('Separador') }}</button>
      <button type="button" class="btn min-h-11" :disabled="!total" data-to-rack @click="racking = !racking"><Grid3x3 :size="17" /> {{ $t('Pasar a rack 8×12') }}</button>
    </div>
    <form v-if="titling" class="flex gap-1.5" @submit.prevent="divide">
      <input v-model="title" class="field-input min-h-11 flex-1" maxlength="80" :placeholder="$t('Código de rack o título')" :aria-label="$t('Código de rack o título')" />
      <button type="submit" class="btn-primary min-h-11" :disabled="!title.trim()"><Check :size="17" /> {{ $t('Poner') }}</button>
    </form>
    <div v-if="racking" class="flex flex-wrap items-center gap-1.5 rounded-md bg-brand-soft p-2 text-sm">
      <span class="flex-1">{{ $t('¿En qué orden se llena el rack?') }}</span>
      <button type="button" class="btn-primary min-h-11" data-rack-columns @click="toRack('columns')"><ArrowDown :size="17" /> {{ $t('Por columnas') }}</button>
      <button type="button" class="btn min-h-11" @click="toRack('rows')">{{ $t('Por filas') }}</button>
    </div>

    <p v-if="!rows.length" class="rounded-xl border-2 border-dashed border-border-strong px-4 py-10 text-center text-fg-muted">{{ $t('Escanea el primer tubo: lado o fondo') }}</p>
    <p v-else-if="!found.length" class="px-1 py-4 text-sm text-fg-muted">{{ $t('Ningún tubo con «{query}»', { query }) }}</p>
    <ol v-else ref="box" class="max-h-[55vh] min-h-0 divide-y divide-border overflow-y-auto overscroll-contain rounded-xl border border-border-strong bg-surface lg:max-h-none lg:flex-1">
      <li v-for="r in found" :key="r.id || `line-${r.index}`" :data-item="r.index" :class="{ flash: flash === r.index }">
        <button type="button" class="flex min-h-11 w-full items-center gap-2.5 px-3 py-1.5 text-left hover:bg-surface-sunken" :class="r.divider === null ? '' : 'bg-surface-sunken font-semibold'" :aria-expanded="picked === r.index" @click="picked = picked === r.index ? null : r.index">
          <template v-if="r.divider !== null"><Grid3x3 :size="16" class="text-brand-text" /><span class="truncate font-mono">{{ r.divider }}</span></template>
          <template v-else>
            <span class="w-8 shrink-0 text-right text-sm text-fg-subtle tabular-nums">{{ r.n }}</span>
            <span class="shrink-0 font-mono font-semibold" :class="repeated.has(r.id) ? 'text-error-text' : 'text-fg'">{{ r.id }}</span>
            <Loader2 v-if="!r.state || r.state.status === 'pending'" :size="15" class="animate-spin text-fg-subtle" />
            <span v-else-if="r.state.status === 'no_row'" class="truncate rounded bg-amber-100 px-1.5 text-sm text-amber-950">{{ $t('Sin fila en el libro') }}</span>
            <span v-else-if="r.state.status === 'offline_unchecked'" class="truncate text-sm text-fg-subtle">{{ $t('Sin comprobar') }}</span>
            <template v-else>
              <span class="min-w-0 flex-1 truncate text-sm text-fg-muted italic">{{ r.first?.species }}</span>
              <SexBadge :sex="r.first?.sex" />
            </template>
          </template>
        </button>
        <div v-if="picked === r.index" class="flex flex-col gap-2 border-t border-border bg-surface-sunken p-2" data-item-bar>
          <SpecimenCard v-if="r.id" :id="r.id" :state="r.state" />
          <form v-if="editing" class="flex gap-1.5" @submit.prevent="save(r.index)">
            <input v-model="typed" class="field-input min-h-11 flex-1 font-mono text-base uppercase" autocomplete="off" autocapitalize="characters" spellcheck="false" :aria-label="$t('ID del tubo')" @vue:mounted="(v: { el: HTMLInputElement }) => v.el.focus()" />
            <button type="submit" class="btn-primary min-h-11" :disabled="!isTubeId(typed)"><Check :size="17" /> {{ $t('Guardar') }}</button>
            <button type="button" class="btn min-h-11" @click="editing = null">{{ $t('Cancelar') }}</button>
          </form>
          <div v-else class="flex flex-wrap gap-1.5">
            <button type="button" class="btn min-h-11 min-w-11" :aria-label="$t('Subir')" :disabled="!r.index" @click="move(r.index, r.index - 1)"><ArrowUp :size="18" /></button>
            <button type="button" class="btn min-h-11 min-w-11" :aria-label="$t('Bajar')" :disabled="r.index === section.items.length - 1" @click="move(r.index, r.index + 1)"><ArrowDown :size="18" /></button>
            <form class="flex" @submit.prevent="jump(r.index)">
              <input v-model="position" type="number" inputmode="numeric" min="1" :max="total" class="field-input min-h-11 w-20 rounded-r-none" :placeholder="$t('Nº')" :aria-label="$t('Mover a la posición')" />
              <button type="submit" class="btn min-h-11 rounded-l-none border-l-0" :disabled="!position">{{ $t('Mover') }}</button>
            </form>
            <button v-if="r.id" type="button" class="btn min-h-11" @click="ask('id', r.id)"><Pencil :size="17" /> {{ $t('Editar ID') }}</button>
            <button type="button" class="btn min-h-11" @click="ask('before', '')"><Plus :size="17" /> {{ $t('Insertar antes') }}</button>
            <button type="button" class="btn min-h-11" @click="$emit('run', { type: 'removeItem', index: r.index }), (picked = null)"><Trash2 :size="17" /> {{ $t('Quitar') }}</button>
          </div>
        </div>
      </li>
    </ol>
  </section>
</template>

<style scoped>
.flash {
  animation: row-flash 0.45s ease-in-out 3;
}
@keyframes row-flash {
  50% {
    background: var(--color-amber-200);
  }
}
@media (prefers-reduced-motion: reduce) {
  .flash {
    animation: none;
    background: var(--color-amber-100);
  }
}
</style>
