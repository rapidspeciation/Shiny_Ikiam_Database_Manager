<script setup lang="ts">
import SpecimenLine from './SpecimenLine.vue'
import { useAutoSaveHold } from '../composables/useAutoSaveHold'
import ChoiceField from './ChoiceField.vue'
import { computed, nextTick, ref, watch } from 'vue'
import { X, Lock, ExternalLink, Trash2, ChevronLeft, ChevronRight, ChevronDown, Search } from 'lucide-vue-next'
import InsectaryIdFix from './InsectaryIdFix.vue'
import { displayValue, normalizeInput } from '../lib/cells'
import { appHref } from '../lib/appRoot'
import { isSumField } from '../lib/sums'
import type { CellValue, Field, TableRow } from '../lib/types'
import { type PendingCreate, usePending } from '../stores/pending'
import { useSession } from '../stores/session'
import { intlLocale, t } from '../lib/i18n'
import { formSections, isNoteField, noteGroups } from '../lib/rowForm'
import { persistentRef } from '../lib/persist'
import { useKeyboard } from '../composables/usePhone'

/** Vertical view of one row: the easiest way to edit a record on a phone. */
const props = defineProps<{
  module: string
  rowId: string
  rows: TableRow[]
  creates: PendingCreate[]
  columns: Field[]
  options: Record<string, string[]>
  lockedFields: string[]
  createFormulas: string[]
  labelField?: string
  /** In place of the grid (a phone's form view): one row at a time, in sections, with previous / next and «Ir a…». */
  inline?: boolean
  /** The rows in the grid's order, for previous / next and «Ir a…». */
  order?: { id: string; row: number; label: string; hint: string }[]
}>()
const emit = defineEmits<{ close: []; changed: []; removeCreate: [clientId: string]; go: [id: string] }>()

// Where this row sits in the grid's order.
const at = computed(() => (props.order || []).findIndex(o => o.id === props.rowId))
const count = (n: number) => n.toLocaleString(intlLocale())
function go(step: number) {
  const next = (props.order || [])[at.value + step]
  if (next) emit('go', next.id)
}

// «Ir a…»: a search at the top of the form, so the phone's keyboard never covers it; its list ends above the keyboard.
const jumpOpen = ref(false)
const jumpText = ref('')
const jumpInput = ref<HTMLInputElement>()
const jumpList = ref<HTMLElement>()
const jumpButton = ref<HTMLButtonElement>()
const fieldsBox = ref<HTMLElement>()
const keyboard = useKeyboard()
const listTop = ref(0)
const listMax = computed(() => Math.max(132, keyboard.visibleBottom.value - listTop.value - 8))
const jumpMatches = computed(() => {
  const q = jumpText.value.trim().toLowerCase()
  const all = props.order || []
  if (!q) return all.slice(0, 20)
  return all.filter(o => o.label.toLowerCase().startsWith(q) || String(o.row).startsWith(q)).slice(0, 20)
})
async function openJump() {
  jumpOpen.value = true
  await nextTick()
  jumpInput.value?.focus()
  measureList()
}
function closeJump() {
  jumpOpen.value = false
  jumpText.value = ''
  jumpButton.value?.focus()
}
function measureList() {
  if (jumpList.value) listTop.value = jumpList.value.getBoundingClientRect().top
}
watch([keyboard.visibleTop, keyboard.visibleBottom], () => jumpOpen.value && measureList())
function jump(id: string) {
  jumpOpen.value = false
  jumpText.value = ''
  emit('go', id)
  // A jump is a new record: start at its top.
  nextTick(() => fieldsBox.value?.scrollTo({ top: 0 }))
}
function jumpFirst() {
  const first = jumpMatches.value[0]
  if (first && jumpText.value.trim()) jump(first.id)
}

// The form's sections (a phone's form view), each folded or open as last left on this device, per sheet. The side
// form: the ID and the note first (the field people open a row to write), then the rest in the sheet's order.
const sections = computed(() =>
  props.inline
    ? formSections(props.columns, session.module(props.module)?.identityFields ?? [])
    : noteGroups(props.columns, session.module(props.module)?.identityFields ?? []),
)
const folds = persistentRef<Record<string, Record<string, boolean>>>('form-sections', {}, { lasting: true })
const isOpen = (key: string, folded: boolean) => !(folds.value[props.module]?.[key] ?? folded)
function toggle(key: string, folded: boolean) {
  folds.value = { ...folds.value, [props.module]: { ...folds.value[props.module], [key]: isOpen(key, folded) } }
}
const dirtyIn = (fields: Field[]) => (row.value ? fields.filter(f => pending.isDirty(row.value!.id, f.key)).length : 0)

const pending = usePending()
if (!props.inline) useAutoSaveHold(pending)
const session = useSession()
const message = ref('')
// A validation message belongs to the row it came from.
watch(() => props.rowId, () => (message.value = ''))

const row = computed(() => props.rows.find(r => r.id === props.rowId))
const created = computed(() => props.creates.find(c => c.clientId === props.rowId))
const formulas = computed(() => new Set(row.value ? row.value.formulas : props.createFormulas))
const title = computed(() => {
  const key = props.labelField || session.module(props.module)?.identityFields[0]
  const values = row.value?.values || created.value?.values || {}
  return String((key && values[key]) || (row.value ? t('Fila {row}', { row: row.value.row }) : t('Fila nueva')))
})
/** A saved butterfly's Insectary ID can be corrected from its Insectary_data or Collection_data row. */
const insectaryId = computed(() => {
  if (!row.value?.observed || !session.canEdit || !['Insectary_data', 'Collection_data'].includes(props.module)) return ''
  const id = String(row.value.values.Insectary_ID ?? '').trim()
  return /^(|NA|N\/A)$/i.test(id) ? '' : id
})
const sourceUrl = computed(() => {
  const mod = session.module(props.module)
  if (!row.value || !mod || !session.settings?.sheetUrl) return null
  return `${session.settings.sheetUrl}#gid=${mod.sheetId}&range=A${row.value.row}`
})

function current(field: Field): CellValue {
  if (created.value) return created.value.values[field.key] ?? null
  return row.value ? pending.value(row.value, field.key) : null
}
/**
 * Why this cell will not be saved (a value the sheet refuses, or a save it answered no to), as the save bar says it.
 * Shown under the field: on a phone the form covers the grid and the bar, so it would otherwise look like a normal edit.
 */
function issue(field: Field): string {
  const id = created.value?.clientId ?? row.value?.id
  if (!id) return ''
  const key = `${id}:${field.key}`
  const text = pending.problems[key] || pending.errors[key] || ''
  // The field's name is just above: not said twice.
  return text.startsWith(`${field.key}: `) ? text.slice(field.key.length + 2) : text
}
function editable(field: Field) {
  return (
    session.canEdit &&
    !pending.tubeRows.has(props.rowId) &&
    !field.readonly &&
    !props.lockedFields.includes(field.key) &&
    (!formulas.value.has(field.key) || isSumField(props.module, field.key))
  )
}
function change(field: Field, text: string) {
  if (!editable(field)) return
  const result = normalizeInput(text, field, props.module)
  if (!result.ok) {
    message.value = result.message
    return
  }
  message.value = ''
  if (created.value) pending.updateCreate(created.value.clientId, field.key, result.value)
  else if (row.value) {
    const key = props.labelField || session.module(props.module)?.identityFields[0]
    pending.setCell(props.module, row.value, String((key && row.value.values[key]) || ''), field.key, result.value)
  }
  emit('changed')
}
</script>

<template>
  <div
    :class="inline ? 'rowform relative flex h-full flex-col' : 'fixed inset-0 z-40 flex justify-end bg-black/30'"
    @click.self="!inline && emit('close')"
  >
    <aside :class="inline ? 'flex min-h-0 flex-1 flex-col bg-surface' : 'flex h-full w-full max-w-md flex-col bg-surface shadow-xl'">
      <header v-if="inline" class="flex items-center gap-2 border-b border-stone-200 py-1 pr-1 pl-3">
        <h2 class="min-w-0 flex-1 truncate">
          <span class="font-semibold">{{ title }}</span>
          <SpecimenLine :id="rowId" :label="title" :sheet="module" />
          <span class="ml-2 text-xs text-fg-muted tabular-nums">
            {{ row ? $t('fila {row}', { row: row.row }) : $t('se creará al guardar') }}
            <template v-if="order && at >= 0"> · {{ $t('{at} de {n}', { at: count(at + 1), n: count(order.length) }) }}</template>
          </span>
        </h2>
        <a v-if="sourceUrl" :href="sourceUrl" target="_blank" rel="noopener" class="btn-ghost" :title="$t('Abrir en Google Sheets')">
          <ExternalLink :size="18" />
        </a>
        <button
          v-if="created"
          class="btn-ghost text-red-700"
          :title="$t('Quitar fila nueva')"
          @click="emit('removeCreate', created.clientId)"
        >
          <Trash2 :size="18" />
        </button>
      </header>
      <header v-else class="flex items-center gap-2 border-b border-stone-200 px-4 py-3">
        <div class="min-w-0 flex-1">
          <h2 class="truncate text-lg font-semibold">{{ title }}</h2>
          <SpecimenLine :id="rowId" :label="title" :sheet="module" />
          <p class="text-xs text-stone-500">
            {{ module }}{{ row ? ` · ${$t('fila {row}', { row: row.row })}` : ` · ${$t('se creará al guardar')}` }}
          </p>
        </div>
        <a
          v-if="sourceUrl"
          :href="sourceUrl"
          target="_blank"
          rel="noopener"
          class="btn-ghost"
          :title="$t('Abrir en Google Sheets')"
        >
          <ExternalLink :size="18" />
        </a>
        <button
          v-if="created"
          class="btn-ghost text-red-700"
          :title="$t('Quitar fila nueva')"
          @click="emit('removeCreate', created.clientId)"
        >
          <Trash2 :size="18" />
        </button>
        <button class="btn-ghost" :title="$t('Cerrar')" @click="emit('close')"><X :size="20" /></button>
      </header>
      <p v-if="message" class="bg-red-50 px-4 py-2 text-sm text-red-800">{{ message }}</p>
      <a v-if="pending.tubeRows.has(rowId)" :href="appHref('/tubos')" class="flex min-h-11 items-center px-3 text-brand-text underline" @click="emit('close')">{{ $t('Revisa el lote en Tubos.') }}</a>
      <InsectaryIdFix v-else-if="insectaryId" :key="insectaryId" :id="insectaryId" @done="emit('close')" />
      <div ref="fieldsBox" class="rowform-fields flex-1 overflow-y-auto" :class="inline ? 'pb-2' : 'px-4 py-2'">
        <section
          v-for="section in sections"
          :key="`${rowId}/${section.key}`"
          :class="{ 'rowform-section': section.title, 'rowform-first mb-2 border-b-2 border-border-strong': section.key === 'first' }"
        >
          <button
            v-if="section.title"
            type="button"
            class="rowform-section-head sticky top-0 z-1 flex min-h-11 w-full items-center gap-2 border-b border-stone-200 bg-surface-sunken px-3 text-left text-sm font-semibold"
            :aria-expanded="isOpen(section.key, section.folded)"
            @click="toggle(section.key, section.folded)"
          >
            <ChevronDown
              :size="16"
              class="flex-none text-fg-muted transition-transform motion-reduce:transition-none"
              :class="{ '-rotate-90': !isOpen(section.key, section.folded) }"
            />
            <span class="min-w-0 flex-1 truncate">{{ $t(section.title) }}</span>
            <span
              v-if="dirtyIn(section.fields)"
              class="rounded border border-amber-600 bg-amber-50 px-1.5 text-xs font-medium text-amber-900"
              :title="$tn(dirtyIn(section.fields), '{n} cambio sin guardar en esta sección', '{n} cambios sin guardar en esta sección')"
              >{{ dirtyIn(section.fields) }}</span
            >
            <span class="text-xs font-normal text-fg-muted tabular-nums">{{ section.fields.length }}</span>
          </button>
          <div v-show="isOpen(section.key, section.folded)" :class="{ 'px-3': inline }">
            <label v-for="field in section.fields" :key="field.key" class="block border-b border-stone-100 py-2">
              <span class="flex items-center gap-1 text-xs font-medium text-fg-muted">
                <template v-if="isNoteField(field.key)">
                  <span class="text-sm font-semibold text-fg">{{ $t('Nota') }}</span>
                  <span class="font-normal text-fg-subtle">{{ field.key }}</span>
                </template>
                <template v-else>{{ field.key }}</template>
                <Lock v-if="!editable(field)" :size="12" class="text-stone-400" />
                <span v-if="row && pending.isDirty(row.id, field.key)" class="ml-auto text-amber-700">
                  {{ $t('antes: {value}', { value: displayValue(row.values[field.key], field) || $t('vacío') }) }}
                </span>
              </span>
              <!-- Columns with a list of values: the grid's dropdown (typed values are completed to the first suggestion). -->
              <div v-if="editable(field) && options[field.key]?.length" class="mt-1">
                <ChoiceField
                  class="field-input"
                  :class="{ 'is-dirty': row && pending.isDirty(row.id, field.key) }"
                  :model-value="displayValue(current(field), field)"
                  :options="options[field.key]"
                  @update:model-value="change(field, $event)"
                />
              </div>
              <input
                v-else-if="editable(field)"
                class="field-input mt-1 placeholder:italic"
                :class="{ 'is-dirty': row && pending.isDirty(row.id, field.key) }"
                :value="displayValue(current(field), field)"
                :placeholder="field.type === 'date' ? $t('d-mmm-aa') : ''"
                @change="change(field, ($event.target as HTMLInputElement).value)"
              />
              <!-- Locked values in the text colour, darker than an empty field's placeholder: they are the row's data; empty: a light «vacío». -->
              <p v-else class="mt-1 min-h-6 text-sm text-fg">
                {{ displayValue(current(field), field)
                }}<span v-if="!displayValue(current(field), field)" class="text-fg-subtle italic">{{ $t('vacío') }}</span>
              </p>
              <p v-if="editable(field) && issue(field)" class="mt-1 text-sm text-red-800" role="alert">{{ issue(field) }}</p>
            </label>
          </div>
        </section>
      </div>
      <!-- Previous / next and «Ir a…», at the bottom where a thumb reaches them. -->
      <nav v-if="inline" class="flex items-center gap-2 border-t border-stone-200 bg-surface px-3 py-2">
        <button type="button" class="btn min-h-11 px-3" :disabled="at <= 0" @click="go(-1)">
          <ChevronLeft :size="18" /> {{ $t('Anterior') }}
        </button>
        <button
          ref="jumpButton"
          type="button"
          class="rowform-jump-open btn min-h-11 flex-1 justify-center"
          :aria-expanded="jumpOpen"
          @click="jumpOpen ? closeJump() : openJump()"
        >
          <Search :size="16" /> {{ $t('Ir a…') }}
        </button>
        <button type="button" class="btn min-h-11 px-3" :disabled="at < 0 || at >= (order?.length || 0) - 1" @click="go(1)">
          {{ $t('Siguiente') }} <ChevronRight :size="18" />
        </button>
      </nav>
      <div
        v-if="inline && jumpOpen"
        class="rowform-jump absolute inset-x-0 top-0 z-10 border-b border-stone-200 bg-surface-raised px-3 pt-2 pb-2 shadow-xl"
        @keydown.esc="closeJump"
      >
        <div class="flex items-end gap-2">
          <label class="block min-w-0 flex-1 text-xs font-medium text-fg-muted">
            {{ $t('Ir a la fila: escribe su ID o su número de fila') }}
            <input
              ref="jumpInput"
              v-model="jumpText"
              class="field-input mt-1"
              type="text"
              enterkeyhint="go"
              autocomplete="off"
              placeholder="R6E · 13698"
              @keydown.enter.prevent="jumpFirst"
            />
          </label>
          <button type="button" class="btn-ghost mb-0.5" :title="$t('Cerrar la búsqueda de fila')" :aria-label="$t('Cerrar la búsqueda de fila')" @click="closeJump">
            <X :size="20" />
          </button>
        </div>
        <ul ref="jumpList" class="mt-2 overflow-y-auto overscroll-contain" :style="{ maxHeight: `${listMax}px` }">
          <li v-for="o in jumpMatches" :key="o.id">
            <button
              type="button"
              class="flex min-h-11 w-full items-center gap-3 border-b border-stone-100 px-1 text-left"
              @click="jump(o.id)"
            >
              <span class="w-16 shrink-0 truncate font-semibold">{{ o.label || '—' }}</span>
              <span class="w-14 shrink-0 text-right text-xs text-fg-muted tabular-nums">{{ o.row }}</span>
              <span class="min-w-0 truncate text-sm text-fg-muted">{{ o.hint }}</span>
            </button>
          </li>
          <li v-if="!jumpMatches.length" class="py-2 text-sm text-fg-muted">{{ $t('Ninguna fila con ese ID o número.') }}</li>
        </ul>
      </div>
    </aside>
  </div>
</template>
