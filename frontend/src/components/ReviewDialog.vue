<script setup lang="ts">
import SpecimenLine from './SpecimenLine.vue'
import { useAutoSaveHold } from '../composables/useAutoSaveHold'
import { computed, onBeforeUnmount, ref } from 'vue'
import { X, Save, RotateCcw } from 'lucide-vue-next'
import { displayValue } from '../lib/cells'
import { appHref } from '../lib/appRoot'
import { usePending } from '../stores/pending'
import { useSession } from '../stores/session'
import { useTables } from '../stores/tables'

/** Lists every pending change as before → after, like "Subir cambios" did. */
const emit = defineEmits<{ close: []; save: [reason: string] }>()
const pending = usePending()
useAutoSaveHold(pending)
const session = useSession()
const tables = useTables()
const reason = ref('')

const fieldOf = (module: string, key: string) => session.module(module)?.fields.find(f => f.key === key)
const edits = computed(() =>
  Object.values(pending.edits).map(e => ({
    ...e,
    fields: Object.keys(e.values).map(field => ({
      field,
      before: displayValue(e.before[field], fieldOf(e.module, field)),
      after: displayValue(e.values[field], fieldOf(e.module, field)),
      error: pending.issues[`${e.id}:${field}`],
    })),
    rowError: pending.issues[`${e.id}:*`],
  })),
)

function revert(id: string, module: string, field: string) {
  const row = tables.row(module, id)
  const edit = pending.edits[id]
  if (!row || !edit) return
  pending.setCell(module, row, edit.label, field, row.values[field] ?? null)
  pending.touch()
}
function removeCreate(clientId: string) {
  pending.removeCreate(clientId)
  pending.touch()
}
function createErrors(clientId: string) {
  return Object.entries(pending.issues)
    .filter(([key]) => key.startsWith(`${clientId}:`))
    .map(([, message]) => message)
}
// Escape closes the dialog, as any dialog.
const onKey = (e: KeyboardEvent) => e.key === 'Escape' && emit('close')
window.addEventListener('keydown', onKey)
onBeforeUnmount(() => window.removeEventListener('keydown', onKey))
</script>

<template>
  <div class="fixed inset-0 z-40 grid place-items-center bg-black/40 p-2" @click.self="emit('close')">
    <section class="flex max-h-[92vh] w-full max-w-3xl flex-col rounded-lg bg-surface shadow-xl">
      <header class="flex items-center border-b border-stone-200 px-4 py-3">
        <h2 class="flex-1 text-lg font-semibold">{{ $t('Revisar cambios antes de guardar') }}</h2>
        <button class="btn-ghost" @click="emit('close')"><X :size="20" /></button>
      </header>
      <div class="flex-1 overflow-y-auto px-4 py-3">
        <p v-if="!pending.changeCount" class="text-stone-500">{{ $t('No hay cambios pendientes.') }}</p>
        <div v-for="edit in edits" :key="edit.id" class="mb-3">
          <h3 class="text-sm font-semibold">
            {{ edit.label || $t('(sin ID)') }}
          <SpecimenLine :id="edit.id" :label="edit.label" :sheet="edit.module" />
            <span class="font-normal text-stone-500"
              >· {{ $t('{sheet} fila {row}', { sheet: edit.module, row: edit.row }) }}</span
            >
          </h3>
          <a v-if="pending.tubeRows.has(edit.id)" :href="appHref('/tubos')" class="text-brand-text underline" @click="emit('close')">{{ $t('Revisa el lote en Tubos.') }}</a>
          <p v-if="edit.rowError" class="text-sm text-red-700">{{ edit.rowError }}</p>
          <table class="mt-1 w-full table-fixed text-sm [overflow-wrap:anywhere]">
            <tbody>
              <tr v-for="f in edit.fields" :key="f.field" class="border-t border-stone-100" :class="{ 'bg-red-50': f.error }">
                <td class="w-1/3 py-1 pr-2 text-stone-600">{{ f.field }}</td>
                <td class="py-1 pr-2 text-stone-500 line-through decoration-stone-300">{{ f.before || $t('vacío') }}</td>
                <td class="py-1 pr-2 font-medium">{{ f.after || $t('vacío') }}</td>
                <td class="w-12 text-right">
                  <button class="btn-ghost min-h-11 min-w-11" :disabled="pending.saving || pending.tubeRows.has(edit.id) || pending.isQueued(edit.id, f.field)" :title="$t('Quitar este cambio')" @click="revert(edit.id, edit.module, f.field)">
                    <RotateCcw :size="14" />
                  </button>
                </td>
              </tr>
              <tr v-for="f in edit.fields.filter(x => x.error)" :key="`${f.field}-error`">
                <td colspan="4" class="pb-1 text-xs text-red-700">{{ f.field }}: {{ f.error }}</td>
              </tr>
            </tbody>
          </table>
        </div>
        <div v-for="c in pending.creates" :key="c.clientId" class="mb-3">
          <h3 class="text-sm font-semibold">
            {{ $t('Fila nueva {label}', { label: c.label }) }} <span class="font-normal text-stone-500">· {{ c.module }}</span>
            <button class="ml-2 text-xs text-red-700 underline" :disabled="pending.saving || pending.isQueued(c.clientId)" @click="removeCreate(c.clientId)">{{ $t('quitar') }}</button>
          </h3>
          <p v-for="m in createErrors(c.clientId)" :key="m" class="text-sm text-red-700">{{ m }}</p>
          <p class="text-sm text-stone-700">
            <span v-for="(value, key) in c.values" :key="key" class="mr-3 inline-block">
              <span class="text-stone-500">{{ key }}:</span> {{ displayValue(value, fieldOf(c.module, String(key))) }}
            </span>
          </p>
        </div>
      </div>
      <label class="flex min-h-11 items-center gap-2 px-4 text-sm">
        <input type="checkbox" :checked="pending.autoSave" @change="pending.setAutoSave(($event.target as HTMLInputElement).checked)" />
        {{ $t('Guardar automáticamente') }}
      </label>
      <footer class="flex flex-wrap items-end gap-2 border-t border-stone-200 px-4 py-3">
        <label class="min-w-48 flex-1">
          <span class="field-label">{{ $t('Nota para el historial (opcional)') }}</span>
          <input v-model="reason" class="field-input" :placeholder="$t('p. ej. ronda del lunes')" />
        </label>
        <button class="btn-primary min-h-11" :disabled="pending.saving || !pending.savableCount" @click="emit('save', reason)">
          <Save :size="15" /> {{ pending.saving ? $t('Guardando…') : $tn(pending.savableCount, 'Guardar {n} cambio', 'Guardar {n} cambios') }}
        </button>
      </footer>
    </section>
  </div>
</template>
