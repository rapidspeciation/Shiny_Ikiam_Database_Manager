<script setup lang="ts">
import ChoiceField from '../components/ChoiceField.vue'
import DateField from '../components/DateField.vue'
import { computed, ref, type WritableComputedRef } from 'vue'
import { History, PenLine } from 'lucide-vue-next'
import EntryModeToggle from '../components/EntryModeToggle.vue'
import IdPicker from '../components/IdPicker.vue'
import DeathsCards from '../components/deaths/DeathsCards.vue'
import DeathsHighlights from '../components/deaths/DeathsHighlights.vue'
import TabHistory from '../components/history/TabHistory.vue'
import SheetGrid from '../components/SheetGrid.vue'
import { useDeathsState } from '../composables/useDeathsState'
import { useEntryMode } from '../composables/useEntryMode'
import { useSheet } from '../composables/useSheet'
import { isBlank } from '../lib/cells'
import { dayLabel, formatSerial, serialFromIso } from '../lib/dates'
import { notify } from '../lib/notice'
import { buildIndex, searchKey, deathCells, type ChoiceField as DeathField, type DeathChoice } from '../lib/deaths'
import { applyToAll, cardOf } from '../lib/deathsCart'
import { fillIfBlank, orderColumns } from '../lib/rows'
import { useSession } from '../stores/session'
import { usePending } from '../stores/pending'
import { t } from '../lib/i18n'

/**
 * "Registrar Muertes", as cards (the default on every device: search,
 * «Seleccionadas», big buttons; components/deaths/DeathsCards.vue) or as the
 * table: the IDs typed show their rows at once (to look at them), and
 * "Escribir" puts each one's death date and cause in its empty cells. The
 * latest recorded deaths are a separate table below; «Filas para resaltar»
 * (DeathsHighlights) lists the deaths entered since a moment, for the paper
 * notebook. Both modes share what is being registered (useDeathsState): the
 * IDs are the cards', and a date, cause or preservation chosen here applies to
 * all of them and to the next ones.
 */
const MODULE = 'Insectary_data'
const module = ref(MODULE)
const session = useSession()
const pending = usePending()
const { table, ready, options, listColumn } = useSheet(module)
/** People's initials for the notes they add ("FCH - Franz Chandi"). */
const collectors = computed(() => listColumn('Abbr_name'))
const { mode } = useEntryMode('deaths')

// Deaths are usually entered the same day: today by default, with its weekday shown.
const state = useDeathsState()
const { picked, cards, defaults } = state
/** A value chosen in the table: every ID chosen gets it, and so do the next ones. */
const everywhere = <F extends DeathField>(field: F, own: WritableComputedRef<DeathChoice[F]>) =>
  computed<DeathChoice[F]>({
    get: () => own.value,
    set: v => {
      own.value = v
      if (v !== '') cards.value = applyToAll(cards.value, field, v)
    },
  })
const date = everywhere('date', state.date)
const cause = everywhere('cause', state.cause)
const preserved = everywhere('preserved', state.preserved)
const notPreserved = computed({ get: () => !preserved.value, set: v => (preserved.value = !v) })
const recentCount = ref(30)
const showHistory = ref(false)

const ids = computed(() => {
  if (!table.value) return []
  const out: string[] = []
  for (const row of table.value.rows) if (row.observed && row.values.Insectary_ID) out.push(String(row.values.Insectary_ID))
  return [...new Set(out)].reverse()
})
const byMark = computed(() => new Map(buildIndex(table.value?.rows ?? []).map(e => [e.key, e.row])))
const chosenRows = computed(() => picked.value.flatMap(id => byMark.value.get(searchKey(id)) ?? []))
/** The latest recorded deaths, newest death date first, so the tab never opens empty. */
const recentDeaths = computed(() => {
  if (!table.value) return []
  const chosen = new Set(chosenRows.value.map(r => r.id))
  return table.value.rows
    .filter(r => r.observed && typeof r.values.Death_date === 'number' && !chosen.has(r.id))
    .sort((a, b) => (b.values.Death_date as number) - (a.values.Death_date as number) || b.row - a.row)
    .slice(0, recentCount.value)
})
const columns = computed(() =>
  table.value
    ? orderColumns(table.value.columns, [
        'Insectary_ID',
        'Death_date',
        'Death_cause',
        'Notes_Insectary_data',
        'CLUTCH NUMBER',
        'SPECIES',
        'Sex',
      ])
    : [],
)

const dateError = computed(() =>
  date.value && serialFromIso(date.value) === null ? t('Fecha no válida: el año debe estar entre 1990 y 2099') : '',
)

/** A butterfly already recorded dead is probably a mistyped ID (B9 of 2022 instead of B9D). */
function warn(id: string): string | null {
  const row = byMark.value.get(searchKey(id))
  const death = row?.values.Death_date
  return typeof death === 'number'
    ? t('{id} ya murió el {date} ({cause})', {
        id,
        date: formatSerial(death),
        cause: String(row!.values.Death_cause ?? t('sin causa')),
      })
    : null
}

/** Chosen rows whose date or cause is still empty: what "Escribir" would fill. */
const toWrite = computed(() =>
  chosenRows.value.filter(
    r => isBlank(pending.value(r, 'Death_date')) || (cause.value && isBlank(pending.value(r, 'Death_cause'))),
  ),
)

/** Writes the date and cause in the chosen rows' empty cells (as pending edits, to review and save). */
function write() {
  if (!table.value || !chosenRows.value.length) return notify(t('Escribe al menos un Insectary ID'))
  if (dateError.value) return notify(dateError.value, 'error')
  if (!date.value) return notify(t('Elige la fecha de muerte'), 'error')
  let filled = 0
  // The same cells as the cards' «Añadir a muertes» (lib/deaths.ts), so both modes write a death alike,
  // each with its own date, cause and preservation (from the cards, or what was chosen here).
  for (const row of chosenRows.value) {
    const label = String(row.values.Insectary_ID)
    const own = cardOf(cards.value, label)?.choice ?? defaults.value
    const serial = own.date ? serialFromIso(own.date) : null
    for (const cell of deathCells(row, pending.value, { serial, cause: own.cause, notPreserved: !own.preserved }))
      if (fillIfBlank(MODULE, row, label, cell.field, cell.value, cell.overwrite)) filled++
  }
  pending.touch()
  notify(
    filled
      ? t('{n} celdas escritas; revisa y guarda', { n: filled })
      : t('Nada que escribir: esas filas ya tienen fecha y causa'),
  )
}
</script>

<template>
  <DeathsCards v-if="mode === 'cards'" v-model:mode="mode" :table="table" :ready="ready" :options="options" :collectors="collectors" />
  <div v-else class="flex h-full flex-col">
    <div class="toolbar">
      <template v-if="session.canEdit">
      <IdPicker v-model="picked" :options="ids" :loading="!ready" :warn="warn" label="Insectary IDs" />
      <label>
        <span class="field-label">{{ $t('Fecha de muerte') }}</span>
        <DateField v-model="date" class="field-input" />
        <span v-if="dateError" class="block text-xs text-red-700">{{ dateError }}</span>
        <span v-else-if="date" class="block text-xs text-stone-600">{{ dayLabel(date) }}</span>
        <span v-else class="block text-xs text-amber-800">{{ $t('Elige la fecha') }}</span>
      </label>
      <label class="min-w-44">
        <span class="field-label">{{ $t('Causa por defecto') }}</span>
        <ChoiceField
          v-model="cause"
          class="field-input"
          :options="options.Death_cause || []"
          :placeholder="$t('p. ej. {example}', { example: 'Natural' })"
        />
      </label>
      <label
        class="flex max-w-64 items-center gap-2 pb-1.5 text-xs"
        :title="
          $t(
            'Para muertes no sacrificadas y filas sin CAM ID ni tubo: deja vacíos los campos de muestra (NA / NOT_COLLECTED). Sin seleccionar, solo escribe fecha y causa: el CAM ID y el tubo se completan en Tubos o en las tarjetas.',
          )
        "
      >
        <input v-model="notPreserved" type="checkbox" /> {{ $t('Sin preservar: sin CAM ni tubos') }}
      </label>
      <button
        class="btn-primary"
        :disabled="!chosenRows.length"
        :title="
          chosenRows.length
            ? $t('Escribe la fecha y la causa en las celdas vacías de los {n} IDs elegidos', { n: chosenRows.length })
            : $t('Escribe primero los Insectary IDs')
        "
        @click="write"
      >
        <PenLine :size="15" /> {{ $t('Escribir fecha y causa')
        }}<template v-if="chosenRows.length"> ({{ chosenRows.length }})</template>
      </button>
      </template>
      <button class="btn ml-auto" :title="$t('Historial de Muertes')" @click="showHistory = true">
        <History :size="15" /> {{ $t('Historial') }}
      </button>
      <EntryModeToggle v-model="mode" />
    </div>
    <div class="flex min-h-0 flex-1 flex-col">
      <!-- The deaths entered since a moment, to highlight their rows in the paper notebook. -->
      <DeathsHighlights class="max-h-[50%] shrink-0 overflow-y-auto border-b-4 border-stone-200 !pt-1 !pb-2" />
      <p v-if="!ready" class="p-6 text-stone-500">{{ $t('Cargando {sheet}…', { sheet: 'Insectary_data' }) }}</p>
      <template v-else>
        <section v-if="chosenRows.length" class="flex max-h-[55%] shrink-0 flex-col border-b-4 border-stone-200">
          <p class="hint px-4 py-1">
            <strong>{{ $t('IDs elegidos ({n})', { n: chosenRows.length }) }}</strong>
            <template v-if="toWrite.length">
              ·
              {{
                $t('{n} sin fecha o causa: «Escribir fecha y causa» las completa (solo celdas vacías o NA).', {
                  n: toWrite.length,
                })
              }}</template
            >
            <template v-else> · {{ $t('ya tienen fecha y causa.') }}</template>
          </p>
          <SheetGrid
            :module="MODULE"
            :rows="chosenRows"
            :columns="columns"
            :options="options"
            :frozen="['Insectary_ID']"
            :header-filters="false"
            :newest-first="false"
            :height="`${Math.min(chosenRows.length, 10) * 2.25 + 2.5 + 3}rem`"
            label-field="Insectary_ID"
            @notice="notify"
          />
        </section>
        <p class="hint px-4 py-1">
          <strong>{{ $t('Últimas {n} muertes registradas', { n: recentDeaths.length }) }}</strong>
          <button class="hit-target ml-1 underline" @click="recentCount += 30">{{ $t('ver más') }}</button>
        </p>
        <p v-if="!recentDeaths.length" class="p-6 text-stone-500">{{ $t('No hay muertes registradas.') }}</p>
        <div v-else class="min-h-0 flex-1">
          <SheetGrid
            :module="MODULE"
            :rows="recentDeaths"
            :columns="columns"
            :options="options"
            :frozen="['Insectary_ID']"
            :header-filters="false"
            :newest-first="false"
            label-field="Insectary_ID"
            @notice="notify"
          />
        </div>
      </template>
    </div>
    <TabHistory v-if="showHistory" :title="$t('Historial de Muertes')" purpose="muertes" @close="showHistory = false" />
  </div>
</template>
