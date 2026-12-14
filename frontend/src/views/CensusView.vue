<script setup lang="ts">
import { computed, onActivated, onMounted, ref, watch } from 'vue'
import StagedBar from '../components/StagedBar.vue'
import CensusStart from '../components/census/CensusStart.vue'
import CensusRun from '../components/census/CensusRun.vue'
import CensusReview from '../components/census/CensusReview.vue'
import CensusSummary from '../components/census/CensusSummary.vue'
import CensusNotebook from '../components/census/CensusNotebook.vue'
import { useCensus } from '../composables/useCensus'
import { useSheet } from '../composables/useSheet'
import { todayIso } from '../lib/dates'

/**
 * Censo: counting the butterflies of one species alive in the insectary. On
 * paper, they go into a small cage and are released one by one into the big
 * one; for each, someone reads the wing ID, finds it in the notebook and draws
 * a smiley; afterwards the IDs without one are marked disappeared, and the
 * database is updated row by row in the lab.
 *
 * Here: start (or join) a census of a species → mark each butterfly as it is
 * released, from one or several phones at once (CensusRun) → review what is
 * left (CensusReview) → the disappearances wait in the app for «Guardar en
 * Google Sheets» like Emergidos and Clutches (or, with staged saving off, are
 * written to the sheet), and the notebook's lines to copy (CensusSummary).
 * «Actualizar el cuaderno» (CensusNotebook) says what to mark on paper after
 * a day's censuses, for any day and species.
 * The sheet shown carries everyone's entries kept in the app (a butterfly
 * emerged today is on the list; a death kept in the app is not).
 */
const { table, ready, listColumn } = useSheet(ref('Insectary_data'), ref(true), { staged: true })
/** People's initials for the note on each disappearance ("FCH - Franz Chandi"). */
const collectors = computed(() => listColumn('Abbr_name'))
const purposes = computed(() => listColumn('Research_purpose'))
const census = useCensus()
const reviewing = ref(false)
/** «Actualizar el cuaderno» for any day and species, from the start. */
const notebook = ref(false)
const screen = computed(() => {
  const d = census.detail.value
  if (!census.currentId.value) return notebook.value ? 'notebook' : 'start'
  if (!d) return 'loading'
  if (d.census.status !== 'open') return 'summary'
  return reviewing.value ? 'review' : 'run'
})
watch(
  () => census.detail.value?.census.status,
  status => {
    if (status !== 'open') reviewing.value = false
  },
)
onMounted(() => {
  void census.loadOverview()
  if (census.currentId.value) void census.loadDetail()
})
// Back to the tab (it stays alive in the background): what changed meanwhile.
onActivated(() => {
  if (census.currentId.value) void census.loadDetail()
})
function leave() {
  reviewing.value = false
  census.open(null)
}
</script>

<template>
  <div class="flex h-full flex-col bg-stone-50">
    <!-- The disappearances wait in the app with Emergidos and Clutches for «Guardar en Google Sheets» (staged saving on). -->
    <StagedBar />
    <div v-if="census.detail.value?.census.status === 'open' && census.waiting.value.length && !census.busy.value"
      class="max-h-36 shrink-0 overflow-auto border-b border-amber-300 bg-amber-50 px-3" role="alert">
      <div v-for="draft in census.waiting.value" :key="draft.rid" class="flex flex-wrap items-center gap-2 py-1 text-sm">
        <span class="min-w-0 flex-1 break-all">{{ draft.body.insectaryId }} · {{ $t('No se guardó la marca.') }} {{ draft.body.note }}</span>
        <button class="btn h-11" @click="census.mark(draft.body, draft.rid)">{{ $t('Reintentar') }}</button>
        <button class="btn h-11" @click="census.forget(draft.rid)">{{ $t('Quitar') }}</button>
      </div>
    </div>
    <div v-if="(screen === 'loading' && census.detailError.value) || (screen === 'start' && census.overviewError.value)" class="p-4" role="alert">
      <p class="mb-2">{{ $t('No se pudieron cargar los datos.') }}</p>
      <button class="btn h-11" @click="census.currentId.value ? census.loadDetail() : census.loadOverview()">{{ $t('Reintentar') }}</button>
      <button v-if="census.currentId.value" class="btn ml-2 h-11" @click="leave">{{ $t('Volver a los censos') }}</button>
    </div>
    <div v-else class="min-h-0 flex-1">
      <CensusStart v-if="screen === 'start'" @notebook="notebook = true" />
      <CensusNotebook v-else-if="screen === 'notebook'" :day="todayIso()" free @leave="notebook = false" />
      <p v-else-if="screen === 'loading'" class="p-6 text-stone-500">{{ $t('Cargando el censo…') }}</p>
      <CensusRun v-else-if="screen === 'run'" :table="table" :ready="ready" @review="reviewing = true" @leave="leave" />
      <CensusReview
        v-else-if="screen === 'review'"
        :table="table"
        :ready="ready"
        :collectors="collectors"
        :purposes="purposes"
        @back="reviewing = false"
      />
      <CensusSummary v-else :table="table" @leave="leave" />
    </div>
  </div>
</template>
