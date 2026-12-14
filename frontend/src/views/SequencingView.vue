<script setup lang="ts">
import { computed, onMounted, ref, shallowRef, watch } from 'vue'
import { ChevronDown, ExternalLink, Search } from 'lucide-vue-next'
import { api } from '../lib/api'
import { intlLocale, t } from '../lib/i18n'

interface Label {
  id: string
  names: string[]
  reports: string[]
  tissues: [string, string][]
  submitted: boolean
  runs: [string, number, string | null][]
  collection: 'matched' | 'missing' | 'unknown'
  archived?: boolean
  countries?: string
  ithomiini?: boolean
  links?: string[]
}
interface Snapshot {
  mirror: string
  fetched: string
  species: number
  unavailable: string[]
  rows: Label[]
}

const data = shallowRef<Snapshot>()
const failed = ref(false)
const query = ref('')
const scope = ref('unmatched')
const evidence = ref('all')
const limit = ref(40)
const rows = computed(() => data.value?.rows || [])
const groups = computed(() => [
  { id: 'all', label: t('Todos los registros ToLID'), rows: rows.value },
  { id: 'missing', label: t('Falta el ToLID en la colección'), rows: rows.value.filter(r => r.collection === 'missing') },
  { id: 'unmatched', label: t('Posibles Ithomiini sin otra clave'), rows: rows.value.filter(r => r.ithomiini && !r.links?.length) },
  {
    id: 'mechanitis',
    label: t('Mechanitis secuenciadas sin coincidencia por ToLID'),
    rows: rows.value.filter(r => r.collection === 'missing' && r.runs.length && r.names.some(n => n.startsWith('Mechanitis '))),
  },
])
const overlap = computed(() => {
  const unmatched = new Set(groups.value.find(g => g.id === 'unmatched')!.rows.map(r => r.id))
  return groups.value.find(g => g.id === 'mechanitis')!.rows.filter(r => unmatched.has(r.id)).length
})
type StageId = 'sequenced' | 'manifest' | 'tissue' | 'unverified'
function stageOf(r: Label): StageId {
  if (r.runs.length) return 'sequenced'
  if (r.submitted) return 'manifest'
  if (r.tissues.length) return 'tissue'
  return 'unverified'
}
const stages = computed(() => [
  { id: 'all', label: t('Todas las etapas'), test: () => true },
  { id: 'sequenced', label: t('Secuenciado'), test: (r: Label) => stageOf(r) === 'sequenced' },
  { id: 'manifest', label: t('Solo en manifiesto'), test: (r: Label) => stageOf(r) === 'manifest' },
  { id: 'tissue', label: t('Solo tejido'), test: (r: Label) => stageOf(r) === 'tissue' },
  { id: 'unverified', label: t('Sin verificar'), test: (r: Label) => stageOf(r) === 'unverified' },
])
const selected = computed(() => groups.value.find(g => g.id === scope.value)!)
const matches = computed(() => {
  const keyword = query.value.toLowerCase().trim()
  const stage = stages.value.find(s => s.id === evidence.value)!
  return selected.value.rows.filter(
    r => stage.test(r) && (!keyword || [r.id, ...r.names, r.countries, ...r.tissues.flat()].join(' ').toLowerCase().includes(keyword)),
  )
})
watch([scope, query, evidence], () => (limit.value = 40))

function choose(id: string) {
  scope.value = id
  limit.value = 40
  query.value = ''
  evidence.value = 'all'
}
function linkName(key: string) {
  if (key === 'collection') return t('Muestra o tubo de la colección')
  if (key === 'insectary') return t('Muestra o tubo del insectario')
  return t('ID del espécimen')
}
function platforms(r: Label) {
  return [...new Set(r.runs.map(run => run[0]))].join(' + ')
}
async function load() {
  failed.value = false
  try {
    data.value = await api<Snapshot>('research/sequencing')
  } catch {
    failed.value = true
  }
}
onMounted(load)
</script>

<template>
  <section class="h-full overflow-y-auto bg-canvas text-sm text-fg">
    <div class="mx-auto max-w-6xl space-y-3 p-3 sm:p-5">
      <h1 class="text-xl font-semibold text-brand-text">{{ $t('Secuenciación y ToLIDs') }}</h1>
      <p>{{ $t('Compara los ToLIDs con Collection_data y los registros del insectario.') }}</p>
      <div v-if="failed" role="alert" class="flex flex-wrap items-center gap-3">
        {{ $t('No se pudo cargar el informe de secuenciación.') }}
        <button class="btn min-h-11" @click="load">{{ $t('Reintentar') }}</button>
      </div>
      <p v-else-if="!data" role="status">{{ $t('Cargando…') }}</p>
      <template v-else>
        <details class="rounded-lg border border-border-strong bg-surface">
          <summary class="flex min-h-11 cursor-pointer list-none items-center justify-between gap-2 px-3 py-2 text-fg-muted">
            <span>ToLQC · {{ $t('{count} de {n} informes de Meier', { count: data.species - data.unavailable.length, n: data.species }) }} <span class="inline-block whitespace-nowrap">· {{ data.fetched }}</span></span>
            <span class="flex items-center gap-1 font-medium text-brand-text">{{ $t('Fuentes') }} <ChevronDown class="size-4" /></span>
          </summary>
          <div class="space-y-2 border-t border-border px-3 py-2 leading-5">
            <p>{{ $t('Cada ToLID se cuenta una vez. Varios ToLIDs pueden corresponder al mismo individuo.') }}</p>
            <p>{{ $t('Un tubo con tejido registrado en Sanger no garantiza que aún quede material. Un envío corresponde a un ToLID del manifiesto de junio de 2026.') }}</p>
            <p>{{ $t('Solo se confirma una secuencia cuando ToLQC informa un rendimiento mayor que cero. Esto no confirma la cobertura ni la calidad.') }}</p>
            <p>{{ $t('La comparación con Collection_data usa el ToLID exacto de la copia del {date}. Solo se comprobaron los identificadores il del manifiesto. La clasificación de Ithomiini se basa en el género.', { date: data.mirror.slice(0, 10) }) }}</p>
            <p>{{ $t('Si falta un resultado en el informe de la especie, se indica cualquier rendimiento positivo del archivo de plataformas de ToLQC del 11 de diciembre de 2026.') }}</p>
            <p v-if="data.unavailable.length">{{ $t('Informes sin acceso') }} ({{ data.unavailable.length }}) · {{ data.unavailable.join(', ') }}</p>
            <a class="inline-flex min-h-11 items-center gap-1 font-medium text-brand-text underline" href="https://tolqc.cog.sanger.ac.uk/" target="_blank" rel="noopener noreferrer">
              {{ $t('Índice de ToLQC') }} <ExternalLink class="size-4" />
            </a>
          </div>
        </details>
        <div class="grid grid-cols-2 gap-2 md:grid-cols-4">
          <button
            v-for="g in groups" :key="g.id" :data-group="g.id" :aria-pressed="scope === g.id"
            class="flex min-w-0 flex-col gap-0.5 rounded-lg border px-3 py-2 text-left font-medium leading-tight active:translate-y-px"
            :class="scope === g.id ? 'border-brand bg-brand text-on-brand' : 'border-control bg-surface text-brand-text hover:bg-brand-soft'"
            @click="choose(g.id)"
          >
            <span class="text-xl font-semibold tabular-nums">{{ g.rows.length }}</span>
            {{ g.label }}
          </button>
        </div>
        <p v-if="overlap && (scope === 'unmatched' || scope === 'mechanitis')" class="text-xs text-fg-muted">
          {{ $t('{n} ToLIDs están en ambos grupos prioritarios.', { n: overlap }) }}
        </p>
        <div class="grid items-center gap-2 sm:grid-cols-2">
          <label class="relative">
            <Search aria-hidden="true" class="absolute top-3 left-3 size-5 text-fg-muted" />
            <input v-model="query" class="field-input min-h-11 pl-10" type="search" :placeholder="$t('Especie, país, tubo o ToLID')" :aria-label="$t('Especie, país, tubo o ToLID')" />
          </label>
          <select v-model="evidence" class="field-input min-h-11 min-w-0" :aria-label="$t('Filtrar por etapa')">
            <option v-for="s in stages" :key="s.id" :value="s.id">{{ s.label }} ({{ selected.rows.filter(s.test).length }})</option>
          </select>
        </div>
        <p class="text-fg-muted" role="status">{{ $tn(matches.length, '{n} registro ToLID', '{n} registros ToLID') }} · {{ $t('El tejido registrado no garantiza disponibilidad actual.') }}</p>
        <div class="space-y-2">
          <details v-for="r in matches.slice(0, limit)" :key="r.id" class="rounded-lg border border-border-strong bg-surface">
            <summary class="grid cursor-pointer list-none gap-1.5 rounded-lg px-3 py-2 hover:bg-surface-sunken md:grid-cols-[1.2fr_1fr_1fr] md:items-center">
              <span class="min-w-0">
                <span class="flex items-center justify-between gap-2">
                  <strong class="break-all text-base font-semibold text-brand-text">{{ r.id }}</strong>
                  <ChevronDown class="size-4 shrink-0 md:hidden" />
                </span>
                <i v-if="r.names.length">{{ r.names.join(' / ') }}</i>
                <span v-else class="text-fg-muted">{{ $t('Especie sin confirmar') }}</span>
              </span>
              <span class="grid grid-cols-2 gap-1 text-fg-muted md:grid-cols-1">
                <span>{{ r.tissues.length ? $t('Tejido registrado') : $t('Sin tejido registrado') }}</span>
                <span>{{ r.submitted ? $t('En el manifiesto') : $t('Fuera del manifiesto') }}</span>
              </span>
              <span class="flex items-center justify-between gap-2">
                <span class="grid gap-0.5">
                  <strong v-if="stageOf(r) === 'sequenced'" class="font-medium text-success-text">{{ $t('Secuenciado') }} · {{ platforms(r) }}</strong>
                  <span v-else-if="stageOf(r) === 'manifest'" class="text-fg-muted">{{ $t('Solo en manifiesto') }}</span>
                  <span v-else-if="stageOf(r) === 'tissue'" class="text-fg-muted">{{ $t('Solo tejido') }}</span>
                  <span v-else class="text-fg-muted">{{ $t('Sin verificar') }}</span>
                  <span v-if="r.collection === 'missing'" class="font-medium text-pending-text">{{ $t('Falta el ToLID en Collection_data') }}</span>
                  <span v-else-if="r.collection === 'matched'">{{ $t('ToLID en Collection_data') }}</span>
                  <span v-else class="text-fg-muted">{{ $t('Colección sin verificar') }}</span>
                </span>
                <ChevronDown class="hidden size-4 shrink-0 md:block" />
              </span>
            </summary>
            <div class="space-y-1 border-t border-border px-3 py-2">
              <p v-if="!r.reports.length && !r.archived" class="text-fg-muted">{{ $t('No se encontró un informe de ToLQC accesible para este ToLID.') }}</p>
              <p v-if="r.countries">{{ r.countries }}</p>
              <p v-if="r.links?.length">{{ $t('Posible coincidencia') }} · {{ r.links.map(linkName).join(', ') }}</p>
              <p v-else-if="r.links">{{ $t('Sin coincidencias por muestra, tubo o espécimen.') }}</p>
              <p v-for="[part, tube] in r.tissues" :key="part + tube">{{ tube }} · {{ part.replaceAll('_', ' ').replaceAll('*', '').toLowerCase() }}</p>
              <p v-if="r.archived" class="font-medium">{{ $t('Archivo de ToLQC del 11 de diciembre de 2026') }}</p>
              <p v-for="([platform, bases, date], index) in r.runs" :key="index" class="tabular-nums">
                <a v-if="r.archived" :href="'https://tolqc.cog.sanger.ac.uk/' + platform.toLowerCase() + '/'" class="underline" target="_blank" rel="noopener noreferrer">{{ platform }}</a>
                <span v-else>{{ platform }}</span> · {{ $t('{n} bases', { n: bases.toLocaleString(intlLocale()) }) }} <span v-if="date">· {{ date }}</span>
              </p>
              <a v-for="slug in r.reports" :key="slug" class="flex min-h-11 items-center gap-2 font-medium text-brand-text underline"
                :href="'https://tolqc.cog.sanger.ac.uk/meier/insects/' + encodeURIComponent(slug) + '/'" target="_blank" rel="noopener noreferrer">
                ToLQC · {{ slug.replaceAll('_', ' ') }} <ExternalLink class="size-4 shrink-0" />
              </a>
            </div>
          </details>
        </div>
        <button v-if="limit < matches.length" class="btn min-h-11 w-full" @click="limit += 40">{{ $t('Mostrar más') }}</button>
        <button v-if="!matches.length" class="btn min-h-11" @click="choose('all')">{{ $t('Quitar filtros') }}</button>
      </template>
    </div>
  </section>
</template>

<style scoped>
details[open] > summary svg {
  transform: rotate(180deg);
}
summary::-webkit-details-marker {
  display: none;
}
</style>
