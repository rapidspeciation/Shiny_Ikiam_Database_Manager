<script setup lang="ts">
import { computed, ref, watch } from 'vue'
import { useRoute, useRouter } from 'vue-router'
import {
  BellRing,
  CheckCheck,
  ChevronLeft,
  ChevronRight,
  Download,
  Lightbulb,
  ListChecks,
  RefreshCw,
  Search,
  SlidersHorizontal,
  Wand2,
  X,
} from 'lucide-vue-next'
import ChoiceField from '../components/ChoiceField.vue'
import ScrollRow from '../components/ScrollRow.vue'
import DateField from '../components/DateField.vue'
import IssueCard from '../components/review/IssueCard.vue'
import PhotoViewer from '../components/review/PhotoViewer.vue'
import SuggestionsPanel from '../components/review/SuggestionsPanel.vue'
import SolvedPanel from '../components/review/SolvedPanel.vue'
import AlertsPanel from '../components/review/AlertsPanel.vue'
import { api } from '../lib/api'
import { errorText, notify } from '../lib/notice'
import { STATUSES, groupLabel as labelOf, type AlertsData, type Issue, type ReviewPage, type Verdict } from '../lib/review'
import { useSession } from '../stores/session'
import { t, tn } from '../lib/i18n'

/**
 * Revisión: every inconsistency of the workbook and of the specimen photos as a
 * card, judged by people (aceptar / rechazar / otro valor). Accepted fixes wait
 * until someone asks T3 ("aplica las correcciones acordadas") or prepares the
 * proposal here; either way a person confirms it before anything is written.
 * The filters live in the address, so a view can be shared or linked (Tablas).
 * Beside the problems: Sugerencias (corrections the app computes, read only),
 * Resueltos (what the sheet no longer has) and Alertas (CAM ranges running out,
 * the 30-preserved rule), each its own view (?vista=…).
 */
const session = useSession()
const route = useRoute()
const router = useRouter()
const PAGE = 25

const q = (key: string) => String(route.query[key] ?? '')
/** '' (the problems), sugerencias, resueltos or alertas. */
const view = ref(q('vista'))
const VIEWS = [
  { key: '', label: 'Problemas', icon: ListChecks },
  { key: 'sugerencias', label: 'Sugerencias', icon: Lightbulb },
  { key: 'resueltos', label: 'Resueltos', icon: CheckCheck },
  { key: 'alertas', label: 'Alertas', icon: BellRing },
]
const kind = ref(q('tipo'))
const sheet = ref(q('hoja'))
const person = ref(q('persona'))
const from = ref(q('desde'))
const to = ref(q('hasta'))
const status = ref(q('estado') || 'pending')
const group = ref(q('lote'))
const search = ref(q('q'))
// Newest first by default: recent problems are the easiest to sort out.
const sort = ref(q('orden') || 'recent')
const offset = ref(0)
const page = ref<ReviewPage | null>(null)
const loading = ref(false)
const busy = ref(false)
const list = ref<HTMLElement>()
const showFilters = ref(false)
const viewer = ref<{ photos: { id: string; name: string }[]; index: number } | null>(null)

const filters = computed(() => ({
  tipo: kind.value,
  hoja: sheet.value,
  persona: person.value,
  desde: from.value,
  hasta: to.value,
  estado: status.value === 'pending' ? '' : status.value,
  lote: group.value,
  q: search.value,
  orden: sort.value === 'recent' ? '' : sort.value,
}))
function params(extra: Record<string, string> = {}) {
  const out = new URLSearchParams({
    limit: String(PAGE),
    offset: String(offset.value),
    status: status.value,
    sort: sort.value,
    ...extra,
  })
  const map: Record<string, string> = {
    kind: kind.value,
    sheet: sheet.value,
    person: person.value,
    from: from.value,
    to: to.value,
    group: group.value,
    q: search.value,
  }
  for (const [k, v] of Object.entries(map)) if (v) out.set(k, v)
  return out
}
// Keep judged cards on screen for undo, but only matching cards still occupy
// positions in the next server query.
const remaining = computed(() => page.value?.issues.filter(i =>
  status.value === 'all' || (i.verdict?.verdict ?? 'pending') === status.value,
).length ?? 0)
const nextOffset = computed(() => (page.value?.offset ?? 0) + remaining.value)
function nextPage() {
  if (nextOffset.value === offset.value) void load()
  else offset.value = nextOffset.value
}
let generation = 0
const loadError = ref('')
async function load() {
  const mine = ++generation
  loadError.value = ''
  loading.value = true
  try {
    const fresh = await api<ReviewPage>(`review?${params()}`)
    if (mine === generation) page.value = fresh
  } catch (e) {
    if (mine === generation) loadError.value = errorText(e)
  } finally {
    if (mine === generation) loading.value = false
  }
}
/** Counts and the "ready to apply" number after a verdict, keeping the cards on screen (who decided stays visible). */
async function refreshCounts() {
  const mine = generation
  try {
    const fresh = await api<ReviewPage>(`review?${params({ limit: '1', offset: '0' })}`)
    if (mine === generation && page.value) Object.assign(page.value, { total: fresh.total, counts: fresh.counts, statuses: fresh.statuses, agreed: fresh.agreed })
  } catch (e) {
    if (mine === generation) loadError.value = errorText(e)
  }
}

let typing: ReturnType<typeof setTimeout>
watch([kind, sheet, person, from, to, status, group, sort], () => {
  if (offset.value) offset.value = 0
  else load()
})
watch(search, () => {
  clearTimeout(typing)
  typing = setTimeout(() => (offset.value ? (offset.value = 0) : load()), 300)
})
watch(offset, () => {
  load()
  list.value?.scrollTo({ top: 0 })
})
watch(filters, value => {
  const query = Object.fromEntries(Object.entries(value).filter(([, v]) => v))
  if (route.path === '/revision' && !view.value) router.replace({ query })
})
// A link from elsewhere (Tablas → Revisión de datos) sets exactly its filters; the tab's own
// address updates (above) give back the same values, so they change nothing.
watch(
  () => route.query,
  () => {
    if (route.path !== '/revision') return
    const set = (target: { value: string }, value: string) => {
      if (target.value !== value) target.value = value
    }
    set(view, q('vista'))
    // The other views keep their own filters in the address.
    if (view.value) return
    set(kind, q('tipo'))
    set(sheet, q('hoja'))
    set(person, q('persona'))
    set(from, q('desde'))
    set(to, q('hasta'))
    set(status, q('estado') || 'pending')
    set(group, q('lote'))
    set(search, q('q'))
    set(sort, q('orden') || 'recent')
  },
)
if (!view.value) load()
// Back to the problems from another view: their filters start clear.
watch(view, value => {
  if (!value && !page.value) load()
})
function openView(key: string) {
  if (key === view.value) return
  view.value = key
  router.replace({ query: key ? { vista: key } : {} })
}
// The alerts are counted on the tab (and shown in their view).
const alertsData = ref<AlertsData | null>(null)
function loadAlerts() {
  api<AlertsData>('alerts')
    .then(data => (alertsData.value = data))
    .catch(e => notify(errorText(e), 'error'))
}
loadAlerts()
const warnings = computed(() => alertsData.value?.alerts.filter(a => a.level === 'warn').length ?? 0)
// On a phone, picking a kind or status goes back to the cards.
watch([kind, status], () => (showFilters.value = false))

const allKinds = computed(() =>
  page.value ? Object.entries(page.value.kinds).filter(([k]) => page.value!.counts[k] || k === kind.value) : [],
)
const allCount = computed(() => (page.value ? Object.values(page.value.counts).reduce((a, b) => a + b, 0) : 0))
// The sidebar lists the sheet's own checks, then the ones read from photos and envelopes.
const PHOTO_KIND = /^(photo_|envelope_|ai_)/
const kindGroups = computed(() => [
  { title: t('Datos de la hoja'), kinds: allKinds.value.filter(([k]) => !PHOTO_KIND.test(k)) },
  { title: t('Fotos y sobres'), kinds: allKinds.value.filter(([k]) => PHOTO_KIND.test(k)) },
])
const sheetOptions = computed(() => page.value?.sheets ?? [])
const personOptions = computed(() => (page.value?.people ?? []).map(p => ({ value: p.name, label: p.name, hint: String(p.n) })))
const groupLabel = computed(() => {
  const found = page.value?.issues.find(i => i.group?.key === group.value)?.group
  return found ? labelOf(found) : group.value.split(':').slice(1).join(':')
})

function applyVerdict(ids: Set<string>, verdict: Verdict) {
  if (!page.value) return
  const before = remaining.value
  for (const issue of page.value.issues) if (ids.has(issue.id)) issue.verdict = verdict
  page.value.total += remaining.value - before
}
async function judge(issue: Issue, verdict: string, value: string | undefined, comment: string | undefined, finish: (error?: string) => void) {
  if (busy.value) return
  busy.value = true
  try {
    const out = await api<{ ids: string[]; verdict: Verdict }>('review/verdicts', {
      method: 'POST',
      body: { ids: [issue.id], verdict, value, comment },
    })
    applyVerdict(new Set(out.ids), out.verdict)
    finish()
    await refreshCounts()
  } catch (e) {
    finish(errorText(e))
  } finally {
    busy.value = false
  }
}
async function judgeBatch(issue: Issue, verdict: string) {
  if (!issue.group) return
  const vars = { n: issue.group.size, label: labelOf(issue.group) }
  const question =
    verdict === 'accepted' ? t('Aceptar los {n} del lote «{label}»?', vars) : t('Rechazar los {n} del lote «{label}»?', vars)
  if (!confirm(question)) return
  busy.value = true
  try {
    const out = await api<{ ids: string[]; saved: number; verdict: Verdict }>('review/verdicts', {
      method: 'POST',
      body: { group: issue.group.key, verdict },
    })
    applyVerdict(new Set(out.ids), out.verdict)
    notify(verdict === 'accepted' ? t('{n} aceptados', { n: out.saved }) : t('{n} rechazados', { n: out.saved }), 'success')
    // A group may remove cards before this offset as well.
    if (offset.value && out.ids.some(id => !page.value?.issues.some(i => i.id === id))) offset.value = 0
    else await refreshCounts()
  } catch (e) {
    notify(errorText(e), 'error')
  } finally {
    busy.value = false
  }
}
async function prepare() {
  if (busy.value) return
  busy.value = true
  try {
    const out = await api<{ rows: number; tasks: number }>('chat/proposals/from-review', { method: 'POST', body: {} })
    await refreshCounts()
    notify(
      tn(
        out.rows,
        'Propuesta de {n} fila: confírmala en Asistente → Cambios propuestos',
        'Propuesta de {n} filas: confírmala en Asistente → Cambios propuestos',
      ),
      'success',
    )
  } catch (e) {
    notify(errorText(e), 'error')
  } finally {
    busy.value = false
  }
}
function openRow(sheetName: string, label: string) {
  router.push({ path: '/tablas', query: { hoja: sheetName, buscar: label } })
}
function clearFilters() {
  kind.value = sheet.value = person.value = from.value = to.value = group.value = search.value = ''
  status.value = 'pending'
}
/** The chosen status in lower case, for «No hay nada pendiente con estos filtros». */
const statusWord = computed(() => {
  const label = STATUSES.find(st => st.key === status.value)?.label
  return label ? t(label).toLowerCase() : ''
})
const filtered = computed(
  () => !!(kind.value || sheet.value || person.value || from.value || to.value || group.value || search.value),
)
</script>

<template>
  <div class="flex h-full flex-col">
    <div v-if="!session.canEdit" class="p-6 text-sm text-stone-600">{{ $t('La revisión es para quienes editan la hoja.') }}</div>
    <ScrollRow v-else as="nav" :active="view" class="flex gap-1 border-b border-stone-200 bg-surface px-2 pt-1.5" :aria-label="$t('Vistas')">
      <button
        v-for="v in VIEWS"
        :key="v.key"
        class="-mb-px inline-flex shrink-0 items-center gap-1.5 border-b-2 px-3 py-1.5 text-sm whitespace-nowrap focus-visible:-outline-offset-2"
        :data-active="view === v.key ? '' : undefined"
        :class="view === v.key ? 'border-brand-700 font-medium text-brand-800' : 'border-transparent text-stone-600 hover:text-stone-900'"
        @click="openView(v.key)"
      >
        <component :is="v.icon" :size="15" />
        {{ $t(v.label) }}
        <span
          v-if="v.key === 'alertas' && warnings"
          class="rounded-full bg-fill-amber px-1.5 text-xs leading-4 font-semibold text-white tabular-nums"
          >{{ warnings }}</span
        >
      </button>
    </ScrollRow>
    <SuggestionsPanel v-if="session.canEdit && view === 'sugerencias'" />
    <SolvedPanel v-else-if="session.canEdit && view === 'resueltos'" />
    <AlertsPanel v-else-if="session.canEdit && view === 'alertas'" :data="alertsData" @changed="loadAlerts" />
    <div v-else-if="session.canEdit" class="flex min-h-0 flex-1">
      <!-- Sidebar: status, kinds and filters in the height the screen has to spare (on phones, behind «Filtros»). -->
      <aside
        class="w-60 shrink-0 flex-col overflow-y-auto border-r border-stone-200 bg-surface text-sm"
        :class="showFilters ? 'fixed inset-0 z-40 flex w-full md:static md:w-60' : 'hidden md:flex'"
      >
        <div class="flex items-center justify-between px-3 pt-3 md:hidden">
          <strong>{{ $t('Filtros') }}</strong>
          <button class="btn-ghost" :aria-label="$t('Cerrar')" :title="$t('Cerrar')" @click="showFilters = false"><X :size="16" /></button>
        </div>
        <div class="grid grid-cols-3 gap-1 p-2" role="group" :aria-label="$t('Estado')">
          <button
            v-for="st in STATUSES"
            :key="st.key"
            class="rounded px-1.5 py-1 text-xs leading-tight"
            :class="status === st.key ? 'bg-brand text-white' : 'bg-stone-100 text-stone-700 hover:bg-stone-200'"
            @click="status = st.key"
          >
            {{ $t(st.label)
            }}<span v-if="page && st.key !== 'all'" class="block tabular-nums opacity-80">{{ page.statuses[st.key] ?? 0 }}</span>
          </button>
        </div>
        <nav class="border-t border-stone-100 py-1">
          <button
            class="flex w-full items-center justify-between px-3 py-1 text-left hover:bg-stone-50"
            :class="!kind ? 'bg-stone-100 font-medium' : ''"
            @click="kind = ''"
          >
            {{ $t('Todo') }} <span class="text-xs tabular-nums text-stone-500">{{ page ? allCount : '…' }}</span>
          </button>
          <template v-for="g in kindGroups" :key="g.title">
            <p v-if="g.kinds.length" class="px-3 pt-2 pb-0.5 text-xs font-semibold tracking-wide text-stone-500 uppercase">
              {{ g.title }}
            </p>
            <button
              v-for="[key, label] in g.kinds"
              :key="key"
              class="flex w-full items-center justify-between gap-2 px-3 py-1 text-left hover:bg-stone-50"
              :class="kind === key ? 'bg-brand-50 font-medium text-brand-800' : 'text-stone-700'"
              @click="kind = kind === key ? '' : key"
            >
              <!-- Whole, on two lines if it needs them: cut short, several names read the same. -->
              <span class="min-w-0 leading-snug">{{ $t(label) }}</span>
              <span class="shrink-0 text-xs tabular-nums text-stone-500">{{ page?.counts[key] ?? 0 }}</span>
            </button>
          </template>
        </nav>
        <div class="space-y-2 border-t border-stone-100 p-3">
          <label class="block">
            <span class="field-label">{{ $t('Hoja') }}</span>
            <ChoiceField
              v-model="sheet"
              class="field-input"
              :options="sheetOptions"
              :freetext="false"
              allow-empty
              :placeholder="$t('Todas')"
            />
          </label>
          <label class="block">
            <span class="field-label">{{ $t('Colector o identificador') }}</span>
            <ChoiceField
              v-model="person"
              class="field-input"
              :options="personOptions"
              :freetext="false"
              allow-empty
              :placeholder="$t('Todos')"
            />
          </label>
          <div class="grid grid-cols-2 gap-2">
            <label class="block">
              <span class="field-label">{{ $t('Desde') }}</span>
              <DateField v-model="from" class="field-input" />
            </label>
            <label class="block">
              <span class="field-label">{{ $t('Hasta') }}</span>
              <DateField v-model="to" class="field-input" />
            </label>
          </div>
          <div class="flex gap-1">
            <button v-if="filtered" class="btn flex-1" :title="$t('Quitar los filtros')" @click="clearFilters">
              <X :size="15" /> {{ $t('Quitar') }}
            </button>
            <a
              href="api/review/labels"
              class="btn"
              :title="$t('Descargar los veredictos sobre lecturas de fotos (etiquetas de entrenamiento)')"
            >
              <Download :size="15" />
            </a>
          </div>
        </div>
      </aside>

      <section class="flex min-w-0 flex-1 flex-col">
        <!-- One slim bar: search, where you are in the list, the pages. -->
        <!-- Two lines on a phone (search; order and pages), never wider than the screen. -->
        <div class="flex flex-wrap items-center gap-2 border-b border-stone-200 bg-surface px-2 py-1.5 text-xs sm:flex-nowrap sm:px-3">
          <button
            class="btn px-2 py-1 md:hidden"
            :class="{ 'bg-inverse text-on-inverse': filtered || kind }"
            @click="showFilters = true"
          >
            <SlidersHorizontal :size="14" /> {{ $t('Filtros') }}
          </button>
          <span class="relative min-w-0 flex-1 basis-40 md:max-w-md">
            <Search :size="14" class="absolute top-2 left-2 text-stone-400" />
            <input
              v-model="search"
              type="search"
              class="field-input py-1 pl-7 text-sm"
              :placeholder="$t('Buscar CAM, ID, especie…')"
              :aria-label="$t('Buscar CAM, ID, especie…')"
            />
          </span>
          <!-- On a phone it shares the second line with the pages, taking the room they leave. -->
          <span class="min-w-0 basis-28 grow sm:w-44 sm:shrink-0 sm:grow-0 sm:basis-auto">
            <ChoiceField
              v-model="sort"
              class="field-input py-1 text-sm"
              :aria-label="$t('Orden')"
              :freetext="false"
              :options="[
                { value: 'recent', label: $t('Más recientes primero') },
                { value: 'old', label: $t('Más antiguas primero') },
                { value: 'kind', label: $t('Por tipo y hoja') },
              ]"
            />
          </span>
          <span v-if="page" class="ml-auto tabular-nums whitespace-nowrap text-stone-600">{{
            remaining
              ? $t('{from}–{to} de {total}', {
                  from: page.offset + 1,
                  to: nextOffset,
                  total: page.total,
                })
              : page.total
          }}</span>
          <button
            class="btn-ghost"
            :disabled="loading || busy || !page?.offset"
            :title="$t('Anteriores')"
            @click="offset = Math.max(0, (page?.offset ?? 0) - PAGE)"
          >
            <ChevronLeft :size="16" />
          </button>
          <button
            class="btn-ghost"
            :disabled="loading || busy || !page || nextOffset >= page.total"
            :title="$t('Siguientes')"
            @click="nextPage"
          >
            <ChevronRight :size="16" />
          </button>
          <button class="btn-ghost" :disabled="busy || loading" :title="$t('Volver a revisar')" @click="load">
            <RefreshCw :size="15" :class="{ 'animate-spin': loading }" />
          </button>
        </div>

        <div
          v-if="page && (page.agreed.fixes || page.agreed.tasks)"
          class="flex flex-wrap items-center gap-x-3 gap-y-1 border-b border-emerald-200 bg-emerald-50 px-3 py-1.5 text-sm text-emerald-950"
        >
          <strong>{{
            $tn(page.agreed.fixes, '{n} arreglo aceptado listo para aplicar', '{n} arreglos aceptados listos para aplicar')
          }}</strong>
          <span v-if="page.agreed.tasks">· {{ $tn(page.agreed.tasks, '{n} tarea en Drive', '{n} tareas en Drive') }}</span>
          <span class="text-emerald-800">{{ $t('Pídele al Asistente: «aplica las correcciones acordadas»') }}</span>
          <button
            v-if="page.agreed.fixes"
            class="btn ml-auto py-1"
            :disabled="busy"
            :title="$t('Una propuesta con todos, para confirmar en Asistente')"
            @click="prepare"
          >
            <Wand2 :size="15" /> {{ $t('Preparar propuesta aquí') }}
          </button>
        </div>

        <p v-if="group" class="flex items-center gap-2 bg-stone-100 px-3 py-1 text-xs">
          {{ $t('Solo el lote «{label}»', { label: groupLabel }) }}
          <button class="hit-target text-brand-700 hover:underline" @click="group = ''">{{ $t('ver todos') }}</button>
        </p>

        <div ref="list" class="min-h-0 flex-1 overflow-auto bg-stone-50">
          <div class="space-y-2 p-2">
            <div v-if="loadError" role="alert" class="flex items-center gap-2 rounded bg-red-50 p-3 text-red-800">
              <span class="flex-1">{{ loadError }}</span>
              <button class="btn min-h-11" @click="load">{{ $t('Reintentar') }}</button>
            </div>
            <p v-else-if="!page" class="p-6 text-sm text-stone-500">{{ $t('Revisando…') }}</p>
            <p v-else-if="!page.issues.length" class="p-6 text-sm text-stone-500">
              {{ $t('No hay nada {status} con estos filtros.', { status: statusWord }) }}
            </p>
            <IssueCard
              v-for="issue in page?.issues"
              :key="issue.id"
              :issue="issue"
              :kind-label="page?.kinds[issue.kind] ?? issue.kind"
              :can-edit="session.canEdit"
              :busy="busy || loading"
              @verdict="judge"
              @batch="judgeBatch"
              @group="key => (group = key)"
              @photos="(photos, index) => (viewer = { photos, index })"
              @open="openRow"
            />
          </div>
        </div>
      </section>
    </div>
    <PhotoViewer v-if="viewer" v-model="viewer.index" :photos="viewer.photos" @close="viewer = null" />
  </div>
</template>
