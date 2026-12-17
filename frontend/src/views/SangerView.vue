<script setup lang="ts">
import { computed, onActivated, onBeforeUnmount, onDeactivated, onMounted, ref, watch } from 'vue'
import { ChevronLeft, ChevronRight, Check, MessageSquare, SkipForward, Undo2, X } from 'lucide-vue-next'
import SangerPhotos, { type SangerEnvelope } from '../components/SangerPhotos.vue'
import { useSangerAnswers, type Answer, type ResponseText } from '../composables/useSangerAnswers'
import type { Box } from '../lib/review'
import { api } from '../lib/api'
import { errorText } from '../lib/notice'
import { t } from '../lib/i18n'

type Sex = 'male' | 'female'
interface Candidate {
  sex?: {
    db?: Sex | null
    ocr?: Sex | 'none' | 'unclear' | null
    ocrText?: string | null
    model?: Sex | null
    modelProb?: number | null
  }
  id: string
  cam: string
  species: string
  field: 'sex' | 'form/epithet'
  recorded: string
  predicted: string
  screen: string
  views?: Record<'d' | 'v', Box | null>
  envelope?: SangerEnvelope | null
}
const { confirmed, answers, outstanding, failed, enqueue, retry } = useSangerAnswers()
const rows = ref<Candidate[]>([])
const loading = ref(true)
const error = ref('')
const field = ref('')
const filter = ref('')
const query = ref('')
const selected = ref('')
const auto = ref(true)
const note = ref<HTMLTextAreaElement>()
const photos = ref<InstanceType<typeof SangerPhotos>>()
const list = ref<HTMLElement>()
const last = ref<{ row: Candidate; previous: ResponseText }>()
const statuses = { pending: 'Sin revisar', agree: 'De acuerdo', disagree: 'En desacuerdo', comment: 'Solo comentario' }
const fields = { sex: 'Sexo', 'form/epithet': 'Subespecie o forma' }
const choices = [
  { key: 'agree', icon: Check, label: statuses.agree },
  { key: 'disagree', icon: X, label: statuses.disagree },
] as const
function status(id: string) {
  const answer = answers.value[id]
  return answer?.verdict || (answer?.comment ? 'comment' : 'pending')
}
const counts = computed(() => {
  const n = { pending: 0, agree: 0, disagree: 0, comment: 0 }
  for (const row of rows.value) n[status(row.id)]++
  return n
})
// In manual mode keep a just-answered card open until the reviewer navigates,
// even when its new status would otherwise remove it from the current filter.
const results = computed(() => rows.value.filter(r =>
  (!field.value || field.value === r.field) && (!filter.value || filter.value === status(r.id) || (!auto.value && selected.value === r.id)) &&
  (r.cam + ' ' + r.species).toLowerCase().includes(query.value.trim().toLowerCase())))
const index = computed(() => Math.max(0, results.value.findIndex(r => r.id === selected.value)))
const current = computed(() => results.value[index.value])
const answer = computed(() => current.value && answers.value[current.value.id])
const answered = computed(() => !!current.value && status(current.value.id) !== 'pending')
const pending = computed(() => {
  const items = results.value
  for (let offset = 1; offset < items.length; offset++) {
    const row = items[(index.value + offset) % items.length]
    if (status(row.id) === 'pending') return row
  }
})
const draft = ref<string>()
const comment = computed({
  get: () => draft.value ?? answer.value?.comment ?? '',
  set: (value: string) => { draft.value = value },
})
const dirty = computed(() => comment.value !== (answer.value?.comment ?? ''))
const value = (s: string) => s === 'female' ? t('hembra') : s === 'male' ? t('macho') : s
const ocrQuote = computed(() => {
  const sex = current.value?.sex
  const text = sex?.ocrText?.trim()
  return sex?.ocr === 'none' && text?.toLowerCase() === 'sin marca' ? '' : text
})
const sexColumns = computed(() => {
  const sex = current.value?.sex
  if (!sex) return []
  const row = current.value
  const db = sex.db ?? (row.field === 'sex' ? row.recorded : null)
  const model = sex.model ?? (row.field === 'sex' ? row.predicted : null)
  const known = [db, sex.ocr, model].filter(v => v === 'male' || v === 'female')
  const columns = [
    { key: 'db', label: t('Base de datos'), result: db },
    { key: 'ocr', label: t('OCR del sobre'), result: sex.ocr },
    { key: 'model', label: t('Modelo (foto)'), result: model },
  ]
  return columns.map(({ key, label, result }) => ({
    key, label,
    text: result === 'none' ? t('sin marca') : result === 'unclear' ? t('dudoso') : value(result ?? '—'),
    // With just two opposing readings, neither has a majority.
    differs: (result === 'male' || result === 'female') && known.length > 1 &&
      known.filter(v => v === result).length === 1,
  }))
})
watch([field, filter, query], () => { selected.value = '' }, { flush: 'sync' })
watch(current, () => { draft.value = undefined }, { flush: 'sync' })
watch(current, () => {
  list.value?.querySelector('[aria-current="true"]')?.scrollIntoView({ block: 'nearest' })
}, { flush: 'post' })

const nextPhoto = computed(() => (auto.value && pending.value) || results.value[index.value + 1])

async function load() {
  loading.value = true
  error.value = ''
  try {
    const data = await api<{ candidates: Candidate[]; answers: Record<string, Answer> }>('research/sanger')
    confirmed.value = data.answers
    rows.value = data.candidates
    selected.value = rows.value.find(row => status(row.id) === 'pending')?.id ?? ''
  } catch (e) { error.value = errorText(e) }
  finally { loading.value = false }
}

function go(row?: Candidate) {
  if (row && !dirty.value) selected.value = row.id
}

function save(verdict: ResponseText['verdict'], clear = false) {
  const row = current.value
  if (!row || failed.value?.id === row.id) return
  const text = clear ? '' : comment.value.trim()
  if (!verdict && !text && !clear) { note.value?.focus(); return }
  if (clear && !confirm(t('¿Quitar la respuesta y el comentario?'))) return
  const previous = { verdict: answer.value?.verdict ?? null, comment: answer.value?.comment ?? '' }
  // Find the successor before a Pending filter removes the answered card.
  const target = auto.value && !clear ? pending.value : undefined
  const position = index.value
  if (!auto.value) selected.value = row.id
  note.value?.blur()
  draft.value = undefined
  if (previous.verdict !== verdict || previous.comment !== text) {
    last.value = { row, previous }
    enqueue(row.id, { verdict, comment: text })
  }
  const items = results.value
  selected.value = target?.id ?? (items.includes(row) ? row.id : items[Math.min(position, items.length - 1)]?.id ?? '')
}

function saveComment() {
  if (!dirty.value) { note.value?.focus(); return }
  save(answer.value?.verdict ?? null, answered.value && !answer.value?.verdict && !comment.value.trim())
}

function undo() {
  if (!last.value || dirty.value) return
  const { row, previous } = last.value
  last.value = undefined
  enqueue(row.id, previous)
  if (!results.value.includes(row)) query.value = field.value = filter.value = ''
  selected.value = row.id
}

function onKey(e: KeyboardEvent) {
  if (e.defaultPrevented || e.isComposing || e.altKey || e.shiftKey || !current.value) return
  const el = e.target instanceof Element ? e.target : document.activeElement
  if (el === note.value) {
    if (e.key === 'Enter' && (e.ctrlKey || e.metaKey)) {
      e.preventDefault()
      if (!e.repeat) saveComment()
    } else if (e.key === 'Escape' && !e.ctrlKey && !e.metaKey) note.value?.blur()
    return
  }
  if (el?.closest('input, textarea, select, [contenteditable], [role="dialog"], dialog[open]') ||
      document.querySelector('dialog[open], [aria-modal="true"]')) return
  if (e.key === ' ' && el?.closest('[data-sanger-photos] button')) return
  if (e.ctrlKey || e.metaKey) {
    if (e.key === 'Enter' && dirty.value && !e.repeat) { e.preventDefault(); saveComment() }
    return
  }
  const key = e.key.toLowerCase()
  if (e.repeat && !['arrowleft', 'arrowright', 'k', 'j'].includes(key)) {
    if (key === ' ') e.preventDefault()
    return
  }
  switch (key) {
    case '1': case 'a': save('agree'); break
    case '2': case 'd': save('disagree'); break
    case '3': case 'c': note.value?.focus(); break
    case 'arrowleft': case 'k': go(results.value[index.value - 1]); break
    case 'arrowright': case 'j': go(results.value[index.value + 1]); break
    case 'u': case 'n': go(pending.value); break
    case 'z': case ' ': photos.value?.open(); break
    default: return
  }
  e.preventDefault()
}

function guardDraft(event: BeforeUnloadEvent) {
  if (!dirty.value && !outstanding.value) return
  event.preventDefault()
  event.returnValue = true
}
function listen() { window.addEventListener('keydown', onKey) }
function stop() { window.removeEventListener('keydown', onKey) }
onMounted(() => {
  listen()
  window.addEventListener('beforeunload', guardDraft)
  void load()
})
onActivated(listen)
onDeactivated(stop)
onBeforeUnmount(() => {
  stop()
  window.removeEventListener('beforeunload', guardDraft)
})
</script>

<template>
  <div class="h-full overflow-y-auto bg-surface-sunken">
    <section class="mx-auto max-w-[88rem] px-3 py-1 sm:px-6 sm:py-1.5">
      <header class="mb-2 flex items-center justify-between gap-2">
        <h1 class="text-lg font-semibold sm:text-xl">{{ $t('Revisión de Sanger') }}</h1>
        <div v-if="rows.length" class="text-xs font-semibold tabular-nums text-brand-text sm:text-sm">
          {{ $t('Con respuesta') }} {{ rows.length - counts.pending }} / {{ rows.length }}
          <div class="mt-1 h-1 overflow-hidden rounded bg-border-strong"><div class="h-full bg-brand-text" :style="{width: (1 - counts.pending / rows.length) * 100 + '%'}"></div></div>
        </div>
      </header>
      <p v-if="loading">{{ $t('Cargando…') }}</p>
      <p v-else-if="error" role="alert">{{ error }} <button class="btn" @click="load">{{ $t('Reintentar') }}</button></p>
      <div v-else class="grid items-start gap-1.5 md:grid-cols-[17rem_1fr] md:gap-5">
        <aside>
          <fieldset :disabled="dirty" class="grid grid-cols-2 gap-2 md:grid-cols-1">
            <select v-model="field" class="field-input min-h-11" :aria-label="$t('Tipo')">
              <option value="">{{ $t('Todos los tipos') }}</option>
              <option v-for="(label,key) in fields" :key="key" :value="key">{{ $t(label) }} ({{ rows.filter(r => r.field === key).length }})</option>
            </select>
            <select v-model="filter" class="field-input min-h-11" :aria-label="$t('Estado')">
              <option value="">{{ $t('Todos los estados') }}</option>
              <option v-for="(label,key) in statuses" :key="key" :value="key">{{ $t(label) }} ({{ counts[key] }})</option>
            </select>
            <input v-model="query" type="search" class="field-input col-span-full min-h-11" :placeholder="$t('Buscar por CAM o especie')" :aria-label="$t('Buscar por CAM o especie')" />
          </fieldset>
          <div ref="list" class="mt-3 hidden max-h-[52vh] overflow-y-auto rounded-lg border border-border-strong bg-surface md:block">
            <button v-for="(row,i) in results" :key="row.id" :disabled="dirty" :aria-current="i === index"
              class="block w-full border-b border-border-strong px-3 py-2 text-left text-sm hover:bg-surface-sunken"
              :class="i === index ? 'bg-brand-soft shadow-[inset_4px_0_var(--color-brand-text)]' : ''" @click="go(row)">
              <strong>{{ row.cam }}</strong> · {{ $t(statuses[status(row.id)]) }}<br/><i>{{ row.species }}</i>
            </button>
          </div>
        </aside>
        <div class="min-w-0">
          <article v-if="current" class="rounded-xl border border-border-strong bg-surface p-3 shadow-sm sm:p-4">
            <div class="flex items-center justify-between gap-1">
              <div>
                <h2 class="font-semibold">{{ current.cam }}</h2>
                <i class="text-sm">{{ current.species }}</i>
              </div>
              <div class="flex items-center text-sm tabular-nums">
                <button class="btn-ghost min-h-11 min-w-11" :aria-label="$t('Anterior')" :disabled="dirty || !index" @click="go(results[index - 1])"><ChevronLeft :size="19"/></button>
                {{ index + 1 }}/{{ results.length }}
                <button class="btn-ghost min-h-11 min-w-11" :aria-label="$t('Siguiente')" :disabled="dirty || index + 1 >= results.length" @click="go(results[index + 1])"><ChevronRight :size="19"/></button>
                <button class="btn-ghost min-h-11 min-w-11" :aria-label="$t('Siguiente sin revisar')" :title="$t('Siguiente sin revisar')" :disabled="dirty || !pending" @click="go(pending)"><SkipForward :size="17"/></button>
              </div>
            </div>
            <p class="mb-1 text-xs text-fg-muted">{{ $t(fields[current.field]) }} · {{ current.screen === 'Gallery' ? $t('Galería') : current.screen.includes('+') ? $t('Cuatro vistas y galería') : $t('Cuatro vistas') }}</p>
            <dl v-if="current.field !== 'sex' || !current.sex" class="grid grid-cols-2 divide-x divide-border-strong overflow-hidden rounded-lg border border-border-strong">
              <div v-for="key in (['recorded','predicted'] as const)" :key="key" class="px-3 py-1.5" :class="{'bg-brand-soft': key === 'predicted'}">
                <dt class="text-xs text-fg-muted">{{ key === 'recorded' ? $t('Registrado') : $t('Predicción') }}</dt>
                <dd class="font-semibold [overflow-wrap:anywhere]" :class="{italic: current.field !== 'sex'}">{{ value(current[key]) }}</dd>
              </div>
            </dl>
            <dl v-if="current.sex" :aria-label="$t('Sexo')" data-sex
              class="grid grid-cols-3 divide-x divide-border-strong overflow-hidden rounded-lg border border-border-strong"
              :class="{ 'mt-1 text-sm': current.field !== 'sex' }">
              <div v-for="col in sexColumns" :key="col.key" :data-source="col.key"
                class="min-w-0 px-1.5 py-1 sm:px-3"
                :class="{ 'bg-amber-50 text-amber-950 ring-1 ring-inset ring-amber-600': col.differs,
                  'bg-brand-soft': current.field === 'sex' && col.key === 'model' && !col.differs }">
                <dt class="text-[11px] leading-4 sm:text-xs" :class="{ 'text-fg-muted': !col.differs }">{{ col.label }}</dt>
                <dd class="flex flex-wrap items-baseline gap-x-1 font-semibold">
                  {{ col.text }}
                  <span v-if="col.key === 'model' && current.sex.modelProb != null" class="rounded bg-black/10 px-1 text-xs tabular-nums dark:bg-white/15">{{ current.sex.modelProb >= .995 ? '>99' : Math.round(current.sex.modelProb * 100) }}%</span>
                  <span v-if="col.differs" data-differs class="text-[11px] leading-4">≠ {{ $t('Difiere') }}</span>
                </dd>
                <dd v-if="col.key === 'ocr' && ocrQuote" class="truncate text-xs" :class="col.differs ? 'opacity-80' : 'text-fg-muted'" :title="ocrQuote">«{{ ocrQuote }}»</dd>
              </div>
            </dl>
            <SangerPhotos v-if="current.views" ref="photos" :cam="current.cam" :next-cam="nextPhoto?.views ? nextPhoto.cam : undefined" :views="current.views" :envelope="current.envelope" />
            <p v-else class="py-2" role="alert">{{ $t('Sin foto') }}</p>
            <fieldset class="mt-2.5" :disabled="failed?.id === current.id">
              <legend class="mb-1.5 text-sm font-medium">{{ $t('¿Estás de acuerdo con la predicción?') }}</legend>
              <div class="grid grid-cols-3 gap-1.5">
                <button v-for="choice in choices" :key="choice.key" :data-answer="choice.key" class="choice"
                  :aria-pressed="answer?.verdict === choice.key" @click="save(choice.key)">
                  <component :is="choice.icon" :size="18"/>{{ $t(choice.label) }}
                </button>
                <button data-answer="comment" class="choice" :aria-pressed="status(current.id) === 'comment'" @click="saveComment">
                  <MessageSquare :size="16"/>{{ answered ? $t('Guardar comentario') : $t('Solo comentario') }}
                </button>
              </div>
              <div class="mt-1 flex items-center justify-between text-sm">
                <label for="sanger-note">{{ $t('Comentario') }}
                  <span v-if="dirty" class="shortcuts ml-1 text-xs text-fg-muted"><kbd>Ctrl / ⌘ + ↵</kbd> {{ $t('Guardar') }}</span>
                </label>
                <label class="flex min-h-10 cursor-pointer items-center gap-2 text-xs font-medium">
                  <input v-model="auto" type="checkbox" class="size-4 accent-brand" @change="($event.target as HTMLInputElement).blur()" />
                  {{ $t('Avance automático') }}
                </label>
              </div>
              <textarea id="sanger-note" ref="note" v-model="comment" maxlength="4000" rows="2" class="field-input block min-h-12 w-full resize-y py-1"></textarea>
              <div v-if="dirty || answered" class="flex min-h-10 items-center justify-between gap-1 text-xs">
                <span>{{ dirty ? $t('Guarda o descarta los cambios antes de continuar.') : $t(statuses[status(current.id)]) }}</span>
                <button v-if="dirty" class="btn-ghost" @click="draft = undefined">{{ $t('Descartar') }}</button>
                <button v-else class="btn-ghost" @click="save(null, true)">{{ $t('Quitar respuesta') }}</button>
              </div>
            </fieldset>
            <div class="shortcuts mt-3 flex flex-wrap items-center justify-between gap-1.5 border-t border-border-strong pt-3 text-xs text-fg-muted">
              <span><kbd>1/A</kbd> {{ $t('De acuerdo') }}</span>
              <span><kbd>2/D</kbd> {{ $t('En desacuerdo') }}</span>
              <span><kbd>C</kbd> {{ $t('Comentario') }}</span>
              <span><kbd>←/→</kbd> {{ $t('Navegar') }}</span>
              <span><kbd>U</kbd> {{ $t('Sin revisar') }}</span>
              <span><kbd>Z</kbd> {{ $t('Ampliar') }}</span>
            </div>
          </article>
          <p v-else>{{ $t('No hay ejemplares con estos filtros.') }}
            <button class="btn" @click="query = field = filter = ''">{{ $t('Ver todos') }}</button>
          </p>
          <div v-if="failed" role="alert" class="mt-2 rounded-lg border border-danger bg-surface p-2 text-sm">
            <strong>{{ failed.id.split(':')[0] }}</strong> · {{ failed.failure?.conflict ? $t('Esta respuesta cambió en otro dispositivo. Copia tu comentario y recarga la página.') : failed.failure?.message }}
            <p class="break-words">{{ $t(statuses[status(failed.id)]) }} {{ answers[failed.id].comment }}</p>
            <button v-if="!failed.failure?.conflict" class="btn" @click="retry">{{ $t('Reintentar') }}</button>
          </div>
          <div v-else-if="last || outstanding" role="status" class="sticky bottom-1 mt-1 flex min-h-11 items-center justify-between rounded-lg border border-border-strong bg-brand-soft px-2 text-xs font-medium text-brand-text sm:text-sm">
            <span><strong v-if="last">{{ last.row.cam }} · </strong>{{ outstanding ? $t('Guardando…') : $t('Respuesta guardada') }}</span>
            <button v-if="last" class="btn-ghost min-h-11" data-undo :disabled="dirty" @click="undo"><Undo2 :size="16"/> {{ $t('Deshacer') }}</button>
          </div>
          <p v-else class="mt-2 text-center text-xs text-fg-muted">{{ $t('Se guarda en este servidor. No cambia Google Sheets.') }}</p>
        </div>
      </div>
    </section>
  </div>
</template>

<style scoped>
.choice {
  display: flex;
  align-items: center;
  justify-content: center;
  gap: .4rem;
  min-height: 3rem;
  padding: .25rem;
  font-size: .875rem;
  line-height: 1.15;
  font-weight: 600;
  border: 1px solid var(--border-control);
  border-radius: .5rem;
  touch-action: manipulation;
}
.choice[data-answer="agree"] { color: var(--brand-text); border-color: currentColor; background: var(--brand-soft); }
.choice[data-answer="disagree"] { color: var(--error-text); border-color: currentColor; }
.choice[aria-pressed="true"] { background: var(--brand); color: var(--on-brand); }
.choice[data-answer="disagree"][aria-pressed="true"] { background: var(--danger); color: var(--on-danger); }
@media (hover: hover) { .choice:hover { box-shadow: inset 0 0 0 1px currentColor; } }
.choice:active { transform: translateY(1px); }
kbd { border: 1px solid var(--border-strong); background: var(--surface-sunken); border-radius: .25rem; padding: .125rem .25rem; font-weight: 600; }
@media (max-width: 767px), (pointer: coarse), (hover: none) {
  .shortcuts { display: none; }
}
@media (max-width: 639px) {
  .choice { flex-direction: column; min-height: 3.5rem; gap: .2rem; font-size: .75rem; }
}
</style>
