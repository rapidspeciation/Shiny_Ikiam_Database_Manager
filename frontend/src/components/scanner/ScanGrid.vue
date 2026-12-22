<script setup lang="ts">
import { computed, nextTick, ref } from 'vue'
import { ArrowDown, ArrowRight, Check, Maximize2, Minimize2, QrCode, RotateCw } from 'lucide-vue-next'
import { isElsewhere, placeText } from '../../lib/scan/export'
import { isOpen, isPristine, isRelative, looksTurned, missingWells, nextWell } from '../../lib/scan/rackEdit'
import { sectionCounts } from '../../lib/scan/doc'
import type { FillOrder, LookupState, RackSection } from '../../lib/scan/types'
import { splitTube } from '../../lib/rackDeposit'
import { t } from '../../lib/i18n'

/**
 * The rack as seen from above, 8 × 12, each well coloured by what is known of its tube. While nothing says where A1
 * is, the wells are where the camera sees them, inside a dashed edge and without letters or numbers. The whole rack
 * fits a phone; «Ampliar» shows a quarter at a time with wells a thumb can press.
 */
const props = defineProps<{
  section: RackSection
  states: ReadonlyMap<string, LookupState>
  repeated: ReadonlySet<string>
  /** Wells whose tube the camera sees and cannot read. */
  seen: ReadonlySet<string>
  selected: string | null
  /** A tube is being moved: the next well pressed is where it goes. */
  moving: boolean
  /** The well to show for a moment (a tube read again). */
  flash: string | null
  /** Tubes go in one by one: the next well is marked. */
  filling: boolean
}>()
const emit = defineEmits<{ select: [key: string]; confirm: []; flip: []; order: [order: FillOrder]; empty: [wells: string[]] }>()

type WellState = 'solved' | 'norow' | 'elsewhere' | 'conflict' | 'empty' | 'seen' | 'open'
/** An untouched rack filled tube by tube is drawn as the person sees it: from above, A1 where it is. */
const relative = computed(() => isRelative(props.section) && !(props.filling && isPristine(props.section)))
const next = computed(() => (props.filling ? nextWell(props.section) : null))
/** To confirm, and the tubes' numbers say the other way. */
const doubt = computed(() => props.section.orientation === 'assumed' && looksTurned(props.section))
const QUARTERS = [[0, 0], [0, 6], [4, 0], [4, 6]] as const
/** The quarter on screen, or null for the whole rack. */
const quarter = ref<number | null>(null)
const range = (from: number, n: number) => Array.from({ length: n }, (_, k) => from + k)
const rowsShown = computed(() => (quarter.value === null ? range(0, 8) : range(QUARTERS[quarter.value]![0], 4)))
const colsShown = computed(() => (quarter.value === null ? range(0, 12) : range(QUARTERS[quarter.value]![1], 6)))
const keyAt = (r: number, c: number) => (relative.value ? `${c},${r}` : `${'ABCDEFGH'[r]}${c + 1}`)
const quarterName = (k: number) => {
  const [r, c] = QUARTERS[k]!
  return relative.value ? String(k + 1) : `${'ABCDEFGH'[r]}${c + 1}–${'ABCDEFGH'[r + 3]}${c + 6}`
}

interface Well {
  key: string
  state: WellState
  id: string | null
  head: string
  tail: string
  title: string
}
const LABEL: Record<WellState, string> = {
  solved: 'resuelto', norow: 'Leído bien, sin fila aún en el libro', elsewhere: 'en otro sitio en la hoja', conflict: 'conflicto', empty: 'vacío', seen: 'visto, sin leer', open: 'falta',
}
const wells = computed(() => {
  const out = new Map<string, Well>()
  for (const r of range(0, 8))
    for (const c of range(0, 12)) {
      const key = keyAt(r, c)
      const cell = props.section.cells[key]
      const id = cell?.id ?? null
      const known = id ? props.states.get(id) : undefined
      const here = relative.value ? null : { rack: props.section.rackId, well: key }
      let state: WellState = 'open'
      if (cell?.rivals?.length || (id && props.repeated.has(id))) state = 'conflict'
      else if (cell?.empty) state = 'empty'
      else if (id) state = known?.status === 'no_row' ? 'norow' : isElsewhere(known, here) ? 'elsewhere' : 'solved'
      else if (props.seen.has(key)) state = 'seen'
      const digits = splitTube(id)[1]
      const about = [relative.value ? '' : key, id ?? '', t(LABEL[state]), state === 'elsewhere' ? known!.places.map(placeText).join(', ') : '']
      out.set(key, { key, state, id, head: digits.slice(0, -2), tail: digits.slice(-2), title: about.filter(Boolean).join(' · ') })
    }
  return out
})

// ---------------------------------------------------------------- the counts, which also pick out their wells
type Pick = 'solved' | 'open' | 'empty' | 'norow' | 'elsewhere' | 'conflict'
const picked = ref<Pick | null>(null)
const belongs = (w: Well, p: Pick) => (p === 'solved' ? !!w.id && w.state !== 'conflict' : p === 'open' ? w.state === 'open' || w.state === 'seen' : w.state === p)
const pills = computed(() => {
  const all = [...wells.value.values()]
  const n = (p: Pick) => all.filter(w => belongs(w, p)).length
  return ([
    { key: 'solved', n: n('solved'), label: t('resueltos') },
    { key: 'open', n: sectionCounts(props.section).missing, label: t('faltan') },
    { key: 'empty', n: n('empty'), label: t('vacíos') },
    { key: 'norow', n: n('norow'), label: t('sin registro'), title: t('Leído bien, sin fila aún en el libro') },
    { key: 'elsewhere', n: n('elsewhere'), label: t('otro sitio') },
    { key: 'conflict', n: n('conflict'), label: t('en conflicto') },
  ] as { key: Pick; n: number; label: string; title?: string }[]).filter(p => p.n || p.key === 'solved')
})
const filter = computed(() => (picked.value && pills.value.some(p => p.key === picked.value) ? picked.value : null))
/** Open wells the camera did not see a tube in: probably empty, but only the person says so. */
const unseen = computed(() => {
  if (relative.value || !sectionCounts(props.section).tubes) return []
  return missingWells(props.section).filter(w => !props.seen.has(w) && isOpen(props.section.cells[w]))
})

/** Shows a well's quarter when the grid is enlarged, and takes the keyboard there. */
const grid = ref<HTMLElement>()
async function reveal(key: string) {
  const [r, c] = relative.value ? [Number(key.split(',')[1]), Number(key.split(',')[0])] : ['ABCDEFGH'.indexOf(key[0]!), Number(key.slice(1)) - 1]
  if (quarter.value !== null) quarter.value = (r >= 4 ? 2 : 0) + (c >= 6 ? 1 : 0)
  await nextTick()
  grid.value?.querySelector<HTMLElement>(`[data-well="${key}"]`)?.focus({ preventScroll: true })
}
/** Arrow keys go from well to well. */
function onKey(event: KeyboardEvent) {
  const step = ({ ArrowUp: [-1, 0], ArrowDown: [1, 0], ArrowLeft: [0, -1], ArrowRight: [0, 1] } as Record<string, [number, number]>)[event.key]
  const from = (event.target as HTMLElement).dataset?.well
  if (!step || !from || event.ctrlKey || event.metaKey || event.altKey) return
  event.preventDefault()
  const [r, c] = relative.value ? [Number(from.split(',')[1]), Number(from.split(',')[0])] : ['ABCDEFGH'.indexOf(from[0]!), Number(from.slice(1)) - 1]
  const [r2, c2] = [r + step[0], c + step[1]]
  if (r2 < 0 || r2 > 7 || c2 < 0 || c2 > 11) return
  const key = keyAt(r2, c2)
  if (!props.moving) emit('select', key)
  void reveal(key)
}
const start = computed(() => props.selected ?? next.value ?? keyAt(0, 0))
/** The one well Tab stops at; the arrows go on from it. */
const tabStop = computed(() => (rowsShown.value.some(r => colsShown.value.some(c => keyAt(r, c) === start.value)) ? start.value : keyAt(rowsShown.value[0]!, colsShown.value[0]!)))
defineExpose({ reveal })
</script>

<template>
  <section class="scan-grid" :aria-label="section.rackId ? $t('Rack {code}', { code: section.rackId }) : 'Rack 8×12'">
    <!-- Where A1 is: not known, probable, or confirmed. -->
    <div class="where mb-2 flex min-h-11 flex-wrap items-center gap-1.5" :class="{ 'max-lg:hidden': quarter === null && !Object.keys(section.cells).length }">
      <template v-if="relative && Object.keys(section.cells).length">
        <p class="flex min-w-0 flex-1 items-start gap-1.5 rounded-md bg-amber-100 px-2.5 py-1.5 text-sm text-amber-950" data-orientation="relative">
          <QrCode :size="17" class="mt-px shrink-0" />
          <span><strong class="font-semibold">{{ $t('Falta ver el código del rack') }}</strong><br />{{ $t('Apunta a la esquina del código, o toca el tubo de una esquina') }}</span>
        </p>
      </template>
      <template v-else-if="section.orientation === 'assumed'">
        <span class="chip inline-flex min-h-8 items-center gap-1.5 rounded-md bg-amber-100 px-2.5 py-1 text-sm font-medium text-amber-950" data-orientation="assumed">
          <QrCode :size="16" class="shrink-0" /> {{ $t('Código junto a {well} (probable)', { well: section.codeBeside ?? 'A12' }) }}
        </span>
        <button type="button" class="btn-primary min-h-11" data-confirm @click="$emit('confirm')"><Check :size="17" /> {{ $t('Confirmar') }}</button>
        <button type="button" class="btn min-h-11 max-sm:w-11 max-sm:px-0" :aria-label="$t('Girar 180°')" :title="$t('Girar 180°')" data-flip @click="$emit('flip')"><RotateCw :size="17" /> <span class="max-sm:hidden">{{ $t('Girar 180°') }}</span></button>
      </template>
      <template v-else-if="!relative">
        <span class="chip inline-flex items-center gap-1.5 text-sm font-medium text-success-text" data-orientation="confirmed">
          <Check :size="17" class="shrink-0" /> {{ section.codeSeen ? $t('Código junto a {well}', { well: section.codeBeside ?? 'A12' }) : $t('Orientación confirmada') }}
        </span>
        <button type="button" class="btn min-h-11 sm:border-transparent max-sm:w-11 max-sm:px-0" :aria-label="$t('Girar 180°')" :title="$t('Girar 180°')" data-flip @click="$emit('flip')"><RotateCw :size="17" /> <span class="max-sm:hidden">{{ $t('Girar 180°') }}</span></button>
      </template>
      <p v-if="doubt" class="order-last w-full text-sm text-amber-950" data-doubt>{{ $t('Los números de los tubos siguen el orden contrario: míralo desde arriba y gíralo si hace falta') }}</p>
      <span class="ml-auto flex items-center gap-1.5">
        <button v-if="quarter !== null || Object.keys(section.cells).length" type="button" class="btn min-h-11 max-sm:w-11 max-sm:px-0 lg:hidden" :aria-pressed="quarter !== null" :aria-label="quarter === null ? $t('Ampliar') : $t('Todo')" :title="quarter === null ? $t('Ampliar') : $t('Todo')" data-zoom @click="quarter = quarter === null ? 0 : null">
          <component :is="quarter === null ? Maximize2 : Minimize2" :size="17" /> <span class="max-sm:hidden">{{ quarter === null ? $t('Ampliar') : $t('Todo') }}</span>
        </button>
      </span>
    </div>

    <div v-if="filling" class="mb-2 flex flex-wrap items-center gap-2">
      <span class="segment" role="group" :aria-label="$t('Orden de llenado')">
        <button type="button" :class="{ 'is-on': section.order === 'columns' }" :aria-pressed="section.order === 'columns'" @click="$emit('order', 'columns')"><ArrowDown :size="16" /> {{ $t('Por columnas') }}</button>
        <button type="button" :class="{ 'is-on': section.order === 'rows' }" :aria-pressed="section.order === 'rows'" @click="$emit('order', 'rows')"><ArrowRight :size="16" /> {{ $t('Por filas') }}</button>
      </span>
      <span v-if="next" class="text-sm text-fg-muted" role="status" data-next>{{ $t('Siguiente:') }} <strong class="font-mono text-lg text-brand-text">{{ next }}</strong></span>
    </div>

    <div v-if="quarter !== null" class="segment mb-2 w-full lg:hidden!" role="group" :aria-label="$t('Parte del rack')">
      <button v-for="(_, k) in QUARTERS" :key="k" type="button" class="flex-1 font-mono" :class="{ 'is-on': quarter === k }" :aria-pressed="quarter === k" @click="quarter = k">{{ quarterName(k) }}</button>
    </div>

    <div
      ref="grid"
      class="plate"
      :class="{ 'is-relative': relative, 'is-large': quarter !== null, 'is-moving': moving }"
      :style="{ '--cols': colsShown.length }"
      role="group"
      :aria-label="$t('Pocillos')"
      @keydown="onKey"
    >
      <template v-if="!relative">
        <span />
        <span v-for="c in colsShown" :key="`c${c}`" class="mark">{{ c + 1 }}</span>
      </template>
      <template v-for="r in rowsShown" :key="r">
        <span v-if="!relative" class="mark">{{ 'ABCDEFGH'[r] }}</span>
        <button
          v-for="w in colsShown.map(c => wells.get(keyAt(r, c))!)"
          :key="w.key"
          type="button"
          class="well"
          :class="[`is-${w.state}`, { 'is-selected': selected === w.key, 'is-next': next === w.key, 'is-dim': filter && !belongs(w, filter), 'is-flash': flash === w.key, 'has-code': section.codeSeen && section.codeBeside === w.key }]"
          :data-well="w.key"
          :title="w.title"
          :aria-label="w.title"
          :aria-pressed="selected === w.key"
          :tabindex="tabStop === w.key ? 0 : -1"
          @click="$emit('select', w.key)"
        >
          <template v-if="w.id"><span class="head">{{ w.head }}</span><span>{{ w.tail }}</span></template>
          <span v-else-if="w.state === 'conflict'">!</span>
        </button>
      </template>
    </div>

    <div class="mt-2 flex flex-wrap items-center gap-1.5">
      <button v-for="p in pills" :key="p.key" type="button" class="pill" :class="[`pill-${p.key}`, { 'is-on': filter === p.key }]" :aria-pressed="filter === p.key" :title="p.title" :data-count="p.key" @click="picked = filter === p.key ? null : p.key">
        <span class="swatch" :class="`is-${p.key}`" /><strong class="tabular-nums">{{ p.n }}</strong> {{ p.label }}
      </button>
      <button v-if="unseen.length" type="button" class="pill font-medium text-brand-text" data-mark-empty @click="$emit('empty', unseen)">
        {{ $tn(unseen.length, 'Marcar vacío el que falta', 'Marcar vacíos los {n} que faltan') }}
      </button>
    </div>
  </section>
</template>

<style scoped src="./scanGrid.css"></style>
