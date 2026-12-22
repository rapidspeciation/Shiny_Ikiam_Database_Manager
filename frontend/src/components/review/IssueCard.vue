<script setup lang="ts">
import SpecimenLine from '../SpecimenLine.vue'
import { computed, ref } from 'vue'
import { Check, History, Layers, PenLine, RotateCw, Undo2, X } from 'lucide-vue-next'
import ChoiceField from '../ChoiceField.vue'
import CropImage from './CropImage.vue'
import { api } from '../../lib/api'
import { errorText, notify } from '../../lib/notice'
import {
  STRENGTH_HINT,
  VERDICT_WORD,
  differingCells,
  fixText,
  groupLabel,
  otherField,
  percent,
  photoList,
  photoUrl,
  problemText,
  shown,
  stamp,
  type Issue,
  type Verdict,
} from '../../lib/review'
import { intlLocale, t } from '../../lib/i18n'

/**
 * One inconsistency: the problem, the rows side by side (differing cells in
 * red), the specimen's photos with its envelope cut out, what was read and
 * what the sheet says, the gallery's prediction, the proposed fix, and the
 * verdict buttons with who decided.
 */
const props = defineProps<{ issue: Issue; kindLabel: string; canEdit: boolean; busy: boolean }>()
const emit = defineEmits<{
  verdict: [issue: Issue, verdict: string, value: string | undefined, comment: string | undefined, finish: (error?: string) => void]
  batch: [issue: Issue, verdict: string]
  group: [key: string]
  photos: [list: { id: string; name: string }[], index: number]
  open: [sheet: string, label: string]
}>()

const comment = ref('')
const other = ref(false)
const otherValue = ref('')
const history = ref<Verdict[] | null>(null)
/** The reader sometimes turns an envelope that was upright: a person can turn it back. */
const flipped = ref(false)
const i = computed(() => props.issue)
const cells = computed(() => (i.value.table ? differingCells(i.value.table, i.value.field) : new Set<string>()))
const photos = computed(() => photoList(i.value.photos))
const envelope = computed(() => i.value.photos?.envelope)
/** The envelope opens full size with the card's other photos. */
const viewerList = computed(() => {
  const list = photos.value.map(p => ({ id: p.id, name: p.name }))
  const env = envelope.value
  return env && !list.some(p => p.id === env.fileId) ? [{ id: env.fileId, name: env.name }, ...list] : list
})
const openPhoto = (id: string) =>
  emit(
    'photos',
    viewerList.value,
    Math.max(
      0,
      viewerList.value.findIndex(p => p.id === id),
    ),
  )
const relatedList = computed(() => photoList(i.value.relatedPhotos))
const acceptLabel = computed(() => (i.value.fix ? t('Aceptar arreglo') : i.value.task ? t('Aceptar tarea') : t('Es un problema')))
const done = computed(() => i.value.verdict?.verdict === 'applied' || i.value.resolved)
/** The reading's strength (a code of the server) in words (Spanish, the keys of lib/i18n.ts). */
const STRENGTH_WORD: Record<string, string> = {
  fuerte: 'lectura fuerte',
  media: 'lectura media',
  baja: 'lectura baja',
  dudosa: 'lectura dudosa',
}
const strengthClass: Record<string, string> = {
  fuerte: 'bg-emerald-100 text-emerald-900',
  media: 'bg-amber-100 text-amber-900',
  baja: 'bg-stone-200 text-stone-700',
  dudosa: 'bg-stone-200 text-stone-700',
}
const verdictClass: Record<string, string> = {
  accepted: 'bg-emerald-100 text-emerald-900',
  other: 'bg-sky-100 text-sky-900',
  rejected: 'bg-stone-200 text-stone-700',
  applied: 'bg-brand-100 text-brand-800',
  pending: 'bg-stone-100 text-stone-600',
}
const when = (at: string) =>
  new Date(at).toLocaleString(intlLocale(), { day: '2-digit', month: '2-digit', hour: '2-digit', minute: '2-digit' })

const failed = ref<{ verdict: string; message: string } | null>(null)
function send(verdict: string) {
  if (verdict === 'other' && !otherValue.value.trim()) return notify(t('Escribe el valor correcto'), 'error')
  emit('verdict', i.value, verdict, verdict === 'other' ? otherValue.value.trim() : undefined, comment.value.trim() || undefined, error => {
    if (error) {
      failed.value = { verdict, message: error }
      return
    }
    failed.value = null
    comment.value = ''
    otherValue.value = ''
    other.value = false
    history.value = null
  })
}
async function toggleHistory() {
  if (history.value) return (history.value = null)
  try {
    history.value = (await api<{ history: Verdict[] }>(`review/verdicts?issueId=${encodeURIComponent(i.value.id)}`)).history
  } catch (e) {
    notify(errorText(e), 'error')
  }
}
</script>

<template>
  <article class="rounded-lg border border-stone-200 bg-surface p-2.5 shadow-sm">
    <header class="flex flex-wrap items-center gap-x-2 gap-y-0.5 text-xs">
      <span class="rounded bg-inverse px-1.5 py-0.5 text-xs font-medium text-on-inverse">{{ $t(kindLabel) }}</span>
      <span
        v-if="i.strength"
        class="rounded px-1.5 py-0.5 text-xs font-medium"
        :class="strengthClass[i.strength]"
        :title="$t(STRENGTH_HINT[i.strength])"
      >
        {{ STRENGTH_WORD[i.strength] ? $t(STRENGTH_WORD[i.strength]) : `lectura ${i.strength}` }}
      </span>
      <strong class="text-sm font-semibold">{{ i.cam || i.label }}</strong>
          <SpecimenLine :id="i.recordId" :label="i.cam || i.label" :sheet="i.sheet" />
      <button
        v-if="i.row && !i.resolved"
        class="hit-target text-brand-700 hover:underline"
        :title="$t('Abrir la fila en Buscador')"
        @click="emit('open', i.sheet, i.label)"
      >
        {{ $t('{sheet} fila {row}', { sheet: i.sheet, row: i.row }) }}
      </button>
      <span v-else class="text-stone-500">{{ i.sheet }}</span>
      <span v-if="i.date" class="text-xs text-stone-500">{{ i.date }}</span>
      <span v-if="i.who?.length" class="truncate text-xs text-stone-500">{{ i.who.join(' · ') }}</span>
      <span v-if="i.firstSeen" class="text-xs text-stone-400" :title="$t('Visto por primera vez')">{{
        $t('desde {date}', { date: stamp(i.firstSeen, false) })
      }}</span>
      <span
        v-if="i.verdict"
        class="ml-auto rounded px-1.5 py-0.5 text-xs font-medium"
        :class="verdictClass[i.verdict.verdict]"
        :title="i.verdict.comment ?? undefined"
      >
        {{ $t(VERDICT_WORD[i.verdict.verdict]) }}{{ i.verdict.verdict === 'other' ? `: ${i.verdict.value}` : '' }} ·
        {{ i.verdict.user }}
      </span>
    </header>
    <p class="mt-1 text-sm text-stone-900">{{ problemText(i) }}</p>

    <div class="mt-2 grid gap-3 lg:grid-cols-[minmax(0,1fr)_auto]">
      <!-- Photos: first on phones, full width; beside the details on a computer. -->
      <div
        v-if="envelope || photos.length || relatedList.length"
        class="flex flex-wrap items-start gap-2 lg:order-last lg:flex-nowrap"
      >
        <figure v-if="envelope" class="shrink-0">
          <button class="block w-full cursor-zoom-in" :title="$t('Ver la foto completa')" @click="openPhoto(envelope.fileId)">
            <CropImage
              :src="photoUrl(envelope.fileId, 1600)"
              :alt="$t('Sobre en {name}', { name: envelope.name })"
              :box="envelope.bbox"
              :aspect="envelope.aspect"
              :turned="(envelope.turned + (flipped ? 180 : 0)) % 360"
              class="h-52 w-auto"
            />
          </button>
          <figcaption class="mt-0.5 flex items-center gap-2 text-xs text-stone-500">
            {{ $t('Sobre') }} · {{ envelope.name }}
            <button
              class="ml-auto inline-flex items-center gap-1 text-brand-700 hover:underline"
              :title="$t('Girar el recorte 180°')"
              @click="flipped = !flipped"
            >
              <RotateCw :size="12" /> {{ $t('girar') }}
            </button>
          </figcaption>
        </figure>
        <div v-if="photos.length" class="grid grid-cols-2 gap-1.5">
          <figure v-for="p in photos" :key="p.id">
            <button
              class="block w-full cursor-zoom-in"
              :title="$t('{name}: ver completa', { name: p.name })"
              @click="openPhoto(p.id)"
            >
              <CropImage :src="photoUrl(p.id)" :alt="p.name" :box="p.wings" class="h-24 w-auto!" />
            </button>
            <figcaption class="max-w-[9rem] truncate text-xs text-stone-500">{{ p.name }}</figcaption>
          </figure>
        </div>
        <div v-if="relatedList.length" class="rounded border border-dashed border-stone-300 p-1.5">
          <p class="mb-1 text-xs text-stone-600">
            {{ $t('Fotos de {cam}, para comparar', { cam: i.relatedPhotos?.cam }) }}
          </p>
          <div class="flex flex-wrap gap-1.5">
            <button
              v-for="(p, n) in relatedList"
              :key="p.id"
              class="block cursor-zoom-in"
              :title="p.name"
              @click="emit('photos', relatedList, n)"
            >
              <CropImage :src="photoUrl(p.id)" :alt="p.name" :box="p.wings" class="h-20 w-auto!" />
            </button>
          </div>
        </div>
      </div>

      <div class="min-w-0 space-y-2">
        <!-- The rows involved side by side, the cells that disagree in red. -->
        <div v-if="i.table?.rows.length" class="overflow-x-auto overflow-y-clip">
          <table class="w-full border-collapse text-xs">
            <thead class="bg-stone-50 text-left text-stone-600">
              <tr>
                <th class="border-b border-stone-200 px-1.5 py-1 font-medium">{{ $t('Fila') }}</th>
                <th
                  v-for="f in i.table.fields"
                  :key="f"
                  class="border-b border-stone-200 px-1.5 py-1 font-medium whitespace-nowrap"
                >
                  {{ f }}
                </th>
              </tr>
            </thead>
            <tbody>
              <tr v-for="(r, n) in i.table.rows" :key="r.recordId">
                <td class="border-b border-stone-100 px-1.5 py-1 whitespace-nowrap">
                  <button class="block py-2 text-brand-700 hover:underline" @click="emit('open', r.sheet, r.label)">
                    {{ r.sheet === i.sheet ? '' : `${r.sheet} ` }}{{ r.row }}
                  </button>
                </td>
                <td
                  v-for="f in i.table.fields"
                  :key="f"
                  class="border-b border-stone-100 px-1.5 py-1"
                  :class="cells.has(`${n}:${f}`) ? 'bg-red-50 font-medium text-red-900' : ''"
                >
                  {{ shown(r.values[f]) }}
                </td>
              </tr>
            </tbody>
          </table>
        </div>

        <!-- What the envelope (or the model) says against the sheet. -->
        <dl
          v-if="i.ocr || i.envelopeCamid || i.envelopeText"
          class="grid grid-cols-[auto_minmax(0,1fr)] gap-x-3 gap-y-1 rounded bg-stone-50 p-2 text-xs"
        >
          <template v-if="i.ocr">
            <dt class="text-stone-500">{{ $t('Sobre dice') }}</dt>
            <dd class="font-medium text-sky-900">{{ i.ocr.read }}</dd>
            <dt class="text-stone-500">{{ $t('Hoja dice') }}</dt>
            <dd class="font-medium text-red-900">{{ i.ocr.sheet }}</dd>
          </template>
          <template v-if="i.envelopeCamid">
            <dt class="text-stone-500">{{ $t('CAM leído') }}</dt>
            <dd :class="i.envelopeCamid !== i.cam ? 'font-medium text-red-900' : ''">
              {{ i.envelopeCamid
              }}<span v-if="i.cam && i.envelopeCamid !== i.cam" class="text-stone-500">
                {{ $t('(archivo {cam})', { cam: i.cam }) }}</span
              >
            </dd>
          </template>
          <template v-if="i.envelopeText">
            <dt class="text-stone-500">{{ $t('Texto del sobre') }}</dt>
            <dd class="break-words text-stone-700">{{ i.envelopeText }}</dd>
          </template>
          <template v-if="i.curation?.decision || i.curation?.decidedBy">
            <dt class="text-stone-500">{{ $t('Curaduría') }}</dt>
            <dd class="text-stone-700">
              {{ [i.curation.decision, i.curation.note, i.curation.decidedBy].filter(Boolean).join(' · ') }}
            </dd>
          </template>
        </dl>

        <!-- The Wings Gallery's model, for species issues. -->
        <div
          v-if="
            i.prediction?.species.length &&
            (i.kind === 'ai_species' || i.kind === 'envelope_species' || i.kind === 'link_mismatch')
          "
          class="rounded border border-stone-200 p-2 text-xs"
        >
          <p class="mb-1 flex items-center gap-2 font-medium text-stone-700">
            {{ $t('IA de la galería (fotos)') }}
            <span v-if="i.ai" class="rounded bg-amber-100 px-1.5 py-0.5 text-amber-900">{{
              $t('distinta de la hoja: {value}', { value: i.ai.recorded })
            }}</span>
          </p>
          <div v-for="[name, conf] in i.prediction.species" :key="name" class="flex items-center gap-2">
            <span class="w-44 truncate">{{ name }}</span>
            <span class="h-2 flex-1 rounded bg-stone-100">
              <span class="block h-2 rounded bg-brand-600" :style="{ width: percent(conf).replace(' ', '') }" />
            </span>
            <span class="w-10 text-right tabular-nums text-stone-600">{{ percent(conf) }}</span>
          </div>
          <p v-if="i.prediction.sex" class="mt-1 text-stone-600">
            {{ $t('Sexo:') }} {{ i.prediction.sex.sex === 'male' ? $t('macho') : $t('hembra') }} ·
            {{ percent(i.prediction.sex.confidence) }}
            {{ i.prediction.sex.supported ? $t('· respaldado') : $t('· incierto') }}
          </p>
        </div>

        <p v-if="fixText(i)" class="rounded bg-emerald-50 px-2 py-1.5 text-sm text-emerald-900">
          <span class="font-medium">{{ i.task ? $t('Tarea (en Drive, no en la hoja)') : $t('Arreglo propuesto') }}:</span>
          {{ fixText(i) }}
        </p>
        <p v-else-if="!done" class="text-xs text-stone-500">
          {{ $t('Sin arreglo obvio: si hace falta, da el valor con «Otro valor».') }}
        </p>

        <!-- A batch (e.g. one day's envelopes with the same species): judged together after looking. -->
        <div
          v-if="i.group && i.group.size > 1 && !i.resolved"
          class="flex flex-wrap items-center gap-2 rounded bg-stone-50 px-2 py-1.5 text-xs"
        >
          <Layers :size="14" class="text-stone-500" />
          <span>{{ $t('Lote «{label}»: {n}', { label: groupLabel(i.group), n: i.group.size }) }}</span>
          <button class="hit-target text-brand-700 hover:underline" @click="emit('group', i.group.key)">{{ $t('ver solo el lote') }}</button>
          <template v-if="canEdit">
            <button class="btn px-2 py-0.5 text-xs" :disabled="busy" @click="emit('batch', i, 'accepted')">
              {{ $t('Aceptar los {n}', { n: i.group.size }) }}
            </button>
            <button class="btn px-2 py-0.5 text-xs" :disabled="busy" @click="emit('batch', i, 'rejected')">
              {{ $t('Rechazar los {n}', { n: i.group.size }) }}
            </button>
          </template>
        </div>

        <p v-if="i.verdict" class="text-xs text-stone-600">
          {{ $t(VERDICT_WORD[i.verdict.verdict]) }}{{ i.verdict.verdict === 'other' ? ` (${i.verdict.value})` : '' }}
          {{ $t('por') }} <strong>{{ i.verdict.user }}</strong> · {{ when(i.verdict.at)
          }}{{ i.verdict.comment ? `: ${i.verdict.comment}` : '' }}
          <button class="ml-1 inline-flex items-center gap-0.5 text-brand-700 hover:underline" @click="toggleHistory">
            <History :size="12" /> {{ $t('historial') }}
          </button>
        </p>
        <ul v-if="history" class="space-y-0.5 border-l-2 border-stone-200 pl-2 text-xs text-stone-600">
          <li v-for="(h, n) in history" :key="n">
            {{ when(h.at) }} · {{ h.user }}: {{ $t(VERDICT_WORD[h.verdict]) }}{{ h.value ? ` (${h.value})` : ''
            }}{{ h.comment ? `: ${h.comment}` : '' }}
          </li>
        </ul>

        <div v-if="canEdit && !done" class="flex flex-wrap items-center gap-2">
          <button class="btn-primary" :disabled="busy" @click="send('accepted')"><Check :size="15" /> {{ acceptLabel }}</button>
          <button class="btn" :disabled="busy" @click="send('rejected')"><X :size="15" /> {{ $t('Rechazar') }}</button>
          <button class="btn" :class="{ 'bg-stone-100': other }" :disabled="busy" @click="other = !other">
            <PenLine :size="15" /> {{ $t('Otro valor') }}
          </button>
          <button
            v-if="i.task && i.verdict && i.verdict.verdict !== 'rejected'"
            class="btn"
            :disabled="busy"
            @click="send('applied')"
          >
            {{ $t('Marcar hecho') }}
          </button>
          <button v-if="i.verdict" class="btn-ghost" :title="$t('Volver a pendiente')" :disabled="busy" @click="send('pending')">
            <Undo2 :size="15" />
          </button>
          <input
            v-model="comment"
            :disabled="busy"
            class="field-input min-w-40 flex-1 py-1 text-xs"
            :placeholder="$t('Comentario (opcional)')"
            :aria-label="$t('Comentario (opcional)')"
            maxlength="500"
          />
        </div>
        <div v-if="failed" role="alert" class="flex flex-wrap items-center gap-2 rounded bg-red-50 p-2 text-sm text-red-800">
          <span class="min-w-0 flex-1">{{ failed.message }}</span>
          <button class="btn min-h-11" :disabled="busy" @click="send(failed.verdict)">{{ $t('Reintentar') }} · {{ $t(VERDICT_WORD[failed.verdict]) }}</button>
        </div>
        <div v-if="other && canEdit" class="flex flex-wrap items-end gap-2 rounded bg-sky-50 p-2">
          <label class="min-w-48 flex-1">
            <span class="field-label">{{ $t('{field} correcto', { field: otherField(i) }) }}</span>
            <ChoiceField
              v-model="otherValue"
              :disabled="busy"
              class="field-input"
              :options="i.choices ?? []"
              :placeholder="$t('Escribe el valor')"
            />
          </label>
          <button class="btn-primary" :disabled="busy" @click="send('other')">{{ $t('Guardar') }}</button>
        </div>
      </div>
    </div>
  </article>
</template>
