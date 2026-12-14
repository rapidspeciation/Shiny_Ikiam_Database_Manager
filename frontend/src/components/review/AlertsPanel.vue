<script setup lang="ts">
import { computed, ref } from 'vue'
import { AlertTriangle, ExternalLink, Info, XCircle } from 'lucide-vue-next'
import { tablesLink, type Alert, type AlertsData } from '../../lib/review'
import { dayText, unbroken } from '../../lib/dates'
import { t, tx } from '../../lib/i18n'
import { api } from '../../lib/api'
import { appHref } from '../../lib/appRoot'
import { errorText, notify } from '../../lib/notice'
import { useSession } from '../../stores/session'

/**
 * Revisión → Alertas: what the team must act on in time (server/alerts.mjs).
 * The CAM pools of the Lists sheet with what is left in each range, so a new
 * range is asked for before one runs out; and the 30-preserved rule, per
 * species: which reached 30 (mark and release from then on), which are close,
 * and which were preserved after 30, as information. And «Preguntar al
 * equipo»: insectary butterflies preserved without their CAM or tube, with a
 * button to open the row; each goes once its cells are filled.
 */
const props = defineProps<{ data: AlertsData | null }>()
const emit = defineEmits<{ changed: [] }>()
const session = useSession()
/** An admin cancels a census session left unused (its marks, if any, stay in the history). */
const cancelling = ref<string | null>(null)
async function cancelCensus(a: Alert) {
  if (a.action?.kind !== 'cancel-census' || cancelling.value) return
  if (!confirm(t('¿Cancelar esta sesión de censo? No se registra ninguna desaparición.'))) return
  cancelling.value = a.id
  try {
    await api(`census/${encodeURIComponent(a.action.census)}/cancel`, { method: 'POST', body: {} })
    notify(t('Sesión de censo cancelada'), 'success')
    emit('changed')
  } catch (e) {
    notify(errorText(e), 'error')
  } finally {
    cancelling.value = null
  }
}
const rule = computed(() => props.data?.preserveRule)
const samples = computed(() => props.data?.missingSamples ?? [])
/**
 * Where an alert's button goes: an alert about one row opens it in the Buscador, a census the
 * Censo tab, pending census proposals their chat's Cambios propuestos (the others point to this view).
 */
function alertLink(link?: string): { href: string; label: string } | null {
  const clean = link?.replace(/^#/, '')
  if (clean?.startsWith('/tablas')) return { href: appHref(clean), label: 'Abrir fila' }
  if (clean?.startsWith('/censo')) return { href: appHref(clean), label: 'Abrir Censo' }
  if (clean?.startsWith('/propuestas')) return { href: appHref(clean), label: 'Ver propuestas' }
  return null
}
const percentLeft = (left: number, size: number) => `${Math.round((100 * left) / size)} %`
const levelTone: Record<string, string> = {
  low: 'bg-amber-50 text-amber-950',
  next: '',
  idle: 'text-stone-500',
  done: 'text-stone-400',
  ok: '',
}
/** A day as the app writes it (7-Nov-26), never cut at a hyphen. */
const dayLabel = (date: string | null | undefined) => unbroken(dayText(date))
</script>

<template>
  <div class="min-h-0 flex-1 overflow-auto bg-stone-50">
    <div class="mx-auto max-w-6xl space-y-5 p-3 sm:p-4">
      <p v-if="!data" class="text-sm text-stone-500">{{ $t('Revisando…') }}</p>
      <template v-else>
        <section class="rounded-lg border border-stone-300 bg-surface p-3 shadow-sm">
          <h2 class="mb-2 font-semibold">{{ $t('Alertas') }}</h2>
          <p v-if="!data.alerts.length" class="text-sm text-stone-500">{{ $t('Nada que avisar.') }}</p>
          <ul class="space-y-1">
            <li
              v-for="a in data.alerts"
              :key="a.id"
              class="flex items-start gap-2 rounded px-2 py-1.5 text-sm"
              :class="a.level === 'warn' ? 'bg-amber-50 text-amber-950' : 'bg-stone-50 text-stone-700'"
            >
              <AlertTriangle v-if="a.level === 'warn'" :size="15" class="mt-0.5 shrink-0 text-amber-700" />
              <Info v-else :size="15" class="mt-0.5 shrink-0 text-stone-500" />
              <span
                >{{ tx(a.text, a.textMsg) }}<span v-if="a.detail" class="block text-xs opacity-80">{{ tx(a.detail, a.detailMsg) }}</span></span
              >
              <a
                v-if="alertLink(a.link)"
                :href="alertLink(a.link)!.href"
                class="ml-auto flex shrink-0 items-center gap-0.5 text-brand-700 hover:underline"
                ><ExternalLink :size="13" /> {{ $t(alertLink(a.link)!.label) }}</a
              >
              <button
                v-if="session.isAdmin && a.action?.kind === 'cancel-census'"
                class="flex shrink-0 items-center gap-0.5 text-brand-700 hover:underline disabled:opacity-50"
                :class="{ 'ml-auto': !alertLink(a.link) }"
                :disabled="cancelling === a.id"
                @click="cancelCensus(a)"
              >
                <XCircle :size="13" /> {{ $t('Cancelar sesión') }}
              </button>
            </li>
          </ul>
        </section>

        <section v-if="samples.length" class="rounded-lg border border-stone-300 bg-surface p-3 shadow-sm">
          <h2 class="font-semibold">{{ $t('Preguntar al equipo') }}</h2>
          <p class="hint mb-2">
            {{
              $t(
                'Mariposas del insectario preservadas (por causa de muerte, estado al preservar, tubo de cuerpo entero o medio de preservación) sin CAM ID ni ID de tubo, o sacrificadas con NA en esas celdas. Pregunta al equipo por ellas; desaparecen al rellenarlas.',
              )
            }}
          </p>
          <ul class="divide-y divide-stone-100 text-sm">
            <li v-for="s in samples" :key="s.recordId" class="flex flex-wrap items-center gap-x-2 gap-y-0.5 py-1">
              <strong class="w-12">{{ s.id }}</strong>
              <span class="italic">{{ s.species || '—' }}</span>
              <span class="text-xs text-stone-500">{{ dayLabel(s.date) }}</span>
              <span class="rounded bg-amber-100 px-1.5 py-0.5 text-xs text-amber-900">{{
                s.kind === 'preserved_na' ? $t('Sacrificada sin muestra (NA)') : $t('sin {fields}', { fields: s.missing.join(', ') })
              }}</span>
              <a :href="tablesLink(s.sheet, s.id)" class="btn ml-auto px-2 py-0.5 text-xs"><ExternalLink :size="13" /> {{ $t('Abrir fila') }}</a>
            </li>
          </ul>
        </section>

        <section class="rounded-lg border border-stone-300 bg-surface p-3 shadow-sm">
          <h2 class="font-semibold">{{ $t('Rangos de CAM') }}</h2>
          <p class="hint mb-2">
            {{
              $t(
                'Los CAM IDs salen de los rangos de la hoja Lists. «Quedan» cuenta los CAM IDs por encima del más alto usado en cualquier hoja; los huecos más abajo se cuentan aparte porque casi siempre se saltaron. Se avisa cuando un rango usado en el último año tiene menos de {left} o menos del {share} % libre: hay que pedir a PAS o AA un rango nuevo.',
                { left: data.thresholds.camLeft, share: Math.round(data.thresholds.camShare * 100) },
              )
            }}
          </p>
          <div v-for="p in data.camPools" :key="p.pool" class="mb-3">
            <p class="text-sm">
              <strong class="font-mono">{{ p.pool }}</strong>
              <span class="text-xs text-stone-500"> · {{ p.fields.join(', ') }}</span>
              <span
                class="ml-2 rounded px-1.5 py-0.5 text-xs font-medium"
                :class="p.level === 'ok' ? 'bg-emerald-100 text-emerald-900' : 'bg-amber-100 text-amber-900'"
                >{{ $t('quedan {n}', { n: p.left }) }}</span
              >
            </p>
            <div class="overflow-x-auto">
              <table class="mt-1 w-full border-collapse text-xs">
                <thead class="bg-stone-50 text-left text-stone-600">
                  <tr>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Rango') }}</th>
                    <th class="px-1.5 py-1 text-right font-medium">{{ $t('Tamaño') }}</th>
                    <th class="px-1.5 py-1 text-right font-medium">{{ $t('Usados') }}</th>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Más alto') }}</th>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Siguiente') }}</th>
                    <th class="px-1.5 py-1 text-right font-medium">{{ $t('Quedan') }}</th>
                    <th class="px-1.5 py-1 text-right font-medium">{{ $t('Huecos') }}</th>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Último uso') }}</th>
                  </tr>
                </thead>
                <tbody>
                  <tr v-for="r in p.ranges" :key="r.first" class="border-t border-stone-100" :class="levelTone[r.level]">
                    <td class="px-1.5 py-1 font-mono whitespace-nowrap">{{ r.first }}–{{ r.last }}</td>
                    <td class="px-1.5 py-1 text-right tabular-nums">{{ r.size }}</td>
                    <td class="px-1.5 py-1 text-right tabular-nums">{{ r.used }}</td>
                    <td class="px-1.5 py-1 font-mono">{{ r.highest ?? '—' }}</td>
                    <td class="px-1.5 py-1 font-mono">{{ r.next ?? '—' }}</td>
                    <td class="px-1.5 py-1 text-right font-semibold tabular-nums">
                      {{ r.left }} <span class="font-normal text-stone-500">({{ percentLeft(r.left, r.size) }})</span>
                    </td>
                    <td class="px-1.5 py-1 text-right tabular-nums">{{ r.gaps }}</td>
                    <td class="px-1.5 py-1 whitespace-nowrap">
                      {{ r.lastUsed ? `${r.lastUsed.cam} · ${dayLabel(r.lastUsed.date)}` : '—' }}
                    </td>
                  </tr>
                </tbody>
              </table>
            </div>
            <p v-if="p.fullRanges" class="mt-0.5 text-xs text-stone-500">
              {{ $t('{n} rangos anteriores, ya completos, no se muestran.', { n: p.fullRanges }) }}
            </p>
          </div>
        </section>

        <section v-if="rule" class="rounded-lg border border-stone-300 bg-surface p-3 shadow-sm">
          <h2 class="font-semibold">{{ $t('Regla de los {n} preservados', { n: rule.limit }) }}</h2>
          <p class="hint mb-2">
            {{
              $t(
                'Cuando una especie de Ithomiini tiene {n} individuos preservados de {places}, se deja de preservar: desde entonces se marca y libera. Se cuenta por especie (género y epíteto, sin subespecie), con cualquier propósito y todo el histórico. Las preservadas después de llegar a {n} se listan como información, no como error.',
                { n: rule.limit, places: rule.locations.join(', ') },
              )
            }}
          </p>
          <div class="grid gap-4 lg:grid-cols-[2fr_1fr]">
            <div class="overflow-x-auto">
              <h3 class="mb-1 text-sm font-semibold">{{ $t('Llegaron a {n}: marcar y liberar', { n: rule.limit }) }}</h3>
              <table class="w-full border-collapse text-xs">
                <thead class="bg-stone-50 text-left text-stone-600">
                  <tr>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Especie') }}</th>
                    <th class="px-1.5 py-1 text-right font-medium">{{ $t('Preservadas') }}</th>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Llegó a {n}', { n: rule.limit }) }}</th>
                    <th class="px-1.5 py-1 font-medium">{{ $t('Preservadas después') }}</th>
                  </tr>
                </thead>
                <tbody>
                  <tr
                    v-for="s in rule.reached"
                    :key="s.species"
                    class="border-t border-stone-100 align-top"
                    :class="s.recent ? 'bg-amber-50' : ''"
                  >
                    <td class="px-1.5 py-1 italic">{{ s.species }}</td>
                    <td class="px-1.5 py-1 text-right tabular-nums">{{ s.preserved }}</td>
                    <td class="px-1.5 py-1 whitespace-nowrap">
                      <a :href="tablesLink(s.reachedRow.sheet, s.reachedRow.label)" class="text-brand-700 hover:underline">{{
                        dayLabel(s.reachedOn)
                      }}</a>
                    </td>
                    <td class="px-1.5 py-1">
                      <span class="tabular-nums">{{ s.after }}</span>
                      <span v-if="s.afterRows.length" class="text-stone-500">
                        ·
                        <a
                          v-for="(r, i) in s.afterRows"
                          :key="r.recordId"
                          :href="tablesLink(r.sheet, r.label)"
                          class="text-brand-700 hover:underline"
                          :title="r.label"
                          >{{ $t('fila {row}', { row: r.row }) }}{{ r.date ? ` (${dayLabel(r.date)})` : ''
                          }}{{ i < s.afterRows.length - 1 ? ', ' : '' }}</a
                        >
                      </span>
                    </td>
                  </tr>
                </tbody>
              </table>
            </div>
            <div>
              <h3 class="mb-1 text-sm font-semibold">{{ $t('Cerca de {n} ({near} o más)', { n: rule.limit, near: rule.near }) }}</h3>
              <p v-if="!rule.close.length" class="text-xs text-stone-500">{{ $t('Ninguna especie.') }}</p>
              <ul class="space-y-0.5 text-xs">
                <li v-for="s in rule.close" :key="s.species" class="flex justify-between gap-2 border-t border-stone-100 py-1">
                  <span class="italic">{{ s.species }}</span>
                  <span class="tabular-nums"
                    >{{ s.preserved }} · <span class="text-amber-800">{{ $t('faltan {n}', { n: s.left }) }}</span></span
                  >
                </li>
              </ul>
            </div>
          </div>
        </section>
      </template>
    </div>
  </div>
</template>
