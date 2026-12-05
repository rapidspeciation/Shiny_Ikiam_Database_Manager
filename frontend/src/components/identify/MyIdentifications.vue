<script setup lang="ts">
/**
 * «Mis identificaciones» (this phone only, lib/identifyLog.ts and lib/identifyHistory.ts): each item loads into the
 * panel when tapped, as if the photo had just been added (its result, its sex, the sex to send). «Reprocesar» when a
 * newer identifier or sex model reads photos now than the one that read it; copy or download the photo. Items kept
 * before photos were kept (no photo) show their line only.
 */
import { Copy, Download, RefreshCw, RotateCcw } from 'lucide-vue-next'
import PhotoThumb from './PhotoThumb.vue'
import { percent } from '../../lib/identifyResult'
import { locale } from '../../lib/i18n'
import type { LogEntry } from '../../lib/identifyLog'
import { t } from '../../lib/i18n'

defineProps<{ entries: (LogEntry & { reprocess: boolean; reason?: string | null })[]; current: string | null; busy: boolean }>()
defineEmits<{ load: [at: string]; reprocess: [at: string]; copy: [at: string]; download: [at: string]; forget: [] }>()
const when = (iso: string) => new Date(iso).toLocaleString(locale.value === 'es' ? 'es' : 'en', { day: 'numeric', month: 'short', hour: '2-digit', minute: '2-digit' })
const SEX = { female: '♀', male: '♂', unsure: '' } as const
/** A caterpillar / pupa / egg item: its stage word, and its taxon when one was confirmed (else «Sin identificar»). */
const STAGE = { larva: 'Oruga', pupa: 'Pupa', egg: 'Huevo' } as const
const stageOf = (e: LogEntry) => (e.imm ? t(STAGE[e.imm.stage]) : '')
const immName = (e: LogEntry) => (e.imm && 'name' in e.imm ? e.imm.name : null)
const label = (e: LogEntry) => (e.imm ? (immName(e) ?? `${stageOf(e)} · ${t('Sin identificar')}`) : (e.pick ?? e.ai))
</script>

<template>
  <details class="rounded-lg border border-border bg-surface p-3 text-sm" data-testid="my-identifications">
    <summary class="cursor-pointer font-medium">{{ $t('Mis identificaciones') }} <span class="font-normal text-fg-muted">({{ entries.length }})</span></summary>
    <ul class="mt-2 divide-y divide-border">
      <li v-for="e in entries" :key="e.at" class="flex flex-wrap items-center gap-x-2 gap-y-1 py-1.5" :class="e.at === current ? 'rounded-md bg-brand-soft' : ''" data-testid="my-identification">
        <button
          v-if="e.saved"
          type="button"
          class="flex min-w-0 flex-1 items-center gap-3 rounded-md py-0.5 pl-1 text-left hover:bg-surface-sunken disabled:cursor-wait"
          :disabled="busy"
          :aria-label="$t('Ver {name}', { name: label(e) })"
          data-testid="history-load"
          @click="$emit('load', e.at)"
        >
          <PhotoThumb :src="e.thumb" :size="48" :label="label(e)" :selected="e.at === current" inert />
          <!-- a caterpillar / pupa / egg: the immature answer, never the adult wing guess -->
          <span v-if="e.imm" class="min-w-0 flex-1" data-testid="history-immature" :data-rank="e.imm.rank">
            <template v-if="'name' in e.imm"
              ><i v-if="e.imm.rank !== 'family'" class="font-medium">{{ e.imm.name }}</i><span v-else class="font-medium">{{ e.imm.name }}</span>{{ ' '
              }}<span class="hist-stage">{{ stageOf(e) }}</span></template
            >
            <span v-else class="font-medium">{{ stageOf(e) }} · {{ $t('Sin identificar') }}</span>
            <span class="block text-xs text-fg-muted">
              {{ when(e.at) }}<template v-if="'p' in e.imm"> · {{ percent(e.imm.p) }}</template><template v-if="e.pick"> · {{ $t('Su elección') }}: <i>{{ e.pick }}</i></template>
            </span>
            <span v-if="e.reason" class="block text-xs font-medium text-pending-text" role="status" data-testid="history-reason">{{ e.reason }}</span>
          </span>
          <span v-else class="min-w-0 flex-1">
            <i class="font-medium">{{ e.pick ?? e.ai }}</i>
            <span class="block text-xs text-fg-muted">
              {{ when(e.at) }} · {{ percent(e.p) }}<template v-if="e.pick && e.pick !== e.ai"> · {{ $t('la IA sugería {ai}', { ai: e.ai }) }}</template><template v-if="e.sex && e.sex.call !== 'unsure'"> · <span class="whitespace-nowrap">{{ SEX[e.sex.call] }}<template v-if="e.sex.pct != null"> {{ e.sex.pct }} %</template></span></template>
            </span>
            <span v-if="e.reason" class="block text-xs font-medium text-pending-text" role="status" data-testid="history-reason">{{ e.reason }}</span>
          </span>
        </button>
        <span v-else class="flex min-w-0 flex-1 items-center gap-3 pl-1">
          <img v-if="e.thumb" :src="e.thumb" alt="" class="size-12 rounded-md object-cover" />
          <span class="min-w-0 flex-1">
            <i v-if="!e.imm || (immName(e) && e.imm.rank !== 'family')">{{ label(e) }}</i
            ><span v-else>{{ label(e) }}</span>
            <span class="block text-xs text-fg-muted">{{ when(e.at) }} · {{ $t('foto no guardada') }}</span>
          </span>
        </span>
        <template v-if="e.saved">
          <!-- on a phone on its own line under the name and date (a full-width line: they keep the row); inline from sm up -->
          <span v-if="e.reprocess" class="order-last basis-full pl-[3.75rem] sm:order-none sm:basis-auto sm:pl-0" data-testid="history-reprocess-line">
            <button class="btn min-h-11 px-2" :disabled="busy" data-testid="history-reprocess" :title="$t('Leer de nuevo con el modelo actual')" @click="$emit('reprocess', e.at)">
              <RefreshCw :size="15" />{{ $t('Reprocesar') }}
            </button>
          </span>
          <button class="btn-ghost size-11 shrink-0" :aria-label="$t('Copiar la foto')" :title="$t('Copiar la foto')" data-testid="history-copy" @click="$emit('copy', e.at)"><Copy :size="16" /></button>
          <button class="btn-ghost size-11 shrink-0" :aria-label="$t('Descargar la foto')" :title="$t('Descargar la foto')" data-testid="history-download" @click="$emit('download', e.at)"><Download :size="16" /></button>
        </template>
      </li>
    </ul>
    <button class="btn mt-3" @click="$emit('forget')"><RotateCcw :size="14" />{{ $t('Borrar la lista') }}</button>
  </details>
</template>

<style scoped>
.hist-stage {
  border-radius: 0.25rem;
  background: var(--brand-soft);
  color: var(--brand-text);
  padding: 0 0.375rem;
  font-size: 0.6875rem;
  font-weight: 600;
  line-height: 1.125rem;
  white-space: nowrap;
}
</style>
