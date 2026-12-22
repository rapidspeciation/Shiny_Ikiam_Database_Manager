<script setup lang="ts">
import { computed, ref } from 'vue'
import { ChevronRight, Cloud, Grid3x3, ListOrdered, Smartphone, Trash2 } from 'lucide-vue-next'
import { scanTitle } from '../../lib/scan/export'
import { scanTubeCount } from '../../lib/scan/doc'
import type { ScanListed } from '../../lib/scan/handoff'
import type { ScanRecord } from '../../lib/scan/types'
import { intlLocale } from '../../lib/i18n'

/** The Escáner's first screen: a new rack or list, and the scans of this person, on this device or saved. */
const props = defineProps<{ drafts: ScanRecord[]; server: ScanListed[]; loading: boolean; kept: boolean; busy: string | null }>()
defineEmits<{ start: [kind: 'rack' | 'list']; open: [id: string]; remove: [id: string] }>()

interface Row {
  id: string
  title: string | null
  tubes: number
  racks: number
  at: string
  /** This device has changes the server does not. */
  here: boolean
}
const rows = computed<Row[]>(() => {
  const mine: Row[] = props.drafts.map(d => ({
    id: d.id,
    title: scanTitle(d),
    tubes: scanTubeCount(d.doc),
    racks: d.doc.sections.filter(s => s.kind === 'rack').length,
    at: d.updated,
    here: !d.synced,
  }))
  const local = new Set(mine.map(r => r.id))
  const saved: Row[] = props.server
    .filter(s => !local.has(s.id))
    .map(s => ({ id: s.id, title: s.name === s.id ? null : s.name, tubes: s.counts.tubes, racks: s.counts.racks, at: s.updated_at, here: false }))
  return [...mine, ...saved].sort((a, b) => b.at.localeCompare(a.at))
})
const when = (iso: string) => new Intl.DateTimeFormat(intlLocale(), { day: 'numeric', month: 'short', hour: '2-digit', minute: '2-digit' }).format(new Date(iso))
/** The scan about to be deleted: the button asks once more in its place. */
const asking = ref<string | null>(null)
</script>

<template>
  <div class="mx-auto w-full max-w-3xl px-3 py-4 sm:px-4 sm:py-8">
    <h1 class="sr-only">{{ $t('Escáner') }}</h1>
    <div class="grid grid-cols-2 gap-3">
      <button type="button" class="launch" data-start="rack" @click="$emit('start', 'rack')">
        <span class="launch-icon"><Grid3x3 :size="26" /></span>
        <span class="text-lg font-semibold">Rack 8×12</span>
        <span class="text-sm text-fg-muted">{{ $t('Cada tubo en su pocillo') }}</span>
      </button>
      <button type="button" class="launch" data-start="list" @click="$emit('start', 'list')">
        <span class="launch-icon"><ListOrdered :size="26" /></span>
        <span class="text-lg font-semibold">{{ $t('Lista libre') }}</span>
        <span class="text-sm text-fg-muted">{{ $t('Tubos sueltos, en orden') }}</span>
      </button>
    </div>
    <p v-if="!kept" role="alert" class="mt-4 rounded-md bg-amber-100 px-3 py-2 text-sm text-amber-950">
      {{ $t('Este navegador no guarda los escaneos: termina y envía antes de cerrar la página.') }}
    </p>

    <section v-if="rows.length" class="mt-6">
      <h2 class="mb-2 text-sm font-semibold text-fg-muted">{{ $t('Tus escaneos') }}</h2>
      <ul class="divide-y divide-border overflow-hidden rounded-xl border border-border-strong bg-surface">
        <li v-for="r in rows" :key="r.id" class="flex items-stretch" :data-scan="r.id">
          <button type="button" class="group flex min-h-14 min-w-0 flex-1 items-center gap-3 px-3 py-2 text-left hover:bg-brand-soft" :disabled="busy === r.id" @click="$emit('open', r.id)">
            <component :is="r.racks ? Grid3x3 : ListOrdered" :size="20" class="shrink-0 text-brand-text" />
            <span class="min-w-0 flex-1">
              <span class="block truncate font-medium text-fg">{{ r.title ?? (r.racks ? 'Rack 8×12' : $t('Lista libre')) }}</span>
              <span class="flex items-center gap-1.5 text-xs text-fg-subtle">
                {{ $tn(r.tubes, '{n} tubo', '{n} tubos') }} · {{ when(r.at) }}
                <component :is="r.here ? Smartphone : Cloud" :size="13" :aria-label="r.here ? $t('Solo en este dispositivo') : $t('Guardado en la app')" />
              </span>
            </span>
            <ChevronRight :size="18" class="shrink-0 text-fg-subtle transition-transform group-hover:translate-x-0.5" />
          </button>
          <button v-if="asking !== r.id" type="button" class="grid w-12 shrink-0 place-items-center border-l border-border text-fg-subtle hover:bg-red-50 hover:text-error-text" :aria-label="$t('Borrar el escaneo')" @click="asking = r.id">
            <Trash2 :size="18" />
          </button>
          <span v-else class="flex shrink-0 items-center gap-1.5 border-l border-border px-2">
            <button type="button" class="btn min-h-11" @click="asking = null">{{ $t('Cancelar') }}</button>
            <button type="button" class="btn min-h-11" :disabled="busy === r.id" @click="$emit('remove', r.id)">{{ $t('Borrar') }}</button>
          </span>
        </li>
      </ul>
    </section>
    <p v-else-if="loading" class="mt-6 text-sm text-fg-subtle">{{ $t('Cargando…') }}</p>
  </div>
</template>

<style scoped>
.launch {
  display: flex;
  flex-direction: column;
  align-items: flex-start;
  gap: 0.25rem;
  border: 1px solid var(--border-strong);
  border-radius: 0.75rem;
  background: var(--surface);
  padding: 1rem;
  text-align: left;
  transition:
    transform 0.12s,
    box-shadow 0.12s,
    border-color 0.12s;
}
.launch:hover {
  border-color: var(--brand-text);
  box-shadow: 0 6px 18px var(--shadow);
  transform: translateY(-2px);
}
.launch:active {
  box-shadow: none;
  transform: scale(0.98);
}
.launch-icon {
  display: grid;
  width: 3rem;
  height: 3rem;
  place-items: center;
  margin-bottom: 0.4rem;
  border-radius: 0.6rem;
  background: var(--brand);
  color: var(--on-brand);
}
</style>
