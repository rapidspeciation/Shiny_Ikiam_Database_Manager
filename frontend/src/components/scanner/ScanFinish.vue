<script setup lang="ts">
import { computed, nextTick, onBeforeUnmount, onMounted, ref } from 'vue'
import { useRouter } from 'vue-router'
import { AlertTriangle, CloudOff, Copy, ExternalLink, FileSpreadsheet, Hash, Loader2, MessageSquare, Table2, X } from 'lucide-vue-next'
import type { ScanSession } from '../../composables/useScanSession'
import { sectionCounts } from '../../lib/scan/doc'
import { scanReference, scanTsv } from '../../lib/scan/export'
import { conflictOf, downloadXlsx, issuesOf, proposeDeposit, sendToChat } from '../../lib/scan/handoff'
import type { ScanIssue, ServerScan } from '../../lib/scan/handoff'
import type { LookupState, RackSection } from '../../lib/scan/types'
import { FIELD_LABELS } from '../../lib/rackDeposit'
import { errorText, notify } from '../../lib/notice'
import { t, tn, tx } from '../../lib/i18n'
import { useSession } from '../../stores/session'

/**
 * What to do with the scan: copy it as a table (also without a connection), take its Excel, propose the deposit in
 * «Cambios propuestos», or hand it to a chat. All but the table save the scan first. Nothing here writes the workbook.
 */
const props = defineProps<{ session: ScanSession; states: ReadonlyMap<string, LookupState> }>()
const emit = defineEmits<{ close: []; go: [section: number] }>()
const account = useSession()
const router = useRouter()

const scan = computed(() => props.session.scan.value!)
const racks = computed(() => scan.value.doc.sections.flatMap((s, index) => (s.kind === 'rack' ? [{ s, index, name: s.rackId ?? s.name ?? `Rack ${index + 1}` }] : [])))
const tubes = computed(() => scan.value.doc.sections.reduce((n, s) => n + sectionCounts(s).tubes, 0))
const responsable = computed(() => scan.value.responsable ?? account.user?.displayName ?? '')
const freezer = computed(() => scan.value.ultracongelador ?? 'LBI062')
const RACK_FIELDS = ['estanteria', 'fila_de_rack', 'caja'] as const
const value = (e: Event) => (e.target as HTMLInputElement).value.trim()
/** The fields are of the rack on screen: another one's are set by going to it and back. */
function setRack(index: number, patch: Partial<Pick<RackSection, 'rackId' | 'estanteria' | 'fila_de_rack' | 'caja'>>) {
  const before = scan.value.active
  props.session.run({ type: 'switch', section: index })
  props.session.run({ type: 'rackInfo', patch })
  props.session.run({ type: 'switch', section: before })
}
const code = (e: Event) => value(e).toUpperCase().replace(/[^A-Z0-9-]/g, '').slice(0, 20) || null

/** What the deposit sheet still needs, by rack. */
const waiting = computed(() =>
  racks.value.flatMap(({ s, index, name }) => {
    const { missing, conflicts } = sectionCounts(s)
    const unset = RACK_FIELDS.filter(f => !s[f])
    return [
      s.orientation === 'confirmed' ? '' : t('{rack}: falta confirmar la orientación', { rack: name }),
      s.rackId ? '' : t('{rack}: falta el código del rack', { rack: name }),
      conflicts ? tn(conflicts, '{rack}: {n} pocillo en conflicto', '{rack}: {n} pocillos en conflicto', { rack: name }) : '',
      missing && s.orientation !== 'relative' ? tn(missing, '{rack}: {n} pocillo sin tubo ni marcado vacío', '{rack}: {n} pocillos sin tubo ni marcados vacíos', { rack: name }) : '',
      unset.length ? t('{rack}: falta {fields}', { rack: name, fields: unset.map(f => t(FIELD_LABELS[f]!)).join(', ') }) : '',
    ]
      .filter(Boolean)
      .map(message => ({ section: index, message }))
  }),
)
const confirmed = computed(() => racks.value.some(r => r.s.orientation === 'confirmed' && sectionCounts(r.s).tubes))

const online = ref(typeof navigator === 'undefined' || navigator.onLine !== false)
const follow = () => (online.value = navigator.onLine !== false)
onMounted(() => (window.addEventListener('online', follow), window.addEventListener('offline', follow)))
onBeforeUnmount(() => (window.removeEventListener('online', follow), window.removeEventListener('offline', follow)))

type Action = 'anexo1' | 'list' | 'proposal' | 'chat' | 'id'
const busy = ref<Action | null>(null)
const issues = ref<ScanIssue[]>([])
const failed = ref('')
const conflict = ref<{ server: ServerScan; then: Action } | null>(null)
const file = ref<{ file: string; url: string } | null>(null)
const proposal = ref<{ link: string } | null>(null)
/** What could not be put on the clipboard or sent to T3, to copy by hand. */
const byHand = ref('')

async function copy(text: string, said: string) {
  try {
    await navigator.clipboard.writeText(text)
    byHand.value = ''
    notify(said, 'success')
  } catch {
    byHand.value = text
  }
}
const copyTable = () => copy(scanTsv(scan.value.doc, props.states), tn(tubes.value, 'Tabla copiada: {n} tubo', 'Tabla copiada: {n} tubos'))

/** Saves the scan, then does it; another device's changes stop it until the person chooses a copy. */
async function act(action: Action, over?: number) {
  if (busy.value) return
  busy.value = action
  issues.value = []
  failed.value = ''
  conflict.value = null
  try {
    const saved = await props.session.save(over)
    if (saved.conflict) return void (conflict.value = { server: saved.conflict, then: action })
    const { id } = scan.value
    const seen = { expected_rev: saved.rev }
    const who = { responsable: responsable.value, ultracongelador: freezer.value }
    if (action === 'anexo1' || action === 'list') file.value = await downloadXlsx(id, { kind: action, ...seen, ...(action === 'anexo1' ? { fields: who } : {}) })
    else if (action === 'proposal') {
      const out = await proposeDeposit({ scan: id, ...seen, ...who })
      proposal.value = { link: out.link }
      issues.value = out.issues
    } else if (action === 'chat') {
      const out = await sendToChat(scan.value, router)
      if (!out.chat) byHand.value = out.prompt
    } else await copy(scanReference(scan.value), t('Copiado: pégalo en cualquier chat del Asistente'))
  } catch (e) {
    // Changed on another device after it was last saved or opened here: nobody has looked at that copy yet.
    const server = conflictOf(e)
    if (server) return void (conflict.value = { server, then: action })
    failed.value = errorText(e)
    issues.value = issuesOf(e)
  } finally {
    busy.value = null
    // The answer is below the buttons, a conflict above them: whichever came is brought into view.
    await nextTick()
    ;(conflict.value ? clash.value : answer.value)?.scrollIntoView?.({ block: 'nearest', behavior: 'smooth' })
  }
}
const answer = ref<HTMLElement>()
const clash = ref<HTMLElement>()
function takeTheirs() {
  if (conflict.value) props.session.take(conflict.value.server)
  conflict.value = null
}
const closeOnEscape = (e: KeyboardEvent) => e.key === 'Escape' && emit('close')
</script>

<template>
  <div class="fixed inset-0 z-40 flex items-end bg-black/50 sm:items-stretch sm:justify-end" @click.self="$emit('close')" @keydown="closeOnEscape">
    <section class="flex max-h-[92dvh] w-full flex-col rounded-t-2xl bg-canvas shadow-2xl sm:max-h-none sm:max-w-md sm:rounded-none" role="dialog" aria-modal="true" :aria-label="$t('Terminar')" data-finish>
      <header class="flex items-center gap-2 border-b border-border px-4 py-2">
        <h2 class="min-w-0 flex-1 truncate text-lg font-semibold">{{ $t('Terminar') }} <span class="text-sm font-normal text-fg-subtle">{{ $tn(tubes, '{n} tubo', '{n} tubos') }}</span></h2>
        <button type="button" class="grid h-11 w-11 place-items-center rounded-md text-fg-muted hover:bg-surface-sunken" :aria-label="$t('Cerrar')" @vue:mounted="(v: { el: HTMLElement }) => v.el.focus()" @click="$emit('close')"><X :size="22" /></button>
      </header>
      <div class="flex min-h-0 flex-1 flex-col gap-3 overflow-y-auto p-4 *:shrink-0">
        <p v-if="!online" role="status" class="flex items-center gap-2 rounded-md bg-amber-100 px-3 py-2 text-sm text-amber-950"><CloudOff :size="17" class="shrink-0" /> {{ $t('Sin conexión: por ahora solo se puede copiar la tabla.') }}</p>

        <!-- Another device saved this scan since: one of the two stays. -->
        <div v-if="conflict" ref="clash" role="alert" class="rounded-lg border border-red-300 bg-red-50 p-3 text-sm text-error-text">
          <p class="mb-2 font-medium">{{ $t('Este escaneo cambió en otro dispositivo. ¿Cuál se queda?') }}</p>
          <div class="flex flex-wrap gap-2">
            <button type="button" class="btn min-h-11" @click="act(conflict.then, conflict.server.rev)">{{ $t('El de aquí') }}</button>
            <button type="button" class="btn min-h-11" @click="takeTheirs">{{ $t('El del otro dispositivo') }}</button>
          </div>
        </div>

        <div class="overflow-hidden rounded-xl border border-border-strong bg-surface">
          <button type="button" class="row" :disabled="!tubes" data-copy @click="copyTable"><Table2 :size="20" /><span>{{ $t('Copiar tabla') }}</span><Copy :size="16" class="end" /></button>
          <button type="button" class="row" :disabled="!tubes || !online || !!busy" data-list @click="act('list')"><FileSpreadsheet :size="20" /><span>{{ $t('Excel con la lista') }}</span><Loader2 v-if="busy === 'list'" :size="16" class="end animate-spin" /></button>
          <button v-if="account.canEdit" type="button" class="row" :disabled="!tubes || !online || !!busy" data-chat @click="act('chat')"><MessageSquare :size="20" /><span>{{ $t('Enviar a nuevo chat') }}</span><Loader2 v-if="busy === 'chat'" :size="16" class="end animate-spin" /></button>
          <button type="button" class="row" :disabled="!tubes || !online || !!busy" data-id @click="act('id')">
            <Hash :size="20" /><span>{{ $t('Guardar y copiar ID') }}<small class="block font-mono text-fg-subtle">{{ scan.id }}</small></span><Loader2 v-if="busy === 'id'" :size="16" class="end animate-spin" />
          </button>
        </div>

        <!-- The freezer deposit: the racks' own details, the LBI's sheet and the proposal. -->
        <div v-if="racks.length" class="rounded-xl border border-border-strong bg-surface p-3">
          <h3 class="mb-2 font-semibold">{{ $t('Depósito en el ultracongelador') }}</h3>
          <div class="grid grid-cols-2 gap-2">
            <label><span class="field-label">{{ $t('Responsable') }}</span><input class="field-input min-h-11" :value="responsable" data-responsable @change="session.patch({ responsable: value($event) })" /></label>
            <label><span class="field-label">{{ $t('Ultracongelador') }}</span><input class="field-input min-h-11 font-mono" :value="freezer" data-freezer @change="session.patch({ ultracongelador: value($event) || undefined })" /></label>
          </div>
          <fieldset v-for="r in racks" :key="r.index" class="mt-3 border-t border-border pt-2.5">
            <legend class="sr-only">{{ r.name }}</legend>
            <label class="mb-2 block"><span class="field-label">{{ $t('Código del rack') }}</span><input class="field-input min-h-11 font-mono uppercase" :value="r.s.rackId ?? ''" placeholder="FK00000000" @change="setRack(r.index, { rackId: code($event) })" /></label>
            <div class="grid grid-cols-3 gap-2">
              <label v-for="f in RACK_FIELDS" :key="f"><span class="field-label">{{ $t(FIELD_LABELS[f]!) }}</span><input class="field-input min-h-11" :value="r.s[f] ?? ''" maxlength="80" :data-field="f" @change="setRack(r.index, { [f]: value($event) })" /></label>
            </div>
          </fieldset>
          <div class="mt-3 flex flex-col gap-2">
            <button v-if="account.canEdit" type="button" class="btn-primary min-h-12 text-base" :disabled="!confirmed || !online || !!busy" data-propose @click="act('proposal')"><Loader2 v-if="busy === 'proposal'" :size="18" class="animate-spin" /> {{ $t('Crear propuesta de depósito') }}</button>
            <button type="button" class="btn min-h-11" :disabled="!!waiting.length || !online || !!busy" data-anexo1 @click="act('anexo1')"><Loader2 v-if="busy === 'anexo1'" :size="17" class="animate-spin" /><FileSpreadsheet v-else :size="17" /> {{ $t('Descargar Excel Anexo1') }}</button>
          </div>
          <template v-if="waiting.length">
            <p class="mt-3 text-sm font-medium text-amber-900">{{ confirmed ? $t('Para el Anexo1 falta:') : $t('Para el depósito falta:') }}</p>
            <ul class="mt-1 divide-y divide-border text-sm" data-waiting>
              <li v-for="w in waiting" :key="w.message"><button type="button" class="flex min-h-11 w-full items-center gap-2 text-left text-fg-muted hover:text-brand-text" @click="$emit('go', w.section)"><AlertTriangle :size="15" class="shrink-0 text-amber-700" /> {{ w.message }}</button></li>
            </ul>
          </template>
        </div>

        <div ref="answer" aria-live="polite" class="flex flex-col gap-2 text-sm">
          <p v-if="failed" role="alert" class="rounded-md bg-red-50 px-3 py-2 text-error-text">{{ failed }}</p>
          <a v-if="proposal" :href="proposal.link" target="_blank" rel="noopener" class="result" data-proposal-link><ExternalLink :size="17" /> {{ $t('Ver en Cambios propuestos') }}</a>
          <a v-if="file" :href="file.url" :download="file.file" class="result" data-file><FileSpreadsheet :size="17" /> <span class="truncate">{{ file.file }}</span></a>
          <ul v-if="issues.length" class="flex flex-col gap-1 rounded-md bg-amber-50 px-3 py-2 text-amber-900"><li v-for="(i, k) in issues" :key="k">{{ tx(i.message, i.messageMsg) }}</li></ul>
          <label v-if="byHand"><span class="field-label">{{ $t('Cópialo y pégalo en un chat del Asistente') }}</span><textarea class="field-input font-mono text-xs" rows="4" readonly :value="byHand" data-by-hand @focus="($event.target as HTMLTextAreaElement).select()" /></label>
        </div>
      </div>
    </section>
  </div>
</template>

<style scoped>
.row {
  display: flex;
  min-height: 3.25rem;
  width: 100%;
  align-items: center;
  gap: 0.75rem;
  padding: 0.4rem 0.9rem;
  text-align: left;
  font-weight: 500;
  color: var(--fg);
}
.row + .row {
  border-top: 1px solid var(--border);
}
.row > svg:first-child {
  color: var(--brand-text);
}
.row:hover:not(:disabled) {
  background: var(--brand-soft);
}
.row:disabled {
  opacity: 0.64;
}
.end {
  margin-left: auto;
  color: var(--fg-subtle);
}
.result {
  display: flex;
  min-height: 2.75rem;
  align-items: center;
  gap: 0.5rem;
  border: 1px solid var(--brand-text);
  border-radius: 0.5rem;
  background: var(--brand-soft);
  padding: 0 0.75rem;
  font-weight: 500;
  color: var(--brand-text);
}
.result:hover {
  text-decoration: underline;
}
</style>
