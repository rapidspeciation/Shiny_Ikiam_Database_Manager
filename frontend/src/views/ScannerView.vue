<script setup lang="ts">
import { computed, nextTick, onActivated, onBeforeUnmount, onDeactivated, onMounted, ref, watch } from 'vue'
import { ArrowLeft, CloudOff, Grid3x3, ListOrdered, Plus, Send, Trash2, Undo2, X } from 'lucide-vue-next'
import ScanCamera from '../components/scanner/ScanCamera.vue'
import ScanFinish from '../components/scanner/ScanFinish.vue'
import ScanGrid from '../components/scanner/ScanGrid.vue'
import ScanList from '../components/scanner/ScanList.vue'
import ScanPhotos from '../components/scanner/ScanPhotos.vue'
import ScanPhotoViewer from '../components/scanner/ScanPhotoViewer.vue'
import SessionPicker from '../components/scanner/SessionPicker.vue'
import SpecimenCard from '../components/scanner/SpecimenCard.vue'
import WellBar from '../components/scanner/WellBar.vue'
import type { PhotoSource } from '../composables/scanPhotos'
import { useScanner } from '../composables/useScanner'
import type { RackHeard } from '../composables/useScanner'
import { useScanSession } from '../composables/useScanSession'
import { RACK_ID, normalizeId } from '../lib/rack/wells'
import { indexOfTube, newList } from '../lib/scan/listEdit'
import { repeatedTubes, sectionCounts, tubeIds } from '../lib/scan/doc'
import type { CommandResult } from '../lib/scan/doc'
import { scanTitle } from '../lib/scan/export'
import type { LiveRackSnapshot } from '../lib/scan/live'
import { tubeLookup } from '../lib/scan/lookup'
import { isOpen, isRelative, newRack, wellOfTube } from '../lib/scan/rackEdit'
import { clearLookupCache } from '../lib/scan/store'
import type { ScanBy, ScanCommand, ScanSection } from '../lib/scan/types'
import type { ScanMode } from '../lib/scan/worker'
import { t, tn } from '../lib/i18n'
import { errorText, notify } from '../lib/notice'
import { useSession } from '../stores/session'

/**
 * Escáner: tubes read on the phone or laptop itself, a whole 8 × 12 rack from below or one tube after another, into
 * racks or lists that are corrected here and then sent on. Kept on the device at every change; the camera starts off.
 */
defineOptions({ name: 'ScannerView' })
const account = useSession()
const session = useScanSession()
const { scan, section, drafts, onServer, kept, loading } = session

// ---------------------------------------------------------------- what is on screen
/** Racks: the whole bottom at once, or tube by tube. A list is always tube by tube. */
const capture = ref<ScanMode>('rack')
const mode = computed<ScanMode>(() => (section.value?.kind === 'rack' ? capture.value : 'single'))
const selected = ref<string | null>(null)
const moving = ref(false)
const target = ref<string | null>(null)
const flash = ref<string | number | null>(null)
const seen = ref<ReadonlySet<string>>(new Set())
const finishing = ref(false)
/** The last thing read or refused, in words. */
const said = ref<{ text: string; bad: boolean; words?: boolean } | null>(null)
/** The last tube added, its card shown while no well is picked and it is still in the section, where it is now. */
const last = ref<string | null>(null)
const lastPlace = computed(() => {
  const s = section.value
  if (!last.value || !s) return null
  if (s.kind === 'list') return indexOfTube(s, last.value) < 0 ? null : { here: null }
  const well = wellOfTube(s, last.value)
  return well && { here: { rack: s.rackId, well } }
})
const otherRack = ref<string | null>(null)
/** The section that already has the rack in view: it is not read into this one. */
const ownedBy = ref<number | null>(null)
const contradiction = ref<string | null>(null)
const grid = ref<InstanceType<typeof ScanGrid>>()

const repeated = computed(() => (scan.value ? repeatedTubes(scan.value.doc) : new Set<string>()))
/** The series of the last tubes, so a damaged label needs its last digits only. */
const prefix = computed(() => (last.value ?? (scan.value ? tubeIds(scan.value.doc).at(-1) : undefined))?.slice(0, -4) ?? 'FS')
const sectionName = (s: ScanSection, k: number) => (s.kind === 'rack' ? (s.rackId ?? s.name) : s.name) ?? `${s.kind === 'rack' ? 'Rack' : t('Lista')} ${k + 1}`

let flashing: ReturnType<typeof setTimeout> | undefined
function show(at: string | number) {
  flash.value = null
  clearTimeout(flashing)
  void nextTick(() => {
    flash.value = at
    if (typeof at === 'string') void grid.value?.reveal(at)
    flashing = setTimeout(() => (flash.value = null), 1600)
  })
}
const placeName = (at: string | number | undefined) =>
  typeof at === 'number' ? t('la fila {n}', { n: at + 1 }) : at && !at.includes(',') ? at : t('este rack')
function refusal(out: CommandResult, id: string): string {
  switch (out.problem) {
    case 'duplicate':
      return out.section !== undefined
        ? t('{tube} ya está en {section}', { tube: id, section: `${sectionName(scan.value!.doc.sections[out.section]!, out.section)} · ${placeName(out.at)}` })
        : t('{tube} ya está en {place}', { tube: id, place: placeName(out.at) })
    case 'full': return t('El rack está lleno')
    case 'needsOrientation': return t('Primero hay que saber dónde está A1')
    case 'notCorner': return t('Ese tubo no puede estar en esa esquina: prueba otra')
    case 'rackCode': return t('{tube} es el código de un rack, no un tubo', { tube: id })
    case 'invalid': return t('{tube} no es un ID de tubo', { tube: id })
    case 'limit': return t('Este escaneo ya no admite más: empieza otro')
    default: return ''
  }
}
/** A command on the scan; what is refused is said, and a repeated tube shown where it is. */
function run(command: ScanCommand): boolean {
  const out = session.run(command)
  if (!out) return false
  const id = 'id' in command && command.id ? normalizeId(command.id) : ''
  if (!out.ok) {
    const text = refusal(out, id)
    if (text) said.value = { text, bad: true }
    // The card below is of the tube before: it would read as this one's.
    last.value = null
    if (out.problem === 'duplicate' && out.section === undefined && out.at !== undefined) show(out.at)
    if (out.problem) scanner.play('again')
    return false
  }
  said.value = null
  if (command.type === 'confirm' || command.type === 'flip') {
    contradiction.value = null
    scanner.tell(command.type)
  }
  if (command.type === 'corner') {
    selected.value = command.well
    scanner.tell({ well: command.well, id })
  }
  // The rack turned: what was picked is in another well now.
  if (command.type === 'flip' || command.type === 'toRack') selected.value = null
  placed()
  return true
}
/** The wells got their names: a place picked in the camera's view is another key now. */
function placed() {
  if (selected.value?.includes(',') && section.value?.kind === 'rack' && !isRelative(section.value)) selected.value = null
}
/** Another rack's code: the section that has it is said, else it can be added. */
function sawOther(code: string | null) {
  const at = code ? scan.value!.doc.sections.findIndex(s => s.kind === 'rack' && s.rackId === code) : -1
  ownedBy.value = at < 0 ? null : at
  otherRack.value = at < 0 ? code : null
}

// ---------------------------------------------------------------- what is read
function addTube(id: string, by: ScanBy): boolean {
  if (!run({ type: 'tube', id, by })) return false
  const s = section.value!
  last.value = id
  selected.value = null
  const { missing } = sectionCounts(s)
  said.value = { text: s.kind === 'rack' ? `${id} → ${wellOfTube(s, id)}` : id, bad: false }
  scanner.play(s.kind === 'rack' && !missing ? 'done' : 'new')
  return true
}
function rackCode(code: string) {
  const s = section.value
  if (!s) return
  if (s.kind === 'list') {
    if (run({ type: 'divider', label: code })) scanner.play('new')
  } else if (!s.rackId) {
    run({ type: 'rackInfo', patch: { rackId: code } })
    said.value = { text: `Rack ${code}`, bad: false }
    scanner.play('new')
  } else if (s.rackId !== code) sawOther(code)
}
/** Typed, or from a USB reader: into the open well that is picked, else as a tube read. */
function typed(id: string) {
  if (RACK_ID.test(id)) return rackCode(id)
  const s = section.value
  const well = selected.value
  if (s?.kind === 'rack' && well && isOpen(s.cells[well])) {
    if (run({ type: 'edit', well, id })) scanner.play('new')
  } else addTube(id, 'typed')
}
let soundAt = 0
function rackSeen(snapshot: LiveRackSnapshot): RackHeard {
  const before = section.value ? sectionCounts(section.value) : null
  const merge = session.live(snapshot)
  if (!merge || !before) return { added: false, refused: false }
  const reset = merge.ownedBy !== undefined || (merge.otherRack !== null && !snapshot.otherRackDetected)
  if (merge.ownedBy === undefined) sawOther(merge.otherRack)
  else [ownedBy.value, otherRack.value] = [merge.ownedBy, null]
  if (merge.contradiction) contradiction.value = merge.contradiction
  if (merge.seen.length !== seen.value.size || merge.seen.some(k => !seen.value.has(k))) seen.value = new Set(merge.seen)
  placed()
  if (!merge.added.length) return { added: false, refused: merge.ownedBy !== undefined || merge.otherRack !== null, reset }
  const now = sectionCounts(section.value!)
  const complete = !now.missing && !now.conflicts && section.value?.kind === 'rack' && !isRelative(section.value)
  if (complete && before.missing) {
    scanner.play('done')
    scanner.stopCamera('complete')
  } else if (performance.now() - soundAt > 700) {
    soundAt = performance.now()
    scanner.play('new')
  }
  return { added: true, refused: false }
}
/** The photo open large, by its ID. */
const viewing = ref<number | null>(null)
const sections = computed(() => scan.value?.doc.sections.map(s => s.key ?? '') ?? [])
const scanner = useScanner({ mode, section, sections, pinnedId: viewing, onRack: rackSeen, onTube: addTube, onRackCode: rackCode })
const { state: camera, reading } = scanner
/** On a phone the whole rack's camera leaves the grid its place: only what is needed while it reads stays. */
const compact = computed(() => mode.value === 'rack' && (camera.value === 'live' || camera.value === 'starting'))
/** Tubes of the section that are settled: those the grid counts as solved. */
const settled = (s: ScanSection) => (s.kind === 'list' ? sectionCounts(s).tubes : Object.values(s.cells).filter(c => c.id && !c.rivals?.length && !repeated.value.has(c.id)).length)
async function photos(files: File[], from: PhotoSource) {
  said.value = null
  const { read, failed, total } = await scanner.decodeFiles(files, from)
  const s = section.value
  // A tube refused in one of them (already in the scan) says more than the count, and another rack in view is asked about.
  if (!s || (said.value as { bad: boolean } | null)?.bad) return
  if (!read) {
    if (failed && !otherRack.value && ownedBy.value === null) said.value = { text: t('No se leyó ningún código: acércate o usa más luz'), bad: true }
    return
  }
  // One photo shows what it gave in the wells; and one left half way for another section says nothing.
  if (total < 2 || read + failed < total) return
  const n = settled(s)
  const text = failed ? t('{read} de {total} fotos leídas · {n} resueltos', { read, total, n }) : t('{total} fotos combinadas · {n} resueltos', { total, n })
  said.value = { text, bad: failed > 0, words: true }
}

// ---------------------------------------------------------------- the photos kept
const sectionPhotos = computed(() => scanner.photos.value.get(section.value?.key ?? '') ?? [])
let resume = false
function view(id: number) {
  // Nothing changes behind the photo while it is looked at.
  resume = camera.value === 'live' || camera.value === 'starting'
  scanner.pauseCamera()
  viewing.value = id
}
function closePhoto() {
  viewing.value = null
  if (resume && camera.value !== 'off') void scanner.startCamera()
  resume = false
}

// ---------------------------------------------------------------- the wells
function pick(key: string) {
  const s = section.value
  if (s?.kind !== 'rack') return
  if (!moving.value || !selected.value) return void (selected.value = selected.value === key && !moving.value ? null : key)
  if (key === selected.value) return
  // An open well takes it at once; two that change places ask first.
  if (isOpen(s.cells[key])) move(key)
  else target.value = key
}
function move(to: string | null) {
  if (!to || !selected.value) return
  if (run({ type: 'move', from: selected.value, to })) {
    selected.value = to
    show(to)
  }
  moving.value = false
  target.value = null
}
watch(selected, () => ((moving.value = false), (target.value = null)))
/** On a phone the well's bar would cover the lower wells: the page moves until the chosen one is above it. */
const page = ref<HTMLElement>()
const bar = ref<HTMLElement>()
watch(selected, key => {
  const well = key && bar.value?.offsetParent ? page.value?.querySelector(`[data-well="${key}"]`) : null
  const under = well ? well.getBoundingClientRect().bottom + 12 - bar.value!.getBoundingClientRect().top : 0
  if (under > 0) page.value!.scrollBy({ top: under, behavior: 'smooth' })
}, { flush: 'post' })

function undo() {
  const before = last.value
  // The camera would put it back at once: it waits until the person goes on.
  if (session.undo()) scanner.pauseCamera()
  last.value = before
}

// ---------------------------------------------------------------- the scan and its sections
function fresh() {
  selected.value = last.value = said.value = otherRack.value = ownedBy.value = contradiction.value = null
  seen.value = new Set()
  viewing.value = null
}
// At once, not after the page is drawn: a picture read meanwhile would go into the section that is on screen now.
watch(session.generation, () => {
  void scanner.resetRack()
  fresh()
}, { flush: 'sync' })
// The grid of an untouched rack has other names for its wells in each way of scanning.
watch(capture, () => (selected.value = null))
/** Every tube looked up as it comes in. */
watch(() => scan.value?.doc, doc => doc && tubeLookup.ask(tubeIds(doc)))
function begin(kind: 'rack' | 'list') {
  capture.value = 'rack'
  session.start(kind === 'rack' ? newRack() : newList())
  ready()
}
/** The reader and the workbook's tubes, asked for before they are needed: then both work without a connection. */
function ready() {
  void scanner.prepare()
  void tubeLookup.loadIndex()
}
const busy = ref<string | null>(null)
async function onList(id: string, what: () => Promise<void>) {
  busy.value = id
  try {
    await what()
  } catch (e) {
    notify(errorText(e), 'error')
  } finally {
    busy.value = null
  }
}
const open = (id: string) => onList(id, async () => (await session.open(id), ready()))
const remove = (id: string) => onList(id, () => session.remove(id))
async function leave() {
  scanner.stopCamera()
  finishing.value = false
  await session.close()
}
function addSection(kind: 'rack' | 'list', rackId?: string) {
  return run(kind === 'rack' ? { type: 'addRack', ...(rackId && rackId !== 'unknown' ? { rackId } : {}) } : { type: 'addList' })
}
/** From its button the camera still looks at what was scanned last: it waits for the person to change it. */
function another(kind: 'rack' | 'list') {
  if (addSection(kind)) scanner.pauseCamera()
}
/** What is sent on is what is on screen: nothing more is read meanwhile. */
function finish() {
  scanner.pauseCamera()
  finishing.value = true
}

function onKey(event: KeyboardEvent) {
  if (!scan.value || finishing.value || viewing.value !== null || (event.target as HTMLElement)?.closest?.('input, textarea, select, [contenteditable]')) return
  if ((event.ctrlKey || event.metaKey) && !event.shiftKey && event.key.toLowerCase() === 'z') {
    event.preventDefault()
    if (scan.value.undo.length) undo()
  } else if ((event.key === 'Delete' || event.key === 'Backspace') && selected.value) {
    event.preventDefault()
    run({ type: 'clear', well: selected.value })
  } else if (event.key === 'Escape') {
    if (moving.value) moving.value = false
    else selected.value = null
  }
}
function onPaste(event: ClipboardEvent) {
  if (!scan.value || finishing.value || viewing.value !== null || reading.value) return
  const data = event.clipboardData
  if (!data) return
  const images: File[] = []
  for (const item of Array.from(data.items ?? [])) {
    if (item.kind === 'file' && item.type.startsWith('image/')) {
      const file = item.getAsFile()
      if (file) images.push(file)
    }
  }
  if (!images.length) {
    for (const file of Array.from(data.files ?? [])) {
      if (file.type.startsWith('image/')) images.push(file)
    }
  }
  if (!images.length) return
  event.preventDefault()
  void photos(images, 'paste')
}
const online = () => tubeLookup.retry()
// Both hooks: kept alive, the tab is mounted once and shown many times (the same listener is added once).
const listen = () => (window.addEventListener('keydown', onKey), window.addEventListener('paste', onPaste), window.addEventListener('online', online))
const unlisten = () => (window.removeEventListener('keydown', onKey), window.removeEventListener('paste', onPaste), window.removeEventListener('online', online))
onMounted(() => (listen(), session.refresh()))
onActivated(listen)
onDeactivated(() => (unlisten(), (viewing.value = null)))
watch(() => account.user?.id, (now, before) => {
  if (now === before) return
  scanner.stopCamera()
  clearLookupCache()
})
onBeforeUnmount(() => {
  unlisten()
  clearTimeout(flashing)
  if (!account.user) clearLookupCache()
})
</script>

<template>
  <div ref="page" class="h-full overflow-x-clip overflow-y-auto">
    <SessionPicker v-if="!scan" :drafts="drafts" :server="onServer" :loading="loading" :kept="kept" :busy="busy" @start="begin" @open="open" @remove="remove" />

    <div v-else class="flex min-h-full flex-col lg:h-full" data-scan-view>
      <header class="flex items-center gap-1.5 border-b border-border bg-surface px-2 py-1">
        <button type="button" class="grid h-11 w-11 shrink-0 place-items-center rounded-md text-fg-muted hover:bg-surface-sunken" :aria-label="$t('Todos los escaneos')" :title="$t('Todos los escaneos')" @click="leave"><ArrowLeft :size="21" /></button>
        <span v-if="compact && section" class="min-w-0 flex-1 truncate px-1 text-base font-semibold sm:hidden" data-rack-name>{{ sectionName(section, scan.active) }}</span>
        <input class="min-h-11 min-w-0 flex-1 truncate rounded-md border border-transparent bg-transparent px-2 text-base font-semibold hover:border-border-strong lg:max-w-80" :class="{ 'max-sm:hidden': compact }" :value="scan.name" maxlength="120" :placeholder="scanTitle(scan) ?? $t('Escaneo sin nombre')" :aria-label="$t('Nombre del escaneo')" @change="session.patch({ name: ($event.target as HTMLInputElement).value.trim() })" />
        <span v-if="!kept" class="flex items-center gap-1 rounded bg-amber-100 px-1.5 py-0.5 text-xs text-amber-950" :title="$t('Este navegador no guarda los escaneos: termina y envía antes de cerrar la página.')"><CloudOff :size="14" /> {{ $t('No se guarda') }}</span>
        <button type="button" class="btn min-h-11 lg:ml-auto" :disabled="!scan.undo.length" :aria-label="$t('Deshacer')" data-undo @click="undo"><Undo2 :size="18" /><span class="hidden sm:inline">{{ $t('Deshacer') }}</span></button>
        <button type="button" class="btn-primary min-h-11" :disabled="reading" data-finish-open @click="finish"><Send :size="17" /> {{ $t('Terminar') }}</button>
      </header>

      <!-- The racks and lists of this scan. -->
      <nav class="scroll-row flex shrink-0 items-center gap-1.5 border-b border-border px-2 py-1" :class="{ 'max-sm:hidden': compact }" :aria-label="$t('Racks y listas')" data-sections>
        <button v-for="(s, k) in scan.doc.sections" :key="s.key" type="button" class="tab" :class="{ 'is-on': k === scan.active }" :aria-current="k === scan.active || undefined" @click="run({ type: 'switch', section: k })">
          <component :is="s.kind === 'rack' ? Grid3x3 : ListOrdered" :size="16" /><span class="font-medium">{{ sectionName(s, k) }}</span><span class="tabular-nums opacity-80">{{ sectionCounts(s).tubes }}</span>
        </button>
        <button type="button" class="tab border-dashed" data-add-rack @click="another('rack')"><Plus :size="15" /> Rack</button>
        <button type="button" class="tab border-dashed" data-add-list @click="another('list')"><Plus :size="15" /> {{ $t('Lista') }}</button>
        <button v-if="scan.doc.sections.length > 1" type="button" class="tab ml-auto border-transparent text-fg-subtle" data-remove-section :aria-label="$t('Quitar esta sección')" :title="$t('Quitar esta sección')" @click="run({ type: 'removeSection', section: scan.active })"><Trash2 :size="17" /></button>
      </nav>

      <div class="flex flex-1 flex-col gap-3 p-3 lg:grid lg:min-h-0 lg:grid-cols-[25rem_minmax(0,1fr)] lg:gap-4" :class="{ 'max-sm:gap-1.5 max-sm:py-2': compact }">
        <div class="flex flex-col gap-2.5 lg:min-h-0 lg:overflow-y-auto">
          <div v-if="section?.kind === 'rack'" class="mode" :class="{ 'max-sm:hidden!': compact }" role="group" :aria-label="$t('Qué se escanea')">
            <button type="button" :class="{ 'is-on': capture === 'rack' }" :aria-pressed="capture === 'rack'" data-mode="rack" @click="capture = 'rack'">{{ $t('Rack completo') }}</button>
            <button type="button" :class="{ 'is-on': capture === 'single' }" :aria-pressed="capture === 'single'" data-mode="single" @click="capture = 'single'">{{ $t('Tubo a tubo') }}</button>
          </div>
          <ScanCamera v-if="section" :scanner="scanner" :mode="mode" :prefix="prefix" @typed="typed" @files="photos" @notice="said = { text: $event, bad: true }" />
          <p v-if="said" role="status" class="rounded-md px-3 py-2 text-sm font-medium" :class="said.bad ? 'bg-amber-100 text-amber-950' : ['bg-brand-soft text-brand-text', { 'font-mono': !said.words }]" data-said>{{ said.text }}</p>
          <SpecimenCard v-if="last && lastPlace && !selected && mode === 'single'" :id="last" :state="tubeLookup.states.get(last)" :here="lastPlace.here" />
          <div v-if="section?.kind === 'rack' && selected" class="hidden lg:block"><WellBar :section="section" :well="selected" :states="tubeLookup.states" :moving="moving" :target="target" :prefix="prefix" @run="run" @move="moving = $event; target = null" @swap="move(target)" @close="selected = null" /></div>
        </div>

        <div class="flex min-w-0 flex-col gap-2 lg:min-h-0 lg:overflow-y-auto lg:p-1">
          <div v-if="ownedBy !== null && scan.doc.sections[ownedBy]" role="alert" class="flex flex-wrap items-center gap-2 rounded-md bg-amber-100 px-3 py-2 text-sm text-amber-950" data-owned-by>
            <span class="flex-1 font-medium">{{ $t('Este rack ya está en otra sección') }}</span>
            <button type="button" class="btn min-h-11" @click="run({ type: 'switch', section: ownedBy })">{{ $t('Ir a {section}', { section: sectionName(scan.doc.sections[ownedBy]!, ownedBy) }) }}</button>
          </div>
          <div v-if="otherRack" role="alert" class="flex flex-wrap items-center gap-2 rounded-md bg-amber-100 px-3 py-2 text-sm text-amber-950" data-other-rack>
            <span class="flex-1 font-medium">{{ otherRack === 'unknown' ? $t('Parece otro rack') : $t('Se ve otro rack: {code}', { code: otherRack }) }}</span>
            <button type="button" class="btn-primary min-h-11" @click="addSection('rack', otherRack)">{{ $t('Añadirlo') }}</button>
            <button v-if="otherRack !== 'unknown'" type="button" class="btn min-h-11" @click="run({ type: 'rackInfo', patch: { rackId: otherRack } }); otherRack = null">{{ $t('Es este mismo') }}</button>
          </div>
          <div v-if="contradiction && section?.kind === 'rack'" role="alert" class="flex flex-wrap items-center gap-2 rounded-md bg-red-50 px-3 py-2 text-sm text-error-text" data-contradiction>
            <span class="flex-1 font-medium">{{ contradiction === '?' ? $t('La cámara ve el rack al revés') : $t('La cámara ve el código junto a {well}', { well: contradiction }) }}</span>
            <button type="button" class="btn min-h-11" @click="run({ type: 'flip' })">{{ $t('Girar 180°') }}</button>
            <button type="button" class="btn min-h-11" @click="contradiction = null">{{ $t('Está bien así') }}</button>
          </div>

          <ScanGrid v-if="section?.kind === 'rack'" ref="grid" :key="section.key" :section="section" :states="tubeLookup.states" :repeated="repeated" :seen="seen" :selected="selected" :moving="moving" :flash="typeof flash === 'string' ? flash : null" :filling="mode === 'single'" @select="pick" @confirm="run({ type: 'confirm' })" @flip="run({ type: 'flip' })" @order="run({ type: 'order', order: $event })" @empty="run({ type: 'empty', wells: $event })" />
          <ScanList v-else-if="section?.kind === 'list'" :key="section.key" :section="section" :states="tubeLookup.states" :repeated="repeated" :flash="typeof flash === 'number' ? flash : null" @run="run" />
          <p v-else class="rounded-xl border-2 border-dashed border-border-strong px-4 py-10 text-center text-fg-muted">{{ $t('Añade un rack o una lista') }}</p>
          <ScanPhotos v-if="sectionPhotos.length" :class="{ 'max-sm:hidden': compact }" :photos="sectionPhotos" @open="view" />
        </div>

        <!-- On a phone the well's bar stays at the bottom edge, over the page. -->
        <div v-if="section?.kind === 'rack' && selected" ref="bar" class="sticky bottom-2 z-20 mt-auto max-h-[62dvh] overflow-y-auto rounded-xl lg:hidden">
          <WellBar :section="section" :well="selected" :states="tubeLookup.states" :moving="moving" :target="target" :prefix="prefix" @run="run" @move="moving = $event; target = null" @swap="move(target)" @close="selected = null" />
        </div>
      </div>
      <ScanPhotoViewer v-if="viewing !== null && section && sectionPhotos.length" v-model:active-photo-id="viewing" :photos="sectionPhotos" :section="section" :states="tubeLookup.states" @lookup="tubeLookup.ask([$event])" @close="closePhoto" />
      <ScanFinish v-if="finishing" :session="session" :states="tubeLookup.states" @close="finishing = false" @go="finishing = false; run({ type: 'switch', section: $event })" />
    </div>
  </div>
</template>

<style scoped>
.tab {
  display: inline-flex;
  min-width: 2.75rem;
  min-height: 2.75rem;
  flex: none;
  justify-content: center;
  align-items: center;
  gap: 0.35rem;
  border-width: 1px;
  border-color: var(--border-strong);
  border-radius: 0.45rem;
  background: var(--surface);
  padding: 0 0.7rem;
  font-size: 14px;
  color: var(--fg-muted);
}
.tab:hover:not(.is-on) {
  background: var(--surface-sunken);
}
.tab.is-on {
  border-color: var(--brand);
  background: var(--brand);
  color: var(--on-brand);
}
.mode {
  display: grid;
  flex: none;
  grid-template-columns: 1fr 1fr;
  gap: 0.2rem;
  border-radius: 0.6rem;
  background: var(--color-stone-200);
  padding: 0.2rem;
}
.mode button {
  min-height: 2.75rem;
  border-radius: 0.45rem;
  font-size: 15px;
  font-weight: 500;
  color: var(--fg-muted);
}
.mode button.is-on {
  background: var(--surface);
  color: var(--brand-text);
  box-shadow: 0 1px 3px var(--shadow);
}
</style>
