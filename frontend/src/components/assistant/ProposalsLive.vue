<script setup lang="ts">
import {
  computed,
  defineAsyncComponent,
  h,
  nextTick,
  onActivated,
  onBeforeUnmount,
  onDeactivated,
  onMounted,
  ref,
  watch,
} from 'vue'
import { useRouter } from 'vue-router'
import { ExternalLink, Image as ImageIcon, Link, ListChecks, Maximize2, Minimize2, PanelBottom, PanelRight, X } from 'lucide-vue-next'
import type { Proposal } from '../../lib/proposals'
import type { PhotoSync } from '../../lib/photoLinks'
import WhenSeen from './WhenSeen.vue'
import { api, requestId } from '../../lib/api'
import { errorText, notify } from '../../lib/notice'
import { updateSpecimens } from '../../lib/specimens'
import {
  cardHeight,
  chatOptions,
  elsewhere,
  hasChats,
  keepChoice,
  listQuery,
  pagePath,
  placeOf,
  proposalPage,
  wholeQuery,
  withRows,
  type ChatChoice,
  type ChatEntry,
  type ChatScope,
} from '../../lib/proposalChats'
import { afterMove, seenChat, type T3Seen } from '../../lib/t3Bridge'
import { useTables } from '../../stores/tables'
import { useSession } from '../../stores/session'
import { t, tn } from '../../lib/i18n'
import { recentText, unbroken } from '../../lib/dates'

// The tables (Tabulator) load apart, so the Asistente tab and T3 start without waiting for them.
const ProposalGrid = defineAsyncComponent({
  loader: () => import('../ProposalGrid.vue'),
  loadingComponent: {
    render: () =>
      h(
        'p',
        { class: 'mt-2 rounded-md border border-stone-200 bg-surface px-3 py-6 text-sm text-stone-500' },
        t('Cargando la tabla…'),
      ),
  },
  delay: 150,
})
/** A reading of the photo folders on Drive for Photo_links (sync_photo_links): its own card. */
const PhotoLinksCard = defineAsyncComponent(() => import('./PhotoLinksCard.vue'))
/** Changes to make to the photo files on Drive (organize_photos): its own card too. */
const PhotoFilesCard = defineAsyncComponent(() => import('./PhotoFilesCard.vue'))
/** Photos uploaded to Drive without being renamed, read on the server (drive_photos): their own card. */
const DrivePhotosCard = defineAsyncComponent(() => import('./DrivePhotosCard.vue'))
/** Butterflies' photos the assistant shows (show_photos). */
const PhotoGalleryCard = defineAsyncComponent(() => import('./PhotoGalleryCard.vue'))
const PhotoCurationCard = defineAsyncComponent(() => import('./PhotoCurationCard.vue'))
/** «Revisar con la foto»: a proposal's table with its notebook photo (pan and zoom load apart too). */
const PhotoReview = defineAsyncComponent(() => import('./PhotoReview.vue'))
/** A table of rows the assistant shows (show_rows): read-only, also with Tabulator. */
const RowsTable = defineAsyncComponent({
  loader: () => import('./RowsTable.vue'),
  loadingComponent: {
    render: () =>
      h(
        'p',
        { class: 'mt-2 rounded-md border border-stone-200 bg-surface px-3 py-6 text-sm text-stone-500' },
        t('Cargando la tabla…'),
      ),
  },
  delay: 150,
})

/**
 * The assistant's proposed edits beside the T3 chat (at the right or below
 * it), or full screen in another browser tab (ProposalsView), updated while it
 * works: the request waits on the server (long polling) and returns as soon as
 * a proposal is added, revised (by the assistant or by the person in the
 * table), applied or discarded, from T3 Code (e.g. a notebook photo matched
 * with match_notebook), the chat or Revisión de datos.
 * It shows the proposals of the chat open in the T3 frame beside it (its
 * bridge says which, lib/t3Bridge; without it, or on its own browser tab, the
 * server guesses from T3, see server/t3chats.mjs), or of the chat picked in its
 * selector, or all; each table is only built when it comes into view (WhenSeen).
 * The tables of rows the assistant shows to read (show_rows) come in the same
 * list, marked as such (RowsTable): nothing to apply, they count as nothing to
 * review, and «Cerrar» takes them out.
 * «Revisar con la foto» (a notebook page's proposal with its photos, or a
 * table of rows read from notebook photos) opens its table with the photo over
 * the whole browser tab (PhotoReview); its card in the list waits meanwhile.
 */
const props = withDefaults(
  defineProps<{
    /** Where it sits beside T3; 'page' = its own browser tab. */
    layout?: 'right' | 'bottom' | 'page'
    /** Over T3 (the whole Asistente area). */
    full?: boolean
    /** Only this proposal (#/propuestas/<id>). */
    only?: string
    /** Fixed to this chat (#/propuestas?chat=…): it stays whatever chat T3 opens. */
    chat?: string
    /** What the T3 frame beside it shows (T3Frame). */
    t3?: T3Seen | null
    /** A proposal a link asks for (#/asistente?propuesta=…): its chat's list, scrolled to it. */
    focus?: { id: string } | null
    /** On its own page: open with its photo (#/propuestas/<id>?foto=1). */
    photo?: boolean
  }>(),
  { layout: 'right', full: false, only: '', chat: '', t3: null, focus: null, photo: false },
)
const emit = defineEmits<{
  count: [n: number]
  fresh: []
  close: []
  layout: [value: 'right' | 'bottom']
  full: []
  /** On its own page: the chat picked in the selector ('' = follow T3), for the page's address. */
  chat: [value: string]
  /** On its own page: «Revisar con la foto» opened or closed, for the page's address. */
  photo: [open: boolean]
}>()
const tables = useTables()
const session = useSession()
const router = useRouter()
const proposals = ref<Proposal[]>([])
const revision = ref('')
/** The chats and titles the list came with, as the server sums them up (it answers "unchanged" while they hold). */
const stamp = ref('')
const connected = ref(false)
const applying = ref(new Set<string>())
const failures = ref<Record<string, { key: string; requestId: string; message: string }>>({})
/** Proposals that just arrived, outlined for a few seconds. */
const arrived = ref(new Set<string>())
const showReviewed = ref(false)
/** The chat shown ('auto': the one open in T3), the one T3 shows (tracked), the chats with proposals. */
const chosen = ref<ChatChoice>(props.chat || 'auto')
const scope = ref<ChatScope | null>(null)
const tracked = ref<ChatScope | null>(null)
const chats = ref<ChatEntry[]>([])
/** The chat the T3 frame shows (a thread, 'draft' or 'none'); undefined: the server guesses. */
const seen = computed(() => seenChat(props.t3))
const options = computed(() => chatOptions(tracked.value, chats.value, props.chat ? scope.value : null))
const others = computed(() => elsewhere(scope.value, chats.value))
/** The time only, when the list is one chat's; with the chat's title when it mixes chats. */
const mixed = computed(() => !scope.value || scope.value.chat === 'all' || scope.value.chat === 'app')

const isTable = (p: Proposal) => p.kind === 'table'
const isSync = (p: Proposal) => p.kind === 'photo_links' || p.kind === 'photo_files' || p.kind === 'photo_review' || p.kind === 'photo_gallery' || p.kind === 'photo_curation'
/**
 * Proposals from the oldest rows of the sheet to the newest, so they are reviewed and applied in the
 * sheet's order: by sheet, then the first existing row each one changes (one with only new rows after
 * them), then the older proposal first.
 */
function byRows(a: Proposal, b: Proposal) {
  const [x, y] = [placeOf(a), placeOf(b)]
  return x.sheet.localeCompare(y.sheet) || (x.row ?? Infinity) - (y.row ?? Infinity) || String(a.createdAt ?? '').localeCompare(String(b.createdAt ?? ''))
}
const open = (p: Proposal) => p.status === 'pending' || p.status === 'partial' || p.status === 'needs_review' || p.status === 'applying' || p.status === 'queued' || p.status === 'shown'
const mine = computed(() => (props.only ? proposals.value.filter(p => p.id === props.only) : proposals.value))
/** The proposals to review (a table shown is only to read), in the sheet's order: see byRows. */
const pending = computed(() => mine.value.filter(p => open(p) && !isTable(p)).sort(byRows))
/** The last reviewed ones, the latest applied or discarded first (to find the one just applied). */
const reviewedAt = (p: Proposal) => p.appliedAt ?? p.updatedAt ?? ''
const reviewed = computed(() =>
  props.only ? [] : mine.value.filter(p => !open(p) && !isTable(p)).sort((a, b) => reviewedAt(b).localeCompare(reviewedAt(a))).slice(0, 5),
)
/**
 * The cards shown: the tables of rows the assistant opened (newest first, as answers), then the proposals
 * to review in the sheet's order; on a proposal's own page, that proposal whatever its state.
 */
const cards = computed(() =>
  props.only ? mine.value : [...mine.value.filter(p => open(p) && isTable(p)), ...pending.value],
)
/** A card's room before its table is built. */
const heightOf = (p: Proposal) => cardHeight(p.lean ? p.lean.rows : isTable(p) ? (p.rows?.length ?? 0) : isSync(p) ? 6 + ((p.sync as PhotoSync | undefined)?.byFolder?.length ?? 0) : p.changes.length)
watch(
  () => pending.value.length,
  n => emit('count', n),
  { immediate: true },
)
/** Another tab fixed to what this shows: its proposal, or the chat shown (it stays when T3 opens another chat). */
const pageLink = computed(() => router.resolve(pagePath(props.only, scope.value)).href)
const proposalLink = (id: string) => router.resolve(proposalPage(id)).href
async function copyLink(id: string) {
  const url = new URL(proposalLink(id), location.href).href
  try {
    await navigator.clipboard.writeText(url)
    notify(t('Enlace copiado'))
  } catch {
    notify(url)
  }
}

/** The page lost a proposal the server says it holds: the next request asks for the whole list. */
let whole = false
/** The digests of the proposals held as the server sent them (one changed here meanwhile is asked for again). */
const held = () => (whole ? [] : proposals.value.flatMap(p => (p.digest ? [p.digest] : [])))
function receive(next: Proposal[], first: boolean) {
  // An unchanged proposal keeps its object, so its table is not redrawn (its sheet rows edited count as a change);
  // one the page holds as it is comes as { id, digest, same } (a long proposal is not sent again).
  const before = new Map(proposals.value.map(p => [p.id, p]))
  whole = false
  const kept = next.flatMap((p): Proposal[] => {
    const old = before.get(p.id)
    if (p.same) {
      if (old && old.digest === p.digest) return [old]
      whole = true
      // Its rows arrived while the list was on its way: they stay until the next one.
      return old ? [old] : []
    }
    // Only its head, of one whose rows are here: they stay on screen until the new ones arrive.
    // Never overwrite the displayed rows' revision/updatedAt before replacement, so apply keeps its revision guard.
    if (old && !old.lean && p.lean) {
      if (old.revision !== p.revision || old.status !== p.status || old.updatedAt !== p.updatedAt) {
        stale.add(p.id)
        expectedHead.set(p.id, { revision: p.revision, updatedAt: p.updatedAt, status: p.status })
      }
      return [Object.assign(old, { status: p.status, digest: undefined })]
    }
    if (p.lean) expectedHead.set(p.id, { revision: p.revision, updatedAt: p.updatedAt, status: p.status })
    else expectedHead.delete(p.id)
    return old &&
      !old.lean === !p.lean &&
      old.revision === p.revision &&
      old.status === p.status &&
      old.updatedAt === p.updatedAt &&
      old.applied?.length === p.applied?.length &&
      old.sheetStamp === p.sheetStamp
      ? [Object.assign(old, { digest: p.digest })]
      : [p]
  })
  const fresh = first ? [] : next.filter(p => open(p) && !before.has(p.id)).map(p => p.id)
  proposals.value = kept
  loadSeen()
  if (!fresh.length) return
  emit('fresh')
  arrived.value = new Set([...arrived.value, ...fresh])
  setTimeout(() => (arrived.value = new Set([...arrived.value].filter(id => !fresh.includes(id)))), 4000)
}
/** A proposal saved from the table (the person's edits) replaces the copy shown, before the next poll. */
function replace(next: Proposal) {
  const at = proposals.value.findIndex(p => p.id === next.id)
  if (at < 0) return
  const list = [...proposals.value]
  list[at] = { ...list[at], ...next }
  proposals.value = list
}

// ------------------------------------------------------------ the rows of a card, once it is seen
/** The cards seen (or opened with their photo): theirs are the rows to have. */
const seenCards = new Set<string>()
/** Those whose rows changed while only their head came. */
const stale = new Set<string>()
/** Latest revision/timestamp/status seen in a lean head, kept apart from displayed rows until hydration catches up. */
const expectedHead = new Map<string, { revision?: number; updatedAt?: string | null; status: Proposal['status'] }>()
const loading = new Set<string>()
/** Cards whose rows could not be read: said in their place, and asked for again in a while. */
const unread = ref(new Set<string>())
function seeCard(id: string) {
  seenCards.add(id)
  loadSeen()
}
function loadSeen() {
  for (const p of proposals.value) if ((p.lean && seenCards.has(p.id)) || stale.has(p.id)) void loadRows(p.id)
}
async function loadRows(id: string, attempt = 0) {
  if (loading.has(id) || stopped) return
  loading.add(id)
  stale.delete(id)
  let again = false
  let refetch = false
  try {
    const out = await api<{ proposals: Proposal[] }>(wholeQuery(id))
    const found = out.proposals.find(p => p.id === id)
    const at = proposals.value.findIndex(p => p.id === id)
    if (found && at >= 0) {
      const cur = proposals.value[at]
      const head = expectedHead.get(id)
      const refHead = head ?? (!cur.lean ? cur : undefined)
      const revBehind = !!refHead && (refHead.revision ?? 0) > (found.revision ?? 0)
      const timeBehind = !!(refHead?.updatedAt && found.updatedAt && refHead.updatedAt > found.updatedAt)
      const timeAhead = !!(refHead?.updatedAt && found.updatedAt && found.updatedAt > refHead.updatedAt)
      const closed =
        !!refHead &&
        !timeAhead &&
        (refHead.revision ?? 0) === (found.revision ?? 0) &&
        (refHead.status === 'applied' || refHead.status === 'discarded' || refHead.status === 'closed') &&
        found.status === 'pending'
      const outdated = revBehind || timeBehind || closed
      if (outdated) {
        if (head) {
          stale.add(id)
          if (attempt < 2) refetch = true
        }
      } else {
        if (head && expectedHead.get(id) === head) expectedHead.delete(id)
        const list = [...proposals.value]
        list[at] = withRows(cur, found)
        proposals.value = list
        // The list asked for meanwhile does not know the page has these rows: asked again.
        asking?.abort()
      }
    }
    // Gone meanwhile (closed): the next list leaves it out.
    unread.value.delete(id)
  } catch {
    unread.value.add(id)
    again = true
  } finally {
    loading.delete(id)
  }
  if (refetch) return void loadRows(id, attempt + 1)
  if (!again) return
  await sleep(5000)
  const p = proposals.value.find(x => x.id === id)
  if (p && !p.lean) stale.add(id)
  if (p) void loadRows(id)
}

let stopped = false
/** Aborts the waiting request when the person picks another chat, so the list changes at once. */
let asking: AbortController | null = null
// Another tab of the app on screen (this view kept alive): no asking meanwhile; back here, it asks
// at once with the revision it holds (answered at once if anything changed).
let active = true
let resume: (() => void) | null = null
onDeactivated(() => {
  active = false
  asking?.abort()
  // Another tab of the app: the photo over the whole tab goes too.
  if (props.layout !== 'page') reviewing.value = null
})
onActivated(() => {
  active = true
  resume?.()
  resume = null
})
function choose(value: string) {
  // Its own page keeps the chat in its address (fixed to it; 'auto' follows T3 again).
  if (props.layout === 'page') return emit('chat', value === 'auto' ? '' : value)
  chosen.value = value === tracked.value?.chat ? 'auto' : value
  asking?.abort()
}
watch(
  () => props.chat,
  chat => {
    chosen.value = chat || 'auto'
    asking?.abort()
  },
)
watch(
  () => props.only,
  () => asking?.abort(),
)
// Another chat opened in the frame: its list at once (a chat picked by hand gives way to it, a fixed one stays).
watch(seen, (now, before) => {
  if (!props.chat) chosen.value = afterMove(chosen.value, before, now)
  asking?.abort()
})
const sleep = (ms: number) => new Promise(resolve => setTimeout(resolve, ms))
const visible = () =>
  new Promise<void>(resolve => {
    const done = () => {
      if (document.visibilityState !== 'visible') return
      document.removeEventListener('visibilitychange', done)
      resolve()
    }
    document.addEventListener('visibilitychange', done)
  })
/** Follows the list for as long as the tab is open; a hidden browser tab stops asking. */
async function follow() {
  let first = true
  let asked = ''
  while (!stopped) {
    if (!active) await new Promise<void>(go => (resume = go))
    if (document.visibilityState !== 'visible') await visible()
    const ask = (asking = new AbortController())
    const wanted = props.only || `${chosen.value} ${seen.value ?? ''}`
    try {
      const out = await api<
        | { revision: string; stamp: string; scope: ChatScope; follow: ChatScope; chats: ChatEntry[]; proposals: Proposal[] }
        | { unchanged: true; revision: string; stamp: string }
      >(
        listQuery({
          chosen: chosen.value,
          follow: tracked.value,
          seen: seen.value,
          only: props.only,
          revision: asked === wanted && !whole ? revision.value : '',
          stamp: stamp.value,
          have: held(),
          rows: proposals.value.filter(p => !p.lean).map(p => p.id),
        }),
        { signal: ask.signal },
      )
      connected.value = true
      // Nothing new but this page's own edits (it has those): the list stays as it is.
      if ('unchanged' in out) {
        revision.value = out.revision
        continue
      }
      // Another chat's list: its proposals are not new arrivals.
      const moved = !scope.value || out.scope.chat !== scope.value.chat || asked !== wanted
      receive(out.proposals, first || moved)
      if (!props.chat) chosen.value = keepChoice(chosen.value, tracked.value, out.follow)
      scope.value = out.scope
      tracked.value = out.follow
      chats.value = out.chats
      revision.value = out.revision
      stamp.value = out.stamp ?? ''
      asked = wanted
      first = false
    } catch {
      // Picked another chat meanwhile: asked again at once.
      if (ask.signal.aborted) continue
      connected.value = false
      await sleep(5000)
    }
  }
}
onMounted(follow)
onBeforeUnmount(() => {
  stopped = true
  asking?.abort()
})

// ------------------------------------------------------------ a proposal a link asks for
/** The proposal to bring into view once it is in the list (its chat chosen if it is not). */
const focusing = ref<string | null>(null)
const listBox = ref<HTMLElement>()
let lookedUp = ''
async function bring() {
  const id = focusing.value
  if (!id) return
  const found = proposals.value.find(p => p.id === id)
  if (!found) {
    if (lookedUp === id || props.only || !connected.value) return
    lookedUp = id
    try {
      const out = await api<{ proposals: { id: string; chat?: string | null }[] }>(wholeQuery(id))
      const it = out.proposals.find(p => p.id === id)
      if (it && focusing.value === id) choose(it.chat || 'app')
    } catch {
      /* stays on the list shown */
    }
    return
  }
  focusing.value = null
  lookedUp = ''
  if (!open(found)) showReviewed.value = true
  arrived.value = new Set([...arrived.value, id])
  setTimeout(() => (arrived.value = new Set([...arrived.value].filter(other => other !== id))), 4000)
  await nextTick()
  listBox.value?.querySelector(`[data-proposal="${id}"]`)?.scrollIntoView({ block: 'start', behavior: 'smooth' })
}
watch(
  () => props.focus,
  value => {
    if (!value) return
    focusing.value = value.id
    lookedUp = ''
    void bring()
  },
  { immediate: true },
)
watch([proposals, connected], () => void bring())

async function apply(proposal: Proposal, indexes: number[], at: number | undefined, doubtful?: 'confirm' | 'skip', sheets?: string[]) {
  if (applying.value.has(proposal.id)) return
  if (stale.has(proposal.id) || expectedHead.has(proposal.id)) {
    void loadRows(proposal.id)
    return
  }
  applying.value.add(proposal.id)
  const key = JSON.stringify([indexes, at, doubtful, sheets])
  const prior = failures.value[proposal.id]
  const id = prior?.key === key ? prior.requestId : requestId()
  delete failures.value[proposal.id]
  try {
    const out = await api<{ status: Proposal['status']; applied: number[]; keptFromSheet?: unknown[]; left?: string[] }>(
      `chat/proposals/${proposal.id}/apply`,
      {
        method: 'POST',
        body: { requestId: id, indexes, revision: at, ...(doubtful ? { doubtful } : {}), ...(sheets ? { sheets } : {}) },
      },
    )
    proposal.status = out.status
    // One sheet's rows written, the others still pending: the list brings it again with its rows marked.
    proposal.applied = out.status === 'pending' ? null : out.applied
    proposal.digest = undefined
    // A failed refresh after a successful write must never offer a second write.
    const loaded = Object.keys(tables.tables)
    await Promise.allSettled(loaded.map(sheet => tables.load(sheet, true)))
    if (!loaded.includes('Collection_data') && !loaded.includes('Insectary_data')) void updateSpecimens(null)
    // Google is not answering: the save waits in the app and is written on its own (server/outbox.mjs).
    if (out.status === 'queued')
      return notify(tn(out.applied.length, 'Google Sheets no responde: {n} fila espera y se escribirá sola', 'Google Sheets no responde: {n} filas esperan y se escribirán solas'))
    const applied = tn(out.applied.length, '{n} fila aplicada en Google Sheets', '{n} filas aplicadas en Google Sheets')
    // Cells (or new rows) edited in the sheet meanwhile, left as the sheet has them.
    const kept = out.keptFromSheet?.length ?? 0
    notify(
      [
        applied,
        kept ? tn(kept, '{n} cambio se dejó como está en la hoja', '{n} cambios se dejaron como están en la hoja') : '',
        out.left?.length ? t('pendiente: {sheets}', { sheets: out.left.join(', ') }) : '',
      ]
        .filter(Boolean)
        .join(' · '),
      'success',
    )
  } catch (e) {
    // Changed meanwhile by the assistant, or doubtful cells to look at first: still pending.
    const code = (e as { code?: string }).code
    // What the server left it as: refused as a whole (nothing written), it is still pending.
    const status = ((e as { details?: { status?: Proposal['status'] } }).details?.status ?? null) as Proposal['status'] | null
    if (code === 'doubtful_unchecked') notify(t('Hay celdas dudosas sin revisar: revísalas o elige cómo aplicarlas'), 'error')
    else if (code === 'sheet_changed_again')
      notify(t('Alguien volvió a editar en la hoja celdas que ya habías elegido: elige de nuevo (en violeta)'), 'error')
    else {
      proposal.digest = undefined
      if (status) proposal.status = status
      // A transport failure says nothing about the server state. Keep the card
      // pending and reuse the request ID if the person retries the same selection.
      if ((!status || status === 'pending') && code !== 'proposal_changed' && code !== 'proposal_used') {
        failures.value[proposal.id] = { key, requestId: id, message: errorText(e) }
      }
      notify(
        code === 'BATCH_CONFLICT' && status === 'pending'
          ? `${errorText(e)} · ${t('Las celdas que cambiaron en la hoja salen en violeta.')}`
          : errorText(e),
        'error',
      )
    }
  } finally {
    applying.value.delete(proposal.id)
  }
}
/** A reading of the photo folders began to be written: the list brings its progress from here on. */
function started(proposal: Proposal) {
  proposal.status = 'applying'
  proposal.digest = undefined
}
/** «Descartar» a proposal, or «Cerrar» a table of rows. */
async function discard(proposal: Proposal) {
  try {
    // A proposal with a sheet's rows written already ends applied (the rest left out).
    const out = await api<{ status: Proposal['status'] }>(`chat/proposals/${proposal.id}/discard`, { method: 'POST', body: {} })
    proposal.status = out?.status ?? (isTable(proposal) ? 'closed' : 'discarded')
    proposal.digest = undefined
  } catch (e) {
    notify(errorText(e), 'error')
  }
}
// ------------------------------------------------------------ review with the photo
/** The proposal reviewed with its photo (over the whole tab), and the photo shown. */
const reviewing = ref<{ id: string; photo: number } | null>(null)
const reviewed$ = computed(() => (reviewing.value ? (proposals.value.find(p => p.id === reviewing.value!.id) ?? null) : null))
const photosOf = (p: Proposal) => p.page?.photos ?? 0
function review(p: Proposal, photo = 0) {
  reviewing.value = { id: p.id, photo }
  seeCard(p.id)
  if (props.layout === 'page') emit('photo', true)
}
function endReview() {
  const id = reviewing.value?.id
  reviewing.value = null
  if (props.layout === 'page') emit('photo', false)
  // Back at its card in the list.
  if (id) void nextTick(() => listBox.value?.querySelector(`[data-proposal="${id}"]`)?.scrollIntoView({ block: 'nearest' }))
}
// A page opened with ?foto=1: its proposal with its photo once it arrives.
watch(
  [() => props.photo, mine],
  () => {
    if (!props.photo || !props.only || reviewing.value) return
    const p = mine.value.find(x => x.id === props.only)
    if (p && photosOf(p)) reviewing.value = { id: p.id, photo: 0 }
  },
  { immediate: true },
)
watch(
  () => props.photo,
  open => {
    if (!open && reviewing.value && props.layout === 'page') reviewing.value = null
  },
)
/** Where a proposal came from and when («T3 Code · 06:18», with its day when it is not today's): for admins only, the team does not need the machinery. */
const origin = (p: Proposal) =>
  session.isAdmin
    ? [mixed.value ? p.source : '', unbroken(recentText(p.createdAt))]
        .filter(Boolean)
        .join(' · ')
    : ''
</script>

<template>
  <aside class="flex min-h-0 flex-col bg-stone-50">
    <header class="flex items-center gap-1.5 border-b border-stone-200 bg-surface px-3 py-1.5">
      <ListChecks :size="15" class="text-emerald-700" />
      <h2 class="text-sm font-medium">{{ $t('Cambios propuestos') }}</h2>
      <span class="text-xs text-stone-500">{{
        pending.length ? $t('{n} por revisar', { n: pending.length }) : $t('nada por revisar')
      }}</span>
      <span
        class="ml-auto flex items-center gap-1 text-xs"
        :class="connected ? 'text-emerald-700' : 'text-stone-400'"
        :title="
          connected ? $t('Se actualiza en cuanto el asistente propone o corrige algo') : $t('Sin conexión; se vuelve a intentar')
        "
      >
        <span class="h-1.5 w-1.5 rounded-full" :class="connected ? 'bg-emerald-600' : 'bg-stone-400'" /> {{ $t('en vivo') }}
      </span>
      <template v-if="layout !== 'page'">
        <span class="mx-1 hidden h-4 w-px bg-stone-200 md:block" />
        <button
          class="btn-ghost hidden md:inline-flex"
          :class="{ 'bg-stone-100 text-emerald-800': layout === 'right' && !full }"
          :title="$t('A la derecha del chat')"
          :aria-label="$t('Panel a la derecha')"
          @click="emit('layout', 'right')"
        >
          <PanelRight :size="15" />
        </button>
        <button
          class="btn-ghost hidden md:inline-flex"
          :class="{ 'bg-stone-100 text-emerald-800': layout === 'bottom' && !full }"
          :title="$t('Debajo del chat')"
          :aria-label="$t('Panel debajo')"
          @click="emit('layout', 'bottom')"
        >
          <PanelBottom :size="15" />
        </button>
        <button class="btn-ghost" :title="full ? $t('Volver a ver el chat') : $t('Pantalla completa')" @click="emit('full')">
          <Minimize2 v-if="full" :size="15" /><Maximize2 v-else :size="15" />
        </button>
        <a
          class="btn-ghost"
          :href="pageLink"
          target="_blank"
          rel="noopener"
          :title="$t('Abrir en otra pestaña (p. ej. en otra pantalla): estas propuestas, aunque aquí cambies de chat')"
          :aria-label="$t('Abrir en otra pestaña')"
        >
          <ExternalLink :size="15" />
        </a>
        <button class="btn-ghost" :title="$t('Ocultar los cambios propuestos')" @click="emit('close')"><X :size="15" /></button>
      </template>
    </header>
    <!-- Whose proposals: the chat open in T3 (followed), another chat with proposals, those outside T3, all. -->
    <div
      v-if="!only && (chat || hasChats(tracked, chats))"
      class="flex items-center gap-2 border-b border-stone-200 bg-surface px-3 py-1 text-xs text-stone-600"
    >
      <select
        class="min-w-0 max-w-full truncate rounded border border-control bg-surface py-0.5 pr-6 pl-1.5 text-xs text-stone-800"
        :value="chosen"
        :aria-label="$t('Propuestas de qué chat')"
        :title="
          tracked?.how === 'recent'
            ? $t('El Asistente no indica qué chat está abierto: se muestra el último con actividad. Elige otro aquí.')
            : $t('Las propuestas del chat abierto en el Asistente; elige otro chat o todos aquí.')
        "
        @change="choose(($event.target as HTMLSelectElement).value)"
      >
        <option v-for="o in options" :key="o.value" :value="o.value">{{ o.label }}</option>
      </select>
      <button v-if="others" class="shrink-0 hover:text-emerald-800 hover:underline" @click="choose('all')">
        {{ $tn(others, '{n} propuesta más en otro chat', '{n} propuestas más en otros chats') }}
      </button>
    </div>
    <!-- A size container: each table is at most its height (ProposalSheet), so its column names stay in sight. -->
    <div ref="listBox" class="min-h-0 flex-1 overflow-y-auto px-3 [container-type:size]" data-lazy-root>
      <p v-if="!cards.length" class="py-4 text-sm text-stone-500">
        <template v-if="only && !mine.length">{{ scope ? $t('No se encontró esta propuesta en tu cuenta.') : $t('Cargando…') }}</template>
        <template v-else>
          <strong v-if="scope?.chat === 'draft'" class="block font-medium text-stone-700">{{
            $t('Aún no hay propuestas en este chat.')
          }}</strong>
          <strong v-else-if="!mixed" class="block font-medium text-stone-700">{{ $t('Este chat no tiene cambios por revisar.') }}</strong>
          {{
            $t(
              'Cuando el asistente proponga cambios en la hoja aparecerán aquí al momento, con las celdas cambiadas en verde. Puedes corregirlas en la tabla como en Colecta o pedírselo al asistente (la tabla cambia en vivo); luego pulsa Aplicar, o dile «sí, aplícalo» en el chat.',
            )
          }}
        </template>
      </p>
      <div
        v-for="p in cards"
        :key="p.id"
        :data-proposal="p.id"
        class="rounded-md transition-shadow duration-700"
        :class="{ 'ring-2 ring-emerald-400': arrived.has(p.id) }"
      >
        <div class="mt-2 flex items-center gap-1 px-1 text-xs text-stone-500">
          <span class="min-w-0 truncate">{{ origin(p) }}</span>
          <button
            v-if="photosOf(p)"
            type="button"
            class="hit-target ml-auto flex shrink-0 items-center gap-1 rounded border border-stone-300 bg-surface px-1.5 py-0.5 text-stone-700 hover:border-emerald-600 hover:text-emerald-800 max-sm:min-h-8 max-sm:px-2.5 max-sm:text-sm"
            :title="$t('La tabla y la foto del cuaderno juntas, en esta pestaña: la foto se acerca, se mueve y se gira')"
            @click="review(p)"
          >
            <ImageIcon :size="12" /> {{ $t('Revisar con la foto') }}
          </button>
          <a
            v-if="only !== p.id"
            class="shrink-0 rounded p-1 hover:bg-stone-200 hover:text-stone-800"
            :class="{ 'ml-auto': !photosOf(p) }"
            :href="proposalLink(p.id)"
            target="_blank"
            rel="noopener"
            :title="isTable(p) ? $t('Abrir esta tabla sola en otra pestaña') : $t('Abrir esta propuesta sola en otra pestaña')"
            :aria-label="isTable(p) ? $t('Abrir esta tabla sola en otra pestaña') : $t('Abrir esta propuesta sola en otra pestaña')"
          >
            <ExternalLink :size="12" />
          </a>
          <button
            class="shrink-0 rounded p-1 hover:bg-stone-200 hover:text-stone-800"
            :class="{ 'ml-auto': only === p.id && !photosOf(p) }"
            :title="isTable(p) ? $t('Copiar el enlace de esta tabla') : $t('Copiar el enlace de esta propuesta')"
            :aria-label="isTable(p) ? $t('Copiar el enlace de esta tabla') : $t('Copiar el enlace de esta propuesta')"
            @click="copyLink(p.id)"
          >
            <Link :size="12" />
          </button>
        </div>
        <!-- Open with its photo over the tab: its table is there meanwhile. -->
        <p
          v-if="reviewing?.id === p.id"
          class="mt-2 flex items-center gap-2 rounded-md border border-stone-300 bg-surface px-3 py-3 text-xs text-stone-600"
        >
          <ImageIcon :size="14" class="text-emerald-700" /> {{ $t('Abierta con la foto') }}
          <button type="button" class="btn ml-auto" @click="endReview">{{ $t('Volver a la lista') }}</button>
        </p>
        <WhenSeen v-else :height="heightOf(p)" @seen="seeCard(p.id)">
          <p
            v-if="p.lean"
            data-loading-rows
            class="mt-2 rounded-md border border-stone-200 bg-surface px-3 py-6 text-sm text-stone-500"
            :style="{ height: `min(${heightOf(p)}px, calc(100cqh - 1rem))` }"
          >
            {{ unread.has(p.id) ? $t('Sin conexión; se vuelve a intentar') : $t('Cargando la tabla…') }}
          </p>
          <RowsTable v-else-if="isTable(p)" :table="p" @close="discard(p)" @photo="n => review(p, n)" />
          <PhotoFilesCard v-else-if="p.kind === 'photo_files'" :proposal="p" @discard="discard(p)" @started="started(p)" />
          <DrivePhotosCard v-else-if="p.kind === 'photo_review'" :proposal="p" @discard="discard(p)" />
          <PhotoGalleryCard v-else-if="p.kind === 'photo_gallery'" :proposal="p" @discard="discard(p)" />
          <PhotoCurationCard v-else-if="p.kind === 'photo_curation'" :proposal="p" @discard="discard(p)" @started="started(p)" />
          <PhotoLinksCard v-else-if="isSync(p)" :proposal="p" @discard="discard(p)" @started="started(p)" />
          <ProposalGrid
            v-else
            :proposal="p"
            :busy="applying.has(p.id)"
            :failed="failures[p.id]?.message"
            @apply="(indexes, at, doubtful, sheets) => apply(p, indexes, at, doubtful, sheets)"
            @discard="discard(p)"
            @replace="replace"
            @photo="n => review(p, n)"
          />
        </WhenSeen>
      </div>
      <details
        v-if="reviewed.length"
        class="mt-3"
        :open="showReviewed"
        @toggle="showReviewed = ($event.target as HTMLDetailsElement).open"
      >
        <summary class="cursor-pointer text-xs text-stone-600">
          {{ $t('Revisados hace poco ({n})', { n: reviewed.length }) }}
        </summary>
        <!-- Their tables are only built when opened. -->
        <div
          v-for="p in showReviewed ? reviewed : []"
          :key="p.id"
          :data-proposal="p.id"
          class="rounded-md transition-shadow duration-700"
          :class="{ 'ring-2 ring-emerald-400': arrived.has(p.id) }"
        >
          <p class="mt-2 px-1 text-xs text-stone-500">{{ origin(p) }}</p>
          <WhenSeen :height="heightOf(p)" @seen="seeCard(p.id)">
            <p
              v-if="p.lean"
              data-loading-rows
              class="mt-2 rounded-md border border-stone-200 bg-surface px-3 py-6 text-sm text-stone-500"
              :style="{ height: `min(${heightOf(p)}px, calc(100cqh - 1rem))` }"
            >
              {{ unread.has(p.id) ? $t('Sin conexión; se vuelve a intentar') : $t('Cargando la tabla…') }}
            </p>
            <PhotoFilesCard v-else-if="p.kind === 'photo_files'" :proposal="p" />
            <DrivePhotosCard v-else-if="p.kind === 'photo_review'" :proposal="p" />
            <PhotoGalleryCard v-else-if="p.kind === 'photo_gallery'" :proposal="p" />
            <PhotoCurationCard v-else-if="p.kind === 'photo_curation'" :proposal="p" />
            <PhotoLinksCard v-else-if="isSync(p)" :proposal="p" />
            <ProposalGrid v-else :proposal="p" @photo="n => review(p, n)" />
          </WhenSeen>
        </div>
      </details>
      <!-- Room after the last card without leaving a gap under the sticky «Aplicar» bar. -->
      <div class="h-3" aria-hidden="true" />
    </div>
    <Teleport to="body">
      <PhotoReview
        v-if="reviewing && reviewed$ && !reviewed$.lean"
        :proposal="reviewed$"
        :busy="applying.has(reviewed$.id)"
        :failed="failures[reviewed$.id]?.message"
        :photo="reviewing.photo"
        @update:photo="n => reviewing && (reviewing = { ...reviewing, photo: n })"
        @close="endReview"
        @apply="(indexes, at, doubtful, sheets) => reviewed$ && apply(reviewed$, indexes, at, doubtful, sheets)"
        @discard="reviewed$ && discard(reviewed$)"
        @replace="replace"
      />
    </Teleport>
  </aside>
</template>
