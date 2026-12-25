<script setup lang="ts">
import { defineAsyncComponent, onMounted, ref, watch } from 'vue'
import { RouterView, useRoute } from 'vue-router'
import AppHeader from './components/AppHeader.vue'
import GoogleBanner from './components/GoogleBanner.vue'
import SaveBar from './components/SaveBar.vue'
import LoginView from './views/LoginView.vue'
import { useKeyboard } from './composables/usePhone'
import { accountPaths, openPaths, tabs } from './router'
import { notice } from './lib/notice'
import { t3Host } from './lib/t3Host'
import { renameHost } from './lib/renameHost'
import { channelChanged, updateAvailable } from './lib/updates'
import { useLive } from './stores/live'
import { usePending } from './stores/pending'
import { useSession } from './stores/session'
import { loadSpecimens, updateSpecimens } from './lib/specimens'
import { type ServerRecord, useTables } from './stores/tables'

// Loaded with the Asistente tab, not before.
const T3Host = defineAsyncComponent(() => import('./components/T3Host.vue'))
// Loaded with the Fotos tab, and kept like T3's frame.
const RenameHost = defineAsyncComponent(() => import('./components/RenameHost.vue'))
const session = useSession()
const route = useRoute()
const pending = usePending()
const tables = useTables()
const live = useLive()

const { open: keyboard } = useKeyboard()
watch(keyboard, open => document.body.classList.toggle('keyboard-open', open))
const loadFailed = ref(false)
async function start() {
  loadFailed.value = false
  try { await session.init() } catch { loadFailed.value = true }
}
onMounted(start)
const reload = () => window.location.reload()
watch(
  () => session.user?.username,
  (name, before) => {
    // Visitors get reduced copies of a few sheets: signing in or out starts afresh.
    if (name !== before) tables.$reset()
    // The last person's check and automatic save must not fire into this session (stores/pending.ts).
    if (name !== before) pending.stopTimers()
    // Read when a page first shows a butterfly's name (lib/specimens.ts).
    loadSpecimens(!!name)
    if (!name) return live.stop()
    pending.restore()
    tables.follow()
    // The workbook's state, saves waiting for Google, everyone's Emergidos and Clutches entries (stores/live.ts).
    live.start()
  },
)
// The names a save changed: only the entries of its rows are asked for. Entries kept in the app are not in the sheet yet.
// Remote refreshes or forced reloads of Collection_data / Insectary_data also refresh the loaded index.
let savedRecords: ServerRecord[] = []
tables.$onAction(({ name, args, after }) => {
  if (name === 'merge') after(() => void savedRecords.push(...(args[0] as ServerRecord[])))
  if (name === 'refresh' || (name === 'load' && args[1] === true)) {
    const mod = args[0] as string
    if (mod === 'Collection_data' || mod === 'Insectary_data') {
      const before = tables.versions[mod] || 0
      after(() => {
        if (session.user && (tables.versions[mod] || 0) !== before) void updateSpecimens(null)
      })
    }
  }
})
watch(() => pending.lastSaved, saved => {
  const records = savedRecords
  savedRecords = []
  if (session.user && saved?.identity && saved.where !== 'app') void updateSpecimens(records.length ? records : null)
})
// A change there may be one of this device's saves that waited for Google, now written (or refused).
watch(
  () => live.ticks,
  () => {
    if (Object.keys(pending.queued).length) void pending.resolveQueued()
  },
)
</script>

<template>
  <!-- The invitation and password pages and the home page work without an account (the rest needs a login). -->
  <RouterView v-if="accountPaths.has(route.path)" />
  <div v-else-if="loadFailed" class="grid h-full place-content-center gap-3">
    {{ $t('Sin conexión con el servidor') }} <button class="btn" @click="start">{{ $t('Reintentar') }}</button>
  </div>
  <div v-else-if="!session.ready" class="grid h-full place-items-center text-stone-500">{{ $t('Cargando…') }}</div>
  <LoginView v-else-if="!session.user && !openPaths.has(route.path)" />
  <div v-else class="flex h-full flex-col">
    <!-- T3 Code, loaded once the Asistente tab was opened and kept for the session (it would reload in the tab). -->
    <T3Host v-if="session.user && t3Host.url" :key="session.user.username" />
    <!-- The Rename Photos app, loaded once its tab was opened and kept (it would lose the folder and its readings). -->
    <RenameHost v-if="session.user && renameHost.started" :key="`rename:${session.user.username}`" />
    <AppHeader v-if="!route.meta.bare" />
    <GoogleBanner v-if="session.user" />
    <!-- Tabs stay alive while another one is open: going back to Tablas does not rebuild a 13k-row grid. -->
    <main class="min-h-0 flex-1">
      <p v-if="tabs.some(tab => tab.path === route.path && ((tab.editors && !session.canEdit) || (tab.research && (!session.isReviewer || !session.settings?.research))))" class="p-4">{{ $t('Solo lectura') }}</p>
      <RouterView v-else v-slot="{ Component }">
        <KeepAlive :exclude="['HomeView', 'UsersView', 'LoginView']">
          <component :is="Component" />
        </KeepAlive>
      </RouterView>
    </main>
    <SaveBar v-if="session.user && !route.meta.bare" />
  </div>
  <!-- A new version was deployed while the page was open, or another tab switched between Stable and Lab. -->
  <div
    v-if="updateAvailable"
    role="alert"
    class="fixed top-0 inset-x-0 z-50 flex items-center gap-3 rounded-md bg-amber-100 px-4 py-2 text-sm text-amber-950 shadow-lg ring-1 ring-amber-300"
  >
    <span>{{ channelChanged ? $t('Esta página es de la otra versión de la app (Stable o Lab). Recárgala antes de guardar.') : $t('Hay una versión nueva. Guarda tus cambios antes de recargar.') }}</span>
    <button class="btn" @click="updateAvailable = false">{{ $t('Cerrar') }}</button>
    <button class="btn-primary px-3 py-1" @click="reload">{{ $t('Recargar') }}</button>
  </div>
  <!-- Messages let touches through: on a phone they sit over the grid (and its handle). -->
  <div
    v-if="notice.text"
    role="status"
    class="pointer-events-none fixed top-14 left-1/2 z-[1500] max-w-[90vw] -translate-x-1/2 rounded-md px-4 py-2 text-sm shadow-lg"
    :class="{
      'bg-inverse text-on-inverse': notice.kind === 'info',
      'bg-danger text-white': notice.kind === 'error',
      'bg-brand text-white': notice.kind === 'success',
    }"
  >
    {{ notice.text }}
  </div>
</template>
