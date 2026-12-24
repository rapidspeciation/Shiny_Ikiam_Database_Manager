import { defineStore } from 'pinia'
import { api, setCsrf } from '../lib/api'
import type { Module, Settings, SyncStatus, User } from '../lib/types'
import { setStagedSaving } from '../lib/stagedSwitch'
import { t } from '../lib/i18n'
import { momentText } from '../lib/dates'

interface Bootstrap {
  user: User
  csrf: string
  modules: Module[]
  settings: Settings
  sync: SyncStatus
}

// Franz Chandi's account on the production database (users.id).
const OFFLINE_ID_TESTER = 'cebc6f0ddb14f86ecc6cfaa0eb912e4c'

// Whether someone was signed in on this device when the app last started (no one's name, just yes or no).
const SIGNED_IN = 'session:signed-in'
const signedInHere = () => {
  try {
    return localStorage.getItem(SIGNED_IN) === '1'
  } catch {
    return false
  }
}
const rememberSignedIn = (yes: boolean) => {
  try {
    if (yes) localStorage.setItem(SIGNED_IN, '1')
    else localStorage.removeItem(SIGNED_IN)
  } catch {
    /* private mode */
  }
}

/** The service worker's copies of the server's answers, Stable's and Lab's (public/sw.js). */
const DATA_CACHES = ['ithomiini-data-v1', 'ithomiini-data-stable-v1', 'ithomiini-data-lab-v1']
/**
 * Where there are two versions at this address, the token says which one this page is of: a tab left open in one never
 * saves into the other after a switch elsewhere (server/index.mjs CHANNEL_CHANGED).
 */
const pageCsrf = (csrf: string, settings: Settings | null) =>
  settings?.labSwitchAllowed || settings?.channel === 'lab' ? `${csrf}~${settings.channel ?? 'stable'}` : csrf

/** The page again in place as the other version, without the answers kept from this one. */
async function startAgain() {
  // The identifier's models (ithomiini-prueba-offline, up to 700 MB) stay.
  navigator.serviceWorker?.controller?.postMessage('clear-data')
  try {
    if (typeof caches !== 'undefined') await Promise.all(DATA_CACHES.map(name => caches.delete(name)))
  } catch {
    /* no cache storage here (private mode) */
  }
  navigator.serviceWorker?.getRegistration().then(r => r?.update()).catch(() => {})
  window.location.reload()
}

export const useSession = defineStore('session', {
  state: () => ({
    ready: false,
    setupRequired: false,
    user: null as User | null,
    modules: [] as Module[],
    settings: null as Settings | null,
    sync: null as SyncStatus | null,
  }),
  getters: {
    canEdit: s => !!s.user && ['editor', 'reviewer', 'admin'].includes(s.user.role),
    isAdmin: s => s.user?.role === 'admin',
    /** Franz Chandi's account (by its id, which a rename keeps): sees the offline identifier test page in the menu. */
    isOfflineIdTester: s => s.user?.id === OFFLINE_ID_TESTER,
    /** Reviewers and admins: may also make pre-made rows in the workbook. */
    isReviewer: s => !!s.user && ['reviewer', 'admin'].includes(s.user.role),
    /** Stable, or the staged Lab copy at the same address (server/lab-channel.mjs). */
    channel: (s): 'stable' | 'lab' => s.settings?.channel ?? 'stable',
    isLab: s => s.settings?.channel === 'lab',
    /** The server's word only (its allowlist): no name or id is known here. */
    canSwitchLab: s => Boolean(s.settings?.labSwitchAllowed),
    module: s => (id: string) => s.modules.find(m => m.id === id),
  },
  actions: {
    async init() {
      // On a device that was signed in, the bootstrap is asked together with the session (one round
      // trip less on a phone's network); it is only used when the session says who is signed in.
      const early = signedInHere() ? api<Bootstrap>('bootstrap').catch(() => null) : null
      const session = await api<{ user: User | null; csrf: string | null; setupRequired: boolean }>('auth/session')
      this.setupRequired = session.setupRequired
      setCsrf(session.csrf)
      if (session.user) await this.load(await early)
      else {
        rememberSignedIn(false)
        // Signed out or expired: cached sheets must not stay readable on this device.
        navigator.serviceWorker?.controller?.postMessage('clear')
      }
      this.ready = true
    },
    async load(early: Bootstrap | null = null) {
      const data = early ?? (await api<Bootstrap>('bootstrap'))
      rememberSignedIn(true)
      setCsrf(pageCsrf(data.csrf, data.settings), data.settings?.channel)
      this.user = data.user
      this.modules = data.modules
      this.settings = data.settings
      setStagedSaving(data.settings?.stagedSaving !== false)
      this.sync = data.sync
    },
    async login(username: string, password: string) {
      const data = await api<{ csrf: string }>('auth/login', { method: 'POST', body: { username, password } })
      setCsrf(data.csrf)
      await this.load()
    },
    async setup(token: string, username: string, displayName: string, password: string) {
      const data = await api<{ csrf: string }>('auth/setup', { method: 'POST', body: { token, username, displayName, password } })
      setCsrf(data.csrf)
      this.setupRequired = false
      await this.load()
    },
    /** What Lab is, with the time of its data, in the interface language (the switch's and the badge's tooltip). */
    labMeaning(): string {
      const at = momentText(this.settings?.labSnapshotAt)
      return at
        ? t('Lab: versión de prueba con una copia de los datos del {at}. Lo que cambies aquí no llega a Google Sheets ni a Stable.', { at })
        : t('Lab: versión de prueba con una copia de los datos. Lo que cambies aquí no llega a Google Sheets ni a Stable.')
    },
    /** To Lab or back: the page starts again in place, so the installed app stays in its own window. */
    async switchChannel(target: 'stable' | 'lab') {
      await api('lab/channel', { method: 'POST', body: { channel: target } })
      await startAgain()
    },
    async logout() {
      const wasLab = this.isLab
      await api('auth/logout', { method: 'POST', body: {} })
      setCsrf(null)
      this.user = null
      rememberSignedIn(false)
      navigator.serviceWorker?.controller?.postMessage('clear')
      if (!wasLab) return
      // Signing out leaves Lab too (its cookie is gone): the sign-in page is Stable's.
      this.settings = null
      await startAgain()
    },
  },
})
