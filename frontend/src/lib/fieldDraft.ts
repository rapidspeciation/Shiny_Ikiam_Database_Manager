import { getActivePinia } from 'pinia'
import { useSession } from '../stores/session'

/** `key` for what is kept on this device, apart in Lab: what is typed there never shows in Stable, nor back. */
export const channelKey = (key: string) => (getActivePinia() && useSession().isLab ? `lab:${key}` : key)

/** Keep a shared phone's field drafts separate by person and workbook. */
export function fieldScope() {
  if (!getActivePinia()) return ''
  const { user, settings } = useSession()
  return user ? `:${user.id}:${settings?.sheetUrl ?? 'local'}` : ''
}
