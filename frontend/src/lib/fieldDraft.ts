import { getActivePinia } from 'pinia'
import { useSession } from '../stores/session'

/** Keep a shared phone's field drafts separate by person and workbook. */
export function fieldScope() {
  if (!getActivePinia()) return ''
  const { user, settings } = useSession()
  return user ? `:${user.id}:${settings?.sheetUrl ?? 'local'}` : ''
}
