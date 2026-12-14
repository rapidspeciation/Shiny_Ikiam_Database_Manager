import { shallowRef } from 'vue'
import { api } from './api'
import { t } from './i18n'

type Identity = [name: string, sex: string]
const index = shallowRef(new Map<string, Identity | null>())
let generation = 0

/** One lookup for the entire app, including views that don't load the two full sheets. */
export async function loadSpecimens(signedIn: boolean) {
  const epoch = ++generation
  if (!signedIn) {
    index.value = new Map()
    return
  }
  try {
    const rows = await api<[string, string, string, string][]>('specimens')
    if (epoch !== generation) return
    const next = new Map<string, Identity | null>()
    for (const [id, label, species, sex] of rows) {
      const key = label.toUpperCase()
      next.set(id, [species, sex])
      if (key) next.set(key, next.has(key) ? null : [species, sex])
    }
    index.value = next
  } catch { /* A first offline visit still has the row's own fields. */ }
}

export function specimen(id?: string | null, label?: string | null, nameOnly = false) {
  const hit = (id && index.value.get(id)) || index.value.get(label?.toUpperCase() ?? '')
  if (!hit) return ''
  const [name, sex] = hit
  if (!sex || nameOnly) return name
  return name + ' · ' + (sex === 'male' ? t('macho') : sex === 'female' ? t('hembra') : sex)
}
