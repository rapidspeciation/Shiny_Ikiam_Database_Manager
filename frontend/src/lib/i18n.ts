/**
 * The interface language: English by default, Spanish on request (the EN/ES
 * button in the header, remembered on the device). The Spanish text written
 * in the code is the key; its English is in src/locales/en/*.ts (one file per
 * area). A text missing there shows in Spanish (a test lists them).
 *
 *   t('Guardar')                       → "Save"
 *   t('{n} filas nuevas', { n: 3 })     → "3 new rows"
 *   tn(n, '{n} fila', '{n} filas')     → singular or plural
 *
 * Templates use $t / $tn; scripts import t / tn. Values computed in scripts
 * must read t inside a computed or a function, so they follow the language.
 * Sheet names, column names and codes (Insectary_ID, DY_(dry)…) are never
 * translated.
 *
 * The English texts are read only when the interface is in English: before this
 * module is ready when the page opens in English (nothing shows before them), or
 * when someone switches to it (the page changes once they are here).
 *
 * Texts the server builds (Historial summaries, Revisión problems, errors with
 * values) come with a descriptor { key, vars } (server/messages.mjs): tm(m) or
 * tx(text, m) show it; the English of its templates is in locales/en/server-built.ts.
 */
import { computed, ref, shallowRef, watch } from 'vue'
import { setTranslator } from './translate.ts'
import { dayText, unbroken } from './dates.ts'

export type Locale = 'en' | 'es'
const KEY = 'ui:locale'
const stored = typeof localStorage !== 'undefined' ? localStorage.getItem(KEY) : null
const shown = ref<Locale>(stored === 'es' ? 'es' : 'en')
/** The English texts, once read. */
const english = shallowRef<Record<string, string>>()
let reading: Promise<void> | null = null
function readEnglish() {
  reading ??= import('../locales/en').then(
    texts => void (english.value = texts.en),
    error => {
      reading = null
      throw error
    },
  )
  return reading
}
/** The language last asked for: Spanish chosen while the English texts are on their way wins. */
let wanted = shown.value
export const locale = computed<Locale>({
  get: () => shown.value,
  set: value => {
    wanted = value
    if (value !== 'en' || english.value) shown.value = value
    // Without a connection the page stays in Spanish (main.ts says why).
    else void readEnglish().then(() => void (shown.value = wanted), () => {})
  },
})
if (typeof document !== 'undefined') document.documentElement.lang = locale.value
watch(locale, value => {
  if (typeof localStorage !== 'undefined') localStorage.setItem(KEY, value)
  if (typeof document !== 'undefined') document.documentElement.lang = value
})

type Vars = Record<string, string | number | null | undefined>
const fill = (text: string, vars?: Vars) =>
  vars ? text.replace(/\{(\w+)\}/g, (all, k: string) => (k in vars ? String(vars[k] ?? '') : all)) : text

/** The text in the chosen language (Spanish is the key). */
export function t(es: string, vars?: Vars): string {
  if (locale.value !== 'en') return fill(es, vars)
  const text = english.value?.[es]
  if (text !== undefined) return fill(text, vars)
  // A server message with values in it (e.g. an error), learned from the descriptor that came with it.
  const known = vars ? undefined : learned.get(es)
  return known ? tm(known) : fill(es, vars)
}

/**
 * A text the server built (server/messages.mjs): its Spanish template with
 * {placeholders} and the values. A value can be another descriptor (a Spanish
 * word, translated too), a day ({ date }, written as the app writes days) or a
 * list (joined with ", "); sheet values are plain.
 */
export interface Msg {
  key: string
  vars?: Record<string, MsgVar>
}
/**
 * A day the server names in a text ({ key: '7-Nov-26', date: '2026-11-07' }): written in the interface language
 * (lib/dates.ts dayText). Its `key` is the Spanish text, which a page loaded before this existed still shows.
 */
export interface MsgDate {
  key?: string
  date: string
}
export type MsgVar = string | number | boolean | null | Msg | MsgDate | MsgVar[]
const varText = (v: MsgVar): string =>
  Array.isArray(v)
    ? v.map(varText).join(', ')
    : v !== null && typeof v === 'object'
      ? 'date' in v
        ? unbroken(dayText(v.date))
        : tm(v)
      : String(v ?? '')
/** A server descriptor in the chosen language (its Spanish template when there is no English). */
export function tm(m: Msg): string {
  const vars = m.vars ? Object.fromEntries(Object.entries(m.vars).map(([k, v]) => [k, varText(v)])) : undefined
  return fill(locale.value === 'en' ? (english.value?.[m.key] ?? m.key) : m.key, vars)
}
/** A server text in the chosen language: from its descriptor when it came with one, else through t(). */
export const tx = (text: string, m?: Msg | null) => (m ? tm(m) : t(text))

/** Spanish server texts → their descriptor, so t(message) translates messages with values too. */
const learned = new Map<string, Msg>()
export function learnMsg(text: unknown, m: Msg | null | undefined) {
  if (typeof text === 'string' && m?.key && m.key !== text) learned.set(text, m)
}
/** Singular or plural by n; {n} is filled with n. */
export function tn(n: number, one: string, many: string, vars?: Vars): string {
  return t(n === 1 ? one : many, { n, ...vars })
}
/** The locale for Intl (dates, numbers): en-GB keeps day-first dates. */
export const intlLocale = () => (locale.value === 'en' ? 'en-GB' : 'es-EC')

// Files shared with the server (dates.ts) translate through lib/translate.ts.
setTranslator({ t, intlLocale })

// Last, so everything above is ready whatever waits for it. If they cannot be read, the Spanish shows.
if (shown.value === 'en') await readEnglish().catch(() => {})
