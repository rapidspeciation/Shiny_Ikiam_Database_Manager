import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { api, ApiError } from '../../lib/api'
import { locale, t } from '../../lib/i18n'
import SangerView from '../SangerView.vue'

vi.mock('../../lib/api', async importOriginal => ({
  ...await importOriginal<typeof import('../../lib/api')>(), api: vi.fn(),
}))

const candidates = ['CAM100001','CAM100002','CAM100003','CAM100004'].map((cam, i) => ({
  cam, id: cam + ':sex', field: 'sex', species: 'Test ' + i, screen: 'Gallery', recorded: 'female',
  predicted: 'male', views: { d: [.2,.1,.7,.5], v: [.21,.11,.6,.6] },
}))
const id = (i: number) => candidates[i].id
const get = <T extends HTMLElement = HTMLButtonElement>(selector: string) => document.querySelector<T>(selector)!
const card = () => get('article h2').textContent
const key = async (key: string, options: KeyboardEventInit = {}) => {
  document.activeElement!.dispatchEvent(new KeyboardEvent('keydown', { key, bubbles: true, cancelable: true, ...options }))
  await nextTick()
}
function type(text: string) {
  const note = get<HTMLTextAreaElement>('textarea')
  note.value = text
  note.dispatchEvent(new Event('input', { bubbles: true }))
}
const calls = () => vi.mocked(api).mock.calls.slice(1).map(([path, opts]) => {
  expect(path).toBe('research/sanger')
  expect(opts?.method).toBe('POST')
  return opts?.body
})
let unmount = () => {}
async function mount(answers = {}, rows: unknown[] = candidates) {
  vi.mocked(api).mockResolvedValueOnce({ candidates: rows, answers }).mockImplementation(async (_, options) => {
    const body = options?.body as { revision: number }
    return { ...body, revision: body.revision + 1 }
  })
  const app = createApp(SangerView)
  app.config.globalProperties.$t = t
  app.mount(document.body.appendChild(document.createElement('div')))
  unmount = () => app.unmount()
  await nextTick()
  await nextTick()
  expect(get('article')).toBeTruthy()
}
afterEach(() => {
  unmount()
  document.body.replaceChildren()
  vi.restoreAllMocks()
  vi.resetAllMocks()
  locale.value = 'es'
})

it('saves a click with the note, advances, undoes with the confirmed revision and can stay put', async () => {
  await mount()
  type(' wing ')
  get('[data-answer=agree]').click()
  await nextTick()
  expect(card()).toBe(candidates[1].cam)
  expect(get<HTMLTextAreaElement>('textarea').value).toBe('')
  expect(calls()).toEqual([{ id: id(0), verdict: 'agree', comment: 'wing', revision: 0 }])
  get('[data-undo]').click()
  await nextTick()
  expect(card()).toBe(candidates[0].cam)
  expect(calls()[1]).toEqual({ id: id(0), verdict: null, comment: '', revision: 1 })
  get<HTMLInputElement>('[type=checkbox]').click()
  get('[data-answer=disagree]').click()
  await nextTick()
  expect(card()).toBe(candidates[0].cam)
  expect(calls()[2]).toMatchObject({ verdict: 'disagree', revision: 2 })
})

it('routes number and letter shortcuts and keeps the last card when complete', async () => {
  await mount()
  for (const k of ['1','2','a','d']) await key(k)
  expect(calls()).toEqual(['agree','disagree','agree','disagree'].map((verdict,i) =>
    ({ id: id(i), verdict, comment: '', revision: 0 })))
  expect(card()).toBe(candidates[3].cam)
  expect(get('header').textContent).toContain('4 / 4')
})

it('skips answered cards, wraps to pending, and navigates within the status filter without skipping', async () => {
  await mount({ [id(1)]: { verdict: 'disagree', comment: '', revision: 2 } })
  await key('ArrowRight')
  expect(card()).toBe(candidates[1].cam)
  await key('ArrowLeft')
  await key('u')
  expect(card()).toBe(candidates[2].cam)
  await key('j')
  await key('n')
  expect(card()).toBe(candidates[0].cam)
  const filter = get<HTMLSelectElement>('select[aria-label="Estado"]')
  filter.value = 'pending'
  filter.dispatchEvent(new Event('change'))
  await key('1')
  expect(card()).toBe(candidates[2].cam)
  await key('1')
  expect(card()).toBe(candidates[3].cam)
  await key('k')
  await key('2')
  expect(get('article')).toBeNull()
  get('[data-undo]').click()
  await nextTick()
  expect(card()).toBe(candidates[3].cam)
})

it('ignores modifiers, held keys and form controls, saves a comment with Ctrl+Enter and preserves an edited verdict', async () => {
  await mount()
  for (const options of [{ repeat: true }, { shiftKey: true }, { metaKey: true }, { ctrlKey: true }, { altKey: true }])
    await key('1', options)
  for (const selector of ['input', 'select']) {
    get(selector).focus()
    await key('a')
    await key('1')
    get(selector).blur()
  }
  await key('c')
  expect(document.activeElement).toBe(get('textarea'))
  for (const k of ['a','1','d','2','z','ArrowRight','u']) await key(k)
  expect(calls()).toEqual([])
  expect(card()).toBe(candidates[0].cam)
  type('one')
  await key('Enter', { ctrlKey: true })
  expect(calls()[0]).toMatchObject({ verdict: null, comment: 'one' })
  await key('3')
  expect(document.activeElement).toBe(get('textarea'))
  type('two')
  await key('Escape')
  expect(document.activeElement).not.toBe(get('textarea'))
  await key('a')
  await key('k')
  expect(get('[data-answer=comment]').textContent).toContain('Guardar comentario')
  await key('c')
  type('edited')
  await key('Enter', { metaKey: true })
  expect(calls()[2]).toEqual({ id: id(1), comment: 'edited', verdict: 'agree', revision: 1 })
  type('three')
  get('[data-answer=comment]').click()
  expect(calls()[3]).toMatchObject({ id: id(2), verdict: null, comment: 'three' })
})

it('queues three decisions and an undo while the first request is still in flight', async () => {
  await mount()
  let release!: () => void
  vi.mocked(api).mockImplementationOnce(() => new Promise(resolve => {
    release = () => resolve({ verdict: 'agree', comment: '', revision: 1 })
  }))
  for (const verdict of ['agree','disagree','agree']) get('[data-answer=' + verdict + ']').click()
  await nextTick()
  expect(card()).toBe(candidates[3].cam)
  get('[data-undo]').click()
  expect(calls()).toHaveLength(1)
  release()
  await vi.waitFor(() => expect(calls()).toHaveLength(4))
  expect(calls()).toEqual([
    { id: id(0), verdict: 'agree', comment: '', revision: 0 },
    { id: id(1), verdict: 'disagree', comment: '', revision: 0 },
    { id: id(2), verdict: 'agree', comment: '', revision: 0 },
    { id: id(2), verdict: null, comment: '', revision: 1 },
  ])
  expect(card()).toBe(candidates[2].cam)
  expect(get('header').textContent).toContain('2 / 4')
})

it('keeps a failed answer for retry, lets the next card save and never overwrites a conflict', async () => {
  await mount()
  vi.mocked(api).mockRejectedValueOnce(new Error('offline'))
  await key('1')
  await key('2')
  expect(get('[role=alert]').textContent).toContain('offline')
  expect(calls()[1]).toMatchObject({ id: id(1) })
  vi.mocked(api).mockRejectedValueOnce(new ApiError(409, { code: 'ANSWER_CHANGED', message: 'changed' }))
  get('[role=alert] button').click()
  await nextTick()
  await nextTick()
  expect(calls()[2]).toEqual(calls()[0])
  expect(get('[role=alert]').textContent).toContain('otro dispositivo')
  expect(get('[role=alert] button')).toBeNull()
})

it('cycles the wing and label panels, isolates the lightbox and closes from all three shortcuts', async () => {
  await mount()
  for (const close of ['z',' ','Escape']) {
    await key(close === ' ' ? ' ' : 'z')
    const dialog = get<HTMLDialogElement>('dialog')
    expect(dialog.open).toBe(true)
    dialog.focus()
    await key('ArrowRight')
    expect(get('dialog [aria-pressed=true]').textContent).toBe('Ventral')
    await key('ArrowRight')
    expect(get('dialog [aria-pressed=true]').textContent).toBe('Etiqueta')
    await key('ArrowLeft')
    await key('1')
    expect(calls()).toHaveLength(0)
    await key(close)
    expect(dialog.open).toBe(false)
  }
  expect(card()).toBe(candidates[0].cam)
})

it('switches the shortcuts, progress, automatic advance and feedback between ES and EN', async () => {
  await mount()
  expect(get('.shortcuts').textContent).toContain('Sin revisar')
  locale.value = 'en'
  await nextTick()
  expect(get('.shortcuts').textContent).toContain('Pending')
  expect(get('header').textContent).toContain('Answered 0 / 4')
  expect(get('article').textContent).toContain('Auto-advance')
  await key('1')
  await nextTick()
  expect(get('[role=status]').textContent).toContain('Answer saved')
  expect(get('[data-undo]').textContent).toContain('Undo')
})

it('mounts the preloaded pair directly and skips already answered photos', async () => {
  const images: HTMLImageElement[] = []
  const NativeImage = window.Image
  vi.stubGlobal('Image', class extends NativeImage {
    constructor() { super(); images.push(this) }
  })
  try {
    await mount({ [id(1)]: { verdict: 'agree', comment: '', revision: 1 } })
    expect(images).toHaveLength(4)
    const pair = images.slice(2)
    expect(pair.map(img => img.getAttribute('src'))).toEqual(['d', 'v'].map(side =>
      'api/research/photos/' + candidates[2].cam + side + '.jpg'))
    await key('a')
    const mounted = document.querySelectorAll('[data-sanger-photos] img')
    expect(mounted[0]).toBe(pair[0])
    expect(mounted[1]).toBe(pair[1])
    expect(images).toHaveLength(6)
  } finally { vi.unstubAllGlobals() }
})

it('protects an unfinished note across Escape and navigation and lets the reviewer save it from the card', async () => {
  await mount()
  get('[data-answer=comment]').click()
  expect(document.activeElement).toBe(get('textarea'))
  type('unsaved')
  await key('Escape')
  await key('ArrowRight')
  await key('n')
  expect(card()).toBe(candidates[0].cam)
  expect(calls()).toEqual([])
  await key('Enter', { ctrlKey: true })
  expect(calls()[0]).toMatchObject({ id: id(0), verdict: null, comment: 'unsaved' })
  expect(card()).toBe(candidates[1].cam)
})

it('stays on the reviewed card with automatic advance off even in Pending, then releases it on navigation', async () => {
  await mount()
  const filter = get<HTMLSelectElement>('select[aria-label="Estado"]')
  filter.value = 'pending'
  filter.dispatchEvent(new Event('change'))
  get<HTMLInputElement>('[type=checkbox]').click()
  await key('a')
  expect(card()).toBe(candidates[0].cam)
  expect(get('[data-answer=agree]').getAttribute('aria-pressed')).toBe('true')
  get('[data-answer=comment]').click()
  expect(document.activeElement).toBe(get('textarea'))
  await key('Escape')
  await key('j')
  expect(card()).toBe(candidates[1].cam)
  expect(document.querySelectorAll('aside button')).toHaveLength(3)
})

it('replaces the sex comparison, flags the outlier and keeps the epithet decision distinct', async () => {
  const sex = { db: 'female', ocr: 'male', ocrText: '♂', model: 'female', modelProb: .986 }
  await mount({}, [
    { ...candidates[0], sex },
    { ...candidates[1], field: 'form/epithet', recorded: 'alba', predicted: 'flava', sex: { ...sex, ocr: 'female', model: 'male' } },
    candidates[2],
  ])
  expect(document.querySelectorAll('article dl')).toHaveLength(1)
  expect(get('[data-source=db]').textContent).toContain('hembra')
  expect(get('[data-source=ocr]').textContent).toContain('«♂»')
  expect(get('[data-source=ocr] [data-differs]').textContent).toContain('Difiere')
  expect(get('[data-source=model]').textContent).toContain('99%')
  await key('ArrowRight')
  expect(get('article dl').textContent).toContain('flava')
  expect(get('[data-source=model] [data-differs]')).toBeTruthy()
  expect(document.querySelectorAll('[data-differs]')).toHaveLength(1)
  await key('ArrowRight')
  expect(get('[data-sex]')).toBeNull()
  expect(get('article dl').textContent).toContain('Registrado')
})

it('distinguishes absent and uncertain OCR from known conflicting readings in both languages', async () => {
  await mount({}, [
    { ...candidates[0], sex: { db: 'male', ocr: 'none', ocrText: ' Sin Marca ', model: 'male', modelProb: 0 } },
    { ...candidates[1], sex: { db: 'female', ocr: 'unclear', model: 'male' } },
    { ...candidates[2], field: 'form/epithet', sex: { db: null, ocr: null } },
  ])
  expect(get('[data-differs]')).toBeNull()
  expect(get('[data-sex]').textContent).toContain('sin marca')
  expect(get('[data-source=ocr]').textContent).not.toContain('«')
  expect(get('[data-sex]').textContent).toContain('0%')
  await key('ArrowRight')
  expect(get('[data-source=ocr]').textContent).toContain('dudoso')
  expect(document.querySelectorAll('[data-differs]')).toHaveLength(2)
  locale.value = 'en'
  await nextTick()
  for (const label of ['Database', 'Envelope OCR', 'Model (photo)', 'Differs', 'unclear'])
    expect(get('[data-sex]').textContent).toContain(label)
  await key('ArrowRight')
  expect(get('[data-differs]')).toBeNull()
  expect(get('[data-sex]').textContent?.match(/—/g)).toHaveLength(3)
})

it('uses CSV sex values for partial enrichment, tints the prediction and caps near-certain confidence', async () => {
  await mount({}, [
    { ...candidates[0], sex: { ocr: 'male', modelProb: .999 } },
    { ...candidates[1], sex: { db: null, model: null, ocr: 'female', modelProb: .994 } },
    { ...candidates[2], sex: { ocr: 'none', ocrText: 'solo CAM', modelProb: .995 } },
  ])
  expect(get('[data-source=db]').textContent).toContain('hembra')
  expect(get('[data-source=db] [data-differs]')).toBeTruthy()
  const model = () => get('[data-source=model]')
  expect(model().textContent).toContain('macho')
  expect(model().textContent).toContain('>99%')
  expect(model().classList.contains('bg-brand-soft')).toBe(true)
  await key('ArrowRight')
  expect(model().querySelector('span')?.textContent).toBe('99%')
  expect(model().classList.contains('bg-brand-soft')).toBe(false)
  expect(model().querySelector('[data-differs]')).toBeTruthy()
  await key('ArrowRight')
  expect(model().textContent).toContain('>99%')
  expect(get('[data-source=ocr]').textContent).toContain('«solo CAM»')
})

it('shows the envelope crop panel with zero extra photo fetches, translates labels and resets flip on card change', async () => {
  const images: HTMLImageElement[] = []
  const NativeImage = window.Image
  vi.stubGlobal('Image', class extends NativeImage {
    constructor() { super(); images.push(this) }
  })
  const rows = candidates.slice(0, 3).map(c => ({
    ...c,
    envelope: { side: 'd', box: [0.05, 0.15, 0.35, 0.72], turned: 0 },
  }))
  try {
    await mount({}, rows)
    expect(images).toHaveLength(4)
    expect(get('[data-sanger-envelope]')).toBeTruthy()
    expect(get('[data-sanger-envelope]').textContent).toContain('Sobre')
    expect(get('[data-envelope-flip]').textContent).toContain('Girar')
    get('[data-envelope-flip]').click()
    await nextTick()
    expect(get('[data-envelope-flip]').getAttribute('aria-pressed')).toBe('true')
    locale.value = 'en'
    await nextTick()
    expect(get('[data-sanger-envelope]').textContent).toContain('Envelope')
    expect(get('[data-envelope-flip]').textContent).toContain('Rotate')
    await key('ArrowRight')
    expect(images).toHaveLength(6)
    expect(get('[data-envelope-flip]').getAttribute('aria-pressed')).toBe('false')
  } finally { vi.unstubAllGlobals() }
})

it('lets Space activate focused Girar and Sobre buttons natively while Z and unfocused Space still open Dorsal', async () => {
  const rows = candidates.slice(0, 2).map(c => ({
    ...c,
    envelope: { side: 'd', box: [0.05, 0.15, 0.35, 0.72], turned: 0 },
  }))
  await mount({}, rows)
  for (const selector of ['[data-envelope-flip]', '[data-envelope-open]']) {
    const btn = get(selector)
    btn.focus()
    const ev = new KeyboardEvent('keydown', { key: ' ', bubbles: true, cancelable: true })
    btn.dispatchEvent(ev)
    await nextTick()
    expect(ev.defaultPrevented).toBe(false)
    expect(get('dialog[open]')).toBeNull()
  }
  // Z still opens Dorsal even when a button is focused
  get('[data-envelope-flip]').focus()
  await key('z')
  expect(get('dialog[open]')).toBeTruthy()
  expect(get('dialog [aria-pressed=true]').textContent).toBe('Dorsal')
  await key('Escape')
  // Focused verdict button + Space must still open Dorsal without recording an accidental answer
  get('[data-answer=agree]').focus()
  await key(' ')
  expect(get('dialog[open]')).toBeTruthy()
  expect(get('dialog [aria-pressed=true]').textContent).toBe('Dorsal')
  expect(calls()).toHaveLength(0)
  await key('Escape')
  // Unfocused Space still opens Dorsal
  ;(document.activeElement as HTMLElement)?.blur()
  await key(' ')
  expect(get('dialog[open]')).toBeTruthy()
  expect(get('dialog [aria-pressed=true]').textContent).toBe('Dorsal')
  await key('Escape')
})
