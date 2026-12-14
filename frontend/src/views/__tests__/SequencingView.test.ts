import { afterEach, expect, it, vi } from 'vitest'
import { createApp, nextTick } from 'vue'
import { api } from '../../lib/api'
import { locale, t, tn } from '../../lib/i18n'
import SequencingView from '../SequencingView.vue'

vi.mock('../../lib/api', () => ({ api: vi.fn() }))

const base = {
  names: ['Mechanitis lysimnia'], reports: ['Mechanitis_lysimnia'], collection: 'missing', submitted: true,
  runs: [], tissues: [], ithomiini: true, links: [],
}
const snapshot = {
  mirror: '2026-12-11T21:29:01Z', fetched: '2026-12-13', unavailable: [], species: 238,
  rows: [
    { ...base, id: 'ilOne1', tissues: [['THORAX', 'T12345']] },
    { ...base, id: 'ilTwo2', runs: [['PacBio', 2020, '2026-12-07']], links: ['insectary'] },
    { ...base, id: 'mm-3', collection: 'unknown', submitted: false, ithomiini: undefined, links: undefined },
  ],
}
let unmount = () => {}
afterEach(() => {
  unmount()
  locale.value = 'es'
  vi.resetAllMocks()
})

async function mount() {
  const host = document.createElement('div')
  const app = createApp(SequencingView)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  locale.value = 'en'
  app.mount(host)
  unmount = () => app.unmount()
  await vi.waitFor(() => expect(host.querySelector('[role="status"], [role="alert"]')).toBeTruthy())
  await nextTick()
  return host
}

it('keeps submission, tissue, positive yield and unresolved collection matches independent', async () => {
  vi.mocked(api).mockResolvedValue(snapshot)
  const host = await mount()
  expect(api).toHaveBeenCalledWith('research/sequencing')
  const group = (id: string) => host.querySelector<HTMLButtonElement>(`[data-group="${id}"]`)!
  expect(group('all').textContent).toContain('3')
  expect(group('missing').textContent).toContain('2')
  expect(group('unmatched').textContent).toContain('1')
  expect(group('mechanitis').textContent).toContain('1')
  group('unmatched').click()
  await nextTick()
  expect(host.textContent).toContain('ilOne1')
  expect(host.textContent).not.toContain('ilTwo2')
  expect(host.textContent).toContain('Manifest only')
  expect(host.textContent).toContain('1 ToLID record')
  group('mechanitis').click()
  await nextTick()
  expect(host.textContent).toContain('ilTwo2')
  expect(host.textContent).toContain('Sequenced · PacBio')
  expect(host.textContent).toContain('Insectary sample or tube')
  expect(host.textContent).not.toContain('ilOne1')
  group('all').click()
  await nextTick()
  const search = host.querySelector('input')!
  search.value = 't12345'
  search.dispatchEvent(new Event('input'))
  await nextTick()
  expect(host.textContent).toContain('ilOne1')
  expect(host.textContent).not.toContain('ilTwo2')
  const filter = host.querySelector('select')!
  filter.value = 'sequenced'
  filter.dispatchEvent(new Event('change'))
  await nextTick()
  expect(host.textContent).not.toContain('ilOne1')
  expect(host.textContent).not.toContain('ilTwo2')
})

it('offers retry when the snapshot cannot be read', async () => {
  vi.mocked(api).mockRejectedValueOnce(new Error('offline')).mockResolvedValueOnce(snapshot)
  const host = await mount()
  const retry = host.querySelector<HTMLButtonElement>('[role="alert"] button')!
  expect(retry.textContent).toBe('Retry')
  retry.click()
  await vi.waitFor(() => expect(host.textContent).toContain('ilOne1'))
  expect(api).toHaveBeenCalledTimes(2)
})
