import { createPinia, setActivePinia } from 'pinia'
import { nextTick } from 'vue'
import { expect, it, vi } from 'vitest'
import { api } from '../../lib/api'
import { useSession } from '../../stores/session'
import type { CensusDetail } from '../../lib/census'
import { useCensus } from '../useCensus'

vi.mock('../../lib/api', async importOriginal => ({
  ...await importOriginal<typeof import('../../lib/api')>(),
  api: vi.fn(),
}))

it('keeps a failed mark out of the totals, blocks completion, and retries the same request only once', async () => {
  setActivePinia(createPinia())
  const session = useSession()
  session.user = { id: 'editor', role: 'editor', displayName: 'Editor', username: 'ed' } as never
  const census = useCensus()
  census.currentId.value = 'day'
  census.detail.value = { census: { id: 'day', status: 'open' } as CensusDetail['census'], marks: [], roster: [], stamp: 0 }
  const body = { recordId: 'row', insectaryId: 'F8H' }
  const send = vi.mocked(api)
  send.mockRejectedValueOnce(new Error('offline'))
  const first = census.mark(body)
  await census.mark(body)
  await first
  await nextTick()
  expect(send).toHaveBeenCalledTimes(1)
  expect(census.detail.value?.marks).toHaveLength(0)
  expect(census.waiting.value).toHaveLength(1)
  expect(localStorage.getItem('ithomiini:census:marks:editor:local')).toContain('F8H')
  await census.finish([])
  expect(send).toHaveBeenCalledTimes(1)
  const draft = census.waiting.value[0]
  send.mockResolvedValueOnce({ mark: { ...body, id: 'confirmed' } })
  await census.mark(draft.body, draft.rid)
  expect(send.mock.calls[1][1]).toEqual(send.mock.calls[0][1])
  expect(census.waiting.value).toHaveLength(0)
  expect(census.detail.value?.marks.map(m => m.id)).toEqual(['confirmed'])
})
