import { afterEach, expect, it, vi } from 'vitest'
import { createApp, ref } from 'vue'
import { KEPT, KEPT_LIVE, createCopier, useScanPhotos } from '../scanPhotos'
import type { NewPhoto } from '../scanPhotos'

function mounted(keys: string[], pinnedId = ref<number | null>(null)) {
  const sections = ref<readonly string[]>(keys)
  let store!: ReturnType<typeof useScanPhotos>
  const app = createApp({ setup: () => ((store = useScanPhotos(sections, pinnedId)), () => null) })
  app.mount(document.createElement('div'))
  return { sections, store, unmount: () => app.unmount() }
}
const photo = (over: Partial<NewPhoto> = {}): NewPhoto => ({ source: 'camera', frameWidth: 1280, frameHeight: 720, boxes: [], weight: 1, ...over })
const picture = () => Promise.resolve(new Blob(['x']))
afterEach(() => void vi.restoreAllMocks())

it('keeps the live frames that gave most, and gives them up before the photos the person chose', async () => {
  const revoked = vi.spyOn(URL, 'revokeObjectURL')
  const { store } = mounted(['a'])
  for (const weight of [90, 1, 3, 2, 5, 4]) await store.add('a', photo({ weight }), picture())
  expect(store.of('a')).toHaveLength(KEPT_LIVE)
  expect(store.hasRoom('a', 1)).toBe(false)
  expect(store.hasRoom('a', 101)).toBe(true)
  await store.add('a', photo({ weight: 101 }), picture())
  expect(store.of('a').map(p => p.weight)).toEqual([90, 3, 2, 5, 4, 101])
  expect(revoked).toHaveBeenCalledTimes(1)
  for (let k = 0; k < KEPT; k++) await store.add('a', photo({ source: 'upload', weight: 1000 }), picture())
  expect(store.of('a').map(p => p.source)).toEqual(Array(KEPT).fill('upload'))
  expect(revoked).toHaveBeenCalledTimes(1 + KEPT_LIVE)
})

it('counts only the tubes read in the photo itself, not those known from the photos before', async () => {
  const { store } = mounted(['a'])
  const at = { x: 0, y: 0, w: 10, h: 10 }
  const boxes: NewPhoto['boxes'] = [{ ...at, status: 'solved', id: 'FS50849001' }, { ...at, status: 'solved', id: 'FS50849002', cached: true }, { ...at, status: 'unread' }, { ...at, status: 'rack', id: 'FK00274230' }]
  await store.add('a', photo({ boxes }), picture())
  expect(store.of('a')[0]).toMatchObject({ solvedCount: 1, rackCode: 'FK00274230' })
})

it('the photo open in the viewer never goes to make room, nor its picture', async () => {
  const revoked = vi.spyOn(URL, 'revokeObjectURL')
  const pinnedId = ref<number | null>(null)
  const { store } = mounted(['a', 'b'], pinnedId)
  for (let k = 0; k < KEPT; k++) await store.add('a', photo({ source: 'upload' }), picture())
  const [open, next] = store.of('a')
  pinnedId.value = open!.id
  for (let k = 0; k < KEPT; k++) await store.add('a', photo({ source: 'upload' }), picture())
  expect(store.of('a')).toHaveLength(KEPT)
  expect(store.of('a')[0]).toBe(open)
  expect(revoked).toHaveBeenCalledWith(next!.url)
  expect(revoked).not.toHaveBeenCalledWith(open!.url)
  // Closed, it goes as any other.
  pinnedId.value = null
  await store.add('a', photo({ source: 'upload' }), picture())
  expect(revoked).toHaveBeenCalledWith(open!.url)

  // Also one of the camera's: the live frame that gave least of the others goes.
  for (const weight of [1, 2, 3, 4, 5, 6]) await store.add('b', photo({ weight }), picture())
  pinnedId.value = store.of('b')[0]!.id
  expect(store.hasRoom('b', 2)).toBe(false)
  await store.add('b', photo({ weight: 7 }), picture())
  expect(store.of('b').map(p => p.weight)).toEqual([1, 3, 4, 5, 6, 7])
})

it('photos stay in the order they were read, and go with their section or the page', async () => {
  const revoked = vi.spyOn(URL, 'revokeObjectURL')
  const { store, sections, unmount } = mounted(['a', 'b'])
  let late = (_: Blob) => {}
  const slow = store.add('a', photo({ frameWidth: 1 }), new Promise(r => (late = r)))
  await store.add('a', photo({ frameWidth: 2 }), picture())
  late(new Blob(['x']))
  await slow
  expect(store.of('a').map(p => p.frameWidth)).toEqual([1, 2])
  await store.add('b', photo(), picture())

  const lost = store.add('a', photo(), new Promise(r => (late = r)))
  sections.value = ['b']
  expect(revoked).toHaveBeenCalledTimes(2)
  late(new Blob(['x']))
  await lost
  expect(store.of('a')).toEqual([])
  unmount()
  expect(revoked).toHaveBeenCalledTimes(3)
})

it('a copy is at most 1600 px wide, and is not given once another picture took its place', async () => {
  vi.spyOn(HTMLCanvasElement.prototype, 'getContext').mockReturnValue({ drawImage() {} } as never)
  const sizes: number[][] = []
  vi.spyOn(HTMLCanvasElement.prototype, 'toBlob').mockImplementation(function (this: HTMLCanvasElement, done) {
    sizes.push([this.width, this.height])
    done(new Blob(['x']))
  })
  const copier = createCopier()
  const first = copier.take({ width: 4000, height: 3000 } as ImageBitmap)
  expect(await copier.jpeg(first)).toBeTruthy()
  copier.take({ width: 640, height: 480 } as ImageBitmap)
  expect(await copier.jpeg(first)).toBeNull()
  expect(sizes).toEqual([[1600, 1200]])
})
