import { onBeforeUnmount, shallowRef, watch } from 'vue'
import type { Ref } from 'vue'
import type { FrameBox } from '../lib/scan/live'

/** Photos kept of a section, and how many of them can be the live camera's own. */
export const KEPT = 8
export const KEPT_LIVE = 6
/** A kept photo is this wide or high at most: a dozen of them take a few MB. */
const SIDE = 1600
const QUALITY = 0.82

export type PhotoSource = 'upload' | 'paste' | 'camera'
/** A picture that was read, with what was found in it. */
export interface ScanPhoto {
  id: number
  url: string
  source: PhotoSource
  /** The picture as it was read: `boxes` are in its pixels, whatever size is kept. */
  frameWidth: number
  frameHeight: number
  boxes: FrameBox[]
  /** Tubes read in it: not those only known from the photos before. */
  solvedCount: number
  /** The rack's code, when it is seen in it. */
  rackCode: string | null
  /** How much it gave: with no room left, the one that gave least goes. */
  weight: number
}
export type NewPhoto = Pick<ScanPhoto, 'source' | 'frameWidth' | 'frameHeight' | 'boxes' | 'weight'>

export interface Shot {
  width: number
  height: number
  n: number
}
/**
 * A small copy of the picture being read, taken before it goes to the worker (which keeps it): the boxes it answers
 * with are of that picture, not of what the camera sees by then. One canvas, used again for the next picture.
 */
export function createCopier() {
  let canvas: HTMLCanvasElement | null = null
  let n = 0
  let drawn = 0
  return {
    take(image: ImageBitmap): Shot {
      const shot = { width: image.width, height: image.height, n: ++n }
      const scale = Math.min(1, SIDE / Math.max(image.width, image.height))
      canvas ??= document.createElement('canvas')
      canvas.width = Math.max(1, Math.round(image.width * scale))
      canvas.height = Math.max(1, Math.round(image.height * scale))
      const context = canvas.getContext('2d')
      if (context) {
        context.drawImage(image, 0, 0, canvas.width, canvas.height)
        drawn = n
      }
      return shot
    },
    /** The copy as a JPEG; null when it could not be made or another picture took its place. */
    jpeg(shot: Shot): Promise<Blob | null> {
      if (!canvas || drawn !== shot.n) return Promise.resolve(null)
      const from = canvas
      return new Promise(done => from.toBlob(done, 'image/jpeg', QUALITY))
    },
  }
}

/**
 * The photos each section was read from, in this page's memory only; they go with their section (`sections`: those
 * there are). The one being looked at (`pinnedId`) is never the one that makes room.
 */
export function useScanPhotos(sections: Ref<readonly string[]>, pinnedId: Readonly<Ref<number | null>>) {
  const all = shallowRef<ReadonlyMap<string, readonly ScanPhoto[]>>(new Map())
  let ids = 0
  let closed = false
  const of = (key: string) => all.value.get(key) ?? []
  const least = (list: readonly ScanPhoto[]) => list.reduce((a, b) => (b.weight < a.weight ? b : a))
  const live = (list: readonly ScanPhoto[]) => list.filter(p => p.source === 'camera')
  const unpinned = (list: readonly ScanPhoto[]) => list.filter(p => p.id !== pinnedId.value)

  function trimmed(list: ScanPhoto[]): ScanPhoto[] {
    if (live(list).length <= KEPT_LIVE && list.length <= KEPT) return list
    const free = unpinned(list)
    const mine = live(free)
    // The camera's own go before the photos the person chose.
    const out = least(mine.length ? mine : free)
    URL.revokeObjectURL(out.url)
    return trimmed(list.filter(p => p !== out))
  }
  /** Whether a live frame that gave this much would stay. */
  function hasRoom(key: string, weight: number): boolean {
    const mine = live(of(key))
    if (mine.length < KEPT_LIVE && of(key).length < KEPT) return true
    const free = unpinned(mine)
    return !!free.length && least(free).weight < weight
  }
  async function add(key: string, photo: NewPhoto, picture: Promise<Blob | null>) {
    // Numbered now: in the order they were read, whichever copy is ready first.
    const id = ++ids
    const blob = await picture.catch(() => null)
    if (!blob || closed || !sections.value.includes(key)) return
    const solvedCount = photo.boxes.filter(b => b.status === 'solved' && !b.cached).length
    const rackCode = photo.boxes.find(b => b.status === 'rack')?.id ?? null
    const list = [...of(key), { ...photo, id, url: URL.createObjectURL(blob), solvedCount, rackCode }].sort((a, b) => a.id - b.id)
    all.value = new Map(all.value).set(key, trimmed(list))
  }
  function keepOnly(keys: readonly string[]) {
    const gone = [...all.value].filter(([key]) => !keys.includes(key))
    if (!gone.length) return
    for (const [, list] of gone) for (const p of list) URL.revokeObjectURL(p.url)
    all.value = new Map([...all.value].filter(([key]) => keys.includes(key)))
  }
  watch(sections, keepOnly, { flush: 'sync' })
  onBeforeUnmount(() => {
    closed = true
    keepOnly([])
  })
  return { all, of, add, hasRoom }
}
