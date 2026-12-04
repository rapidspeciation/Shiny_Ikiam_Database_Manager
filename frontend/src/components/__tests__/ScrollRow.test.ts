import { afterEach, describe, expect, it } from 'vitest'
import { createApp, h, nextTick, ref } from 'vue'
import ScrollRow from '../ScrollRow.vue'

// reveal(): the active item is kept 44 px clear of an edge that still fades (more to see there), and goes flush at the
// row's true ends (no fade there). The geometry of Identificar's strip at 360 px: a 262 px row of eight 48 px photos
// 8 px apart (444 px of content, 182 px of scroll).
const ITEM = 48
const GAP = 8
const N = 8
const CLIENT = 262
const SCROLL = N * ITEM + (N - 1) * GAP
const MAX = SCROLL - CLIENT

let unmount = () => {}
afterEach(() => unmount())

async function mountRow(first: number) {
  const active = ref(first)
  const el = document.createElement('div')
  document.body.appendChild(el)
  const app = createApp({
    render: () =>
      h(ScrollRow, { active: active.value, 'data-testid': 'row' }, () =>
        Array.from({ length: N }, (_, i) => h('span', { key: i, 'data-i': i, 'data-active': i === active.value ? '' : undefined })),
      ),
  })
  app.mount(el)
  unmount = () => {
    app.unmount()
    el.remove()
  }
  const row = el.querySelector<HTMLElement>('[data-testid=row]')!
  let scrollLeft = 0
  Object.defineProperty(row, 'clientWidth', { configurable: true, get: () => CLIENT })
  Object.defineProperty(row, 'scrollWidth', { configurable: true, get: () => SCROLL })
  Object.defineProperty(row, 'scrollLeft', { configurable: true, get: () => scrollLeft, set: v => (scrollLeft = Math.max(0, Math.min(MAX, v))) })
  row.getBoundingClientRect = () => ({ left: 0, right: CLIENT, top: 0, bottom: 48, width: CLIENT, height: 48, x: 0, y: 0, toJSON: () => ({}) })
  for (const item of Array.from(row.children) as HTMLElement[]) {
    const pos = Number(item.dataset.i) * (ITEM + GAP)
    Object.defineProperty(item, 'offsetWidth', { configurable: true, get: () => ITEM })
    item.getBoundingClientRect = () => ({ left: pos - scrollLeft, right: pos - scrollLeft + ITEM, top: 0, bottom: 48, width: ITEM, height: 48, x: pos - scrollLeft, y: 0, toJSON: () => ({}) })
  }
  const show = async (i: number) => {
    active.value = i
    await nextTick()
    await nextTick()
    await nextTick()
  }
  return { row, show, scroll: () => scrollLeft }
}

describe('ScrollRow reveal', () => {
  it('the fifth of eight photos stays 44 px clear of the faded right edge', async () => {
    const { show, scroll } = await mountRow(0)
    await show(4)
    const right = 4 * (ITEM + GAP) + ITEM - scroll()
    expect(right).toBe(CLIENT - 44)
    expect(scroll()).toBeGreaterThan(0)
    expect(scroll()).toBeLessThan(MAX)
  })

  it('the last photo goes flush with the end, the first flush with the start', async () => {
    const { show, scroll } = await mountRow(0)
    await show(7)
    expect(scroll()).toBe(MAX)
    await show(0)
    expect(scroll()).toBe(0)
  })

  it('coming back left, a middle photo stays 44 px clear of the faded left edge', async () => {
    const { show, scroll } = await mountRow(0)
    await show(7)
    await show(2)
    expect(2 * (ITEM + GAP) - scroll()).toBe(44)
  })

  it('a photo already clear of both edges does not move the row', async () => {
    const { show, scroll } = await mountRow(0)
    await show(1)
    expect(scroll()).toBe(0)
  })
})
