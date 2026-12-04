import { afterEach, describe, expect, it } from 'vitest'
import { createApp, h, nextTick, reactive } from 'vue'
import PhotoBar from '../PhotoBar.vue'
import { locale, t } from '../../../lib/i18n'

let unmount = () => {}
afterEach(() => {
  unmount()
  locale.value = 'es'
})

function mount(props: Record<string, unknown>) {
  const el = document.createElement('div')
  document.body.appendChild(el)
  const events: [string, unknown?][] = []
  const on = Object.fromEntries(['select', 'remove', 'files', 'camera', 'clear'].map(e => [`on${e[0].toUpperCase()}${e.slice(1)}`, (x?: unknown) => events.push([e, x])]))
  const app = createApp({ render: () => h(PhotoBar, { busy: null, disabled: false, pasteKeys: null, ...props, ...on } as never) })
  app.config.globalProperties.$t = t
  app.mount(el)
  unmount = () => {
    app.unmount()
    el.remove()
  }
  return { el, events }
}

const shots = ['a', 'b', 'c', 'd', 'e'].map(at => ({ at, thumb: `/t/${at}.jpg` }))

// Franz (4 Dec 2026): «a very small space of a slider to select which photo» on his phone. The strip is a ScrollRow
// of its own (the photo shown marked to be scrolled into sight), the buttons a row of their own under a hairline.
describe('PhotoBar', () => {
  it('the thumbnails are a ScrollRow apart from the buttons; the photo shown is marked active and pressed', async () => {
    const { el } = mount({ shots, current: 'c' })
    await nextTick()
    const strip = el.querySelector('[data-testid=photo-bar-thumbs]')!
    expect(strip.classList.contains('scroll-row')).toBe(true)
    expect(strip.querySelectorAll('button[aria-pressed]').length).toBe(5)
    // nothing but the thumbnails sits in the strip: no × over a photo, no other button
    expect(strip.querySelectorAll('button').length).toBe(5)
    expect(strip.querySelector('[data-testid=add-photos], [data-testid=take-photo], [data-testid=clear-photos], [data-testid=remove-photo]')).toBeNull()
    const active = strip.querySelectorAll('[data-active]')
    expect(active.length).toBe(1)
    expect(active[0].querySelector('button[aria-pressed]')!.getAttribute('aria-pressed')).toBe('true')
    // the buttons' row: under a hairline on a phone, none from sm up
    const actions = el.querySelector('[data-testid=add-photos]')!.parentElement!
    expect(actions.className).toMatch(/\bborder-t\b/)
    expect(actions.className).toMatch(/sm:border-t-0/)
    // no «2 of 5» counter
    expect(el.textContent).not.toMatch(/\d\s*(de|of|\/)\s*\d/)
  })

  it('the shown photo is removed by its own button in the buttons\' row, never over a thumbnail; taps say which photo', async () => {
    const { el, events } = mount({ shots, current: 'b' })
    await nextTick()
    const removes = el.querySelectorAll<HTMLButtonElement>('[data-testid=remove-photo]')
    expect(removes.length).toBe(1)
    expect(removes[0].closest('[data-testid=photo-bar-thumbs]')).toBeNull()
    expect(removes[0].parentElement).toBe(el.querySelector('[data-testid=add-photos]')!.parentElement)
    // a 44 px finger area on a phone (48 from sm up), named for screen readers and mouse users
    expect(removes[0].className).toMatch(/\bsize-11\b/)
    expect(removes[0].getAttribute('aria-label')).toBe(t('Quitar esta foto'))
    expect(removes[0].getAttribute('title')).toBe(t('Quitar esta foto'))
    removes[0].click()
    el.querySelectorAll<HTMLButtonElement>('[data-testid=photo-bar-thumbs] button[aria-pressed]')[3].click()
    el.querySelector<HTMLButtonElement>('[data-testid=clear-photos]')!.click()
    expect(events).toEqual([['remove', 'b'], ['select', 'd'], ['clear', undefined]])
  })

  it('more photos to the right: a › button beside the strip (never over a photo), named and reachable by keyboard', async () => {
    const eight = ['a', 'b', 'c', 'd', 'e', 'f', 'g', 'h'].map(at => ({ at, thumb: `/t/${at}.jpg` }))
    const { el } = mount({ shots: eight, current: 'a' })
    await nextTick()
    expect(el.querySelector('[data-testid=photo-bar-more]')).toBeNull()
    // the strip at 360 px: 262 px in sight of 444 (310 px of room without the ›)
    const strip = el.querySelector<HTMLElement>('[data-testid=photo-bar-thumbs]')!
    Object.defineProperty(strip.parentElement!, 'clientWidth', { configurable: true, get: () => 310 })
    Object.defineProperty(strip, 'clientWidth', { configurable: true, get: () => 262 })
    Object.defineProperty(strip, 'scrollWidth', { configurable: true, get: () => 444 })
    strip.dispatchEvent(new Event('scroll'))
    await nextTick()
    await nextTick()
    const more = el.querySelector<HTMLButtonElement>('[data-testid=photo-bar-more]')!
    expect(more).not.toBeNull()
    expect(more.tagName).toBe('BUTTON')
    // a sibling of the strip in a flex row, not inside it nor laid over it
    expect(strip.contains(more)).toBe(false)
    expect(more.parentElement).toBe(strip.parentElement)
    expect(more.className).not.toMatch(/\babsolute\b/)
    expect(strip.parentElement!.className).not.toMatch(/\brelative\b/)
    expect(strip.className).toMatch(/\bflex-1\b/)
    // a 44 px button, named, focusable
    expect(more.className).toMatch(/\bsize-11\b/)
    expect(more.getAttribute('aria-label')).toBe('Más fotos')
    expect(more.getAttribute('title')).toBe('Más fotos')
    expect(more.hasAttribute('tabindex')).toBe(false)
    expect(more.hasAttribute('aria-hidden')).toBe(false)
    // in English
    locale.value = 'en'
    await nextTick()
    expect(more.getAttribute('aria-label')).toBe('More photos')
    locale.value = 'es'
    await nextTick()
    // at the end of the strip the › keeps its place, inert (see the test below)
    Object.defineProperty(strip, 'scrollLeft', { configurable: true, get: () => 182 })
    strip.dispatchEvent(new Event('scroll'))
    await nextTick()
    await nextTick()
    expect(el.querySelector('[data-testid=photo-bar-more]')!.getAttribute('aria-disabled')).toBe('true')
  })

  /** 390 px: 340 px of room beside nothing, 292 px with the ›; each 48 px photo and its 8 px gap. */
  function fakeWidths(el: HTMLElement, scrollLeft = 0) {
    const strip = el.querySelector<HTMLElement>('[data-testid=photo-bar-thumbs]')!
    const wrap = strip.parentElement!
    const content = () => strip.querySelectorAll('button[aria-pressed]').length * 56 - 4
    const hasMore = () => !!wrap.querySelector('[data-testid=photo-bar-more]')
    Object.defineProperty(wrap, 'clientWidth', { configurable: true, get: () => 340 })
    Object.defineProperty(strip, 'clientWidth', { configurable: true, get: () => Math.min(content(), hasMore() ? 292 : 340) })
    Object.defineProperty(strip, 'scrollWidth', { configurable: true, get: () => content() })
    Object.defineProperty(strip, 'scrollLeft', { configurable: true, get: () => scrollLeft })
    return strip
  }
  const settle = async () => {
    for (let i = 0; i < 4; i++) await nextTick()
  }
  const letters = (n: number) => 'abcdefgh'.slice(0, n).split('').map(at => ({ at, thumb: `/t/${at}.jpg` }))

  it('the › shows only when the photos do not fit the room without it: six photos at 390 px fit, from six or after removals', async () => {
    const props = reactive({ shots: letters(8), current: 'a' as string | null })
    const { el } = mount(props)
    await nextTick()
    const strip = fakeWidths(el)
    strip.dispatchEvent(new Event('scroll'))
    await settle()
    expect(el.querySelector('[data-testid=photo-bar-more]')).not.toBeNull()
    // two removed: 332 px of photos in 340 px of room, the › gone at once
    props.shots = letters(6)
    await settle()
    strip.dispatchEvent(new Event('scroll'))
    await settle()
    expect(el.querySelector('[data-testid=photo-bar-more]')).toBeNull()
    unmount()
    // the same as starting with six
    const six = mount({ shots: letters(6), current: 'a' })
    await nextTick()
    fakeWidths(six.el).dispatchEvent(new Event('scroll'))
    await settle()
    expect(six.el.querySelector('[data-testid=photo-bar-more]')).toBeNull()
  })

  it('at the end of the strip the › keeps its place (the strip never widens under the finger), inert and keeping focus', async () => {
    const { el } = mount({ shots: letters(8), current: 'a' })
    await nextTick()
    const strip = fakeWidths(el, 152)
    let scrolled = 0
    ;(strip as HTMLElement & { scrollBy: () => void }).scrollBy = () => scrolled++
    strip.dispatchEvent(new Event('scroll'))
    await settle()
    const more = el.querySelector<HTMLButtonElement>('[data-testid=photo-bar-more]')!
    expect(more).not.toBeNull()
    expect(more.getAttribute('aria-disabled')).toBe('true')
    // aria-disabled, never disabled: a disabled button would drop focus to the page
    expect(more.disabled).toBe(false)
    more.focus()
    more.click()
    await settle()
    expect(scrolled).toBe(0)
    expect(el.querySelector('[data-testid=photo-bar-more]')).toBe(more)
    expect(document.activeElement).toBe(more)
  })

  it('one photo: no remove button (clearing does the same); disabled while busy', async () => {
    const one = mount({ shots: shots.slice(0, 1), current: 'a' })
    await nextTick()
    expect(one.el.querySelector('[data-testid=remove-photo]')).toBeNull()
    expect(one.el.querySelector('[data-testid=clear-photos]')).not.toBeNull()
    unmount()
    const busy = mount({ shots, current: 'a', disabled: true })
    await nextTick()
    expect(busy.el.querySelector<HTMLButtonElement>('[data-testid=remove-photo]')!.disabled).toBe(true)
  })

  it('one photo: the same two rows (nothing jumps when the second comes); no photo: the start', async () => {
    const one = mount({ shots: shots.slice(0, 1), current: 'a' })
    await nextTick()
    expect(one.el.querySelector('[data-testid=photo-bar-thumbs]')).not.toBeNull()
    expect(one.el.querySelector('[data-testid=add-photos]')!.parentElement!.className).toMatch(/\bborder-t\b/)
    unmount()
    const none = mount({ shots: [], current: null })
    await nextTick()
    expect(none.el.querySelector('[data-testid=photo-start]')).not.toBeNull()
    expect(none.el.querySelector('[data-testid=photo-bar-thumbs]')).toBeNull()
  })
})
