import { onBeforeUnmount, onMounted } from 'vue'
import type { Ref } from 'vue'

/**
 * What a full-screen viewer over the page needs: the page behind does not scroll and is inert, Tab stays inside, the
 * phone's Back closes it (a history entry of its own while it is open), and what had the focus gets it back.
 */
export function useLightbox(root: Ref<HTMLElement | null>, o: { focus: Ref<HTMLElement | null>; key: (e: KeyboardEvent) => void; close: () => void }) {
  const opener = document.activeElement as HTMLElement | null
  const madeInert: Element[] = []
  let pushed = false
  let [overflow, overscroll] = ['', '']

  function onKey(e: KeyboardEvent) {
    if (e.key === 'Escape') return o.close()
    if (e.key !== 'Tab') return o.key(e)
    const stops = [...(root.value?.querySelectorAll<HTMLElement>('button:not([disabled]), a[href]') ?? [])].filter(el => el.getClientRects().length)
    if (!stops.length) return
    const i = stops.indexOf(document.activeElement as HTMLElement)
    e.preventDefault()
    stops[(i < 0 ? 0 : i + (e.shiftKey ? -1 : 1) + stops.length) % stops.length]!.focus()
  }
  function onBack() {
    pushed = false
    o.close()
  }
  onMounted(() => {
    addEventListener('keydown', onKey)
    for (const el of [...document.body.children]) {
      if (el === root.value || el.contains(root.value) || el.hasAttribute('inert') || el.tagName === 'SCRIPT') continue
      el.setAttribute('inert', '')
      madeInert.push(el)
    }
    const [page, body] = [document.documentElement.style, document.body.style]
    ;[overflow, overscroll] = [body.overflow, page.overscrollBehavior]
    body.overflow = 'hidden'
    page.overscrollBehavior = 'none'
    history.pushState({ ...(history.state ?? {}), photoViewer: true }, '')
    pushed = true
    addEventListener('popstate', onBack)
    o.focus.value?.focus()
  })
  onBeforeUnmount(() => {
    removeEventListener('keydown', onKey)
    removeEventListener('popstate', onBack)
    for (const el of madeInert) el.removeAttribute('inert')
    document.body.style.overflow = overflow
    document.documentElement.style.overscrollBehavior = overscroll
    if (opener?.isConnected) opener.focus({ preventScroll: true })
    if (pushed) history.back()
  })
}
