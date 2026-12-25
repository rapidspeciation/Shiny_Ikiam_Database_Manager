import { afterEach, describe, expect, it, vi } from 'vitest'
import { createApp, defineComponent, h, nextTick } from 'vue'

const built = vi.fn()
vi.mock('../charts/EChartCanvas.vue', () => {
  built()
  return { __esModule: true, default: defineComponent({ setup: () => () => h('div', { class: 'canvas-stub' }) }) }
})
const EChart = (await import('../charts/EChart.vue')).default

let unmount = () => {}
afterEach(() => {
  unmount()
  vi.unstubAllGlobals()
})
function mount() {
  const host = document.createElement('div')
  const app = createApp({ render: () => h(EChart, { option: {}, height: 200 }) })
  app.mount(host)
  unmount = () => app.unmount()
  return host
}
const settle = () => vi.waitFor(() => expect(built).toHaveBeenCalled())

describe('a figure', () => {
  it('reads the charting library when it nears the screen, its space kept meanwhile', async () => {
    let near: (entries: { isIntersecting: boolean }[]) => void = () => {}
    const disconnect = vi.fn()
    vi.stubGlobal('IntersectionObserver', class {
      constructor(callback: typeof near) { near = callback }
      observe() {}
      disconnect = disconnect
    })
    const host = mount()
    near([{ isIntersecting: false }])
    await nextTick()
    expect(built).not.toHaveBeenCalled()
    expect((host.firstElementChild as HTMLElement).style.height).toBe('200px')
    near([{ isIntersecting: true }])
    await settle()
    await vi.waitFor(() => expect(host.querySelector('.canvas-stub')).toBeTruthy())
    expect(disconnect).toHaveBeenCalled()
  })
  it('shows at once where nothing says what is near', async () => {
    vi.stubGlobal('IntersectionObserver', undefined)
    const host = mount()
    await vi.waitFor(() => expect(host.querySelector('.canvas-stub')).toBeTruthy())
  })
})
