import { afterEach, describe, expect, it, vi } from 'vitest'
import { createApp, defineComponent, h, nextTick, ref, type Component } from 'vue'
import { t, tn } from '../../../lib/i18n'
import { MEDIUMS } from '../../../lib/emerged'
import CardModeHistoryBar from '../CardModeHistoryBar.vue'
import CardOverlays from '../CardOverlays.vue'
import LastSaveBanner from '../LastSaveBanner.vue'
import MediumPicker from '../MediumPicker.vue'
import MissingIdFeedback from '../MissingIdFeedback.vue'
import QuickDatePicker from '../QuickDatePicker.vue'

vi.mock('../../history/TabHistory.vue', () => ({
  default: defineComponent({
    name: 'TabHistoryStub',
    props: ['title', 'purpose'],
    emits: ['close'],
    template: `<div data-stub="tab-history" :data-title="title" :data-purpose="purpose"><button data-close-history @click="$emit('close')">close</button></div>`,
  }),
}))

vi.mock('../../RowDrawer.vue', () => ({
  default: defineComponent({
    name: 'RowDrawerStub',
    props: ['module', 'rowId', 'lockedFields', 'labelField'],
    emits: ['close', 'changed'],
    template: `<div data-stub="row-drawer" :data-row-id="rowId" :data-label-field="labelField"><button data-close-drawer @click="$emit('close')">close</button><button data-changed @click="$emit('changed')">change</button></div>`,
  }),
}))

let cleanup = () => {}
afterEach(() => {
  cleanup()
  document.body.innerHTML = ''
})

function mountComponent(root: Component) {
  const host = document.createElement('div')
  document.body.append(host)
  const app = createApp(root)
  app.config.globalProperties.$t = t
  app.config.globalProperties.$tn = tn
  app.mount(host)
  cleanup = () => {
    app.unmount()
    host.remove()
  }
  return host
}

describe('shared insectary card primitives', () => {
  it('CardModeHistoryBar switches entry mode, shows roomy label, and emits history', async () => {
    const mode = ref<'cards' | 'table'>('cards')
    const onHistory = vi.fn()
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(CardModeHistoryBar, {
              modelValue: mode.value,
              'onUpdate:modelValue': (v: 'cards' | 'table') => (mode.value = v),
              roomy: true,
              historyTitle: 'Historial de Muertes',
              onHistory,
            })
        },
      }),
    )

    const buttons = [...host.querySelectorAll('button')]
    const tableBtn = buttons.find(b => b.textContent?.includes('Tabla'))!
    expect(tableBtn.getAttribute('aria-pressed')).toBe('false')
    tableBtn.click()
    await nextTick()
    expect(mode.value).toBe('table')
    expect(tableBtn.getAttribute('aria-pressed')).toBe('true')

    const historyBtn = host.querySelector<HTMLButtonElement>('button[aria-label="Historial de Muertes"]')!
    expect(historyBtn.title).toBe('Historial de Muertes')
    expect(historyBtn.textContent).toContain('Historial')
    historyBtn.click()
    expect(onHistory).toHaveBeenCalledTimes(1)
  })

  it('QuickDatePicker sets aria-pressed, forwards DateField aria-label, and emits updates', async () => {
    const value = ref('2026-10-01')
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(QuickDatePicker, {
              modelValue: value.value,
              quickDates: [
                { iso: '2026-10-01', name: 'Hoy' },
                { iso: '2026-09-30', name: 'Ayer' },
              ],
              label: 'Fecha de muerte',
              'onUpdate:modelValue': (v: string) => (value.value = v),
            })
        },
      }),
    )

    const hoy = [...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'Hoy')!
    const ayer = [...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'Ayer')!
    expect(hoy.getAttribute('aria-pressed')).toBe('true')
    expect(ayer.getAttribute('aria-pressed')).toBe('false')

    const input = host.querySelector<HTMLInputElement>('input[aria-label="Fecha de muerte"]')
    expect(input).not.toBeNull()

    ayer.click()
    await nextTick()
    expect(value.value).toBe('2026-09-30')
    expect(ayer.getAttribute('aria-pressed')).toBe('true')
  })

  it('MissingIdFeedback prevents focus steal on mousedown and emits choose on click', () => {
    const onChoose = vi.fn()
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(MissingIdFeedback, {
              typedMissing: { typed: 'bod', alike: ['B0D', 'B8D'] },
              missing: [],
              missingAlike: [],
              onChoose,
            })
        },
      }),
    )

    expect(host.textContent).toContain('BOD')
    const chip = [...host.querySelectorAll('button')].find(b => b.textContent?.trim() === 'B0D')!
    const mousedown = new MouseEvent('mousedown', { cancelable: true })
    chip.dispatchEvent(mousedown)
    expect(mousedown.defaultPrevented).toBe(true)

    chip.click()
    expect(onChoose).toHaveBeenCalledWith('B0D')
  })

  it('MediumPicker defaults to shared MEDIUMS, tracks aria-pressed, and emits selected medium', async () => {
    const selected = ref<string>('Flash frozen')
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(MediumPicker, {
              modelValue: selected.value,
              'onUpdate:modelValue': (v: string) => (selected.value = v),
            })
        },
      }),
    )

    const buttons = [...host.querySelectorAll('button')]
    expect(buttons.map(b => b.textContent?.trim())).toEqual(MEDIUMS)
    expect(buttons[0].getAttribute('aria-pressed')).toBe('true')
    expect(buttons[1].getAttribute('aria-pressed')).toBe('false')

    buttons[1].click()
    await nextTick()
    expect(selected.value).toBe('Ethanol')
    expect(buttons[1].getAttribute('aria-pressed')).toBe('true')
  })

  it('LastSaveBanner renders #actions slot before Undo, disables Undo when busy, and emits undo/close', async () => {
    const undoing = ref(false)
    const onUndo = vi.fn()
    const onClose = vi.fn()
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(
              LastSaveBanner,
              {
                title: '2 mariposas guardadas',
                subtitle: 'A1D, A2D',
                undoing: undoing.value,
                onUndo,
                onClose,
              },
              {
                actions: () => h('button', { 'data-print': '' }, 'Imprimir'),
              },
            )
        },
      }),
    )

    const buttons = [...host.querySelectorAll('button')]
    expect(buttons[0].hasAttribute('data-print')).toBe(true)
    expect(buttons[1].textContent).toContain('Deshacer')
    expect(buttons[2].getAttribute('aria-label')).toBe('Cerrar')

    buttons[1].click()
    buttons[2].click()
    expect(onUndo).toHaveBeenCalledTimes(1)
    expect(onClose).toHaveBeenCalledTimes(1)

    undoing.value = true
    await nextTick()
    expect(buttons[1].disabled).toBe(true)
  })

  it('CardOverlays mounts TabHistory and RowDrawer conditionally and forwards events', async () => {
    const showHistory = ref(true)
    const drawerRow = ref({ id: 'r1', row: 2, observed: true, formulas: [], version: 1, values: { Insectary_ID: 'A1D' } } as any)
    const onChanged = vi.fn()
    const host = mountComponent(
      defineComponent({
        setup() {
          return () =>
            h(CardOverlays, {
              showHistory: showHistory.value,
              historyTitle: 'Historial de Tubos',
              historyPurpose: 'tubos',
              drawerRow: drawerRow.value,
              table: { module: 'Insectary_data', revision: '1', columns: [], headerProblems: [], rows: [drawerRow.value] },
              module: 'Insectary_data',
              options: {},
              onCloseHistory: () => (showHistory.value = false),
              onCloseDrawer: () => (drawerRow.value = null),
              onChanged,
            })
        },
      }),
    )

    expect(host.querySelector('[data-stub="tab-history"]')?.getAttribute('data-purpose')).toBe('tubos')
    expect(host.querySelector('[data-stub="row-drawer"]')?.getAttribute('data-row-id')).toBe('r1')
    expect(host.querySelector('[data-stub="row-drawer"]')?.getAttribute('data-label-field')).toBe('Insectary_ID')

    host.querySelector<HTMLButtonElement>('[data-changed]')!.click()
    expect(onChanged).toHaveBeenCalledTimes(1)

    host.querySelector<HTMLButtonElement>('[data-close-history]')!.click()
    host.querySelector<HTMLButtonElement>('[data-close-drawer]')!.click()
    await nextTick()

    expect(host.querySelector('[data-stub="tab-history"]')).toBeNull()
    expect(host.querySelector('[data-stub="row-drawer"]')).toBeNull()
  })
})
