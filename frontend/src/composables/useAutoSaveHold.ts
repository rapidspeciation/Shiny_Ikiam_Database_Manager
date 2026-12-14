import { onActivated, onBeforeUnmount, onDeactivated, onMounted } from 'vue'

/** A drawer or review pauses the timer until it closes or its tab is hidden. */
export function useAutoSaveHold(pending: { holdAutoSave: (hold: boolean) => void }) {
  let held = false
  const set = (next: boolean) => {
    if (held === next) return
    held = next
    pending.holdAutoSave(next)
  }
  onMounted(() => set(true))
  onActivated(() => set(true))
  onDeactivated(() => set(false))
  onBeforeUnmount(() => set(false))
}
