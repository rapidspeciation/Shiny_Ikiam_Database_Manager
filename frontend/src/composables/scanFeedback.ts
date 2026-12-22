import { persistentRef } from '../lib/persist'

/** What the person hears and feels: a new tube, one already there (or a problem), the rack finished. */
export type Cue = 'new' | 'again' | 'done'
const TONES: Record<Cue, number[]> = { new: [1320], again: [330, 330], done: [880, 1175, 1568] }
const BUZZ: Record<Cue, number[]> = { new: [40], again: [60, 60, 60], done: [40, 40, 120] }

/** Short beeps and vibration while scanning; the sound's switch is remembered. iPhones do not vibrate from a page. */
export function useScanFeedback() {
  const sound = persistentRef('scanner:sound', true, { lasting: true })
  let audio: AudioContext | null = null
  /** From a press: browsers let a page sound only after one. */
  function wake() {
    try {
      audio ??= new AudioContext()
      if (audio.state === 'suspended') void audio.resume()
    } catch {
      /* no Web Audio: the screen says it */
    }
  }
  function play(cue: Cue) {
    try {
      navigator.vibrate?.(BUZZ[cue])
      if (!sound.value || !audio || audio.state !== 'running') return
      TONES[cue].forEach((pitch, k) => {
        const at = audio!.currentTime + k * 0.12
        const tone = audio!.createOscillator()
        const volume = audio!.createGain()
        tone.frequency.value = pitch
        volume.gain.setValueAtTime(0.0001, at)
        volume.gain.exponentialRampToValueAtTime(0.12, at + 0.01)
        volume.gain.exponentialRampToValueAtTime(0.0001, at + 0.09)
        tone.connect(volume).connect(audio!.destination)
        tone.start(at)
        tone.stop(at + 0.1)
      })
    } catch {
      /* a sound that does not play stops nothing */
    }
  }
  function close() {
    void audio?.close().catch(() => {})
    audio = null
  }
  return { sound, wake, play, close }
}

/**
 * One ID counts once while it stays in view: again only after `ms` without it, or after another one was read.
 * `accept(id)` says whether this read is a new one; `see(id)` that it is still there.
 */
export function createReadGate(ms = 1500, now = () => performance.now()) {
  let last: string | null = null
  let seenAt = 0
  const see = (id: string | null) => {
    if (id && id === last) seenAt = now()
  }
  return {
    see,
    accept(id: string): boolean {
      const again = id === last && now() - seenAt < ms
      last = id
      seenAt = now()
      return !again
    },
    reset: () => void (last = null),
  }
}
