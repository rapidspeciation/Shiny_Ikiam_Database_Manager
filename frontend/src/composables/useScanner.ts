import { computed, onBeforeUnmount, onDeactivated, onMounted, ref, shallowRef, watch } from 'vue'
import type { Ref } from 'vue'
import { nextCamera } from '../lib/camera'
import type { LiveRackSnapshot, OverlayDot, QualityHint } from '../lib/scan/live'
import type { SingleDecodeResult } from '../lib/scan/single'
import type { ScanMode } from '../lib/scan/worker'
import { ScanWorkerClient } from '../lib/scan/workerClient'
import type { FrameInput } from '../lib/scan/workerClient'
import { createReadGate, useScanFeedback } from './scanFeedback'
import { useCamera } from './useCamera'

/** At most 6 frames a second; fewer when a frame takes long or nothing new has been read for a while. */
const FASTEST = 167
const SLOWEST = 800
const QUIET_AFTER = 5000
/** The camera goes off by itself after this long without a new tube. */
export const IDLE_OFF = 90_000
/** The worker reads frames at this size at most (worker.ts bitmapToGray): its dots are in those pixels. */
const WORK_SIDE = 2560
const MAX_PHOTOS = 6

export type CameraState = 'off' | 'starting' | 'live' | 'paused'
export type StopReason = 'idle' | 'hidden' | 'complete' | null
type Zooming = { min: number; max: number }
type Extras = { torch?: boolean; zoom?: Zooming }

export interface ScannerEvents {
  mode: Ref<ScanMode>
  /** What the rack looks like so far; true when it gave something new. */
  onRack: (snapshot: LiveRackSnapshot) => boolean
  /** A tube read on its own (once while it stays in view); true when it was added. */
  onTube: (id: string, by: 'side' | 'bottom') => boolean
  /** A rack's code read on its own. */
  onRackCode: (code: string) => void
}

/**
 * The camera and the on-device reader (lib/scan/worker.ts) together: frames go one at a time from the video to the
 * worker and what it reads comes back through `events`. The camera starts off, and goes off (every track stopped) with
 * the page hidden, the tab left, the person signed out or nothing new for 90 s.
 */
export function useScanner(events: ScannerEvents) {
  const camera = useCamera()
  const feedback = useScanFeedback()
  const gate = createReadGate()
  const video = shallowRef<HTMLVideoElement | null>(null)
  const paused = ref(false)
  const stopped = ref<StopReason>(null)
  const state = computed<CameraState>(() => (camera.stream.value ? (paused.value ? 'paused' : 'live') : camera.starting.value ? 'starting' : 'off'))
  const hint = ref<QualityHint | 'hold' | null>(null)
  const overlay = shallowRef<OverlayDot[]>([])
  const frameSize = ref({ width: 0, height: 0 })
  /** «Foto nítida» or photos being read. */
  const reading = ref(false)
  const decoderReady = ref(false)
  /** The reader is on this device: it works without a connection. */
  const offlineReady = ref(false)
  const decoderFailed = ref(false)
  const torch = ref<boolean | null>(null)
  const zoomed = ref<boolean | null>(null)

  let client: ScanWorkerClient | null = null
  let gone = false
  const worker = () => (client ??= new ScanWorkerClient())
  let preparing: Promise<void> | null = null
  /** Starts the reader and checks that it answers; kept for the session, so later scans work offline. */
  function prepare(): Promise<void> {
    if (decoderReady.value) return Promise.resolve()
    return (preparing ??= (async () => {
      decoderFailed.value = false
      try {
        await worker().init()
        const pong = await worker().ping()
        if (!pong.ok || !pong.wasmReady) throw new Error('decoder not ready')
        await worker().setMode(events.mode.value)
        decoderReady.value = true
        // The service worker keeps what it served: without one the next visit needs the network.
        offlineReady.value = !!navigator.serviceWorker?.controller
      } catch {
        if (!gone) renew()
        decoderFailed.value = !gone
      } finally {
        preparing = null
      }
    })())
  }
  /** A worker that failed is replaced: the next call starts another. */
  function renew() {
    client?.terminate()
    client = null
    decoderReady.value = false
  }

  // ---------------------------------------------------------------- frames
  let loop = 0
  let cancelNext = () => {}
  let idle: ReturnType<typeof setTimeout> | undefined
  let lastNew = 0
  let lastSent = 0
  let took = 0
  let failures = 0
  /** Goes up when the section being read changes (resetRack): a picture taken before belongs to the one before. */
  let generation = 0
  /** Whether what was asked for now is still wanted: the same section, read the same way. */
  function wanted() {
    const [mine, mode] = [generation, events.mode.value]
    return () => mine === generation && mode === events.mode.value
  }
  /** The camera goes off 90 s from now unless something new is read; also while paused, when nothing is. */
  function fresh() {
    lastNew = performance.now()
    clearTimeout(idle)
    if (camera.stream.value) idle = setTimeout(() => stopCamera('idle'), IDLE_OFF)
  }
  const pace = () => Math.min(SLOWEST, Math.max(FASTEST, took * 1.3, performance.now() - lastNew > QUIET_AFTER ? 330 : 0))

  function follow(mine: number) {
    const v = video.value
    const step = () => void frame(mine)
    if (v && 'requestVideoFrameCallback' in v) {
      const id = v.requestVideoFrameCallback(step)
      cancelNext = () => v.cancelVideoFrameCallback(id)
    } else {
      const id = setTimeout(step, 100)
      cancelNext = () => clearTimeout(id)
    }
  }
  async function frame(mine: number) {
    if (mine !== loop) return
    const v = video.value
    const now = performance.now()
    if (v?.videoWidth && !reading.value && decoderReady.value && !worker().isBusy && now - lastSent >= pace()) {
      lastSent = now
      // Not awaited: the next frame is followed meanwhile, and dropped while this one is being read.
      void readFrame(v, mine)
    }
    follow(mine)
  }
  async function readFrame(v: HTMLVideoElement, mine: number) {
    const mode = events.mode.value
    const still = wanted()
    // A picture that cannot be taken (the camera just went) says nothing about the reader.
    const input = await grab(v).catch(() => null)
    if (!input) return
    try {
      if (mine !== loop || reading.value || !still()) return drop(input)
      const out = await worker().sendFrame(mode, input)
      if (!out || mine !== loop || !still()) return
      took = out.elapsedMs ?? took
      failures = 0
      if (out.type === 'rack' && out.snapshot) heardRack(out.snapshot, v)
      else if (out.type === 'single' && out.result) heardTube(out.result)
    } catch {
      if (gone || mine !== loop) return
      renew()
      if (++failures < 3) void prepare()
      else decoderFailed.value = true
    }
  }
  /** The picture as the worker takes it; pixels where there is no OffscreenCanvas (older iPhones). */
  async function grab(source: HTMLVideoElement | Blob): Promise<FrameInput> {
    const image = await createImageBitmap(source as ImageBitmapSource)
    if (typeof OffscreenCanvas !== 'undefined') return { image }
    const scale = Math.min(1, WORK_SIDE / Math.max(image.width, image.height))
    const canvas = document.createElement('canvas')
    canvas.width = Math.round(image.width * scale)
    canvas.height = Math.round(image.height * scale)
    const context = canvas.getContext('2d', { willReadFrequently: true })!
    context.drawImage(image, 0, 0, canvas.width, canvas.height)
    image.close()
    const { data, width, height } = context.getImageData(0, 0, canvas.width, canvas.height)
    return { rgba: { width, height, data: data.buffer as ArrayBuffer } }
  }
  const drop = (input: FrameInput) => void ('image' in input && input.image.close())

  function heardRack(snapshot: LiveRackSnapshot, v: HTMLVideoElement | null) {
    hint.value = snapshot.hint
    if (v) {
      const scale = Math.min(1, WORK_SIDE / Math.max(v.videoWidth, v.videoHeight))
      frameSize.value = { width: Math.round(v.videoWidth * scale), height: Math.round(v.videoHeight * scale) }
      overlay.value = snapshot.overlay
    }
    if (events.onRack(snapshot)) fresh()
  }
  /** Whether a tube (or a rack's code) was read. */
  function heardTube(result: SingleDecodeResult): boolean {
    hint.value = result.hint === 'closer' ? null : result.hint
    gate.see(result.tubeId ?? result.candidateId ?? result.rackCode)
    if (result.status === 'rack' && result.rackCode) {
      if (gate.accept(result.rackCode)) events.onRackCode(result.rackCode)
      return true
    }
    if (result.status !== 'accepted' || !result.tubeId || !result.source) return false
    if (gate.accept(result.tubeId) && events.onTube(result.tubeId, result.source)) fresh()
    return true
  }

  // ---------------------------------------------------------------- the camera
  let lock: WakeLockSentinel | null = null
  async function startCamera() {
    feedback.wake()
    stopped.value = null
    failures = 0
    void prepare()
    const resumed = !!camera.stream.value
    paused.value = false
    if (!resumed) await camera.start()
    begin(resumed)
  }
  function begin(resumed = false) {
    const track = camera.stream.value?.getVideoTracks()[0]
    if (!track) return
    if (!resumed) {
      const can = track.getCapabilities?.() as Extras | undefined
      // Off to start with: beside the lens it makes the glare that hides a rack's codes.
      torch.value = can?.torch ? false : null
      zoomed.value = can?.zoom && can.zoom.max >= 2 ? false : null
    }
    fresh()
    // Another camera chosen while paused: its picture is shown, and reading waits for «Seguir».
    if (paused.value) return
    cancelNext()
    follow(++loop)
    // The screen stays on while the camera reads.
    void navigator.wakeLock?.request('screen').then(
      s => (camera.stream.value ? (lock = s) : void s.release()),
      () => {},
    )
  }
  function halt() {
    loop++
    cancelNext()
    clearTimeout(idle)
    void lock?.release().catch(() => {})
    lock = null
    overlay.value = []
    hint.value = null
  }
  /** Stops reading; the picture stays, for as long as an idle camera does. */
  function pauseCamera() {
    if (!camera.stream.value) return
    paused.value = true
    halt()
    fresh()
  }
  /** The camera off: every track stopped now. */
  function stopCamera(why: StopReason = null) {
    const was = state.value !== 'off'
    halt()
    camera.stop()
    paused.value = false
    torch.value = zoomed.value = null
    if (was) stopped.value = why
  }
  async function switchCamera() {
    halt()
    await camera.use(nextCamera(camera.devices.value, camera.deviceId.value))
    begin()
  }
  const constrain = (extra: { torch?: boolean; zoom?: number }) =>
    camera.stream.value?.getVideoTracks()[0]?.applyConstraints({ advanced: [extra as MediaTrackConstraintSet] })
  async function toggleTorch() {
    if (torch.value === null) return
    await constrain({ torch: !torch.value })?.then(() => (torch.value = !torch.value), () => (torch.value = null))
  }
  async function toggleZoom() {
    if (zoomed.value === null) return
    await constrain({ zoom: zoomed.value ? 1 : 2 })?.then(() => (zoomed.value = !zoomed.value), () => (zoomed.value = null))
  }

  // ---------------------------------------------------------------- stills
  /** Runs `read` with the live frames held back; false when the reader did not answer. */
  async function heldBack(read: () => Promise<void>): Promise<boolean> {
    if (reading.value) return false
    reading.value = true
    try {
      await prepare()
      if (!decoderReady.value) return false
      await read()
      return true
    } catch {
      if (!gone) renew()
      return false
    } finally {
      reading.value = false
    }
  }
  /** A picture read for one tube: a side label needs the reader to agree twice, so it gets a few tries. */
  async function readSingle(source: HTMLVideoElement | Blob, still: () => boolean): Promise<boolean> {
    gate.reset()
    for (let k = 0; k < 5; k++) {
      const input = await grab(source)
      if (!still()) return (drop(input), false)
      const out = await worker().sendFrame('single', input)
      if (!still()) return false
      if (out?.result && heardTube(out.result)) return true
      if (!out) await new Promise(r => setTimeout(r, 60))
    }
    return false
  }
  /** «Foto nítida»: the picture on screen read with every method, for the wells still missing. */
  function sharpPhoto() {
    const v = video.value
    if (!v?.videoWidth) return Promise.resolve(false)
    const still = wanted()
    return heldBack(async () => {
      if (events.mode.value === 'single') return void (await readSingle(v, still))
      const input = await grab(v)
      if (!still()) return drop(input)
      const snapshot = await worker().deepPass(input)
      if (snapshot && still()) heardRack(snapshot, v)
    })
  }
  /**
   * Photos chosen by the person, read on this device into the section on screen now; `failed`: those in which nothing
   * was read. The person going to another section leaves out the rest.
   */
  async function decodeFiles(files: Iterable<File>): Promise<{ read: number; failed: number }> {
    feedback.wake()
    const photos = [...files].slice(0, events.mode.value === 'rack' ? MAX_PHOTOS : 40)
    let read = 0
    let failed = photos.length
    const still = wanted()
    await heldBack(async () => {
      for (const photo of photos) {
        const got = await (async () => {
          if (events.mode.value === 'single') return readSingle(photo, still)
          const input = await grab(photo)
          if (!still()) return (drop(input), false)
          const snapshot = await worker().ingestStill(input)
          if (!snapshot || !still()) return false
          heardRack(snapshot, null)
          return !!snapshot.solvedCount
        })().catch(() => false)
        if (!still()) return
        if (got) (read++, failed--)
      }
    })
    return { read, failed: still() ? failed : 0 }
  }

  /** The reader forgets the rack, and what is still being read is dropped: another section, another scan, a step undone. */
  async function resetRack() {
    generation++
    gate.reset()
    overlay.value = []
    if (client) await client.reset().catch(() => {})
  }
  /** The person's word on the orientation, for the reader's own checks; the scan does not wait for it. */
  function tell(what: 'confirm' | 'flip' | { well: string; id: string }) {
    if (!client) return
    const said = what === 'confirm' ? client.confirmOrientation() : what === 'flip' ? client.flipOrientation() : client.setCornerTube(what.well, what.id)
    void Promise.resolve(said).catch(() => {})
  }

  watch(events.mode, mode => {
    gate.reset()
    overlay.value = []
    hint.value = null
    if (client) void client.setMode(mode).catch(() => {})
  })
  // Taken away by the system (unplugged, another app): nothing left to follow.
  watch(camera.stream, (now, before) => {
    if (before && !now) halt()
  })
  const hidden = () => void (document.visibilityState === 'hidden' && state.value !== 'off' && stopCamera('hidden'))
  const leave = () => stopCamera('hidden')
  onMounted(() => {
    document.addEventListener('visibilitychange', hidden)
    window.addEventListener('pagehide', leave)
  })
  onDeactivated(leave)
  onBeforeUnmount(() => {
    document.removeEventListener('visibilitychange', hidden)
    window.removeEventListener('pagehide', leave)
    gone = true
    stopCamera()
    client?.terminate()
    client = null
    feedback.close()
  })
  return {
    video, stream: camera.stream, devices: camera.devices, problem: camera.problem, state, stopped, hint, overlay, frameSize,
    reading, decoderReady, offlineReady, decoderFailed, torch, zoomed, sound: feedback.sound, play: feedback.play,
    prepare, startCamera, pauseCamera, stopCamera, switchCamera, toggleTorch, toggleZoom, sharpPhoto, decodeFiles, resetRack, tell,
  }
}
export type Scanner = ReturnType<typeof useScanner>
