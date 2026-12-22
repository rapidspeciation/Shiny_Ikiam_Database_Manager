// Typed main-thread client for the on-device barcode & rack Web Worker.
// Enforces 1-frame-in-flight backpressure, request/response correlation, epoch cancellation, and clean teardown.

import type { LiveRackSnapshot } from './live.ts'
import type { SingleDecodeResult } from './single.ts'
import type { GrayPayload, ScanMode, WorkerRequest, WorkerResponse } from './worker.ts'

export interface WorkerLike {
  postMessage(message: unknown, transfer?: Transferable[]): void
  terminate(): void
  addEventListener(type: 'message', listener: (ev: MessageEvent<WorkerResponse>) => void): void
  addEventListener(type: 'error', listener: (ev: ErrorEvent) => void): void
  removeEventListener(type: 'message', listener: (ev: MessageEvent<WorkerResponse>) => void): void
  removeEventListener(type: 'error', listener: (ev: ErrorEvent) => void): void
}

export type FrameInput =
  | { image: ImageBitmap }
  | { gray: GrayPayload }
  | { rgba: GrayPayload }

export interface FrameReply {
  type: 'rack' | 'single' | 'dropped'
  epoch: number
  frameId?: number
  elapsedMs?: number
  snapshot?: LiveRackSnapshot
  result?: SingleDecodeResult
}

type DistributeOmit<T, K extends PropertyKey> = T extends unknown ? Omit<T, K> : never
type WorkerCallPayload = DistributeOmit<WorkerRequest, 'id'>

interface PendingCall {
  resolve: (res: WorkerResponse) => void
  reject: (err: Error) => void
  isFrame: boolean
}

export class ScanWorkerClient {
  private worker: WorkerLike | null = null
  private readonly factory: () => WorkerLike
  private nextId = 1
  private nextFrameId = 1
  private epoch = 1
  private frameInFlight = false
  private pending = new Map<number, PendingCall>()
  private disposed = false

  private readonly onMessage = (ev: MessageEvent<WorkerResponse>) => {
    const msg = ev.data
    const call = this.pending.get(msg.id)
    if (!call) return
    this.pending.delete(msg.id)
    if (call.isFrame) this.frameInFlight = false
    if (msg.type === 'error') call.reject(new Error(msg.error))
    else call.resolve(msg)
  }

  private readonly onError = (ev: ErrorEvent) => {
    const err = new Error(ev.message || 'Scan worker error')
    this.rejectAll(err)
  }

  constructor(factory?: () => WorkerLike) {
    this.factory = factory ?? (() => new Worker(new URL('./worker.ts', import.meta.url), { type: 'module' }))
  }

  get isBusy(): boolean {
    return this.frameInFlight
  }

  get currentEpoch(): number {
    return this.epoch
  }

  /** Advance epoch so any in-flight frame results from prior camera/mode/edit state are discarded. */
  bumpEpoch(): number {
    this.epoch++
    return this.epoch
  }

  async init(): Promise<void> {
    this.ensureWorker()
    await this.call({ type: 'init' })
  }

  async ping(): Promise<{ ok: boolean; wasmReady: boolean }> {
    this.ensureWorker()
    const res = await this.call({ type: 'ping' })
    if (res.type !== 'pong') throw new Error(`Unexpected ping response: ${res.type}`)
    return { ok: res.ok, wasmReady: res.wasmReady }
  }

  async setMode(mode: ScanMode): Promise<void> {
    this.ensureWorker()
    this.bumpEpoch()
    await this.call({ type: 'setMode', mode })
  }

  /**
   * Send one video frame with strict 1-frame-in-flight backpressure.
   * Returns null immediately (and closes any passed ImageBitmap) if a frame is already in flight.
   */
  async sendFrame(mode: ScanMode, input: FrameInput): Promise<FrameReply | null> {
    if (this.disposed) {
      this.closeInput(input)
      return null
    }
    if (this.frameInFlight) {
      this.closeInput(input)
      return null
    }
    this.ensureWorker()
    this.frameInFlight = true
    const epoch = this.epoch
    const frameId = this.nextFrameId++
    const transfer = this.transferables(input)
    try {
      const res = await this.call({ type: 'frame', epoch, frameId, mode, ...input }, transfer, true)
      if (epoch < this.epoch || res.type === 'dropped') return { type: 'dropped', epoch, frameId }
      if (res.type === 'rack') return { type: 'rack', epoch: res.epoch, frameId: res.frameId, elapsedMs: res.elapsedMs, snapshot: res.snapshot }
      if (res.type === 'single') return { type: 'single', epoch: res.epoch, frameId: res.frameId, elapsedMs: res.elapsedMs, result: res.result }
      return { type: 'dropped', epoch, frameId }
    } catch (err) {
      this.frameInFlight = false
      throw err
    }
  }

  async deepPass(input: FrameInput): Promise<LiveRackSnapshot | null> {
    this.ensureWorker()
    const epoch = this.epoch
    const res = await this.call({ type: 'deepPass', epoch, ...input }, this.transferables(input))
    if (epoch < this.epoch || res.type === 'dropped') return null
    if (res.type !== 'rack') throw new Error(`Unexpected deepPass response: ${res.type}`)
    return res.snapshot
  }

  async ingestStill(input: FrameInput): Promise<LiveRackSnapshot | null> {
    this.ensureWorker()
    const epoch = this.epoch
    const res = await this.call({ type: 'still', epoch, ...input }, this.transferables(input))
    if (epoch < this.epoch || res.type === 'dropped') return null
    if (res.type !== 'rack') throw new Error(`Unexpected still response: ${res.type}`)
    return res.snapshot
  }

  async confirmOrientation(): Promise<LiveRackSnapshot> {
    this.ensureWorker()
    const res = await this.call({ type: 'confirmOrientation' })
    if (res.type !== 'rack') throw new Error(`Unexpected confirmOrientation response: ${res.type}`)
    return res.snapshot
  }

  async flipOrientation(): Promise<LiveRackSnapshot> {
    this.ensureWorker()
    const res = await this.call({ type: 'flipOrientation' })
    if (res.type !== 'rack') throw new Error(`Unexpected flipOrientation response: ${res.type}`)
    return res.snapshot
  }

  async setCornerTube(well: string, tubeId: string): Promise<{ ok: boolean; error?: string; snapshot: LiveRackSnapshot }> {
    this.ensureWorker()
    const res = await this.call({ type: 'setCornerTube', well, tubeId })
    if (res.type !== 'corner') throw new Error(`Unexpected setCornerTube response: ${res.type}`)
    return { ok: res.ok, error: res.error, snapshot: res.snapshot }
  }

  async reset(): Promise<LiveRackSnapshot> {
    this.ensureWorker()
    const epoch = this.bumpEpoch()
    const res = await this.call({ type: 'reset', epoch })
    if (res.type !== 'rack') throw new Error(`Unexpected reset response: ${res.type}`)
    return res.snapshot
  }

  terminate(): void {
    this.disposed = true
    this.bumpEpoch()
    if (this.worker) {
      this.worker.removeEventListener('message', this.onMessage)
      this.worker.removeEventListener('error', this.onError)
      this.worker.terminate()
      this.worker = null
    }
    this.rejectAll(new Error('Scan worker terminated'))
  }

  private ensureWorker(): WorkerLike {
    if (this.disposed) throw new Error('ScanWorkerClient has been terminated')
    if (!this.worker) {
      this.worker = this.factory()
      this.worker.addEventListener('message', this.onMessage)
      this.worker.addEventListener('error', this.onError)
    }
    return this.worker
  }

  private call(payload: WorkerCallPayload, transfer: Transferable[] = [], isFrame = false): Promise<WorkerResponse> {
    const worker = this.ensureWorker()
    const id = this.nextId++
    return new Promise<WorkerResponse>((resolve, reject) => {
      this.pending.set(id, { resolve, reject, isFrame })
      worker.postMessage({ ...payload, id }, transfer)
    })
  }

  private transferables(input: FrameInput): Transferable[] {
    if ('image' in input) return [input.image]
    if ('gray' in input) return [input.gray.data]
    return [input.rgba.data]
  }

  private closeInput(input: FrameInput): void {
    if ('image' in input) {
      try {
        input.image.close()
      } catch {
        // Ignore already-closed bitmap.
      }
    }
  }

  private rejectAll(err: Error): void {
    this.frameInFlight = false
    for (const call of this.pending.values()) call.reject(err)
    this.pending.clear()
  }
}
