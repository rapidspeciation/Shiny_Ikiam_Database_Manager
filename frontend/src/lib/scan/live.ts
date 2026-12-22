// Pure DOM-free live 8x12 rack-bottom accumulator and orientation state machine.
// Aligns every incoming frame by sentinel tube IDs (never screen coordinates alone),
// skips already-corroborated wells, rotates recipes, and tracks relative/assumed/confirmed placement.

import { apply, fitLattice, invert } from '../rack/lattice.ts'
import type { LatticeFit, Point2D } from '../rack/lattice.ts'
import { alignFrame, flipMapping, key, move, unkey } from '../rack/merge.ts'
import type { FrameAlignment } from '../rack/merge.ts'
import { looksLikeDataMatrix } from '../rack/squares.ts'
import type { GrayImage, Square } from '../rack/squares.ts'
import { CORNER_WELLS, RACK_ID, isTubeId, normalizeId } from '../rack/wells.ts'
import type { Mapping } from '../rack/wells.ts'
import {
  buildAnchorMap,
  buildLiveSnapshot,
  detectSquares,
  extractEdgeRackNode,
  invMove,
  medianOf,
  missingCanonicalCells,
  probeRackMarker,
  resolveLiveView,
  selectSentinelClusters,
} from './liveProbe.ts'
import type { FrameBox, LiveRackSnapshot, LiveWellState, OverlayDot, QualityHint, RackRead } from './liveProbe.ts'
import { atWell, frameBoxes } from './frameBoxes.ts'
import type { Mark } from './frameBoxes.ts'
import { DEEP_RECIPES, LIVE_RECIPES, decodeSquareWithRecipe, flipGrayX } from './sample.ts'
import type { DecodeFn, SquareRecipe } from './sample.ts'

export type { FrameBox, LiveRackSnapshot, LiveWellState, OverlayDot, QualityHint }

export interface LiveRackOptions {
  defaultCodeAt?: string | null
  corroborateTarget?: number
}

export class LiveRackSession {
  private readonly decode: DecodeFn
  private readonly defaultCodeAt: string | null
  private readonly corroborateTarget: number

  private framesProcessed = 0
  private framesAligned = 0
  private mirrored = false
  private votes = new Map<string, Map<string, number>>()
  private seen = new Set<string>()
  private rackReads = new Map<string, RackRead>()
  private cornerTubes: Array<{ well: string; id: string }> = []
  private confirmedMapping: Mapping | null = null
  private lockedFrame: { origin: Point2D; turn: boolean } | null = null
  private contradiction: string | null = null
  private otherRackDetected: string | null = null
  private lastOverlay: OverlayDot[] = []
  private lastFrame: { width: number; height: number; boxes: FrameBox[] } = { width: 0, height: 0, boxes: [] }
  private lastHint: QualityHint = 'ok'

  constructor(decode: DecodeFn, options: LiveRackOptions = {}) {
    this.decode = decode
    this.defaultCodeAt = options.defaultCodeAt === undefined ? 'A12' : options.defaultCodeAt
    this.corroborateTarget = Math.max(1, options.corroborateTarget ?? 2)
  }

  reset(): void {
    this.framesProcessed = 0
    this.framesAligned = 0
    this.mirrored = false
    this.votes.clear()
    this.seen.clear()
    this.rackReads.clear()
    this.cornerTubes = []
    this.confirmedMapping = null
    this.lockedFrame = null
    this.contradiction = null
    this.otherRackDetected = null
    this.lastOverlay = []
    this.lastFrame = { width: 0, height: 0, boxes: [] }
    this.lastHint = 'ok'
  }

  async ingestFrame(frame: GrayImage): Promise<LiveRackSnapshot> {
    const recipe = LIVE_RECIPES[this.framesProcessed % LIVE_RECIPES.length]
    this.framesProcessed++
    return this.processFrame(frame, { recipes: [recipe], detectSide: 640, fallbackSide: 1000, deep: false })
  }

  async deepPass(frame: GrayImage): Promise<LiveRackSnapshot> {
    const recipe = LIVE_RECIPES[this.framesProcessed % LIVE_RECIPES.length]
    this.framesProcessed++
    return this.processFrame(frame, { recipes: [recipe], detectSide: 640, fallbackSide: 1000, deep: true })
  }

  async ingestStill(frame: GrayImage): Promise<LiveRackSnapshot> {
    this.framesProcessed++
    return this.processFrame(frame, {
      recipes: [LIVE_RECIPES[0], LIVE_RECIPES[1], LIVE_RECIPES[2]],
      detectSide: 1000,
      fallbackSide: 2000,
      deep: true,
    })
  }

  confirmOrientation(): LiveRackSnapshot {
    const view = this.view(true)
    if (view.mapping && view.placedEdges) {
      this.confirmedMapping = view.mapping
      this.lockedFrame = { origin: view.origin, turn: view.turn }
      this.contradiction = null
    }
    return this.snapshot()
  }

  flipOrientation(): LiveRackSnapshot {
    const view = this.view(true)
    if (view.mapping && view.placedEdges) {
      this.confirmedMapping = flipMapping(view.mapping)
      this.lockedFrame = { origin: view.origin, turn: view.turn }
      this.contradiction = null
    }
    return this.snapshot()
  }

  setCornerTube(wellInput: string, idInput: string): { ok: boolean; error?: string; snapshot: LiveRackSnapshot } {
    const well = normalizeId(wellInput)
    const id = normalizeId(idInput)
    if (!(CORNER_WELLS as readonly string[]).includes(well)) return { ok: false, error: `Invalid corner well: ${wellInput}`, snapshot: this.snapshot() }
    if (!id) return { ok: false, error: 'Missing tube ID', snapshot: this.snapshot() }
    const prev = { tubes: [...this.cornerTubes], mapping: this.confirmedMapping, locked: this.lockedFrame }
    this.cornerTubes = [...this.cornerTubes.filter(t => t.well !== well && t.id !== id), { well, id }]
    this.confirmedMapping = null
    this.lockedFrame = null
    const view = this.view(true)
    const notFound = view.orientation.not_read.some(t => t.id === id && t.well === well)
    if (!view.mapping || !view.placedEdges || notFound) {
      this.cornerTubes = prev.tubes
      this.confirmedMapping = prev.mapping
      this.lockedFrame = prev.locked
      return { ok: false, error: view.orientation.problems[0] ?? `${id} was not found at a valid corner for ${well}.`, snapshot: this.snapshot() }
    }
    this.confirmedMapping = view.mapping
    this.lockedFrame = { origin: view.origin, turn: view.turn }
    this.contradiction = null
    return { ok: true, snapshot: this.snapshot() }
  }

  snapshot(): LiveRackSnapshot {
    return buildLiveSnapshot({
      view: this.view(true),
      framesProcessed: this.framesProcessed,
      framesAligned: this.framesAligned,
      hasVotes: this.votes.size > 0,
      confirmedMapping: this.confirmedMapping,
      corroborateTarget: this.corroborateTarget,
      overlay: this.lastOverlay,
      frame: this.lastFrame,
      hint: this.lastHint,
      contradiction: this.contradiction,
      otherRackDetected: this.otherRackDetected,
      mirrored: this.mirrored,
    })
  }

  private async processFrame(
    rawFrame: GrayImage,
    opts: { recipes: readonly SquareRecipe[]; detectSide: number; fallbackSide: number; deep: boolean },
  ): Promise<LiveRackSnapshot> {
    let work = this.mirrored ? flipGrayX(rawFrame) : rawFrame
    let squares = detectSquares(work, opts.detectSide, opts.fallbackSide)
    const medSize = medianOf(squares.map(s => s.size))
    const dotX = (x: number) => (this.mirrored ? rawFrame.width - 1 - x : x)
    // Whether a square not read is a tube's (its code's texture shows), not an empty hole: as large as the tubes read,
    // or by its own size when none was.
    const tubeSize = () => medianOf(squares.filter(s => s.text && isTubeId(s.text)).map(s => s.size))
    const isTube = (sq: Square) => looksLikeDataMatrix(work, sq, tubeSize() || undefined)
    const fitTubes = () => {
      const size = tubeSize() || undefined
      return fitLattice(squares.filter(s => s !== state.rackSquare && (!s.text || isTubeId(s.text))), sq => looksLikeDataMatrix(work, sq, size))
    }
    const rawOverlay = (rackSq: Square | null) =>
      squares
        .filter(s => s === rackSq || s.text || isTube(s))
        .map(s => ({ x: dotX(s.x), y: s.y, status: (s === rackSq ? 'rack' : s.text ? 'solved' : 'unread') as OverlayDot['status'] }))

    const markOf = (sq: Square | null): Mark | null => (sq?.text ? { x: sq.x, y: sq.y, size: sq.size, text: sq.text } : null)
    const keepBoxes = (rack: Mark | null, found: Mark[] = [], known?: Map<Square, string>, isWell = isTube) => {
      const boxes = frameBoxes({ frame: rawFrame, squares, mirrored: this.mirrored, found, known, rack, isWell })
      this.lastFrame = { width: rawFrame.width, height: rawFrame.height, boxes }
    }

    const state = { rackSquare: null as Square | null, mirroredCount: 0, decodedCount: 0 }
    if (squares.length < 6) {
      keepBoxes(null)
      this.lastHint = 'closer'
      this.lastOverlay = rawOverlay(null)
      return this.snapshot()
    }

    const primaryRecipe = opts.recipes[0]
    const isFirst = this.votes.size === 0

    const decodeOne = async (sq: Square, recipes: readonly SquareRecipe[]) => {
      for (const r of recipes) {
        const hit = await decodeSquareWithRecipe(work, sq.x, sq.y, sq.size, r, this.decode)
        // A crop round a blob beside a tube can take in that tube: its code is not this square's.
        if (!hit || (isTubeId(hit.text) && Math.hypot(hit.x - sq.x, hit.y - sq.y) > sq.size)) continue
        if (RACK_ID.test(hit.text) || isTubeId(hit.text)) {
          sq.text = hit.text
          sq.isMirrored = hit.isMirrored
          state.decodedCount++
          if (hit.isMirrored) state.mirroredCount++
          if (RACK_ID.test(hit.text)) state.rackSquare ??= sq
          return true
        }
      }
      sq.text = null
      return false
    }

    let lattice: LatticeFit | null = null
    let align: FrameAlignment | { turn: number; shift: Point2D } | null = null

    if (isFirst) {
      for (const sq of squares) await decodeOne(sq, opts.recipes)
      if (!this.mirrored && state.decodedCount >= 4 && state.mirroredCount > state.decodedCount / 2) {
        this.mirrored = true
        work = flipGrayX(rawFrame)
        squares = detectSquares(work, opts.detectSide, opts.fallbackSide)
        state.rackSquare = null
        state.decodedCount = 0
        for (const sq of squares) await decodeOne(sq, opts.recipes)
      }
      lattice = fitTubes()
      if (lattice) {
        const coords = [...lattice.nodes.keys()].map(unkey)
        const spanX = Math.max(...coords.map(c => c[0])) - Math.min(...coords.map(c => c[0]))
        const spanY = Math.max(...coords.map(c => c[1])) - Math.min(...coords.map(c => c[1]))
        align = { turn: spanY > spanX ? 1 : 0, shift: [0, 0] }
      }
    } else {
      const anchors = buildAnchorMap(this.votes)
      let knownHits = 0
      for (const cluster of selectSentinelClusters(squares, 6)) {
        for (const sq of cluster) {
          await decodeOne(sq, [primaryRecipe])
          if (sq.text && anchors.has(sq.text)) knownHits++
        }
        if (state.decodedCount >= 10 && knownHits >= 5) {
          const fit = fitTubes()
          if (fit) {
            const ft = new Map<string, string>()
            for (const [k, sq] of fit.nodes) if (sq.text && isTubeId(sq.text)) ft.set(k, sq.text)
            const matched = alignFrame(ft, anchors, { minAgree: 3, requireNonCollinear: true })
            if (matched) {
              lattice = fit
              align = matched
              break
            }
          }
        }
      }
    }

    const rackSquare = state.rackSquare
    if (!lattice || !align) {
      const decodedTubes = squares.filter(s => s.text && isTubeId(s.text))
      const anchors = buildAnchorMap(this.votes)
      const shared = decodedTubes.filter(s => anchors.has(s.text!)).length
      if (!isFirst && rackSquare?.text && this.primaryRackId() && rackSquare.text !== this.primaryRackId()) this.otherRackDetected = rackSquare.text
      else if (!isFirst && decodedTubes.length >= 8 && shared === 0) this.otherRackDetected = 'unknown'
      this.lastHint = medSize < 18 ? 'closer' : 'tilt'
      this.lastOverlay = rawOverlay(rackSquare)
      keepBoxes(markOf(rackSquare))
      return this.snapshot()
    }

    if (rackSquare?.text && this.primaryRackId() && rackSquare.text !== this.primaryRackId()) {
      this.otherRackDetected = rackSquare.text
      keepBoxes(markOf(rackSquare))
      return this.snapshot()
    }

    const extraRack = rackSquare ? null : extractEdgeRackNode(lattice)
    const frameTubesOut = new Map<string, string>()
    const frameSeenOut = new Set<string>()
    const tried = new Set<Square>()
    const readNodes = async (nodes: LatticeFit['nodes'], at: FrameAlignment | { turn: number; shift: Point2D }) => {
      const refSize = tubeSize() || medSize
      for (const [k, sq] of nodes) {
        const ck = key(...move(at, unkey(k)))
        if (sq.text && isTubeId(sq.text)) {
          frameTubesOut.set(ck, sq.text)
          frameSeenOut.delete(ck)
          continue
        }
        if (this.isCorroborated(ck) || tried.has(sq)) continue
        tried.add(sq)
        if (sq.text === undefined) await decodeOne(sq, opts.recipes)
        else if (opts.recipes.length > 1) await decodeOne(sq, opts.recipes.slice(1))
        if (sq.text && isTubeId(sq.text)) {
          frameTubesOut.set(ck, sq.text)
          frameSeenOut.delete(ck)
        } else if (!sq.text && looksLikeDataMatrix(work, sq, refSize)) {
          frameSeenOut.add(ck)
        }
      }
    }
    await readNodes(lattice.nodes, align)
    // The few tubes read first are near the middle: stretched from them, the lattice can miss the rack's far corners.
    // With the rest read it is fitted again, and the squares it left out are read too.
    if (!isFirst && lattice.nodes.size < squares.length) {
      const wider = fitTubes()
      if (wider && wider.nodes.size > lattice.nodes.size) {
        const read = new Map([...wider.nodes].flatMap(([k, sq]) => (sq.text && isTubeId(sq.text) ? [[k, sq.text] as const] : [])))
        const matched = alignFrame(read, buildAnchorMap(this.votes), { minAgree: 3, requireNonCollinear: true })
        if (matched) {
          lattice = wider
          align = matched
          await readNodes(lattice.nodes, align)
        }
      }
    }

    const refSize = tubeSize() || medSize
    const side = refSize || lattice.pitch * 0.36
    const holes: Mark[] = []
    const holeRecipes = opts.deep ? DEEP_RECIPES : opts.recipes
    const missing = missingCanonicalCells(this.votes, frameTubesOut)
    const probeCells = [
      ...[...frameSeenOut].filter(ck => !frameTubesOut.has(ck)),
      ...missing.filter(ck => !frameSeenOut.has(ck)),
    ].slice(0, opts.deep ? 24 : 16)
    for (const ck of probeCells) {
      const [px, py] = apply(lattice.H, invMove(align, unkey(ck)))
      if (px < 0 || py < 0 || px >= work.width || py >= work.height) continue
      for (const r of holeRecipes) {
        const hit = await decodeSquareWithRecipe(work, px, py, side, r, this.decode)
        if (hit && isTubeId(hit.text) && Math.hypot(hit.x - px, hit.y - py) <= side) {
          holes.push({ x: hit.x, y: hit.y, size: side, text: hit.text })
          frameTubesOut.set(ck, hit.text)
          frameSeenOut.delete(ck)
          break
        }
      }
    }

    const latestRackSquare = state.rackSquare
    let detectedRack: { text: string; at: Point2D; x: number; y: number } | null = null
    if (latestRackSquare?.text) {
      detectedRack = {
        text: latestRackSquare.text,
        at: move(align, apply(invert(lattice.H), [latestRackSquare.x, latestRackSquare.y])),
        x: latestRackSquare.x,
        y: latestRackSquare.y,
      }
    } else if (extraRack?.text && RACK_ID.test(extraRack.text)) {
      detectedRack = { text: extraRack.text, at: move(align, extraRack.at), x: extraRack.x, y: extraRack.y }
    } else if (!this.hasCorroboratedRackId() || opts.deep) {
      const markerRecipes = opts.deep ? DEEP_RECIPES : [primaryRecipe, LIVE_RECIPES[1], LIVE_RECIPES[2]]
      if (extraRack) {
        for (const r of markerRecipes) {
          const hit = await decodeSquareWithRecipe(work, extraRack.x, extraRack.y, side, r, this.decode)
          if (hit && RACK_ID.test(hit.text)) {
            detectedRack = { text: hit.text, at: move(align, extraRack.at), x: extraRack.x, y: extraRack.y }
            break
          }
        }
      }
      if (!detectedRack) {
        // Check undecoded detected squares sitting ~1 pitch outside a corner of the fitted lattice
        // (excluded from lattice.nodes by the 12x8 rack-bound guard) at their exact detected centroid.
        const extCoords = [...lattice.nodes.keys()].map(unkey)
        if (extCoords.length) {
          const lo: Point2D = [Math.min(...extCoords.map(c => c[0])), Math.min(...extCoords.map(c => c[1]))]
          const hi: Point2D = [Math.max(...extCoords.map(c => c[0])), Math.max(...extCoords.map(c => c[1]))]
          const cornerSites: Point2D[] = [
            [lo[0] - 0.95, lo[1]],
            [hi[0] + 0.95, hi[1]],
            [hi[0] + 0.95, lo[1]],
            [lo[0] - 0.95, hi[1]],
            [lo[0], lo[1] - 0.95],
            [hi[0], hi[1] + 0.95],
            [hi[0], lo[1] - 0.95],
            [lo[0], hi[1] + 0.95],
          ]
          const Hi = invert(lattice.H)
          for (const sq of squares) {
            if (sq.text) continue
            const [a, b] = apply(Hi, [sq.x, sq.y])
            if (!Number.isFinite(a) || !Number.isFinite(b)) continue
            if (!cornerSites.some(([si, sj]) => Math.hypot(a - si, b - sj) <= 0.35)) continue
            for (const r of markerRecipes) {
              const hit = await decodeSquareWithRecipe(work, sq.x, sq.y, sq.size || side, r, this.decode)
              if (hit && RACK_ID.test(hit.text)) {
                detectedRack = { text: hit.text, at: move(align, [a, b]), x: sq.x, y: sq.y }
                break
              }
            }
            if (detectedRack) break
          }
        }
      }
      if (!detectedRack) detectedRack = await probeRackMarker(work, lattice, align, side, markerRecipes, this.decode)
    }
    // A square not tried because its well is settled: not one that glare hides, nor one read in this picture (`cached`).
    const known = new Map<Square, string>()
    for (const [k, sq] of lattice.nodes) {
      const ck = key(...move(align, unkey(k)))
      if (sq.text === undefined && this.isCorroborated(ck)) known.set(sq, this.votes.get(ck)!.keys().next().value!)
    }
    const rackSize = squares.find(s => s.x === detectedRack?.x && s.y === detectedRack.y)?.size ?? side
    const inWell = atWell(lattice, align, [...this.votes.keys(), ...frameTubesOut.keys()])
    keepBoxes(
      detectedRack && { x: detectedRack.x, y: detectedRack.y, size: rackSize, text: detectedRack.text },
      holes,
      known,
      sq => inWell(sq) && looksLikeDataMatrix(work, sq, refSize),
    )
    if (detectedRack && this.primaryRackId() && detectedRack.text !== this.primaryRackId()) {
      this.otherRackDetected = detectedRack.text
      return this.snapshot()
    }

    this.framesAligned++
    this.otherRackDetected = null
    for (const [ck, id] of frameTubesOut) {
      let m = this.votes.get(ck)
      if (!m) this.votes.set(ck, (m = new Map()))
      m.set(id, (m.get(id) ?? 0) + 1)
    }
    for (const ck of frameSeenOut) this.seen.add(ck)
    if (detectedRack) {
      const prev = this.rackReads.get(detectedRack.text)
      if (prev) prev.frames++
      else this.rackReads.set(detectedRack.text, { frames: 1, at: detectedRack.at })
    }
    if (this.confirmedMapping) {
      const check = this.view(false)
      if (check.mapping && check.mapping !== this.confirmedMapping && check.orientation.basis.some(b => b !== 'tube_sequence' && b !== 'rack_code_default')) {
        this.contradiction = `New evidence suggests ${check.mapping} instead of confirmed ${this.confirmedMapping}.`
      }
    }

    const overlay: OverlayDot[] = [...lattice.nodes].flatMap(([k, sq]) => {
      const solved = this.votes.has(key(...move(align!, unkey(k))))
      if (!solved && !looksLikeDataMatrix(work, sq, refSize)) return []
      return [{ x: dotX(sq.x), y: sq.y, status: solved ? 'solved' : 'unread' }]
    })
    // Of the tubes in the picture, not of its squares: empty holes and the rack's code are not left to read.
    this.lastHint = medSize < 18 ? 'closer' : overlay.filter(o => o.status === 'solved').length < overlay.length * 0.5 ? 'tilt' : 'ok'
    if (detectedRack) overlay.push({ x: dotX(detectedRack.x), y: detectedRack.y, status: 'rack' })
    this.lastOverlay = overlay
    return this.snapshot()
  }

  private isCorroborated(ck: string): boolean {
    const m = this.votes.get(ck)
    return !!m && m.size === 1 && (m.values().next().value ?? 0) >= this.corroborateTarget
  }

  private primaryRackId(): string | null {
    return [...this.rackReads].sort((a, b) => b[1].frames - a[1].frames)[0]?.[0] ?? null
  }

  private hasCorroboratedRackId(): boolean {
    const top = [...this.rackReads].sort((a, b) => b[1].frames - a[1].frames)[0]
    return !!top && top[1].frames >= this.corroborateTarget
  }

  private view(useConfirmed: boolean) {
    return resolveLiveView({
      votes: this.votes,
      seen: this.seen,
      rackReads: this.rackReads,
      cornerTubes: this.cornerTubes,
      defaultCodeAt: this.defaultCodeAt,
      confirmedMapping: this.confirmedMapping,
      lockedFrame: this.lockedFrame,
      useConfirmed,
    })
  }
}
