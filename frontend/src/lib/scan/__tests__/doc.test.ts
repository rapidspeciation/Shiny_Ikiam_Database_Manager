import { describe, expect, it, vi } from 'vitest'
import { flipMapping, turnedWell, WELLS, wellOf } from '../../rack/index.ts'
import type { Mapping } from '../../rack/index.ts'
import { applyCommand, applyLive, convertListToRack, findTube, keyed, newScan, repeatedTubes, scanOneTube, sectionCounts, undo } from '../doc.ts'
import { isElsewhere, scanRows, scanTsv } from '../export.ts'
import { appendTube, newList } from '../listEdit.ts'
import type { LiveRackSnapshot } from '../live.ts'
import { applyLiveRackSnapshot } from '../liveMerge.ts'
import { createTubeLookup } from '../lookup.ts'
import { clearWell, confirmOrientation, editWellId, flipOrientation, insertAndShiftWell, looksTurned, markUnseenEmpty, markWellEmpty, moveOrSwapWell, newRack, nextWell, orderedWells, removeAndShiftWell, setCornerAnchor, setFillOrder, setNextWell, settleWell } from '../rackEdit.ts'
import { SCAN_ID, makeScanId } from '../types.ts'
import type { ListSection, RackSection, ScanCommand, ScanRecord } from '../types.ts'

// A path in a variable: the server module has no types (plain JavaScript).
const server = new URL('../../../../../server/scans.mjs', import.meta.url).href
const { cleanDoc } = (await import(server)) as { cleanDoc: (doc: unknown) => { sections: { cells: RackSection['cells']; items: unknown }[] } }

const tube = (n: number) => `FS${50849000 + n}`
const TRUE_WELLS = Object.fromEntries(orderedWells('columns').map((w, k) => [w, tube(k)]))
/** What the camera gives of the test rack, seen `turned` half way round, some wells only, placed or not. */
function snapshot({ wells = [...WELLS], mapping = 'm1' as Mapping | null, turned = false, rackId = null as string | null, code = false, votes = 2, shift = [0, 0], over = {} as Partial<LiveRackSnapshot> } = {}): LiveRackSnapshot {
  const seenAs: Mapping = turned ? 'm2' : 'm1'
  const cells: LiveRackSnapshot['cells'] = {}
  for (let c = 0; c < 12; c++)
    for (let r = 0; r < 8; r++) {
      const well = wellOf(seenAs, c, r)
      if (!wells.includes(well)) continue
      cells[mapping ? wellOf(mapping, c, r) : `${c - shift[0]!},${r - shift[1]!}`] = { id: TRUE_WELLS[well]!, votes, corroborated: votes > 1, seen: true }
    }
  const codeCorner: [number, number] | null = code ? (turned ? [11, 7] : [0, 0]) : null
  return {
    framesProcessed: 1, framesAligned: 1, latticeFitted: true, placement: !mapping ? 'relative' : code && /^F[KHE]/.test(rackId ?? '') ? 'confirmed' : 'assumed', mapping, rackId, codeCorner,
    codeBeside: mapping && codeCorner ? wellOf(mapping, ...codeCorner) : null, codeOptions: [], wells: {}, cells, solvedCount: Object.keys(cells).length,
    corroboratedCount: 0, missingWells: [], conflicts: [], duplicateIds: [], overlay: [],
    frameWidth: 0,
    frameHeight: 0,
    frameBoxes: [], hint: 'ok', contradiction: null, otherRackDetected: null,
    checkedByIds: false, mirrored: false, frameCells: {}, seenCells: [], ...over,
  }
}
const ids = (s: RackSection) => Object.fromEntries(Object.entries(s.cells).filter(([, c]) => c.id).map(([k, c]) => [k, c.id]))
/** A rack filled one by one with the first n tubes. */
const filled = (n: number, order: 'columns' | 'rows' = 'columns') => {
  let s = newRack(order)
  for (let k = 0; k < n; k++) s = scanOneTube(s, tube(k), 'side').section as RackSection
  return s
}

describe('scan IDs', () => {
  it('are speakable and as the server takes them', () => {
    for (let k = 0; k < 200; k++) expect(makeScanId()).toMatch(SCAN_ID)
  })
})

describe('one tube at a time', () => {
  it('fills by columns, or by rows, and its wells are known', () => {
    expect(ids(filled(9))).toMatchObject({ A1: tube(0), H1: tube(7), A2: tube(8) })
    expect(filled(9).orientation).toBe('confirmed')
    expect(ids(filled(13, 'rows'))).toMatchObject({ A1: tube(0), A12: tube(11), B1: tube(12) })
    expect(nextWell(setFillOrder(filled(1), 'rows'))).toBe('B1')
  })
  it('skips wells that are taken or empty, and says where a repeated tube is', () => {
    let s = markWellEmpty(filled(1), 'B1').section
    expect(nextWell(s)).toBe('C1')
    s = scanOneTube(s, tube(1), 'bottom').section as RackSection
    expect(s.cells.C1).toEqual({ id: tube(1), by: 'bottom', locked: true })
    const again = scanOneTube(s, tube(0).toLowerCase(), 'side')
    expect(again).toEqual({ section: s, ok: false, problem: 'duplicate', at: 'A1' })
    expect(scanOneTube(s, 'FK00274230', 'side').problem).toBe('rackCode')
    expect(scanOneTube(s, 'X1', 'typed').problem).toBe('invalid')
  })
  it('goes on from the well chosen, then back to the gaps, until it is full', () => {
    let s = setNextWell(filled(1), 'H12').section
    s = scanOneTube(s, tube(50), 'side').section as RackSection
    expect(s.cells.H12!.id).toBe(tube(50))
    expect(nextWell(s)).toBe('B1')
    expect(scanOneTube(filled(96), tube(200), 'side').problem).toBe('full')
  })
  it('starts with an empty well as with a tube: A1 is where the person sees it, whatever name the grid gave it', () => {
    for (const [order, second] of [['columns', 'B1'], ['rows', 'A2']] as const)
      for (const at of ['A1', '0,0']) {
        const s = markWellEmpty(newRack(order), at).section
        expect(s.cells.A1).toEqual({ id: null, empty: true, locked: true })
        expect(nextWell(s)).toBe(second)
        const placed = scanOneTube(s, tube(1), 'side')
        expect(placed).toMatchObject({ ok: true, at: second })
        expect(sectionCounts(placed.section)).toMatchObject({ tubes: 1, empty: 1, missing: 94 })
      }
    expect(editWellId(newRack(), '11,7', tube(1)).section.cells.H12!.id).toBe(tube(1))
    // Refused: still untouched.
    const rack = newRack()
    expect(editWellId(rack, '0,0', 'X1').section).toBe(rack)
  })
  it('waits for A1 in a rack the camera saw without its code', () => {
    const s = applyLiveRackSnapshot(newRack(), snapshot({ mapping: null })).section
    expect(scanOneTube(s, tube(300), 'side').problem).toBe('needsOrientation')
    expect(nextWell(s)).toBeNull()
  })
})

describe('mistakes put right', () => {
  it('moves to an open well and swaps with a taken one', () => {
    const s = filled(3)
    expect(ids(moveOrSwapWell(s, 'B1', 'D5').section)).toEqual({ A1: tube(0), C1: tube(2), D5: tube(1) })
    expect(ids(moveOrSwapWell(s, 'A1', 'C1').section)).toEqual({ A1: tube(2), B1: tube(1), C1: tube(0) })
    expect(moveOrSwapWell(s, 'E1', 'A1').ok).toBe(false)
  })
  it('a skipped tube: room is made and the next tube goes there, then the filling goes on after the last one', () => {
    let s = insertAndShiftWell(filled(9), 'C1').section
    expect(ids(s)).toMatchObject({ B1: tube(1), D1: tube(2), A2: tube(7), B2: tube(8) })
    expect(s.cells.C1).toBeUndefined()
    expect(nextWell(s)).toBe('C1')
    s = scanOneTube(s, tube(60), 'side').section as RackSection
    expect(s.cells.C1!.id).toBe(tube(60))
    expect(nextWell(s)).toBe('C2')
    expect(insertAndShiftWell(filled(96), 'A1').problem).toBe('full')
    expect(ids(insertAndShiftWell(filled(2), 'A1', tube(9)).section)).toEqual({ A1: tube(9), B1: tube(0), C1: tube(1) })
  })
  it('the shift stops at the first open well, and removing undoes inserting', () => {
    const s = clearWell(filled(6), 'D1').section
    expect(ids(insertAndShiftWell(s, 'B1').section)).toEqual({ A1: tube(0), C1: tube(1), D1: tube(2), E1: tube(4), F1: tube(5) })
    const after = removeAndShiftWell(insertAndShiftWell(filled(9), 'C1', tube(60)).section, 'C1').section
    expect(ids(after)).toEqual(ids(filled(9)))
    expect(nextWell(after)).toBe('B2')
  })
  it('a conflict goes with its tube when it is moved, swapped or shifted, until the person settles it', () => {
    const s: RackSection = { ...filled(3), cells: { ...filled(3).cells, B1: { id: tube(1), by: 'rack', rivals: [tube(70)] } } }
    const conflict = { id: tube(1), locked: true, rivals: [tube(70)] }
    expect(moveOrSwapWell(s, 'B1', 'D5').section.cells.D5).toMatchObject(conflict)
    const swapped = moveOrSwapWell(s, 'A1', 'B1').section
    expect(swapped.cells.A1).toMatchObject(conflict)
    expect(swapped.cells.B1!.rivals).toBeUndefined()
    const shifted = insertAndShiftWell(s, 'A1').section
    expect(shifted.cells.C1).toMatchObject(conflict)
    expect(removeAndShiftWell(s, 'A1').section.cells.A1).toMatchObject(conflict)
    expect(sectionCounts(shifted).conflicts).toBe(1)
    expect(settleWell(shifted, 'C1', tube(1)).section.cells.C1).toEqual({ id: tube(1), by: 'rack', locked: true, not: [tube(70)] })
    expect(clearWell(shifted, 'C1').section.cells.C1!.rivals).toBeUndefined()
  })
  it('empties, edits and the open wells marked together', () => {
    const s = filled(2)
    expect(editWellId(s, 'B1', tube(0))).toMatchObject({ ok: false, problem: 'duplicate', at: 'A1' })
    expect(editWellId(s, 'B1', tube(70)).section.cells.B1).toEqual({ id: tube(70), by: 'typed', locked: true, not: [tube(1)] })
    const rest = markUnseenEmpty(s, [...WELLS])
    expect(sectionCounts(rest)).toEqual({ tubes: 2, empty: 94, missing: 0, conflicts: 0 })
    expect(rest.cells.A1!.id).toBe(tube(0))
  })
})

describe('the camera over a rack', () => {
  it('relative until the code is seen; then a FluidX rack is confirmed, any other probable until the person confirms it', () => {
    let s = applyLiveRackSnapshot(newRack(), snapshot({ mapping: null })).section
    expect(s.orientation).toBe('relative')
    expect(Object.keys(s.cells).every(k => /^\d+,\d$/.test(k))).toBe(true)
    const sanger = applyLiveRackSnapshot(s, snapshot({ rackId: 'SA00274230', code: true })).section
    expect(sanger).toMatchObject({ orientation: 'assumed', codeSeen: true, codeBeside: 'A12', rackId: 'SA00274230' })
    expect(sanger.byCode).toBeUndefined()
    expect(confirmOrientation(sanger).orientation).toBe('confirmed')
    s = applyLiveRackSnapshot(s, snapshot({ rackId: 'FK00274230', code: true })).section
    expect(s).toMatchObject({ orientation: 'confirmed', byCode: true, codeSeen: true, codeBeside: 'A12', rackId: 'FK00274230' })
    expect(ids(s)).toEqual(TRUE_WELLS)
    expect(applyLiveRackSnapshot(s, snapshot({ rackId: 'FK00274230', code: true }))).toMatchObject({ changed: false, contradiction: null })
  })
  it('a FluidX rack with its code at H12 is confirmed there, turns to A1, and stays as the person turned it', () => {
    // The camera holds it with the code at the bottom left of the picture.
    const h12 = snapshot({ rackId: 'FH00274230', code: true, over: { codeCorner: [0, 7], codeBeside: 'H12' } })
    const s = applyLiveRackSnapshot(newRack(), h12).section
    expect(s).toMatchObject({ orientation: 'confirmed', codeBeside: 'H12' })
    expect(ids(s)).toEqual(TRUE_WELLS)
    const turned = flipOrientation(s)
    expect(turned).toMatchObject({ orientation: 'confirmed', codeBeside: 'A1' })
    expect(turned.byCode).toBeUndefined()
    expect(applyLiveRackSnapshot(turned, h12)).toMatchObject({ changed: false, contradiction: null })
    // Placed by hand first, two tubes: the code at H12 is where such a rack has it, at A1 it is not.
    expect(applyLiveRackSnapshot(filled(2), h12)).toMatchObject({ contradiction: null, section: { orientation: 'confirmed', codeBeside: 'H12' } })
    expect(applyLiveRackSnapshot(flipOrientation(filled(2)), h12).contradiction).toBe('A1')
  })
  it('probable from its first tubes, a FluidX rack is confirmed once its code is certain, not over the person', () => {
    const early = snapshot({ rackId: 'FK00274230', code: true, wells: ['A12', 'B12'], over: { placement: 'assumed' } })
    const sure = snapshot({ rackId: 'FK00274230', code: true })
    const s = applyLiveRackSnapshot(newRack(), early).section
    expect(s.orientation).toBe('assumed')
    expect(applyLiveRackSnapshot(s, sure).section).toMatchObject({ orientation: 'confirmed', byCode: true, codeBeside: 'A12' })
    // Turned meanwhile, or a well set by the person: theirs to confirm.
    expect(applyLiveRackSnapshot(flipOrientation(s), sure).section).toMatchObject({ orientation: 'assumed', codeBeside: 'H1' })
    expect(applyLiveRackSnapshot(editWellId(s, 'C1', tube(700)).section, sure).section.orientation).toBe('assumed')
  })
  it('tubes read later in sequence the other way put a rack confirmed by its code in doubt; one the person turned is left', () => {
    const opposite = (wells: readonly string[]) => {
      const snap = snapshot({ rackId: 'FK00274230', code: true, wells: [...wells] })
      for (const [w, c] of Object.entries(snap.cells)) c.id = TRUE_WELLS[turnedWell(w)]!
      return snap
    }
    const first = applyLiveRackSnapshot(newRack(), opposite(['A1', 'B1', 'C1'])).section
    expect(first).toMatchObject({ orientation: 'confirmed', codeBeside: 'A12' })
    // The reader may be a new one that has not seen the rest: the section's own tubes decide.
    const doubt = applyLiveRackSnapshot(first, opposite(WELLS)).section
    expect(doubt).toMatchObject({ orientation: 'assumed', codeBeside: 'A12' })
    expect(looksTurned(doubt)).toBe(true)
    expect(applyLiveRackSnapshot(doubt, opposite(WELLS)).changed).toBe(false)
    const sure = confirmOrientation(doubt)
    expect(applyLiveRackSnapshot(sure, opposite(WELLS)).section.orientation).toBe('confirmed')
    expect(applyLiveRackSnapshot(flipOrientation(first), opposite(WELLS)).section).toMatchObject({ orientation: 'confirmed', codeBeside: 'H1' })
  })
  it('a relative rack keeps its tubes as the picture grows on every side', () => {
    const left = WELLS.filter(w => Number(w.slice(1)) > 4)
    let s = applyLiveRackSnapshot(newRack(), snapshot({ mapping: null, wells: left })).section
    expect(sectionCounts(s).tubes).toBe(64)
    // A new worker, its own origin: only the other end of the rack in view.
    const right = WELLS.filter(w => Number(w.slice(1)) <= 8)
    s = applyLiveRackSnapshot(s, snapshot({ mapping: null, wells: right, shift: [4, 0] })).section
    expect(sectionCounts(s).tubes).toBe(96)
    expect(new Set(Object.values(ids(s))).size).toBe(96)
    expect(ids(applyLiveRackSnapshot(s, snapshot()).section)).toEqual(TRUE_WELLS)
  })
  it('never changes what the person set, and shows what it reads instead beside it', () => {
    let s = applyLiveRackSnapshot(newRack(), snapshot()).section
    s = editWellId(s, 'A1', tube(500)).section
    s = markWellEmpty(s, 'B1').section
    s = clearWell(s, 'C1').section
    s = moveOrSwapWell(clearWell(s, 'D1').section, 'E1', 'D1').section
    const merge = applyLiveRackSnapshot(s, snapshot())
    expect(merge.changed).toBe(false)
    // The well read otherwise now, twice: the person's tube stays, with the other beside it.
    const other = snapshot()
    other.cells.A1!.id = tube(501)
    const disputed = applyLiveRackSnapshot(s, other).section
    expect(disputed.cells.A1).toMatchObject({ id: tube(500), locked: true, rivals: [tube(501)] })
    const settled = settleWell(disputed, 'A1', tube(500)).section
    expect(settled.cells.A1).toMatchObject({ id: tube(500), not: expect.arrayContaining([tube(501)]) })
    expect(applyLiveRackSnapshot(settled, other).changed).toBe(false)
  })
  it('a rack turned or confirmed stays so, whatever way the reader holds it', () => {
    const s = confirmOrientation(applyLiveRackSnapshot(newRack(), snapshot({ rackId: 'FK00274230', code: true })).section)
    // The same rack, the phone turned round, by a reader that assumes the other mirror.
    const merge = applyLiveRackSnapshot(s, snapshot({ mapping: 'm1', turned: true, code: true, rackId: 'FK00274230' }))
    expect(merge).toMatchObject({ changed: false, contradiction: null })
    const flipped = flipOrientation(s)
    expect(applyLiveRackSnapshot(flipped, snapshot({ rackId: 'FK00274230', code: true }))).toMatchObject({ changed: false, contradiction: null })
  })
  it('tubes placed one by one settle the orientation; the code at another corner is told, never turned', () => {
    const merge = applyLiveRackSnapshot(filled(3), snapshot({ mapping: null, turned: true }))
    expect(ids(merge.section)).toEqual(TRUE_WELLS)
    const wrong = applyLiveRackSnapshot(flipOrientation(filled(3)), snapshot({ code: true }))
    expect(wrong.contradiction).toBe('H1')
    expect(wrong.section.cells.H12!.id).toBe(tube(0))
    expect(wrong.section).toMatchObject({ orientation: 'confirmed', codeBeside: 'H1' })
  })
  it('one tube filled by hand and a FluidX code that agree place the rack; without that agreement it is probable until confirmed', () => {
    const seen = snapshot({ rackId: 'FK00274230', code: true })
    const emptyFirst = markWellEmpty(newRack(), 'A1').section
    const from = (s: RackSection, snap: LiveRackSnapshot) => applyLiveRackSnapshot(s, snap).section
    expect(emptyFirst.orientation).toBe('confirmed')
    expect(from(emptyFirst, seen)).toMatchObject({ orientation: 'assumed', codeBeside: 'A12' })
    expect(from(emptyFirst, seen).cells.A1).toMatchObject({ empty: true, rivals: [tube(0)] })
    const one = from(filled(1), seen)
    expect(one).toMatchObject({ orientation: 'confirmed', byCode: true, codeBeside: 'A12' })
    expect(ids(one)).toEqual(TRUE_WELLS)
    // With another maker's code, read again and again, it stays probable; only the person confirms it.
    const sanger = snapshot({ rackId: 'SA00274230', code: true })
    const probable = from(filled(1), sanger)
    expect(probable.orientation).toBe('assumed')
    expect(from(probable, sanger).orientation).toBe('assumed')
    expect(from(confirmOrientation(probable), sanger).orientation).toBe('confirmed')
    // The tube the person put in A1 is read in B1: it stays where they put it, and the rack is asked about.
    const moved = snapshot({ rackId: 'FK00274230', code: true })
    moved.cells.A1!.id = tube(1)
    moved.cells.B1!.id = tube(0)
    const against = from(filled(1), moved)
    expect(against.orientation).toBe('assumed')
    expect(from(against, moved).orientation).toBe('assumed')
    expect(against.cells.A1).toMatchObject({ id: tube(0), locked: true, rivals: [tube(1)] })
    // The code beside H1 in fact: the one tube tells the likelier way, still to confirm.
    const other = from(filled(1), snapshot({ rackId: 'FK00274230', turned: true, over: { placement: 'confirmed', codeCorner: [0, 0], codeBeside: 'A12' } }))
    expect(other).toMatchObject({ orientation: 'assumed', codeBeside: 'H1' })
    expect(ids(other)).toEqual(TRUE_WELLS)
    // Several by hand, none of them read by the camera: nothing agrees.
    const apart = from(filled(3), snapshot({ rackId: 'FK00274230', code: true, wells: WELLS.slice(40, 46) }))
    expect(apart.orientation).toBe('assumed')
    // Two that agree prove it.
    expect(from(filled(2), seen)).toMatchObject({ orientation: 'confirmed', codeSeen: true })
  })
  it('two tubes typed one column off do not shift the rack its code places: it is asked about', () => {
    const [one, two] = ['FS00000001', 'FS00000002']
    const typed = editWellId(editWellId(newRack(), 'A1', one).section, 'B1', two).section
    const snap = snapshot({ rackId: 'FK12345678', code: true, wells: ['A2', 'B2', 'C2', 'A1', 'A12'] })
    snap.cells.A2!.id = one
    snap.cells.B2!.id = two
    const merge = applyLiveRackSnapshot(typed, snap)
    expect(merge.section).toMatchObject({ orientation: 'assumed', codeSeen: true, codeBeside: 'A12' })
    expect(merge.section.byCode).toBeUndefined()
    // What the person typed stays, with the tube read there beside it; the others are where the camera has them.
    expect(merge.section.cells.A1).toMatchObject({ id: one, locked: true, rivals: [TRUE_WELLS.A1] })
    expect(ids(merge.section)).toEqual({ A1: one, B1: two, C2: TRUE_WELLS.C2, A12: TRUE_WELLS.A12 })
    expect(applyLiveRackSnapshot(merge.section, snap).section.orientation).toBe('assumed')
  })
  it('a rack the person turned goes on turned with a new reader that sees only new tubes', () => {
    const first = applyLiveRackSnapshot(newRack(), snapshot({ rackId: 'FK00274230', code: true, wells: ['A1', 'B1', 'A12', 'B12'] })).section
    const turned = flipOrientation(first)
    const merge = applyLiveRackSnapshot(turned, snapshot({ rackId: 'FK00274230', code: true, wells: ['D1', 'D12'] }))
    expect(merge).toMatchObject({ contradiction: null, section: { orientation: 'confirmed', codeBeside: 'H1' } })
    expect([...merge.added].sort()).toEqual(['E1', 'E12'])
    expect(ids(merge.section)).toEqual({ ...ids(turned), E12: TRUE_WELLS.D1, E1: TRUE_WELLS.D12 })
    // Not turned: as the camera has them.
    expect(applyLiveRackSnapshot(first, snapshot({ rackId: 'FK00274230', code: true, wells: ['D1', 'D12'] })).added.sort()).toEqual(['D1', 'D12'])
  })
  it('of several tubes by hand, one that agrees with the code is not enough: the others may be in the wrong well', () => {
    // C1's tube typed in B1, which is empty.
    const typed = editWellId(editWellId(newRack(), 'A1', TRUE_WELLS.A1!).section, 'B1', TRUE_WELLS.C1!).section
    const seen = (...without: string[]) => snapshot({ rackId: 'FK00274230', code: true, wells: WELLS.filter(w => !without.includes(w)) })
    const first = applyLiveRackSnapshot(typed, seen('B1', 'C1')).section
    expect(first).toMatchObject({ orientation: 'assumed', codeBeside: 'A12' })
    expect(first.byCode).toBeUndefined()
    expect(applyLiveRackSnapshot(first, seen('B1')).section.orientation).toBe('assumed')
    expect(applyLiveRackSnapshot(typed, seen('B1')).section.orientation).toBe('assumed')
  })
  it('a conflict stays when the camera then reads one of its tubes only', () => {
    const both = snapshot()
    both.cells.A1!.rivals = [tube(800)]
    const s = applyLiveRackSnapshot(newRack(), both).section
    expect(applyLiveRackSnapshot(s, snapshot()).section.cells.A1).toMatchObject({ id: tube(0), rivals: [tube(800)] })
    // The person put that other tube in its own well: nothing is left to settle.
    const moved = editWellId(clearWell(s, 'H12').section, 'H12', tube(800)).section
    expect(applyLiveRackSnapshot(moved, snapshot()).section.cells.A1!.rivals).toBeUndefined()
  })
  it('another rack is never merged', () => {
    const s = applyLiveRackSnapshot(newRack(), snapshot({ rackId: 'FK00274230' })).section
    expect(applyLiveRackSnapshot(s, snapshot({ rackId: 'FK00000001' }))).toMatchObject({ changed: false, otherRack: 'FK00000001' })
    expect(applyLiveRackSnapshot(s, snapshot({ over: { otherRackDetected: 'unknown' } })).section).toBe(s)
    const strange = snapshot()
    for (const c of Object.values(strange.cells)) c.id = c.id!.replace('FS5', 'FS7')
    expect(applyLiveRackSnapshot(s, strange)).toMatchObject({ changed: false, otherRack: 'unknown' })
  })
  it('squares seen and not read are given, not filled', () => {
    const snap = snapshot({ wells: WELLS.filter(w => w !== 'A1') })
    snap.cells.A1 = { id: null, votes: 0, corroborated: false, seen: true }
    const merge = applyLiveRackSnapshot(newRack(), snap)
    expect(merge.seen).toEqual(['A1'])
    expect(merge.section.cells.A1).toBeUndefined()
  })
})

describe('orientation', () => {
  it('turning moves every well with what it holds, the next one and the code; twice is where it was', () => {
    let s = applyLiveRackSnapshot(newRack(), snapshot({ rackId: 'FK00274230', code: true, wells: WELLS.slice(0, 40) })).section
    s = setNextWell(markWellEmpty(editWellId(s, 'H3', tube(700)).section, 'G2').section, 'H5').section
    const turned = flipOrientation(s)
    expect(turned).toMatchObject({ codeBeside: 'H1', next: turnedWell('H5') })
    expect(turned.cells[turnedWell('G2')]).toEqual(s.cells.G2)
    expect(turned.cells[turnedWell('H3')]).toEqual(s.cells.H3)
    // Turned by the person: no longer the code's word.
    const { byCode, ...same } = s
    expect(byCode).toBe(true)
    expect(flipOrientation(turned)).toEqual(same)
    expect(flipOrientation({ ...s, codeBeside: 'A1' }).codeBeside).toBe('H12')
    expect(flipMapping('m1')).toBe('m2')
  })
  it('a corner tube settles a rack without its code; one that cannot be there is refused', () => {
    const s = applyLiveRackSnapshot(newRack(), snapshot({ mapping: null })).section
    const set = setCornerAnchor(s, 'A1', TRUE_WELLS.A1!)
    expect(set.section.orientation).toBe('confirmed')
    expect(ids(set.section)).toEqual(TRUE_WELLS)
    expect(ids(setCornerAnchor(s, 'H12', TRUE_WELLS.A1!).section)).toEqual(ids(flipOrientation(set.section)))
    // The camera sees a mirror of the rack: A1 cannot be where A12 is.
    expect(setCornerAnchor(s, 'A12', TRUE_WELLS.A1!)).toMatchObject({ ok: false, problem: 'notCorner' })
    expect(setCornerAnchor(s, 'A1', TRUE_WELLS.C5!).ok).toBe(false)
  })
})

describe('lists', () => {
  const list = (n: number) => Array.from({ length: n }).reduce<ListSection>((s, _, k) => appendTube(s, tube(k), 'side').section, newList())
  const order = (s: ListSection) => s.items.map(i => ('id' in i ? i.id : `— ${i.divider}`))
  it('336 tubes, each once, in order', () => {
    const s = list(336)
    expect(sectionCounts(s).tubes).toBe(336)
    expect(appendTube(s, tube(200), 'bottom')).toMatchObject({ ok: false, problem: 'duplicate', at: 200 })
  })
  it('moved, inserted, edited, removed and divided', () => {
    let scan: ScanRecord = newScan(list(4))
    const run = (c: ScanCommand) => (scan = applyCommand(scan, c).scan)
    run({ type: 'moveItem', from: 3, to: 0 })
    run({ type: 'insertItem', index: 1, id: tube(9), by: 'typed' })
    run({ type: 'editItem', index: 2, id: tube(8) })
    run({ type: 'removeItem', index: 3 })
    run({ type: 'divider', label: ' FK00274230 ' })
    expect(order(scan.doc.sections[0] as ListSection)).toEqual([tube(3), tube(9), tube(8), tube(2), '— FK00274230'])
    expect(applyCommand(scan, { type: 'divider', label: 'FK00274230' }).ok).toBe(false)
  })
  it('becomes racks, a new one at each line and after 96', () => {
    let s = list(100)
    s = { ...s, items: [...s.items, { divider: 'FK00000002' }, { id: tube(900) }] }
    const racks = convertListToRack({ sections: [s] }, 0, 'columns').sections as RackSection[]
    expect(racks.map(r => [r.rackId, sectionCounts(r).tubes])).toEqual([[null, 96], [null, 4], ['FK00000002', 1]])
    expect(racks[0]!.cells.B1!.id).toBe(tube(1))
  })
})

describe('the scan', () => {
  it('takes back each step, with the cells, the order and the next well; the camera’s burst is one', () => {
    let scan = newScan(newRack())
    const start = scan.doc
    for (const c of [
      { type: 'tube', id: tube(0), by: 'side' },
      { type: 'order', order: 'rows' },
      { type: 'next', well: 'D4' },
      { type: 'tube', id: tube(1), by: 'side' },
    ] as ScanCommand[]) scan = applyCommand(scan, c).scan
    const before = scan
    scan = applyLive(scan, snapshot({ wells: WELLS.slice(0, 30), mapping: 'm1' }))!.scan
    scan = applyLive(scan, snapshot({ wells: WELLS.slice(0, 60), mapping: 'm1' }))!.scan
    expect(scan.undo).toHaveLength(before.undo.length + 1)
    scan = undo(scan)
    expect(scan.doc.sections).toEqual(before.doc.sections)
    scan = undo(scan)
    expect(nextWell(scan.doc.sections[0] as RackSection)).toBe('D4')
    scan = undo(undo(undo(scan)))
    expect(scan.doc).toEqual(start)
    expect(undo(scan)).toBe(scan)
  })
  it('keeps the last 100 steps', () => {
    let scan = newScan(newList())
    for (let k = 0; k < 130; k++) scan = applyCommand(scan, { type: 'tube', id: tube(k), by: 'side' }).scan
    expect(scan.undo).toHaveLength(100)
  })
  it('a tube is once in the whole scan, and one the camera saw in two racks is told', () => {
    let scan = applyCommand(newScan(filled(2)), { type: 'addList' }).scan
    expect(applyCommand(scan, { type: 'tube', id: tube(1), by: 'side' })).toMatchObject({ ok: false, problem: 'duplicate', section: 0, at: 'B1' })
    expect(findTube(scan.doc, tube(9))).toBeNull()
    scan = applyCommand(scan, { type: 'addRack' }).scan
    scan = applyLive(scan, snapshot())!.scan
    expect([...repeatedTubes(scan.doc)].sort()).toEqual([tube(0), tube(1)])
  })
  it('«+ Rack» with the last one still in view: nothing of it goes into the new section', () => {
    const only = (rackId: string | null, over: Partial<LiveRackSnapshot> = {}) => snapshot({ rackId, code: !!rackId, over })
    let scan = applyLive(newScan(newRack()), only('FK00274230'))!.scan
    scan = applyCommand(scan, { type: 'addRack' }).scan
    // By its code, or by its tubes while the code is not seen.
    for (const again of [only('FK00274230'), only(null)]) {
      const out = applyLive(scan, again)!
      expect(out.scan).toBe(scan)
      expect(out.merge).toMatchObject({ changed: false, ownedBy: 0 })
    }
    // Another rack's code decides, also when some tubes were moved to it.
    const next = applyLive(scan, only('FK00000002'))!
    expect(next.merge.ownedBy).toBeUndefined()
    expect(sectionCounts(next.scan.doc.sections[1]!).tubes).toBe(96)
    // Two tubes in common are not a rack, nor is a list.
    expect(applyLive(applyCommand(newScan(filled(2)), { type: 'addRack' }).scan, only(null))!.merge.added).toHaveLength(96)
  })
  it('each section has its own key: one that takes a removed one’s place is still another', () => {
    let scan = applyCommand(newScan(newRack()), { type: 'addRack' }).scan
    const [a, b] = scan.doc.sections.map(s => s.key)
    expect(a && b && a !== b).toBe(true)
    scan = applyCommand({ ...scan, active: 0 }, { type: 'removeSection', section: 0 }).scan
    expect([scan.active, scan.doc.sections[0]!.key]).toEqual([0, b])
    scan = applyCommand(scan, { type: 'tube', id: tube(1), by: 'side' }).scan
    expect(scan.doc.sections[0]!.key).toBe(b)
    const old = { ...scan, doc: { sections: [{ ...newRack(), key: undefined }, newList()] } }
    expect(keyed(old).doc.sections.every(s => s.key)).toBe(true)
    expect(keyed(scan)).toBe(scan)
  })
  it('is what the server takes, in every state', () => {
    const relative = applyLiveRackSnapshot(newRack(), snapshot({ mapping: null, wells: WELLS.slice(3, 50) })).section
    const disputed = snapshot({ rackId: 'FK00274230', code: true })
    disputed.cells.A1!.rivals = [tube(800)]
    const placed = markWellEmpty(clearWell(applyLiveRackSnapshot(newRack(), disputed).section, 'B2').section, 'C3').section
    const list: ListSection = { kind: 'list', items: [{ id: tube(1), by: 'side', at: '2026-12-22T10:00:00.000Z' }, { divider: 'FK00000002' }] }
    const out = cleanDoc({ sections: [relative, placed, flipOrientation(placed), list] })
    expect(out.sections[1]).toMatchObject({ rackId: 'FK00274230', orientation: 'confirmed', byCode: true, codeBeside: 'A12' })
    expect(out.sections[2]).toMatchObject({ codeBeside: 'H1' })
    expect(out.sections[1].cells.A1.rivals).toEqual([tube(800)])
    expect(out.sections[1].cells.C3).toMatchObject({ empty: true })
    expect(Object.keys(out.sections[0].cells)).toHaveLength(47)
    expect(out.sections[3].items).toEqual(list.items)
  })
})

describe('the table', () => {
  it('racks in their order, lists as they are, and what is not certain said', () => {
    const rack = { ...setFillOrder(filled(9), 'rows'), rackId: 'FK00274230' }
    expect(scanRows({ sections: [rack] }).slice(0, 3).map(r => r.well)).toEqual(['A1', 'A2', 'B1'])
    const assumed: RackSection = { ...rack, orientation: 'assumed' }
    const lookup = new Map([[tube(0), { status: 'found' as const, rows: [{ sheet: '', row: 2, cam_id: 'CAM1', insectary_id: 'A0A', species: 'Oleria onega', sex: 'female', tissue: null, medium: null }], places: [{ rack: 'FK9', well: 'A1' }], count: 1, live: true }]])
    const lines = scanTsv({ sections: [assumed] }, lookup).split('\n').map(l => l.split('\t'))
    expect(lines).toHaveLength(10)
    expect(lines[1]).toEqual(['1', 'FK00274230', 'A1', tube(0), 'CAM1', 'A0A', 'Oleria onega', 'female', 'FK9 A1', 'En el libro; en otro sitio en la hoja; posición sin confirmar'])
    expect(lines[2]!.at(-1)).toMatch(/^Sin comprobar/)
    expect(isElsewhere(lookup.get(tube(0)), { rack: 'fk9', well: 'A01' })).toBe(false)
    // A well marked empty in which the camera read a tube is not left out in silence.
    const disputed: RackSection = { ...filled(1), cells: { ...filled(1).cells, B1: { id: null, empty: true, locked: true, rivals: [tube(7)] } } }
    expect(scanTsv({ sections: [disputed] }, new Map()).split('\n')[2]).toMatch(/B1\tFS50849007.*conflicto: marcado vacío/)
  })
})

describe('the workbook’s side of a tube', () => {
  it('a failed lookup is tried again once by itself, and with the next tube, not only when the connection comes back', async () => {
    vi.useFakeTimers()
    let up = false
    const asked: string[][] = []
    const lookup = createTubeLookup((async (path: string, options?: { body: { ids: string[] } }) => {
      if (path === 'scans/tubes') return { tubes: {} }
      asked.push(options!.body.ids)
      if (!up) throw new Error('503')
      return { results: Object.fromEntries(options!.body.ids.map(id => [id, found(id, 'Oleria onega')])) }
    }) as never)
    lookup.ask([tube(1)])
    await vi.advanceTimersByTimeAsync(300)
    expect(lookup.states.get(tube(1))!.status).toBe('offline_unchecked')
    await vi.advanceTimersByTimeAsync(60_000)
    expect(asked).toEqual([[tube(1)], [tube(1)]])
    up = true
    lookup.ask([tube(1), tube(2)])
    await vi.advanceTimersByTimeAsync(300)
    expect(asked.at(-1)).toEqual([tube(1), tube(2)])
    expect(lookup.states.get(tube(1))).toMatchObject({ status: 'found', live: true })
    // One failure with the connection up: answered by the retry alone.
    up = false
    lookup.ask([tube(3)])
    await vi.advanceTimersByTimeAsync(300)
    up = true
    await vi.advanceTimersByTimeAsync(5300)
    expect(lookup.states.get(tube(3))).toMatchObject({ status: 'found', live: true })
    lookup.clear()
    vi.useRealTimers()
  })
  it('a tube in two places of the sheet is told as such, from the phone’s copy too', async () => {
    vi.useFakeTimers()
    const summary = { cam: 'CAM1', ins: null, sp: null, sex: null, tissue: null, medium: null, rack: 'FK1', well: 'A1', loc_conflict: true }
    const places = [{ rack: 'FK1', well: 'A1' }, { rack: 'FK2', well: 'B2' }]
    const lookup = createTubeLookup((async (path: string) =>
      path === 'scans/tubes' ? { tubes: { [tube(1)]: summary } } : { results: { [tube(1)]: { ...found(tube(1), 'x'), locations: places }, [tube(2)]: { ...found(tube(2), 'x'), locations: [places[0], { rack: 'fk1', well: 'A01' }] } } }) as never)
    await lookup.loadIndex()
    lookup.ask([tube(1), tube(2)])
    expect(lookup.states.get(tube(1))).toMatchObject({ live: false, locConflict: true })
    await vi.advanceTimersByTimeAsync(300)
    expect(lookup.states.get(tube(1))).toMatchObject({ live: true, locConflict: true })
    expect(lookup.states.get(tube(2))!.locConflict).toBe(false)
    vi.useRealTimers()
  })
  const found = (id: string, species: string) => ({ tube_id: id, found: true, rows: [{ species }], locations: [] })
  it('offline, a tube the phone does not have is not checked, never missing', async () => {
    vi.useFakeTimers()
    const summary = { cam: 'CAM1', ins: null, sp: 'Oleria onega', sex: null, tissue: null, medium: null, rack: 'FK1', well: 'A1' }
    const lookup = createTubeLookup((async (path: string) => {
      if (path === 'scans/tubes') return { tubes: { [tube(1)]: summary } }
      throw new Error('offline')
    }) as never)
    lookup.ask([tube(1), tube(2)])
    expect(lookup.states.get(tube(2))!.status).toBe('pending')
    await vi.runAllTimersAsync()
    expect(lookup.states.get(tube(1))).toMatchObject({ status: 'found', live: false, places: [{ rack: 'FK1', well: 'A1' }] })
    expect(lookup.states.get(tube(2))!.status).toBe('offline_unchecked')
    vi.useRealTimers()
  })
  it('asks in one batch, only an answer now says a tube has no row, and a late older answer changes nothing', async () => {
    vi.useFakeTimers()
    const answers: ((value: unknown) => void)[] = []
    const fetcher = vi.fn(() => new Promise(r => answers.push(r)))
    const lookup = createTubeLookup(fetcher as never)
    lookup.ask([tube(1)])
    lookup.ask([tube(1), tube(2)])
    await vi.advanceTimersByTimeAsync(300)
    expect(fetcher).toHaveBeenCalledExactlyOnceWith('scans/lookup', { method: 'POST', body: { ids: [tube(1), tube(2)] } })
    lookup.ask([tube(1)], true)
    await vi.advanceTimersByTimeAsync(300)
    answers[1]!({ results: { [tube(1)]: found(tube(1), 'nuevo') } })
    answers[0]!({ results: { [tube(1)]: found(tube(1), 'viejo'), [tube(2)]: { tube_id: tube(2), found: false, rows: [], locations: [] } } })
    await vi.advanceTimersByTimeAsync(0)
    expect(lookup.states.get(tube(1))!.rows[0]!.species).toBe('nuevo')
    expect(lookup.states.get(tube(2))!.status).toBe('no_row')
    // Signed out while asking: the answer is dropped.
    lookup.ask([tube(3)])
    await vi.advanceTimersByTimeAsync(300)
    lookup.clear()
    answers[2]!({ results: { [tube(3)]: found(tube(3), 'x') } })
    await vi.advanceTimersByTimeAsync(0)
    expect(lookup.states.size).toBe(0)
    vi.useRealTimers()
  })
})
