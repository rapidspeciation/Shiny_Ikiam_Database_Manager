// A list section's edits, each a pure function: loose tubes in the order they were read, each once, with lines
// between them (a rack's code or a title).

import { RACK_ID, WELLS, isTubeId, normalizeId } from '../rack/wells.ts'
import { newRack, orderedWells } from './rackEdit.ts'
import { makeKey } from './types.ts'
import type { Edit, FillOrder, ListItem, ListSection, ListTube, RackSection, ScanBy } from './types.ts'

export const newList = (name?: string): ListSection => ({ kind: 'list', key: makeKey(), ...(name ? { name } : {}), items: [] })
export const isTube = (item: ListItem | undefined): item is ListTube => !!item && 'id' in item
export const indexOfTube = (s: ListSection, id: string) => s.items.findIndex(i => isTube(i) && i.id === id)

const same = (section: ListSection, problem: Edit<ListSection>['problem'], at?: number): Edit<ListSection> => ({ section, ok: false, problem, ...(at === undefined ? {} : { at }) })
const done = (section: ListSection, items: ListItem[], at?: number): Edit<ListSection> => ({ section: { ...section, items }, ok: true, ...(at === undefined ? {} : { at }) })

/** An ID to put at `index` (or the end), refused when it is in the list already (`at`: where). */
function put(s: ListSection, index: number, tubeId: string, by: ScanBy, replace = false): Edit<ListSection> {
  const id = normalizeId(tubeId)
  if (RACK_ID.test(id)) return same(s, 'rackCode')
  if (!isTubeId(id)) return same(s, 'invalid')
  const there = indexOfTube(s, id)
  if (there >= 0 && !(replace && there === index)) return same(s, 'duplicate', there)
  const items = s.items.toSpliced(index, replace ? 1 : 0, { id, by, at: new Date().toISOString() })
  return done(s, items, index)
}
export const appendTube = (s: ListSection, id: string, by: ScanBy) => put(s, s.items.length, id, by)
export const insertListItemBefore = (s: ListSection, index: number, id: string, by: ScanBy) =>
  put(s, Math.min(Math.max(0, index), s.items.length), id, by)
export const editListItem = (s: ListSection, index: number, id: string): Edit<ListSection> =>
  isTube(s.items[index]) ? put(s, index, id, 'typed', true) : same(s, 'notFound')
export const removeListItem = (s: ListSection, index: number): Edit<ListSection> =>
  s.items[index] ? done(s, s.items.toSpliced(index, 1), index) : same(s, 'notFound')
export function moveListItem(s: ListSection, from: number, to: number): Edit<ListSection> {
  const item = s.items[from]
  if (!item) return same(s, 'notFound')
  const at = Math.min(Math.max(0, to), s.items.length - 1)
  return done(s, s.items.toSpliced(from, 1).toSpliced(at, 0, item), at)
}
/** A line after the last tube; one just like the last line is not repeated. */
export function addListDivider(s: ListSection, label: string): Edit<ListSection> {
  const divider = label.trim().slice(0, 80)
  if (!divider) return same(s, 'invalid')
  const last = s.items.findLastIndex(i => !isTube(i))
  const item = s.items[last]
  if (item && !isTube(item) && item.divider === divider) return same(s, 'duplicate', last)
  return done(s, [...s.items, { divider, at: new Date().toISOString() }], s.items.length)
}

/**
 * The list's tubes put into racks in the order given: a new rack at every line, and after every 96 tubes. The wells
 * are as the person filled them, so their place is confirmed.
 */
export function listToRacks(s: ListSection, order: FillOrder): RackSection[] {
  const racks: RackSection[] = []
  let count = 0
  const start = (label?: string) => {
    const code = normalizeId(label ?? '')
    const rack: RackSection = { ...newRack(order, RACK_ID.test(code) ? code : null), orientation: 'confirmed', ...(label && !RACK_ID.test(code) ? { name: label } : {}) }
    racks.push(rack)
    count = 0
    return rack
  }
  let rack: RackSection | null = null
  for (const item of s.items) {
    if (!isTube(item)) rack = start(item.divider)
    else {
      if (!rack || count === WELLS.length) rack = start()
      rack.cells[orderedWells(order)[count++]!] = { id: item.id, ...(item.by ? { by: item.by } : {}), locked: true }
    }
  }
  // A line with nothing after it makes no rack.
  return racks.filter(r => Object.keys(r.cells).length)
}
