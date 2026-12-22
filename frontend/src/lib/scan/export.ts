// A scan as rows: the table copied (works offline) and the line that names a scan in a chat.

import { toTsv } from '../clipboard'
import { t, tn } from '../i18n'
import { parseWell } from '../rack/wells'
import { isTube } from './listEdit'
import { repeatedTubes, scanTubeCount } from './doc'
import { isRelative, orderedWells, parseCell } from './rackEdit'
import type { LookupState, ScanDoc, ScanRecord, ScanSection, TubePlace } from './types'

export interface ScanRow {
  section: number
  rack: string | null
  /** null: a list's tube, or a rack whose wells are not known yet. */
  well: string | null
  id: string
  /** The rack's orientation is not confirmed. */
  unplaced?: true
  /** The other tubes read in its well. */
  rivals?: string[]
  /** The person said the well is empty and the camera read this tube there: not settled. */
  saidEmpty?: true
}
/** The scan's tubes in its order (a rack's by its filling order), one row each; a list's rack is its last line. */
export function scanRows(doc: ScanDoc, only: number | null = null): ScanRow[] {
  return doc.sections.flatMap((s, section) => (only !== null && section !== only ? [] : sectionRows(s, section)))
}
function sectionRows(s: ScanSection, section: number): ScanRow[] {
  if (s.kind === 'list') {
    let rack: string | null = null
    const rows: ScanRow[] = []
    for (const item of s.items) {
      if (isTube(item)) rows.push({ section, rack, well: null, id: item.id })
      else rack = item.divider
    }
    return rows
  }
  const relative = isRelative(s)
  const keys = relative
    ? Object.keys(s.cells).sort((a, b) => parseCell(a)[1] - parseCell(b)[1] || parseCell(a)[0] - parseCell(b)[0])
    : orderedWells(s.order).filter(w => s.cells[w])
  return keys.flatMap(key => {
    const cell = s.cells[key]!
    const id = cell.id ?? cell.rivals?.[0]
    if (!id) return []
    const rivals = cell.rivals?.filter(r => r !== id) ?? []
    return [{ section, rack: s.rackId, well: relative ? null : key, id, ...(s.orientation === 'confirmed' ? {} : { unplaced: true as const }), ...(rivals.length ? { rivals } : {}), ...(cell.empty ? { saidEmpty: true as const } : {}) }]
  })
}

export const placeText = (p: TubePlace) => [p.rack, p.well].filter(Boolean).join(' ') || '—'
const upper = (v: string | null) => (v ?? '').trim().toUpperCase()
export const samePlace = (a: TubePlace, b: TubePlace) => upper(a.rack) === upper(b.rack) && (parseWell(a.well) ?? upper(a.well)) === (parseWell(b.well) ?? upper(b.well))
/** The sheet has the tube, but not here. Nothing is said while either place is not known. */
export function isElsewhere(state: LookupState | undefined, here: TubePlace | null): boolean {
  return !!here?.rack && !!here.well && !!state?.places.length && !state.places.some(p => samePlace(p, here))
}

const joined = (state: LookupState | undefined, field: 'cam_id' | 'insectary_id' | 'species' | 'sex') =>
  [...new Set((state?.rows ?? []).map(r => r[field]).filter(Boolean))].join(' | ')
function rowState(row: ScanRow, state: LookupState | undefined, repeated: Set<string>): string {
  const out = [
    !state || state.status === 'pending' || state.status === 'offline_unchecked'
      ? t('Sin comprobar')
      : state.status === 'no_row'
        ? t('Sin fila en el libro')
        : state.count > 1
          ? t('En {n} filas del libro', { n: state.count })
          : t('En el libro'),
    state?.locConflict ? t('varias ubicaciones en la hoja') : isElsewhere(state, row) ? t('en otro sitio en la hoja') : '',
    row.saidEmpty ? t('conflicto: marcado vacío, pero se leyó este tubo') : '',
    row.rivals ? t('conflicto: también se leyó {tubes}', { tubes: row.rivals.join(', ') }) : '',
    repeated.has(row.id) ? t('repetido en el escaneo') : '',
    row.unplaced ? t('posición sin confirmar') : '',
  ]
  return out.filter(Boolean).join('; ')
}

/** The table copied: tab-separated, with its header, for Google Sheets or Excel. */
export function scanTsv(doc: ScanDoc, states: ReadonlyMap<string, LookupState>, only: number | null = null): string {
  const repeated = repeatedTubes(doc)
  const header = [t('Orden'), 'Rack', t('Pocillo'), t('Tubo'), 'CAM', t('Insectario'), t('Especie'), t('Sexo'), t('Ubicación en la hoja'), t('Estado')]
  const rows = scanRows(doc, only).map((row, k) => {
    const s = states.get(row.id)
    return [
      String(k + 1), row.rack ?? '', row.well ?? '', row.id,
      joined(s, 'cam_id'), joined(s, 'insectary_id'), joined(s, 'species'), joined(s, 'sex'),
      (s?.places ?? []).map(placeText).join(' | '), rowState(row, s, repeated),
    ]
  })
  return toTsv([header, ...rows])
}

/** What a scan is called: its name, else its racks' codes, else null (the screens say what it holds). */
export const scanTitle = (scan: Pick<ScanRecord, 'name' | 'doc'>): string | null =>
  scan.name.trim() || scan.doc.sections.map(s => (s.kind === 'rack' ? (s.rackId ?? s.name) : s.name)).filter(Boolean).slice(0, 3).join(', ') || null

/** «Escaneo ESC-7K3M9Q (FK00274230, 96 tubos)»: pasted in a chat, the assistant finds the scan by it. */
export function scanReference(scan: ScanRecord): string {
  const about = [scanTitle(scan), tn(scanTubeCount(scan.doc), '{n} tubo', '{n} tubos')].filter(Boolean).join(', ')
  return t('Escaneo {id} ({about})', { id: scan.id, about })
}
