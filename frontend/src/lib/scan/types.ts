// The Escáner tab's scan document: racks (8×12) and lists of tubes, as the phone keeps it and as
// PUT /api/scans/:id takes it (server/scans.mjs cleanDoc drops the keys only the phone uses: `not`).
// Nothing about the specimens is kept here: it is looked up (lookup.ts), so it cannot go stale in a scan.

/** How a tube's ID was read: the rack's bottom, the tube's side or bottom, or typed. */
export type ScanBy = 'rack' | 'side' | 'bottom' | 'typed'
export type FillOrder = 'columns' | 'rows'
/**
 * relative: A1 is not known; assumed: the code beside A12, as on the team's racks, or in doubt; confirmed: by the person,
 * or by a FluidX rack's code (`byCode`).
 */
export type Orientation = 'relative' | 'assumed' | 'confirmed'
export type CodeCorner = 'A12' | 'H1' | 'A1' | 'H12'

export interface ScanCell {
  id: string | null
  empty?: true
  by?: ScanBy
  /** Set by the person: the camera may only disagree beside it (`rivals`). */
  locked?: true
  /** Other IDs the camera read here, until the person says which it is. */
  rivals?: string[]
  /** IDs the person said are not here: the camera does not put them back. */
  not?: string[]
}

export interface RackSection {
  kind: 'rack'
  /** Which section it is, whatever its place in the scan (makeKey): the camera's reads and the deposit go by it. */
  key?: string
  rackId: string | null
  name?: string
  order: FillOrder
  orientation: Orientation
  /** The camera saw the rack's code at the corner `codeBeside`. */
  codeSeen: boolean
  codeBeside?: CodeCorner
  /** Confirmed by its FluidX code alone, not by the person: tubes in the opposite sequence put it in doubt again. */
  byCode?: true
  /** The well the next tube goes to, when the person moved it (else the first open one, see nextWell). */
  next?: string
  estanteria?: string
  fila_de_rack?: string
  caja?: string
  /** By well (A1…H12), or by "column,row" from 0, as the camera sees them, while the orientation is relative. */
  cells: Record<string, ScanCell>
}

export interface ListTube {
  id: string
  by?: ScanBy
  at?: string
}
/** A line between tubes: a rack's code or a title. */
export interface ListDivider {
  divider: string
  at?: string
}
export type ListItem = ListTube | ListDivider
export interface ListSection {
  kind: 'list'
  key?: string
  name?: string
  items: ListItem[]
}
export type ScanSection = RackSection | ListSection

export interface ScanDoc {
  sections: ScanSection[]
}

/** The scan before a change: sections are never mutated, so a step only keeps references. */
export interface ScanUndoEntry {
  sections: ScanSection[]
  active: number
  /** The section a burst of camera reads went to: the burst is one step. */
  live?: number
}

/** A scan as this device keeps it. */
export interface ScanRecord {
  id: string
  name: string
  created: string
  updated: string
  doc: ScanDoc
  /** The section on screen. */
  active: number
  undo: ScanUndoEntry[]
  /** The server's revision this copy came from or was saved as; null: never saved there. */
  rev: number | null
  /** Nothing changed since that save. */
  synced: boolean
  /** Asked for with the deposit; not part of the scan's document. */
  responsable?: string
  ultracongelador?: string
}

export type ScanCommand =
  | { type: 'addRack'; order?: FillOrder; rackId?: string }
  | { type: 'addList'; name?: string }
  | { type: 'switch'; section: number }
  | { type: 'rename'; section: number; name: string }
  | { type: 'removeSection'; section: number }
  | { type: 'rackInfo'; patch: Partial<Pick<RackSection, 'rackId' | 'estanteria' | 'fila_de_rack' | 'caja'>> }
  | { type: 'tube'; id: string; by: ScanBy; at?: string }
  | { type: 'move'; from: string; to: string }
  | { type: 'insert'; well: string; id?: string; by?: ScanBy }
  | { type: 'removeShift'; well: string }
  | { type: 'empty'; wells: string[] }
  | { type: 'clear'; well: string }
  | { type: 'edit'; well: string; id: string }
  | { type: 'settle'; well: string; id: string | null }
  | { type: 'next'; well: string }
  | { type: 'order'; order: FillOrder }
  | { type: 'confirm' }
  | { type: 'flip' }
  | { type: 'corner'; well: string; id: string }
  | { type: 'moveItem'; from: number; to: number }
  | { type: 'insertItem'; index: number; id: string; by: ScanBy }
  | { type: 'divider'; label: string }
  | { type: 'editItem'; index: number; id: string }
  | { type: 'removeItem'; index: number }
  | { type: 'toRack'; order: FillOrder }

/** Why an edit was refused. */
export type EditProblem = 'invalid' | 'rackCode' | 'duplicate' | 'full' | 'needsOrientation' | 'notCorner' | 'notFound'
/** An edit's answer: the section after it (the same one when refused) and where it happened (or where the duplicate is). */
export interface Edit<T> {
  section: T
  ok: boolean
  problem?: EditProblem
  at?: string | number
}

/** GET /api/scans/tubes: a tube, short. */
export interface TubeSummary {
  cam: string | null
  ins: string | null
  sp: string | null
  sex: string | null
  tissue: string | null
  medium: string | null
  rack: string | null
  well: string | null
  /** It has that many sample rows; what they disagree on is null. */
  multi?: number
  loc_conflict?: boolean
}
export interface TubeSampleRow {
  sheet: string
  row: number
  cam_id: string | null
  insectary_id: string | null
  species: string | null
  subspecies?: string | null
  sex: string | null
  tissue: string | null
  medium: string | null
}
export interface TubePlace {
  rack: string | null
  well: string | null
  sheet?: string
  row?: number
}
/** POST /api/scans/lookup: a tube with every row it has. */
export interface TubeLookupDetail {
  tube_id: string
  found: boolean
  rows: TubeSampleRow[]
  locations: TubePlace[]
}
/**
 * What is known of a tube: `no_row` only when the server said so now; a tube the phone's copy does not have while
 * there is no connection is `offline_unchecked`, never "missing".
 */
export interface LookupState {
  status: 'pending' | 'found' | 'no_row' | 'offline_unchecked'
  rows: TubeSampleRow[]
  places: TubePlace[]
  /** Sample rows in the workbook (the phone's copy knows how many, not each one). */
  count: number
  /** Answered by the server now, not from the phone's copy. */
  live: boolean
  /** The tube-locations sheet has it in several places (the phone's copy gives only the first). */
  locConflict?: boolean
}

const ALPHABET = '23456789ABCDEFGHJKLMNPQRSTUVWXYZ'
// 32 letters: a byte's low 5 bits pick one evenly.
const letters = (n: number) => Array.from(crypto.getRandomValues(new Uint8Array(n)), b => ALPHABET[b & 31]).join('')
export const SCAN_ID = /^ESC-[2-9A-HJ-NP-Z]{6}$/
/** A scan's ID, short enough to say aloud: ESC- and 6 letters or digits, without 0, 1, I or O. */
export function makeScanId(): string {
  return `ESC-${letters(6)}`
}
/** A section's key, its own for as long as the scan exists. */
export const makeKey = () => letters(8)
