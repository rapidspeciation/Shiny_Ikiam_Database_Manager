import { defineStore } from 'pinia'
import { markRaw, toRaw } from 'vue'
import { api } from '../lib/api'
import type { Taxa } from '../lib/monitoring'
import type { Table, TableRow } from '../lib/types'

/** A record as returned by the write endpoints. */
export interface ServerRecord {
  id: string
  sheet: string
  row: number
  version: number
  observed?: boolean
  values: TableRow['values']
  formulas: Record<string, string>
}

export function toRow(record: ServerRecord): TableRow {
  return {
    id: record.id,
    row: record.row,
    version: record.version,
    observed: record.observed ?? true,
    values: record.values,
    formulas: Object.keys(record.formulas || {}),
  }
}

/** A row as the server sends it: values in column order, formula cells by column index. */
export type WireRow = { id: string; row: number; version: number; observed: boolean; v: TableRow['values'][string][]; f: number[] }

/** GET /api/table sends rows as arrays in column order to keep the payload small. */
interface TableWire {
  module: string
  revision: string
  latest?: string
  columns: Table['columns']
  headerProblems: Table['headerProblems']
  rows: WireRow[]
}

/** GET /api/table/changes: rows changed or removed since an earlier `latest`. */
interface TableDelta {
  revision: string
  latest: string
  count: number
  rows: WireRow[]
  removed: string[]
}

export function rowFromWire(keys: string[], r: WireRow): TableRow {
  const values: TableRow['values'] = {}
  keys.forEach((key, i) => {
    // Duplicate header names keep the first column's value.
    if (!(key in values)) values[key] = r.v[i] ?? null
  })
  return { id: r.id, row: r.row, version: r.version, observed: r.observed, values, formulas: r.f.map(i => keys[i]) }
}

function fromWire(wire: TableWire): Table {
  const keys = wire.columns.map(c => c.key)
  return {
    module: wire.module,
    revision: wire.revision,
    latest: wire.latest,
    keys,
    columns: wire.columns.filter((c, i) => keys.indexOf(c.key) === i),
    headerProblems: wire.headerProblems,
    rows: wire.rows.map(r => rowFromWire(keys, r)),
  }
}

/**
 * GET /api/table?view=…: the part of a sheet a page needs (server/grid.mjs tableView). `options`: the distinct
 * values of a sheet read only for its choices (Lists, the clutches). `monitoring`: Collection_data as the report, the
 * map and the recaptures of Monitoreo read it.
 */
export type View = 'options' | 'monitoring'
interface OptionsWire {
  module: string
  revision: string
  choices: Record<string, string[]>
}
interface MonitoringWire extends TableWire {
  /** Other preserved butterflies of the 30-preserved rule, with these columns only. */
  rule: { columns: string[]; rows: [row: number, ...values: TableRow['values'][string][]][] }
  taxa: [string, string[]][]
  localTaxa: [string, string[]][]
  tribes: [string, string][]
}
/** Collection_data's monitoring rows, with the names and tribes of the whole sheet. */
export interface MonitoringTable extends Table {
  taxa: Taxa
  localTaxa: Taxa
  tribes: Map<string, string>
}

/** Each column's distinct values as a sheet with one value per row, so whoever reads the sheet's columns reads this. */
function fromOptions(wire: OptionsWire): Table {
  const columns = Object.entries(wire.choices)
  const length = columns.reduce((n, [, values]) => Math.max(n, values.length), 0)
  return {
    module: wire.module,
    revision: wire.revision,
    columns: columns.map(([key]) => ({ key, label: key, type: 'text' })),
    headerProblems: [],
    rows: Array.from({ length }, (_, i) => ({
      id: `${wire.module}:${i}`,
      row: i,
      version: 0,
      observed: true,
      values: Object.fromEntries(columns.filter(([, values]) => i < values.length).map(([key, values]) => [key, values[i]])),
      formulas: [],
    })),
  }
}

function fromMonitoring(wire: MonitoringWire): MonitoringTable {
  const table = fromWire(wire)
  const rule = wire.rule.rows.map(([row, ...values]): TableRow => ({
    id: `rule:${row}`,
    row,
    version: 0,
    observed: true,
    values: Object.fromEntries(wire.rule.columns.map((key, i) => [key, values[i]])),
    formulas: [],
  }))
  return {
    ...table,
    rows: [...table.rows, ...rule].sort((a, b) => a.row - b.row),
    taxa: new Map(wire.taxa),
    localTaxa: new Map(wire.localTaxa),
    tribes: new Map(wire.tribes),
  }
}

const viewKey = (module: string, view: View) => `${module}:${view}`

/**
 * Sheets and views on their way, so two panels asking at once share one answer. Kept per `tables` object, which
 * $reset replaces: an answer asked for by the last person never reaches the next one's.
 */
const underWay = new WeakMap<object, Map<string, Promise<unknown>>>()

const FOLLOW_MS = 10000
let followTimer: ReturnType<typeof setTimeout> | undefined

/**
 * Whole sheets are loaded once and kept in memory; the grid filters and sorts
 * them locally. Tables are marked raw so Vue does not make 13k rows reactive.
 */
export const useTables = defineStore('tables', {
  state: () => ({
    tables: {} as Record<string, Table>,
    /** Parts of sheets (loadView), by `<sheet>:<view>`: apart from the whole sheets, whose rows others count on. */
    views: {} as Record<string, Table>,
    loading: {} as Record<string, boolean>,
    /** Bumped when any sheet changes (for views that read several). */
    version: 0,
    /**
     * Bumped when that sheet changes. A grid follows only its own sheet, so
     * loading or refreshing another one does not redraw 13k rows.
     */
    versions: {} as Record<string, number>,
  }),
  actions: {
    changed(module: string) {
      this.versions[module] = (this.versions[module] || 0) + 1
      this.version++
    },
    /**
     * Asks once for what several ask at the same time; `force` asks again (after a write, the answer under way may
     * be from before it), and then only the last one asked is kept.
     */
    share<T extends Table>(
      key: string,
      force: boolean,
      read: () => Promise<T>,
      keep: (table: T) => void,
      cached: () => T | undefined,
    ): Promise<T> {
      const owner = toRaw(this.tables)
      const current = () => toRaw(this.tables) === owner
      const asked = underWay.get(owner) ?? new Map<string, Promise<unknown>>()
      underWay.set(owner, asked)
      const before = asked.get(key) as Promise<T> | undefined
      if (before && !force) return before
      this.loading[key] = true
      const mine: Promise<T> = read().then(
        table => {
          const newer = asked.get(key) as Promise<T> | undefined
          if (newer !== mine) return newer ?? (current() ? cached() : undefined) ?? table
          asked.delete(key)
          if (current()) {
            keep(table)
            this.loading[key] = false
          }
          return table
        },
        error => {
          if (asked.get(key) === mine) {
            asked.delete(key)
            if (current()) this.loading[key] = false
          }
          throw error
        },
      )
      asked.set(key, mine)
      return mine
    },
    async load(module: string, force = false): Promise<Table> {
      if (this.tables[module] && !force) return this.tables[module]
      return this.share(
        module,
        force,
        async () => fromWire(await api<TableWire>(`table?module=${encodeURIComponent(module)}`)),
        table => {
          this.tables[module] = markRaw(table)
          this.changed(module)
        },
        () => this.tables[module],
      )
    },
    /** A part of a sheet (View). */
    async loadView(module: string, view: View, force = false): Promise<Table> {
      const key = viewKey(module, view)
      if (this.views[key] && !force) return this.views[key]
      return this.share<Table>(
        key,
        force,
        async () => {
          const wire = await api<unknown>(`table?module=${encodeURIComponent(module)}&view=${view}`)
          return view === 'options' ? fromOptions(wire as OptionsWire) : fromMonitoring(wire as MonitoringWire)
        },
        table => {
          this.views[key] = markRaw(table)
          this.changed(key)
        },
        () => this.views[key],
      )
    },
    /** The choices a sheet holds for others (its columns' distinct values), unless the whole sheet is here. */
    async loadOptions(module: string): Promise<Table> {
      return this.tables[module] ?? this.loadView(module, 'options')
    },
    /** Reads a view again when its part of the sheet changed. */
    async refreshView(key: string) {
      const table = this.views[key]
      if (!table || this.loading[key]) return
      const [module, view] = key.split(':') as [string, View]
      const { revision } = await api<{ revision: string }>(`table/changes?module=${encodeURIComponent(module)}&view=${view}`)
      if (revision !== table.revision && this.views[key] === table) await this.loadView(module, view, true)
    },
    /**
     * Brings a loaded sheet up to date with the server's copy (edits from other
     * people or made directly in Google Sheets) by fetching only what changed.
     */
    async refresh(module: string) {
      const table = this.tables[module]
      if (!table?.latest || !table.keys || this.loading[module]) return
      const delta = await api<TableDelta>(
        `table/changes?module=${encodeURIComponent(module)}&since=${encodeURIComponent(table.latest)}`,
      )
      if (delta.revision === table.revision || this.tables[module] !== table) return
      const removed = new Set(delta.removed)
      const rows = table.rows.filter(r => !removed.has(r.id))
      const byId = new Map(rows.map((r, i) => [r.id, i]))
      let moved = false
      for (const wire of delta.rows) {
        const row = rowFromWire(table.keys, wire)
        const index = byId.get(row.id)
        if (index === undefined) {
          rows.push(row)
          moved = true
        } else {
          if (rows[index].row !== row.row) moved = true
          rows[index] = row
        }
      }
      // Rows can also shift without being edited; then only a full reload is exact.
      if (rows.length !== delta.count) return void (await this.load(module, true))
      if (moved) rows.sort((a, b) => a.row - b.row)
      this.tables[module] = markRaw({ ...table, rows, revision: delta.revision, latest: delta.latest })
      this.changed(module)
    },
    /** Keeps every loaded sheet following the server while the page is visible. */
    follow() {
      clearTimeout(followTimer)
      followTimer = setTimeout(async () => {
        if (document.visibilityState === 'visible' && navigator.onLine) {
          for (const module of Object.keys(this.tables)) await this.refresh(module).catch(() => {})
          // A view whose whole sheet is here is read by nobody.
          for (const key of Object.keys(this.views)) if (!this.tables[key.split(':')[0]]) await this.refreshView(key).catch(() => {})
        }
        this.follow()
      }, FOLLOW_MS)
    },
    /** Replace or append rows after a verified save. */
    merge(records: ServerRecord[]) {
      const touched = new Set<string>()
      for (const record of records) {
        const table = this.tables[record.sheet]
        if (!table) continue
        const row = toRow(record)
        const index = table.rows.findIndex(r => r.id === row.id)
        if (index >= 0) table.rows[index] = row
        else table.rows.push(row)
        touched.add(record.sheet)
      }
      for (const module of touched) this.changed(module)
      // A sheet here only in part: the server says whether that part changed.
      const saved = new Set(records.map(r => r.sheet))
      for (const key of Object.keys(this.views)) {
        const module = key.split(':')[0]
        if (saved.has(module) && !this.tables[module]) void this.refreshView(key).catch(() => {})
      }
    },
    /** A sheet's choices: from the whole sheet when it is here, else from its options. */
    choices(module: string): Table | undefined {
      return this.tables[module] ?? this.views[viewKey(module, 'options')]
    },
    row(module: string, id: string): TableRow | undefined {
      return this.tables[module]?.rows.find(r => r.id === id)
    },
  },
})
