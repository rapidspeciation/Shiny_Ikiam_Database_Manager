import { beforeEach, describe, expect, it } from 'vitest'
import { createPinia, setActivePinia } from 'pinia'
import { ref } from 'vue'
import { isoToSerial, serialToIso, todayIso } from '../../lib/dates'
import type { Table, TableRow } from '../../lib/types'
import { usePending } from '../../stores/pending'
import { useSession } from '../../stores/session'
import {
  formatFactsLine,
  idOfRow,
  parseBulkIdTokens,
  sameSpecimenId,
  useSpecimenLookup,
} from '../useSpecimenLookup'

function makeRow(id: string, row: number, values: Record<string, string | number | null>): TableRow {
  return { id, row, observed: true, formulas: [], version: 1, values }
}

function makeTable(rows: TableRow[]): Table {
  return { module: 'Insectary_data', revision: '1', columns: [], headerProblems: [], rows }
}

beforeEach(() => {
  setActivePinia(createPinia())
  sessionStorage.clear()
  localStorage.clear()
})

describe('useSpecimenLookup', () => {
  it('indexes observed rows, tracks aliveSaved, and re-evaluates isAlive on pending edits', () => {
    const aliveRow = makeRow('r1', 2, {
      Insectary_ID: 'A1D',
      SPECIES: 'Mechanitis polymnia',
      Sex: 'female',
      CAM_ID: 'CAM010001',
      Tube_1_id: 'FS90000001',
    })
    const deadRow = makeRow('r2', 3, {
      Insectary_ID: 'A2D',
      SPECIES: 'Hypothyris anastasia',
      Death_date: 46000,
      Death_cause: 'Unknown',
    })
    const table = ref<Table | undefined>(makeTable([aliveRow, deadRow]))
    const lookup = useSpecimenLookup(() => table.value, () => [])

    expect(lookup.index.value).toHaveLength(2)
    expect(lookup.byKey.value.get('A1D')?.row.id).toBe('r1')
    expect(lookup.known.value.get('A2D')).toBe('A2D')
    expect(lookup.rowById.value.get('r2')?.values.Insectary_ID).toBe('A2D')
    expect(lookup.usedSampleIds.value.get('CAM010001')).toBe('A1D')
    expect(lookup.usedSampleIds.value.get('FS90000001')).toBe('A1D')
    expect(lookup.aliveSaved.value.has('r1')).toBe(true)
    expect(lookup.aliveSaved.value.has('r2')).toBe(false)

    const a1Entry = lookup.byKey.value.get('A1D')!
    const a2Entry = lookup.byKey.value.get('A2D')!
    expect(lookup.isAlive(a1Entry)).toBe(true)
    expect(lookup.isAlive(a2Entry)).toBe(false)

    // Recording a pending death flips isAlive immediately without mutating the sheet row.
    const pending = usePending()
    pending.setAutoSave(false)
    pending.setCell('Insectary_data', aliveRow, 'A1D', 'Death_date', 46100)
    expect(lookup.aliveSaved.value.has('r1')).toBe(true)
    expect(lookup.isAlive(a1Entry)).toBe(false)
    pending.stopTimers()
  })

  it('derives session permissions, today/quickDates, initials, and optional initialsOverride', () => {
    const session = useSession()
    session.user = { id: 'u1', username: 'fchandi', displayName: 'Franz Chandi', role: 'editor' } as never
    const override = ref('')
    const lookup = useSpecimenLookup(() => undefined, () => ['FCH - Franz Chandi'], {
      initialsOverride: () => override.value,
    })

    expect(lookup.canEdit.value).toBe(true)
    expect(lookup.initials.value).toBe('FCH')
    expect(lookup.today.value).toBe(isoToSerial(todayIso()))
    expect(lookup.quickDates.value.map(d => d.iso)).toEqual([
      todayIso(),
      serialToIso(lookup.today.value - 1),
    ])

    override.value = '  mc '
    expect(lookup.initials.value).toBe('MC')

    override.value = '   '
    expect(lookup.initials.value).toBe('FCH')

    session.user = { id: 'u2', username: 'viewer', displayName: 'Viewer', role: 'viewer' } as never
    expect(lookup.canEdit.value).toBe(false)
  })

  it('computes typedMissing and look-alikes only when ready and without suggestions', () => {
    const table = ref(
      makeTable([
        makeRow('r1', 2, { Insectary_ID: 'B0D' }),
        makeRow('r2', 3, { Insectary_ID: 'B8D' }),
      ]),
    )
    const lookup = useSpecimenLookup(() => table.value, () => [])

    expect(lookup.typedMissingFor('B', false, true)).toBeNull()
    expect(lookup.typedMissingFor('BOD', true, true)).toBeNull()
    expect(lookup.typedMissingFor('BOD', false, false)).toBeNull()

    const miss = lookup.typedMissingFor(' bod ', false, true)
    expect(miss).not.toBeNull()
    expect(miss!.typed).toBe('bod')
    expect(miss!.alike).toContain('B0D')
    expect(lookup.lookAlikesFor('BOD')).toContain('B0D')
  })

  it('resolves multi-ID lists and sheet-order ranges via parseBulkIdTokens and resolveTokens', () => {
    const table = ref(
      makeTable([
        makeRow('r1', 2, { Insectary_ID: 'B0D' }),
        makeRow('r2', 3, { Insectary_ID: 'B1D' }),
        makeRow('r3', 4, { Insectary_ID: 'B2D' }),
      ]),
    )
    const lookup = useSpecimenLookup(() => table.value, () => [])

    expect(parseBulkIdTokens('B0D')).toBeNull()
    expect(parseBulkIdTokens('B0D-B2D')).toEqual(['B0D-B2D'])
    expect(parseBulkIdTokens('B0D, B2D')).toEqual(['B0D', 'B2D'])

    expect(lookup.resolveTokens(['B0D-B2D'])).toEqual({
      found: ['B0D', 'B1D', 'B2D'],
      missing: [],
    })
    expect(lookup.resolveTokens(['B0D', 'ZZ9'])).toEqual({
      found: ['B0D'],
      missing: ['ZZ9'],
    })
  })

  it('formats facts line for reared vs wild specimens and applies speciesOverride', () => {
    const serial = isoToSerial('2026-09-15')
    const reared = makeRow('r1', 2, {
      Insectary_ID: 'C1E',
      SPECIES: 'Old name',
      'CLUTCH NUMBER': '420',
      Intro2Insectary_date: serial,
      Wild_Reared: 'Reared',
    })
    const wild = makeRow('r2', 3, {
      Insectary_ID: 'C2E',
      SPECIES: 'Ithomia salapia',
      Intro2Insectary_date: serial,
      Wild_Reared: 'Wild',
    })
    const table = ref(makeTable([reared, wild]))
    const lookup = useSpecimenLookup(() => table.value, () => [], {
      speciesOverride: row => (row.id === 'r1' ? 'Canonical species' : null),
    })

    expect(idOfRow(reared)).toBe('C1E')
    expect(sameSpecimenId('c1e', 'C1E')).toBe(true)
    expect(lookup.factsFor(reared).species).toBe('Canonical species')
    expect(lookup.factsFor(wild).species).toBe('Ithomia salapia')

    const rearedLine = formatFactsLine(lookup.factsFor(reared))
    const wildLine = formatFactsLine(lookup.factsFor(wild))
    expect(rearedLine).toContain('clutch 420')
    expect(rearedLine).toContain('Emergió')
    expect(wildLine).toContain('Capturada')
    expect(wildLine).not.toContain('clutch')
  })
})
