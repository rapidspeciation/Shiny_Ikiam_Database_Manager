import { beforeEach, describe, expect, it } from 'vitest'
import { locale } from '../i18n'
import { proposalSpecimen, setSpecimenRows, specimen } from '../specimens'

describe('specimen lookup namespace safety', () => {
  beforeEach(() => {
    locale.value = 'es'
    setSpecimenRows([
      ['rec-ins-b90', 'B90', 'Mechanitis messenoides messenoides', 'female', 'ins'],
      ['rec-col-cam1', 'CAM079895', 'Hypothyris anastasia honesta', 'male', 'cam'],
      ['rec-col-b90', '', 'Godyris zavaleta matronalis', 'female', 'cam'],
    ])
  })

  it('never borrows an Insectary_data butterfly for a Collection_data Mark_Released FieldMark_ID', () => {
    // New monitoring Collection_data row with FieldMark_ID B90 and Insectary_ID NA:
    expect(
      proposalSpecimen('Collection_data', {
        create: true,
        recordId: null,
        label: 'B90',
        values: {
          Release_Collect: 'Mark_Released',
          FieldMark_ID: 'B90',
          Insectary_ID: 'NA',
          SPECIES: 'Godyris zavaleta',
          Subspecies_Form: 'matronalis',
          Sex: 'female',
        },
      }),
    ).toBe('Godyris zavaleta matronalis · hembra')

    // Even when a new Collection_data row has no SPECIES yet, it must stay blank (not show the insectary B90).
    expect(
      proposalSpecimen('Collection_data', {
        create: true,
        recordId: null,
        label: 'B90',
        values: { Release_Collect: 'Mark_Released', FieldMark_ID: 'B90', Insectary_ID: 'NA' },
      }),
    ).toBe('')

    // Existing Collection_data row whose recordId is missing from the index also never borrows Insectary_data B90.
    expect(specimen('rec-col-missing', 'B90', { sheet: 'Collection_data' })).toBe('')

    // Existing Collection_data row with its own recordId resolves to its own wild butterfly.
    expect(specimen('rec-col-b90', 'B90', { sheet: 'Collection_data' })).toBe('Godyris zavaleta matronalis · hembra')

    // Existing Collection_data lookup by CAM_ID still works.
    expect(specimen(null, 'CAM079895', { sheet: 'Collection_data' })).toBe('Hypothyris anastasia honesta · macho')
  })

  it('still resolves Insectary_data rows and specimen-referencing sheets normally', () => {
    expect(specimen('rec-ins-b90', 'B90', { sheet: 'Insectary_data' })).toBe('Mechanitis messenoides messenoides · hembra')
    expect(specimen(null, 'B90', { sheet: 'Insectary_data' })).toBe('Mechanitis messenoides messenoides · hembra')
    expect(specimen(null, 'CAM079895', { sheet: 'Photo_links' })).toBe('Hypothyris anastasia honesta · macho')
    expect(specimen(null, 'CAM079895')).toBe('Hypothyris anastasia honesta · macho')
  })

  it('never resolves non-specimen sheets (SamplingDay_data, Insectary_stocks, etc.) by label', () => {
    expect(specimen(null, 'B90', { sheet: 'SamplingDay_data' })).toBe('')
    expect(specimen(null, 'B90', { sheet: 'Insectary_stocks' })).toBe('')
    expect(proposalSpecimen('SamplingDay_data', { create: true, label: 'B90', values: {} })).toBe('')
  })
})
