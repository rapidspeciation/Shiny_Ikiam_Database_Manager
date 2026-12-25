import { beforeEach, describe, expect, it, vi } from 'vitest'

// The English texts are a script of their own: not read in Spanish, and there before anything shows in English.
const read = vi.fn()
vi.mock('../../locales/en', () => {
  read()
  return { en: { Guardar: 'Save' } }
})
beforeEach(() => {
  vi.resetModules()
  read.mockClear()
  localStorage.clear()
})

describe('the English texts', () => {
  it('are here before the page starts in English', async () => {
    localStorage.setItem('ui:locale', 'en')
    const { t } = await import('../../lib/i18n')
    expect(t('Guardar')).toBe('Save')
  })
  it('are not read in Spanish; switching shows English once they are here, never Spanish marked as English', async () => {
    localStorage.setItem('ui:locale', 'es')
    const { locale, t } = await import('../../lib/i18n')
    expect(read).not.toHaveBeenCalled()
    locale.value = 'en'
    expect([locale.value, t('Guardar')]).toEqual(['es', 'Guardar'])
    await vi.waitFor(() => expect(locale.value).toBe('en'))
    expect(t('Guardar')).toBe('Save')
    expect(localStorage.getItem('ui:locale')).toBe('en')
    locale.value = 'es'
    expect(t('Guardar')).toBe('Guardar')
    locale.value = 'en'
    expect(t('Guardar')).toBe('Save')
  })
  it('Spanish chosen again while they are on their way stays', async () => {
    localStorage.setItem('ui:locale', 'es')
    const { locale } = await import('../../lib/i18n')
    locale.value = 'en'
    locale.value = 'es'
    await new Promise(r => setTimeout(r, 50))
    expect(locale.value).toBe('es')
  })
})
