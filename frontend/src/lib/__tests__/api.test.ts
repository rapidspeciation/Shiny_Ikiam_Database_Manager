import { afterEach, describe, expect, it, vi } from 'vitest'
import { api, askEarly, early, setCsrf } from '../api'
import { channelChanged, updateAvailable } from '../updates'

const answer = (value: unknown) => new Response(JSON.stringify(value), { status: 200 })

describe('askEarly / early', () => {
  afterEach(() => {
    vi.unstubAllGlobals()
    vi.useRealTimers()
  })

  it('the page takes the answer asked early once; later it asks again', async () => {
    const fetch = vi.fn(async () => answer({ n: fetch.mock.calls.length }))
    vi.stubGlobal('fetch', fetch)
    askEarly('summary')
    expect(fetch).toHaveBeenCalledTimes(1)
    expect(await early('summary')).toEqual({ n: 1 })
    expect(fetch).toHaveBeenCalledTimes(1)
    expect(await early('summary')).toEqual({ n: 2 })
    expect(fetch).toHaveBeenCalledTimes(2)
  })

  it('an answer older than a minute is not used', async () => {
    vi.useFakeTimers()
    const fetch = vi.fn(async () => answer({ n: fetch.mock.calls.length }))
    vi.stubGlobal('fetch', fetch)
    askEarly('summary')
    vi.advanceTimersByTime(61_000)
    expect(await early('summary')).toEqual({ n: 2 })
  })

  it('a refused early answer reaches the page as its own request would', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response(JSON.stringify({ error: { code: 'X', message: 'no' } }), { status: 500 })))
    askEarly('summary')
    await expect(early('summary')).rejects.toMatchObject({ status: 500, code: 'X' })
  })
})

describe('Stable and Lab at one address', () => {
  afterEach(() => {
    setCsrf(null)
    channelChanged.value = updateAvailable.value = false
    vi.unstubAllGlobals()
  })

  it('each request says which version the page is of, once known', async () => {
    const fetch = vi.fn(async (_url: string, _init: { headers: Record<string, string> }) => answer({}))
    vi.stubGlobal('fetch', fetch)
    const sent = () => fetch.mock.calls.at(-1)![1].headers['x-ithomiini-channel']
    await api('bootstrap')
    expect(sent()).toBeUndefined()
    setCsrf('token', 'lab')
    await api('pulse')
    expect(sent()).toBe('lab')
    setCsrf(null)
    await api('auth/session')
    expect(sent()).toBeUndefined()
  })

  it('refused as the other version’s page: the banner asks to reload, once; another 409 does not', async () => {
    let code = 'CONFLICT'
    vi.stubGlobal('fetch', vi.fn(async () => new Response(JSON.stringify({ error: { code, message: 'no' } }), { status: 409 })))
    await expect(api('pulse')).rejects.toMatchObject({ status: 409 })
    expect(updateAvailable.value).toBe(false)
    code = 'CHANNEL_CHANGED'
    await expect(api('pulse')).rejects.toMatchObject({ status: 409, code: 'CHANNEL_CHANGED' })
    expect([updateAvailable.value, channelChanged.value]).toEqual([true, true])
    updateAvailable.value = false
    await expect(api('pulse')).rejects.toMatchObject({ status: 409 })
    expect(updateAvailable.value).toBe(false)
  })
})
