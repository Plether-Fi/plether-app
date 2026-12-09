import { afterEach, describe, expect, it, vi } from 'vitest'
import { deadlineNow, observeOnchainBlockClock, refreshDeadlineClock } from '../deadlineClock'

afterEach(() => { vi.restoreAllMocks(); vi.unstubAllGlobals() })
describe('authoritative order deadline clock', () => {
  it.each([-86_400_000, 86_400_000])('ignores a device wall-clock offset of %s ms', async offset => {
    vi.spyOn(Date, 'now').mockReturnValue(2_000_000_000_000 + offset)
    vi.spyOn(performance, 'now').mockReturnValue(500)
    vi.stubGlobal('fetch', vi.fn(async () => new Response('{}', { headers: { Date: new Date(2_000_000_000_000).toUTCString() } })))
    await refreshDeadlineClock()
    expect(deadlineNow()).toBe(2_000_000_001_000)
  })
  it.each([0, 15, 30, 60, 119, 121])('uses refreshed server time after a %s-second wallet delay', async delay => {
    vi.spyOn(performance, 'now').mockReturnValue(500) // may pause during suspension
    const epoch = 2_000_000_000_000
    vi.stubGlobal('fetch', vi.fn(async () => new Response('{}', { headers: { Date: new Date(epoch + delay * 1000).toUTCString() } })))
    await refreshDeadlineClock()
    expect(deadlineNow()).toBe(epoch + delay * 1000 + 1_000)
  })
  it('rejects a timing response without Date instead of consulting the device clock', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response('{}')))
    await expect(refreshDeadlineClock()).rejects.toThrow('Response time unavailable')
  })
  it('seeds a monotonic clock from a verified onchain block timestamp without consulting Date.now', () => {
    vi.spyOn(Date, 'now').mockReturnValue(1_000)
    const perf = vi.spyOn(performance, 'now')
    perf.mockReturnValue(10_000)
    observeOnchainBlockClock(1_800_000_000n)
    expect(deadlineNow()).toBe(1_800_000_000_000)
    perf.mockReturnValue(12_500)
    expect(deadlineNow()).toBe(1_800_000_002_500)
  })
})
