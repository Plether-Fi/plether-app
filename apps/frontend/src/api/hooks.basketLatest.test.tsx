import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { act, renderHook } from '@testing-library/react'
import { Result } from 'better-result'
import { expect, it, vi } from 'vitest'
import { perpsApi } from './client'
import { perpsBasketLatestOptions, usePerpsBasketLatest } from './hooks'

it('reuses the initial public price request and still polls after five seconds', async () => {
  vi.useFakeTimers()
  const client = new QueryClient()
  const latest = vi.spyOn(perpsApi, 'getPerpsBasketLatest').mockResolvedValue(Result.ok({
    data: { timestamp: 100, basketPrice: '101000000', components: [], generatedAt: 100, source: 'test' },
    meta: { cached: false, blockNumber: 1000, chainId: 42161 },
  }))
  try {
    const pending = client.prefetchQuery(perpsBasketLatestOptions())
    const { result, unmount } = renderHook(usePerpsBasketLatest, {
      wrapper: ({ children }) => <QueryClientProvider client={client}>{children}</QueryClientProvider>,
    })
    await act(async () => {
      await pending
      await vi.advanceTimersByTimeAsync(1)
    })
    expect(result.current.data?.data.basketPrice).toBe('101000000')
    expect(latest).toHaveBeenCalledTimes(1)
    await act(async () => { await vi.advanceTimersByTimeAsync(5000) })
    expect(latest).toHaveBeenCalledTimes(2)
    unmount()
  } finally {
    client.clear()
    latest.mockRestore()
    vi.useRealTimers()
  }
})
