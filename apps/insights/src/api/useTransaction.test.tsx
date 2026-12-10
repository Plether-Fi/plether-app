import { act, cleanup, renderHook } from '@testing-library/react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import type { PropsWithChildren } from 'react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import {
  TX_INDEXING_POLL_INTERVAL_MS,
  useTransaction,
  type TransactionDetailsResponse,
} from './execution'

const sampleTxHash = `0x${'a'.repeat(64)}`

const sampleTxResponse: TransactionDetailsResponse = {
  network: { chainId: 42161, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
  txHash: sampleTxHash,
  blockNumber: '332919707',
  occurredAt: '2026-11-26T15:34:00Z',
  executorAddress: null,
  events: [],
}

function make404Response() {
  return new Response(
    JSON.stringify({
      error: {
        code: 'NOT_FOUND',
        message: `No indexed Plether Perps activity found for transaction ${sampleTxHash}`,
      },
    }),
    {
      status: 404,
      headers: { 'Content-Type': 'application/json' },
    },
  )
}

function make200Response() {
  return new Response(JSON.stringify({ data: sampleTxResponse }), {
    status: 200,
    headers: { 'Content-Type': 'application/json' },
  })
}

afterEach(() => {
  cleanup()
  vi.useRealTimers()
  vi.restoreAllMocks()
})

describe('useTransaction polling while indexing', () => {
  it('polls on 404 when pollWhileNotFound is enabled and stops polling once indexed', async () => {
    vi.useFakeTimers()
    const fetchSpy = vi
      .spyOn(globalThis, 'fetch')
      .mockResolvedValueOnce(make404Response())
      .mockResolvedValueOnce(make404Response())
      .mockResolvedValueOnce(make200Response())

    const client = new QueryClient({
      defaultOptions: { queries: { gcTime: Infinity } },
    })
    const wrapper = ({ children }: PropsWithChildren) => (
      <QueryClientProvider client={client}>{children}</QueryClientProvider>
    )

    const { result, unmount } = renderHook(
      () => useTransaction(sampleTxHash, { pollWhileNotFound: true }),
      { wrapper },
    )

    await act(async () => {
      await vi.advanceTimersByTimeAsync(1)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(1)
    expect(result.current.isError).toBe(true)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(2)
    expect(result.current.isError).toBe(true)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(3)
    expect(result.current.isSuccess).toBe(true)
    expect(result.current.data?.txHash).toBe(sampleTxHash)

    // No further polling once indexed.
    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS * 3)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(3)

    unmount()
    client.clear()
  })

  it('stops polling when pollWhileNotFound flips to false', async () => {
    vi.useFakeTimers()
    const fetchSpy = vi.spyOn(globalThis, 'fetch').mockImplementation(async () => make404Response())

    const client = new QueryClient({
      defaultOptions: { queries: { gcTime: Infinity } },
    })
    const wrapper = ({ children }: PropsWithChildren) => (
      <QueryClientProvider client={client}>{children}</QueryClientProvider>
    )

    const { rerender, unmount } = renderHook(
      ({ poll }: { poll: boolean }) => useTransaction(sampleTxHash, { pollWhileNotFound: poll }),
      { initialProps: { poll: true }, wrapper },
    )

    await act(async () => {
      await vi.advanceTimersByTimeAsync(1)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(1)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(2)

    rerender({ poll: false })

    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS * 3)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(2)

    unmount()
    client.clear()
  })

  it('does not poll on 404 in static preview mode', async () => {
    vi.useFakeTimers()
    const fetchSpy = vi.spyOn(globalThis, 'fetch').mockImplementation(async () => make404Response())

    const client = new QueryClient({
      defaultOptions: { queries: { refetchInterval: false, gcTime: Infinity } },
    })
    const wrapper = ({ children }: PropsWithChildren) => (
      <QueryClientProvider client={client}>{children}</QueryClientProvider>
    )

    const { unmount } = renderHook(
      () => useTransaction(sampleTxHash, { pollWhileNotFound: true }),
      { wrapper },
    )

    await act(async () => {
      await vi.advanceTimersByTimeAsync(1)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(1)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(TX_INDEXING_POLL_INTERVAL_MS * 3)
    })
    expect(fetchSpy).toHaveBeenCalledTimes(1)

    unmount()
    client.clear()
  })
})
