import { useState } from 'react'
import { keepPreviousData, useQuery } from '@tanstack/react-query'
import { InsightsApiError, retryAfterSeconds } from './client'
import type { LiquidityNetworkMeta } from './liquidity'
import type { ApiErrorBody } from './types'

const API_ROOT = '/api/insights/v1'

export const DEFAULT_EVENTS_PAGE_SIZE = 10

export type OnchainEventSource = 'perps' | 'protection' | 'vault'

export interface OnchainEventItem {
  id: string
  source: OnchainEventSource
  eventName: string
  contractAddress: string
  contractLabel: string
  txHash: string
  blockNumber: string
  logIndex: number
  occurredAt: string | null
  account: string | null
  orderId: string | null
  data: Record<string, unknown>
}

export interface OnchainEventsCursor {
  beforeBlock: string
  beforeLog: number
}

export interface OnchainEventsResponse {
  network: LiquidityNetworkMeta
  observedAt: string
  events: OnchainEventItem[]
  hasMore: boolean
  nextCursor: OnchainEventsCursor | null
}

async function fetchEventsJson<T>(path: string, signal?: AbortSignal): Promise<T> {
  const response = await fetch(`${API_ROOT}${path}`, {
    headers: { Accept: 'application/json' },
    signal,
  })
  const text = await response.text()
  const parsed = text ? (JSON.parse(text) as { data?: T } & ApiErrorBody) : {}

  if (!response.ok) {
    const message = parsed.error?.message ?? `Request failed (${String(response.status)})`
    throw new InsightsApiError(message, response.status, parsed.error?.code, retryAfterSeconds(response))
  }

  return (parsed.data ?? parsed) as T
}

function shouldRetry(failureCount: number, error: Error): boolean {
  if (error instanceof InsightsApiError && error.status >= 400 && error.status < 500) {
    return false
  }
  return failureCount < 2
}

export type ProtocolEventCategory = 'all' | 'orders' | 'positions' | 'settlement' | 'failures'
export type LiquidityEventTranche = 'all' | 'senior' | 'junior'
export type LiquidityEventCategory = 'all' | 'requests' | 'transfers'
export type WalletEventSourceFilter = 'all' | 'perps' | 'protection' | 'vault'
export type ExecutionEventCategory = 'all' | 'protections' | 'failures' | 'frozen'

export interface EventCursorPagination {
  page: number
  pageSize: number
  beforeBlock: string | undefined
  beforeLog: number | undefined
  goNext: (nextCursor: OnchainEventsCursor | null | undefined) => void
  goPrev: () => void
  goFirst: () => void
}

/**
 * Cursor-stack pagination hook shared across all Insights on-chain event feeds.
 * Automatically resets to page 1 whenever `resetKey` (filters, tranche, wallet) changes.
 */
export function useEventCursorPagination(
  resetKey: string,
  pageSize: number = DEFAULT_EVENTS_PAGE_SIZE,
): EventCursorPagination {
  const [state, setState] = useState<{
    key: string
    pageIndex: number
    cursors: (OnchainEventsCursor | undefined)[]
  }>({ key: resetKey, pageIndex: 0, cursors: [undefined] })

  const active =
    state.key === resetKey ? state : { key: resetKey, pageIndex: 0, cursors: [undefined] }
  const currentCursor = active.cursors[active.pageIndex]

  const goNext = (nextCursor: OnchainEventsCursor | null | undefined) => {
    if (!nextCursor) return
    setState((prev) => {
      const base =
        prev.key === resetKey ? prev : { key: resetKey, pageIndex: 0, cursors: [undefined] }
      const nextIndex = base.pageIndex + 1
      const nextCursors = base.cursors.slice(0, nextIndex)
      nextCursors[nextIndex] = nextCursor
      return { key: resetKey, pageIndex: nextIndex, cursors: nextCursors }
    })
  }

  const goPrev = () => {
    setState((prev) => {
      const base =
        prev.key === resetKey ? prev : { key: resetKey, pageIndex: 0, cursors: [undefined] }
      if (base.pageIndex <= 0) return base
      return { ...base, pageIndex: base.pageIndex - 1 }
    })
  }

  const goFirst = () => {
    setState({ key: resetKey, pageIndex: 0, cursors: [undefined] })
  }

  return {
    page: active.pageIndex + 1,
    pageSize,
    beforeBlock: currentCursor?.beforeBlock,
    beforeLog: currentCursor?.beforeLog,
    goNext,
    goPrev,
    goFirst,
  }
}

export function useProtocolEvents(params?: {
  category?: ProtocolEventCategory
  event?: string
  contract?: string
  beforeBlock?: string
  beforeLog?: number
  limit?: number
}) {
  const category = params?.category ?? 'all'
  const event = params?.event ?? ''
  const contract = params?.contract ?? ''
  const beforeBlock = params?.beforeBlock ?? ''
  const beforeLog = params?.beforeLog
  const limit = params?.limit ?? DEFAULT_EVENTS_PAGE_SIZE

  return useQuery({
    queryKey: [
      'insights',
      'protocol',
      'events',
      category,
      event,
      contract,
      beforeBlock,
      beforeLog ?? null,
      limit,
    ],
    queryFn: ({ signal }) => {
      const sp = new URLSearchParams({ limit: String(limit) })
      if (category !== 'all') sp.set('category', category)
      if (event) sp.set('event', event)
      if (contract) sp.set('contract', contract)
      if (beforeBlock) sp.set('beforeBlock', beforeBlock)
      if (beforeLog != null) sp.set('beforeLog', String(beforeLog))
      return fetchEventsJson<OnchainEventsResponse>(`/protocol/events?${sp.toString()}`, signal)
    },
    placeholderData: keepPreviousData,
    staleTime: 15_000,
    refetchInterval: 30_000,
    retry: shouldRetry,
  })
}

export function useLiquidityEvents(params?: {
  tranche?: LiquidityEventTranche
  category?: LiquidityEventCategory
  beforeBlock?: string
  beforeLog?: number
  limit?: number
}) {
  const tranche = params?.tranche ?? 'all'
  const category = params?.category ?? 'all'
  const beforeBlock = params?.beforeBlock ?? ''
  const beforeLog = params?.beforeLog
  const limit = params?.limit ?? DEFAULT_EVENTS_PAGE_SIZE

  return useQuery({
    queryKey: [
      'insights',
      'liquidity',
      'events',
      tranche,
      category,
      beforeBlock,
      beforeLog ?? null,
      limit,
    ],
    queryFn: ({ signal }) => {
      const sp = new URLSearchParams({ limit: String(limit) })
      if (tranche !== 'all') sp.set('tranche', tranche)
      if (category !== 'all') sp.set('category', category)
      if (beforeBlock) sp.set('beforeBlock', beforeBlock)
      if (beforeLog != null) sp.set('beforeLog', String(beforeLog))
      return fetchEventsJson<OnchainEventsResponse>(`/liquidity/events?${sp.toString()}`, signal)
    },
    placeholderData: keepPreviousData,
    staleTime: 20_000,
    refetchInterval: 45_000,
    retry: shouldRetry,
  })
}

export function useWalletEvents(
  address: string | undefined,
  params?: {
    source?: WalletEventSourceFilter
    beforeBlock?: string
    beforeLog?: number
    limit?: number
  },
) {
  const normalized = address?.trim().toLowerCase() ?? ''
  const valid = /^0x[0-9a-f]{40}$/.test(normalized)
  const source = params?.source ?? 'all'
  const beforeBlock = params?.beforeBlock ?? ''
  const beforeLog = params?.beforeLog
  const limit = params?.limit ?? DEFAULT_EVENTS_PAGE_SIZE

  return useQuery({
    queryKey: [
      'insights',
      'wallets',
      normalized,
      'events',
      source,
      beforeBlock,
      beforeLog ?? null,
      limit,
    ],
    enabled: valid,
    queryFn: ({ signal }) => {
      const sp = new URLSearchParams({ limit: String(limit) })
      if (source !== 'all') sp.set('source', source)
      if (beforeBlock) sp.set('beforeBlock', beforeBlock)
      if (beforeLog != null) sp.set('beforeLog', String(beforeLog))
      return fetchEventsJson<OnchainEventsResponse>(
        `/wallets/${normalized}/events?${sp.toString()}`,
        signal,
      )
    },
    placeholderData: keepPreviousData,
    staleTime: 15_000,
    refetchInterval: 30_000,
    retry: shouldRetry,
  })
}

export function useExecutionEvents(params?: {
  category?: ExecutionEventCategory
  beforeBlock?: string
  beforeLog?: number
  limit?: number
}) {
  const category = params?.category ?? 'all'
  const beforeBlock = params?.beforeBlock ?? ''
  const beforeLog = params?.beforeLog
  const limit = params?.limit ?? DEFAULT_EVENTS_PAGE_SIZE

  return useQuery({
    queryKey: [
      'insights',
      'execution',
      'events',
      category,
      beforeBlock,
      beforeLog ?? null,
      limit,
    ],
    queryFn: ({ signal }) => {
      const sp = new URLSearchParams({ limit: String(limit) })
      if (category !== 'all') sp.set('category', category)
      if (beforeBlock) sp.set('beforeBlock', beforeBlock)
      if (beforeLog != null) sp.set('beforeLog', String(beforeLog))
      return fetchEventsJson<OnchainEventsResponse>(`/execution/events?${sp.toString()}`, signal)
    },
    placeholderData: keepPreviousData,
    staleTime: 15_000,
    refetchInterval: 30_000,
    retry: shouldRetry,
  })
}
