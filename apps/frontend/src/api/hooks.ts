/**
 * React Query hooks for the Plether API
 *
 * These hooks wrap the API client with TanStack Query for
 * automatic caching, refetching, and state management.
 */

import { useQuery, type UseQueryResult } from '@tanstack/react-query';
import { Result } from 'better-result';
import { perpsApi, PlethApiError } from './client';
import { PERPS_CANDLE_CURRENT_POLL_INTERVAL_MS } from './candlePolicy';
import type {
  ApiResponse,
  BasketHistoryRange,
  PerpsCandleIntervalSeconds,
  VaultHistory,
  VaultHistoryRange,
} from './types';

// =============================================================================
// Query Keys
// =============================================================================

const PERPS_API_SCOPE = 'perps';

export const apiQueryKeys = {
  protocol: {
    all: () => ['protocol', PERPS_API_SCOPE] as const,
    config: () => [...apiQueryKeys.protocol.all(), 'config'] as const,
  },
  perps: {
    all: () => ['perps', PERPS_API_SCOPE] as const,
    basketLatest: () => [...apiQueryKeys.perps.all(), 'basketLatest'] as const,
    basketHistoryAll: () => [...apiQueryKeys.perps.all(), 'basketHistory'] as const,
    basketHistory: (range: BasketHistoryRange, intervalSeconds: number, includeComponents = false) =>
      [...apiQueryKeys.perps.basketHistoryAll(), range, intervalSeconds, includeComponents] as const,
    basketCandlesAll: () => [...apiQueryKeys.perps.all(), 'basketCandles'] as const,
    basketCandles: (intervalSeconds: PerpsCandleIntervalSeconds, cursor: number) =>
      [...apiQueryKeys.perps.basketCandlesAll(), intervalSeconds, cursor] as const,
    basketCurrentCandle: (intervalSeconds: PerpsCandleIntervalSeconds) =>
      [...apiQueryKeys.perps.basketCandlesAll(), 'current', intervalSeconds] as const,
    marketStats: () => [...apiQueryKeys.perps.all(), 'marketStats'] as const,
    vaultHistory: (range: VaultHistoryRange = '7d') => [...apiQueryKeys.perps.all(), 'vaultHistory', range, 3600] as const,
  },
} as const;

// =============================================================================
// Helper to unwrap Result
// =============================================================================

function unwrapResult<T>(result: Result<ApiResponse<T>, PlethApiError>): ApiResponse<T> {
  if (Result.isError(result)) {
    throw result.error;
  }
  return result.value;
}

function retryTransientFailureOnce(failureCount: number, error: unknown): boolean {
  const status = (error as { status?: number }).status;
  if (status !== undefined && status >= 400 && status < 500) return false;
  return failureCount < 1;
}

// =============================================================================
// Protocol & Perps Hooks
// =============================================================================

export function useProtocolConfig() {
  return useQuery({
    queryKey: apiQueryKeys.protocol.config(),
    queryFn: async () => unwrapResult(await perpsApi.getProtocolConfig()),
    staleTime: 60 * 60 * 1000,
  });
}

const GENERIC_HISTORY_STALE_MS = 60 * 1000;
const GENERIC_HISTORY_REFETCH_MS = 60 * 1000;
const GENERIC_HISTORY_ERROR_REFETCH_MS = 2 * 60 * 1000;
const COMPONENT_HISTORY_REFETCH_MS = 5 * 60 * 1000;

export function perpsBasketHistoryQueryPolicy(
  range: BasketHistoryRange,
  intervalSeconds: number,
  includeComponents: boolean
) {
  const isBoundedComponentHistory =
    includeComponents && range === '24h' && intervalSeconds === 60 * 60;
  return isBoundedComponentHistory
    ? {
        staleTimeMs: COMPONENT_HISTORY_REFETCH_MS,
        refetchIntervalMs: COMPONENT_HISTORY_REFETCH_MS,
        errorRefetchIntervalMs: COMPONENT_HISTORY_REFETCH_MS,
        retryTransientFailure: false,
      }
    : {
        staleTimeMs: GENERIC_HISTORY_STALE_MS,
        refetchIntervalMs: GENERIC_HISTORY_REFETCH_MS,
        errorRefetchIntervalMs: GENERIC_HISTORY_ERROR_REFETCH_MS,
        retryTransientFailure: true,
      };
}

export function usePerpsBasketHistory(
  range: BasketHistoryRange = '7d',
  intervalSeconds = 60 * 60,
  includeComponents = false
) {
  const policy = perpsBasketHistoryQueryPolicy(range, intervalSeconds, includeComponents);
  return useQuery({
    queryKey: apiQueryKeys.perps.basketHistory(range, intervalSeconds, includeComponents),
    queryFn: async ({ signal }) => unwrapResult(await perpsApi.getPerpsBasketHistory(
      range,
      intervalSeconds,
      includeComponents,
      signal
    )),
    staleTime: policy.staleTimeMs,
    refetchInterval: (query) => query.state.status === 'error'
      ? policy.errorRefetchIntervalMs
      : policy.refetchIntervalMs,
    retry: policy.retryTransientFailure ? retryTransientFailureOnce : false,
  });
}

export function usePerpsBasketLatest() {
  return useQuery({
    queryKey: apiQueryKeys.perps.basketLatest(),
    queryFn: async ({ signal }) => unwrapResult(await perpsApi.getPerpsBasketLatest(signal)),
    staleTime: 5 * 1000,
    refetchInterval: (query) => query.state.status === 'error' ? 15 * 1000 : 5 * 1000,
    retry: retryTransientFailureOnce,
    retryDelay: (attemptIndex) => Math.min(1000 * 2 ** attemptIndex, 10_000),
  });
}

export function usePerpsBasketCurrentCandle(intervalSeconds: PerpsCandleIntervalSeconds) {
  return useQuery({
    queryKey: apiQueryKeys.perps.basketCurrentCandle(intervalSeconds),
    queryFn: async ({ signal }) => unwrapResult(
      await perpsApi.getPerpsBasketCurrentCandle(intervalSeconds, signal)
    ),
    staleTime: 0,
    refetchInterval: (query) => query.state.status === 'error'
      ? 15 * 1000
      : PERPS_CANDLE_CURRENT_POLL_INTERVAL_MS,
    retry: retryTransientFailureOnce,
  });
}

export function usePerpsMarketStats() {
  return useQuery({
    queryKey: apiQueryKeys.perps.marketStats(),
    queryFn: async ({ signal }) => unwrapResult(await perpsApi.getPerpsMarketStats(signal)),
    staleTime: 30 * 1000,
    refetchInterval: (query) => query.state.status === 'error' ? 60 * 1000 : 30 * 1000,
    retry: retryTransientFailureOnce,
    retryDelay: (attemptIndex) => Math.min(1000 * 2 ** attemptIndex, 10_000),
  });
}

export const VAULT_HISTORY_QUERY_POLICY = {
  staleTime: 60_000,
  refetchInterval: 60_000,
} as const;

/**
 * Fetches one deployment-aware history document for both tranches. TanStack
 * Query keeps the last successful document available when a background
 * refresh fails. Every successful response is accepted so the UI fails closed
 * when the backend reports incomplete or stale indexer coverage.
 */
export function usePerpsVaultHistory(range: VaultHistoryRange = '7d', enabled = true): UseQueryResult<ApiResponse<VaultHistory>, PlethApiError> {
  return useQuery<ApiResponse<VaultHistory>, PlethApiError>({
    queryKey: apiQueryKeys.perps.vaultHistory(range),
    enabled,
    queryFn: async ({ signal }) => unwrapResult(await perpsApi.getPerpsVaultHistory(signal, range)),
    staleTime: VAULT_HISTORY_QUERY_POLICY.staleTime,
    refetchInterval: VAULT_HISTORY_QUERY_POLICY.refetchInterval,
    retry: retryTransientFailureOnce,
    retryDelay: (attemptIndex) => Math.min(1000 * 2 ** attemptIndex, 10_000),
  });
}
