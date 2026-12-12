import { useEffect, useMemo, useState } from 'react'
import { useQuery } from '@tanstack/react-query'
import { Result } from 'better-result'
import type { Address } from 'viem'
import { bridgeClient } from '../bridge/client'
import { BRIDGE_DEFAULT_SLIPPAGE_BPS } from '../bridge/registry'
import {
  BridgeValidationError,
  type BridgeApiError,
  type BridgeOriginChainId,
  type BridgePriceImpactAssessment,
  type BridgeQuote,
} from '../bridge/types'
import {
  assessBridgePriceImpact,
  DEFAULT_PRICE_IMPACT_THRESHOLDS,
  isBridgeQuoteExpired,
  type PriceImpactThresholds,
} from '../bridge/validation'

const QUOTE_DEBOUNCE_MS = 400
const QUOTE_REFRESH_INTERVAL_MS = 20_000

export interface UseBridgeQuoteParams {
  enabled: boolean
  paused?: boolean
  fromChainId: BridgeOriginChainId
  fromToken?: Address
  fromAmount: bigint
  fromAddress?: Address
  beneficiary?: Address
  expectedAdapterAddress?: Address
  slippageBps?: number
  thresholds?: PriceImpactThresholds
}

export interface UseBridgeQuoteResult {
  quote: BridgeQuote | undefined
  error: BridgeApiError | undefined
  isLoading: boolean
  isFetching: boolean
  isDebouncing: boolean
  isStale: boolean
  priceImpact: BridgePriceImpactAssessment | null
  refetch: () => void
}

export function useBridgeQuote({
  enabled,
  paused = false,
  fromChainId,
  fromToken,
  fromAmount,
  fromAddress,
  beneficiary,
  expectedAdapterAddress,
  slippageBps = BRIDGE_DEFAULT_SLIPPAGE_BPS,
  thresholds = DEFAULT_PRICE_IMPACT_THRESHOLDS,
}: UseBridgeQuoteParams): UseBridgeQuoteResult {
  const [debouncedAmount, setDebouncedAmount] = useState<bigint>(fromAmount)
  const [nowMs, setNowMs] = useState<number>(() => Date.now())

  useEffect(() => {
    const timer = window.setTimeout(() => {
      setDebouncedAmount(fromAmount)
    }, fromAmount === 0n ? 0 : QUOTE_DEBOUNCE_MS)
    return () => {
      window.clearTimeout(timer)
    }
  }, [fromAmount])

  const canQuery = Boolean(
    enabled &&
    !paused &&
    fromToken &&
    fromAddress &&
    debouncedAmount > 0n,
  )

  const query = useQuery<Result<BridgeQuote, BridgeApiError>>({
    queryKey: [
      'plether',
      'bridge',
      'quote',
      fromChainId,
      fromToken?.toLowerCase() ?? '',
      debouncedAmount.toString(),
      fromAddress?.toLowerCase() ?? '',
      beneficiary?.toLowerCase() ?? '',
      expectedAdapterAddress?.toLowerCase() ?? '',
      slippageBps,
    ],
    enabled: canQuery,
    retry: false,
    staleTime: 15_000,
    refetchInterval: canQuery ? QUOTE_REFRESH_INTERVAL_MS : false,
    refetchOnWindowFocus: false,
    queryFn: ({ signal }) => {
      if (!fromToken || !fromAddress) {
        return Promise.resolve(Result.err(new BridgeValidationError({
          code: 'MISSING_QUOTE_INPUTS',
          message: 'Connect a wallet and choose a stablecoin to request a quote.',
        })))
      }
      return bridgeClient.getQuote(
        {
          fromChainId,
          fromToken,
          fromAmount: debouncedAmount,
          fromAddress,
          beneficiary,
          expectedAdapterAddress,
          slippageBps,
        },
        signal,
      )
    },
  })

  const quote = query.data && Result.isOk(query.data) ? query.data.value : undefined
  const error = query.data && Result.isError(query.data) ? query.data.error : undefined

  useEffect(() => {
    if (!quote) return undefined
    const remainingMs = Math.max(0, quote.expiresAtMs - Date.now())
    const timer = window.setTimeout(() => {
      setNowMs(Date.now())
    }, remainingMs + 50)
    return () => {
      window.clearTimeout(timer)
    }
  }, [quote])

  const isStale = quote ? isBridgeQuoteExpired(quote, nowMs) : false
  const priceImpact = useMemo(
    () => (quote ? assessBridgePriceImpact(quote, thresholds) : null),
    [quote, thresholds],
  )

  return {
    quote: fromAmount === 0n ? undefined : quote,
    error: fromAmount === 0n ? undefined : error,
    isLoading: canQuery && query.isLoading,
    isFetching: canQuery && query.isFetching,
    isDebouncing: fromAmount !== debouncedAmount && fromAmount > 0n,
    isStale,
    priceImpact,
    refetch: () => {
      setNowMs(Date.now())
      void query.refetch()
    },
  }
}
