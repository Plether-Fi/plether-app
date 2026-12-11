import { Result } from 'better-result'
import { isAddress, isAddressEqual } from 'viem'
import {
  BRIDGE_DEFAULT_SLIPPAGE_BPS,
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_ADDRESS,
  isValidDepositOriginAddress,
} from './registry'
import {
  BridgeDisabledError,
  BridgeNetworkError,
  BridgeRateLimitedError,
  BridgeRouteUnavailableError,
  BridgeValidationError,
  type BridgeApiError,
  type BridgeProvider,
  type BridgeQuote,
  type BridgeQuoteRequest,
  type BridgeRuntimeConfig,
  type BridgeStatus,
  type BridgeStatusRequest,
  type RelayDepositAddressQuote,
  type RelayDepositAddressRequest,
  type RelayDepositAddressStatus,
} from './types'
import { validateBridgeQuote } from './validation'

interface EdgeErrorPayload {
  error?: {
    code?: string
    message?: string
  }
}

async function readErrorPayload(response: Response): Promise<{ code?: string; message?: string }> {
  try {
    const parsed = (await response.json()) as EdgeErrorPayload
    return {
      code: typeof parsed.error?.code === 'string' ? parsed.error.code : undefined,
      message: typeof parsed.error?.message === 'string' ? parsed.error.message : undefined,
    }
  } catch {
    return {}
  }
}

function mapHttpError(status: number, payload: { code?: string; message?: string }): BridgeApiError {
  if (status === 503 && (payload.code === 'BRIDGE_DISABLED' || payload.code === 'DEPOSIT_ADDRESS_DISABLED')) {
    return new BridgeDisabledError(payload.message)
  }
  if (status === 404 || payload.code === 'BRIDGE_ROUTE_UNAVAILABLE') {
    return new BridgeRouteUnavailableError(payload.message)
  }
  if (status === 429 || payload.code === 'BRIDGE_RATE_LIMITED') {
    return new BridgeRateLimitedError(payload.message)
  }
  if (status === 400 || payload.code === 'BRIDGE_QUOTE_VALIDATION_FAILED') {
    return new BridgeValidationError({
      code: payload.code ?? 'INVALID_REQUEST',
      message: payload.message ?? 'Invalid bridge quote parameters.',
    })
  }
  return new BridgeNetworkError({
    status,
    message: payload.message ?? 'Could not reach the bridge service. Try again.',
  })
}

export function createBridgeClient(basePath = '/api/bridge/v1'): BridgeProvider {
  const normalizedBase = basePath.replace(/\/+$/, '')

  return {
    name: 'lifi',

    async getConfig(signal?: AbortSignal): Promise<Result<BridgeRuntimeConfig, BridgeApiError>> {
      let response: Response
      try {
        response = await fetch(`${normalizedBase}/config`, {
          method: 'GET',
          headers: { Accept: 'application/json' },
          cache: 'no-store',
          signal,
        })
      } catch (cause) {
        return Result.err(new BridgeNetworkError({ cause }))
      }
      if (!response.ok) {
        return Result.err(mapHttpError(response.status, await readErrorPayload(response)))
      }
      try {
        const data = (await response.json()) as BridgeRuntimeConfig
        return Result.ok(data)
      } catch (cause) {
        return Result.err(new BridgeNetworkError({
          status: response.status,
          message: 'Bridge configuration could not be parsed.',
          cause,
        }))
      }
    },

    async getQuote(
      request: BridgeQuoteRequest,
      signal?: AbortSignal,
    ): Promise<Result<BridgeQuote, BridgeApiError>> {
      const params = new URLSearchParams({
        fromChain: String(request.fromChainId),
        fromToken: request.fromToken,
        fromAmount: request.fromAmount.toString(),
        fromAddress: request.fromAddress,
        slippageBps: String(request.slippageBps ?? BRIDGE_DEFAULT_SLIPPAGE_BPS),
      })
      if (request.beneficiary) {
        params.set('beneficiary', request.beneficiary)
      }

      let response: Response
      try {
        response = await fetch(`${normalizedBase}/quote?${params.toString()}`, {
          method: 'GET',
          headers: { Accept: 'application/json' },
          cache: 'no-store',
          signal,
        })
      } catch (cause) {
        return Result.err(new BridgeNetworkError({ cause }))
      }
      if (!response.ok) {
        return Result.err(mapHttpError(response.status, await readErrorPayload(response)))
      }
      let quote: BridgeQuote
      try {
        quote = (await response.json()) as BridgeQuote
      } catch (cause) {
        return Result.err(new BridgeNetworkError({
          status: response.status,
          message: 'Bridge quote could not be parsed.',
          cause,
        }))
      }
      return validateBridgeQuote(quote, request)
    },

    async getStatus(
      request: BridgeStatusRequest,
      signal?: AbortSignal,
    ): Promise<Result<BridgeStatus, BridgeApiError>> {
      const params = new URLSearchParams({
        txHash: request.txHash,
        fromChain: String(request.fromChainId),
      })
      if (request.bridge) params.set('bridge', request.bridge)

      let response: Response
      try {
        response = await fetch(`${normalizedBase}/status?${params.toString()}`, {
          method: 'GET',
          headers: { Accept: 'application/json' },
          cache: 'no-store',
          signal,
        })
      } catch (cause) {
        return Result.err(new BridgeNetworkError({ cause }))
      }
      if (!response.ok) {
        return Result.err(mapHttpError(response.status, await readErrorPayload(response)))
      }
      try {
        const status = (await response.json()) as BridgeStatus
        return Result.ok(status)
      } catch (cause) {
        return Result.err(new BridgeNetworkError({
          status: response.status,
          message: 'Bridge status could not be parsed.',
          cause,
        }))
      }
    },

    async createDepositAddress(
      request: RelayDepositAddressRequest,
      signal?: AbortSignal,
    ): Promise<Result<RelayDepositAddressQuote, BridgeApiError>> {
      let response: Response
      try {
        response = await fetch(`${normalizedBase}/deposit-address`, {
          method: 'POST',
          headers: {
            Accept: 'application/json',
            'Content-Type': 'application/json',
          },
          cache: 'no-store',
          signal,
          body: JSON.stringify({
            originChainId: request.originChainId,
            originToken: request.originToken,
            recipient: request.recipient,
            ...(request.refundTo ? { refundTo: request.refundTo } : {}),
            ...(request.amount !== undefined && request.amount > 0n ? { amount: request.amount.toString() } : {}),
            ...(request.slippageBps !== undefined ? { slippageBps: request.slippageBps } : {}),
          }),
        })
      } catch (cause) {
        return Result.err(new BridgeNetworkError({ cause }))
      }
      if (!response.ok) {
        return Result.err(mapHttpError(response.status, await readErrorPayload(response)))
      }
      let quote: Omit<RelayDepositAddressQuote, 'destinationChainId'> & { destinationChainId: number }
      try {
        quote = (await response.json()) as Omit<RelayDepositAddressQuote, 'destinationChainId'> & { destinationChainId: number }
      } catch (cause) {
        return Result.err(new BridgeNetworkError({
          status: response.status,
          message: 'Deposit address response could not be parsed.',
          cause,
        }))
      }
      if (
        quote.destinationChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
        !isAddress(quote.destinationToken) ||
        !isAddressEqual(quote.destinationToken, BRIDGE_DESTINATION_USDG_ADDRESS) ||
        !isAddress(quote.recipient) ||
        !isAddressEqual(quote.recipient, request.recipient) ||
        !isValidDepositOriginAddress(request.originChainId, quote.depositAddress)
      ) {
        return Result.err(new BridgeValidationError({
          code: 'DEPOSIT_ADDRESS_VALIDATION_FAILED',
          message: 'Deposit address failed Plether safety validation.',
        }))
      }
      return Result.ok({ ...quote, destinationChainId: BRIDGE_DESTINATION_CHAIN_ID })
    },

    async getDepositAddressStatus(
      request: { requestId: string; depositAddress?: string },
      signal?: AbortSignal,
    ): Promise<Result<RelayDepositAddressStatus, BridgeApiError>> {
      const params = new URLSearchParams({ requestId: request.requestId })
      if (request.depositAddress) params.set('depositAddress', request.depositAddress)
      let response: Response
      try {
        response = await fetch(`${normalizedBase}/deposit-address/status?${params.toString()}`, {
          method: 'GET',
          headers: { Accept: 'application/json' },
          cache: 'no-store',
          signal,
        })
      } catch (cause) {
        return Result.err(new BridgeNetworkError({ cause }))
      }
      if (!response.ok) {
        return Result.err(mapHttpError(response.status, await readErrorPayload(response)))
      }
      try {
        const status = (await response.json()) as RelayDepositAddressStatus
        return Result.ok(status)
      } catch (cause) {
        return Result.err(new BridgeNetworkError({
          status: response.status,
          message: 'Deposit status could not be parsed.',
          cause,
        }))
      }
    },
  }
}

export const bridgeClient: BridgeProvider = createBridgeClient()
