import { TaggedError } from 'better-result'
import type { Result } from 'better-result'
import type { Address, Hex } from 'viem'

export type BridgeOriginChainId =
  | 42161
  | 1
  | 8453
  | 10
  | 137
  | 56
  | 43114
  | 57073
  | 59144

export type RelayDepositChainId = BridgeOriginChainId | 792703809 | 728126428

export type RelayChainVmType = 'evm' | 'svm' | 'tvm'

export interface RelayDepositTokenDefinition {
  symbol: string
  name: string
  address: string
  decimals: number
}

export interface RelayDepositChainDefinition {
  chainId: RelayDepositChainId
  name: string
  shortName: string
  vmType: RelayChainVmType
  explorerBaseUrl: string
  tokens: readonly RelayDepositTokenDefinition[]
  feeNote?: string
}

export interface BridgeTokenDefinition {
  symbol: string
  name: string
  address: Address
  decimals: number
  requiresZeroApprovalReset?: boolean
}

export interface BridgeChainDefinition {
  chainId: BridgeOriginChainId
  name: string
  shortName: string
  nativeSymbol: string
  nativeDecimals: number
  explorerBaseUrl: string
  isSameChainSwap?: boolean
  tokens: readonly BridgeTokenDefinition[]
}

export type BridgeDepositMode = 'atomic_margin' | 'owner_wallet'

export interface BridgeRuntimeConfig {
  enabled: boolean
  provider: 'lifi'
  depositMode?: BridgeDepositMode
  depositAdapterAddress?: Address | null
  depositAddressEnabled?: boolean
  depositAddressProvider?: 'relay'
  allowedDepositAddressChainIds?: readonly RelayDepositChainId[]
  destinationChainId: 42161
  destinationToken: Address
  allowedOriginChainIds: readonly BridgeOriginChainId[]
  defaultSlippageBps: number
  maxSlippageBps: number
  priceImpactWarningBps: number
  priceImpactConfirmBps: number
  priceImpactBlockBps: number
  quoteTtlMs: number
}

export interface BridgeQuoteRequest {
  fromChainId: BridgeOriginChainId
  fromToken: Address
  fromAmount: bigint
  fromAddress: Address
  beneficiary?: Address
  expectedAdapterAddress?: Address
  slippageBps?: number
}

export interface BridgeTransactionRequest {
  chainId: number
  to: Address
  data: Hex
  value: string
  gasLimit?: string
}

export interface BridgeQuote {
  id: string
  provider: 'lifi'
  depositMode?: BridgeDepositMode
  beneficiary?: Address
  depositAdapterAddress?: Address
  tool: string
  toolName: string
  fromChainId: number
  toChainId: 42161
  fromToken: Address
  toToken: Address
  fromAddress: Address
  toAddress: Address
  fromAmount: string
  toAmount: string
  toAmountMin: string
  approvalAddress: Address | null
  executionDurationSeconds: number
  gasCostsUsd: string
  feeCostsUsd: string
  fromAmountUsd: string
  toAmountUsd: string
  transactionRequest: BridgeTransactionRequest
  quotedAtMs: number
  expiresAtMs: number
}

export type BridgeTransferStatusValue = 'NOT_FOUND' | 'PENDING' | 'DONE' | 'FAILED'

export type BridgeTransferSubstatusValue =
  | 'WAIT_SOURCE_CONFIRMATIONS'
  | 'WAIT_DESTINATION_TRANSACTION'
  | 'BRIDGE_NOT_AVAILABLE'
  | 'COMPLETED'
  | 'PARTIAL'
  | 'REFUNDED'
  | 'UNKNOWN'

export interface BridgeStatus {
  status: BridgeTransferStatusValue
  substatus: BridgeTransferSubstatusValue
  substatusMessage?: string
  sending: {
    txHash: Hex
    txLink?: string
    chainId: number
    amount?: string
  }
  receiving?: {
    txHash?: Hex
    txLink?: string
    chainId: number
    amount?: string
    token?: {
      address: Address
      symbol: string
      decimals: number
    }
  }
}

export interface BridgeStatusRequest {
  txHash: Hex
  fromChainId: BridgeOriginChainId
  bridge?: string
}

export interface PendingBridgeRecord {
  ownerAddress: Address
  depositMode?: BridgeDepositMode
  beneficiary?: Address
  depositAdapterAddress?: Address
  originTxHash: Hex
  fromChainId: BridgeOriginChainId
  fromToken: Address
  fromTokenSymbol: string
  fromTokenDecimals: number
  fromAmount: string
  tool: string
  toolName: string
  expectedUsdgAmount: string
  expectedUsdgMin: string
  preBridgeArbUsdgBalance: string
  createdAtMs: number
  lastStatus?: BridgeStatus
}

export type BridgePriceImpactLevel = 'normal' | 'warning' | 'confirm' | 'blocked'

export interface BridgePriceImpactAssessment {
  impactBps: number | null
  level: BridgePriceImpactLevel
}

export class BridgeDisabledError extends TaggedError('BridgeDisabledError')<{
  message: string
}>() {
  constructor(message = 'Deposit bridging is temporarily unavailable.') {
    super({ message })
  }
}

export class BridgeRouteUnavailableError extends TaggedError('BridgeRouteUnavailableError')<{
  message: string
}>() {
  constructor(message = 'No bridge route is currently available for this pair and amount.') {
    super({ message })
  }
}

export class BridgeRateLimitedError extends TaggedError('BridgeRateLimitedError')<{
  message: string
}>() {
  constructor(message = 'Bridge quote service is busy. Try again in a moment.') {
    super({ message })
  }
}

export class BridgeValidationError extends TaggedError('BridgeValidationError')<{
  code: string
  message: string
}>() {}

export class BridgeNetworkError extends TaggedError('BridgeNetworkError')<{
  status?: number
  message: string
  cause?: unknown
}>() {
  constructor(args: { status?: number; message?: string; cause?: unknown }) {
    super({
      status: args.status,
      message: args.message ?? 'Could not reach the bridge service. Try again.',
      cause: args.cause,
    })
  }
}

export type BridgeApiError =
  | BridgeDisabledError
  | BridgeRouteUnavailableError
  | BridgeRateLimitedError
  | BridgeValidationError
  | BridgeNetworkError

export interface RelayDepositAddressRequest {
  originChainId: RelayDepositChainId
  originToken: string
  recipient: Address
  refundTo?: string
  amount?: bigint
  slippageBps?: number
}

export interface RelayDepositAddressQuote {
  provider: 'relay'
  requestId: string
  depositAddress: string
  depositAddressType: 'open' | 'strict'
  depositAddressId?: string
  originChainId: RelayDepositChainId
  originToken: string
  destinationChainId: 42161
  destinationToken: Address
  recipient: Address
  refundTo: string
  referenceAmount: string
  estimatedUsdgAmount: string
  minimumUsdgAmount: string
  estimatedUsdgFormatted: string
  relayerFeeUsd: string
  gasFeeUsd: string
  totalImpactPercent: string
  timeEstimateSeconds: number
  createdAtMs: number
  expiresAtMs: number
}

export type RelayDepositAddressStatusValue =
  | 'waiting'
  | 'depositing'
  | 'pending'
  | 'submitted'
  | 'success'
  | 'failure'
  | 'refund'

export interface RelayDepositAddressStatus {
  provider: 'relay'
  status: RelayDepositAddressStatusValue
  requestId: string
  supersededByRequestId?: string
  originTxHash?: string
  destinationTxHash?: string
  receivedUsdgAmount?: string
  revertReason: string | null
  updatedAtMs: number
}

export interface ActiveDepositAddressRecord {
  ownerAddress: Address
  originChainId: RelayDepositChainId
  originToken: string
  originTokenSymbol: string
  originTokenDecimals: number
  depositAddress: string
  depositAddressType: 'open' | 'strict'
  requestId: string
  refundTo: string
  estimatedUsdgFormatted: string
  relayerFeeUsd: string
  gasFeeUsd: string
  timeEstimateSeconds: number
  preBridgeArbUsdgBalance: string
  createdAtMs: number
  expiresAtMs: number
  lastStatus?: RelayDepositAddressStatus
}

export interface BridgeProvider {
  readonly name: 'lifi'
  getConfig(signal?: AbortSignal): Promise<Result<BridgeRuntimeConfig, BridgeApiError>>
  getQuote(request: BridgeQuoteRequest, signal?: AbortSignal): Promise<Result<BridgeQuote, BridgeApiError>>
  getStatus(request: BridgeStatusRequest, signal?: AbortSignal): Promise<Result<BridgeStatus, BridgeApiError>>
  createDepositAddress(
    request: RelayDepositAddressRequest,
    signal?: AbortSignal,
  ): Promise<Result<RelayDepositAddressQuote, BridgeApiError>>
  getDepositAddressStatus(
    request: { requestId: string; depositAddress?: string },
    signal?: AbortSignal,
  ): Promise<Result<RelayDepositAddressStatus, BridgeApiError>>
}
