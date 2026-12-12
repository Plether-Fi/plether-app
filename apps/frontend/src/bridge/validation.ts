import { Result } from 'better-result'
import { formatUnits, isAddress, isAddressEqual, parseUnits, zeroAddress, type Address } from 'viem'
import {
  BRIDGE_ALLOWED_APPROVAL_SPENDERS_BY_CHAIN,
  BRIDGE_ALLOWED_TX_TARGETS_BY_CHAIN,
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_ADDRESS,
  BRIDGE_DESTINATION_USDG_DECIMALS,
  BRIDGE_MAX_NATIVE_VALUE_WEI_BY_CHAIN,
  BRIDGE_PRICE_IMPACT_BLOCK_BPS,
  BRIDGE_PRICE_IMPACT_CONFIRM_BPS,
  BRIDGE_PRICE_IMPACT_WARNING_BPS,
  getBridgeToken,
} from './registry'
import {
  BridgeValidationError,
  type BridgePriceImpactAssessment,
  type BridgeQuote,
  type BridgeQuoteRequest,
} from './types'

export interface PriceImpactThresholds {
  warningBps: number
  confirmBps: number
  blockBps: number
}

export const DEFAULT_PRICE_IMPACT_THRESHOLDS: PriceImpactThresholds = {
  warningBps: BRIDGE_PRICE_IMPACT_WARNING_BPS,
  confirmBps: BRIDGE_PRICE_IMPACT_CONFIRM_BPS,
  blockBps: BRIDGE_PRICE_IMPACT_BLOCK_BPS,
}

export function isBridgeQuoteExpired(quote: BridgeQuote, nowMs: number = Date.now()): boolean {
  return nowMs >= quote.expiresAtMs
}

export function validateBridgeQuote(
  quote: Omit<BridgeQuote, 'toChainId'> & { toChainId: number },
  expected: BridgeQuoteRequest,
  nowMs: number = Date.now(),
): Result<BridgeQuote, BridgeValidationError> {
  if (quote.toChainId !== BRIDGE_DESTINATION_CHAIN_ID) {
    return Result.err(new BridgeValidationError({
      code: 'WRONG_DESTINATION_CHAIN',
      message: 'Quote destination chain does not match Arbitrum One.',
    }))
  }
  const validatedQuote: BridgeQuote = {
    ...quote,
    toChainId: BRIDGE_DESTINATION_CHAIN_ID,
  }
  if (!isAddress(quote.toToken) || !isAddressEqual(quote.toToken, BRIDGE_DESTINATION_USDG_ADDRESS)) {
    return Result.err(new BridgeValidationError({
      code: 'WRONG_DESTINATION_TOKEN',
      message: 'Quote destination token does not match Arbitrum USDG.',
    }))
  }
  if (quote.fromChainId !== expected.fromChainId) {
    return Result.err(new BridgeValidationError({
      code: 'WRONG_ORIGIN_CHAIN',
      message: 'Quote origin network does not match the selected network.',
    }))
  }
  if (!isAddress(quote.fromToken) || !isAddressEqual(quote.fromToken, expected.fromToken)) {
    return Result.err(new BridgeValidationError({
      code: 'WRONG_ORIGIN_TOKEN',
      message: 'Quote origin token does not match the selected stablecoin.',
    }))
  }
  if (
    !isAddress(quote.fromAddress) ||
    !isAddressEqual(quote.fromAddress, expected.fromAddress) ||
    !isAddress(quote.toAddress) ||
    !isAddressEqual(quote.toAddress, expected.fromAddress)
  ) {
    return Result.err(new BridgeValidationError({
      code: 'WRONG_RECIPIENT',
      message: 'Quote sender or recipient does not match the connected Owner Wallet.',
    }))
  }
  if (quote.depositMode === 'atomic_margin') {
    if (
      !expected.beneficiary ||
      !isAddress(expected.beneficiary) ||
      isAddressEqual(expected.beneficiary, zeroAddress) ||
      !quote.beneficiary ||
      !isAddress(quote.beneficiary) ||
      !isAddressEqual(quote.beneficiary, expected.beneficiary)
    ) {
      return Result.err(new BridgeValidationError({
        code: 'WRONG_BENEFICIARY',
        message: 'Quote Margin Account recipient does not match your verified Trading Account.',
      }))
    }
    if (
      !quote.depositAdapterAddress ||
      !isAddress(quote.depositAdapterAddress) ||
      isAddressEqual(quote.depositAdapterAddress, zeroAddress) ||
      (expected.expectedAdapterAddress &&
        !isAddressEqual(quote.depositAdapterAddress, expected.expectedAdapterAddress))
    ) {
      return Result.err(new BridgeValidationError({
        code: 'WRONG_ADAPTER',
        message: 'Quote deposit adapter address does not match Plether configuration.',
      }))
    }
  }
  if (quote.fromAmount !== expected.fromAmount.toString()) {
    return Result.err(new BridgeValidationError({
      code: 'AMOUNT_MISMATCH',
      message: 'Quote input amount does not match the requested amount.',
    }))
  }

  let toAmount: bigint
  let toAmountMin: bigint
  let txValue: bigint
  try {
    toAmount = BigInt(quote.toAmount)
    toAmountMin = BigInt(quote.toAmountMin)
    txValue = BigInt(quote.transactionRequest.value)
  } catch {
    return Result.err(new BridgeValidationError({
      code: 'INVALID_QUOTE_NUMBERS',
      message: 'Quote returned unreadable token or value amounts.',
    }))
  }
  if (toAmount <= 0n || toAmountMin <= 0n || toAmountMin > toAmount) {
    return Result.err(new BridgeValidationError({
      code: 'INVALID_OUTPUT_AMOUNT',
      message: 'Quote returned an invalid USDG output estimate.',
    }))
  }
  const maxNativeValue = BRIDGE_MAX_NATIVE_VALUE_WEI_BY_CHAIN[expected.fromChainId]
  if (txValue < 0n || txValue > maxNativeValue) {
    return Result.err(new BridgeValidationError({
      code: txValue < 0n ? 'INVALID_TX_VALUE' : 'EXCESSIVE_TX_VALUE',
      message: 'Quote native gas fee value exceeds Plether safety bounds.',
    }))
  }
  if (
    quote.transactionRequest.chainId !== expected.fromChainId ||
    !isAddress(quote.transactionRequest.to) ||
    isAddressEqual(quote.transactionRequest.to, zeroAddress) ||
    !/^0x[0-9a-fA-F]{2,}$/.test(quote.transactionRequest.data)
  ) {
    return Result.err(new BridgeValidationError({
      code: 'INVALID_TRANSACTION_REQUEST',
      message: 'Quote returned an invalid origin transaction request.',
    }))
  }
  const allowedTargets = BRIDGE_ALLOWED_TX_TARGETS_BY_CHAIN[expected.fromChainId]
  if (!allowedTargets.has(quote.transactionRequest.to.toLowerCase())) {
    return Result.err(new BridgeValidationError({
      code: 'UNTRUSTED_TRANSACTION_TARGET',
      message: 'Quote transaction target is not an approved bridge router.',
    }))
  }
  if (
    quote.approvalAddress !== null &&
    (!isAddress(quote.approvalAddress) || isAddressEqual(quote.approvalAddress, zeroAddress))
  ) {
    return Result.err(new BridgeValidationError({
      code: 'INVALID_APPROVAL_ADDRESS',
      message: 'Quote returned an invalid token approval spender.',
    }))
  }
  const allowedSpenders = BRIDGE_ALLOWED_APPROVAL_SPENDERS_BY_CHAIN[expected.fromChainId]
  if (quote.approvalAddress !== null && !allowedSpenders.has(quote.approvalAddress.toLowerCase())) {
    return Result.err(new BridgeValidationError({
      code: 'UNTRUSTED_APPROVAL_SPENDER',
      message: 'Quote token approval spender is not an approved bridge router.',
    }))
  }
  if (isBridgeQuoteExpired(validatedQuote, nowMs)) {
    return Result.err(new BridgeValidationError({
      code: 'QUOTE_EXPIRED',
      message: 'This bridge quote has expired. Refresh to review a new quote.',
    }))
  }
  return Result.ok(validatedQuote)
}

export function assessBridgePriceImpact(
  quote: BridgeQuote,
  thresholds: PriceImpactThresholds = DEFAULT_PRICE_IMPACT_THRESHOLDS,
): BridgePriceImpactAssessment {
  const fromUsd = Number(quote.fromAmountUsd)
  const toUsd = Number(quote.toAmountUsd)
  let impactBps: number | null = null

  if (Number.isFinite(fromUsd) && fromUsd > 0 && Number.isFinite(toUsd) && toUsd >= 0) {
    impactBps = Math.round(((fromUsd - toUsd) / fromUsd) * 10_000)
  } else {
    const token = getBridgeToken(quote.fromChainId, quote.fromToken)
    if (token) {
      try {
        const normalizedFrom = Number(formatUnits(BigInt(quote.fromAmount), token.decimals))
        const normalizedTo = Number(formatUnits(BigInt(quote.toAmount), BRIDGE_DESTINATION_USDG_DECIMALS))
        if (Number.isFinite(normalizedFrom) && normalizedFrom > 0 && Number.isFinite(normalizedTo) && normalizedTo >= 0) {
          impactBps = Math.round(((normalizedFrom - normalizedTo) / normalizedFrom) * 10_000)
        }
      } catch {
        impactBps = null
      }
    }
  }

  if (impactBps === null) return { impactBps: null, level: 'normal' }
  if (impactBps > thresholds.blockBps) return { impactBps, level: 'blocked' }
  if (impactBps > thresholds.confirmBps) return { impactBps, level: 'confirm' }
  if (impactBps > thresholds.warningBps) return { impactBps, level: 'warning' }
  return { impactBps, level: 'normal' }
}

export function computeDepositableBridgeAmount(params: {
  reportedReceivedAmount?: string
  preBridgeBalance: bigint
  currentOwnerBalance: bigint
}): bigint {
  const { reportedReceivedAmount, preBridgeBalance, currentOwnerBalance } = params
  if (currentOwnerBalance <= 0n) return 0n
  let targetAmount = 0n
  if (reportedReceivedAmount && /^[1-9]\d*$/.test(reportedReceivedAmount)) {
    targetAmount = BigInt(reportedReceivedAmount)
  } else if (currentOwnerBalance > preBridgeBalance) {
    targetAmount = currentOwnerBalance - preBridgeBalance
  }
  if (targetAmount <= 0n) return 0n
  return targetAmount <= currentOwnerBalance ? targetAmount : currentOwnerBalance
}

export function isBridgeTokenMatchedAddress(actual: Address | undefined, expected: Address): boolean {
  if (!actual || !isAddress(actual)) return false
  return isAddressEqual(actual, expected)
}

export function parseBridgeTokenInput(raw: string, decimals: number): bigint {
  const trimmed = raw.trim()
  if (!trimmed || trimmed === '.') return 0n
  if (!/^\d*(?:\.\d*)?$/.test(trimmed)) return 0n
  const [wholePart = '0', fractionalPart = ''] = trimmed.split('.')
  if (fractionalPart.length > decimals) return 0n
  try {
    return parseUnits(`${wholePart || '0'}${fractionalPart ? `.${fractionalPart}` : ''}`, decimals)
  } catch {
    return 0n
  }
}

export function formatBridgeTokenAmount(atoms: bigint | undefined, decimals: number, maxFractionDigits = 2): string {
  if (atoms === undefined) return '--'
  if (atoms === 0n) return '0.00'
  const numeric = Number(formatUnits(atoms, decimals))
  if (!Number.isFinite(numeric)) return '--'
  if (numeric > 0 && numeric < 0.01) return '<0.01'
  return numeric.toLocaleString('en-US', {
    minimumFractionDigits: Math.min(2, maxFractionDigits),
    maximumFractionDigits: maxFractionDigits,
  })
}

export function formatBridgeDuration(seconds: number): string {
  if (!Number.isFinite(seconds) || seconds <= 0) return '< 15s'
  if (seconds < 60) return `~${String(Math.max(5, Math.round(seconds)))}s`
  const minutes = Math.ceil(seconds / 60)
  return `~${String(minutes)} min`
}

function normalizeTokenBalanceTo18Decimals(raw: bigint, decimals: number): bigint {
  if (raw <= 0n) return 0n
  if (decimals === 18) return raw
  if (decimals < 18) return raw * 10n ** BigInt(18 - decimals)
  return raw / 10n ** BigInt(decimals - 18)
}

export function sortBridgeTokensByBalance<T extends { readonly address: string; readonly decimals: number }>(
  tokens: readonly T[],
  balances?: ReadonlyMap<string, bigint>,
): T[] {
  if (!balances || balances.size === 0) return [...tokens]
  return [...tokens].sort((a, b) => {
    const aRaw = balances.get(a.address.toLowerCase()) ?? 0n
    const bRaw = balances.get(b.address.toLowerCase()) ?? 0n
    const aHasBalance = aRaw > 0n
    const bHasBalance = bRaw > 0n
    if (aHasBalance !== bHasBalance) return aHasBalance ? -1 : 1
    if (!aHasBalance) return 0
    const aNorm = normalizeTokenBalanceTo18Decimals(aRaw, a.decimals)
    const bNorm = normalizeTokenBalanceTo18Decimals(bRaw, b.decimals)
    if (aNorm === bNorm) return 0
    return aNorm > bNorm ? -1 : 1
  })
}
