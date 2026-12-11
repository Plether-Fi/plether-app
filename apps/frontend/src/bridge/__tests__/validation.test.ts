import { describe, expect, it } from 'vitest'
import { Result } from 'better-result'
import type { Address } from 'viem'
import {
  BRIDGE_DESTINATION_USDG_ADDRESS,
  BRIDGE_ORIGIN_CHAINS,
  getBridgeChain,
  getBridgeExplorerTxUrl,
  getBridgeToken,
  getDepositAddressExplorerTxUrl,
  isValidSolanaAddress,
  isValidTronAddress,
  RELAY_SOLANA_CHAIN_ID,
  RELAY_TRON_CHAIN_ID,
} from '../registry'
import type { BridgeQuote, BridgeQuoteRequest } from '../types'
import {
  assessBridgePriceImpact,
  computeDepositableBridgeAmount,
  formatBridgeDuration,
  formatBridgeTokenAmount,
  isBridgeQuoteExpired,
  parseBridgeTokenInput,
  validateBridgeQuote,
} from '../validation'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const BASE_USDC: Address = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913'
const ROUTER: Address = '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE'

function sampleRequest(overrides: Partial<BridgeQuoteRequest> = {}): BridgeQuoteRequest {
  return {
    fromChainId: 8453,
    fromToken: BASE_USDC,
    fromAmount: 100_000_000n,
    fromAddress: OWNER,
    slippageBps: 50,
    ...overrides,
  }
}

function sampleQuote(overrides: Partial<BridgeQuote> = {}): BridgeQuote {
  return {
    id: 'quote-1',
    provider: 'lifi',
    tool: 'across',
    toolName: 'Across',
    fromChainId: 8453,
    toChainId: 42161,
    fromToken: BASE_USDC,
    toToken: BRIDGE_DESTINATION_USDG_ADDRESS,
    fromAddress: OWNER,
    toAddress: OWNER,
    fromAmount: '100000000',
    toAmount: '99850000',
    toAmountMin: '99350000',
    approvalAddress: ROUTER,
    executionDurationSeconds: 15,
    gasCostsUsd: '0.02',
    feeCostsUsd: '0.10',
    fromAmountUsd: '100.00',
    toAmountUsd: '99.85',
    transactionRequest: {
      chainId: 8453,
      to: ROUTER,
      data: '0xdeadbeef',
      value: '0',
      gasLimit: '250000',
    },
    quotedAtMs: 1_000_000,
    expiresAtMs: 1_030_000,
    ...overrides,
  }
}

describe('bridge registry', () => {
  it('includes all 9 approved origin chains and excludes Arbitrum USDG as an origin token', () => {
    expect(BRIDGE_ORIGIN_CHAINS.map((chain) => chain.chainId)).toEqual([
      42161, 1, 8453, 10, 137, 56, 43114, 57073, 59144,
    ])
    expect(getBridgeToken(42161, BRIDGE_DESTINATION_USDG_ADDRESS)).toBeUndefined()
    expect(getBridgeToken(1, '0xdAC17F958D2ee523a2206206994597C13D831ec7')?.requiresZeroApprovalReset).toBe(true)
    expect(getBridgeChain(56)?.tokens.every((token) => token.decimals === 18)).toBe(true)
  })
})

describe('validateBridgeQuote', () => {
  it('accepts a valid, non-expired quote targeting Arbitrum USDG and Owner Wallet', () => {
    const result = validateBridgeQuote(sampleQuote(), sampleRequest(), 1_010_000)
    expect(Result.isOk(result)).toBe(true)
  })

  it('rejects quotes with mismatched recipient, destination token, or expired timestamp', () => {
    const wrongRecipient = validateBridgeQuote(
      sampleQuote({ toAddress: '0x9999999999999999999999999999999999999999' }),
      sampleRequest(),
      1_010_000,
    )
    expect(Result.isError(wrongRecipient)).toBe(true)
    if (Result.isError(wrongRecipient)) expect(wrongRecipient.error.code).toBe('WRONG_RECIPIENT')

    const wrongToken = validateBridgeQuote(
      sampleQuote({ toToken: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831' }),
      sampleRequest(),
      1_010_000,
    )
    expect(Result.isError(wrongToken)).toBe(true)
    if (Result.isError(wrongToken)) expect(wrongToken.error.code).toBe('WRONG_DESTINATION_TOKEN')

    const expired = validateBridgeQuote(sampleQuote(), sampleRequest(), 1_030_000)
    expect(Result.isError(expired)).toBe(true)
    if (Result.isError(expired)) expect(expired.error.code).toBe('QUOTE_EXPIRED')
    expect(isBridgeQuoteExpired(sampleQuote(), 1_030_000)).toBe(true)
  })

  it('validates beneficiary and adapter pins for atomic_margin quotes', () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'

    const validAtomic = validateBridgeQuote(
      sampleQuote({
        depositMode: 'atomic_margin',
        beneficiary: tradingAccount,
        depositAdapterAddress: adapter,
      }),
      sampleRequest({
        beneficiary: tradingAccount,
        expectedAdapterAddress: adapter,
      }),
      1_010_000,
    )
    expect(Result.isOk(validAtomic)).toBe(true)

    const wrongBeneficiary = validateBridgeQuote(
      sampleQuote({
        depositMode: 'atomic_margin',
        beneficiary: '0x9999999999999999999999999999999999999999',
        depositAdapterAddress: adapter,
      }),
      sampleRequest({
        beneficiary: tradingAccount,
        expectedAdapterAddress: adapter,
      }),
      1_010_000,
    )
    expect(Result.isError(wrongBeneficiary)).toBe(true)
    if (Result.isError(wrongBeneficiary)) expect(wrongBeneficiary.error.code).toBe('WRONG_BENEFICIARY')

    const wrongAdapter = validateBridgeQuote(
      sampleQuote({
        depositMode: 'atomic_margin',
        beneficiary: tradingAccount,
        depositAdapterAddress: '0x5555555555555555555555555555555555555555',
      }),
      sampleRequest({
        beneficiary: tradingAccount,
        expectedAdapterAddress: adapter,
      }),
      1_010_000,
    )
    expect(Result.isError(wrongAdapter)).toBe(true)
    if (Result.isError(wrongAdapter)) expect(wrongAdapter.error.code).toBe('WRONG_ADAPTER')
  })

  it('rejects untrusted router targets, untrusted approval spenders, and excessive native tx.value', () => {
    const untrustedTarget = validateBridgeQuote(
      sampleQuote({
        transactionRequest: {
          chainId: 8453,
          to: '0x9999999999999999999999999999999999999999',
          data: '0xdeadbeef',
          value: '0',
        },
      }),
      sampleRequest(),
      1_010_000,
    )
    expect(Result.isError(untrustedTarget)).toBe(true)
    if (Result.isError(untrustedTarget)) expect(untrustedTarget.error.code).toBe('UNTRUSTED_TRANSACTION_TARGET')

    const untrustedSpender = validateBridgeQuote(
      sampleQuote({
        approvalAddress: '0x9999999999999999999999999999999999999999',
      }),
      sampleRequest(),
      1_010_000,
    )
    expect(Result.isError(untrustedSpender)).toBe(true)
    if (Result.isError(untrustedSpender)) expect(untrustedSpender.error.code).toBe('UNTRUSTED_APPROVAL_SPENDER')

    const excessiveCrossChainValue = validateBridgeQuote(
      sampleQuote({
        transactionRequest: {
          chainId: 8453,
          to: ROUTER,
          data: '0xdeadbeef',
          value: '1000000000000000000', // 1 ETH > 0.05 ETH cap
        },
      }),
      sampleRequest(),
      1_010_000,
    )
    expect(Result.isError(excessiveCrossChainValue)).toBe(true)
    if (Result.isError(excessiveCrossChainValue)) expect(excessiveCrossChainValue.error.code).toBe('EXCESSIVE_TX_VALUE')

    // Arbitrum same-chain swaps must never request non-zero native ETH value.
    const nonZeroSameChainValue = validateBridgeQuote(
      sampleQuote({
        fromChainId: 42161,
        fromToken: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831',
        transactionRequest: {
          chainId: 42161,
          to: ROUTER,
          data: '0xdeadbeef',
          value: '1',
        },
      }),
      sampleRequest({
        fromChainId: 42161,
        fromToken: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831',
      }),
      1_010_000,
    )
    expect(Result.isError(nonZeroSameChainValue)).toBe(true)
    if (Result.isError(nonZeroSameChainValue)) expect(nonZeroSameChainValue.error.code).toBe('EXCESSIVE_TX_VALUE')
  })
})

describe('non-EVM address checksums and explorer URL sanitization', () => {
  it('verifies Solana 32-byte Base58 length and Tron Base58Check SHA-256 checksum', () => {
    expect(isValidSolanaAddress('EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v')).toBe(true)
    expect(isValidSolanaAddress('GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ')).toBe(true)
    // Valid Base58 charset & 32-char string, but decodes to fewer than 32 bytes.
    expect(isValidSolanaAddress('22222222222222222222222222222222')).toBe(false)

    expect(isValidTronAddress('TR7NHqjeKQxGTCi8q8ZY4pL8otSzgjLj6t')).toBe(true)
    expect(isValidTronAddress('TRpLooMdduhyZ1ggyyfutnVUKb8Y9iaHTv')).toBe(true)
    // Single-character typo breaks Tron Base58Check checksum.
    expect(isValidTronAddress('TRpLooMdduhyZ1ggyyfutnVUKb8Y9iaHTw')).toBe(false)
  })

  it('rejects malformed or path-traversal tx hashes in explorer URL helpers', () => {
    expect(getBridgeExplorerTxUrl(42161, `0x${'ab'.repeat(32)}`)).toBe(
      `https://arbiscan.io/tx/0x${'ab'.repeat(32)}`,
    )
    expect(getBridgeExplorerTxUrl(42161, '0x1234' as `0x${string}`)).toBeUndefined()
    expect(getDepositAddressExplorerTxUrl(RELAY_SOLANA_CHAIN_ID, '../evil?x=1')).toBeUndefined()
    expect(getDepositAddressExplorerTxUrl(RELAY_TRON_CHAIN_ID, 'ab'.repeat(32))).toBe(
      `https://tronscan.org/#/transaction/${'ab'.repeat(32)}`,
    )
    expect(getDepositAddressExplorerTxUrl(RELAY_TRON_CHAIN_ID, 'not-a-hex-hash')).toBeUndefined()
  })
})

describe('assessBridgePriceImpact', () => {
  it('classifies normal, warning (>30 bps), confirm (>100 bps), and blocked (>200 bps) impact levels', () => {
    expect(assessBridgePriceImpact(sampleQuote({ fromAmountUsd: '100', toAmountUsd: '99.80' }))).toEqual({
      impactBps: 20,
      level: 'normal',
    })
    expect(assessBridgePriceImpact(sampleQuote({ fromAmountUsd: '100', toAmountUsd: '99.50' }))).toEqual({
      impactBps: 50,
      level: 'warning',
    })
    expect(assessBridgePriceImpact(sampleQuote({ fromAmountUsd: '100', toAmountUsd: '98.50' }))).toEqual({
      impactBps: 150,
      level: 'confirm',
    })
    expect(assessBridgePriceImpact(sampleQuote({ fromAmountUsd: '100', toAmountUsd: '97.50' }))).toEqual({
      impactBps: 250,
      level: 'blocked',
    })
  })

  it('falls back to nominal stablecoin decimals when USD figures are absent (including 18-dec BSC tokens)', () => {
    const bscQuote = sampleQuote({
      fromChainId: 56,
      fromToken: '0x8AC76a51cc950d9822D68b83fE1Ad97B32Cd580d',
      fromAmount: (100n * 10n ** 18n).toString(),
      toAmount: '99400000',
      fromAmountUsd: '0',
      toAmountUsd: '0',
    })
    expect(assessBridgePriceImpact(bscQuote)).toEqual({ impactBps: 60, level: 'warning' })
  })
})

describe('bridge amount helpers', () => {
  it('caps depositable handoff amount by current Arbitrum Owner Wallet USDG balance', () => {
    expect(computeDepositableBridgeAmount({
      reportedReceivedAmount: '99850000',
      preBridgeBalance: 10_000_000n,
      currentOwnerBalance: 109_850_000n,
    })).toBe(99_850_000n)

    expect(computeDepositableBridgeAmount({
      reportedReceivedAmount: '99850000',
      preBridgeBalance: 0n,
      currentOwnerBalance: 50_000_000n,
    })).toBe(50_000_000n)

    expect(computeDepositableBridgeAmount({
      preBridgeBalance: 10_000_000n,
      currentOwnerBalance: 35_000_000n,
    })).toBe(25_000_000n)
  })

  it('parses and formats token amounts cleanly without dollar signs', () => {
    expect(parseBridgeTokenInput('125.5', 6)).toBe(125_500_000n)
    expect(parseBridgeTokenInput('125.5', 18)).toBe(125_500_000_000_000_000_000n)
    expect(parseBridgeTokenInput('1.1234567', 6)).toBe(0n)
    expect(formatBridgeTokenAmount(125_500_000n, 6)).toBe('125.50')
    expect(formatBridgeTokenAmount(5_000n, 6)).toBe('<0.01')
    expect(formatBridgeTokenAmount(125_500_000n, 6)).not.toContain('$')
    expect(formatBridgeDuration(18)).toBe('~18s')
    expect(formatBridgeDuration(95)).toBe('~2 min')
  })
})
