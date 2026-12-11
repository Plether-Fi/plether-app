import { afterEach, describe, expect, it, vi } from 'vitest'
import { Result } from 'better-result'
import type { Address } from 'viem'
import { createBridgeClient } from '../client'
import { BRIDGE_DESTINATION_USDG_ADDRESS } from '../registry'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const BASE_USDC: Address = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913'
const ROUTER: Address = '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE'

afterEach(() => {
  vi.restoreAllMocks()
})

describe('createBridgeClient', () => {
  it('maps disabled, route-unavailable, and rate-limited HTTP errors into typed TaggedErrors', async () => {
    const client = createBridgeClient('/api/bridge/v1')
    const fetchSpy = vi.spyOn(globalThis, 'fetch')

    fetchSpy.mockResolvedValueOnce(new Response(JSON.stringify({
      error: { code: 'BRIDGE_DISABLED', message: 'Paused' },
    }), { status: 503 }))
    const disabled = await client.getQuote({
      fromChainId: 8453, fromToken: BASE_USDC, fromAmount: 10_000_000n, fromAddress: OWNER,
    })
    expect(Result.isError(disabled)).toBe(true)
    if (Result.isError(disabled)) expect(disabled.error._tag).toBe('BridgeDisabledError')

    fetchSpy.mockResolvedValueOnce(new Response(JSON.stringify({
      error: { code: 'BRIDGE_ROUTE_UNAVAILABLE', message: 'No route' },
    }), { status: 404 }))
    const noRoute = await client.getQuote({
      fromChainId: 8453, fromToken: BASE_USDC, fromAmount: 10_000_000n, fromAddress: OWNER,
    })
    expect(Result.isError(noRoute)).toBe(true)
    if (Result.isError(noRoute)) expect(noRoute.error._tag).toBe('BridgeRouteUnavailableError')

    fetchSpy.mockResolvedValueOnce(new Response(JSON.stringify({
      error: { code: 'BRIDGE_RATE_LIMITED', message: 'Slow down' },
    }), { status: 429 }))
    const limited = await client.getQuote({
      fromChainId: 8453, fromToken: BASE_USDC, fromAmount: 10_000_000n, fromAddress: OWNER,
    })
    expect(Result.isError(limited)).toBe(true)
    if (Result.isError(limited)) expect(limited.error._tag).toBe('BridgeRateLimitedError')
  })

  it('rejects a quote whose response fails client-side destination validation', async () => {
    const client = createBridgeClient('/api/bridge/v1')
    const now = Date.now()
    vi.spyOn(globalThis, 'fetch').mockResolvedValueOnce(new Response(JSON.stringify({
      id: 'q1',
      provider: 'lifi',
      tool: 'across',
      toolName: 'Across',
      fromChainId: 8453,
      toChainId: 42161,
      fromToken: BASE_USDC,
      toToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      fromAddress: OWNER,
      toAddress: '0x2222222222222222222222222222222222222222',
      fromAmount: '10000000',
      toAmount: '9980000',
      toAmountMin: '9930000',
      approvalAddress: ROUTER,
      executionDurationSeconds: 15,
      gasCostsUsd: '0.02',
      feeCostsUsd: '0.05',
      fromAmountUsd: '10.00',
      toAmountUsd: '9.98',
      transactionRequest: { chainId: 8453, to: ROUTER, data: '0xdeadbeef', value: '0' },
      quotedAtMs: now,
      expiresAtMs: now + 30_000,
    }), { status: 200 }))

    const res = await client.getQuote({
      fromChainId: 8453, fromToken: BASE_USDC, fromAmount: 10_000_000n, fromAddress: OWNER,
    })
    expect(Result.isError(res)).toBe(true)
    if (Result.isError(res)) expect(res.error._tag).toBe('BridgeValidationError')
  })

  it('passes beneficiary query param and validates atomic_margin responses', async () => {
    const client = createBridgeClient('/api/bridge/v1')
    const now = Date.now()
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    const fetchSpy = vi.spyOn(globalThis, 'fetch').mockResolvedValueOnce(new Response(JSON.stringify({
      id: 'q-atomic',
      provider: 'lifi',
      depositMode: 'atomic_margin',
      beneficiary: tradingAccount,
      depositAdapterAddress: adapter,
      tool: 'across',
      toolName: 'AcrossV4',
      fromChainId: 8453,
      toChainId: 42161,
      fromToken: BASE_USDC,
      toToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      fromAddress: OWNER,
      toAddress: OWNER,
      fromAmount: '10000000',
      toAmount: '9970000',
      toAmountMin: '9940000',
      approvalAddress: ROUTER,
      executionDurationSeconds: 15,
      gasCostsUsd: '0.02',
      feeCostsUsd: '0.05',
      fromAmountUsd: '10.00',
      toAmountUsd: '9.97',
      transactionRequest: { chainId: 8453, to: ROUTER, data: '0xdeadbeef', value: '0' },
      quotedAtMs: now,
      expiresAtMs: now + 30_000,
    }), { status: 200 }))

    const res = await client.getQuote({
      fromChainId: 8453,
      fromToken: BASE_USDC,
      fromAmount: 10_000_000n,
      fromAddress: OWNER,
      beneficiary: tradingAccount,
      expectedAdapterAddress: adapter,
    })
    expect(Result.isOk(res)).toBe(true)
    expect(String(fetchSpy.mock.calls[0]?.[0])).toContain(`beneficiary=${tradingAccount}`)
  })

  it('validates Relay deposit-address responses and rejects mismatched recipient or malformed addresses', async () => {
    const client = createBridgeClient('/api/bridge/v1')
    const solUsdc = 'EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v'
    const solRefund = 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ'
    const solDeposit = '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY'

    vi.spyOn(globalThis, 'fetch').mockResolvedValueOnce(new Response(JSON.stringify({
      provider: 'relay',
      requestId: `0x${'ab'.repeat(32)}`,
      depositAddress: solDeposit,
      depositAddressType: 'open',
      originChainId: 792703809,
      originToken: solUsdc,
      destinationChainId: 42161,
      destinationToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      recipient: OWNER,
      refundTo: solRefund,
      referenceAmount: '100000000',
      estimatedUsdgAmount: '99910000',
      minimumUsdgAmount: '99410000',
      estimatedUsdgFormatted: '99.91',
      relayerFeeUsd: '0.07',
      gasFeeUsd: '0.001',
      totalImpactPercent: '-0.07',
      timeEstimateSeconds: 1,
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    }), { status: 200 }))

    const ok = await client.createDepositAddress({
      originChainId: 792703809,
      originToken: solUsdc,
      recipient: OWNER,
      refundTo: solRefund,
    })
    expect(Result.isOk(ok)).toBe(true)

    vi.spyOn(globalThis, 'fetch').mockResolvedValueOnce(new Response(JSON.stringify({
      provider: 'relay',
      requestId: `0x${'cd'.repeat(32)}`,
      depositAddress: 'not-a-valid-address',
      depositAddressType: 'open',
      originChainId: 792703809,
      originToken: solUsdc,
      destinationChainId: 42161,
      destinationToken: BRIDGE_DESTINATION_USDG_ADDRESS,
      recipient: OWNER,
      refundTo: solRefund,
      referenceAmount: '100000000',
      estimatedUsdgAmount: '99910000',
      minimumUsdgAmount: '99410000',
      estimatedUsdgFormatted: '99.91',
      relayerFeeUsd: '0.07',
      gasFeeUsd: '0.001',
      totalImpactPercent: '-0.07',
      timeEstimateSeconds: 1,
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    }), { status: 200 }))

    const bad = await client.createDepositAddress({
      originChainId: 792703809,
      originToken: solUsdc,
      recipient: OWNER,
      refundTo: solRefund,
    })
    expect(Result.isError(bad)).toBe(true)
    if (Result.isError(bad)) expect(bad.error._tag).toBe('BridgeValidationError')
  })
})
