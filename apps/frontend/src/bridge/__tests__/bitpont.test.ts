import { describe, expect, it } from 'vitest'
import { bitpontFundingUrl } from '../bitpont'
import { BRIDGE_DESTINATION_USDG_ADDRESS } from '../registry'
import type { BridgeRuntimeConfig } from '../types'

const config: BridgeRuntimeConfig = {
  enabled: true,
  provider: 'lifi',
  allowedOriginChainIds: [1, 8453, 42161, 137],
  destinationChainId: 42161,
  destinationToken: BRIDGE_DESTINATION_USDG_ADDRESS,
  defaultSlippageBps: 25,
  maxSlippageBps: 50,
  priceImpactWarningBps: 30,
  priceImpactConfirmBps: 100,
  priceImpactBlockBps: 200,
  quoteTtlMs: 30_000,
}

const baseUsdc = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913'

describe('Bitpont Owner Wallet funding', () => {
  it('pins native USDC and the destination, without sharing wallet or quote data', () => {
    expect(bitpontFundingUrl(config, 8453, baseUsdc))
      .toBe('https://www.bitpont.com/bridge/base/usdc/arbitrum/usdg/')
    expect(bitpontFundingUrl(config, 1, '0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48'))
      .toBe('https://www.bitpont.com/bridge/ethereum/usdc/arbitrum/usdg/')
    expect(bitpontFundingUrl(config, 42161, '0xaf88d065e77c8cC2239327C5EDb3A432268e5831'))
      .toBe('https://www.bitpont.com/swap/arbitrum/usdc/usdg/')
  })

  it('does not offer an unconfigured origin, a different token or a disabled destination', () => {
    expect(bitpontFundingUrl(undefined, 8453, baseUsdc)).toBeUndefined()
    expect(bitpontFundingUrl({ ...config, enabled: false }, 8453, baseUsdc)).toBeUndefined()
    expect(bitpontFundingUrl({ ...config, allowedOriginChainIds: [1] }, 8453, baseUsdc)).toBeUndefined()
    expect(bitpontFundingUrl({ ...config, destinationToken: baseUsdc }, 8453, baseUsdc)).toBeUndefined()
    expect(bitpontFundingUrl(config, 1, baseUsdc)).toBeUndefined()
    expect(bitpontFundingUrl(config, 137, baseUsdc)).toBeUndefined()
  })
})
