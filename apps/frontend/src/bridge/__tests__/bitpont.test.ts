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

  it('requires an enabled origin and the exact USDC contract for each additional source', () => {
    for (const [chain, token, url] of [
      [56, '0x8ac76a51cc950d9822d68b83fe1ad97b32cd580d', 'https://www.bitpont.com/bridge/evm-56/usdc/arbitrum/usdg/'],
      [10, '0x0b2c639c533813f4aa9d7837caf62653d097ff85', 'https://www.bitpont.com/bridge/optimism/usdc/arbitrum/usdg/'],
      [137, '0x3c499c542cef5e3811e1192ce70d8cc03d5c3359', 'https://www.bitpont.com/bridge/polygon/usdc/arbitrum/usdg/'],
      [43114, '0xb97ef9ef8734c71904d8002f8b6bc66dd9c48a6e', 'https://www.bitpont.com/bridge/avalanche/usdc/arbitrum/usdg/'],
      [57073, '0x2D270e6886d130D724215A266106e6832161EAEd', 'https://www.bitpont.com/bridge/evm-57073/usdc/arbitrum/usdg/'],
      [59144, '0x176211869ca2b568f2a7d4ee941e073a821ee1ff', 'https://www.bitpont.com/bridge/evm-59144/usdc/arbitrum/usdg/'],
    ] as const) {
      const enabled = { ...config, allowedOriginChainIds: [chain] }
      expect(bitpontFundingUrl(enabled, chain, token)).toBe(url)
      expect(bitpontFundingUrl(enabled, chain, baseUsdc)).toBeUndefined()
      expect(bitpontFundingUrl({ ...config, allowedOriginChainIds: [] }, chain, token)).toBeUndefined()
    }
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
