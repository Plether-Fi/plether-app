import { BRIDGE_DESTINATION_CHAIN_ID, BRIDGE_DESTINATION_USDG_ADDRESS } from './registry'
import type { BridgeOriginChainId, BridgeRuntimeConfig } from './types'
import type { Address } from 'viem'

// Pin the source contract. BNB Smart Chain uses 18-decimal Binance-Peg USDC.
const markets: Partial<Record<BridgeOriginChainId, { usdc: Address; url: string }>> = {
  1: {
    usdc: '0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48',
    url: 'https://www.bitpont.com/bridge/ethereum/usdc/arbitrum/usdg/',
  },
  8453: {
    usdc: '0x833589fcd6edb6e08f4c7c32d4f71b54bda02913',
    url: 'https://www.bitpont.com/bridge/base/usdc/arbitrum/usdg/',
  },
  56: {
    usdc: '0x8ac76a51cc950d9822d68b83fe1ad97b32cd580d',
    url: 'https://www.bitpont.com/bridge/evm-56/usdc/arbitrum/usdg/',
  },
  10: {
    usdc: '0x0b2c639c533813f4aa9d7837caf62653d097ff85',
    url: 'https://www.bitpont.com/bridge/optimism/usdc/arbitrum/usdg/',
  },
  137: {
    usdc: '0x3c499c542cef5e3811e1192ce70d8cc03d5c3359',
    url: 'https://www.bitpont.com/bridge/polygon/usdc/arbitrum/usdg/',
  },
  43114: {
    usdc: '0xb97ef9ef8734c71904d8002f8b6bc66dd9c48a6e',
    url: 'https://www.bitpont.com/bridge/avalanche/usdc/arbitrum/usdg/',
  },
  57073: {
    usdc: '0x2d270e6886d130d724215a266106e6832161eaed',
    url: 'https://www.bitpont.com/bridge/evm-57073/usdc/arbitrum/usdg/',
  },
  59144: {
    usdc: '0x176211869ca2b568f2a7d4ee941e073a821ee1ff',
    url: 'https://www.bitpont.com/bridge/evm-59144/usdc/arbitrum/usdg/',
  },
  42161: {
    usdc: '0xaf88d065e77c8cc2239327c5edb3a432268e5831',
    url: 'https://www.bitpont.com/swap/arbitrum/usdc/usdg/',
  },
}

export function bitpontFundingUrl(
  config: BridgeRuntimeConfig | undefined,
  chainId: BridgeOriginChainId,
  token: Address,
): string | undefined {
  if (
    !config?.enabled ||
    config.destinationChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
    config.destinationToken.toLowerCase() !== BRIDGE_DESTINATION_USDG_ADDRESS.toLowerCase() ||
    !config.allowedOriginChainIds.includes(chainId)
  ) return undefined

  const market = markets[chainId]
  return market?.usdc === token.toLowerCase() ? market.url : undefined
}
