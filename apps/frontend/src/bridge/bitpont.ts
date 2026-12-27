import { BRIDGE_DESTINATION_CHAIN_ID, BRIDGE_DESTINATION_USDG_ADDRESS } from './registry'
import type { BridgeOriginChainId, BridgeRuntimeConfig } from './types'
import type { Address } from 'viem'

// Only use verified native USDC contracts. A ticker alone could also match bridged USDC.
const markets: Partial<Record<BridgeOriginChainId, { usdc: Address; url: string }>> = {
  1: {
    usdc: '0xa0b86991c6218b36c1d19d4a2e9eb0ce3606eb48',
    url: 'https://www.bitpont.com/bridge/ethereum/usdc/arbitrum/usdg/',
  },
  8453: {
    usdc: '0x833589fcd6edb6e08f4c7c32d4f71b54bda02913',
    url: 'https://www.bitpont.com/bridge/base/usdc/arbitrum/usdg/',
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
