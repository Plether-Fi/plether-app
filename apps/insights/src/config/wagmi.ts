import type { PrivyClientConfig } from '@privy-io/react-auth'
import { createConfig } from '@privy-io/wagmi'
import { http } from 'wagmi'
import { arbitrum, arbitrumSepolia } from 'wagmi/chains'
import { ARBITRUM_ONE_CHAIN_ID, getDefaultChainId } from '../utils/chain'

function optionalValue(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

export const privyAppId = optionalValue(import.meta.env.VITE_PRIVY_APP_ID)
export const privyClientId = optionalValue(import.meta.env.VITE_PRIVY_CLIENT_ID)
export const walletConnectionConfigured = Boolean(privyAppId)

export function resolveInsightsChain(
  chainId = getDefaultChainId(),
  rpcOverrides?: { arbitrumOneRpcUrl?: string; arbitrumSepoliaRpcUrl?: string },
) {
  const isMainnet = chainId === ARBITRUM_ONE_CHAIN_ID
  const rpcUrl = isMainnet
    ? optionalValue(rpcOverrides?.arbitrumOneRpcUrl ?? import.meta.env.VITE_ARBITRUM_ONE_RPC_URL)
      ?? 'https://arb1.arbitrum.io/rpc'
    : optionalValue(rpcOverrides?.arbitrumSepoliaRpcUrl ?? import.meta.env.VITE_ARBITRUM_SEPOLIA_RPC_URL)
      ?? 'https://sepolia-rollup.arbitrum.io/rpc'

  const baseChain = isMainnet ? arbitrum : arbitrumSepolia
  return {
    chain: {
      ...baseChain,
      rpcUrls: { default: { http: [rpcUrl] } },
    },
    rpcUrl,
  }
}

const resolved = resolveInsightsChain()
export const insightsChain = resolved.chain

export const privyConfig = {
  loginMethods: ['email', 'google', 'passkey'],
  appearance: {
    theme: '#250917',
    accentColor: '#FF572D',
    logo: '/logomark.svg',
    landingHeader: 'Connect',
    showWalletLoginFirst: false,
    walletChainType: 'ethereum-only',
    walletList: ['metamask', 'coinbase_wallet', 'detected_ethereum_wallets', 'wallet_connect'],
  },
  embeddedWallets: { ethereum: { createOnLogin: 'users-without-wallets' } },
  // With no defaultChain, external wallets may connect on their current chain.
  // Registration explicitly switches before issuing an ownership challenge.
  supportedChains: [insightsChain],
} satisfies PrivyClientConfig

const arbitrumOneRpcUrl =
  optionalValue(import.meta.env.VITE_ARBITRUM_ONE_RPC_URL) ?? 'https://arb1.arbitrum.io/rpc'
const arbitrumSepoliaRpcUrl =
  optionalValue(import.meta.env.VITE_ARBITRUM_SEPOLIA_RPC_URL) ?? 'https://sepolia-rollup.arbitrum.io/rpc'

export const wagmiConfig = createConfig({
  chains: [insightsChain],
  transports: {
    [arbitrum.id]: http(arbitrumOneRpcUrl),
    [arbitrumSepolia.id]: http(arbitrumSepoliaRpcUrl),
  },
})

// The trading frontend declares wagmi's Register type; avoid a conflicting declaration here.
