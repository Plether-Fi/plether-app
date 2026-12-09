import { createConfig } from '@privy-io/wagmi'
import { http, type Config } from 'wagmi'
import { arbitrum, arbitrumSepolia, mainnet, sepolia } from 'wagmi/chains'
import { defineChain } from 'viem'
import { isSepoliaDeployment } from '../utils/deployment'

function optionalRpcUrl(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

const mainnetRpcUrl = optionalRpcUrl(import.meta.env.VITE_MAINNET_RPC_URL)
const sepoliaRpcUrl = optionalRpcUrl(import.meta.env.VITE_SEPOLIA_RPC_URL)
const arbitrumMainnetRpcUrl = optionalRpcUrl(import.meta.env.VITE_ARBITRUM_MAINNET_RPC_URL)
  ?? (import.meta.env.VITE_DEPLOYMENT_ENV === 'mainnet'
    ? new URL('/api/perps/v1/rpc', typeof window === 'undefined'
      ? 'https://app.plether.com' : window.location.origin).href
    : 'https://arb1.arbitrum.io/rpc')
const arbitrumSepoliaRpcUrl = optionalRpcUrl(import.meta.env.VITE_ARBITRUM_SEPOLIA_RPC_URL)
  ?? (import.meta.env.VITE_DEPLOYMENT_ENV === 'sepolia'
    ? new URL('/api/perps/v1/rpc', typeof window === 'undefined'
      ? 'https://plether-testnet.pages.dev' : window.location.origin).href
    : 'https://sepolia-rollup.arbitrum.io/rpc')

export const anvil = defineChain({
  id: 31337,
  name: 'Anvil',
  nativeCurrency: { name: 'Ether', symbol: 'ETH', decimals: 18 },
  rpcUrls: { default: { http: ['http://127.0.0.1:8545'] } },
})

const mainnetChain = {
  ...mainnet,
  rpcUrls: { default: { http: [mainnetRpcUrl ?? mainnet.rpcUrls.default.http[0]] } },
}

const sepoliaChain = {
  ...sepolia,
  rpcUrls: { default: { http: [sepoliaRpcUrl ?? sepolia.rpcUrls.default.http[0]] } },
}

const arbitrumSepoliaChain = {
  ...arbitrumSepolia,
  rpcUrls: { default: { http: [arbitrumSepoliaRpcUrl] } },
}

const arbitrumChain = {
  ...arbitrum,
  rpcUrls: { default: { http: [arbitrumMainnetRpcUrl] } },
}

// Privy and wagmi must use the same chains and public RPC URLs. Supplying the
// URLs on the chain objects also configures the embedded wallet's provider.
// Place the active deployment's Arbitrum network first so wagmi, WalletConnect
// session proposals, and the Privy network picker default to it.
export const walletChains = isSepoliaDeployment()
  ? ([arbitrumSepoliaChain, arbitrumChain, sepoliaChain, mainnetChain, anvil] as const)
  : ([arbitrumChain, arbitrumSepoliaChain, mainnetChain, sepoliaChain, anvil] as const)

export const config: Config<typeof walletChains> = createConfig({
  chains: walletChains,
  batch: {
    [arbitrumSepolia.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [arbitrum.id]: { multicall: { batchSize: 4096, wait: 16 } },
  },
  transports: {
    [mainnet.id]: http(mainnetRpcUrl),
    [sepolia.id]: http(sepoliaRpcUrl),
    [arbitrumSepolia.id]: http(arbitrumSepoliaRpcUrl),
    [arbitrum.id]: http(arbitrumMainnetRpcUrl),
    [anvil.id]: http('http://127.0.0.1:8545'),
  },
})

declare module 'wagmi' {
  interface Register {
    config: typeof config
  }
}
