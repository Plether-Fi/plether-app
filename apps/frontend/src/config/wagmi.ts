import { createConfig, http, type Config } from 'wagmi'
import {
  arbitrum,
  arbitrumSepolia,
  avalanche,
  base,
  bsc,
  ink,
  linea,
  mainnet,
  optimism,
  polygon,
  sepolia,
} from 'wagmi/chains'
import { defineChain, type Chain } from 'viem'
import { isSepoliaDeployment } from '../utils/deployment'

function optionalRpcUrl(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

function bridgeChainRpcUrl(chainId: number, envOverride: unknown, fallback: string): string {
  const explicit = optionalRpcUrl(envOverride)
  if (explicit) return explicit
  if (import.meta.env.VITE_DEPLOYMENT_ENV === 'mainnet') {
    return new URL(
      `/api/bridge/v1/rpc/${String(chainId)}`,
      typeof window === 'undefined' ? 'https://app.plether.com' : window.location.origin,
    ).href
  }
  return fallback
}

// Normalize bridge origin chains to standard EVM chain definitions (without OP
// Stack custom block formatters) so wagmi's registered PublicClient remains
// assignable to standard viem PublicClient consumers across the Perps AA stack.
function defineBridgeChain<const TId extends number>(
  chain: Chain & { readonly id: TId },
  rpcUrl: string,
) {
  return defineChain({
    id: chain.id,
    name: chain.name,
    nativeCurrency: chain.nativeCurrency,
    rpcUrls: { default: { http: [rpcUrl] } },
    blockExplorers: chain.blockExplorers,
    contracts: chain.contracts,
  })
}

const mainnetRpcUrl = optionalRpcUrl(import.meta.env.VITE_MAINNET_RPC_URL)
  ?? (import.meta.env.VITE_DEPLOYMENT_ENV === 'mainnet'
    ? new URL(
      '/api/bridge/v1/rpc/1',
      typeof window === 'undefined' ? 'https://app.plether.com' : window.location.origin,
    ).href
    : undefined)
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

const baseRpcUrl = bridgeChainRpcUrl(base.id, import.meta.env.VITE_BASE_RPC_URL, base.rpcUrls.default.http[0])
const optimismRpcUrl = bridgeChainRpcUrl(optimism.id, import.meta.env.VITE_OPTIMISM_RPC_URL, optimism.rpcUrls.default.http[0])
const polygonRpcUrl = bridgeChainRpcUrl(polygon.id, import.meta.env.VITE_POLYGON_RPC_URL, polygon.rpcUrls.default.http[0])
const bscRpcUrl = bridgeChainRpcUrl(bsc.id, import.meta.env.VITE_BSC_RPC_URL, bsc.rpcUrls.default.http[0])
const avalancheRpcUrl = bridgeChainRpcUrl(avalanche.id, import.meta.env.VITE_AVALANCHE_RPC_URL, avalanche.rpcUrls.default.http[0])
const inkRpcUrl = bridgeChainRpcUrl(ink.id, import.meta.env.VITE_INK_RPC_URL, ink.rpcUrls.default.http[0])
const lineaRpcUrl = bridgeChainRpcUrl(linea.id, import.meta.env.VITE_LINEA_RPC_URL, linea.rpcUrls.default.http[0])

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

const baseChain = defineBridgeChain(base, baseRpcUrl)
const optimismChain = defineBridgeChain(optimism, optimismRpcUrl)
const polygonChain = defineBridgeChain(polygon, polygonRpcUrl)
const bscChain = defineBridgeChain(bsc, bscRpcUrl)
const avalancheChain = defineBridgeChain(avalanche, avalancheRpcUrl)
const inkChain = defineBridgeChain(ink, inkRpcUrl)
const lineaChain = defineBridgeChain(linea, lineaRpcUrl)

// Privy and wagmi must use the same chains and public RPC URLs. Supplying the
// URLs on the chain objects also configures the embedded wallet's provider.
// Place the active deployment's Arbitrum network first so wagmi, WalletConnect
// session proposals, and the Privy network picker default to it.
export const walletChains = isSepoliaDeployment()
  ? ([
      arbitrumSepoliaChain,
      arbitrumChain,
      sepoliaChain,
      mainnetChain,
      baseChain,
      optimismChain,
      polygonChain,
      bscChain,
      avalancheChain,
      inkChain,
      lineaChain,
      anvil,
    ] as const)
  : ([
      arbitrumChain,
      arbitrumSepoliaChain,
      mainnetChain,
      sepoliaChain,
      baseChain,
      optimismChain,
      polygonChain,
      bscChain,
      avalancheChain,
      inkChain,
      lineaChain,
      anvil,
    ] as const)

export const config: Config<typeof walletChains> = createConfig({
  // Match @privy-io/wagmi's createConfig without loading the login SDK.
  // Only Privy's bridge may hydrate and register wallet connectors.
  ssr: true,
  multiInjectedProviderDiscovery: false,
  chains: walletChains,
  batch: {
    [arbitrumSepolia.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [arbitrum.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [mainnet.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [base.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [optimism.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [polygon.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [bsc.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [avalanche.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [ink.id]: { multicall: { batchSize: 4096, wait: 16 } },
    [linea.id]: { multicall: { batchSize: 4096, wait: 16 } },
  },
  transports: {
    [mainnet.id]: http(mainnetRpcUrl),
    [sepolia.id]: http(sepoliaRpcUrl),
    [arbitrumSepolia.id]: http(arbitrumSepoliaRpcUrl),
    [arbitrum.id]: http(arbitrumMainnetRpcUrl),
    [base.id]: http(baseRpcUrl),
    [optimism.id]: http(optimismRpcUrl),
    [polygon.id]: http(polygonRpcUrl),
    [bsc.id]: http(bscRpcUrl),
    [avalanche.id]: http(avalancheRpcUrl),
    [ink.id]: http(inkRpcUrl),
    [linea.id]: http(lineaRpcUrl),
    [anvil.id]: http('http://127.0.0.1:8545'),
  },
})

declare module 'wagmi' {
  interface Register {
    config: typeof config
  }
}
