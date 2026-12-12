import { isAddress, zeroAddress, type Address, type Hex } from 'viem'
import { PERPS_CHAIN_ID, PERPS_RELEASE_IS_DEPLOYED, PERPS_SETTLEMENT_TOKEN } from '../contracts/perpsAddresses'
import type {
  BridgeChainDefinition,
  BridgeOriginChainId,
  BridgeTokenDefinition,
  RelayDepositChainDefinition,
  RelayDepositChainId,
  RelayDepositTokenDefinition,
} from './types'

export const BRIDGE_DESTINATION_CHAIN_ID = 42161 as const
export const BRIDGE_DESTINATION_USDG_ADDRESS: Address = '0x004B506865409877C9fA29bfb1ebA929984B9bbC'
export const BRIDGE_DESTINATION_USDG_DECIMALS = 6 as const
export const BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS: Address = '0x009Be4f9b826d0eF4D19975FB6c40b8b5A39AEF8'
export const RELAY_SOLANA_CHAIN_ID = 792703809 as const
export const RELAY_TRON_CHAIN_ID = 728126428 as const

export const BRIDGE_DEFAULT_SLIPPAGE_BPS = 25
export const BRIDGE_MIN_SLIPPAGE_BPS = 5
export const BRIDGE_MAX_SLIPPAGE_BPS = 50
export const BRIDGE_PRICE_IMPACT_WARNING_BPS = 30
export const BRIDGE_PRICE_IMPACT_CONFIRM_BPS = 100
export const BRIDGE_PRICE_IMPACT_BLOCK_BPS = 200
export const BRIDGE_QUOTE_TTL_MS = 30_000

export const BRIDGE_ORIGIN_CHAINS: readonly BridgeChainDefinition[] = [
  {
    chainId: 42161,
    name: 'Arbitrum One',
    shortName: 'Arbitrum',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://arbiscan.io',
    isSameChainSwap: true,
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831', decimals: 6 },
      { symbol: 'USDT', name: 'Tether USD', address: '0xFd086bC7CD5C481DCC9C85ebE478A1C0b69FCbb9', decimals: 6 },
      { symbol: 'DAI', name: 'Dai Stablecoin', address: '0xDA10009cBd5D07dd0CeCc66161FC93D7c9000da1', decimals: 18 },
      { symbol: 'USDe', name: 'Ethena USDe', address: '0x5d3a1Ff2b6BAb83b63cd9AD0787074081a52ef34', decimals: 18 },
      { symbol: 'USDS', name: 'USDS Stablecoin', address: '0x6491c05A82219b8D1479057361ff1654749b876b', decimals: 18 },
    ],
  },
  {
    chainId: 1,
    name: 'Ethereum',
    shortName: 'Ethereum',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://etherscan.io',
    tokens: [
      { symbol: 'USDG', name: 'Global Dollar', address: '0xe343167631d89B6Ffc58B88d6b7fB0228795491D', decimals: 6 },
      { symbol: 'USDC', name: 'USD Coin', address: '0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48', decimals: 6 },
      {
        symbol: 'USDT',
        name: 'Tether USD',
        address: '0xdAC17F958D2ee523a2206206994597C13D831ec7',
        decimals: 6,
        requiresZeroApprovalReset: true,
      },
      { symbol: 'DAI', name: 'Dai Stablecoin', address: '0x6B175474E89094C44Da98b954EedeAC495271d0F', decimals: 18 },
      { symbol: 'USDe', name: 'Ethena USDe', address: '0x4c9EDD5852cd905f086C759E8383e09bff1E68B3', decimals: 18 },
      { symbol: 'USDS', name: 'USDS Stablecoin', address: '0xdC035D45d973E3EC169d2276DDab16f1e407384F', decimals: 18 },
    ],
  },
  {
    chainId: 8453,
    name: 'Base',
    shortName: 'Base',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://basescan.org',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913', decimals: 6 },
      { symbol: 'DAI', name: 'Dai Stablecoin', address: '0x50c5725949A6F0c72E6C4a641F24049A917DB0Cb', decimals: 18 },
      { symbol: 'USDe', name: 'Ethena USDe', address: '0x5d3a1Ff2b6BAb83b63cd9AD0787074081a52ef34', decimals: 18 },
      { symbol: 'USDS', name: 'USDS Stablecoin', address: '0x820C137fa70C8691f0e44Dc420a5e53c168921Dc', decimals: 18 },
    ],
  },
  {
    chainId: 10,
    name: 'OP Mainnet',
    shortName: 'Optimism',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://optimistic.etherscan.io',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0x0b2C639c533813f4Aa9D7837CAf62653d097Ff85', decimals: 6 },
      { symbol: 'USDT', name: 'Tether USD', address: '0x94b008aA00579c1307B0EF2c499aD98a8ce58e58', decimals: 6 },
      { symbol: 'USDT0', name: 'USDT0', address: '0x01bFF41798a0BcF287b996046Ca68b395DbC1071', decimals: 6 },
      { symbol: 'DAI', name: 'Dai Stablecoin', address: '0xDA10009cBd5D07dd0CeCc66161FC93D7c9000da1', decimals: 18 },
    ],
  },
  {
    chainId: 137,
    name: 'Polygon',
    shortName: 'Polygon',
    nativeSymbol: 'POL',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://polygonscan.com',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0x3c499c542cEF5E3811e1192ce70d8cC03d5c3359', decimals: 6 },
      { symbol: 'USDT', name: 'Tether USD', address: '0xc2132D05D31c914a87C6611C10748AEb04B58e8F', decimals: 6 },
      { symbol: 'DAI', name: 'Dai Stablecoin', address: '0x8f3Cf7ad23Cd3CaDbD9735AFf958023239c6A063', decimals: 18 },
    ],
  },
  {
    chainId: 56,
    name: 'BNB Smart Chain',
    shortName: 'BNB Chain',
    nativeSymbol: 'BNB',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://bscscan.com',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0x8AC76a51cc950d9822D68b83fE1Ad97B32Cd580d', decimals: 18 },
      { symbol: 'USDT', name: 'Tether USD', address: '0x55d398326f99059fF775485246999027B3197955', decimals: 18 },
    ],
  },
  {
    chainId: 43114,
    name: 'Avalanche',
    shortName: 'Avalanche',
    nativeSymbol: 'AVAX',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://snowtrace.io',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0xB97EF9Ef8734C71904D8002F8b6Bc66Dd9c48a6E', decimals: 6 },
      { symbol: 'USDT', name: 'Tether USD', address: '0x9702230A8Ea53601f5cD2dc00fDBc13d4dF4A8c7', decimals: 6 },
    ],
  },
  {
    chainId: 57073,
    name: 'Ink',
    shortName: 'Ink',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://explorer.inkonchain.com',
    tokens: [
      { symbol: 'USDG', name: 'Global Dollar', address: '0xe343167631d89B6Ffc58B88d6b7fB0228795491D', decimals: 6 },
      { symbol: 'USDC', name: 'USD Coin', address: '0x2D270e6886d130D724215A266106e6832161EAEd', decimals: 6 },
      { symbol: 'USDC.e', name: 'Bridged USDC', address: '0xF1815bd50389c46847f0Bda824eC8da914045D14', decimals: 6 },
      { symbol: 'USDT0', name: 'USDT0', address: '0x0200C29006150606B650577BBE7B6248F58470c1', decimals: 6 },
    ],
  },
  {
    chainId: 59144,
    name: 'Linea',
    shortName: 'Linea',
    nativeSymbol: 'ETH',
    nativeDecimals: 18,
    explorerBaseUrl: 'https://lineascan.build',
    tokens: [
      { symbol: 'USDC', name: 'USD Coin', address: '0x176211869cA2b568f2A7D4EE941E073a821EE1ff', decimals: 6 },
      { symbol: 'USDT', name: 'Tether USD', address: '0xa21943925853d9A85C65a666DD958e7A6e745e12', decimals: 6 },
    ],
  },
] as const

export const BRIDGE_ORIGIN_CHAIN_IDS: readonly BridgeOriginChainId[] = BRIDGE_ORIGIN_CHAINS.map(
  (chain) => chain.chainId,
)

const CHAIN_MAP = new Map<number, BridgeChainDefinition>(
  BRIDGE_ORIGIN_CHAINS.map((chain) => [chain.chainId, chain]),
)

export function isBridgeOriginChainId(chainId: number): chainId is BridgeOriginChainId {
  return CHAIN_MAP.has(chainId)
}

export function getBridgeChain(chainId: number): BridgeChainDefinition | undefined {
  return CHAIN_MAP.get(chainId)
}

export function getBridgeToken(
  chainId: number,
  tokenAddress: string,
): BridgeTokenDefinition | undefined {
  const chain = CHAIN_MAP.get(chainId)
  if (!chain) return undefined
  const normalized = tokenAddress.toLowerCase()
  return chain.tokens.find((token) => token.address.toLowerCase() === normalized)
}

const EVM_TX_HASH_PATTERN = /^0x[0-9a-fA-F]{64}$/
const SOLANA_TX_HASH_PATTERN = /^[1-9A-HJ-NP-Za-km-z]{64,90}$/
const TRON_TX_HASH_PATTERN = /^[0-9a-fA-F]{64}$/

// Canonical LI.FI contracts verified against https://li.quest/v1/chains and lifinance/contracts.
const LIFI_CANONICAL_DIAMOND = '0x1231deb6f5749ef6ce6943a275a1d3e7486f4eae'
const LIFI_INK_DIAMOND = '0x864b314d4c5a0399368609581d3e8933a63b9232'
const LIFI_LINEA_DIAMOND = '0xde1e598b81620773454588b85d6b5d4eec32573e'
const LIFI_ARBITRUM_EXECUTOR = '0x2dfadab8266483bed9fd9a292ce56596a2d1378d'
const LIFI_ARBITRUM_ERC20_PROXY = '0x5741a7ffe7c39ca175546a54985fa79211290b51'

export const BRIDGE_ALLOWED_TX_TARGETS_BY_CHAIN: Readonly<Record<BridgeOriginChainId, ReadonlySet<string>>> = {
  42161: new Set([LIFI_CANONICAL_DIAMOND, LIFI_ARBITRUM_EXECUTOR]),
  1: new Set([LIFI_CANONICAL_DIAMOND]),
  8453: new Set([LIFI_CANONICAL_DIAMOND]),
  10: new Set([LIFI_CANONICAL_DIAMOND]),
  137: new Set([LIFI_CANONICAL_DIAMOND]),
  56: new Set([LIFI_CANONICAL_DIAMOND]),
  43114: new Set([LIFI_CANONICAL_DIAMOND]),
  57073: new Set([LIFI_INK_DIAMOND]),
  59144: new Set([LIFI_LINEA_DIAMOND]),
}

export const BRIDGE_ALLOWED_APPROVAL_SPENDERS_BY_CHAIN: Readonly<Record<BridgeOriginChainId, ReadonlySet<string>>> = {
  42161: new Set([LIFI_CANONICAL_DIAMOND, LIFI_ARBITRUM_ERC20_PROXY]),
  1: new Set([LIFI_CANONICAL_DIAMOND]),
  8453: new Set([LIFI_CANONICAL_DIAMOND]),
  10: new Set([LIFI_CANONICAL_DIAMOND]),
  137: new Set([LIFI_CANONICAL_DIAMOND]),
  56: new Set([LIFI_CANONICAL_DIAMOND]),
  43114: new Set([LIFI_CANONICAL_DIAMOND]),
  57073: new Set([LIFI_INK_DIAMOND]),
  59144: new Set([LIFI_LINEA_DIAMOND]),
}

export const BRIDGE_MAX_NATIVE_VALUE_WEI_BY_CHAIN: Readonly<Record<BridgeOriginChainId, bigint>> = {
  42161: 0n,
  1: 50_000_000_000_000_000n,
  8453: 50_000_000_000_000_000n,
  10: 50_000_000_000_000_000n,
  57073: 50_000_000_000_000_000n,
  59144: 50_000_000_000_000_000n,
  56: 100_000_000_000_000_000n,
  43114: 2_000_000_000_000_000_000n,
  137: 50_000_000_000_000_000_000n,
}

export function getBridgeExplorerTxUrl(chainId: number, txHash: Hex): string | undefined {
  if (!EVM_TX_HASH_PATTERN.test(txHash)) return undefined
  const chain = CHAIN_MAP.get(chainId)
  const base = chain?.explorerBaseUrl ?? 'https://arbiscan.io'
  return `${base}/tx/${txHash}`
}

/**
 * Build-time + release-graph eligibility gate for deposit bridging.
 * Strictly disabled on Arbitrum Sepolia / MockUSDG; mainnet activation also
 * checks the runtime kill switch from GET /api/bridge/v1/config.
 */
export function isBridgeDepositBuildEnabled(): boolean {
  if (!PERPS_RELEASE_IS_DEPLOYED) return false
  if (PERPS_CHAIN_ID !== BRIDGE_DESTINATION_CHAIN_ID) return false
  if (PERPS_SETTLEMENT_TOKEN.isMock) return false
  return import.meta.env.VITE_BRIDGE_DEPOSIT_ENABLED === 'true'
}

export const NON_STANDARD_ERC20_APPROVE_ABI = [
  {
    type: 'function',
    name: 'approve',
    inputs: [
      { name: 'spender', type: 'address' },
      { name: 'amount', type: 'uint256' },
    ],
    outputs: [],
    stateMutability: 'nonpayable',
  },
] as const

export const DEPOSIT_ADDRESS_CHAINS: readonly RelayDepositChainDefinition[] = [
  ...BRIDGE_ORIGIN_CHAINS.map((chain): RelayDepositChainDefinition => ({
    chainId: chain.chainId,
    name: chain.name,
    shortName: chain.shortName,
    vmType: 'evm',
    explorerBaseUrl: chain.explorerBaseUrl,
    tokens: chain.tokens.map((t) => ({
      symbol: t.symbol,
      name: t.name,
      address: t.address,
      decimals: t.decimals,
    })),
  })),
  {
    chainId: RELAY_SOLANA_CHAIN_ID,
    name: 'Solana',
    shortName: 'Solana',
    vmType: 'svm',
    explorerBaseUrl: 'https://solscan.io',
    tokens: [
      {
        symbol: 'USDC',
        name: 'USD Coin',
        address: 'EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v',
        decimals: 6,
      },
      {
        symbol: 'USDT',
        name: 'Tether USD',
        address: 'Es9vMFrzaCERmJfrF4H2FYD4KCoNkY11McCe8BenwNYB',
        decimals: 6,
      },
    ],
  },
  {
    chainId: RELAY_TRON_CHAIN_ID,
    name: 'Tron',
    shortName: 'Tron',
    vmType: 'tvm',
    explorerBaseUrl: 'https://tronscan.org/#',
    feeNote: 'Tron network sweep fees are higher (~2 USD eq.), so Tron is best for deposits of 200 USDT or more.',
    tokens: [
      {
        symbol: 'USDT',
        name: 'Tether USD (TRC-20)',
        address: 'TR7NHqjeKQxGTCi8q8ZY4pL8otSzgjLj6t',
        decimals: 6,
      },
    ],
  },
]

const DEPOSIT_ADDRESS_CHAIN_MAP = new Map<number, RelayDepositChainDefinition>(
  DEPOSIT_ADDRESS_CHAINS.map((chain) => [chain.chainId, chain]),
)

export function getDepositAddressChain(chainId: number): RelayDepositChainDefinition | undefined {
  return DEPOSIT_ADDRESS_CHAIN_MAP.get(chainId)
}

export function getDepositAddressToken(
  chainId: number,
  tokenAddress: string,
): RelayDepositTokenDefinition | undefined {
  const chain = DEPOSIT_ADDRESS_CHAIN_MAP.get(chainId)
  if (!chain) return undefined
  if (chain.vmType === 'evm') {
    const normalized = tokenAddress.toLowerCase()
    return chain.tokens.find((token) => token.address.toLowerCase() === normalized)
  }
  return chain.tokens.find((token) => token.address === tokenAddress)
}

export function getDepositAddressExplorerTxUrl(chainId: number, txHash: string): string | undefined {
  const chain = DEPOSIT_ADDRESS_CHAIN_MAP.get(chainId)
  if (!chain) return undefined
  const trimmed = txHash.trim()
  if (chain.vmType === 'tvm') {
    if (!TRON_TX_HASH_PATTERN.test(trimmed)) return undefined
    return `${chain.explorerBaseUrl}/transaction/${trimmed}`
  }
  if (chain.vmType === 'svm') {
    if (!SOLANA_TX_HASH_PATTERN.test(trimmed)) return undefined
    return `${chain.explorerBaseUrl}/tx/${trimmed}`
  }
  if (!EVM_TX_HASH_PATTERN.test(trimmed)) return undefined
  return `${chain.explorerBaseUrl}/tx/${trimmed}`
}

const SOLANA_ADDRESS_PATTERN = /^[1-9A-HJ-NP-Za-km-z]{32,44}$/
const TRON_ADDRESS_PATTERN = /^T[1-9A-HJ-NP-Za-km-z]{33}$/
const BASE58_ALPHABET = '123456789ABCDEFGHJKLMNPQRSTUVWXYZabcdefghijkmnopqrstuvwxyz'
const BASE58_LOOKUP = new Map<string, bigint>(
  Array.from({ length: BASE58_ALPHABET.length }, (_, idx) => [BASE58_ALPHABET.charAt(idx), BigInt(idx)] as const),
)
const SHA256_K = new Uint32Array([
  0x428a2f98, 0x71374491, 0xb5c0fbcf, 0xe9b5dba5, 0x3956c25b, 0x59f111f1, 0x923f82a4, 0xab1c5ed5,
  0xd807aa98, 0x12835b01, 0x243185be, 0x550c7dc3, 0x72be5d74, 0x80deb1fe, 0x9bdc06a7, 0xc19bf174,
  0xe49b69c1, 0xefbe4786, 0x0fc19dc6, 0x240ca1cc, 0x2de92c6f, 0x4a7484aa, 0x5cb0a9dc, 0x76f988da,
  0x983e5152, 0xa831c66d, 0xb00327c8, 0xbf597fc7, 0xc6e00bf3, 0xd5a79147, 0x06ca6351, 0x14292967,
  0x27b70a85, 0x2e1b2138, 0x4d2c6dfc, 0x53380d13, 0x650a7354, 0x766a0abb, 0x81c2c92e, 0x92722c85,
  0xa2bfe8a1, 0xa81a664b, 0xc24b8b70, 0xc76c51a3, 0xd192e819, 0xd6990624, 0xf40e3585, 0x106aa070,
  0x19a4c116, 0x1e376c08, 0x2748774c, 0x34b0bcb5, 0x391c0cb3, 0x4ed8aa4a, 0x5b9cca4f, 0x682e6ff3,
  0x748f82ee, 0x78a5636f, 0x84c87814, 0x8cc70208, 0x90befffa, 0xa4506ceb, 0xbef9a3f7, 0xc67178f2,
])

function sha256Bytes(data: Uint8Array): Uint8Array {
  const bitLen = data.length * 8
  const paddedLen = Math.ceil((data.length + 9) / 64) * 64
  const padded = new Uint8Array(paddedLen)
  padded.set(data)
  padded[data.length] = 0x80
  const view = new DataView(padded.buffer)
  view.setUint32(paddedLen - 8, Math.floor(bitLen / 0x100000000), false)
  view.setUint32(paddedLen - 4, bitLen >>> 0, false)

  let h0 = 0x6a09e667
  let h1 = 0xbb67ae85
  let h2 = 0x3c6ef372
  let h3 = 0xa54ff53a
  let h4 = 0x510e527f
  let h5 = 0x9b05688c
  let h6 = 0x1f83d9ab
  let h7 = 0x5be0cd19
  const w = new Uint32Array(64)

  for (let offset = 0; offset < paddedLen; offset += 64) {
    for (let i = 0; i < 16; i += 1) {
      w[i] = view.getUint32(offset + i * 4, false)
    }
    for (let i = 16; i < 64; i += 1) {
      const s0 = ((w[i - 15] >>> 7) | (w[i - 15] << 25)) ^ ((w[i - 15] >>> 18) | (w[i - 15] << 14)) ^ (w[i - 15] >>> 3)
      const s1 = ((w[i - 2] >>> 17) | (w[i - 2] << 15)) ^ ((w[i - 2] >>> 19) | (w[i - 2] << 13)) ^ (w[i - 2] >>> 10)
      w[i] = (w[i - 16] + s0 + w[i - 7] + s1) >>> 0
    }
    let a = h0
    let b = h1
    let c = h2
    let d = h3
    let e = h4
    let f = h5
    let g = h6
    let h = h7
    for (let i = 0; i < 64; i += 1) {
      const S1 = ((e >>> 6) | (e << 26)) ^ ((e >>> 11) | (e << 21)) ^ ((e >>> 25) | (e << 7))
      const ch = (e & f) ^ (~e & g)
      const temp1 = (h + S1 + ch + SHA256_K[i] + w[i]) >>> 0
      const S0 = ((a >>> 2) | (a << 30)) ^ ((a >>> 13) | (a << 19)) ^ ((a >>> 22) | (a << 10))
      const maj = (a & b) ^ (a & c) ^ (b & c)
      const temp2 = (S0 + maj) >>> 0
      h = g
      g = f
      f = e
      e = (d + temp1) >>> 0
      d = c
      c = b
      b = a
      a = (temp1 + temp2) >>> 0
    }
    h0 = (h0 + a) >>> 0
    h1 = (h1 + b) >>> 0
    h2 = (h2 + c) >>> 0
    h3 = (h3 + d) >>> 0
    h4 = (h4 + e) >>> 0
    h5 = (h5 + f) >>> 0
    h6 = (h6 + g) >>> 0
    h7 = (h7 + h) >>> 0
  }

  const out = new Uint8Array(32)
  const outView = new DataView(out.buffer)
  outView.setUint32(0, h0, false)
  outView.setUint32(4, h1, false)
  outView.setUint32(8, h2, false)
  outView.setUint32(12, h3, false)
  outView.setUint32(16, h4, false)
  outView.setUint32(20, h5, false)
  outView.setUint32(24, h6, false)
  outView.setUint32(28, h7, false)
  return out
}

function decodeBase58Bytes(input: string): Uint8Array | null {
  if (input.length === 0) return null
  let value = 0n
  for (const ch of input) {
    const digit = BASE58_LOOKUP.get(ch)
    if (digit === undefined) return null
    value = value * 58n + digit
  }
  const bytes: number[] = []
  while (value > 0n) {
    bytes.push(Number(value & 0xffn))
    value >>= 8n
  }
  bytes.reverse()
  let leadingZeros = 0
  while (leadingZeros < input.length && input[leadingZeros] === '1') {
    leadingZeros += 1
  }
  const result = new Uint8Array(leadingZeros + bytes.length)
  result.set(bytes, leadingZeros)
  return result
}

export function isValidSolanaAddress(value: string): boolean {
  const trimmed = value.trim()
  if (!SOLANA_ADDRESS_PATTERN.test(trimmed)) return false
  const decoded = decodeBase58Bytes(trimmed)
  return decoded !== null && decoded.length === 32
}

export function isValidTronAddress(value: string): boolean {
  const trimmed = value.trim()
  if (!TRON_ADDRESS_PATTERN.test(trimmed)) return false
  const decoded = decodeBase58Bytes(trimmed)
  if (decoded?.length !== 25 || decoded[0] !== 0x41) return false
  const payload = decoded.subarray(0, 21)
  const checksum = sha256Bytes(sha256Bytes(payload))
  return (
    checksum[0] === decoded[21] &&
    checksum[1] === decoded[22] &&
    checksum[2] === decoded[23] &&
    checksum[3] === decoded[24]
  )
}

export function isValidDepositOriginAddress(chainId: RelayDepositChainId, value: string): boolean {
  const trimmed = value.trim()
  if (chainId === RELAY_SOLANA_CHAIN_ID) return isValidSolanaAddress(trimmed)
  if (chainId === RELAY_TRON_CHAIN_ID) return isValidTronAddress(trimmed)
  return isAddress(trimmed) && trimmed.toLowerCase() !== zeroAddress
}
