export interface PerpsChainConfig {
  chainId: number
  name: string
  shortName: string
  isTestnet: boolean
  explorerName: string
  explorerBaseUrl: string
  tradeAppUrl: string
  defaultAssetSymbol: string
}

export const ARBITRUM_ONE_CHAIN_ID = 42161
export const ARBITRUM_SEPOLIA_CHAIN_ID = 421614

const CHAINS: Record<number, PerpsChainConfig> = {
  [ARBITRUM_ONE_CHAIN_ID]: {
    chainId: ARBITRUM_ONE_CHAIN_ID,
    name: 'Arbitrum One',
    shortName: 'Arbitrum',
    isTestnet: false,
    explorerName: 'Arbiscan',
    explorerBaseUrl: 'https://arbiscan.io',
    tradeAppUrl: 'https://app.plether.com',
    defaultAssetSymbol: 'USDG',
  },
  [ARBITRUM_SEPOLIA_CHAIN_ID]: {
    chainId: ARBITRUM_SEPOLIA_CHAIN_ID,
    name: 'Arbitrum Sepolia',
    shortName: 'Arb Sepolia',
    isTestnet: true,
    explorerName: 'Arbiscan',
    explorerBaseUrl: 'https://sepolia.arbiscan.io',
    tradeAppUrl: 'https://app.sepolia.plether.com',
    defaultAssetSymbol: 'USDG',
  },
}

export function getDefaultChainId(): number {
  const configured = Number(import.meta.env.VITE_DEFAULT_CHAIN_ID)
  if (Number.isSafeInteger(configured) && configured in CHAINS) {
    return configured
  }
  return ARBITRUM_SEPOLIA_CHAIN_ID
}

export function resolvePerpsChain(chainId?: number | null): PerpsChainConfig {
  if (chainId != null && chainId in CHAINS) {
    return CHAINS[chainId]
  }
  return CHAINS[getDefaultChainId()]
}

export function explorerAddressUrl(address: string, chainId?: number | null): string {
  const chain = resolvePerpsChain(chainId)
  return `${chain.explorerBaseUrl}/address/${address}`
}

export function explorerTxUrl(txHash: string, chainId?: number | null): string {
  const chain = resolvePerpsChain(chainId)
  return `${chain.explorerBaseUrl}/tx/${txHash}`
}

export function arbiscanLinkKey(
  kind: 'tx' | 'address',
  value: string,
  chainId?: number | null,
): string {
  const href =
    kind === 'tx' ? explorerTxUrl(value, chainId) : explorerAddressUrl(value, chainId)
  return href.toLowerCase()
}

export function vaultsAppUrl(chainId?: number | null): string {
  const chain = resolvePerpsChain(chainId)
  return `${chain.tradeAppUrl}/vaults`
}

export type MacroAttributionTag = 'hub' | 'nfp' | 'cpi' | 'ppi' | 'pce' | 'gdp' | 'fomc' | 'ecb' | 'boj'

const ALLOWED_MACRO_TAGS = new Set<string>(['hub', 'nfp', 'cpi', 'ppi', 'pce', 'gdp', 'fomc', 'ecb', 'boj'])

/**
 * Attaches coarse, allowlisted Insights attribution parameters to a Plether app URL.
 * When a Macro tag is supplied, normalizes to the trading app root and never appends
 * event slugs, order parameters, wallet IDs, or UTMs.
 */
export function withInsightsSource(
  baseUrl: string,
  options?: { macro?: MacroAttributionTag },
): string {
  const parsed = new URL(baseUrl)
  if (options?.macro) {
    parsed.pathname = '/'
    parsed.hash = ''
    parsed.search = ''
  }
  parsed.searchParams.set('src', 'insights')
  if (options?.macro && ALLOWED_MACRO_TAGS.has(options.macro)) {
    parsed.searchParams.set('macro', options.macro)
  }
  return parsed.toString()
}

/**
 * Resolves the attributed trading app CTA link for Macro surfaces.
 * Suppresses the CTA (returns null) when the confirmed protocol network mismatches
 * the published Macro manifest network.
 */
export function resolveMacroTradeCta(options: {
  confirmedChainId: number | null | undefined
  manifestNetwork: 'mainnet' | 'sepolia'
  macroTag: MacroAttributionTag
}): { href: string; label: string; isTestnet: boolean } | null {
  const effectiveChainId = options.confirmedChainId ?? getDefaultChainId()
  const chain = resolvePerpsChain(effectiveChainId)
  const expectedTestnet = options.manifestNetwork === 'sepolia'
  if (options.confirmedChainId != null && chain.isTestnet !== expectedTestnet) {
    return null
  }
  return {
    href: withInsightsSource(chain.tradeAppUrl, { macro: options.macroTag }),
    label: chain.isTestnet ? 'Trade on Plether (Sepolia)' : 'Trade on Plether',
    isTestnet: chain.isTestnet,
  }
}
