const SEPOLIA_INSIGHTS_HOSTS = new Set([
  'app.sepolia.plether.com',
  'sepolia.plether.com',
  'plether-testnet.pages.dev',
])

export function resolveInsightsBaseUrl(
  hostname = typeof window === 'undefined' ? '' : window.location.hostname,
  deploymentEnv = import.meta.env.VITE_DEPLOYMENT_ENV as string | undefined,
): string {
  if (deploymentEnv === 'sepolia' || SEPOLIA_INSIGHTS_HOSTS.has(hostname.toLowerCase())) {
    return 'https://insights.sepolia.plether.com'
  }
  return 'https://insights.plether.com'
}

export const INSIGHTS_BASE_URL = resolveInsightsBaseUrl()

export type InsightsWalletTab =
  | 'overview'
  | 'exposure'
  | 'trades'
  | 'protections'
  | 'lp'
  | 'events'
  | 'divisions'

export function getInsightsTxUrl(txHash: string): string {
  return `${INSIGHTS_BASE_URL}/tx/${txHash}`
}

export function getInsightsWalletUrl(
  address: string,
  tab?: InsightsWalletTab,
): string {
  const base = `${INSIGHTS_BASE_URL}/wallets/${address.toLowerCase()}`
  return tab && tab !== 'overview' ? `${base}?tab=${tab}` : base
}

export function getInsightsPositionUrl(
  address: string,
  positionId: string,
): string {
  return `${INSIGHTS_BASE_URL}/wallets/${address.toLowerCase()}/positions/${encodeURIComponent(positionId)}`
}

export function getInsightsTradingAccountUrl(address: string): string {
  return `${INSIGHTS_BASE_URL}/trading-accounts/${address.toLowerCase()}`
}

export function getInsightsProtocolContractUrl(address: string): string {
  return `${INSIGHTS_BASE_URL}/protocol?contract=${encodeURIComponent(address.toLowerCase())}#contracts`
}

export function getInsightsSponsoredOperationUrl(userOpHash: string): string {
  return `${INSIGHTS_BASE_URL}/sponsored?op=${userOpHash}`
}
