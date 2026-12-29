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
  | 'referrals'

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

export interface InsightsTradingAccountUrlOptions {
  op?: string
  hash?: 'operations' | 'pending-lanes'
}

export function getInsightsTradingAccountUrl(
  address: string,
  options?: InsightsTradingAccountUrlOptions,
): string {
  const base = `${INSIGHTS_BASE_URL}/trading-accounts/${address.toLowerCase()}`
  const op = options?.op?.trim()
  const query = op ? `?op=${encodeURIComponent(op.toLowerCase())}` : ''
  const hash = options?.hash ?? (op ? 'operations' : undefined)
  return `${base}${query}${hash ? `#${hash}` : ''}`
}

export function getInsightsProtocolContractUrl(address: string): string {
  return `${INSIGHTS_BASE_URL}/protocol?contract=${encodeURIComponent(address.toLowerCase())}#contracts`
}

export function getInsightsProtocolContractDetailUrl(contractId: string): string {
  return `${INSIGHTS_BASE_URL}/protocol/contracts/${encodeURIComponent(contractId)}`
}

export function getInsightsSponsoredUrl(): string {
  return `${INSIGHTS_BASE_URL}/sponsored`
}

export function getInsightsSponsoredOperationUrl(userOpHash: string): string {
  return `${INSIGHTS_BASE_URL}/sponsored?op=${userOpHash}`
}

export function getInsightsInfraUrl(): string {
  return `${INSIGHTS_BASE_URL}/infra`
}

export function getInsightsKeepersUrl(): string {
  return `${INSIGHTS_BASE_URL}/keepers`
}

export function getInsightsExecutionUrl(): string {
  return `${INSIGHTS_BASE_URL}/execution`
}

export function getInsightsDivisionsUrl(): string {
  return `${INSIGHTS_BASE_URL}/divisions`
}

export function getInsightsReferralsUrl(): string {
  return `${INSIGHTS_BASE_URL}/referrals`
}
