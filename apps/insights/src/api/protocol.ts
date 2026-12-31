import { useQuery, useQueryClient } from '@tanstack/react-query'
import { formatProtocolParamValue } from '../utils/protocolParam'
import { InsightsApiError, retryAfterSeconds } from './client'
import type { ApiErrorBody } from './types'

export { formatProtocolParamValue }

const API_ROOT = '/api/insights/v1'

export interface ProtocolNetworkMeta {
  chainId: number
  releaseVersion: string
  settlementAssetSymbol: string
}

export interface ProtocolReleaseMetadata {
  version: string | null
  date: string | null
  phase: string | null
  deploymentBlock: string | null
  sourceCommit: string | null
  forgeVersion: string | null
  manifestSha256: string | null
  bundleSha256: string | null
  pythAddress: string | null
  schemaVersion: number | null
  orderInterfaceVersion: number | null
  aaManifestVersion: string | null
}

export interface ProtocolSettlementToken {
  name: string | null
  symbol: string | null
  decimals: number | null
  isMock: boolean | null
  address: string
}

export interface ProtocolSafetyStatus {
  available: boolean
  phase: string | null
  lastMarkPrice: string | null
  lastMarkTime: string | null
  lastMarkOracleUpdateId?: string | null
  tradingActive: boolean | null
  withdrawalLive: boolean | null
  lpEpochSettlementPaused: boolean | null
  oracleFrozen: boolean | null
  fadWindow: boolean | null
  housePoolPaused: boolean | null
  degradedMode: boolean | null
}

export interface ProtocolVerificationSummary {
  totalContracts: number
  verifiedCount: number
  mismatchCount: number
  uncheckedCount: number
  matchedParameters: number
  driftedParameters: number
  unavailableParameters: number
}

export type ProtocolParameterCategory = 'trader' | 'liquidation' | 'lp' | 'oracle'
export type ProtocolParameterUnit = 'bps' | 'wad' | 'assets' | 'seconds' | 'count'
export type ProtocolParameterStatus = 'match' | 'drifted' | 'live_only' | 'unavailable'

export interface ProtocolParameterRecord {
  key: string
  category: ProtocolParameterCategory
  label: string
  unit: ProtocolParameterUnit
  contract: string
  description: string
  manifestDefault: string | null
  liveValue: string | null
  status: ProtocolParameterStatus
  minBound?: string | null
  maxBound?: string | null
}

export interface ParameterRangeVisual {
  minRaw: string
  maxRaw: string
  minLabel: string
  maxLabel: string
  livePercent: number | null
  defaultPercent: number | null
}

export type ProtocolContractCategory = 'core' | 'orders' | 'liquidity' | 'oracle' | 'safety'

export interface ProtocolContractRecord {
  key: string
  name: string
  category: ProtocolContractCategory
  role: string
  address: string
  expectedCodeHash: string
  actualCodeHash: string | null
  verified: boolean | null
  sourcePath?: string | null
  usdgBalanceAssets?: string | null
}

export interface ProtocolTvlBucket {
  key: string
  label: string
  detail: string
  assets: string
  shareBps: number | null
  addressCount: number
}

export interface ProtocolTvlContractHolding {
  key: string
  name: string
  category: ProtocolContractCategory
  address: string
  assets: string
  shareBps: number | null
}

export interface ProtocolTvlKernelAccount {
  address: string
  assets: string
  shareBps: number | null
}

export interface ProtocolTvlSummary {
  available: boolean
  isComplete: boolean
  verifiedAtBlock: string
  settlementAssetSymbol: string
  totalTvlAssets?: string
  protocolContractsTvlAssets?: string
  lpVaultsTvlAssets?: string
  housePoolAssets?: string
  seniorVaultAssets?: string
  juniorVaultAssets?: string
  marginClearinghouseAssets?: string
  otherContractsAssets?: string
  kernelTradingAccountsAssets?: string
  totalTraderMarginAssets?: string
  contractsTracked?: number
  contractsWithBalance?: number
  contractsFailedReads?: number
  kernelAccountsAvailable?: boolean
  kernelAccountsTracked?: number
  kernelAccountsFunded?: number
  kernelAccountsFailedReads?: number
  buckets?: ProtocolTvlBucket[]
  contractHoldings?: ProtocolTvlContractHolding[]
  topKernelAccounts?: ProtocolTvlKernelAccount[]
}

export const PROTOCOL_CORE_GITHUB_REPO = 'Plether-Fi/plether-core'
export const PROTOCOL_CORE_GITHUB_URL = `https://github.com/${PROTOCOL_CORE_GITHUB_REPO}`
const PROTOCOL_CORE_DEFAULT_BRANCH = 'master'
const GIT_COMMIT_SHA_RE = /^[0-9a-f]{7,40}$/i

/**
 * Verified Solidity source paths in Plether-Fi/plether-core for each pinned
 * perps protocol contract key.
 */
export const PROTOCOL_CONTRACT_SOURCE_PATHS: Readonly<Record<string, string>> = {
  cfdEngine: 'packages/perps/src/CfdEngine.sol',
  marginClearinghouse: 'packages/perps/src/MarginClearinghouse.sol',
  terminalNavBookV2: 'packages/perps/src/TerminalNavBookV2.sol',
  cfdEnginePlanner: 'packages/perps/src/CfdEnginePlanner.sol',
  cfdEnginePlanningReader: 'packages/perps/src/CfdEnginePlanningReader.sol',
  cfdEngineSettlementSidecar: 'packages/perps/src/CfdEngineSettlementSidecar.sol',
  cfdEngineOpenQuoter: 'packages/perps/src/CfdEngineOpenQuoter.sol',
  cfdClosePreview: 'packages/perps/src/CfdClosePreview.sol',
  orderRouter: 'packages/perps/src/OrderRouter.sol',
  orderLifecycleBook: 'packages/perps/src/OrderLifecycleBook.sol',
  cfdOrderAdmissionValidator: 'packages/perps/src/CfdOrderAdmissionValidator.sol',
  cfdOrderPolicyEvaluator: 'packages/perps/src/CfdOrderPolicyEvaluator.sol',
  positionProtectionBook: 'packages/perps/src/PositionProtectionBook.sol',
  orderRouterExecutionSidecar: 'packages/perps/src/OrderRouterExecutionSidecar.sol',
  orderRecoverySidecar: 'packages/perps/src/OrderRecoverySidecar.sol',
  orderRouterLiquidationBatchSidecar: 'packages/perps/src/OrderRouterLiquidationBatchSidecar.sol',
  housePool: 'packages/perps/src/HousePool.sol',
  seniorVault: 'packages/perps/src/TrancheVault.sol',
  juniorVault: 'packages/perps/src/TrancheVault.sol',
  housePoolRedemptionMathSidecar: 'packages/perps/src/HousePoolRedemptionMathSidecar.sol',
  pletherOracle: 'packages/perps/src/PletherOracle.sol',
  perpsPublicLens: 'packages/perps/src/PerpsPublicLens.sol',
  cfdEngineLens: 'packages/perps/src/CfdEngineLens.sol',
  cfdEngineAccountLens: 'packages/perps/src/CfdEngineAccountLens.sol',
  cfdEngineProtocolLens: 'packages/perps/src/CfdEngineProtocolLens.sol',
  settlementMonitorLens: 'packages/perps/src/SettlementMonitorLens.sol',
  settlementMonitorLensSidecar: 'packages/perps/src/SettlementMonitorLensSidecar.sol',
  emergencyPauseCoordinator: 'packages/perps/src/EmergencyPauseCoordinator.sol',
  cfdEngineAdmin: 'packages/perps/src/CfdEngineAdmin.sol',
  orderRouterAdmin: 'packages/perps/src/OrderRouterAdmin.sol',
}

const MOCK_SETTLEMENT_TOKEN_SOURCE_PATH = 'script/DeployPerpsArbitrumSepolia.s.sol'

function normalizeGitCommitRef(sourceCommit: string | null | undefined): string | null {
  if (!sourceCommit) return null
  const trimmed = sourceCommit.trim()
  return GIT_COMMIT_SHA_RE.test(trimmed) ? trimmed : null
}

export function protocolCommitGitHubUrl(sourceCommit: string | null | undefined): string | null {
  const commit = normalizeGitCommitRef(sourceCommit)
  return commit ? `${PROTOCOL_CORE_GITHUB_URL}/commit/${commit}` : null
}

export function protocolTreeGitHubUrl(sourceCommit: string | null | undefined): string {
  const commit = normalizeGitCommitRef(sourceCommit)
  return commit
    ? `${PROTOCOL_CORE_GITHUB_URL}/tree/${commit}/packages/perps/src`
    : `${PROTOCOL_CORE_GITHUB_URL}/tree/${PROTOCOL_CORE_DEFAULT_BRANCH}/packages/perps/src`
}

export function protocolContractGitHubUrl(
  contract: Pick<ProtocolContractRecord, 'key' | 'sourcePath'>,
  sourceCommit: string | null | undefined,
  options?: { settlementTokenIsMock?: boolean | null },
): { url: string; path: string; ref: string } | null {
  const explicitPath = contract.sourcePath?.trim().replace(/^\/+/, '') ?? ''
  const path =
    explicitPath !== ''
      ? explicitPath
      : contract.key === 'settlementToken'
        ? options?.settlementTokenIsMock === true
          ? MOCK_SETTLEMENT_TOKEN_SOURCE_PATH
          : null
        : (PROTOCOL_CONTRACT_SOURCE_PATHS[contract.key] ?? null)

  if (!path) return null

  const ref = normalizeGitCommitRef(sourceCommit) ?? PROTOCOL_CORE_DEFAULT_BRANCH
  return {
    url: `${PROTOCOL_CORE_GITHUB_URL}/blob/${ref}/${path}`,
    path,
    ref,
  }
}

export interface ProtocolReleaseHistoryItem {
  version: string
  status: string
  date: string
  deploymentBlock?: string | null
  summary: string
}

export interface ProtocolManifestResponse {
  network: ProtocolNetworkMeta
  observedAt: string
  rpcAvailable: boolean
  verifiedAtBlock: string
  release: ProtocolReleaseMetadata
  settlementToken: ProtocolSettlementToken
  safety: ProtocolSafetyStatus
  tvl?: ProtocolTvlSummary
  verification: ProtocolVerificationSummary
  parameters: ProtocolParameterRecord[]
  contracts: ProtocolContractRecord[]
  releaseHistory: ProtocolReleaseHistoryItem[]
}

interface Envelope<T> {
  data: T
}

async function fetchProtocolJson<T>(path: string, signal?: AbortSignal): Promise<T> {
  const response = await fetch(`${API_ROOT}${path}`, {
    headers: { Accept: 'application/json' },
    signal,
  })
  if (!response.ok) {
    let body: ApiErrorBody | undefined
    try {
      body = (await response.json()) as ApiErrorBody
    } catch {
      body = undefined
    }
    const message =
      body?.error?.message ?? body?.message ?? `Request failed (${String(response.status)})`
    throw new InsightsApiError(message, response.status, body?.error?.code, retryAfterSeconds(response))
  }
  const parsed = (await response.json()) as T | Envelope<T>
  if (typeof parsed === 'object' && parsed !== null && 'data' in parsed) {
    return parsed.data
  }
  return parsed
}

export function getProtocolManifest(signal?: AbortSignal): Promise<ProtocolManifestResponse> {
  return fetchProtocolJson<ProtocolManifestResponse>('/protocol/manifest', signal)
}

function shouldRetryProtocol(failureCount: number, error: Error): boolean {
  if (error instanceof InsightsApiError && error.status === 404) return false
  return failureCount < 2
}

export function useProtocolManifest() {
  const queryClient = useQueryClient()
  const staticPreview = queryClient.getDefaultOptions().queries?.refetchInterval === false
  return useQuery({
    queryKey: ['insights', 'protocol', 'manifest'] as const,
    queryFn: ({ signal }) => getProtocolManifest(signal),
    enabled: !staticPreview,
    staleTime: staticPreview ? Infinity : 60_000,
    refetchInterval: staticPreview ? false : 60_000,
    refetchIntervalInBackground: false,
    retry: shouldRetryProtocol,
  })
}
