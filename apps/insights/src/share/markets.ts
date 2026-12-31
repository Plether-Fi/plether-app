import type { ExecutionQualityResponse } from '../api/execution'
import type { LiquidityEfficiencyResponse } from '../api/liquidity'
import type { OracleHealthResponse, OracleUpdateDetailResponse } from '../api/oracle'
import type { ProtocolManifestResponse } from '../api/protocol'
import { protocolComparison } from '../utils/protocolParam.ts'
import { displayPrice, networkInfo } from './format.ts'
import type {
  LiquidityEfficiencyShareCardData, OraclePriceShareCardData, ProtocolTimelockShareCardData, TradingSummaryShareCardData,
} from './types'

export function tradingCard(
  quality?: ExecutionQualityResponse | null, efficiency?: LiquidityEfficiencyResponse | null, window: '24h' | '7d' = '24h',
): TradingSummaryShareCardData | null {
  const weekly = window === '7d'
  const pool = efficiency?.summary
  const volume = weekly ? pool?.volume7dAssets : quality?.volume24hAssets ?? pool?.volume24hAssets
  if (volume == null || !/^\d+$/.test(volume)) return null
  const sameChain = !efficiency?.network || !quality?.network || efficiency.network.chainId === quality.network.chainId
  const cohort = sameChain && Array.isArray(quality?.orderReliability)
    ? quality.orderReliability.find(row => row.windowSeconds === (weekly ? 604_800 : 86_400)) : null
  // The reliability API currently has 1h and 24h cohorts. The pool supplies
  // independently measured seven-day fees and take rate, never 24h fills.
  return {
    ...networkInfo(weekly ? efficiency?.network : quality?.network ?? efficiency?.network),
    kind: 'trading_summary', window, periodLabel: window + ' notional volume', headlineMetricAssets: volume,
    executedFills: cohort?.executedOrders, activeTraders: cohort?.activeAccounts, fillRateBps: cohort?.fillRateBps,
    feesAssets: weekly ? pool?.fees7dAssets : undefined, takeRateBpsX100: weekly ? pool?.effectiveTakeRate7dBpsX100 : undefined,
    currentOiAssets: sameChain || weekly ? pool?.currentGrossOiAssets : undefined,
    observedAt: weekly ? efficiency?.observedAt : quality?.observedAt ?? efficiency?.observedAt,
  }
}

export function liquidityCard(
  data?: LiquidityEfficiencyResponse | null, view: 'turnover' | 'utilization' = 'turnover',
): LiquidityEfficiencyShareCardData | null {
  if (!data?.summary) return null
  const turnoverSeries = Array.isArray(data.series7d) ? data.series7d.flatMap(bucket => {
    const start = Date.parse(bucket.bucketStart)
    const end = Date.parse(bucket.bucketEnd)
    const value = bucket.annualizedTurnoverDailyX100
    return Number.isFinite(start) && Number.isFinite(end) && end > start && value != null && Number.isFinite(value) && value >= 0
      ? [{ start, end, value: value / 100 }] : []
  }).sort((a, b) => a.start - b.start) : []
  return {
    ...data.summary, ...networkInfo(data.network), kind: 'liquidity_efficiency', view,
    turnoverSeries, observedAt: data.observedAt,
  }
}

export function feedStatus(data: Feed) {
  const status = data.overallStatus
  const regime = data.regime
  if (status === 'frozen' || regime === 'Frozen' || data.live.oracleFrozen) {
    return status === 'stale' ? 'Stale · Frozen' : 'Frozen'
  }
  if (status === 'stale') return 'Stale'
  if (status === 'degraded') return 'Degraded'
  if (status && status !== 'healthy') return status.charAt(0).toUpperCase() + status.slice(1)
  return regime || 'Unknown'
}

type Feed = Pick<OracleHealthResponse, 'live' | 'regime' | 'overallStatus' | 'observedAt'> & Partial<OracleHealthResponse>

export function oracleCard(
  data?: Feed | null, view: 'health' | 'price' = 'health',
): OraclePriceShareCardData | null {
  if (!data?.live || (view === 'price' && displayPrice(data.live.basketPrice) == null)) return null
  const regime = feedStatus(data)
  const frozen = data.overallStatus === 'frozen' || data.regime === 'Frozen' || data.live.oracleFrozen
  const live = (!data.overallStatus || data.overallStatus === 'healthy') && data.regime === 'Live'
  return {
    ...networkInfo(data.network), kind: 'oracle_price', view, market: 'PLXY', basketPrice: data.live.basketPrice,
    regime, statusCode: data.overallStatus, frozen: Boolean(frozen), statusTone: frozen ? 'negative' : live ? 'positive' : 'warning',
    change24hBps: data.live.displayChange24hBps, admissionRateBps: data.summary24h?.admissionRateBps,
    observedAt: data.observedAt, publishedAt: data.live.latestPublishTime, priceHistory24h: data.priceHistory24h,
  }
}

export function updateStatus(status?: string) {
  if (status === 'admitted') return 'Admitted'
  if (status === 'warning') return 'Spread warning'
  if (status === 'degraded') return 'Guard alert'
  if (status === 'rejected') return 'Rejected'
  return 'Unknown'
}

export function oracleUpdateCard(data?: Partial<OracleUpdateDetailResponse> | null): OraclePriceShareCardData | null {
  if (!data?.update?.id || !/^\d+$/.test(data.update.id)) return null
  const { update } = data
  const regime = updateStatus(update.status)
  return {
    ...networkInfo(data.network), kind: 'oracle_price', view: 'update', market: 'PLXY', basketPrice: update.basketPrice,
    updateId: update.id, statusCode: update.status, regime, displayDeltaBps: update.displayDeltaBps, change24hBps: update.displayChange24hBps,
    statusTone: update.status === 'admitted' ? 'positive' : ['degraded', 'rejected'].includes(update.status) ? 'negative' : 'warning',
    observedAt: update.maxPublishTime,
  }
}

type Manifest = Pick<ProtocolManifestResponse, 'network' | 'observedAt' | 'verifiedAtBlock' | 'rpcAvailable' | 'parameters'> &
  Partial<Pick<ProtocolManifestResponse, 'contracts'>>

export function protocolCards(data?: Manifest | null): ProtocolTimelockShareCardData[] {
  if (!Array.isArray(data?.parameters) || !data.rpcAvailable || !/^\d{1,20}$/.test(data.verifiedAtBlock)) return []
  return data.parameters.flatMap(param => {
    if (param.status !== 'drifted' || !param.liveValue || !param.manifestDefault ||
      param.liveValue === param.manifestDefault || !/^[a-zA-Z0-9_-]{1,100}$/.test(param.key)) return []
    const values = [param.manifestDefault, param.liveValue]
    if (values.some(value => !/^\d+$/.test(value.trim())) || BigInt(values[0]) === BigInt(values[1])) return []
    if ((param.unit === 'bps' || param.unit === 'seconds') && values.some(value => !Number.isSafeInteger(Number(value)))) return []
    const { oldValue, newValue } = protocolComparison(param.manifestDefault, param.liveValue, param.unit)
    if (!oldValue || !newValue) return []
    const contract = data.contracts?.find(c => [c.name, c.key].some(key => key.toLowerCase() === param.contract.toLowerCase()))
    return [{
      ...networkInfo(data.network), kind: 'protocol_timelock' as const, phase: 'verified_drift' as const,
      parameterKey: param.key, parameterName: param.label, oldValue, newValue,
      comparison: { previous: param.manifestDefault, current: param.liveValue, unit: param.unit },
      contractName: contract?.name ?? param.contract, contractId: contract?.key ?? param.contract,
      effectiveAt: data.observedAt, blockNumber: data.verifiedAtBlock,
    }]
  })
}
