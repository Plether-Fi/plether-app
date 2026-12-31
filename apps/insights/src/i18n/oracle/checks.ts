import type { OracleAdmissionCheck, OracleHealthResponse, OracleUpdateDetailResponse } from '../../api/oracle'
import type { Messages } from '.'

const reasons = {
  onchain_pyth_rejected: 'oracle.reason.onchain',
  metadata_mismatch: 'oracle.reason.metadata',
  hermes_fetch_error: 'oracle.reason.hermes',
  hermes_rate_limited: 'oracle.reason.limit',
  publish_time_divergence: 'oracle.reason.divergence',
  future_skew: 'oracle.reason.future',
  stale_price: 'oracle.reason.stale',
  reveal_window_invalid: 'oracle.reason.reveal',
  confidence_too_wide: 'oracle.reason.wide',
  price_domain_invalid: 'oracle.reason.domain',
} as const

export function rejectionReason({ t }: Messages, code: string) {
  return Object.hasOwn(reasons, code) ? t(reasons[code as keyof typeof reasons]) : code
}

// Use the same observation as the check. Never interpret prose as a pass/fail
// signal or use the latest mark for a historical update.
export function admissionCheck(
  { t, fmt, code, locale }: Messages,
  check: OracleAdmissionCheck,
  data: OracleHealthResponse | OracleUpdateDetailResponse,
) {
  if (locale === 'en') return check
  const historical = 'update' in data
  const point = historical ? data.update : data.live
  const limits = data.thresholds
  const seconds = (value: number | null) => value == null ? '—' : t('analytics.unit.seconds', { value: fmt.number(value) })
  const { maxConfidenceRatioBps, orderStalenessLimitSeconds } = limits
  switch (check.key) {
    case 'six_feed_signature':
      return {
        ...check, label: t('oracle.check.feeds'), description: t(historical ? 'oracle.check.savedFeeds' : 'oracle.check.feedsDetail'),
        threshold: t(historical ? 'oracle.check.signed' : 'oracle.check.verified'),
        currentValue: t('oracle.check.feedCount', { count: data.components.length }),
      }
    case 'publish_time_divergence':
      return {
        ...check, label: t('oracle.check.divergence'), description: t(historical ? 'oracle.check.signedSpread' : 'oracle.check.divergenceDetail'),
        threshold: t('oracle.check.spread', { seconds: limits.maxComponentDivergenceSeconds }),
        currentValue: seconds(point.spreadSeconds),
      }
    case 'ingestion_lag':
    case 'staleness_bound':
      return {
        ...check, label: t(historical ? 'oracle.check.lag' : 'oracle.check.age'),
        description: t(historical ? 'oracle.check.lagDetail' : 'oracle.check.ageDetail'),
        // InsightsOracle uses 15s for this check when the on-chain policy is unavailable.
        threshold: t(historical ? 'oracle.check.bound' : 'oracle.check.ageBound', {
          seconds: fmt.number(orderStalenessLimitSeconds ?? 15),
        }),
        currentValue: seconds(historical ? data.update.lagSeconds : data.live.ageSeconds),
      }
    case 'confidence_ratio':
      return {
        ...check, label: t(historical ? 'oracle.check.peak' : 'oracle.check.confidence'),
        description: t(historical ? 'oracle.check.snapshotConfidence' : 'oracle.check.confidenceDetail'),
        threshold: maxConfidenceRatioBps == null ? t('oracle.check.onChain')
          : '≤ ' + t('analytics.unit.bps', { value: fmt.number(maxConfidenceRatioBps) }),
        currentValue: point.maxComponentConfidenceBps == null ? '—'
          : t('analytics.unit.bps', { value: fmt.decimal(point.maxComponentConfidenceBps, 1) }),
      }
    case 'display_domain':
      return {
        ...check, label: t('oracle.check.domain'), description: t(historical ? 'oracle.check.rawDomain' : 'oracle.check.domainDetail'),
        threshold: t('oracle.check.cap', { cap: fmt.scaled(BigInt(limits.displayPriceCap), 8, 2) }),
        currentValue: check.status === 'passed' ? t('oracle.check.valid')
          : check.status === 'failed' ? t('oracle.check.invalid') : '—',
      }
    case 'basket_reconstruction': {
      const diff = historical ? data.update.reconstructionDiffRaw : null
      return {
        ...check, label: t('oracle.check.reconstruction'), description: t('oracle.check.reconstructionDetail'),
        threshold: t('oracle.check.reconstructed'),
        currentValue: diff == null ? '—' : diff === 0 ? t('oracle.check.exact')
          : t('oracle.check.difference', { value: fmt.number(Math.abs(diff)) }),
      }
    }
    case 'oracle_regime':
      return {
        ...check, label: t('oracle.check.regime'), description: t('oracle.check.regimeDetail'),
        threshold: t('oracle.check.unfrozen'), currentValue: code(check.currentValue),
      }
    default: return check
  }
}
