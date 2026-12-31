import { englishMessages } from '../../i18n/macro'
import type { EcbMetric } from '../ecb'

export function projectionValue(metric: EcbMetric, v?: number | null, i18n = englishMessages) {
  if (v == null) return '—'
  if (metric === 'usd') return i18n.currency(v / 100, 'USD', 2)
  if (metric === 'gas' || metric === 'oil') return i18n.currency(v / 10, metric === 'gas' ? 'EUR' : 'USD', 1)
  return i18n.forecastRate(v)
}

export function projectionDelta(metric: EcbMetric, first?: number | null, second?: number | null, i18n = englishMessages) {
  if (first == null || second == null) return '—'
  if (metric !== 'usd' && metric !== 'oil' && metric !== 'gas') return i18n.forecastChange(first, second)
  return (second === first ? '' : second > first ? '+' : '−') + projectionValue(metric, Math.abs(second - first), i18n)
}
