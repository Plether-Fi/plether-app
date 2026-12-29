import type { EcbMetric } from '../ecb'
import { forecastChange, forecastRate } from './policyFormat'

export function projectionValue(metric: EcbMetric, v?: number | null) {
  if (v == null) return '—'
  if (metric === 'usd') return '$' + (v / 100).toFixed(2)
  if (metric === 'gas' || metric === 'oil') return (metric === 'gas' ? '€' : '$') + (v / 10).toFixed(1)
  return forecastRate(v)
}

export function projectionDelta(metric: EcbMetric, first?: number | null, second?: number | null) {
  if (first == null || second == null) return '—'
  if (metric !== 'usd' && metric !== 'oil' && metric !== 'gas') return forecastChange(first, second)
  return (second === first ? '' : second > first ? '+' : '−') + projectionValue(metric, Math.abs(second - first))
}
