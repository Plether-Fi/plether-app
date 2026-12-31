import { useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { chartInspection } from '../../components/chartInspection'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { type EcbMetric, type EcbProjections } from '../ecb'
import { projectionValue } from './ecbFormat'

// Bars share a zero baseline. Keep space for each release when a particular
// projection year or component was absent from that edition.
export function EcbProjectionChart({ releases, years, metric, year }: {
  releases: EcbProjections[]
  years: string[]
  metric: EcbMetric
  year: string
}) {
  const i18n = useMessages()
  const [ref, width] = useContainerWidth(640)
  const [picked, setPicked] = useState<number | null>(null)
  const index = picked != null && years[picked] ? picked : years.indexOf(year)
  const series = releases.map((r, i) => ({
    label: i18n.dateLabel(r.releasedOn, true), color: 'fed-series-' + String(i % 4),
    values: years.map(y => r.horizons[y]?.[metric]),
  }))
  const values = series.flatMap(s => s.values.filter(v => v != null))
  if (!values.length) return <p className="md-note">{i18n.t('macro.thisMeasureIsUnavailableInThe')}</p>
  const high = Math.max(0, ...values, metric === 'hicp' ? 20 : 0)
  const low = Math.min(0, ...values)
  const step = [1, 2, 5, 10, 20, 25, 50, 100, 200, 250, 500, 1000, 2000, 5000, 10000, 20000].find(n => (high - low) / n <= 5) ?? 25000
  const bottom = 216
  const max = Math.ceil(high / step) * step || (low === 0 ? step : 0)
  const min = Math.floor(low / step) * step
  const ticks = Array.from({ length: 1 + (max - min) / step }, (_, i) => min + i * step)
  const y = (v: number) => bottom - (v - min) / (max - min) * (bottom - 12)
  const left = 8 + Math.max(...ticks.map(t => projectionValue(metric, t, i18n).length)) * 8
  const size = (width - left) / years.length
  const x = (i: number) => left + size * (i + 0.5)
  const bar = Math.min(38, size * 0.78 / releases.length)
  const readout = series.map(s => s.label + ' ' + projectionValue(metric, s.values[index], i18n))
  const inspect = chartInspection({ count: years.length, index, width, xAt: x, select: setPicked,
    valueText: [years[index], ...readout].join(', ') })
  return (
    <div className="ecb-plot" ref={ref}>
      <svg {...inspect} viewBox={'0 0 ' + String(width) + ' ' + String(bottom + 28)}
        aria-label={i18n.t('macro.byProjectionYear', { label: i18n.t(`macro.projectionMeasures.${metric}`) })}
        aria-description={i18n.t('macro.useTheArrowKeysToInspectEachYear')}>
        <g aria-hidden="true">
          <rect x={x(index) - size / 2} width={size} height={bottom} fill="var(--md-fill)" />
          {ticks.map(v => (
            <g key={v}>
              <text x={left - 6} y={y(v) + 4} textAnchor="end" fill="var(--md-muted)">{projectionValue(metric, v, i18n)}</text>
              <line x1={left} x2={width} y1={y(v)} y2={y(v)} stroke={v === 0 ? 'var(--md-muted)' : 'var(--md-rule)'} />
            </g>
          ))}
          {years.map((key, i) => <g key={key} data-year={key}>
            {series.map((s, j) => {
              const value = s.values[i]
              return value != null && <rect key={s.label} className={s.color} data-value={value}
                x={x(i) + bar * (j - releases.length / 2 + 0.06)} width={bar * 0.88}
                y={Math.min(y(0), y(value))} height={Math.max(1, Math.abs(y(0) - y(value)))} fill="currentColor" />
            })}
            <text x={x(i)} y={bottom + 20} textAnchor="middle" fill={i === index ? 'var(--md-accent)' : 'var(--md-sub)'}>{key}</text>
          </g>)}
          {metric === 'hicp' && <line x1={left} x2={width} y1={y(20)} y2={y(20)} stroke="var(--md-ink)" strokeDasharray="4 4" />}
        </g>
      </svg>
      <div className="fed-readout">
        <b>{years[index]}</b>
        {series.map((s, i) => <span key={s.label} className={s.color}>{readout[i]}</span>)}
      </div>
      {metric === 'hicp' && <p className="md-note">{i18n.t('macro.dashedLineEcbMediumTermTarget')}</p>}
    </div>
  )
}
