import { type Messages, useMessages } from '../i18n/sandbox'
import { useId, useRef } from 'react'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { inUnits } from './basket'
import type { GuidedRates, RatePoint } from './guidedRates'

function tick(i18n: Messages, value: number) {
  const size = Math.abs(value)
  const amount = i18n.fmt.number(size, size >= 1e15
    ? { notation: 'scientific', maximumFractionDigits: 1 }
    : { notation: 'compact', maximumSignificantDigits: 2 })
  return i18n.t('sandbox.chart.dollars', { sign: value > 0 ? '+' : value < 0 ? '−' : '', amount })
}

function limit(size: number) {
  if (!size) return 0
  const unit = 10 ** (Math.floor(Math.log10(size)) - 1)
  return Math.ceil(size / unit) * unit
}

// A failed margin check has no known exit price. Keep it out of both
// the scale and the line, even when valid quotes exist on either side.
function segments(points: RatePoint[]) {
  const groups: { start: number; end: number; status: 'risk' | 'unavailable' | 'priced' }[] = []
  points.forEach(({ close }, index) => {
    const status = close === null ? 'risk' : close === undefined ? 'unavailable' : 'priced'
    const last = groups.at(-1)
    if (last?.status === status) last.end = index
    else groups.push({ start: index, end: index, status })
  })
  return groups
}

export function RateChart({ rates, value, label, low, high, change }: {
  rates: GuidedRates
  value: number
  label: string
  low: string
  high: string
  change: (next: number) => void
}) {
  const i18n = useMessages()
  const [ref, width] = useContainerWidth(360)
  const touch = useRef<{ x: number; y: number; pending: number } | null>(null)
  const id = useId()
  const { min, max, step, points } = rates
  const index = (value - min) / step
  const selected = points[index]
  const net = points.flatMap(point => point.close ? [inUnits(point.close.net)] : [])
  const upper = limit(Math.max(0, ...net))
  const lower = -limit(-Math.min(0, ...net))
  const height = 152
  const top = 10
  const bottom = height - 45
  const track = height - 29
  const left = Math.max(tick(i18n, upper).length, tick(i18n, lower).length) * 7 + 10
  const right = width - 10
  const last = points.length - 1
  const x = (i: number) => left + i / last * (right - left)
  const y = (v: number) => top + (upper - v) / (upper - lower || 1) * (bottom - top)
  const zero = y(0)
  const cursor = x(index)
  const outcome = selected.close ? i18n.t('sandbox.usdAfterCosts', { usd: i18n.usd(selected.close.net, true) }) : i18n.t('sandbox.marginRiskPayoutUnknown')
  const ticks = [upper, lower].filter(v => Math.abs(y(v) - zero) >= 16)
  const split = zero / height

  function choose(next: number) {
    if (value !== next && rates.at(next).close !== undefined) change(next)
  }

  return (
    <div ref={ref} className="guide-chart" dir="ltr">
      <svg className="guide-plot" width="100%" height={height} viewBox={`0 0 ${String(width)} ${String(height)}`} aria-hidden="true">
        <defs>
          <linearGradient id={id + '-net'} gradientUnits="userSpaceOnUse" x1="0" x2="0" y1="0" y2={height}>
            <stop offset={split} stopColor="var(--color-positive)" />
            <stop offset={split} stopColor="var(--lab-loss)" />
          </linearGradient>
          <pattern id={id + '-risk'} patternUnits="userSpaceOnUse" width="7" height="7">
            <path d="M0 7 7 0" stroke="var(--color-brand-yellow)" opacity="0.35" />
          </pattern>
        </defs>
        {[0, ...ticks].map(n => (
          <g key={n}>
            <text x={left - 9} y={y(n) + 4} textAnchor="end">{tick(i18n, n)}</text>
            <line x1={left} x2={right} y1={y(n)} y2={y(n)} stroke="currentColor"
              opacity={n ? 0.21 : 0.64} strokeDasharray={n ? '3 4' : undefined} />
          </g>
        ))}
        <line x1={x(last / 2)} x2={x(last / 2)} y1={top} y2={track} stroke="currentColor" opacity="0.45" strokeDasharray="3 4" />
        <line x1={cursor} x2={cursor} y1={top} y2={track} stroke="var(--color-content-primary)" />
        {segments(points).map(({ start, end, status }) => {
          if (status === 'unavailable') return null
          if (status === 'risk') {
            const from = Math.max(left, x(start - 0.5))
            const to = Math.min(right, x(end + 0.5))
            return (
              <g key={start}>
                <rect x={from} y={top} width={to - from} height={bottom - top} fill={'url(#' + id + '-risk)'} />
                <line x1={start ? from : to} x2={start ? from : to} y1={top} y2={bottom} stroke="var(--color-brand-yellow)" strokeDasharray="3 3" />
                {to - from > 44 && <text className="guide-zone" x={(from + to) / 2} y={(top + bottom) / 2 + 4}
                  textAnchor="middle">{to - from > 76 ? i18n.t('sandbox.marginRisk') : i18n.t('sandbox.atRisk')}</text>}
              </g>
            )
          }
          const line = points.slice(start, end + 1).flatMap(({ close }, i) => close
            ? [x(start + i).toFixed(2) + ',' + y(inUnits(close.net)).toFixed(2)] : []).join(' ')
          return (
            <g key={start}>
              <polygon points={line + ' ' + x(end).toFixed(2) + ',' + zero.toFixed(2) + ' ' + x(start).toFixed(2) + ',' + zero.toFixed(2)}
                fill={'url(#' + id + '-net)'} opacity="0.14" />
              <polyline points={line} fill="none" stroke={'url(#' + id + '-net)'} strokeWidth="2.5" />
            </g>
          )
        })}
        {selected.close && <circle cx={cursor} cy={y(inUnits(selected.close.net))} r="5.5"
          fill={selected.close.net < 0n ? 'var(--lab-loss)' : 'var(--color-positive)'}
          stroke="var(--color-surface-panel)" strokeWidth="2" />}
        <line x1={left} x2={right} y1={track} y2={track} stroke="currentColor" strokeWidth="3" opacity="0.65" />
        <circle cx={cursor} cy={track} r="8" fill="var(--color-brand-peach)" stroke="var(--color-surface-panel)" strokeWidth="2" />
        <text x={left - 3} y={height - 3}>{low}</text>
        <text x={x(last / 2)} y={height - 3} textAnchor="middle">{i18n.t('sandbox.noChange')}</text>
        <text x={right + 3} y={height - 3} textAnchor="end">{high}</text>
      </svg>
      <input type="range" min={min} max={max} step={step} value={value}
        style={{ left: left - 10, width: right - left + 20 }}
        aria-label={label} aria-valuetext={selected.label + ', ' + outcome}
        // A native range can jump on touch-down, before the browser knows
        // this is a vertical scroll. Commit on a tap or horizontal drag only.
        onPointerDown={event => {
          if (event.pointerType === 'touch') touch.current = { x: event.clientX, y: event.clientY, pending: value }
        }}
        onPointerMove={event => {
          const start = touch.current
          if (start && Math.abs(event.clientX - start.x) > Math.max(6, Math.abs(event.clientY - start.y))) {
            touch.current = null
            choose(start.pending)
          }
        }}
        onPointerUp={() => {
          if (touch.current) choose(touch.current.pending)
          touch.current = null
        }}
        onPointerCancel={() => { touch.current = null; }}
        onChange={event => {
          const next = event.target.valueAsNumber
          if (touch.current) touch.current.pending = next
          else choose(next)
        }} />
    </div>
  )
}
