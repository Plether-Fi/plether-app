import { type Messages, useMessages } from '../../i18n/macro'
import { useState } from 'react'
import { chartInspection } from '../../components/chartInspection'
import { useContainerWidth } from '../../hooks/useContainerWidth'
import { dotCount, type SepHorizon, type SepRelease } from '../fomc'
import { dotLevel } from './fedFormat'

interface Panel {
  label: string
  horizon: SepHorizon
  color: string
}

// Keep all dots at the published rate. On phones a unanimous year can
// borrow horizontal space from years with fewer dots at a single level.
function yearColumns(i18n: Messages, release: SepRelease, width: number) {
  const years = Object.entries(release.horizons).map(([key, horizon]) => ({
    key, horizon, label: key === 'longer' ? i18n.t('macro.longerRun') : key,
    peak: Math.max(...horizon.dots.map(d => d[1])),
  }))
  const evenStep = (width / years.length - 10) / Math.max(...years.map(y => y.peak))
  const min = (i: number, step: number) => Math.max(years[i].key === 'longer' ? 42 : 34, years[i].peak * step + 4)
  const needed = (step: number) => years.reduce((sum, _, i) => sum + min(i, step), 0)
  const step = evenStep >= 5 ? Math.min(evenStep, 11) :
    [6, 5, 4.5, 4, 3.75, 3.5].find(s => needed(s) <= width) ?? 3
  const spare = (width - needed(step)) / years.length
  const sizes = years.map((_, i) => evenStep >= 5 ? width / years.length : min(i, step) + spare)
  const columns = years.map((year, i) => ({
    ...year, start: sizes.slice(0, i).reduce((a, b) => a + b, 0), size: sizes[i],
  }))
  return { columns, step }
}

export function RatePath({ release, color, year }: { release: SepRelease; color: string; year: string }) {
  const i18n = useMessages()
  const [ref, width] = useContainerWidth(640)
  const [picked, setPicked] = useState<number | null>(null)
  const left = 44
  const { columns, step } = yearColumns(i18n, release, width - left)
  const levels = columns.flatMap(c => c.horizon.dots.map(([level]) => level))
  const interval = Math.max(...levels) - Math.min(...levels) > 2000 ? 500 : 250
  const low = Math.max(0, Math.floor(Math.min(...levels) / interval) * interval - interval)
  const high = Math.ceil(Math.max(...levels) / interval) * interval + interval
  const ticks = Array.from({ length: 1 + (high - low) / interval }, (_, i) => low + i * interval)
  const bottom = Math.max(256, ticks.length * 22)
  const y = (level: number) => bottom - ((bottom - 12) * (level - low)) / (high - low)
  const x = (i: number) => left + columns[i].start + columns[i].size / 2
  const index =
    picked ??
    Math.max(
      0,
      columns.findIndex(c => c.key === year),
    )
  const { horizon, label } = columns[index]
  const summary = i18n.t('macro.medianParticipants', {
    label,
    forecastRate: i18n.forecastRate(horizon.funds[0]),
    dotCount: i18n.number(dotCount(horizon)),
  })
  const counts = horizon.dots
    .map(([level, n]) => i18n.t('macro.dotsAtLevel', { count: i18n.number(n), dotLevel: dotLevel(level, i18n) }))
    .join(' · ')
  const inspect = chartInspection({
    count: columns.length,
    index,
    width,
    xAt: x,
    select: setPicked,
    valueText: summary + ', ' + counts,
  })
  return (
    <div className={'fed-plot ' + color} ref={ref}>
      <svg
        {...inspect}
        viewBox={'0 0 ' + String(width) + ' ' + String(bottom + 44)}
        aria-label={i18n.t('macro.ratePath', { dateLabel: i18n.dateLabel(release.publishedAt, true) })}
        aria-description={i18n.t('macro.useTheArrowKeysToInspectEachYear2')}
      >
        <g aria-hidden="true">
          <rect x={left + columns[index].start} width={columns[index].size} height={bottom} fill="var(--md-fill)" />
          {ticks.map(v => (
            <g key={v}>
              <text x={left - 6} y={y(v) + 4} textAnchor="end" fill="var(--md-muted)">
                {i18n.pct(v / 1000)}
              </text>
              <line x1={left} x2={width} y1={y(v)} y2={y(v)} stroke="var(--md-rule)" />
            </g>
          ))}
          {columns.map((col, i) => (
            <g key={col.key} data-year={col.key}>
              {i > 0 && (
                <line
                  x1={left + col.start}
                  x2={left + col.start}
                  y1={0}
                  y2={bottom}
                  stroke="var(--md-rule)"
                  strokeDasharray="2 4"
                />
              )}
              {col.horizon.dots.map(([level, count]) => (
                <g key={level} data-level={level}>
                  {Array.from({ length: count }, (_, n) => (
                    <circle
                      key={n}
                      cx={x(i) + (n - (count - 1) / 2) * step}
                      cy={y(level)}
                      r={step * 0.42}
                      fill="currentColor"
                    />
                  ))}
                </g>
              ))}
              <text x={x(i)} y={bottom + 18} textAnchor="middle" fill={i === index ? 'currentColor' : 'var(--md-sub)'}>
                {col.key === 'longer' ? (
                  <>
                    {i18n.t('macro.longer')}
                    <tspan x={x(i)} dy={14}>
                      {i18n.t('macro.run')}
                    </tspan>
                  </>
                ) : (
                  col.label
                )}
              </text>
            </g>
          ))}
        </g>
      </svg>
      <div className="fed-path-label">
        <b>{summary}</b>
        <p>{counts}</p>
      </div>
    </div>
  )
}

// A common, linear rate axis keeps the precise Figure 2 levels aligned across
// releases. Stack one dot per participant without inferring individual paths.
export function SepDotPlot({ panels, year }: { panels: Panel[]; year: string }) {
  const i18n = useMessages()
  const [ref, width] = useContainerWidth(640)
  const [picked, setPicked] = useState<number | null>(null)
  const levels = [...new Set(panels.flatMap(p => p.horizon.dots.map(([level]) => level)))].sort((a, b) => a - b)
  const last = panels[panels.length - 1].horizon
  const mode = last.dots.reduce((a, b) => (b[1] > a[1] ? b : a))[0]
  const selected = picked != null && levels.includes(picked) ? picked : mode
  const index = levels.indexOf(selected)
  const edge = 28
  const min = levels[0]
  const span = levels[levels.length - 1] - min
  const x = (level: number) => (span ? edge + ((level - min) / span) * (width - 2 * edge) : width / 2)
  const gap = Math.min(11, ...levels.slice(1).map((level, i) => x(level) - x(levels[i])))
  const radius = Math.max(1, Math.min(4, gap * 0.39))
  const step = radius * 2 + 2
  let height = 0
  const lanes = []
  for (const p of panels) {
    const top = height
    const peak = Math.max(...p.horizon.dots.map(d => d[1]))
    const base = top + 32 + step * peak
    height = base + 12
    lanes.push({ ...p, top, base, n: dotCount(p.horizon), count: p.horizon.dots.find(d => d[0] === selected)?.[1] ?? 0 })
  }
  const summary = lanes.map(p =>
    i18n.t('macro.projectionShare', {
      label: p.label,
      count: i18n.number(p.count),
      total: i18n.number(p.n),
    }),
  )
  const inspect = chartInspection({
    count: levels.length,
    index,
    width,
    xAt: i => x(levels[i]),
    select: i => {
      setPicked(i == null ? null : levels[i])
    },
    valueText: [year, dotLevel(selected, i18n), ...summary].join(', '),
  })
  const ticks = [min]
  for (const level of levels.slice(1, -1)) {
    if (x(level) - x(ticks[ticks.length - 1]) >= 60 && x(min + span) - x(level) >= 60) ticks.push(level)
  }
  if (span) ticks.push(min + span)
  return (
    <div ref={ref} className="fed-plot">
      <svg
        {...inspect}
        viewBox={'0 0 ' + String(width) + ' ' + String(height + 20)}
        aria-label={i18n.t('macro.rateProjections', { year })}
        aria-description={i18n.t('macro.useTheArrowKeysToInspectEachRate')}
      >
        <g aria-hidden="true">
          {lanes.map(({ label, top, base, color, horizon }) => (
            <g key={label} className={color}>
              <text x={0} y={top + 16} fill="currentColor">
                {label}
              </text>
              <text x={width} y={top + 16} textAnchor="end" fill="currentColor">
                {i18n.t('macro.medianForecastrate', { forecastRate: i18n.forecastRate(horizon.funds[0]) })}
              </text>
              <line x1={0} x2={width} y1={base} y2={base} stroke="var(--md-outline)" />
              {levels.map(level => (
                <line
                  key={level}
                  x1={x(level)}
                  x2={x(level)}
                  y1={top + 25}
                  y2={base}
                  stroke={level === selected ? 'var(--md-muted)' : 'var(--md-rule)'}
                  strokeDasharray="2 3"
                />
              ))}
              {horizon.dots.map(([level, count]) => (
                <g key={level} data-level={level}>
                  {Array.from({ length: count }, (_, n) => (
                    <circle key={n} cx={x(level)} cy={base - (n + 0.65) * step} r={radius} fill="currentColor" />
                  ))}
                </g>
              ))}
            </g>
          ))}
          {ticks.map(tick => (
            <text key={tick} x={x(tick)} y={height + 5} textAnchor="middle" fill="var(--md-muted)">
              {dotLevel(tick, i18n)}
            </text>
          ))}
        </g>
      </svg>
      <div className="fed-readout">
        <b className="md-mono">{dotLevel(selected, i18n)}</b>
        {lanes.map((p, i) => (
          <span className={p.color} key={p.label}>
            {summary[i]}
          </span>
        ))}
      </div>
    </div>
  )
}
