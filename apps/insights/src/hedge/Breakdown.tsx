import { useState } from 'react'
import { Panel } from '../components/ui'
import { AnalysisDetails } from './LabShell'
import { cap, inUnits, priceScale } from './basket'
import { color, currencyName, metricAmount, number, prettyDate, signed, unit, usd, type Metric } from './format'
import { relevantCurrencies } from './scenarios'
import { compareCoverage, sensitivity, type Health, type Hedge, type HistoryResult, type RisingCosts, type Valuation } from './simulation'
import type { Position, Close } from './position'
import type { Currency } from './reference'

interface ResultsProps {
  hedge: Hedge
  point: Valuation
  history?: HistoryResult
  risk: Health | null
}

export function Warnings({ hedge, risk, history }: { hedge: Position; risk: Health | null; history: boolean }) {
  if (!hedge.belowMinimum && !risk?.reason) return null
  return (
    <div role="status" className="lab-inset space-y-1 border-b border-brand-yellow/25 bg-brand-yellow/5 py-3 text-sm text-brand-yellow">
      {hedge.belowMinimum && <p>No position opened. The {usd(hedge.target)} target falls below the 1,000 USDG opening minimum after lot rounding. {hedge.side === 'shortUSD' ? 'Both paths show unhedged holdings.' : 'No hedge gains or costs are included.'}</p>}
      {risk?.reason && (
        <p>
          <strong>{history ? 'Hedge stopped on ' + prettyDate(risk.date) : 'Hedge at risk of liquidation'}</strong>
          {risk.reason === 'Uncovered carry'
            ? ' · Carry exceeds the assigned margin.'
            : ' · Equity reached or fell below the ' + (risk.closeOnly ? '2% market-close' : '0.10% live') + ' maintenance requirement.'}
          {' '}Exit proceeds are unknown after a breach.
        </p>
      )}
    </div>
  )
}

export function ResultStats({ hedge, point, risk, history }: ResultsProps) {
  const net = point.close?.net
  const displayed = (raw: bigint) => number(inUnits(cap - raw, priceScale), 4)
  const reduction = history?.effectiveness
  return (
    <dl className="lab-stats lab-inset">
      <div>
        <dt>{history ? 'Full period net P&L' : 'Net hedge P&L'}</dt>
        <dd className={color(net ?? 0n)}>{net == null ? '—' : usd(net, true, 0)}</dd>
        <dd className="lab-caption">{point.close ? usd(point.close.cost, false, 0) + ' in costs' : 'No modeled exit'}</dd>
      </div>
      {history ? (
        <div>
          <dt>Variance reduction</dt>
          <dd className={color(reduction ?? 0)}>{reduction == null ? '—' : number(100 * reduction, 1) + '%'}</dd>
          <dd className="lab-caption">{reduction == null ? 'No comparison' : reduction < 0 ? 'More variable' : 'Daily buying power'}</dd>
        </div>
      ) : (
        <div>
          <dt>PLXY price</dt>
          <dd>{displayed(point.market.raw)}</dd>
          <dd className="lab-caption">From {displayed(hedge.start.raw)}</dd>
        </div>
      )}
      <div>
        <dt>{history ? 'Lowest margin buffer' : 'Margin buffer'}</dt>
        <dd className={risk?.reason ? 'text-brand-yellow' : ''}>{risk ? usd(risk.buffer, false, 0) : '—'}</dd>
        <dd className="lab-caption">{!risk ? 'No position' : history ? prettyDate(risk.date) : 'Equity less maintenance'}</dd>
      </div>
    </dl>
  )
}

export function CoverageComparison({ history, metric, select }: {
  history: HistoryResult
  metric: Metric
  select: (coverage: number) => void
}) {
  const [expanded, setExpanded] = useState(false)
  if (!history.hedge.exposed) return null
  return (
    <details className="lab-levels border-t border-brand-border/20" onToggle={e => { setExpanded(e.currentTarget.open); }}>
      <summary className="lab-summary">Compare coverage levels</summary>
      {expanded && <div className="lab-inset pb-4">
        <p className="lab-note">Select a coverage level to update the chart. Low and end values are in {unit(history.hedge, metric)}, after costs, over the chart dates.</p>
        <table className="mt-3 w-full table-fixed" aria-label="Coverage comparison">
          <thead>
            <tr><th>Coverage</th><th>Low</th><th>End</th><th>Variance reduction</th><th>Costs</th></tr>
          </thead>
          <tbody>
            {compareCoverage(history).map(row => {
              const active = history.hedge.input.coverage === row.coverage
              return (
                <tr key={row.coverage} className={active ? 'bg-brand-peach/10' : ''}>
                  <th scope="row">
                    <button type="button" className="w-full py-2.5 text-left text-brand-peach underline underline-offset-4"
                      aria-pressed={active} onClick={() => { select(row.coverage); }}>{row.coverage}%</button>
                  </th>
                  {row.issue !== null ? <td colSpan={4} className="text-brand-yellow">{row.issue}</td> : <>
                    <td>{row.low && metricAmount(row.low[metric], metric)}</td>
                    <td>{row.end && metricAmount(row.end[metric], metric)}</td>
                    <td>{row.effectiveness == null ? '—' : number(row.effectiveness * 100, 1) + '%'}</td>
                    <td>{row.cost == null ? '—' : usd(row.cost, false, 0)}</td>
                  </>}
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>}
    </details>
  )
}

export function RisingCostReview({ review, onReplay }: { review: RisingCosts; onReplay: () => void }) {
  const { worst, replay, helped, complete, rising, total, breached, tooSmall } = review
  if (!worst || !replay) return null
  return (
    <Panel className="lab-review lab-pad">
      <div>
        <h2 className="lab-heading">Did the hedge help when bills rose?</h2>
        <p className="mt-2 text-sm leading-relaxed">
          {complete ? <>
            After costs, it extended runway in <strong>{helped} of {complete}</strong> completed periods with rising expenses.
          </> : 'No rising-cost period had a complete hedge.'}
          {breached > 0 && <> Margin breached in {breached}.</>}
          {tooSmall > 0 && <> The order was too small to open in {tooSmall}.</>}
        </p>
        <p className="lab-note mt-2">
          We start fresh on each observation in the past year and exit on the first quote at least 30 days later.
          {' '}Bills rose in {rising} of {total} overlapping periods.
        </p>
      </div>
      <div className="lab-review-case">
        <h3 className="text-sm font-semibold">Largest increase in monthly spend</h3>
        <p className="my-1 font-mono text-xl">
          +{number(worst.rise * 100, 2)}%
          <span className="text-content-tertiary"> · </span>
          <span className={color(worst.daysGained ?? 0)}>{worst.daysGained === null ? 'No exit' : signed(worst.daysGained) + ' days'}</span>
        </p>
        <button type="button" className="text-left text-sm text-brand-peach underline underline-offset-4" onClick={onReplay}>
          Replay {prettyDate(replay[0].date)} – {prettyDate(replay[replay.length - 1].date)} ↑
        </button>
      </div>
    </Panel>
  )
}

export function ExposureBreakdown({ hedge, onTest }: { hedge: Hedge; onTest: (code: Currency) => void }) {
  const codes = relevantCurrencies(hedge)
  const rows = codes.map(code => ({ code, ...sensitivity(hedge, code) }))
  const peak = Math.max(...rows.map(row => Math.max(row.spending, row.offset)))
  return (
    <AnalysisDetails title="Which risks remain?" hint="Test the impact of each currency on your bills.">
      <p className="lab-note mt-1">If one currency rises 1% at entry, compare the USD needed to preserve runway with the gross PLXY gain. Select a row to stress it by 5%.</p>
      <div className="lab-sensitivity lab-sensitivity-head">
        <span>FX</span>
        <span aria-hidden="true" />
        <span className="lab-needed">Needed</span>
        <span className="text-chart-blue">Hedge</span>
        <span>Gap</span>
      </div>
      {rows.map(({ code, spending, offset, residual }) => (
        <button type="button" className="lab-sensitivity" key={code} onClick={() => { onTest(code); }}
          title={'Stress ' + currencyName(code) + ' by +5%'} aria-description={`Test ${code} up 5%. Needed $${number(spending, 2)}, hedge $${number(offset, 2)}, gap $${signed(residual, 2)}`}>
          <strong>{code}</strong>
          <span className="space-y-1" aria-hidden="true">
            {[spending, offset].map((value, i) => <span key={i} className={'block h-1.5 ' + (i ? 'bg-chart-blue' : 'lab-needed-bar')}
              style={{ width: String(peak ? 100 * value / peak : 0) + '%' }} />)}
          </span>
          <span>{number(spending, 2)}</span>
          <span>{number(offset, 2)}</span>
          <span className={residual < 0 ? 'lab-loss' : ''}>{signed(residual, 2)}</span>
        </button>
      ))}
      <p className="lab-note mt-3">USD, before costs. A negative gap means a shortfall. A positive gap means the hedge adds exposure beyond your bills.</p>
    </AnalysisDetails>
  )
}

export function CostBreakdown({ hedge, point, history }: Omit<ResultsProps, 'risk'>) {
  const { close } = point
  return (
    <AnalysisDetails title="Hedge economics" hint={close ? usd(close.cost) + ' in total costs' : 'Final costs unknown'}>
      <p className="lab-note mt-1">
        {history ? 'Full period' : 'Scenario'} · {number(Number(hedge.lots) * 100)} PLXY · {number(hedge.input.annualCarryBps / 100, 2)}% annual carry
      </p>
      <dl className="mt-4 space-y-3 text-sm">
        <CostLines hedge={hedge} close={close} days={point.days} />
        <div className="lab-pair"><dt>Monthly spend at entry</dt><dd>{usd(hedge.monthly)}</dd></div>
        <div className="lab-pair"><dt>Monthly spend at end</dt><dd>{usd(point.monthly)}</dd></div>
      </dl>
      <p className="lab-note mt-4">
        {close
          ? 'Margin stays part of the treasury. Carry applies to the maximum possible profit of ' + usd(hedge.maxProfit) + ', regardless of leverage.'
          : 'Settlement depends on the liquidation price and charges. The model omits the exit instead of guessing that price.'}
      </p>
    </AnalysisDetails>
  )
}

export function CostLines({ hedge, close, days }: { hedge: Position; close: Close | null; days: number }) {
  const costs: [string, bigint][] = close ? [
    ['Gross PLXY P&L', close.gross],
    ['Carry · ' + String(days) + ' days', -close.carry],
    ['Execution fees', -close.fees],
    ['Opening reward', -hedge.reward],
    ['Adverse price shifts', -close.confidence],
    ['Virtual price impact', -close.vpi],
    ...(close.frozenSpread ? [['Frozen close spread', -close.frozenSpread] as [string, bigint]] : []),
  ] : []

  return (
    <>
      {costs.map(([label, amount]) => (
        <div className="lab-pair" key={label}>
          <dt>{label}</dt>
          <dd>{usd(amount, true)}</dd>
        </div>
      ))}
      <div className="lab-pair border-t border-brand-border/25 pt-3 font-semibold">
        <dt>Net hedge P&amp;L</dt>
        <dd className={color(close?.net ?? 0n)}>{close ? usd(close.net, true) : 'Unavailable'}</dd>
      </div>
    </>
  )
}
