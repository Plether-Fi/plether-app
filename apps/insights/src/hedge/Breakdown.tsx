import { useMessages } from '../i18n/sandbox'
import { useState } from 'react'
import { Panel } from '../components/ui'
import { AnalysisDetails } from './LabShell'
import { cap, inUnits, priceScale } from './basket'
import { color, type Metric } from './format'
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
  const i18n = useMessages()
  if (!hedge.belowMinimum && !risk?.reason) return null
  return (
    <div
      role="status"
      className="lab-inset space-y-1 border-b border-brand-yellow/25 bg-brand-yellow/5 py-3 text-sm text-brand-yellow"
    >
      {hedge.belowMinimum && (
        <p>
          {i18n.t('sandbox.noPositionOpenedTheTargetFalls', {
            usd: i18n.usd(hedge.target),
            state:
              hedge.side === 'shortUSD'
                ? i18n.t('sandbox.bothPathsShowUnhedgedHoldings')
                : i18n.t('sandbox.noHedgeGainsOrCostsAre'),
          })}
        </p>
      )}
      {risk?.reason && (
        <p>
          <strong>
            {history
              ? i18n.t('sandbox.hedgeStoppedOn', { prettyDate: i18n.prettyDate(risk.date) })
              : i18n.t('sandbox.hedgeAtRiskOfLiquidation')}
          </strong>
          {i18n.t('sandbox.exitProceedsAreUnknownAfterA', {
            state:
              risk.reason === 'carry'
                ? i18n.t('sandbox.carryExceedsTheAssignedMargin')
                : i18n.t('sandbox.equityReachedOrFellBelowThe', {
                    state: risk.closeOnly ? i18n.t('sandbox.period2MarketClose') : i18n.t('sandbox.period010Live'),
                  }),
          })}
        </p>
      )}
    </div>
  )
}

export function ResultStats({ hedge, point, risk, history }: ResultsProps) {
  const i18n = useMessages()
  const net = point.close?.net
  const displayed = (raw: bigint) => i18n.number(inUnits(cap - raw, priceScale), 4)
  const reduction = history?.effectiveness
  return (
    <dl className="lab-stats lab-inset">
      <div>
        <dt>{history ? i18n.t('sandbox.fullPeriodNetPL') : i18n.t('sandbox.netHedgePL')}</dt>
        <dd className={color(net ?? 0n)}>{net == null ? '—' : i18n.usd(net, true, 0)}</dd>
        <dd className="lab-caption">
          {point.close
            ? i18n.t('sandbox.inCosts', { usd: i18n.usd(point.close.cost, false, 0) })
            : i18n.t('sandbox.noModeledExit')}
        </dd>
      </div>
      {history ? (
        <div>
          <dt>{i18n.t('sandbox.varianceReduction')}</dt>
          <dd className={color(reduction ?? 0)}>{reduction == null ? '—' : i18n.percent(100 * reduction)}</dd>
          <dd className="lab-caption">
            {reduction == null
              ? i18n.t('sandbox.noComparison')
              : reduction < 0
                ? i18n.t('sandbox.moreVariable')
                : i18n.t('sandbox.dailyBuyingPower')}
          </dd>
        </div>
      ) : (
        <div>
          <dt>{i18n.t('sandbox.plxyPrice')}</dt>
          <dd>{displayed(point.market.raw)}</dd>
          <dd className="lab-caption">{i18n.t('sandbox.from', { displayed: displayed(hedge.start.raw) })}</dd>
        </div>
      )}
      <div>
        <dt>{history ? i18n.t('sandbox.lowestMarginBuffer') : i18n.t('sandbox.marginBuffer')}</dt>
        <dd className={risk?.reason ? 'text-brand-yellow' : ''}>{risk ? i18n.usd(risk.buffer, false, 0) : '—'}</dd>
        <dd className="lab-caption">
          {!risk
            ? i18n.t('sandbox.noPosition')
            : history
              ? i18n.prettyDate(risk.date)
              : i18n.t('sandbox.equityLessMaintenance')}
        </dd>
      </div>
    </dl>
  )
}

export function CoverageComparison({
  history,
  metric,
  select,
}: {
  history: HistoryResult
  metric: Metric
  select: (coverage: number) => void
}) {
  const i18n = useMessages()
  const [expanded, setExpanded] = useState(false)
  if (!history.hedge.exposed) return null
  return (
    <details
      className="lab-levels border-t border-brand-border/20"
      onToggle={e => {
        setExpanded(e.currentTarget.open)
      }}
    >
      <summary className="lab-summary">{i18n.t('sandbox.compareCoverageLevels')}</summary>
      {expanded && (
        <div className="lab-inset pb-4">
          <p className="lab-note">
            {i18n.t('sandbox.selectACoverageLevelToUpdate', { unit: i18n.unit(history.hedge, metric) })}
          </p>
          <div className="overflow-x-auto">
            <table className="mt-3 w-full" aria-label={i18n.t('sandbox.coverageComparison')}>
              <thead>
                <tr>
                  <th>{i18n.t('sandbox.coverage')}</th>
                  <th>{i18n.t('sandbox.low')}</th>
                  <th>{i18n.t('sandbox.end')}</th>
                  <th>{i18n.t('sandbox.varianceReduction')}</th>
                  <th>{i18n.t('sandbox.costs')}</th>
                </tr>
              </thead>
              <tbody>
                {compareCoverage(history).map(row => {
                  const active = history.hedge.input.coverage === row.coverage
                  return (
                    <tr key={row.coverage} className={active ? 'bg-brand-peach/10' : ''}>
                      <th scope="row">
                        <button
                          type="button"
                          className="w-full py-2.5 text-left text-brand-peach underline underline-offset-4"
                          aria-pressed={active}
                          onClick={() => {
                            select(row.coverage)
                          }}
                        >
                          {i18n.percent(row.coverage, 0)}
                        </button>
                      </th>
                      {row.issue !== null ? (
                        <td colSpan={4} className="text-brand-yellow">
                          {row.issue.code === 'stopped'
                            ? i18n.t('sandbox.comparison.stopped', { date: i18n.fmt.calendarDay(row.issue.date) })
                            : i18n.t('sandbox.comparison.minimum')}
                        </td>
                      ) : (
                        <>
                          <td>{row.low && i18n.metricAmount(row.low[metric], metric)}</td>
                          <td>{row.end && i18n.metricAmount(row.end[metric], metric)}</td>
                          <td>{row.effectiveness == null ? '—' : i18n.percent(row.effectiveness * 100)}</td>
                          <td>{row.cost == null ? '—' : i18n.usd(row.cost, false, 0)}</td>
                        </>
                      )}
                    </tr>
                  )
                })}
              </tbody>
            </table>
          </div>
        </div>
      )}
    </details>
  )
}

export function RisingCostReview({ review, onReplay }: { review: RisingCosts; onReplay: () => void }) {
  const i18n = useMessages()
  const { worst, replay, helped, complete, rising, total, breached, tooSmall } = review
  if (!worst || !replay) return null
  return (
    <Panel className="lab-review lab-pad">
      <div>
        <h2 className="lab-heading">{i18n.t('sandbox.didTheHedgeHelpWhenBills')}</h2>
        <p className="mt-2 text-sm leading-relaxed">
          {complete ? (
            <>
              {i18n.rich('sandbox.afterCostsItExtendedRunwayIn', {
                strong: <strong>{i18n.t('sandbox.helpedOfComplete', { helped, complete })}</strong>,
              })}
            </>
          ) : (
            i18n.t('sandbox.noRisingCostPeriodHadA')
          )}
          {breached > 0 && <>{i18n.t('sandbox.marginBreachedIn', { breached })}</>}
          {tooSmall > 0 && <>{i18n.t('sandbox.theOrderWasTooSmallTo', { tooSmall })}</>}
        </p>
        <p className="lab-note mt-2">{i18n.t('sandbox.weStartFreshOnEachObservation', { rising, total })}</p>
      </div>
      <div className="lab-review-case">
        <h3 className="text-sm font-semibold">{i18n.t('sandbox.largestIncreaseInMonthlySpend')}</h3>
        <p className="my-1 font-mono text-xl">
          {i18n.percent(worst.rise * 100, 2, true)}
          <span className="text-content-tertiary"> · </span>
          <span className={color(worst.daysGained ?? 0)}>
            {worst.daysGained === null
              ? i18n.t('sandbox.noExit')
              : i18n.t('sandbox.days', { signed: i18n.signed(worst.daysGained) })}
          </span>
        </p>
        <button type="button" className="text-left text-sm text-brand-peach underline underline-offset-4" onClick={onReplay}>
          {i18n.t('sandbox.replay', {
            prettyDate: i18n.prettyDate(replay[0].date),
            prettyDate2: i18n.prettyDate(replay[replay.length - 1].date),
          })}
        </button>
      </div>
    </Panel>
  )
}

export function ExposureBreakdown({ hedge, onTest }: { hedge: Hedge; onTest: (code: Currency) => void }) {
  const i18n = useMessages()
  const codes = relevantCurrencies(hedge)
  const rows = codes.map(code => ({ code, ...sensitivity(hedge, code) }))
  const peak = Math.max(...rows.map(row => Math.max(row.spending, row.offset)))
  return (
    <AnalysisDetails title={i18n.t('sandbox.whichRisksRemain')} hint={i18n.t('sandbox.testTheImpactOfEachCurrency')}>
      <p className="lab-note mt-1">{i18n.t('sandbox.ifOneCurrencyRises1At')}</p>
      <div className="lab-sensitivity lab-sensitivity-head">
        <span>{i18n.t('sandbox.fx')}</span>
        <span aria-hidden="true" />
        <span className="lab-needed">{i18n.t('sandbox.needed')}</span>
        <span className="text-chart-blue">{i18n.t('sandbox.hedge')}</span>
        <span>{i18n.t('sandbox.gap')}</span>
      </div>
      {rows.map(({ code, spending, offset, residual }) => (
        <button
          type="button"
          className="lab-sensitivity"
          key={code}
          onClick={() => {
            onTest(code)
          }}
          title={i18n.t('sandbox.stressBy5', { currencyName: i18n.currencyName(code) })}
          aria-description={i18n.t('sandbox.testUp5NeededHedgeGap', {
            code,
            spending: i18n.number(spending, 2),
            offset: i18n.number(offset, 2),
            signed: i18n.signed(residual, 2),
          })}
        >
          <strong>{code}</strong>
          <span className="space-y-1" aria-hidden="true">
            {[spending, offset].map((value, i) => (
              <span
                key={i}
                className={'block h-1.5 ' + (i ? 'bg-chart-blue' : 'lab-needed-bar')}
                style={{ width: String(peak ? (100 * value) / peak : 0) + '%' }}
              />
            ))}
          </span>
          <span>{i18n.number(spending, 2)}</span>
          <span>{i18n.number(offset, 2)}</span>
          <span className={residual < 0 ? 'lab-loss' : ''}>{i18n.signed(residual, 2)}</span>
        </button>
      ))}
      <p className="lab-note mt-3">{i18n.t('sandbox.usdBeforeCostsANegativeGap')}</p>
    </AnalysisDetails>
  )
}

export function CostBreakdown({ hedge, point, history }: Omit<ResultsProps, 'risk'>) {
  const i18n = useMessages()
  const { close } = point
  return (
    <AnalysisDetails
      title={i18n.t('sandbox.hedgeEconomics')}
      hint={close ? i18n.t('sandbox.inTotalCosts', { usd: i18n.usd(close.cost) }) : i18n.t('sandbox.finalCostsUnknown')}
    >
      <p className="lab-note mt-1">
        {i18n.t('sandbox.plxyAnnualCarry', {
          state: history ? i18n.t('sandbox.fullPeriod') : i18n.t('sandbox.scenario'),
          lots: i18n.number(Number(hedge.lots) * 100),
          annualCarryBps: i18n.number(hedge.input.annualCarryBps / 100, 2),
        })}
      </p>
      <dl className="mt-4 space-y-3 text-sm">
        <CostLines hedge={hedge} close={close} days={point.days} />
        <div className="lab-pair">
          <dt>{i18n.t('sandbox.monthlySpendAtEntry')}</dt>
          <dd>{i18n.usd(hedge.monthly)}</dd>
        </div>
        <div className="lab-pair">
          <dt>{i18n.t('sandbox.monthlySpendAtEnd')}</dt>
          <dd>{i18n.usd(point.monthly)}</dd>
        </div>
      </dl>
      <p className="lab-note mt-4">
        {close
          ? i18n.t('sandbox.marginStaysPartOfTheTreasury', { usd: i18n.usd(hedge.maxProfit) })
          : i18n.t('sandbox.settlementDependsOnTheLiquidationPrice')}
      </p>
    </AnalysisDetails>
  )
}

export function CostLines({ hedge, close, days }: { hedge: Position; close: Close | null; days: number }) {
  const i18n = useMessages()
  const costs: [string, bigint][] = close ? [
    [i18n.t('sandbox.grossPlxyPL'), close.gross],
    [i18n.t('sandbox.carryDays', { days: i18n.number(days) }), -close.carry],
    [i18n.t('sandbox.executionFees'), -close.fees],
    [i18n.t('sandbox.openingReward'), -hedge.reward],
    [i18n.t('sandbox.adversePriceShifts'), -close.confidence],
    [i18n.t('sandbox.virtualPriceImpact'), -close.vpi],
    ...(close.frozenSpread ? [[i18n.t('sandbox.frozenCloseSpread'), -close.frozenSpread] as [string, bigint]] : []),
  ] : []

  return (
    <>
      {costs.map(([label, amount]) => (
        <div className="lab-pair" key={label}>
          <dt>{label}</dt>
          <dd>{i18n.usd(amount, true)}</dd>
        </div>
      ))}
      <div className="lab-pair border-t border-brand-border/25 pt-3 font-semibold">
        <dt>{i18n.t('sandbox.netHedgePL')}</dt>
        <dd className={color(close?.net ?? 0n)}>{close ? i18n.usd(close.net, true) : i18n.t('sandbox.unavailable')}</dd>
      </div>
    </>
  )
}
