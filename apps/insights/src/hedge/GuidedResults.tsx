import { useMessages } from '../i18n/sandbox'
import { useId, type ReactNode } from 'react'
import { SlidingGroup } from '../components/SlidingGroup'
import { inUnits } from './basket'
import { color } from './format'
import type { GuidedRates } from './guidedRates'
import { closeHedge, economics, health, type Close, type Position } from './position'
import { RateChart } from './RateChart'

interface Trade {
  hedge: Position
  close: Close | null
}

function WarningIcon() {
  return (
    <svg className="guide-alert-icon size-4" viewBox="0 0 20 20" aria-hidden="true">
      <path d="M8.7 3.2a1.5 1.5 0 0 1 2.6 0l7 12.1a1.5 1.5 0 0 1-1.3 2.2H3a1.5 1.5 0 0 1-1.3-2.2zM10 7.5v4M10 14.3v.1" />
    </svg>
  )
}

export function Outcome({ hedge, close, headline, detail, riskExample, breachDate, children }: Trade & {
  headline: ReactNode
  detail: ReactNode
  riskExample?: string
  breachDate?: string
  children: ReactNode
}) {
  const i18n = useMessages()
  let title = headline
  let description = detail
  if (hedge.belowMinimum) {
    const minimum = BigInt(economics.minimumOpenNotionalAssets)
    title = i18n.t('sandbox.thisAmountIsBelowTheMinimum')
    description = <>{i18n.t('sandbox.afterRoundingToWholeLotsThe', {
      usd: i18n.usd(hedge.target),
      usd2: i18n.usd(minimum, false, 0),
    })}</>
  } else if (!close) {
    title = breachDate
      ? <>{i18n.rich('sandbox.thisHedgeNeeded', {
        strong: <strong className="text-brand-yellow">{i18n.t('sandbox.moreMargin')}</strong>,
      })}</>
      : <>{i18n.rich('sandbox.youDNeedToToKeep', {
        strong: <strong className="text-brand-yellow">{i18n.t('sandbox.addMargin')}</strong>,
      })}</>
    description = breachDate
      ? <>{i18n.t('sandbox.onThePositionNoLongerMet', { prettyDate: i18n.prettyDate(breachDate) })}</>
      : i18n.t('sandbox.withoutExtraFundsTheHedgeMay')
  }
  return (
    <div className="guide-hero">
      <div className="guide-summary" role="status" aria-label={i18n.t('sandbox.hedgeResult')} aria-atomic="true">
        <h3 className="quiz-heading">{title}</h3>
        <p className="quiz-prompt">{description}</p>
      </div>
      {!hedge.belowMinimum && <dl className="guide-capital">
        <div><dt>{i18n.t('sandbox.cashToOpen')}</dt><dd>{i18n.usd(hedge.deposit + hedge.reward)}</dd></div>
        <div><dt>{i18n.t('sandbox.leverage')}</dt><dd>{i18n.number(hedge.input.leverage)}×</dd></div>
      </dl>}
      {children}
      {!hedge.belowMinimum && <div className="guide-margin">
        {riskExample
          ? <p className="guide-risk"><WarningIcon />{i18n.t('sandbox.couldRequireMoreMargin', { riskExample })}</p>
          : <p className="lab-note">{i18n.t('sandbox.youMayNeedMoreMarginAs')}</p>}
      </div>}
    </div>
  )
}

export function Movement({ label, value, min, max, step, display, low, high, change }: {
  label: string; value: number; min: number; max: number; step: number; display: string
  low: string; high: string; change: (value: number) => void
}) {
  return (
    <label className="guide-move">
      <span className="lab-pair">{label}<strong>{display}</strong></span>
      <input type="range" className="lab-slider" min={min} max={max} step={step} value={value}
        aria-label={label} aria-valuetext={display} onChange={event => { change(event.target.valueAsNumber); }} />
      <span className="lab-pair lab-note"><span>{low}</span><span>{high}</span></span>
    </label>
  )
}

function Net({ close, historical = false }: { close: Close | null | undefined; historical?: boolean }) {
  const i18n = useMessages()
  if (close === undefined) return <strong>{i18n.t('sandbox.unavailable')}</strong>
  if (!close) return <strong className="guide-warning"><WarningIcon />{historical ? i18n.t('sandbox.marginBreach') : i18n.t('sandbox.marginRisk')}</strong>
  return <strong className={color(close.net)}>{i18n.usd(close.net, true)}</strong>
}

interface RateControl {
  rates: GuidedRates
  value: number
  change: (value: number) => void
}

export function DollarScenarios({ rates, value, change, distance, days }: RateControl & {
  distance: number
  days: number
}) {
  const i18n = useMessages()
  const { base, large } = rates
  // Both quotes are dollars per unit of foreign currency. A higher quote
  // means a weaker dollar, regardless of which side of the hedge was chosen.
  const directions = [i18n.t('sandbox.weakerUsd'), i18n.t('sandbox.noChange'), i18n.t('sandbox.strongerUsd')]
  const choices = [base + distance, base, base - distance].map(rates.at)
  return (
    <div className="guide-scenarios">
      <div className="lab-pair">
        <h2 className="lab-heading" tabIndex={-1}>{i18n.t('sandbox.tryADollarMove')}</h2>
        <span className="lab-note">{i18n.t('sandbox.hedgeAfterCostsDays', { days })}</span>
      </div>
      <SlidingGroup
        indicatorClassName="guide-options-indicator"
        className={'guide-options' + (large ? ' guide-wide' : '')}
        role="group"
        aria-label={i18n.t('sandbox.compareCurrencyMoves')}
      >
        {choices.map(({ label, value: quote, close }, index) => (
          <button key={directions[index]} type="button" aria-pressed={value === quote} disabled={close === undefined}
            className={close === null ? 'guide-risk-option' : undefined} onClick={() => { change(quote); }}>
            <span className="guide-direction">{directions[index]}</span>
            <span className="guide-quote">{label}</span>
            <Net close={close} />
          </button>
        ))}
      </SlidingGroup>
    </div>
  )
}

export function RateExplorer({ rates, belowMinimum, value, change, label, display, low, high }: RateControl & {
  belowMinimum: boolean
  label: string
  display: string
  low: string
  high: string
}) {
  const i18n = useMessages()
  const { min, max, step } = rates
  if (belowMinimum) {
    return <Movement label={label} value={value} min={min} max={max} step={step} display={display}
      low={low} high={high} change={change} />
  }
  return (
    <div className="guide-moves">
      <div className="lab-pair">
        <h3 className="lab-heading">{i18n.t('sandbox.exploreOtherRates')}</h3>
        <span className="guide-hint">
          <svg className="size-4" viewBox="0 0 18 14" aria-hidden="true"><path d="M1 7h16M5 3 1 7l4 4M13 3l4 4-4 4" /></svg>
          {i18n.t('sandbox.tapOrDrag')}
        </span>
      </div>
      <div className="guide-move">
        <div className="lab-pair">{label}<strong>{display}</strong></div>
        <div className="lab-pair guide-net-value"><span>{i18n.t('sandbox.hedgeAfterCosts')}</span><Net close={rates.at(value).close} /></div>
        <RateChart rates={rates} value={value} label={label} low={low} high={high} change={change} />
      </div>
    </div>
  )
}

export function Replay({ total, rising, complete, helped, risk, hedge, close, days }: Trade & {
  total: number; rising: number; complete: number; helped: number; risk: string; days: number
}) {
  const i18n = useMessages()
  // A replay can last longer than 30 calendar days over holidays. Reprice
  // its original position for exactly that time at unchanged opening rates.
  const neutral = hedge.belowMinimum || health(hedge, hedge.start, days, false).reason
    ? null : closeHedge(hedge, hedge.start, days, false)
  return (
    <div className="guide-replay">
      <h3 className="lab-heading">{i18n.t('sandbox.howOftenDidThisHappen')}</h3>
      <p>{i18n.rich('sandbox.inWeCheckedOverThePast', {
        risk,
        strong: <strong>{i18n.t('sandbox.risingOfTotal', { rising, total })}</strong>,
        state: total === 1 ? i18n.t('sandbox.period') : i18n.t('sandbox.periods'),
      })}</p>
      {complete > 0 && <p>{i18n.rich('sandbox.duringThoseIncreasesTheHedgeGained', {
        strong: <strong>{i18n.t('sandbox.helpedOfComplete', { helped, complete })}</strong>,
        state: complete === 1 ? i18n.t('sandbox.simulation2') : i18n.t('sandbox.simulations'),
      })}</p>}
      {rising > complete && <p>{i18n.t('sandbox.inTheHedgeCouldnTOpen', {
        rising: rising - complete,
        state: rising - complete === 1 ? i18n.t('sandbox.case') : i18n.t('sandbox.cases'),
      })}</p>}
      <p className="lab-note">{i18n.t('sandbox.eachPeriodStartsOnADifferent')}</p>
      {!hedge.belowMinimum && <dl className="guide-flat">
        <div className="lab-pair"><dt>{i18n.t('sandbox.hedgeAfterCosts')}</dt><dd><Net close={close} historical /></dd></div>
        <div className="lab-pair"><dt>{i18n.t('sandbox.ifRatesHadStayedFlat')}</dt><dd><Net close={neutral} /></dd></div>
      </dl>}
    </div>
  )
}

export function BeforeAfter({ label, before, after }: { label: string; before: string; after: string }) {
  const i18n = useMessages()
  return (
    <div className="guide-before">
      <p className="lab-note">{label}</p>
      <p>{before} <span aria-hidden="true">→</span><span className="sr-only">{i18n.t('sandbox.to')}</span> <strong>{after}</strong></p>
    </div>
  )
}

export function Comparison({ hedge, close, title, plain, hedged, exposure, coverageLabel, end, children }: Trade & {
  title: string
  plain: string
  hedged: string
  exposure: bigint
  coverageLabel: string
  end?: string
  children: ReactNode
}) {
  const i18n = useMessages()
  const contextId = useId()
  const offset = close && !hedge.belowMinimum && exposure > 0n ? Math.min(1, Math.max(0, inUnits(close.net, exposure))) : null
  const withHedge = hedge.belowMinimum ? i18n.t('sandbox.belowMinimum') : close ? hedged : i18n.t('sandbox.unknown')
  const longest = Math.max(plain.length, withHedge.length)
  const size = longest > 14 ? 'stacked' : longest > 9 ? 'compact' : 'regular'
  const result = hedge.belowMinimum ? '' : close ? color(close.net) : 'text-brand-yellow'
  return (
    <>
      <div className="guide-context" id={contextId}>
        {end && <p className="guide-dates">{i18n.prettyDate(hedge.start.date)} – {i18n.prettyDate(end)}</p>}
        <p>{children}</p>
      </div>
      <div className="guide-comparison">
        <h2 className="lab-heading" tabIndex={-1} aria-describedby={contextId}>{title}</h2>
        <dl data-size={size}>
          <div className="lab-pair"><dt>{i18n.t('sandbox.withoutAHedge')}</dt><dd>{plain}</dd></div>
          <div className={'lab-pair ' + result}><dt>{i18n.t('sandbox.withAHedge')}</dt><dd>{withHedge}</dd></div>
        </dl>
        {offset !== null && <div className="guide-coverage">
          <div className="guide-meter" aria-hidden="true">
            <div style={{ width: String(100 * offset) + '%' }} />
          </div>
          <span>{i18n.fundedPercent(offset)} {coverageLabel}</span>
        </div>}
      </div>
    </>
  )
}

export function Explanation({
  hedge,
  close,
  stress,
  note,
  children,
}: Trade & {
  stress: boolean
  note: ReactNode
  children: ReactNode
}) {
  const i18n = useMessages()
  const long = hedge.side === 'longUSD'
  return (
    <div className="guide-detail">
      {note && <p className="guide-note">{note}</p>}
      <details className="guide-why">
        <summary className="lab-summary">
          {long ? i18n.t('sandbox.howALongUsdHedgeWorks') : i18n.t('sandbox.howAShortUsdHedgeWorks')}
        </summary>
        <div>
          <p>{children}</p>
          {!hedge.belowMinimum && (
            <>
              <p>
                {i18n.t('sandbox.youPutDownAsADeposit', {
                  usd: i18n.usd(hedge.deposit),
                  usd2: i18n.usd(hedge.reward),
                  leverage: hedge.input.leverage,
                  usd3: i18n.usd(hedge.notional),
                })}
              </p>
              {close && (
                <dl className="guide-flat">
                  <div className="lab-pair">
                    <dt>{i18n.t('sandbox.beforeCosts')}</dt>
                    <dd>{i18n.usd(close.gross, true)}</dd>
                  </div>
                  <div className="lab-pair">
                    <dt>{i18n.t('sandbox.feesAndCarryingCosts')}</dt>
                    <dd>{i18n.usd(-close.cost)}</dd>
                  </div>
                  <div className="lab-pair font-semibold">
                    <dt>{i18n.t('sandbox.afterCosts')}</dt>
                    <dd className={color(close.net)}>{i18n.usd(close.net, true)}</dd>
                  </div>
                </dl>
              )}
              {stress && <p className="lab-note">{i18n.t('sandbox.thisExampleChecksMarginOnlyAt')}</p>}
            </>
          )}
        </div>
      </details>
    </div>
  )
}
