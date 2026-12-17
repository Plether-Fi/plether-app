import { useId, type ReactNode } from 'react'
import { SlidingGroup } from '../components/SlidingGroup'
import { inUnits } from './basket'
import { color, fundedPercent, prettyDate, usd } from './format'
import type { GuidedRates } from './guidedRates'
import { closeHedge, economics, health, type Close, type Position } from './position'
import { RateChart } from './RateChart'

interface Trade {
  hedge: Position
  close: Close | null
}

function WarningIcon() {
  return (
    <svg className="guide-alert-icon" width="17" height="17" viewBox="0 0 20 20" aria-hidden="true">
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
  let title = headline
  let description = detail
  if (hedge.belowMinimum) {
    const minimum = BigInt(economics.minimumOpenNotionalAssets)
    title = 'This amount is below the minimum'
    description = <>After rounding to whole lots, the {usd(hedge.target)} target misses the {usd(minimum, false, 0)} minimum. No hedge opens and no fees apply.</>
  } else if (!close) {
    title = breachDate
      ? <>This hedge needed <strong className="text-brand-yellow">more margin</strong></>
      : <>You’d need to <strong className="text-brand-yellow">add margin</strong> to keep your position open</>
    description = breachDate
      ? <>On {prettyDate(breachDate)}, the position no longer met the margin requirement. The payout is unknown.</>
      : 'Without extra funds, the hedge may close. The final payout is unknown.'
  }
  return (
    <div className="guide-hero">
      <div className="guide-summary" role="status" aria-label="Hedge result" aria-atomic="true">
        <h3 className="quiz-heading">{title}</h3>
        <p className="quiz-prompt">{description}</p>
      </div>
      {!hedge.belowMinimum && <dl className="guide-capital">
        <div><dt>Cash to open</dt><dd>{usd(hedge.deposit + hedge.reward)}</dd></div>
        <div><dt>Leverage</dt><dd>{hedge.input.leverage}×</dd></div>
      </dl>}
      {children}
      {!hedge.belowMinimum && <div className="guide-margin">
        {riskExample
          ? <p className="guide-risk"><WarningIcon />{riskExample} could require more margin.</p>
          : <p className="lab-note">You may need more margin as rates change.</p>}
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
  if (close === undefined) return <strong>Unavailable</strong>
  if (!close) return <strong className="guide-warning"><WarningIcon />{historical ? 'Margin breach' : 'Margin risk'}</strong>
  return <strong className={color(close.net)}>{usd(close.net, true)}</strong>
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
  const { base, large } = rates
  // Both quotes are dollars per unit of foreign currency. A higher quote
  // means a weaker dollar, regardless of which side of the hedge was chosen.
  const directions = ['Weaker USD', 'No change', 'Stronger USD']
  const choices = [base + distance, base, base - distance].map(rates.at)
  return (
    <div className="guide-scenarios">
      <div className="lab-pair">
        <h2 className="lab-heading" tabIndex={-1}>Try a dollar move</h2>
        <span className="lab-note">Hedge after costs · {days} days</span>
      </div>
      <SlidingGroup
        indicatorClassName="guide-options-indicator"
        className={'guide-options' + (large ? ' guide-wide' : '')}
        role="group"
        aria-label="Compare currency moves"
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
  const { min, max, step } = rates
  if (belowMinimum) {
    return <Movement label={label} value={value} min={min} max={max} step={step} display={display}
      low={low} high={high} change={change} />
  }
  return (
    <div className="guide-moves">
      <div className="lab-pair">
        <h3 className="lab-heading">Explore other rates</h3>
        <span className="guide-hint">
          <svg width="16" height="14" viewBox="0 0 18 14" aria-hidden="true"><path d="M1 7h16M5 3 1 7l4 4M13 3l4 4-4 4" /></svg>
          Tap or drag
        </span>
      </div>
      <div className="guide-move">
        <div className="lab-pair">{label}<strong>{display}</strong></div>
        <div className="lab-pair guide-net-value"><span>Hedge after costs</span><Net close={rates.at(value).close} /></div>
        <RateChart rates={rates} value={value} label={label} low={low} high={high} change={change} />
      </div>
    </div>
  )
}

export function Replay({ total, rising, complete, helped, risk, hedge, close, days }: Trade & {
  total: number; rising: number; complete: number; helped: number; risk: string; days: number
}) {
  // A replay can last longer than 30 calendar days over holidays. Reprice
  // its original position for exactly that time at unchanged opening rates.
  const neutral = hedge.belowMinimum || health(hedge, hedge.start, days, false).reason
    ? null : closeHedge(hedge, hedge.start, days, false)
  return (
    <div className="guide-replay">
      <h3 className="lab-heading">How often did this happen?</h3>
      <p>{risk} in <strong>{rising} of {total}</strong> {total === 1 ? 'period' : 'periods'} we checked over the past year.</p>
      {complete > 0 && <p>During those increases, the hedge gained after costs in <strong>{helped} of {complete}</strong> completed {complete === 1 ? 'simulation' : 'simulations'}.</p>}
      {rising > complete && <p>In {rising - complete} {rising - complete === 1 ? 'case' : 'cases'}, the hedge couldn’t open or needed more margin.</p>}
      <p className="lab-note">Each period starts on a different day and ends at the first available rate at least 30 days later. The periods overlap.</p>
      {!hedge.belowMinimum && <dl className="guide-flat">
        <div className="lab-pair"><dt>Hedge after costs</dt><dd><Net close={close} historical /></dd></div>
        <div className="lab-pair"><dt>If rates had stayed flat</dt><dd><Net close={neutral} /></dd></div>
      </dl>}
    </div>
  )
}

export function BeforeAfter({ label, before, after }: { label: string; before: string; after: string }) {
  return (
    <div className="guide-before">
      <p className="lab-note">{label}</p>
      <p>{before} <span aria-hidden="true">→</span><span className="sr-only"> to </span> <strong>{after}</strong></p>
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
  const contextId = useId()
  const offset = close && !hedge.belowMinimum && exposure > 0n ? Math.min(1, Math.max(0, inUnits(close.net, exposure))) : null
  const withHedge = hedge.belowMinimum ? 'Below minimum' : close ? hedged : 'Unknown'
  const longest = Math.max(plain.length, withHedge.length)
  const size = longest > 14 ? 'stacked' : longest > 10 ? 'compact' : 'regular'
  const result = hedge.belowMinimum ? '' : close ? color(close.net) : 'text-brand-yellow'
  return (
    <>
      <div className="guide-context" id={contextId}>
        {end && <p className="guide-dates">{prettyDate(hedge.start.date)} – {prettyDate(end)}</p>}
        <p>{children}</p>
      </div>
      <div className="guide-comparison">
        <h2 className="lab-heading" tabIndex={-1} aria-describedby={contextId}>{title}</h2>
        <dl data-size={size}>
          <div className="lab-pair"><dt>Without a hedge</dt><dd>{plain}</dd></div>
          <div className={'lab-pair ' + result}><dt>With a hedge</dt><dd>{withHedge}</dd></div>
        </dl>
        {offset !== null && <div className="guide-coverage">
          <div className="guide-meter" aria-hidden="true">
            <div style={{ width: String(100 * offset) + '%' }} />
          </div>
          <span>{fundedPercent(offset)} {coverageLabel}</span>
        </div>}
      </div>
    </>
  )
}

export function Explanation({ hedge, close, stress, note, children }: Trade & {
  stress: boolean
  note: ReactNode
  children: ReactNode
}) {
  const long = hedge.side === 'longUSD'
  return (
    <div className="guide-detail">
      {note && <p className="guide-note">{note}</p>}
      <details className="guide-why">
        <summary className="lab-summary">{long ? 'How a long USD hedge works' : 'How a short USD hedge works'}</summary>
        <div>
          <p>{children}</p>
          {!hedge.belowMinimum && <>
            <p>You put down {usd(hedge.deposit)} as a deposit and pay a {usd(hedge.reward)} opening charge.
              At {hedge.input.leverage}× leverage, the deposit backs a {usd(hedge.notional)} position.
              Fees and losses can reduce your deposit.</p>
            {close && <dl className="guide-flat">
              <div className="lab-pair"><dt>Before costs</dt><dd>{usd(close.gross, true)}</dd></div>
              <div className="lab-pair"><dt>Fees and carrying costs</dt><dd>{usd(-close.cost)}</dd></div>
              <div className="lab-pair font-semibold"><dt>After costs</dt><dd className={color(close.net)}>{usd(close.net, true)}</dd></div>
            </dl>}
            {stress && <p className="lab-note">This example checks margin only at the final rate. You may need more margin before then.</p>}
          </>}
        </div>
      </details>
    </div>
  )
}
