import type { ReactNode } from 'react'
import { SlidingGroup } from '../components/SlidingGroup'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useUtcNow } from '../hooks/useUtcNow'
import { prettyDate } from './format'
import { dayMs, ecbPage } from './reference'
import { version } from './position'
import type { Example, Goal, Persistence } from './preferences'

export interface GuideAction {
  label: string
  run: () => void
  scope: Persistence
}

const modes = ['history', 'stress'] as const

export function SimulationTabs({ mode, change }: { mode: Example; change: (next: Example) => void }) {
  return (
    <SlidingGroup className="lab-tabs" indicatorClassName="border-b-2 border-brand-peach"
      role="group" aria-label="Simulation mode">
      {modes.map(option => (
        <button type="button" key={option} aria-pressed={mode === option} onClick={() => { change(option); }}>
          {option === 'history' ? 'History' : 'Stress test'}
        </button>
      ))}
    </SlidingGroup>
  )
}

export function SimulationResults({ mode, children }: { mode: Example; children: ReactNode }) {
  const panel = usePanelSlide(modes.indexOf(mode), { resize: true })
  return <div ref={panel}>{children}</div>
}

export function AnalysisDetails({ title, hint, className = '', children }: {
  title: string
  hint: string
  className?: string
  children: ReactNode
}) {
  return (
    <details className={'lab-analysis min-w-0 border border-brand-border/30 bg-surface-panel ' + className}>
      <summary className="lab-summary">
        <span>{title}<small>{hint}</small></span>
      </summary>
      <div className="lab-inset">{children}</div>
    </details>
  )
}

interface HeaderProps {
  latest: string
  goal: Goal
  changeGoal: (goal: Goal) => void
  reset: () => void
  guide?: GuideAction
  onExport?: () => void
}

export function RateWarning({ latest }: { latest: string }) {
  const stale = useUtcNow(3_600_000) - Date.parse(latest) > 5 * dayMs
  return stale ? <p className="lab-stale" role="status">Rates are over five days old. The last available observation is {prettyDate(latest)}.</p> : null
}

export function SandboxTitle({ goal, children, advanced = false, description }: {
  goal?: Goal
  description?: string
  children: ReactNode
  advanced?: boolean
}) {
  const subtitle = goal === 'expenses'
    ? 'Compare what your dollars can buy with and without a currency hedge.'
    : goal === 'revenue'
      ? 'Compare your overseas revenue with and without a currency hedge.'
      : 'See how exchange rates affect your costs or revenue, with and without a hedge.'

  return (
    <div className="lab-title">
      <div className="lab-title-row">
        <h1 tabIndex={advanced ? -1 : undefined} className="text-3xl font-semibold tracking-tight sm:text-4xl">FX Sandbox</h1>
        {children}
      </div>
      <p className="mt-1 text-balance text-sm text-content-secondary sm:text-base">{description ?? subtitle}</p>
    </div>
  )
}

export function LabHeader({ latest, goal, changeGoal, reset, onExport, guide }: HeaderProps) {
  return (
    <>
      <SandboxTitle goal={goal} advanced>
        <div className={'flex items-center gap-2' + (guide ? ' lab-guided-actions' : '')}>
          {guide && <button type="button" className="lab-button" onClick={guide.run}><span className="insights-label">{guide.label}</span></button>}
          <button type="button" className="lab-button" onClick={reset} aria-label="Reset">
            <svg width="15" height="15" viewBox="0 0 16 16" aria-hidden="true"><path d="M2 7a6 6 0 1 1 1 4M2 2v5h5" /></svg>
            <span className="insights-label lab-reset-text">Reset</span>
          </button>
          <button type="button" disabled={!onExport} className="lab-button lab-export" aria-label="Export CSV" title="Export CSV"
            onClick={onExport}>
            <svg width="15" height="15" viewBox="0 0 16 16" aria-hidden="true"><path d="M8 1v9M4 6l4 4 4-4M2 11v3h12v-3" /></svg>
            <span className="lab-export-text insights-label">Export CSV</span>
          </button>
        </div>
      </SandboxTitle>
      {guide && guide.scope !== 'browser' && <p className="lab-note mb-3">
        {guide.scope === 'tab' ? 'Your mode is remembered in this tab only.' : 'Browser storage is blocked. Your mode will reset on reload.'}
      </p>}
      <SlidingGroup
        indicatorClassName="lab-goal-indicator"
        className="lab-goals"
        role="group"
        aria-label="Hedging goal"
      >
        <button type="button" aria-pressed={goal === 'expenses'} onClick={() => { changeGoal('expenses'); }}>
          Protect spending <span>Short USD</span>
        </button>
        <button type="button" aria-pressed={goal === 'revenue'} onClick={() => { changeGoal('revenue'); }}>
          Protect revenue <span>Long USD</span>
        </button>
      </SlidingGroup>
      <RateWarning latest={latest} />
    </>
  )
}

export function PrivateNote() {
  return (
    <p className="lab-private">
      <svg width="13" height="14" viewBox="0 0 14 16" aria-hidden="true"><rect x="2" y="6" width="10" height="8" rx="1" /><path d="M4 6V4a3 3 0 0 1 6 0v2M7 9v2" /></svg>
      Financial inputs stay in this tab
    </p>
  )
}

export function RateSource({ date, snapshot }: { date: string; snapshot: boolean }) {
  return (
    <div className="lab-source">
      <a href={ecbPage} target="_blank" rel="noreferrer">ECB daily rates ↗</a>
      <span>·</span><span>{snapshot ? 'Snapshot' : 'Updated'} {prettyDate(date)}</span>
      <span>·</span><span>Modeled PLXY prices</span>
    </div>
  )
}

export function Methodology({ revenue = false }: { revenue?: boolean }) {
  return (
    <details className="lab-method group">
      <summary className="lab-summary">How FX Sandbox calculates these estimates</summary>
      <div className="lab-inset grid gap-5 pb-5 text-sm leading-relaxed text-content-secondary sm:grid-cols-2">
        <div>
          <h3>Daily prices</h3>
          <p>We convert <a className="underline" target="_blank" rel="noreferrer" href={ecbPage}>European Central Bank reference rates</a> from the same day to USD per currency unit and apply the Core {version} PLXY basket formula. These modeled marks can differ from Pyth prices and actual fills, including for dates before launch.</p>
        </div>
        {revenue ? (
          <div>
            <h3>One set of renewals</h3>
            <p>Invoices are in USD. The opening euro price is the list price divided by USD per euro. To hold that price, we convert it at renewal and round the dollar invoice down to cents, never above list. The gains-only price spreads positive net P&amp;L in whole cents across all renewals, up to the discount needed. The business keeps any fractional cents left over.</p>
          </div>
        ) : <div>
          <h3>Runway and buying power</h3>
          <p>Runway divides the treasury by the current USD cost of one month of bills. One month is 365/12 days. This measures buying power with no withdrawals, yield or income. A single currency shows its native value. For a mix, buying power is runway times the starting USD cost of a month.</p>
        </div>}
        {revenue ? (
          <div>
            <h3>One fixed long USD position</h3>
            <p>Target notional is planned USD billings times the size percentage. We divide by the opening raw basket and round down to whole 100 PLXY lots. LONG USD gains when the raw basket falls. All six currencies affect P&amp;L. The euro price cap applies only to customer invoices.</p>
          </div>
        ) : <div>
          <h3>One fixed short USD position</h3>
          <p>The target is holdings × non-USD expense share × coverage. We divide by the raw basket and round down to whole 100 PLXY lots. PLXY displays 2 minus the raw basket, so a rise in the raw basket benefits the short. The position never rebalances. Setting coverage to 100% still leaves risk when bills and PLXY move differently.</p>
        </div>}
        <div>
          <h3>Costs and timing</h3>
          <p>Each observation values a full exit, with one entry and one close. Charges use each leg’s executed notional. Carry runs for calendar days on size × {revenue ? 'entry raw price' : '(2 − entry raw price)'}. The model uses USDG at $1 and assumes ample liquidity. Pool limits, depegs, claim delays, gas and historical changes in parameters are excluded.</p>
        </div>
        <div>
          <h3>Margin checks</h3>
          <p>Only deposited margin after opening charges backs price losses and carry. The opening reward requires separate cash. We check 0.10% maintenance at daily marks and 2% at the last known price on each day without a quote. These checks approximate closures and can miss intraday liquidation. Stress tests check the selected endpoint only.</p>
        </div>
        {revenue && (
          <div>
            <h3>Sales and contribution</h3>
            <p>At list price, the assumed loss rate applies only when euro prices rise, rounded to the nearest whole customer. Both cap scenarios assume all renew. Contribution is sales less variable costs, plus any net hedge result. Its margin divides by actual sales. Break-even divides the remaining cost by list contribution per renewal and rounds up. Taxes and fixed costs are excluded.</p>
          </div>
        )}
        {revenue ? (
          <div>
            <h3>Historical renewals</h3>
            <p>Each window starts on a separate ECB observation in the past year and closes on the first observation at or after the horizon. Results overlap. Counts describe the sample only. The largest rise is measured in the customer’s euro price. The largest gap uses the net cost after a completed hedge when the euro weakened.</p>
          </div>
        ) : <div>
          <h3>Variance reduction</h3>
          <p>One minus the variance of hedged buying power returns divided by that of unhedged returns, between successive observations. A negative result means the hedge increased variability. This differs from total P&amp;L. The statistic needs a complete path and variation in the unhedged series.</p>
        </div>}
      </div>
    </details>
  )
}
