import { useState } from 'react'
import { Panel } from '../components/ui'
import { Warnings } from './Breakdown'
import { AmountField, CostAssumptions, Leverage } from './Fields'
import { Methodology, PrivateNote, RateSource, SimulationResults, SimulationTabs } from './LabShell'
import type { useRevenueSimulation } from './useRevenueSimulation'
import { BasketComparison, RevenueHistory, RevenueStressTest } from './RevenueScenarios'
import { CustomerPrices, PricingDecision, RevenueCosts, SizeComparison } from './RevenueResults'
import { number, usd } from './format'
import type { RevenueResult } from './revenue'
import { revenueFields, type BusinessPlan, type RevenueSetup } from './revenueForm'

interface FormProps {
  setup: RevenueSetup
  result?: RevenueResult
  change: (patch: Partial<RevenueSetup>) => void
}

function BusinessForm({ setup, result, change }: FormProps) {
  const [editing, setEditing] = useState(false)
  const { price, customers, unitCost } = revenueFields(setup)
  const { leverage, sizePercent } = setup
  const valid = !!customers && !!price && unitCost !== null
  const expanded = editing || !valid
  const fields = [
    ['customers', 'Customers up for renewal', customers],
    ['price', 'USD price per renewal', price],
    ['unitCost', 'Variable cost per renewal', unitCost],
  ] as const
  const hedge = result?.hedge
  return (
    <Panel className={'lab-form' + (expanded ? ' lab-form-open' : '')}>
      <button type="button" className="lab-edit lab-inset" aria-expanded={expanded} disabled={!valid}
        onClick={() => { setEditing(!editing); }}>
        <span className="flex items-center justify-between font-semibold">Your renewals
          <span className="text-sm text-brand-peach">{expanded ? 'Done' : 'Edit'}</span>
        </span>
        {!expanded && <span className="text-sm text-content-secondary">
          {number(Number(customers))} × {usd(price)} · {usd(unitCost)} cost each · {leverage}×
        </span>}
      </button>
      <div className="lab-pad lab-fields space-y-4">
        <h2 className="hidden text-lg font-semibold sm:block">Your renewals</h2>
        {fields.map(([key, label, amount]) => (
          <div key={key}>
            <div className="lab-label">{label}</div>
            <div className="lab-field">
              {key !== 'customers' && <span className="pl-3 font-mono text-brand-peach">$</span>}
              <AmountField value={setup[key]} label={label} whole={key === 'customers'} invalid={amount === null}
                update={value => { change({ [key]: value }); }} />
            </div>
          </div>
        ))}
        {!valid && <p role="alert" className="text-sm text-brand-yellow">
          {!customers ? 'Enter a whole number of customers from 1 to 999,999,999.'
            : !price ? 'Enter a positive price with up to 12 whole digits and two decimals.'
            : 'Enter a cost from $0 to the list price, with up to two decimals.'}
        </p>}
        {valid && <dl className="text-sm"><div className="lab-pair">
          <dt>Planned billings</dt><dd>{usd(customers * price)}</dd>
        </div></dl>}
      </div>
      <div className="lab-pad lab-coverage border-t border-brand-border/20">
        <div className="flex items-center justify-between gap-2">
          <label htmlFor="revenue-size" className="font-semibold">Long USD size</label>
          <span className="text-xs text-content-secondary">
            <span className="font-mono text-xl font-medium text-brand-peach">{sizePercent}%</span> of billings
          </span>
        </div>
        <input id="revenue-size" type="range" className="lab-slider" min="0" max="200" step="1"
          value={sizePercent} aria-valuetext={String(sizePercent) + '% of planned billings'}
          onChange={e => { change({ sizePercent: e.target.valueAsNumber }); }} />
        <p className="lab-coverage-info lab-note">A position matching planned billings can still leave a funding gap.</p>
        <Leverage setup={setup} change={change} disabled={sizePercent === 0} />
        <dl className="mt-4 space-y-2 bg-app-bg/50 p-3 text-sm">
          <div className="lab-pair"><dt>Long USD</dt><dd>{hedge ? usd(hedge.notional) : '—'}</dd></div>
          <div className="lab-pair"><dt>Cash to open</dt><dd>{hedge ? usd(hedge.deposit + hedge.reward) : '—'}</dd></div>
        </dl>
      </div>
      <CostAssumptions setup={setup} change={change} />
      {expanded && valid && <button type="button" className="lab-done w-full border-t border-brand-border/20 py-3 text-sm font-semibold text-brand-peach"
        onClick={() => { setEditing(false); }}>Show results</button>}
    </Panel>
  )
}

interface Props {
  snapshot: boolean
  onChange: (plan: BusinessPlan) => void
  simulation: NonNullable<ReturnType<typeof useRevenueSimulation>>
}

export function RevenueLab({ snapshot, onChange, simulation }: Props) {
  const { plan, latest, input, report, renewal, result } = simulation
  const { setup, mode, stress, days } = plan

  function change(patch: Partial<RevenueSetup>) {
    onChange({ ...plan, setup: { ...setup, ...patch } })
  }

  return (
    <>
      <div className="lab-grid">
        <aside className="min-w-0">
          <BusinessForm setup={setup} change={change} result={result} />
          <PrivateNote />
        </aside>
        <div className="min-w-0">
          <Panel className="lab-results">
            <div className="lab-toolbar lab-inset">
              <SimulationTabs mode={mode} change={next => { onChange({ ...plan, mode: next }); }} />
              <label className="flex items-center justify-between gap-2 text-sm text-content-secondary">
                Renewal in
                <select className="lab-select" aria-label="Renewal in" value={days}
                  onChange={e => { onChange({ ...plan, days: Number(e.target.value), selection: 'largest' }); }}>
                  {[7, 30, 60, 90, 180].map(d => <option key={d} value={d}>{d} days</option>)}
                </select>
              </label>
            </div>
            <SimulationResults mode={mode}>
              {mode === 'stress' && <RevenueStressTest latest={latest} stress={stress} valid={!!renewal}
                change={patch => { onChange({ ...plan, stress: { ...stress, ...patch } }); }} />}
              {report && result && <RevenueHistory report={report} result={result}
                select={date => { onChange({ ...plan, selection: date }); }} />}
              {!input && <p className="lab-pad lab-note">Check your renewal details to see the comparison.</p>}
              {report && !result && <p className="lab-pad lab-note">No complete renewal windows for this horizon.</p>}
              {result && <>
                <Warnings hedge={result.hedge} risk={result.risk} history={!!report} />
                <CustomerPrices result={result} />
              </>}
            </SimulationResults>
          </Panel>
          <RateSource date={latest.date} snapshot={snapshot} />
        </div>
      </div>
      {result && <div className="lab-details">
        <div className="min-w-0 space-y-5">
          <PricingDecision result={result} setLoss={lostPercent => { change({ lostPercent }); }} />
          <SizeComparison result={result} select={sizePercent => { change({ sizePercent }); }} />
        </div>
        <div className="min-w-0 space-y-5">
          {mode === 'stress' && <BasketComparison latest={latest} stress={stress} result={result}
            change={patch => { onChange({ ...plan, stress: { ...stress, ...patch } }); }} />}
          <RevenueCosts result={result} />
        </div>
      </div>}
      <Methodology revenue />
    </>
  )
}
