import { useMemo, useState } from 'react'
import { Panel } from '../components/ui'
import { Warnings } from './Breakdown'
import { AmountField, CostAssumptions, Leverage } from './Fields'
import { LabHeader, Methodology, PrivateNote, RateSource, type GuideAction } from './LabShell'
import type { Goal } from './preferences'
import { BasketComparison, RevenueHistory, RevenueStressTest } from './RevenueScenarios'
import { CustomerPrices, PricingDecision, RevenueCosts, SizeComparison } from './RevenueResults'
import type { Market } from './basket'
import { revenueCsv, saveCsv } from './export'
import { number, usd } from './format'
import { priceRenewal, renewalHistory, type RevenueResult } from './revenue'
import { parseRevenue, revenueFields, stressRenewal, type BusinessPlan, type RevenueSetup } from './revenueForm'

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
  markets: Market[]
  snapshot: boolean
  plan: BusinessPlan
  onChange: (plan: BusinessPlan) => void
  changeGoal: (goal: Goal) => void
  guide?: GuideAction
  reset: () => void
}

export function RevenueLab({ markets, snapshot, plan, onChange, changeGoal, guide, reset }: Props) {
  const { setup, mode, stress, days, selection } = plan
  const latest = markets[markets.length - 1]
  const input = useMemo(() => parseRevenue(setup), [setup])
  const report = useMemo(() => input && mode === 'history' ? renewalHistory(input, markets, days) : null,
    [input, markets, days, mode])
  const renewal = mode === 'stress' ? stressRenewal(latest, stress, days) : null
  const result = report
    ? (selection === 'largest' ? report.largest : report.results.find(r => r.renewal.start.date === selection)) ?? report.results.at(-1)
    : input && renewal ? priceRenewal(input, renewal) : undefined

  function change(patch: Partial<RevenueSetup>) {
    onChange({ ...plan, setup: { ...setup, ...patch } })
  }

  return (
    <div className="lab revenue-lab">
      <LabHeader latest={latest.date} goal="revenue" changeGoal={changeGoal} guide={guide} reset={reset}
        onExport={result ? () => { saveCsv('plether-revenue-' + mode + '-' + latest.date, revenueCsv(report?.results ?? [result], result)); } : undefined} />
      <div className="lab-grid">
        <aside className="min-w-0">
          <BusinessForm setup={setup} change={change} result={result} />
          <PrivateNote />
        </aside>
        <div className="min-w-0">
          <Panel className="lab-results">
            <div className="lab-toolbar lab-inset">
              <div className="lab-tabs" role="group" aria-label="Simulation mode">
                <button type="button" aria-pressed={mode === 'stress'} onClick={() => { onChange({ ...plan, mode: 'stress' }); }}>Stress test</button>
                <button type="button" aria-pressed={mode === 'history'} onClick={() => { onChange({ ...plan, mode: 'history' }); }}>History</button>
              </div>
              <label className="flex items-center gap-2 text-sm text-content-secondary">
                <span className="hidden sm:inline">Renewal in</span>
                <select className="lab-select" aria-label="Renewal in" value={days}
                  onChange={e => { onChange({ ...plan, days: Number(e.target.value), selection: 'largest' }); }}>
                  {[7, 30, 60, 90, 180].map(d => <option key={d} value={d}>{d} days</option>)}
                </select>
              </label>
            </div>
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
    </div>
  )
}
