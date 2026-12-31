import { useMessages } from '../i18n/sandbox'
import { useState } from 'react'
import { Panel } from '../components/ui'
import { Warnings } from './Breakdown'
import { AmountField, CostAssumptions, Leverage } from './Fields'
import { Methodology, PrivateNote, RateSource, SimulationResults, SimulationTabs } from './LabShell'
import type { useRevenueSimulation } from './useRevenueSimulation'
import { BasketComparison, RevenueHistory, RevenueStressTest } from './RevenueScenarios'
import { CustomerPrices, PricingDecision, RevenueCosts, SizeComparison } from './RevenueResults'
import type { RevenueResult } from './revenue'
import { revenueFields, type BusinessPlan, type RevenueSetup } from './revenueForm'

interface FormProps {
  setup: RevenueSetup
  result?: RevenueResult
  change: (patch: Partial<RevenueSetup>) => void
}

function BusinessForm({ setup, result, change }: FormProps) {
  const i18n = useMessages()
  const [editing, setEditing] = useState(false)
  const { price, customers, unitCost } = revenueFields(setup)
  const { leverage, sizePercent } = setup
  const valid = !!customers && !!price && unitCost !== null
  const expanded = editing || !valid
  const fields = [
    ['customers', i18n.t('sandbox.customersUpForRenewal'), customers],
    ['price', i18n.t('sandbox.usdPricePerRenewal'), price],
    ['unitCost', i18n.t('sandbox.variableCostPerRenewal'), unitCost],
  ] as const
  const hedge = result?.hedge
  return (
    <Panel className={'lab-form' + (expanded ? ' lab-form-open' : '')}>
      <button
        type="button"
        className="lab-edit lab-inset"
        aria-expanded={expanded}
        disabled={!valid}
        onClick={() => {
          setEditing(!editing)
        }}
      >
        <span className="flex items-center justify-between font-semibold">
          {i18n.t('sandbox.yourRenewals')}
          <span className="text-sm text-brand-peach">{expanded ? i18n.t('sandbox.done') : i18n.t('sandbox.edit')}</span>
        </span>
        {!expanded && (
          <span className="text-sm text-content-secondary">
            {i18n.t('sandbox.costEach', {
              customers: i18n.number(Number(customers)),
              usd: i18n.usd(price),
              usd2: i18n.usd(unitCost),
              leverage,
            })}
          </span>
        )}
      </button>
      <div className="lab-pad lab-fields space-y-4">
        <h2 className="hidden text-xl font-semibold sm:block">{i18n.t('sandbox.yourRenewals')}</h2>
        {fields.map(([key, label, amount]) => (
          <div key={key}>
            <div className="lab-label">{label}</div>
            <div className="lab-field">
              {key !== 'customers' && <span className="pl-3 font-mono text-brand-peach">$</span>}
              <AmountField
                value={setup[key]}
                label={label}
                whole={key === 'customers'}
                invalid={amount === null}
                update={value => {
                  change({ [key]: value })
                }}
              />
            </div>
          </div>
        ))}
        {!valid && (
          <p role="alert" className="text-sm text-brand-yellow">
            {!customers
              ? i18n.t('sandbox.enterAWholeNumberOfCustomers')
              : !price
                ? i18n.t('sandbox.enterAPositivePriceWithUp')
                : i18n.t('sandbox.enterACostFrom0To')}
          </p>
        )}
        {valid && (
          <dl className="text-sm">
            <div className="lab-pair">
              <dt>{i18n.t('sandbox.plannedBillings')}</dt>
              <dd>{i18n.usd(customers * price)}</dd>
            </div>
          </dl>
        )}
      </div>
      <div className="lab-pad lab-coverage border-t border-brand-border/20">
        <div className="flex items-center justify-between gap-2">
          <label htmlFor="revenue-size" className="font-semibold">
            {i18n.t('sandbox.longUsdSize')}
          </label>
          <span className="text-xs text-content-secondary">
            <span className="font-mono text-xl font-medium text-brand-peach">{i18n.percent(sizePercent, 0)}</span>
            {i18n.t('sandbox.ofBillings')}
          </span>
        </div>
        <input
          id="revenue-size"
          type="range"
          className="lab-slider"
          min="0"
          max="200"
          step="1"
          value={sizePercent}
          aria-valuetext={i18n.t('sandbox.ofPlannedBillings', { sizePercent: i18n.percent(sizePercent, 0) })}
          onChange={e => {
            change({ sizePercent: e.target.valueAsNumber })
          }}
        />
        <p className="lab-coverage-info lab-note">{i18n.t('sandbox.aPositionMatchingPlannedBillingsCan')}</p>
        <Leverage setup={setup} change={change} disabled={sizePercent === 0} />
        <dl className="mt-4 space-y-2 bg-app-bg/50 p-3 text-sm">
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.longUsd')}</dt>
            <dd>{hedge ? i18n.usd(hedge.notional) : '—'}</dd>
          </div>
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.cashToOpen')}</dt>
            <dd>{hedge ? i18n.usd(hedge.deposit + hedge.reward) : '—'}</dd>
          </div>
        </dl>
      </div>
      <CostAssumptions setup={setup} change={change} />
      {expanded && valid && (
        <button
          type="button"
          className="lab-done w-full border-t border-brand-border/20 py-3 text-sm font-semibold text-brand-peach"
          onClick={() => {
            setEditing(false)
          }}
        >
          {i18n.t('sandbox.showResults')}
        </button>
      )}
    </Panel>
  )
}

interface Props {
  snapshot: boolean
  onChange: (plan: BusinessPlan) => void
  simulation: NonNullable<ReturnType<typeof useRevenueSimulation>>
}

export function RevenueLab({ snapshot, onChange, simulation }: Props) {
  const i18n = useMessages()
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
                {i18n.t('sandbox.renewalIn')}
                <select className="lab-select" aria-label={i18n.t('sandbox.renewalIn')} value={days}
                  onChange={e => { onChange({ ...plan, days: Number(e.target.value), selection: 'largest' }); }}>
                  {[7, 30, 60, 90, 180].map(d => <option key={d} value={d}>{i18n.t('sandbox.valueDays', { value: d })}</option>)}
                </select>
              </label>
            </div>
            <SimulationResults mode={mode}>
              {mode === 'stress' && <RevenueStressTest latest={latest} stress={stress} valid={!!renewal}
                change={patch => { onChange({ ...plan, stress: { ...stress, ...patch } }); }} />}
              {report && result && <RevenueHistory report={report} result={result}
                select={date => { onChange({ ...plan, selection: date }); }} />}
              {!input && <p className="lab-pad lab-note">{i18n.t('sandbox.checkYourRenewalDetailsToSee')}</p>}
              {report && !result && <p className="lab-pad lab-note">{i18n.t('sandbox.noCompleteRenewalWindowsForThis')}</p>}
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
