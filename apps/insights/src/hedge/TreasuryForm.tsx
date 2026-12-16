import { useState } from 'react'
import { Panel } from '../components/ui'
import { number, currencyName, formatInput, usd } from './format'
import { currencies, indexCurrencies, type Currency } from './reference'
import { isIndexCurrency } from './basket'
import { relevantCurrencies } from './scenarios'
import { type Hedge, expenseShare, sensitivity } from './simulation'
import { AmountField, CostAssumptions, Leverage } from './Fields'
import type { Setup } from './form'

interface Props {
  setup: Setup
  hedge?: Hedge
  onChange: (setup: Setup) => void
}

function CoverageNote({ hedge }: { hedge: Hedge }) {
  const code = relevantCurrencies(hedge)[0]
  if (!isIndexCurrency(code)) {
    return <p className="lab-note mt-2">{code} is outside PLXY. If only {code} rises, your bills get more expensive and the hedge earns no price gain.</p>
  }
  const { offset, spending } = sensitivity(hedge, code)
  return (
    <p className="lab-note mt-2">
      If only {code} rises 1%, the hedge offsets <strong className="text-content-primary">{number(100 * offset / spending, 1)}%</strong> of the extra USD needed to preserve runway, before costs.
    </p>
  )
}

function ExpenseSelector({ value, taken, onChange }: { value: Currency; taken: Currency[]; onChange: (value: Currency) => void }) {
  const options = (codes: readonly Currency[]) => codes.map(code => (
    <option value={code} key={code} disabled={value !== code && taken.includes(code)}>
      {code} · {currencyName(code)}
    </option>
  ))
  return (
    <div className="lab-currency">
      <span aria-hidden="true">{value} <span className="text-brand-peach">⌄</span></span>
      <select aria-label={'Expense currency · ' + value} value={value}
        onChange={e => { onChange(e.target.value as Currency); }}>
        {options(['USD'])}
        <optgroup label="PLXY basket">{options(indexCurrencies)}</optgroup>
        <optgroup label="Outside PLXY">{options(currencies.slice(indexCurrencies.length + 1))}</optgroup>
      </select>
    </div>
  )
}

export function TreasuryForm({ setup, onChange, hedge }: Props) {
  const [expanded, setExpanded] = useState(false)
  const { expenses, treasury, coverage, leverage } = setup
  const taken = expenses.map(e => e.currency)
  const available = (['USD', ...currencies] as Currency[]).find(c => !taken.includes(c))
  const onlyUsd = taken.length === 1 && taken[0] === 'USD'

  function change(patch: Partial<Setup>) {
    onChange({ ...setup, ...patch })
  }

  return (
    <Panel className={'lab-form' + (expanded || !hedge ? ' lab-form-open' : '')}>
      <button type="button" className="lab-edit lab-inset" aria-expanded={expanded || !hedge}
        disabled={!hedge} onClick={() => { setExpanded(!expanded); }}>
        <span className="flex items-center justify-between font-semibold">Your treasury
          <span className="text-sm text-brand-peach">{expanded ? 'Done' : 'Edit'}</span>
        </span>
        {!expanded && hedge && <span className="text-xs text-content-secondary">
          {usd(hedge.input.treasury, false, 0)} · {expenses.length === 1
            ? formatInput(expenses[0].monthly) + ' ' + expenses[0].currency + '/mo'
            : String(expenses.length) + ' currencies'} · {leverage}×
        </span>}
      </button>
      <div className="lab-pad lab-fields space-y-4">
        <h2 className="hidden text-lg font-semibold sm:block">Your treasury</h2>
        <div>
          <div className="lab-label">USD holdings</div>
          <div className="lab-field">
            <span className="pl-3 font-mono text-brand-peach">$</span>
            <AmountField value={treasury} label="USD holdings" update={value => { change({ treasury: value }); }} />
          </div>
        </div>
        <div>
          <div className="lab-label">Monthly expenses</div>
          <div className="space-y-2">
            {expenses.map(({ currency, monthly }, index) => {
              const edit = (patch: Partial<Setup['expenses'][number]>) => {
                change({ expenses: expenses.map((item, i) => i === index ? { ...item, ...patch } : item) })
              }
              return (
                <div key={currency}>
                  <div className="flex items-center gap-1">
                    <div className="lab-field grow">
                      <ExpenseSelector value={currency} taken={taken} onChange={code => { edit({ currency: code }); }} />
                      <AmountField value={monthly} label={currency + ' monthly expenses'} update={value => { edit({ monthly: value }); }} />
                    </div>
                    {expenses.length > 1 && (
                      <button type="button" className="h-10 w-7 shrink-0 text-xl text-content-secondary hover:text-brand-orange"
                        aria-label={'Remove ' + currency} onClick={() => { change({ expenses: expenses.filter(e => e.currency !== currency) }); }}>
                        ×
                      </button>
                    )}
                  </div>
                  {hedge && expenses.length > 1 && (
                    <p className="mt-1 text-xs text-content-tertiary">
                      {number(100 * expenseShare(hedge, currency), 1)}% of starting spend
                    </p>
                  )}
                </div>
              )
            })}
          </div>
          {available && (
            <button type="button" className="mt-1 py-1.5 text-sm font-semibold text-brand-peach hover:underline"
              onClick={() => { change({ expenses: [...expenses, { currency: available, monthly: '' }] }); }}>
              + Add currency
            </button>
          )}
          {hedge && expenses.length > 1 && (
            <p className="text-xs text-content-secondary">{usd(hedge.monthly)} per month at entry</p>
          )}
        </div>
      </div>
      <div className="lab-pad lab-coverage border-t border-brand-border/20">
        <div className="flex items-center justify-between gap-2">
          <label htmlFor="hedge-coverage" className="font-semibold">Hedge coverage</label>
          <span className="font-mono text-xl font-medium text-brand-peach">{onlyUsd ? 0 : coverage}%</span>
        </div>
        <input id="hedge-coverage" type="range" className="lab-slider" min="0" max="100" step="1"
          disabled={onlyUsd} value={onlyUsd ? 0 : coverage} aria-valuetext={String(onlyUsd ? 0 : coverage) + '%'}
          onChange={e => { change({ coverage: e.target.valueAsNumber }); }} />
        <p className="lab-coverage-info text-xs leading-relaxed text-content-secondary">
          {onlyUsd ? 'USD expenses have no FX exposure here.' :
            'Applies to the non-USD share of your treasury.'}
        </p>
        {hedge && hedge.lots > 0n && <CoverageNote hedge={hedge} />}
        <Leverage setup={setup} change={change} disabled={onlyUsd || coverage === 0} />
        <dl className="mt-4 space-y-2.5 bg-app-bg/50 p-3 text-sm">
          <div className="lab-pair"><dt>Short USD</dt><dd>{hedge ? usd(hedge.notional) : '—'}</dd></div>
          <div className="lab-pair"><dt>Margin deposit</dt><dd>{hedge ? usd(hedge.deposit, false, 0) : '—'}</dd></div>
        </dl>
      </div>
      <CostAssumptions setup={setup} change={change} />
      {expanded && hedge && <button type="button" className="lab-done w-full border-t border-brand-border/20 py-3 text-sm font-semibold text-brand-peach"
        onClick={() => { setExpanded(false); }}>Show results</button>}
    </Panel>
  )
}
