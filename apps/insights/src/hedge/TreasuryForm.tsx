import { useMessages } from '../i18n/sandbox'
import { useState } from 'react'
import { Panel } from '../components/ui'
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
  const i18n = useMessages()
  const code = relevantCurrencies(hedge)[0]
  if (!isIndexCurrency(code)) {
    return <p className="lab-note mt-2">{i18n.t('sandbox.isOutsidePlxyIfOnlyRises', { code, code2: code })}</p>
  }
  const { offset, spending } = sensitivity(hedge, code)
  return (
    <p className="lab-note mt-2">
      {i18n.rich('sandbox.ifOnlyRises1TheHedge', {
        code,
        strong: <strong className="text-content-primary">{i18n.percent(100 * offset / spending)}</strong>,
      })}
    </p>
  )
}

function ExpenseSelector({ value, taken, onChange }: { value: Currency; taken: Currency[]; onChange: (value: Currency) => void }) {
  const i18n = useMessages()
  const options = (codes: readonly Currency[]) => codes.map(code => (
    <option value={code} key={code} disabled={value !== code && taken.includes(code)}>
      {code} · {i18n.currencyName(code)}
    </option>
  ))
  return (
    <div className="lab-currency">
      <span aria-hidden="true">{value} <span className="text-brand-peach">⌄</span></span>
      <select aria-label={i18n.t('sandbox.expenseCurrency', { value })} value={value}
        onChange={e => { onChange(e.target.value as Currency); }}>
        {options(['USD'])}
        <optgroup label={i18n.t('sandbox.plxyBasket')}>{options(indexCurrencies)}</optgroup>
        <optgroup label={i18n.t('sandbox.outsidePlxy')}>{options(currencies.slice(indexCurrencies.length + 1))}</optgroup>
      </select>
    </div>
  )
}

export function TreasuryForm({ setup, onChange, hedge }: Props) {
  const i18n = useMessages()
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
      <button
        type="button"
        className="lab-edit lab-inset"
        aria-expanded={expanded || !hedge}
        disabled={!hedge}
        onClick={() => {
          setExpanded(!expanded)
        }}
      >
        <span className="flex items-center justify-between font-semibold">
          {i18n.t('sandbox.yourTreasury')}
          <span className="text-sm text-brand-peach">{expanded ? i18n.t('sandbox.done') : i18n.t('sandbox.edit')}</span>
        </span>
        {!expanded && hedge && (
          <span className="text-xs text-content-secondary">
            {i18n.usd(hedge.input.treasury, false, 0)} ·{' '}
            {expenses.length === 1
              ? i18n.t('sandbox.monthlyCurrencyMo', {
                  monthly: i18n.formatInput(expenses[0].monthly),
                  currency: expenses[0].currency,
                })
              : i18n.t('sandbox.currencies', { count: i18n.number(expenses.length) })}{' '}
            · {i18n.number(leverage)}×
          </span>
        )}
      </button>
      <div className="lab-pad lab-fields space-y-4">
        <h2 className="hidden text-xl font-semibold sm:block">{i18n.t('sandbox.yourTreasury')}</h2>
        <div>
          <div className="lab-label">{i18n.t('sandbox.usdHoldings')}</div>
          <div className="lab-field">
            <span className="pl-3 font-mono text-brand-peach">$</span>
            <AmountField
              value={treasury}
              label={i18n.t('sandbox.usdHoldings')}
              update={value => {
                change({ treasury: value })
              }}
            />
          </div>
        </div>
        <div>
          <div className="lab-label">{i18n.t('sandbox.monthlyExpenses')}</div>
          <div className="space-y-2">
            {expenses.map(({ currency, monthly }, index) => {
              const edit = (patch: Partial<Setup['expenses'][number]>) => {
                change({ expenses: expenses.map((item, i) => (i === index ? { ...item, ...patch } : item)) })
              }
              return (
                <div key={currency}>
                  <div className="flex items-center gap-1">
                    <div className="lab-field grow">
                      <ExpenseSelector
                        value={currency}
                        taken={taken}
                        onChange={code => {
                          edit({ currency: code })
                        }}
                      />
                      <AmountField
                        value={monthly}
                        label={i18n.t('sandbox.currencyMonthlyExpenses', { currency })}
                        update={value => {
                          edit({ monthly: value })
                        }}
                      />
                    </div>
                    {expenses.length > 1 && (
                      <button
                        type="button"
                        className="size-touch shrink-0 lg:size-control text-xl text-content-secondary hover:text-brand-orange"
                        aria-label={i18n.t('sandbox.remove', { currency })}
                        onClick={() => {
                          change({ expenses: expenses.filter(e => e.currency !== currency) })
                        }}
                      >
                        ×
                      </button>
                    )}
                  </div>
                  {hedge && expenses.length > 1 && (
                    <p className="mt-1 text-xs text-content-tertiary">
                      {i18n.t('sandbox.ofStartingSpend', {
                        number: i18n.number(100 * expenseShare(hedge, currency), 1),
                      })}
                    </p>
                  )}
                </div>
              )
            })}
          </div>
          {available && (
            <button
              type="button"
              className="mt-1 py-1.5 text-sm font-semibold text-brand-peach hover:underline"
              onClick={() => {
                change({ expenses: [...expenses, { currency: available, monthly: '' }] })
              }}
            >
              {i18n.t('sandbox.addCurrency')}
            </button>
          )}
          {hedge && expenses.length > 1 && (
            <p className="text-xs text-content-secondary">
              {i18n.t('sandbox.perMonthAtEntry', { usd: i18n.usd(hedge.monthly) })}
            </p>
          )}
        </div>
      </div>
      <div className="lab-pad lab-coverage border-t border-brand-border/20">
        <div className="flex items-center justify-between gap-2">
          <label htmlFor="hedge-coverage" className="font-semibold">
            {i18n.t('sandbox.hedgeCoverage')}
          </label>
          <span className="font-mono text-xl font-medium text-brand-peach">{i18n.percent(onlyUsd ? 0 : coverage, 0)}</span>
        </div>
        <input
          id="hedge-coverage"
          type="range"
          className="lab-slider"
          min="0"
          max="100"
          step="1"
          disabled={onlyUsd}
          value={onlyUsd ? 0 : coverage}
          aria-valuetext={i18n.percent(onlyUsd ? 0 : coverage, 0)}
          onChange={e => {
            change({ coverage: e.target.valueAsNumber })
          }}
        />
        <p className="lab-coverage-info text-xs leading-relaxed text-content-secondary">
          {onlyUsd ? i18n.t('sandbox.usdExpensesHaveNoFxExposure') : i18n.t('sandbox.appliesToTheNonUsdShare')}
        </p>
        {hedge && hedge.lots > 0n && <CoverageNote hedge={hedge} />}
        <Leverage setup={setup} change={change} disabled={onlyUsd || coverage === 0} />
        <dl className="mt-4 space-y-2.5 bg-app-bg/50 p-3 text-sm">
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.shortUsd')}</dt>
            <dd>{hedge ? i18n.usd(hedge.notional) : '—'}</dd>
          </div>
          <div className="lab-pair">
            <dt>{i18n.t('sandbox.marginDeposit')}</dt>
            <dd>{hedge ? i18n.usd(hedge.deposit, false, 0) : '—'}</dd>
          </div>
        </dl>
      </div>
      <CostAssumptions setup={setup} change={change} />
      {expanded && hedge && (
        <button
          type="button"
          className="lab-done w-full border-t border-brand-border/20 py-3 text-sm font-semibold text-brand-peach"
          onClick={() => {
            setExpanded(false)
          }}
        >
          {i18n.t('sandbox.showResults')}
        </button>
      )}
    </Panel>
  )
}
