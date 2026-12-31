import { useMessages } from '../i18n/sandbox'
import { SlidingGroup } from '../components/SlidingGroup'
import { PercentField } from './Fields'
import { fxScale, inUnits, isIndexCurrency, type Market, type Shocks } from './basket'
import { Comparison } from './Comparison'
import { type Metric } from './format'
import { offsettingMoves, parallelMove, relevantCurrencies, type Scenario } from './scenarios'
import type { StressResult } from './simulation'
import type { Currency } from './reference'

interface Props {
  result: StressResult
  scenario: Scenario
  onChange: (scenario: Scenario) => void
  metric: Metric
}

export function StressPanel({ result, scenario, onChange, metric }: Props) {
  const i18n = useMessages()
  const { hedge, outcome } = result
  const { days, frozen, shocks } = scenario
  const codes = relevantCurrencies(hedge)
  const focus = codes[0]
  const move = (next: Shocks) => {
    onChange({ ...scenario, shocks: next })
  }
  const presets: [string, string, Shocks][] = [
    ['weak', i18n.t('sandbox.usdWeakens'), parallelMove(500)],
    ['flat', i18n.t('sandbox.preset.flat'), {}],
    ['strong', i18n.t('sandbox.usdStrengthens'), parallelMove(-500)],
    ['focus', i18n.t('sandbox.only', { focus }), { [focus]: 500 }],
  ]
  if (isIndexCurrency(focus)) presets.push(['offset', i18n.t('sandbox.preset.offsetting'), offsettingMoves(hedge.start, focus)])
  const selected = presets.find(([, , preset]) => codes.every(code => (shocks[code] ?? 0) === (preset[code] ?? 0)))?.[0]
  const moving = codes.filter(code => shocks[code])
  const description =
    moving.length === 0
      ? i18n.t('sandbox.basket.flat')
      : moving.length === 1
        ? moving[0] + ' ' + i18n.percent((shocks[moving[0]] ?? 0) / 100, 2, true)
        : codes.every(code => shocks[code] === shocks[focus])
          ? i18n.t('sandbox.signedEach', { signed: i18n.percent((shocks[focus] ?? 0) / 100, 2, true) })
          : i18n.t('sandbox.currencies', { count: i18n.number(moving.length) })

  return (
    <div className="lab-inset">
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="lab-presets"
        aria-label={i18n.t('sandbox.fxPresets')}
        role="group"
      >
        {presets.map(([id, label, preset]) => (
          <button
            type="button"
            className="lab-chip"
            key={id}
            onClick={() => {
              move(preset)
            }}
            aria-pressed={selected === id}
          >
            {label}
          </button>
        ))}
      </SlidingGroup>
      <Comparison hedge={hedge} point={outcome} metric={metric} />
      <p className="lab-note mt-2">
        {i18n.rich('sandbox.newHedgeAtRatesOneMove', {
          value: !selected && <strong className="text-content-primary">{i18n.t('sandbox.customMove', { description })}</strong>,
          prettyDate: i18n.prettyDate(hedge.start.date),
          days,
        })}
      </p>
      <div className="mt-4 flex flex-wrap items-center justify-between gap-2">
        <label className="flex w-full items-center justify-between gap-2 text-sm text-content-secondary xs:w-auto">
          {i18n.t('sandbox.horizon')}
          <select
            className="lab-select"
            value={days}
            onChange={e => {
              onChange({ ...scenario, days: Number(e.target.value) })
            }}
          >
            {[0, 7, 30, 90, 180, 365].map(d => (
              <option key={d} value={d}>
                {d === 0 ? i18n.t('sandbox.immediate') : i18n.t('sandbox.stringDays', { string: i18n.number(d) })}
              </option>
            ))}
          </select>
        </label>
        <label className="flex w-full items-center justify-between gap-2 text-sm text-content-secondary xs:w-auto">
          {i18n.t('sandbox.exit')}
          <select
            className="lab-select"
            value={frozen ? 'frozen' : 'live'}
            onChange={e => {
              onChange({ ...scenario, frozen: e.target.value === 'frozen' })
            }}
          >
            <option value="live">{i18n.t('sandbox.normalMarket')}</option>
            <option value="frozen">{i18n.t('sandbox.frozenMarket')}</option>
          </select>
        </label>
      </div>
      {frozen && <p className="lab-note mt-2">{i18n.t('sandbox.frozenExitAssumes2MaintenanceAnd')}</p>}
      <details className="lab-adjust">
        <summary className="lab-summary">
          {i18n.rich('sandbox.adjustCurrencyMoves', { value: <span>{description}</span> })}
        </summary>
        <div className="pb-4">
          <p className="lab-note mb-1">{i18n.t('sandbox.changeInUsdPerCurrencyUnit')}</p>
          <ShockControls codes={codes} start={hedge.start} end={outcome.market} shocks={shocks} move={move} />
        </div>
      </details>
    </div>
  )
}

export function ShockControls({ codes, start, end, shocks, move }: {
  codes: Currency[]
  start: Market
  end: Market
  shocks: Shocks
  move: (shocks: Shocks) => void
}) {
  const i18n = useMessages()
  return (
    <>
      {codes.map(code => {
        const value = shocks[code] ?? 0
        const change = (bps: number) => { move({ ...shocks, [code]: bps }); }
        return (
          <div className="lab-shock-row" key={code}>
            <label htmlFor={'move-' + code} className="font-mono text-sm font-semibold" title={i18n.currencyName(code)}>{code}</label>
            <span className="hidden text-right font-mono text-xs text-content-secondary sm:block">
              {i18n.rate(inUnits(start.rates[code], fxScale))} → {i18n.rate(inUnits(end.rates[code], fxScale))}
            </span>
            <input id={'move-' + code} className="lab-slider" type="range" min={-3000} max={3000} step={1} value={value}
              aria-label={i18n.t('sandbox.shock', { code })} aria-valuetext={i18n.percent(value / 100, 2)}
              onChange={e => { change(e.target.valueAsNumber); }} />
            <PercentField id={code} label={i18n.t('sandbox.changeInPercent', { code })} min={-30} max={30}
              value={value / 100} change={percent => { change(Math.round(percent * 100)); }} />
          </div>
        )
      })}
    </>
  )
}
