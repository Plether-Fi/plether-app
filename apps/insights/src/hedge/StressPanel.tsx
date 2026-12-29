import { SlidingGroup } from '../components/SlidingGroup'
import { PercentField } from './Fields'
import { fxScale, inUnits, isIndexCurrency, type Market, type Shocks } from './basket'
import { Comparison } from './Comparison'
import { currencyName, number, prettyDate, rate, signed, type Metric } from './format'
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
  const { hedge, outcome } = result
  const { days, frozen, shocks } = scenario
  const codes = relevantCurrencies(hedge)
  const focus = codes[0]
  const move = (next: Shocks) => { onChange({ ...scenario, shocks: next }); }
  const presets: [string, Shocks][] = [
    ['USD weakens', parallelMove(500)],
    ['Flat FX', {}],
    ['USD strengthens', parallelMove(-500)],
    [focus + ' only', { [focus]: 500 }],
  ]
  if (isIndexCurrency(focus)) presets.push(['Offsetting moves', offsettingMoves(hedge.start, focus)])
  const selected = presets.find(([, preset]) => codes.every(code => (shocks[code] ?? 0) === (preset[code] ?? 0)))?.[0]
  const moving = codes.filter(code => shocks[code])
  const description = moving.length === 0 ? 'Flat'
    : moving.length === 1 ? moving[0] + ' ' + signed((shocks[moving[0]] ?? 0) / 100, 2) + '%'
    : codes.every(code => shocks[code] === shocks[focus]) ? signed((shocks[focus] ?? 0) / 100, 2) + '% each'
    : String(moving.length) + ' currencies'

  return (
    <div className="lab-inset">
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="lab-presets"
        aria-label="FX presets"
        role="group"
      >
        {presets.map(([label, preset]) => (
          <button type="button" className="lab-chip" key={label} onClick={() => { move(preset); }}
            aria-pressed={selected === label}>
            {label}
          </button>
        ))}
      </SlidingGroup>
      <Comparison hedge={hedge} point={outcome} metric={metric} />
      <p className="lab-note mt-2">
        {!selected && <strong className="text-content-primary">Custom move · {description}. </strong>}
        New hedge at {prettyDate(hedge.start.date)} rates. One move after {days} days. Only the final price is tested.
      </p>
      <div className="mt-4 flex flex-wrap items-center justify-between gap-2">
        <label className="flex w-full items-center justify-between gap-2 text-sm text-content-secondary xs:w-auto">Horizon
          <select className="lab-select" value={days} onChange={e => { onChange({ ...scenario, days: Number(e.target.value) }); }}>
            {[0, 7, 30, 90, 180, 365].map(d => <option key={d} value={d}>{d === 0 ? 'Immediate' : String(d) + ' days'}</option>)}
          </select>
        </label>
        <label className="flex w-full items-center justify-between gap-2 text-sm text-content-secondary xs:w-auto">Exit
          <select className="lab-select" value={frozen ? 'frozen' : 'live'} onChange={e => { onChange({ ...scenario, frozen: e.target.value === 'frozen' }); }}>
            <option value="live">Normal market</option>
            <option value="frozen">Frozen market</option>
          </select>
        </label>
      </div>
      {frozen && <p className="lab-note mt-2">Frozen exit assumes 2% maintenance and an extra 0.50% close spread in place of the closing confidence shift.</p>}
      <details className="lab-adjust">
        <summary className="lab-summary">Adjust currency moves <span>{description}</span></summary>
        <div className="pb-4">
          <p className="lab-note mb-1">Change in USD per currency unit, up to ±30%. A positive move raises the dollar cost of bills in that currency.</p>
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
  return (
    <>
      {codes.map(code => {
        const value = shocks[code] ?? 0
        const change = (bps: number) => { move({ ...shocks, [code]: bps }); }
        return (
          <div className="lab-shock-row" key={code}>
            <label htmlFor={'move-' + code} className="font-mono text-sm font-semibold" title={currencyName(code)}>{code}</label>
            <span className="hidden text-right font-mono text-xs text-content-secondary sm:block">
              {rate(inUnits(start.rates[code], fxScale))} → {rate(inUnits(end.rates[code], fxScale))}
            </span>
            <input id={'move-' + code} className="lab-slider" type="range" min={-3000} max={3000} step={1} value={value}
              aria-label={code + ' shock'} aria-valuetext={number(value / 100, 2) + '%'}
              onChange={e => { change(e.target.valueAsNumber); }} />
            <PercentField id={code} label={code + ' change in percent'} min={-30} max={30}
              value={value / 100} change={percent => { change(Math.round(percent * 100)); }} />
          </div>
        )
      })}
    </>
  )
}
