import { SlidingGroup } from '../components/SlidingGroup'
import { AnalysisDetails } from './LabShell'
import { shockedMarket, type Market } from './basket'
import { color, fundedPercent, number, prettyDate, signed, usd } from './format'
import { basketAlternatives, fxPresets, fxText, otherComponents, quote, revenuePreset, type RevenueStress } from './revenueForm'
import type { RenewalHistory, RevenueResult } from './revenue'
import { ShockControls } from './StressPanel'

interface Props {
  latest: Market
  stress: RevenueStress
  valid: boolean
  change: (patch: Partial<RevenueStress>) => void
}

export function RevenueStressTest({ latest, stress, valid, change }: Props) {
  const { others, frozen } = stress
  const uniform = otherComponents.every(code => (others[code] ?? 0) === (others.JPY ?? 0))
  const summary = uniform ? others.JPY ? signed(others.JPY / 100, 2) + '% each' : 'Flat' : 'Custom'
  function field(key: 'start' | 'end', label: string) {
    return (
      <label className="min-w-0">
        <span className="lab-label block">{label}</span>
        <span className="lab-field">
          <input type="text" inputMode="decimal" className="lab-amount" autoComplete="off" spellCheck={false}
            value={stress[key]} aria-invalid={!quote(stress[key])} onFocus={e => { e.target.select(); }}
            onChange={e => { change({ [key]: e.target.value }); }} />
        </span>
      </label>
    )
  }
  return (
    <div className="lab-inset revenue-stress">
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="lab-presets"
        role="group"
        aria-label="FX presets"
      >
        {fxPresets.map(label => {
          const preset = revenuePreset(label, latest)
          const active = quote(preset.start) === quote(stress.start) && quote(preset.end) === quote(stress.end)
            && otherComponents.every(code => (others[code] ?? 0) === (preset.others[code] ?? 0))
          return <button type="button" className="lab-chip" key={label} aria-pressed={active}
            onClick={() => { change(preset); }}>{label}</button>
        })}
      </SlidingGroup>
      <div className="revenue-quotes">
        {field('start', 'EUR/USD at entry')}
        <span aria-hidden="true" className="text-brand-peach">→</span>
        {field('end', 'EUR/USD at renewal')}
      </div>
      {!valid && <p role="alert" className="mt-2 text-sm text-brand-yellow">
        {quote(stress.start) && quote(stress.end) ? 'This combination is outside the PLXY price range. Lower EUR/USD or adjust the other currencies.'
          : 'Enter a USD price of at least 0.10 per euro with up to six decimals.'}
      </p>}
      <details className="lab-adjust">
        <summary className="lab-summary">
          Other PLXY currencies <span>{summary}{frozen ? ' · Frozen exit' : ''}</span>
        </summary>
        <div className="pb-4">
          <p className="lab-note mb-1">Change in USD per unit from {prettyDate(latest.date)}. A rise in these currencies works against a long USD position.</p>
          <ShockControls codes={otherComponents} start={latest} end={shockedMarket(latest, others)} shocks={others}
            move={next => { change({ others: next }); }} />
          <label className="mt-2 flex items-center justify-between gap-2 text-sm text-content-secondary">Exit
            <select className="lab-select" value={frozen ? 'frozen' : 'live'} onChange={e => { change({ frozen: e.target.value === 'frozen' }); }}>
              <option value="live">Normal market</option>
              <option value="frozen">Frozen market</option>
            </select>
          </label>
          {frozen && <p className="lab-note mt-2">Frozen exit assumes 2% maintenance and an extra 0.50% close spread in place of the closing confidence shift.</p>}
        </div>
      </details>
    </div>
  )
}

export function BasketComparison({ result, latest, stress, change }: Omit<Props, 'valid'> & { result: RevenueResult }) {
  if (!result.discount || !result.hedge.lots) return null
  const rows = basketAlternatives(latest, stress, result)
  return (
    <AnalysisDetails className="revenue-basket" title="Same euro, different outcomes"
      hint="See how the other five currencies affect the hedge.">
      <p className="lab-note mt-1">
        EUR/USD falls from {stress.start} to {stress.end} in every row. The discount costs {usd(result.discount)}.
        Select a move for the other five currencies.
      </p>
      <table className="revenue-table" aria-label="Same euro, different outcomes">
        <thead><tr><th>Other five</th><th>Each</th><th>Net P&amp;L</th><th>Funded</th></tr></thead>
        <tbody>
          {rows.map(({ label, move, others, selected, outcome }) => (
            <tr key={label}>
              <th scope="row">
                <button type="button" className="lab-chip" disabled={!outcome} aria-pressed={selected}
                  onClick={() => { change({ others }); }}>{label}</button>
              </th>
              <td>{signed(move / 100, 2)}%</td>
              <td className={outcome?.close === null ? 'font-medium text-brand-yellow' : color(outcome?.close?.net ?? 0n)}>
                {!outcome ? 'Out of range' : outcome.close ? usd(outcome.close.net, true) : 'Margin risk'}
              </td>
              <td>{outcome?.funding?.fraction == null ? '—' : fundedPercent(outcome.funding.fraction)}</td>
            </tr>
          ))}
        </tbody>
      </table>
      <p className="lab-note mt-3">“Offset EUR” moves the other currencies just enough to keep the index nearly flat, before costs. Moves round to 0.01%.</p>
    </AnalysisDetails>
  )
}

interface HistoryProps {
  result: RevenueResult
  report: RenewalHistory
  select: (date: string) => void
}

export function RevenueHistory({ result, report, select }: HistoryProps) {
  const { weaker, helped, complete, results, largest, worstGap, full, failed, other } = report
  const { worstLoss, firstStop } = other
  const { start, end, days } = result.renewal
  const skipped = weaker - complete - failed
  const outcomes = [
    { label: 'Fully funded', count: full, tone: 'full' },
    { label: 'Partly funded', count: helped - full, tone: 'partial' },
    { label: 'No gain', count: complete - helped, tone: 'loss' },
    { label: 'Margin breach', count: failed, tone: 'failed' },
    { label: 'No position', count: skipped, tone: 'empty' },
  ].filter(item => item.count > 0)
  const shortcuts = [
    ['Largest rise', largest],
    ['Largest gap', worstGap],
    ['Latest', results.at(-1)],
  ] as const
  return (
    <div className="lab-pad revenue-history">
      <h2 className="lab-heading">When the euro weakened</h2>
      <p className="lab-note mt-1">
        USD invoices cost more in euros in {weaker} of {results.length} overlapping windows over the past year.
      </p>
      {weaker > 0 && (
        <div className="revenue-frequency">
          <p><strong className={helped > 0 ? 'text-positive' : ''}>{number(helped)} of {number(weaker)}</strong> saw a net gain on the hedge.</p>
          <div className="revenue-track" aria-hidden="true">
            {outcomes.map(item => <span className={'revenue-' + item.tone} key={item.label} style={{ flex: item.count }} />)}
          </div>
          <ul className="lab-note flex flex-wrap gap-x-4 gap-y-1">
            {outcomes.map(item => <li key={item.label} className="flex items-center gap-1.5">
              <span className={'revenue-key revenue-' + item.tone} />{item.label} {item.count}
            </li>)}
          </ul>
        </div>
      )}
      {(other.complete > 0 || firstStop) && <div className="lab-note mb-4">
        {other.complete > 0
          ? <>When the euro held or rose, the hedge lost money in {other.losses} of {other.complete} completed windows.</>
          : 'When the euro held or rose, no position survived to renewal.'}
        {worstLoss?.close && <button type="button" className="revenue-link" aria-pressed={worstLoss === result}
          onClick={() => { select(worstLoss.renewal.start.date); }}>
          Largest loss {usd(worstLoss.close.net)}
        </button>}
        {firstStop && <button type="button" className="revenue-link" aria-pressed={firstStop === result}
          onClick={() => { select(firstStop.renewal.start.date); }}>
          {other.stopped} hit the margin limit
        </button>}
      </div>}
      <SlidingGroup
        indicatorClassName="lab-chip-indicator"
        className="flex flex-wrap gap-1.5"
        role="group"
        aria-label="Choose a renewal window"
      >
        {shortcuts.map(([label, row]) => row && (
          <button type="button" key={label} className="lab-chip" aria-pressed={row === result}
            onClick={() => { select(row.renewal.start.date); }}>{label}</button>
        ))}
      </SlidingGroup>
      <select className="lab-select mt-3 max-w-full" value={start.date} aria-label="Renewal window" onChange={e => { select(e.target.value); }}>
        {results.map(r => <option value={r.renewal.start.date} key={r.renewal.start.date}>
          {prettyDate(r.renewal.start.date)} → {prettyDate(r.renewal.end.date)}
        </option>)}
      </select>
      <p className="lab-note mt-2">EUR/USD {fxText(start.rates.EUR)} → {fxText(end.rates.EUR)} · {days} days</p>
    </div>
  )
}
