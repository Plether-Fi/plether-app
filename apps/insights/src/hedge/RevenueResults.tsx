import { Panel } from '../components/ui'
import { CostLines } from './Breakdown'
import { PercentField } from './Fields'
import { AnalysisDetails } from './LabShell'
import { cap, inUnits, priceScale } from './basket'
import { color, fundedPercent, number, prettyDate, signed, usd } from './format'
import { compareRevenue, type RevenueResult } from './revenue'

const euro = (amount: bigint) => '€' + number(inUnits(amount), 2)
const count = (value: bigint) => number(Number(value))
const percent = (fraction: number) => number(100 * fraction, 1) + '%'

export function CustomerPrices({ result }: { result: RevenueResult }) {
  const { entryEUR, listEUR, input, cappedPrice, discount, change, funding, close } = result
  const long = euro(listEUR).length > 8 || euro(entryEUR).length > 8
  const needsCut = discount > 0n
  const loss = close && close.net < 0n
  const excess = funding && funding.remaining < 0n
  return (
    <div aria-live="polite">
      <div className="lab-pad revenue-prices">
        <h2 className="lab-heading">What customers pay</h2>
        <dl className={'lab-comparison' + (long ? ' lab-long' : '')}>
          <div>
            <dt>At entry</dt>
            <dd>{euro(entryEUR)}</dd>
            <dd className="lab-caption">{usd(input.price)} bill</dd>
          </div>
          <div>
            <dt>Keep USD price</dt>
            <dd className={needsCut ? 'lab-needed' : ''}>{euro(listEUR)}</dd>
            <dd className="lab-caption">{signed(change * 100)}% in EUR</dd>
          </div>
          <div>
            <dt>Use hedge gains</dt>
            <dd className={funding?.funded ? 'text-positive' : ''}>{funding ? euro(funding.fundedEUR) : '—'}</dd>
            <dd className="lab-caption">{funding ? usd(funding.fundedPrice) + ' bill' : 'Unknown'}</dd>
          </div>
        </dl>
      </div>
      <div className="lab-pad revenue-funding">
        <div className="lab-pair">
          <h2 className="lab-heading">{needsCut ? 'Hold the price at ' + euro(entryEUR) : 'No discount needed'}</h2>
          {funding?.fraction != null && <span className={'revenue-share ' + (funding.funded ? 'text-positive' : 'lab-needed')}>
            {fundedPercent(funding.fraction)} funded
          </span>}
        </div>
        <p className="lab-note mt-1">{needsCut ? <>
          Charge <strong>{usd(cappedPrice)}</strong> per renewal. That costs <strong>{usd(discount)}</strong> across {count(input.customers)} invoices.
        </> : 'The USD list price already keeps the euro bill at or below its starting level.'}</p>
        {funding?.fraction != null && <div className="revenue-track" aria-hidden="true">
          <span className="revenue-full" style={{ width: String(100 * funding.fraction) + '%' }} />
          <span className="revenue-gap grow" />
        </div>}
        <dl className="revenue-payout">
          <div>
            <dt>{loss ? 'Net hedge loss' : 'Net hedge P&L'}</dt>
            <dd className={color(close?.net ?? 0n)}>{close ? usd(close.net, true) : 'Unknown'}</dd>
          </div>
          <div>
            <dt>{excess ? 'Excess gain' : needsCut && !loss ? 'You cover' : 'Total cost to you'}</dt>
            <dd>{funding ? usd(excess ? -funding.remaining : funding.remaining) : 'Unknown'}</dd>
          </div>
        </dl>
        {needsCut && loss && <p className="lab-note mt-2">The hedge loss adds to the full discount cost.</p>}
        {excess && needsCut && <p className="lab-note mt-2">Once the discount is covered, the business keeps the rest of the gain.</p>}
      </div>
    </div>
  )
}

interface DecisionProps {
  result: RevenueResult
  setLoss: (percent: number) => void
}

export function PricingDecision({ result, setLoss }: DecisionProps) {
  const { input, discount, list, listHedged, capped, hedged, lost, funding, withoutHedge,
    lostSales, lostContribution, capImpact } = result
  const { customers, unitCost, lostPercent } = input
  const scenarios = [
    ['Keep USD price', list],
    ['Keep + hedge', listHedged],
    ['Cap EUR price', capped],
    ['Cap + hedge', hedged],
  ] as const
  const gap = result.close ? lostContribution - result.close.net : null
  const threshold = (value: bigint | null) =>
    value === null || value > customers ? 'Out of reach' : count(value) + ' of ' + count(customers)

  return (
    <Panel className="lab-pad revenue-decision">
      <h2 className="lab-heading">What if customers leave?</h2>
      {discount > 0n ? <>
        <div className="revenue-loss-field mt-4">
          <label htmlFor="renewals-lost" className="text-sm">Lost renewals at the USD list price</label>
          <PercentField id="lost-percent" label="Lost renewal rate in percent" value={lostPercent} min={0} max={100} change={setLoss} />
        </div>
        <input id="renewals-lost" className="lab-slider" type="range" min="0" max="100" step="0.01"
          value={lostPercent} aria-valuetext={String(lostPercent) + '%'} onChange={e => { setLoss(e.target.valueAsNumber); }} />
        <p className="lab-note">
          Assume {count(lost)} of {count(customers)} customers leave if the euro price rises and all renew if you cap it.
        </p>
        {lost > 0n && <div className="revenue-demand">
          <dl className="space-y-2 text-sm">
            <div className="lab-pair"><dt>Lost sales at list price</dt><dd>{usd(lostSales)}</dd></div>
            <div className="lab-pair"><dt>Lost contribution</dt><dd>{usd(lostContribution)}</dd></div>
            <div className="lab-pair font-semibold">
              <dt>{gap !== null && gap < 0n ? 'Surplus after hedge' : 'Gap after hedge'}</dt>
              <dd>{gap === null ? 'Unknown' : usd(gap < 0n ? -gap : gap)}</dd>
            </div>
          </dl>
        </div>}
      </> : <p className="lab-note mt-2">With no increase in the euro price, the model assumes all customers renew at the USD list price.</p>}
      <table className="revenue-table" aria-label="Pricing strategies">
        <thead><tr><th>Strategy</th><th>Sales</th><th>Contribution</th><th>Margin</th></tr></thead>
        <tbody>
          {scenarios.map(([label, row]) => (
            <tr key={label}>
              <th scope="row">{label}</th>
              <td>{row ? usd(row.sales, false, 0) : '—'}</td>
              <td>{row ? usd(row.contribution, false, 0) : '—'}</td>
              <td>{row?.margin != null ? percent(row.margin) : '—'}</td>
            </tr>
          ))}
        </tbody>
      </table>
      <p className="lab-note mt-3">Contribution is sales less {usd(unitCost)} per renewal, plus any net hedge P&amp;L. Margin is contribution divided by sales.</p>
      {discount > 0n && <div className="revenue-threshold">
        <h3 className="font-semibold">Does the discount pay for itself?</h3>
        <div className="revenue-impact" aria-live="polite">
          <strong className={color(capImpact)}>{usd(capImpact, true)}</strong>
          <p>Saving {count(lost)} renewals recovers {usd(lostContribution)} in contribution against {usd(discount)} in discounts. The hedge pays the same either way.</p>
        </div>
        <h4 className="mt-4 text-sm font-semibold">Renewals needed to break even</h4>
        <dl className="mt-3 space-y-2 text-sm">
          <div className="lab-pair"><dt>Cap vs. list, same hedge</dt><dd>{threshold(withoutHedge)}</dd></div>
          <div className="lab-pair"><dt>Cap + hedge vs. unhedged list</dt><dd>{funding ? threshold(funding.breakEven) : 'Unknown'}</dd></div>
        </dl>
      </div>}
    </Panel>
  )
}

interface SizeProps {
  result: RevenueResult
  select: (sizePercent: number) => void
}

export function SizeComparison({ result, select }: SizeProps) {
  const rows = compareRevenue(result)
  return (
    <AnalysisDetails className="revenue-sizes" title="Compare long USD sizes"
      hint={'Current size · ' + String(result.input.sizePercent) + '% of planned billings'}>
      <p className="lab-note mt-1">Select a size as a share of planned billings. Larger positions increase exposure to all six currencies.</p>
      <table className="revenue-table" aria-label="Long USD sizes">
        <thead><tr><th>Size</th><th>Cash to open</th><th>Net P&amp;L</th><th>{result.discount ? 'Funded' : 'Costs'}</th></tr></thead>
        <tbody>
          {rows.map(row => {
            const { input, hedge, close, funding } = row
            return (
              <tr key={input.sizePercent}>
                <th scope="row"><button type="button" className="lab-chip" aria-pressed={row === result}
                  onClick={() => { select(input.sizePercent); }}>{input.sizePercent}%</button></th>
                <td>{usd(hedge.deposit + hedge.reward, false, 0)}</td>
                <td className={close ? color(close.net) : 'font-medium text-brand-yellow'}>
                  {!close ? row.renewal.path ? 'Margin breach' : 'Margin risk'
                    : hedge.belowMinimum ? 'Too small' : usd(close.net, true, 0)}
                </td>
                <td>{funding?.fraction != null ? fundedPercent(funding.fraction) : close ? usd(close.cost, false, 0) : '—'}</td>
              </tr>
            )
          })}
        </tbody>
      </table>
    </AnalysisDetails>
  )
}

export function RevenueCosts({ result }: { result: RevenueResult }) {
  const { hedge, close, renewal, risk } = result
  const { start, end, days, path } = renewal
  const display = (market: typeof start) => number(inUnits(cap - market.raw, priceScale), 5)
  const eur = (start.contributions.EUR - end.contributions.EUR) * hedge.lots
  return (
    <AnalysisDetails className="revenue-costs" title="Inside the long USD hedge"
      hint={close ? usd(close.cost) + ' in total costs' : 'Final costs unknown'}>
      <p className="lab-note mt-1">PLXY tracks six currencies. The other five can reinforce or cancel the effect of a weaker euro.</p>
      <dl className="mt-4 space-y-2.5 text-sm">
        <div className="lab-pair"><dt>PLXY</dt><dd>{display(start)} → {display(end)}</dd></div>
        <div className="lab-pair"><dt>Position size</dt><dd>{usd(hedge.notional)}</dd></div>
        <div className="lab-pair"><dt>Margin deposit</dt><dd>{usd(hedge.deposit)}</dd></div>
        <div className="lab-pair"><dt>Cash to open</dt><dd>{usd(hedge.deposit + hedge.reward)}</dd></div>
        <div className="lab-pair">
          <dt>{path ? 'Lowest margin buffer' : 'Margin buffer at exit'}</dt>
          <dd className={risk?.reason ? 'text-brand-yellow' : ''}>{risk ? usd(risk.buffer) : 'No position'}</dd>
        </div>
      </dl>
      <p className="lab-note mt-3">Cash to open includes the deposit and reward, paid before renewals. {path
        ? 'Daily margin checks' + (risk ? ' · Tightest on ' + prettyDate(risk.date) : '') + '.'
        : 'Only the final price is checked for liquidation.'}</p>
      {close && hedge.lots > 0n && <dl className="revenue-attribution space-y-2.5 text-sm">
        <div className="lab-pair"><dt>Euro effect</dt><dd className={color(eur)}>{usd(eur, true)}</dd></div>
        <div className="lab-pair"><dt>Other five currencies</dt><dd className={color(close.gross - eur)}>{usd(close.gross - eur, true)}</dd></div>
      </dl>}
      <dl className="mt-4 space-y-2.5 text-sm">
        <CostLines hedge={hedge} close={close} days={days} />
      </dl>
    </AnalysisDetails>
  )
}
