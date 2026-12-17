import type { Metric } from './format'
import { color, metricAmount, number, powerChange, signed, unit } from './format'
import type { Hedge, Valuation } from './simulation'

export function Comparison({ hedge, point, metric }: { hedge: Hedge; point: Valuation; metric: Metric }) {
  const change = powerChange(point, metric)
  const suffix = unit(hedge, metric)
  const changeUnit = metric === 'months' ? 'days' : suffix
  const digits = metric === 'months' ? 1 : change !== null && Math.abs(change) < 1000 ? 2 : 0
  const difference = change === null ? '—' :
    change && Math.abs(change) < 10 ** -digits ? (change > 0 ? '+' : '−') + '<' + number(10 ** -digits, digits) : signed(change, digits)
  const longest = Math.max(difference.length, metricAmount(point.plain[metric], metric).length,
    point.hedged ? metricAmount(point.hedged[metric], metric).length : 0)
  const layout = longest > 12 ? 'lab-huge' : longest > 7 ? 'lab-long' : ''
  return (
    <dl className={'lab-comparison ' + layout}>
      <div>
        <dt><i className="lab-key lab-key-plain" />Without hedge</dt>
        <dd>{metricAmount(point.plain[metric], metric)} <small>{suffix}</small></dd>
      </div>
      <div>
        <dt><i className="lab-key lab-key-hedged" />With hedge</dt>
        <dd>{point.hedged ? metricAmount(point.hedged[metric], metric) : '—'} <small>{suffix}</small></dd>
      </div>
      <div>
        <dt>Difference</dt>
        <dd className={color(change ?? 0)}>{difference} <small>{changeUnit}</small></dd>
      </div>
    </dl>
  )
}
