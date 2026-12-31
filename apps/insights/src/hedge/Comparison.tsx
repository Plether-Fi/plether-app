import { useMessages } from '../i18n/sandbox'
import type { Metric } from './format'
import { color, powerChange } from './format'
import type { Hedge, Valuation } from './simulation'

export function Comparison({ hedge, point, metric }: { hedge: Hedge; point: Valuation; metric: Metric }) {
  const i18n = useMessages()
  const change = powerChange(point, metric)
  const suffix = i18n.unit(hedge, metric)
  const changeUnit = metric === 'months' ? i18n.t('sandbox.unit.days') : suffix
  const digits = metric === 'months' ? 1 : change !== null && Math.abs(change) < 1000 ? 2 : 0
  const difference = change === null ? '—' :
    change && Math.abs(change) < 10 ** -digits ? (change > 0 ? '+' : '−') + '<' + i18n.number(10 ** -digits, digits) : i18n.signed(change, digits)
  const longest = Math.max(difference.length, i18n.metricAmount(point.plain[metric], metric).length,
    point.hedged ? i18n.metricAmount(point.hedged[metric], metric).length : 0)
  const layout = longest > 12 ? 'lab-huge' : longest > 7 ? 'lab-long' : ''
  return (
    <dl className={'lab-comparison ' + layout}>
      <div>
        <dt><i className="lab-key lab-key-plain" />{i18n.t('sandbox.withoutHedge')}</dt>
        <dd>{i18n.metricAmount(point.plain[metric], metric)} <small>{suffix}</small></dd>
      </div>
      <div>
        <dt><i className="lab-key lab-key-hedged" />{i18n.t('sandbox.withHedge')}</dt>
        <dd>{point.hedged ? i18n.metricAmount(point.hedged[metric], metric) : '—'} <small>{suffix}</small></dd>
      </div>
      <div>
        <dt>{i18n.t('sandbox.difference')}</dt>
        <dd className={color(change ?? 0)}>{difference} <small>{changeUnit}</small></dd>
      </div>
    </dl>
  )
}
