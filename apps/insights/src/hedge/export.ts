import { cap, fxScale, inUnits, priceScale } from './basket'
import { ecbPage, indexCurrencies } from './reference'
import type { RevenueResult } from './revenue'
import type { Health } from './position'
import { runwayDays, version, type Hedge, type Valuation } from './simulation'

// All text fields are fixed labels, validated ISO dates or currency codes.
// Convert integer asset amounts to decimal strings without locale separators.
function breachReason(risk: Health | null | undefined) {
  return risk?.reason === 'carry' ? 'Uncovered carry' : risk?.reason === 'maintenance' ? 'Maintenance margin' : ''
}

function asset(value?: bigint) {
  if (value === undefined) return ''
  const raw = (value < 0n ? -value : value).toString().padStart(7, '0')
  return (value < 0n ? '-' : '') + raw.slice(0, -6) + '.' + raw.slice(-6)
}

export function simulationCsv(hedge: Hedge, points: Valuation[], mode: 'history' | 'stress') {
  const { input, start } = hedge
  const codes = Object.keys(start.rates) as (keyof typeof start.rates)[]
  const header = [
    'model', 'source', 'core_version', 'entry_date', 'reference_date', 'days', 'treasury_usd', 'coverage_pct', 'leverage', 'annual_carry_bps',
    'vpi_bps_per_fill', 'adverse_bps_per_fill', 'frozen_exit',
    ...input.expenses.map(e => 'monthly_' + e.currency),
    'target_usd', 'starting_notional_usd', 'lots', 'margin_deposit_usd', 'entry_PLXY', 'PLXY', 'monthly_spend_usd',
    'power_unit', 'unhedged_power', 'hedged_power', 'unhedged_months', 'hedged_months', 'difference_days',
    'gross_usd', 'carry_usd', 'fees_usd', 'reward_usd', 'vpi_usd', 'price_shift_usd', 'frozen_spread_usd', 'net_usd',
    'result', 'margin_check_day', 'margin_buffer_usd', 'breach_reason',
    ...(mode === 'stress' ? codes.map(code => 'entry_usd_per_' + code) : []),
    ...codes.map(code => 'usd_per_' + code),
  ]
  const rows = points.map(point => {
    const { market, close, hedged, plain, risk } = point
    return [
      mode, ecbPage, version, start.date, market.date, point.days, asset(input.treasury), hedge.exposed ? input.coverage : 0, input.leverage, input.annualCarryBps,
      input.vpiBps, input.adverseBps, point.frozen,
      ...input.expenses.map(e => asset(e.monthly)),
      asset(hedge.target), asset(hedge.notional), hedge.lots, asset(hedge.deposit),
      inUnits(cap - start.raw, priceScale).toFixed(8), inUnits(cap - market.raw, priceScale).toFixed(8), asset(point.monthly),
      input.expenses.length === 1 ? input.expenses[0].currency : 'start USD', plain.power.toFixed(6), hedged?.power.toFixed(6), plain.months.toFixed(6), hedged?.months.toFixed(6), runwayDays(point)?.toFixed(6),
      asset(close?.gross), asset(close?.carry), asset(close?.fees), asset(hedge.reward), asset(close?.vpi), asset(close?.confidence), asset(close?.frozenSpread), asset(close?.net),
      !close ? 'margin breach' : hedge.belowMinimum ? 'below minimum' : hedge.lots ? 'modeled' : 'no position',
      risk?.days, asset(risk?.buffer), breachReason(risk),
      ...(mode === 'stress' ? codes.map(code => inUnits(start.rates[code], fxScale).toFixed(12)) : []),
      ...codes.map(code => inUnits(market.rates[code], fxScale).toFixed(12)),
    ].join(',')
  })
  return [header.join(','), ...rows].join('\r\n') + '\r\n'
}

export function downloadCsv(hedge: Hedge, points: Valuation[], mode: 'history' | 'stress') {
  saveCsv('plether-hedge-' + mode + '-' + hedge.start.date, simulationCsv(hedge, points, mode))
}

export function revenueCsv(results: RevenueResult[], selected: RevenueResult) {
  const header = [
    'model', 'source', 'core_version', 'side', 'selected', 'reference_date', 'exit_date', 'days', 'frozen_exit',
    'customers', 'list_price_usd', 'variable_cost_usd', 'lost_if_higher_pct', 'lost_customers', 'billings_usd',
    'entry_price_eur', 'list_price_eur', 'customer_change_pct', 'capped_price_usd', 'capped_price_eur', 'discount_usd',
    'lost_sales_usd', 'lost_contribution_usd', 'loss_minus_hedge_usd', 'cap_impact_same_hedge_usd',
    'list_sales_usd', 'list_contribution_usd', 'list_contribution_with_hedge_usd',
    'capped_sales_usd', 'capped_contribution_usd', 'capped_contribution_with_hedge_usd',
    'discount_funded_usd', 'discount_funded_pct', 'cost_after_hedge_usd', 'price_using_gains_usd', 'price_using_gains_eur',
    'break_even_customers_same_hedge', 'break_even_customers_vs_unhedged_list',
    'size_pct', 'leverage', 'annual_carry_bps', 'vpi_bps_per_fill', 'adverse_bps_per_fill', 'lots', 'notional_usd',
    'deposit_usd', 'cash_to_open_usd', 'entry_PLXY', 'exit_PLXY', 'gross_usd', 'carry_usd', 'fees_usd', 'reward_usd', 'vpi_usd',
    'price_shift_usd', 'frozen_spread_usd', 'net_usd', 'result', 'margin_check_day', 'margin_buffer_usd', 'breach_reason',
    ...indexCurrencies.map(code => 'entry_usd_per_' + code), ...indexCurrencies.map(code => 'exit_usd_per_' + code),
  ]
  const rows = results.map(result => {
    const { renewal, input, close, funding, risk, hedge } = result
    const { start, end, path } = renewal
    return [
      path ? 'history' : 'stress', ecbPage, version, 'long USD', result === selected, start.date, path ? end.date : '', renewal.days, renewal.frozen,
      input.customers, asset(input.price), asset(input.unitCost), input.lostPercent, result.lost, asset(result.sales),
      asset(result.entryEUR), asset(result.listEUR), (result.change * 100).toFixed(6), asset(result.cappedPrice), asset(result.cappedEUR), asset(result.discount),
      asset(result.lostSales), asset(result.lostContribution), asset(close ? result.lostContribution - close.net : undefined), asset(result.capImpact),
      asset(result.list.sales), asset(result.list.contribution), asset(result.listHedged?.contribution), asset(result.capped.sales), asset(result.capped.contribution),
      asset(result.hedged?.contribution), asset(funding?.funded), funding?.fraction == null ? '' : (100 * funding.fraction).toFixed(6),
      asset(funding?.remaining), asset(funding?.fundedPrice), asset(funding?.fundedEUR), result.withoutHedge, funding?.breakEven,
      input.sizePercent, input.leverage, input.annualCarryBps, input.vpiBps, input.adverseBps, hedge.lots, asset(hedge.notional),
      asset(hedge.deposit), asset(hedge.deposit + hedge.reward), inUnits(cap - start.raw, priceScale).toFixed(8), inUnits(cap - end.raw, priceScale).toFixed(8),
      asset(close?.gross), asset(close?.carry), asset(close?.fees), asset(hedge.reward), asset(close?.vpi),
      asset(close?.confidence), asset(close?.frozenSpread), asset(close?.net),
      !close ? 'margin breach' : hedge.belowMinimum ? 'below minimum' : hedge.lots ? 'modeled' : 'no position',
      risk?.days, asset(risk?.buffer), breachReason(risk),
      ...indexCurrencies.map(code => inUnits(start.rates[code], fxScale).toFixed(12)),
      ...indexCurrencies.map(code => inUnits(end.rates[code], fxScale).toFixed(12)),
    ].join(',')
  })
  return [header.join(','), ...rows].join('\r\n') + '\r\n'
}

export function saveCsv(name: string, csv: string) {
  const link = document.createElement('a')
  link.download = name + '.csv'
  link.href = URL.createObjectURL(new Blob([csv], { type: 'text/csv;charset=utf-8' }))
  link.click()
  setTimeout(() => { URL.revokeObjectURL(link.href); }, 1000)
}
