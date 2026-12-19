import { fireEvent, render, screen, within } from '@testing-library/react'
import { beforeEach, describe, expect, it } from 'vitest'
import archive from '../../public/hedge-data/ecb.json'
import { FxSandboxExperience } from '../pages/FxSandboxPage'
import { fxScale, referenceMarket, shockedMarket, withEuroQuote, type Market } from './basket'
import { usd } from './format'
import { makeLesson } from './lesson'
import { closeHedge } from './position'
import { preferencesKey, savePreferences, type Profile } from './preferences'
import { priceRenewal, renewalHistory } from './revenue'
import { parseRevenue, stressRenewal } from './revenueForm'
import { parseSetup } from './form'
import { backtest, stressTest } from './simulation'

const latest = referenceMarket(archive.at(-1)!)
const prices = { goal: 'revenue', focus: 'prices', example: 'stress' } as const
const expenses = { goal: 'expenses', focus: 'EUR', example: 'stress' } as const
const button = (name: string | RegExp) => screen.getByRole('button', { name })
const click = (name: string | RegExp) => fireEvent.click(button(name))
const set = (name: string, value: string) => fireEvent.change(screen.getByLabelText(name), { target: { value } })
const headline = () => within(screen.getByRole('status', { name: 'Hedge result' })).getByRole('heading')
const saved = () => JSON.parse(localStorage.getItem(preferencesKey)!)
const visit = (markets: Market[] = [latest]) => render(<FxSandboxExperience data={{ markets, snapshot: true }} />)

function guided(profile: Profile, markets?: Market[]) {
  savePreferences({ view: 'guided', answers: profile })
  return visit(markets)
}

beforeEach(() => {
  sessionStorage.removeItem(preferencesKey)
})

describe('Guided FX Sandbox results', () => {
  it('leads with discount funding, the deposit plus reward, leverage and a like-for-like flat cost', () => {
    guided(prices)
    const { setup, stress, days } = makeLesson(prices, latest).business
    const input = parseRevenue(setup)!
    const result = priceRenewal(input, stressRenewal(latest, stress, days)!)
    const flat = priceRenewal(input, stressRenewal(latest, { ...stress, end: stress.start }, days)!)
    expect(headline()).toHaveTextContent('The hedge covers ' + usd(result.close!.net) + ' of your discount')
    expect(screen.getByText('Cash to open').nextElementSibling).toHaveTextContent(usd(result.hedge.deposit + result.hedge.reward))
    expect(screen.getByText('Leverage').nextElementSibling).toHaveTextContent(/^25×$/)
    expect(screen.getByText(/A rise to .* per euro could require more margin/)).toBeVisible()
    expect(button(/No change/)).toHaveTextContent(usd(-flat.close!.cost))
    expect(button(/Stronger USD/)).toHaveAttribute('aria-pressed', 'true')
    expect(button(/Weaker USD/)).toHaveTextContent('€1 = $1.14')
    expect(button(/Weaker USD/)).toHaveTextContent('−$')
    click(/No change/)
    expect(headline()).toHaveTextContent(usd(flat.close!.cost) + ' worse off')
    expect(screen.getByText(/Rates stayed flat/)).toBeVisible()
    expect(screen.getByLabelText('Value of €1 after 30 days')).toHaveValue('110')
    click(/Weaker USD/)
    expect(screen.getByLabelText('Value of €1 after 30 days')).toHaveValue('114')
    expect(screen.getByText(/A weaker dollar makes your product cheaper/)).toBeVisible()
    expect(screen.getByText('Without a hedge').nextElementSibling).toHaveTextContent('$0.00')
    set('Value of €1 after 30 days', '100')
    expect(button(/€1 = \$1.20/)).toHaveTextContent('Margin risk')
    click(/€1 = \$1.20/)
    expect(screen.getByLabelText('Value of €1 after 30 days')).toHaveValue('120')
    expect(headline()).toHaveTextContent('You’d need to add margin to keep your position open')
    expect(screen.getByText(/Without extra funds, the hedge may close.*payout is unknown/)).toBeVisible()
    expect(screen.getByText('With a hedge').nextElementSibling).toHaveTextContent('Unknown')
    set('Value of €1 after 30 days', '106')
    expect(headline()).toHaveTextContent(usd(result.close!.net))
  })

  it('shows the spending impact in local currency and preserves a custom move through flat and opposite scenarios', () => {
    guided(expenses)
    const setup = parseSetup(makeLesson(expenses, latest).setup)!
    const { outcome, hedge } = stressTest(setup, latest, { EUR: 400 }, 30, false)
    const money = new Intl.NumberFormat('en-US', { style: 'currency', currency: 'EUR' })
    const restored = (Math.round(outcome.hedged!.power * 100) - Math.round(outcome.plain.power * 100)) / 100
    expect(headline()).toHaveTextContent('You recover ' + money.format(restored) + ' in buying power')
    expect(screen.getByText(/cuts your loss/)).toHaveTextContent(usd(outcome.close!.net) + ' gain on your hedge')
    const deposit = screen.getByText(/You put down/)
    expect(deposit).not.toBeVisible()
    fireEvent.click(screen.getByText('How a short USD hedge works'))
    expect(deposit).toBeVisible()
    expect(deposit).toHaveTextContent(usd(hedge.deposit) + ' as a deposit and pay a ' + usd(hedge.reward))
    expect(screen.getByText('Before costs').nextElementSibling).toHaveTextContent(usd(outcome.close!.gross, true))
    expect(screen.getByText('Fees and carrying costs').nextElementSibling).toHaveTextContent(usd(-outcome.close!.cost))
    expect(screen.getByText('After costs').nextElementSibling).toHaveTextContent(usd(outcome.close!.net, true))
    expect(screen.getByText('Leverage').nextElementSibling).toHaveTextContent(/^25×$/)
    expect(screen.getByText('Cash to open').nextElementSibling).toHaveTextContent(usd(hedge.notional / 25n + hedge.reward))
    click(/Stronger USD/)
    expect(screen.getByLabelText('Dollar cost of EUR')).toHaveValue('-400')
    expect(headline()).toHaveTextContent(/You keep €.* of the gain/)
    const opposite = stressTest(setup, latest, { EUR: -400 }, 30, false).outcome
    expect(screen.getByText(/A stronger dollar adds/)).toHaveTextContent(usd(-opposite.close!.net) + ' loss on your hedge')
    set('Dollar cost of EUR', '1000')
    click(/EUR −10%/)
    expect(headline()).toHaveTextContent('You’d need to add margin to keep your position open')
    expect(screen.getByText(/drop in EUR could require more margin/)).toBeVisible()
    expect(screen.getByText('With a hedge').nextElementSibling).toHaveTextContent('Unknown')
    set('Dollar cost of EUR', '700')
    expect(button(/EUR \+7%/)).toHaveAttribute('aria-pressed', 'true')
    click(/No change/)
    expect(headline()).toHaveTextContent(/€.*less/)
    expect(screen.getByLabelText('Dollar cost of EUR')).toHaveValue('0')
    click(/EUR −7%/)
    expect(screen.getByLabelText('Dollar cost of EUR')).toHaveValue('-700')
    click(/EUR \+7%/)
    expect(screen.getByLabelText('Dollar cost of EUR')).toHaveValue('700')
    expect(saved()).toEqual({ view: 'guided', answers: expenses })
  })

  it('keeps the chart, selected scenario and margin warning on the same after-cost quote', () => {
    const { container } = guided(prices)
    const { setup, stress, days } = makeLesson(prices, latest).business
    const input = parseRevenue(setup)!
    const chart = screen.getByRole('slider', { name: 'Value of €1 after 30 days' })
    const quotes = Array.from({ length: 45 }, (_, i) => {
      const end = ((88 + i) / 100).toFixed(2)
      return priceRenewal(input, stressRenewal(latest, { ...stress, end }, days)!)
    })
    const firstBreach = quotes.findIndex(quote => !quote.close)
    expect(firstBreach).toBeGreaterThan(22)
    const atRisk = ((88 + firstBreach) / 100).toFixed(2)
    expect(screen.getByText(/per euro could require more margin/)).toHaveTextContent('$' + atRisk)
    const line = container.querySelector('.guide-chart polyline')!
    expect(line.getAttribute('points')!.split(' ')).toHaveLength(firstBreach)
    expect(chart).toHaveAttribute('aria-valuetext', '€1 = $1.06, ' + usd(quotes[18].close!.net, true) + ' after costs')
    fireEvent.change(chart, { target: { value: 88 + firstBreach } })
    expect(chart).toHaveAttribute('aria-valuetext', '€1 = $' + atRisk + ', margin risk, payout unknown')
    expect(button(/Margin risk/)).toHaveAttribute('aria-pressed', 'true')
    expect(screen.queryByText(/% covered/)).toBeNull()
    expect(screen.getByText('With a hedge').nextElementSibling).toHaveTextContent('Unknown')
    fireEvent.change(chart, { target: { value: 87 + firstBreach } })
    const loss = quotes[firstBreach - 1].close!.net
    expect(headline()).toHaveTextContent(usd(-loss) + ' worse off')
    expect(chart.getAttribute('aria-valuetext')).toContain(usd(loss))
    expect(screen.getByText('With a hedge').nextElementSibling).toHaveTextContent(usd(-loss))
  })

  it('ignores touch-down during a vertical scroll and commits taps or horizontal drags', () => {
    guided(expenses)
    const chart = screen.getByRole('slider', { name: 'Dollar cost of EUR' })
    const touch = { pointerType: 'touch', clientX: 100, clientY: 200 }
    fireEvent.pointerDown(chart, touch)
    fireEvent.change(chart, { target: { value: '-600' } })
    fireEvent.pointerMove(chart, { ...touch, clientY: 150 })
    fireEvent.pointerCancel(chart)
    expect(chart).toHaveValue('400')
    expect(button(/EUR \+4%/)).toHaveAttribute('aria-pressed', 'true')
    fireEvent.pointerDown(chart, touch)
    fireEvent.change(chart, { target: { value: '-1000' } })
    fireEvent.pointerUp(chart, touch)
    expect(chart).toHaveValue('-1000')
    expect(headline()).toHaveTextContent('You’d need to add margin to keep your position open')
    fireEvent.pointerDown(chart, touch)
    fireEvent.pointerMove(chart, { ...touch, clientX: 140 })
    fireEvent.change(chart, { target: { value: '800' } })
    expect(button(/EUR \+8%/)).toHaveAttribute('aria-pressed', 'true')
    fireEvent.pointerUp(chart)
    expect(chart).toHaveValue('800')
  })

  it('explains why all three index results match for a currency outside the basket', () => {
    guided({ ...expenses, focus: 'PLN' })
    const net = button(/No change/).querySelector('strong')!.textContent
    expect(headline()).toHaveTextContent(/less/)
    expect(screen.getByText(/PLN is outside the dollar index/)).toBeVisible()
    expect(button(/PLN −4%/)).toHaveTextContent(net!)
    expect(button(/PLN \+4%/)).toHaveTextContent(net!)
    expect(screen.queryByText(/drop in PLN could require more margin/)).toBeNull()
    set('Dollar cost of PLN', '-2000')
    expect(screen.getByRole('slider').getAttribute('aria-valuetext')).toContain(net!)
    expect(button(/PLN −20%/)).toHaveAttribute('aria-pressed', 'true')
  })

  it('explains when a favorable move is too small to pay for the hedge', () => {
    guided({ ...expenses, focus: 'CHF' })
    set('Dollar cost of CHF', '100')
    expect(headline()).toHaveTextContent(/less/)
    expect(screen.getByText(/less than the .* you paid in costs/)).toBeVisible()
  })

  it('applies only valid spending amounts, keeps the selected move and clears personal values on reload', () => {
    const page = guided(expenses)
    click('Use my numbers')
    expect(screen.getByLabelText('USD balance')).toHaveFocus()
    set('USD balance', '1,00')
    set('Monthly bills in EUR', '0')
    expect(button('Apply numbers')).toBeDisabled()
    expect(screen.getByLabelText('USD balance')).toHaveAttribute('aria-invalid', 'true')
    click('Cancel')
    expect(button('Use my numbers')).toHaveFocus()
    click('Use my numbers')
    set('USD balance', '25,000.50')
    set('Monthly bills in EUR', '2,450.25')
    set('Dollar cost of EUR', '1200')
    click('Apply numbers')
    expect(screen.getByText(/You start with/)).toHaveTextContent('You start with $25,000.50')
    expect(screen.getByText(/You start with/)).toHaveTextContent('12% more in dollars')
    expect(screen.getByLabelText('Example type')).toHaveValue('stress')
    expect(screen.getByText('Your numbers')).toBeVisible()
    expect(screen.getByText(/At €2,450.25 a month/)).toBeVisible()
    expect(screen.getByLabelText('Dollar cost of EUR')).toHaveValue('1200')
    click('Advanced mode')
    expect(screen.getByLabelText('USD holdings')).toHaveValue('25,000.50')
    expect(screen.getByLabelText('EUR monthly expenses')).toHaveValue('2,450.25')
    expect(screen.getByLabelText('EUR shock')).toHaveValue('1200')
    click('Guided mode')
    expect(button('Edit my numbers')).toBeVisible()
    expect(saved()).toEqual({ view: 'guided', answers: expenses })
    expect(sessionStorage.getItem(preferencesKey)).toBeNull()
    page.unmount()
    visit()
    expect(button('Use my numbers')).toBeVisible()
    expect(screen.getByText(/You start with/)).toHaveTextContent('You start with $10,000')
    expect(screen.getByLabelText('Example type')).toHaveValue('stress')
    expect(screen.getByText('Sample amounts')).toBeVisible()
  })

  it('models per-customer costs, validates counts, and keeps changes to the demand slider during editing', () => {
    const profile = { ...prices, focus: 'demand' } as const
    guided(profile)
    click('Use my numbers')
    set('Number of customers', '25.5')
    set('Price per customer', '90.75')
    set('Cost per customer', '91')
    expect(button('Apply numbers')).toBeDisabled()
    expect(screen.getByLabelText('Cost per customer')).toHaveAttribute('aria-invalid', 'true')
    set('Number of customers', '250')
    set('Cost per customer', '20.50')
    set('Customers you might lose', '10')
    click('Apply numbers')
    expect(screen.getByText(/You charge/)).toHaveTextContent('You charge 250 overseas customers $90.75 each.')
    expect(screen.getByText(/You charge/)).toHaveTextContent('25 customers won’t renew')
    expect(screen.getByText(/If 25 customers leave/)).toBeVisible()
    expect(screen.getByText(/Each sale brings in \$70.25/)).toBeVisible()
    expect(screen.getByText('Without a hedge').nextElementSibling).toHaveTextContent('$1,756.25')
    expect(saved()).toEqual({ view: 'guided', answers: profile })
    click('Advanced mode')
    expect(screen.getByLabelText('Customers up for renewal')).toHaveValue('250')
    expect(screen.getByLabelText('USD price per renewal')).toHaveValue('90.75')
    expect(screen.getByLabelText('Variable cost per renewal')).toHaveValue('20.50')
    expect(screen.getByLabelText('Lost renewals at the USD list price')).toHaveValue('10')
  })

  it('updates the chosen bill without discarding other bills or Advanced settings', () => {
    guided(expenses)
    click('Advanced mode')
    click('+ Add currency')
    set('USD monthly expenses', '765.43')
    set('Leverage', '3')
    click('Guided mode')
    click('Use my numbers')
    set('USD balance', '12500')
    set('Monthly bills in EUR', '1234')
    click('Apply numbers')
    click('Advanced mode')
    expect(screen.getByLabelText('USD holdings')).toHaveValue('12,500')
    expect(screen.getByLabelText('EUR monthly expenses')).toHaveValue('1,234')
    expect(screen.getByLabelText('USD monthly expenses')).toHaveValue('765.43')
    expect(screen.getByLabelText('Leverage')).toHaveValue('3')
  })

  it('does not present a gain or a loss when a small personalized position cannot open', () => {
    guided(prices)
    click('Use my numbers')
    set('Number of customers', '1')
    set('Cost per customer', '0')
    click('Apply numbers')
    expect(headline()).toHaveTextContent('below the minimum')
    expect(screen.getByText(/No hedge opens and no fees apply/)).toBeVisible()
    expect(screen.queryByText('Cash to open')).toBeNull()
    expect(screen.queryByRole('button', { name: /No change/ })).toBeNull()
    expect(screen.getByLabelText('Value of €1 after 30 days').getAttribute('aria-valuetext')).not.toContain('after costs')
    expect(screen.queryByText(/checks margin only at the final rate/)).toBeNull()
    click('Reset example')
    expect(headline()).toHaveTextContent('of your discount')
    expect(screen.getByLabelText('Value of €1 after 30 days').getAttribute('aria-valuetext')).toContain('after costs')
    fireEvent.click(screen.getByText('How a long USD hedge works'))
    expect(screen.getByText(/checks margin only at the final rate/)).toBeVisible()
    expect(button('Use my numbers')).toBeVisible()
    expect(saved()).toEqual({ view: 'guided', answers: prices })
  })

  it('keeps gains above the business loss separate and explains when no customers are lost', () => {
    guided({ ...prices, focus: 'demand' })
    set('Customers you might lose', '1')
    expect(headline()).toHaveTextContent('covers $880.00 in lost earnings')
    expect(screen.getByText(/left over/)).toBeVisible()
    set('Customers you might lose', '0')
    expect(screen.getByText(/No customers leave/)).toBeVisible()
    expect(screen.queryByText(/0.0% covered/)).toBeNull()
  })

  it('does not claim a recovery if an intervening price exhausts margin in a replay', () => {
    const start = { ...latest, date: '2026-01-02' }
    const dip = { ...shockedMarket(start, { EUR: -3000, JPY: -3000, GBP: -3000, CAD: -3000, SEK: -3000, CHF: -3000 }), date: '2026-01-05' }
    const end = { ...shockedMarket(start, { EUR: 1000 }), date: '2026-02-02' }
    guided({ ...expenses, example: 'history' }, [start, dip, end])
    expect(headline()).toHaveTextContent('This hedge needed more margin')
    expect(screen.getByText(/On 5 Jan 2026.*payout is unknown/)).toBeVisible()
    expect(screen.getByText('With a hedge').nextElementSibling).toHaveTextContent('Unknown')
    expect(screen.queryByText(/of the loss covered/)).toBeNull()
    expect(screen.getByText(/You start with/)).toHaveTextContent('After 31 days')
    expect(screen.getByText('Hedge after costs').nextElementSibling).toHaveTextContent('Margin breach')
    expect(screen.queryByText(/checks margin only at the final rate/)).toBeNull()
    expect(screen.queryByText(/0 of 0/)).toBeNull()
  })

  it('explains which period was replayed and reconciles the loss with both displayed balances', () => {
    const start = { ...withEuroQuote(latest, 11478n * fxScale / 10000n), date: '2026-03-16' }
    const end = { ...withEuroQuote(start, 11780n * fxScale / 10000n), date: '2026-04-15' }
    guided({ ...expenses, example: 'history' }, [start, end])
    expect(screen.getByText('16 Mar 2026 – 15 Apr 2026')).toBeVisible()
    const context = screen.getByText(/You start with/)
    expect(context).toHaveTextContent('You start with $10,000, enough to buy €8,712.32.')
    expect(context).toHaveTextContent('After 30 days, the same EUR bills cost 2.63% more in dollars.')
    expect(context).toHaveTextContent(/steepest rise.*past year/)
    expect(screen.getByText('Without a hedge').nextElementSibling).toHaveTextContent('€8,488.96')
    const endPower = Number(screen.getByText('With a hedge').nextElementSibling!.textContent!.replace(/[^0-9]/g, ''))
    expect(headline()).toHaveTextContent('€' + ((endPower - 848896) / 100).toFixed(2) + ' in buying power')
    expect(screen.getByText(/cuts your loss/)).toHaveTextContent(
      'gain on your hedge cuts your loss from €223.36 to €' + ((871232 - endPower) / 100).toFixed(2))
    expect(screen.getByText(/% of the loss covered/)).toBeVisible()
    expect(screen.getByText('How often did this happen?')).toBeVisible()
  })

  it('describes the selected direction and does not describe recovery after the loss disappears', () => {
    guided({ ...expenses, focus: 'JPY' })
    const context = screen.getByText(/You start with/)
    expect(context).toHaveTextContent(/enough to buy ¥[0-9,]+\. Suppose your JPY bills cost 4% more in dollars after 30 days/)
    set('Dollar cost of JPY', '0')
    expect(context).toHaveTextContent('JPY bills cost the same in dollars')
    expect(screen.queryByText(/% of the loss covered/)).toBeNull()
    set('Dollar cost of JPY', '-300')
    expect(context).toHaveTextContent('JPY bills cost 3% less in dollars')
    expect(screen.queryByText(/% of the loss covered/)).toBeNull()
  })

  it.each([prices, expenses])('switches examples without losing private edits or changing the saved quiz ($goal)', profile => {
    const answers = { ...profile, example: 'history' } as const
    const revenue = profile.goal === 'revenue'
    const amountField = revenue ? 'Number of customers' : 'USD balance'
    const rateField = revenue ? 'Value of €1 after 30 days' : 'Dollar cost of EUR'
    const rate = revenue ? '107' : '300'
    guided(answers, archive.map(referenceMarket))
    expect(screen.getByLabelText('Example type')).toHaveValue('history')
    expect(screen.queryByRole('group', { name: 'Compare currency moves' })).toBeNull()
    set('Example type', 'stress')
    expect(screen.getByRole('group', { name: 'Compare currency moves' })).toBeVisible()
    set(rateField, rate)
    click('Use my numbers')
    set(amountField, '3721')
    click('Apply numbers')
    set('Example type', 'history')
    expect(screen.getByText('How often did this happen?')).toBeVisible()
    expect(screen.getByText('Your numbers')).toBeVisible()
    set('Example type', 'stress')
    expect(screen.getByLabelText(rateField)).toHaveValue(rate)
    expect(saved()).toEqual({ view: 'guided', answers })
    click('Advanced mode')
    expect(button('Stress test')).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByLabelText(revenue ? 'Customers up for renewal' : 'USD holdings')).toHaveValue('3,721')
    if (!revenue) {
      expect(screen.getByText(/Custom move · EUR/)).toHaveTextContent('+3.00%')
      click('Flat FX')
      expect(screen.queryByText(/Custom move/)).toBeNull()
      expect(button('Flat FX')).toHaveAttribute('aria-pressed', 'true')
    }
  })

  it.each([prices, expenses])('reprices the exact historical position for a 32-day flat alternative ($goal)', profile => {
    const start = { ...latest, date: '2026-01-02' }
    const sign = profile.goal === 'revenue' ? -1 : 1
    const end = { ...shockedMarket(start, { EUR: sign * 600 }), date: '2026-02-03' }
    const markets = [start, end]
    const answers = { ...profile, example: 'history' } as const
    guided(answers, markets)
    const lesson = makeLesson(answers, latest)
    const hedge = profile.goal === 'revenue'
      ? renewalHistory(parseRevenue(lesson.business.setup)!, markets, 30).largest!.hedge
      : backtest(parseSetup(lesson.setup)!, markets, 365).hedge
    expect(screen.getByText('If rates had stayed flat').nextElementSibling).toHaveTextContent(usd(closeHedge(hedge, start, 32, false).net))
    expect(screen.queryByRole('group', { name: 'Compare currency moves' })).toBeNull()
    click('Use my numbers')
    set(profile.goal === 'revenue' ? 'Number of customers' : 'USD balance', '12700')
    click('Apply numbers')
    expect(screen.getByText(/2 Jan 2026.*3 Feb 2026/)).toBeVisible()
    expect(saved()).toEqual({ view: 'guided', answers })
    click('Advanced mode')
    expect(button('History')).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByLabelText(profile.goal === 'revenue' ? 'Customers up for renewal' : 'USD holdings')).toHaveValue('12,700')
  })
})
