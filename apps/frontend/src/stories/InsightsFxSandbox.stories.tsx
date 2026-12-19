import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, fireEvent, within } from 'storybook/test'
import { welcome, type Preferences } from '../../../insights/src/hedge/preferences'
import { FxSandboxPreview } from './FxSandboxPreview'

function renderLab(initial: Preferences) {
  return () => <FxSandboxPreview initial={initial} />
}

const meta = {
  title: 'Insights/FX Sandbox',
  parameters: { layout: 'fullscreen' },
  render: renderLab({ view: 'advanced', answers: null }),
} satisfies Meta

export default meta
type Story = StoryObj<typeof meta>

export const FirstVisit: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await expect(view.getByRole('heading', { name: 'Which change would hurt you?' })).toBeVisible()
    await expect(view.getByRole('button', { name: /A stronger dollar.*overseas customers/ })).toBeVisible()
    await expect(view.getByRole('button', { name: 'Advanced mode' })).toBeVisible()
  },
}

export const SpendingCurrency: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /A weaker dollar/ }))
    await expect(view.getByRole('combobox', { name: 'More currencies' })).toBeVisible()
  },
}

export const RevenueChoice: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /A stronger dollar/ }))
    await expect(view.getByRole('button', { name: /Keep my dollar price/ })).toBeVisible()
  },
}

export const ChooseExample: Story = {
  render: renderLab({ view: 'quiz', answers: { goal: 'revenue', focus: 'prices' } }),
  play: async ({ canvasElement }) => {
    await expect(within(canvasElement).getByText('Question 3 of 3')).toBeVisible()
  },
}

export const GuidedRevenue: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /A stronger dollar/ }))
    await fireEvent.click(view.getByRole('button', { name: /Offer a discount/ }))
    await fireEvent.click(view.getByRole('button', { name: /Try a currency move/ }))
    await expect(view.getByText(/You charge/)).toHaveTextContent(/1,000 overseas customers.*€100.00 to €103.77.*cut the price to \$106/)
    await expect(view.getByText(/of the discount covered/)).toBeVisible()
    await expect(view.getByRole('heading', { name: /The hedge covers .* of your discount/ })).toBeVisible()
    await expect(view.getByText('Cash to open')).toBeVisible()
    await expect(view.getByText('25×')).toBeVisible()
    await expect(view.getByRole('button', { name: /Stronger USD/ })).toHaveAttribute('aria-pressed', 'true')
    await expect(view.getByRole('button', { name: /€1 = \$1.14/ })).toHaveTextContent('−$')
    await expect(view.getByRole('button', { name: /No change/ })).toHaveTextContent('−$')
    await expect(view.getByRole('heading', { name: 'Cost of the discount' })).toBeVisible()
    await expect(view.getByRole('slider', { name: 'Value of €1 after 30 days' })).toHaveValue('106')
  },
}

export const GuidedSpending: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await expect(view.getByRole('heading', { name: /You recover €.* in buying power/ })).toBeVisible()
    await expect(view.getByRole('button', { name: /Weaker USD.*EUR \+4%/ })).toHaveAttribute('aria-pressed', 'true')
    await expect(view.getByText('25×')).toBeVisible()
    await expect(view.getByRole('button', { name: /Stronger USD.*EUR −4%/ })).toHaveTextContent('−$')
    await expect(view.getByRole('slider', { name: 'Dollar cost of EUR' })).toHaveAttribute(
      'aria-valuetext', expect.stringMatching(/^EUR \+4%, \+\$.* after costs$/))
  },
}

export const GuidedSpendingTradeOff: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    const moves = view.getByRole('group', { name: 'Compare currency moves' })
    const comparison = view.getByRole('heading', { name: /Buying power after/ })
    await expect(moves.getBoundingClientRect().bottom).toBeLessThan(comparison.getBoundingClientRect().top)
    await fireEvent.click(view.getByRole('button', { name: /No change/ }))
    await expect(view.getByText(/The index stayed flat/)).toBeVisible()
    await fireEvent.click(view.getByRole('button', { name: /Stronger USD/ }))
    await expect(view.getByRole('heading', { name: /You keep €.* of the gain/ })).toBeVisible()
    await expect(view.getByRole('slider', { name: 'Dollar cost of EUR' })).toHaveValue('-400')
    await expect(within(moves).getAllByRole('button', { pressed: true })).toHaveLength(1)
  },
}

export const GuidedMarginRisk: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    const chart = view.getByRole('slider', { name: 'Dollar cost of EUR' })
    await fireEvent.change(chart, { target: { value: '1000' } })
    await fireEvent.click(view.getByRole('button', { name: /EUR −10%/ }))
    await expect(chart).toHaveValue('-1000')
    await expect(chart).toHaveAttribute('aria-valuetext', 'EUR −10%, margin risk, payout unknown')
    await expect(view.getByRole('heading', { name: 'You’d need to add margin to keep your position open' })).toBeVisible()
    await expect(view.getByText(/Without extra funds, the hedge may close/)).toBeVisible()
    await expect(view.getByText('With a hedge').nextElementSibling).toHaveTextContent('Unknown')
  },
}

export const GuidedHedgeLoss: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'revenue', focus: 'prices', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    const chart = view.getByRole('slider', { name: 'Value of €1 after 30 days' })
    await fireEvent.change(chart, { target: { value: '113' } })
    await expect(chart).toHaveAttribute('aria-valuetext', expect.stringMatching(/^€1 = \$1.13, −\$.* after costs$/))
    await expect(view.getByRole('button', { name: /€1 = \$1.13/ })).toHaveAttribute('aria-pressed', 'true')
    await expect(view.getByRole('heading', { name: /worse off/ })).toBeVisible()
  },
}

export const GuidedUnchangedRates: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'revenue', focus: 'prices', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /No change/ }))
    await expect(view.getByRole('heading', { name: /worse off/ })).toBeVisible()
    await expect(view.getByRole('slider', { name: 'Value of €1 after 30 days' })).toHaveValue('110')
  },
}

export const UseMyNumbers: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'revenue', focus: 'prices', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'Use my numbers' }))
    await expect(view.getByLabelText('Number of customers')).toHaveFocus()
    await fireEvent.change(view.getByLabelText('Number of customers'), { target: { value: '240' } })
    await fireEvent.change(view.getByLabelText('Price per customer'), { target: { value: '79.95' } })
    await fireEvent.change(view.getByLabelText('Cost per customer'), { target: { value: '16.50' } })
    await expect(view.getByRole('button', { name: 'Apply numbers' })).toBeEnabled()
  },
}

export const PersonalizedSpending: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'Use my numbers' }))
    await fireEvent.change(view.getByLabelText('USD balance'), { target: { value: '25000' } })
    await fireEvent.change(view.getByLabelText('Monthly bills in EUR'), { target: { value: '2450' } })
    await fireEvent.click(view.getByRole('button', { name: 'Apply numbers' }))
    await expect(view.getByText(/You start with/)).toHaveTextContent('You start with $25,000')
    await expect(view.getByText(/At €2,450.00 a month/)).toBeVisible()
    await expect(view.getByRole('button', { name: 'Reset example' })).toBeVisible()
  },
}

export const SpendingFieldFocus: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'Use my numbers' }))
    const balance = view.getByLabelText('USD balance')
    const bills = view.getByLabelText('Monthly bills in EUR')
    await expect(balance).toHaveFocus()
    for (const field of [balance, bills]) {
      field.focus()
      const wrapper = field.closest('.lab-field')!
      await expect(getComputedStyle(field).outlineStyle).toBe('none')
      await expect(getComputedStyle(wrapper).outlineStyle).toBe('solid')
      await expect(getComputedStyle(wrapper).outlineWidth).toBe('2px')
      await expect(getComputedStyle(wrapper).outlineColor).toBe(getComputedStyle(wrapper).borderTopColor)
    }
    await expect(getComputedStyle(balance.closest('.lab-field')!).outlineStyle).toBe('none')
  },
}

export const GuidedDemand: Story = {
  render: renderLab({ view: 'guided', answers: { goal: 'revenue', focus: 'demand', example: 'stress' } }),
  play: async ({ canvasElement }) => {
    await expect(within(canvasElement).getByRole('slider', { name: 'Customers you might lose' })).toHaveValue('8')
  },
}

export const GuidedHistory: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /A weaker dollar/ }))
    await fireEvent.click(view.getByRole('button', { name: /^GBP/ }))
    await fireEvent.click(view.getByRole('button', { name: /Replay the past year/ }))
    const context = view.getByText(/You start with/)
    await expect(context).toHaveTextContent(/\$10,000.*GBP bills.*steepest rise/)
    const comparison = view.getByRole('heading', { name: /Buying power after \d+ days/ })
    await expect(comparison).toHaveFocus()
    await expect(comparison).toHaveAccessibleDescription(/You start with.*GBP bills.*steepest rise/)
    await expect(context.getBoundingClientRect().bottom).toBeLessThan(view.getByText('Without a hedge').getBoundingClientRect().top)
    await expect(comparison).toBeVisible()
    await expect(view.getByText(/GBP bills rose/)).toBeVisible()
    await expect(view.getByText('If rates had stayed flat')).toBeVisible()
  },
}

export const SkipToAdvanced: Story = {
  render: renderLab(welcome),
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: /A stronger dollar/ }))
    await fireEvent.click(view.getByRole('button', { name: 'Advanced mode' }))
    await expect(view.getByRole('button', { name: /Protect revenue/ })).toHaveAttribute('aria-pressed', 'true')
    await expect(view.getByRole('button', { name: 'Resume quiz' })).toBeVisible()
  },
}

export const History: Story = {
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await expect(view.getByRole('slider', { name: 'Inspect historical comparison' })).toBeVisible()
    await expect(view.getByRole('button', { name: /^Replay / })).toBeVisible()
  },
}

export const OffsettingMoves: Story = {
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'Stress test' }))
    await fireEvent.click(view.getByRole('button', { name: 'Offsetting moves' }))
    await fireEvent.click(view.getByText('Adjust currency moves'))
    await expect(view.getByRole('slider', { name: 'EUR shock' })).toHaveValue('500')
    await expect(view.getByRole('slider', { name: 'JPY shock' })).toHaveAttribute('aria-valuetext', expect.stringMatching(/^-/))
  },
}

export const MixedExpenses: Story = {
  play: async ({ canvasElement }) => {
    const view = within(canvasElement)
    const edit = view.queryByRole('button', { name: /Your treasury Edit/ })
    if (edit) await fireEvent.click(edit)
    const add = view.getByRole('button', { name: '+ Add currency' })
    await fireEvent.click(add)
    await fireEvent.change(view.getByLabelText('USD monthly expenses'), { target: { value: '10000' } })
    await fireEvent.click(add)
    await fireEvent.change(view.getByLabelText('Expense currency · JPY'), { target: { value: 'PLN' } })
    await fireEvent.change(view.getByLabelText('PLN monthly expenses'), { target: { value: '60000' } })
    if (edit) await fireEvent.click(view.getByRole('button', { name: 'Show results' }))
    await fireEvent.click(view.getByText('Which risks remain?'))
    await expect(view.getByRole('button', { name: /^PLN / })).toBeVisible()
  },
}

async function openRevenue(canvasElement: HTMLElement) {
  const view = within(canvasElement)
  await fireEvent.click(view.getByRole('button', { name: /Protect revenue/ }))
  await expect(view.getByRole('heading', { name: 'What customers pay' })).toBeVisible()
  return view
}

export const RevenueAtParity: Story = {
  play: async ({ canvasElement }) => {
    const view = await openRevenue(canvasElement)
    await expect(view.getByText('€110.00')).toBeVisible()
    await expect(view.getByText('Hold the price at €100.00')).toBeVisible()
    await fireEvent.click(view.getByText('Compare long USD sizes'))
    await expect(view.getByRole('table', { name: 'Long USD sizes' })).toBeVisible()
  },
}

export const RevenuePricing: Story = {
  play: async ({ canvasElement }) => {
    const view = await openRevenue(canvasElement)
    const loss = view.getByRole('slider', { name: 'Lost renewals at the USD list price' })
    await fireEvent.change(loss, { target: { value: '8' } })
    await expect(view.getByRole('table', { name: 'Pricing strategies' })).toHaveTextContent('$101,200')
    await expect(view.getByText('114 of 1,000')).toBeVisible()
  },
}

export const RevenueOffsettingMoves: Story = {
  play: async ({ canvasElement }) => {
    const view = await openRevenue(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'Offsetting moves' }))
    await expect(view.getByText('0.0% funded')).toBeVisible()
    await expect(view.getByText('Net hedge loss')).toBeVisible()
  },
}

export const RevenueSameEuro: Story = {
  play: async ({ canvasElement }) => {
    const view = await openRevenue(canvasElement)
    await fireEvent.click(view.getByText('Same euro, different outcomes'))
    await fireEvent.click(view.getByRole('button', { name: 'Offset EUR' }))
    await expect(view.getByLabelText('EUR/USD at entry')).toHaveValue('1.1000')
    await expect(view.getByLabelText('EUR/USD at renewal')).toHaveValue('1.0000')
    await expect(view.getByText('Net hedge loss')).toBeVisible()
    await expect(view.getByText('€100.00')).toBeVisible()
  },
}

export const RevenueHistory: Story = {
  play: async ({ canvasElement }) => {
    const view = await openRevenue(canvasElement)
    await fireEvent.click(view.getByRole('button', { name: 'History' }))
    await expect(view.getByRole('button', { name: 'Largest rise' })).toHaveAttribute('aria-pressed', 'true')
    await expect(view.getByRole('combobox', { name: 'Renewal window' })).toBeVisible()
  },
}
