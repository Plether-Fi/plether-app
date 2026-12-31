import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, fireEvent, within } from 'storybook/test'
import type { InsightsTheme } from '../../../insights/src/theme'
import { welcome, type Preferences } from '../../../insights/src/hedge/preferences'
import { FxSandboxPreview } from './FxSandboxPreview'

const examples = {
  'Long USD': { view: 'guided', answers: { goal: 'revenue', focus: 'prices', example: 'stress' } },
  'Short USD': { view: 'guided', answers: { goal: 'expenses', focus: 'EUR', example: 'stress' } },
  'Customer loss': { view: 'guided', answers: { goal: 'revenue', focus: 'demand', example: 'stress' } },
  'Historical replay': { view: 'guided', answers: { goal: 'expenses', focus: 'GBP', example: 'history' } },
  Quiz: welcome,
  Advanced: { view: 'advanced', answers: null },
} satisfies Record<string, Preferences>

interface Study {
  theme: InsightsTheme
  example: keyof typeof examples
}

function Preview({ theme, example }: Study) {
  return <FxSandboxPreview key={example} initial={examples[example]} theme={theme} />
}

const meta = {
  title: 'Insights/FX Sandbox designs',
  component: Preview,
  parameters: { layout: 'fullscreen' },
  args: { example: 'Long USD' },
  argTypes: {
    theme: { table: { disable: true } },
    example: { control: 'select', options: Object.keys(examples) },
  },
} satisfies Meta<typeof Preview>
export default meta
type Story = StoryObj<typeof meta>

const checkTheme: Story['play'] = async ({ canvasElement, args }) => {
  const view = within(canvasElement)
  const header = within(view.getByRole('banner'))
  const name = args.theme === 'ivory' ? 'Switch to Plum theme' : 'Switch to Ivory theme'
  const menu = header.getByRole('button', { name: /^(Settings|Open navigation menu)$/ })
  await expect(header.queryByRole('button', { name })).not.toBeInTheDocument()
  await expect(menu.getBoundingClientRect().left).toBeGreaterThan(header.getByRole('search').getBoundingClientRect().right)
  await fireEvent.click(menu)
  const toggle = header.getByRole('button', { name })
  await expect(toggle).toBeVisible()
  await expect(view.getAllByRole('button', { name: /Switch to .* theme/ })).toHaveLength(1)
  await fireEvent.click(menu)
  if (args.example === 'Advanced') return
  await expect(view.getByRole('button', { name: 'Advanced mode' })).toBeVisible()
  if (args.example === 'Quiz') return
  const comparison = view.getByText('Without a hedge')
  const outcome = view.getByRole('status', { name: 'Hedge result' })
  await expect(comparison.getBoundingClientRect().top).toBeLessThan(outcome.getBoundingClientRect().top)
  const marker = getComputedStyle(comparison.closest('dl')!, '::after')
  const diameter = Number.parseFloat(marker.width)
  await expect(diameter).toBeGreaterThan(0)
  await expect(marker.height).toBe(marker.width)
  // Chromium resolves the full-radius token to pixels and clamps it when painting.
  const radius = marker.borderRadius
  const radiusPx = radius.endsWith('%')
    ? Number(radius.slice(0, -1)) * diameter / 100
    : Number(radius.replace(/px$/, ''))
  await expect(radiusPx).toBeGreaterThanOrEqual(diameter / 2)
  await expect(view.getByText('With a hedge')).toBeVisible()
  await expect(view.getByRole('button', { name: 'Use my numbers' })).toHaveStyle({ borderRadius: '0px' })
}

export const Plum: Story = {
  args: { theme: 'plum' },
  play: checkTheme,
}

export const Ivory: Story = {
  args: { theme: 'ivory' },
  play: checkTheme,
}

export const SwitchThemes: Story = {
  args: { theme: 'plum', example: 'Short USD' },
  play: async ({ canvasElement, args }) => {
    if (args.example !== 'Short USD') return
    const view = within(canvasElement)
    const slider = view.getByRole('slider', { name: 'Dollar cost of EUR' })
    await fireEvent.change(slider, { target: { value: '700' } })
    const header = within(view.getByRole('banner'))
    const menu = header.getByRole('button', { name: /^(Settings|Open navigation menu)$/ })
    await fireEvent.click(menu)
    const toggle = header.getByRole('button', { name: 'Switch to Ivory theme' })
    await fireEvent.click(toggle)
    await expect(toggle).toHaveAccessibleName('Switch to Plum theme')
    await fireEvent.click(menu)
    await expect(view.getByRole('slider', { name: 'Dollar cost of EUR' })).toHaveValue('700')
    await expect(view.getByRole('button', { name: /EUR \+7%/ })).toHaveAttribute('aria-pressed', 'true')
  },
}
