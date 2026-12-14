import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, userEvent, within } from 'storybook/test'
import { Tooltip, InfoTooltip } from '../components/ui'
import { Button } from '../components/ui/Button'
import { DOCS_LINKS } from '../config/docs'

const EXAMPLE_DOCS_LINK = DOCS_LINKS.positionLeverage

const meta: Meta<typeof Tooltip> = {
  title: 'UI/Tooltip',
  component: Tooltip,
  tags: ['autodocs'],
  argTypes: {
    position: {
      control: 'select',
      options: ['top', 'bottom', 'left', 'right'],
    },
  },
  decorators: [
    (Story) => (
      <div className="flex items-center justify-center p-20">
        <Story />
      </div>
    ),
  ],
}

export default meta
type Story = StoryObj<typeof meta>

export const Top: Story = {
  args: {
    content: 'Tooltip on top',
    docsLink: EXAMPLE_DOCS_LINK,
    position: 'top',
    children: <Button>Hover me</Button>,
  },
}

export const Bottom: Story = {
  args: {
    content: 'Tooltip on bottom',
    docsLink: EXAMPLE_DOCS_LINK,
    position: 'bottom',
    children: <Button>Hover me</Button>,
  },
}

export const Left: Story = {
  args: {
    content: 'Tooltip on left',
    docsLink: EXAMPLE_DOCS_LINK,
    position: 'left',
    children: <Button>Hover me</Button>,
  },
}

export const Right: Story = {
  args: {
    content: 'Tooltip on right',
    docsLink: EXAMPLE_DOCS_LINK,
    position: 'right',
    children: <Button>Hover me</Button>,
  },
}

export const WithRichContent: Story = {
  args: {
    content: (
      <div>
        <strong className="text-positive">Pro tip:</strong>
        <br />
        Use leverage responsibly
      </div>
    ),
    docsLink: EXAMPLE_DOCS_LINK,
    position: 'top',
    children: <Button variant="secondary">Hover for tip</Button>,
  },
}

export const InfoTooltipExample: Story = {
  render: () => (
    <div className="flex items-center gap-2">
      <span className="text-content-primary">Health Factor</span>
      <InfoTooltip
        content="Ratio of collateral to debt. Below 1.0 risks liquidation."
        docsLink={EXAMPLE_DOCS_LINK}
      />
    </div>
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const page = within(canvasElement.ownerDocument.body)
    const trigger = canvas.getByLabelText('More information')

    await userEvent.hover(trigger)
    const docsLink = await page.findByRole('link', { name: `Read: ${EXAMPLE_DOCS_LINK.title}` })

    expect(docsLink).toBeVisible()
    expect(docsLink).toHaveAttribute('href', EXAMPLE_DOCS_LINK.href)

    docsLink.addEventListener('click', (event) => {
      event.preventDefault()
    }, { once: true })

    await userEvent.unhover(trigger)
    await userEvent.hover(docsLink)
    await userEvent.click(docsLink)

    expect(page.getByRole('tooltip')).toBeInTheDocument()
  },
}

export const AllPositions: Story = {
  render: () => (
    <div className="grid grid-cols-2 gap-8">
      <Tooltip content="Tooltip anchored above trigger." title="Top placement" position="top" docsLink={EXAMPLE_DOCS_LINK}>
        <Button variant="secondary">Top</Button>
      </Tooltip>
      <Tooltip content="Tooltip anchored below trigger." title="Bottom placement" position="bottom" docsLink={EXAMPLE_DOCS_LINK}>
        <Button variant="secondary">Bottom</Button>
      </Tooltip>
      <Tooltip content="Tooltip anchored left of trigger." title="Left placement" position="left" docsLink={EXAMPLE_DOCS_LINK}>
        <Button variant="secondary">Left</Button>
      </Tooltip>
      <Tooltip content="Tooltip anchored right of trigger." title="Right placement" position="right" docsLink={EXAMPLE_DOCS_LINK}>
        <Button variant="secondary">Right</Button>
      </Tooltip>
    </div>
  ),
}

export const TradingMetricsShowcase: Story = {
  render: () => (
    <div className="w-[360px] space-y-3 border border-brand-border/30 bg-surface-panel p-5">
      <p className="text-[11px] font-semibold uppercase tracking-[0.14em] text-content-secondary">
        Hover across metrics (warm group)
      </p>
      <div className="space-y-2.5 text-sm">
        <div className="flex items-center justify-between gap-3">
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            Position leverage
            <InfoTooltip
              title="Position leverage"
              ariaLabel="Position leverage info"
              content="Notional exposure divided by position margin. Higher leverage amplifies both gains and liquidation risk."
              docsLink={DOCS_LINKS.positionLeverage}
            />
          </span>
          <span className="font-semibold tabular-nums text-content-primary">24.5x</span>
        </div>
        <div className="flex items-center justify-between gap-3">
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            Estimated liquidation
            <InfoTooltip
              title="Liquidation price"
              ariaLabel="Liquidation price info"
              content="Approximate index price where remaining position equity reaches the maintenance margin threshold."
              docsLink={DOCS_LINKS.liquidationPrice}
            />
          </span>
          <span className="font-semibold tabular-nums text-brand-peach">1.0124</span>
        </div>
        <div className="flex items-center justify-between gap-3">
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            Cost of carry
            <InfoTooltip
              title="Cost of carry"
              ariaLabel="Cost of carry info"
              content="Continuous funding rate accrued on open directional exposure relative to pool imbalance."
              docsLink={DOCS_LINKS.marketCostOfCarry}
            />
          </span>
          <span className="font-semibold tabular-nums text-positive">+4.12% APR</span>
        </div>
        <div className="flex items-center justify-between gap-3">
          <span className="inline-flex items-center gap-1.5 text-content-secondary">
            Virtual price impact
            <InfoTooltip
              title="Virtual price impact"
              ariaLabel="Virtual price impact info"
              content="Execution spread reflecting how much this order shifts net directional skew against the LP pool."
              docsLink={DOCS_LINKS.virtualPriceImpact}
            />
          </span>
          <span className="font-semibold tabular-nums text-content-primary">0.08%</span>
        </div>
      </div>
    </div>
  ),
}
