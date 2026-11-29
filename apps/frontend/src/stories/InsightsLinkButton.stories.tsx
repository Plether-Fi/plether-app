import type { Meta, StoryObj } from '@storybook/react-vite'
import { InsightsLinkButton } from '../components/ui'
import {
  getInsightsProtocolContractUrl,
  getInsightsSponsoredOperationUrl,
  getInsightsTxUrl,
} from '../utils/insights'

const meta: Meta<typeof InsightsLinkButton> = {
  title: 'UI/InsightsLinkButton',
  component: InsightsLinkButton,
  tags: ['autodocs'],
  parameters: {
    layout: 'centered',
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const SizesAndVariants: Story = {
  render: () => (
    <div className="flex flex-wrap items-center gap-3 border border-brand-border/30 bg-surface-panel p-6">
      <InsightsLinkButton
        href={getInsightsSponsoredOperationUrl(`0x${'33'.repeat(32)}`)}
        size="xs"
        ariaLabel="Open UserOperation on Plether Insights"
      />
      <InsightsLinkButton
        href={getInsightsTxUrl(`0x${'44'.repeat(32)}`)}
        size="sm"
        ariaLabel="Open transaction on Plether Insights"
      />
      <InsightsLinkButton
        href={getInsightsTxUrl(`0x${'44'.repeat(32)}`)}
        size="md"
      >
        View transaction
      </InsightsLinkButton>
      <InsightsLinkButton
        href={getInsightsProtocolContractUrl('0x5dc42ba5a1e8dd3e1b6868d10f66a9bf8fb5b83d')}
        size="sm"
      >
        0x5dc4…b83d
      </InsightsLinkButton>
    </div>
  ),
}
