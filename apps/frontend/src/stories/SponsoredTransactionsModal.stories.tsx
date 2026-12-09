import type { Meta, StoryObj } from '@storybook/react-vite'
import { SponsoredTransactionsModalView } from '../components/SponsoredTransactionsModal'

const meta: Meta<typeof SponsoredTransactionsModalView> = {
  title: 'Onboarding/Sponsored Transactions Modal',
  component: SponsoredTransactionsModalView,
  parameters: {
    layout: 'fullscreen',
  },
  args: {
    isOpen: true,
    onConfirm: () => {},
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const Default: Story = {
  render: (args) => (
    <div className="min-h-screen bg-app-bg p-6">
      <SponsoredTransactionsModalView {...args} />
    </div>
  ),
}
