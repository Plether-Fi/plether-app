import type { Meta, StoryObj } from '@storybook/react-vite'
import { TransactionHashLink } from '../components/ui'

const COMMIT_TX = '0x6de09f4a81b2c3d4e5f60718293a4b5c6d7e8f901234567890abcdef1234dfd5'
const REVEAL_TX = '0x92f7f20a3a8eb3b1234567890abcdef1234567890abcdef1234567890abcedf4'

const meta: Meta<typeof TransactionHashLink> = {
  title: 'UI/TransactionHashLink',
  component: TransactionHashLink,
  tags: ['autodocs'],
  parameters: {
    layout: 'centered',
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const SizesAndTones: Story = {
  render: () => (
    <div className="space-y-4 border border-brand-border/30 bg-surface-panel p-6 text-sm">
      <div className="flex items-center justify-between gap-8">
        <span className="text-content-secondary">History table (xs / secondary)</span>
        <TransactionHashLink hash={REVEAL_TX} size="xs" tone="secondary" />
      </div>
      <div className="flex items-center justify-between gap-8">
        <span className="text-content-secondary">Card / Notice (sm / secondary)</span>
        <TransactionHashLink hash={COMMIT_TX} size="sm" tone="secondary" />
      </div>
      <div className="flex items-center justify-between gap-8">
        <span className="text-content-secondary">Confirmation modal (md / primary)</span>
        <TransactionHashLink hash={COMMIT_TX} size="md" tone="primary" />
      </div>
    </div>
  ),
}
