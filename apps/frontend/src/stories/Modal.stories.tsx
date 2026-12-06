import { useState } from 'react'
import type { Meta, StoryObj } from '@storybook/react-vite'
import {
  Alert,
  Button,
  Input,
  Modal,
  ModalActions,
  ModalDisclosure,
  ModalSection,
  ModalStatusCard,
  ModalStepList,
  ModalStepper,
  type ModalSize,
} from '../components/ui'

const meta: Meta<typeof Modal> = {
  title: 'UI/Modal',
  component: Modal,
  tags: ['autodocs'],
  argTypes: {
    size: {
      control: 'select',
      options: ['sm', 'md', 'lg', 'xl', '2xl'],
    },
    isOpen: { control: 'boolean' },
    dismissible: { control: 'boolean' },
    busy: { control: 'boolean' },
  },
  decorators: [
    (Story) => (
      <div style={{ minHeight: '420px' }}>
        <Story />
      </div>
    ),
  ],
}

export default meta
type Story = StoryObj<typeof meta>

function ModalWithTrigger({
  size,
  title,
  subtitle,
}: {
  size?: ModalSize
  title?: string
  subtitle?: string
}) {
  const [isOpen, setIsOpen] = useState(false)
  return (
    <>
      <Button variant="accent" onClick={() => setIsOpen(true)}>Open modal</Button>
      <Modal
        isOpen={isOpen}
        onClose={() => setIsOpen(false)}
        title={title}
        subtitle={subtitle}
        size={size}
        footer={
          <ModalActions
            secondary={<Button variant="secondary" onClick={() => setIsOpen(false)}>Cancel</Button>}
            primary={<Button variant="accent" onClick={() => setIsOpen(false)}>Confirm</Button>}
          />
        }
      >
        <p className="text-sm leading-6 text-content-secondary">
          Standard Plether modal shell. Press Escape, click the backdrop, or use the close button to dismiss.
        </p>
      </Modal>
    </>
  )
}

export const Default: Story = {
  render: () => <ModalWithTrigger title="Confirm action" subtitle="Standard medium dialog (448px)" />,
}

export const Small: Story = {
  render: () => <ModalWithTrigger size="sm" title="Small modal" subtitle="Compact alert or picker (384px)" />,
}

export const Large: Story = {
  render: () => <ModalWithTrigger size="lg" title="Large modal" subtitle="Review or multi-step flow (512px)" />,
}

export const ExtraLarge: Story = {
  render: () => <ModalWithTrigger size="xl" title="Extra large modal" subtitle="Dense data inspection (768px)" />,
}

export const WidePreview: Story = {
  render: () => <ModalWithTrigger size="2xl" title="Wide preview modal" subtitle="Media and export preview (896px)" />,
}

export const FormAndConfirmation: Story = {
  args: {
    isOpen: true,
    onClose: () => {},
    title: 'Deposit margin',
    size: 'md',
    footer: (
      <ModalActions
        secondary={<Button variant="secondary">Cancel</Button>}
        primary={<Button variant="accent">Deposit margin</Button>}
      />
    ),
    children: (
      <div className="space-y-4 sm:space-y-5">
        <p className="text-sm leading-6 text-content-secondary">
          Deposit USDG into your Margin Account to increase available buying power.
        </p>
        <Input label="Amount" placeholder="0.00" autoFocus />
        <ModalSection title="Account summary">
          <dl className="space-y-2 text-sm">
            <div className="flex justify-between gap-4">
              <dt className="text-content-secondary">Available to deposit</dt>
              <dd className="font-semibold tabular-nums text-content-primary">2,500.00 USDG</dd>
            </div>
            <div className="flex justify-between gap-4">
              <dt className="text-content-secondary">Network gas</dt>
              <dd className="font-semibold text-positive">Sponsored by Plether</dd>
            </div>
          </dl>
        </ModalSection>
        <ModalDisclosure summary="Execution details">
          <p className="text-xs leading-5 text-content-secondary">
            Deposits credit free margin immediately once confirmed onchain.
          </p>
        </ModalDisclosure>
      </div>
    ),
  },
}

export const MandatoryGate: Story = {
  args: {
    isOpen: true,
    onClose: () => {},
    title: 'Terms of Service, Privacy Policy, and Risk Disclosure',
    subtitle: 'To proceed, review and accept the following:',
    size: 'lg',
    dismissible: false,
    footer: (
      <ModalActions
        secondary={<Button variant="secondary">Decline</Button>}
        primary={<Button variant="primary" disabled>Accept</Button>}
      />
    ),
    children: (
      <div className="space-y-4">
        <p className="text-sm leading-6 text-content-secondary">
          Non-dismissible gate dialogs hide the close icon and disable Escape and backdrop dismissal until an explicit decision is made.
        </p>
        <Alert variant="warning" hideIcon>
          Signature required to continue using Plether with this wallet.
        </Alert>
      </div>
    ),
  },
}

export const MultiStepLifecycle: Story = {
  args: {
    isOpen: true,
    onClose: () => {},
    ariaLabel: 'Confirm in your wallet',
    size: 'lg',
    busy: true,
    headerContent: (
      <ModalStepper
        steps={[
          { id: 'review', label: 'Review' },
          { id: 'wallet', label: 'Wallet' },
          { id: 'done', label: 'Submitted' },
        ]}
        currentStepId="wallet"
      />
    ),
    children: (
      <div className="space-y-4 sm:space-y-5">
        <ModalStatusCard
          tone="pending"
          title="Confirm in your wallet"
          description="Keep this window open while your transaction is signed and confirmed onchain."
        />
        <ModalStepList
          steps={[
            { label: 'Approve USDG', status: 'completed' },
            { label: 'Submit deposit request', detail: 'Confirm this transaction in your wallet', status: 'in_progress' },
            { label: 'Wait for confirmation', status: 'pending' },
          ]}
        />
      </div>
    ),
  },
}

export const ScrollableContent: Story = {
  args: {
    isOpen: true,
    onClose: () => {},
    title: 'Review order',
    size: 'md',
    footer: (
      <ModalActions
        secondary={<Button variant="secondary">Cancel</Button>}
        primary={<Button variant="primary">Confirm order</Button>}
      />
    ),
    children: (
      <div className="space-y-4 text-sm text-content-secondary">
        {Array.from({ length: 20 }, (_, index) => (
          <p key={index}>Order detail {index + 1}. Scroll to review the full order; the sticky header and action footer remain anchored.</p>
        ))}
      </div>
    ),
  },
}
