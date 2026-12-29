import type { Meta, StoryObj } from '@storybook/react-vite'
import { useState } from 'react'
import {
  WalletTermsAcceptanceModalView,
  type ReferralPreviewState,
} from '../components/WalletTermsAcceptanceModal'

interface StoryFrameProps {
  initialReferralState: ReferralPreviewState
  initialTermsChecked?: boolean
  initialStorageChecked?: boolean
  phase?: 'idle' | 'signing' | 'saving' | 'disconnecting'
  showSkipReferralLoading?: boolean
  errorMessage?: string | null
  showRetryStatusCheck?: boolean
}

function WalletTermsModalFrame({
  initialReferralState,
  initialTermsChecked = true,
  initialStorageChecked = true,
  phase = 'idle',
  showSkipReferralLoading = false,
  errorMessage = null,
  showRetryStatusCheck = false,
}: StoryFrameProps) {
  const [termsChecked, setTermsChecked] = useState(initialTermsChecked)
  const [storageChecked, setStorageChecked] = useState(initialStorageChecked)
  const [referralState, setReferralState] = useState<ReferralPreviewState>(initialReferralState)

  return (
    <div className="min-h-screen bg-app-bg p-6">
      <WalletTermsAcceptanceModalView
        isOpen
        termsChecked={termsChecked}
        storageChecked={storageChecked}
        phase={phase}
        referralState={referralState}
        showSkipReferralLoading={showSkipReferralLoading}
        errorMessage={errorMessage}
        showRetryStatusCheck={showRetryStatusCheck}
        onTermsCheckedChange={setTermsChecked}
        onStorageCheckedChange={setStorageChecked}
        onRemoveReferral={() => {
          setReferralState({ kind: 'removed' })
        }}
        onAccept={() => undefined}
        onDecline={() => undefined}
        onRetryStatusCheck={() => undefined}
      />
    </div>
  )
}

const meta: Meta<typeof WalletTermsModalFrame> = {
  title: 'Onboarding/Wallet Terms & Referral Modal',
  component: WalletTermsModalFrame,
  parameters: {
    layout: 'fullscreen',
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const ReferredBySilverTrader: Story = {
  name: 'Referred by Silver+ Trader (with Opt-Out)',
  args: {
    initialReferralState: {
      kind: 'ready',
      code: 'K7M3P9Q2',
      preview: {
        code: 'K7M3P9Q2',
        source: 'self_service',
        partnerLabel: null,
        referrerTradingAccount: '0x1111111111111111111111111111111111111111',
        referrerDiscordUsername: 'alpha_trader',
        referrerTier: 'Gold',
      },
    },
  },
}

export const ReferredByPartner: Story = {
  name: 'Referred by Approved Partner Code',
  args: {
    initialReferralState: {
      kind: 'ready',
      code: 'alpha-desk',
      preview: {
        code: 'alpha-desk',
        source: 'partner',
        partnerLabel: 'Alpha Desk',
        referrerTradingAccount: '0x2222222222222222222222222222222222222222',
        referrerDiscordUsername: 'alphadesk_ops',
        referrerTier: null,
      },
    },
  },
}

export const CheckingReferralWithEscapeHatch: Story = {
  name: 'Checking Referral Cookie (Escape Hatch)',
  args: {
    initialReferralState: {
      kind: 'loading',
      code: 'K7M3P9Q2',
    },
    showSkipReferralLoading: true,
  },
}

export const PreviewUnavailableFallback: Story = {
  name: 'Preview Lookup Degraded (Preserves Cookie)',
  args: {
    initialReferralState: {
      kind: 'unavailable',
      code: 'K7M3P9Q2',
    },
  },
}

export const DirectSignupNoReferral: Story = {
  name: 'Direct Signup (No Referral / Removed)',
  args: {
    initialReferralState: {
      kind: 'none',
    },
    initialTermsChecked: false,
    initialStorageChecked: false,
  },
}
