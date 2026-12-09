import { useCallback, useEffect, type ReactNode } from 'react'
import { useLocation } from 'react-router-dom'
import { useAccount } from 'wagmi'
import { trackPerpsButtonClicked } from '../analytics/perps'
import { normalizeTermsWalletAddress } from '../legal/termsAcceptance'
import { usePerpsIdentity } from '../perps-aa'
import {
  gasPaymentPreferenceScopeKey,
  writeGasPaymentPreference,
  type GasPaymentMode,
} from '../perps-aa/gasPaymentPreference'
import { useLegalTermsGateStore } from '../stores/legalTermsGateStore'
import {
  useSponsoredTransactionsChoicePending,
  useSponsoredTransactionsPromptStore,
} from '../stores/sponsoredTransactionsPromptStore'
import { Badge, Modal, SponsorshipIcon } from './ui'

const LEGAL_PATHS = new Set(['/terms', '/privacy', '/risk'])

interface SponsoredOption {
  mode: GasPaymentMode
  label: string
  recommended?: boolean
  description: string
  icon: ReactNode
}

const SPONSORED_OPTIONS: readonly SponsoredOption[] = [
  {
    mode: 'sponsored',
    label: 'Enable',
    recommended: true,
    description:
      'Plether covers network gas for eligible Trading Account transactions, so you can deposit and trade without holding ETH for gas.',
    icon: <SponsorshipIcon enabled className="h-5 w-5" />,
  },
  {
    mode: 'eth',
    label: 'Disable',
    description:
      'Pay network gas yourself in ETH from your connected wallet when confirming Trading Account transactions.',
    icon: <SponsorshipIcon enabled={false} className="h-5 w-5" />,
  },
]

export interface SponsoredTransactionsModalViewProps {
  isOpen: boolean
  onConfirm: (mode: GasPaymentMode) => void
}

export function SponsoredTransactionsModalView({
  isOpen,
  onConfirm,
}: SponsoredTransactionsModalViewProps) {
  return (
    <Modal
      isOpen={isOpen}
      onClose={() => { /* User chooses Enable or Disable before continuing. */ }}
      title="Would you like to enable sponsored transactions?"
      subtitle="Choose how network gas is paid for your Trading Account. You can change this anytime in Trading Account activity."
      size="lg"
      dismissible={false}
      analyticsId="sponsored_transactions_choice"
    >
      <div className="space-y-3">
        {SPONSORED_OPTIONS.map((option) => {
          const isRecommended = option.recommended === true

          return (
            <button
              key={option.mode}
              type="button"
              onClick={() => { onConfirm(option.mode) }}
              className="group flex w-full items-center gap-3.5 border border-brand-border/35 bg-app-bg p-4 text-left transition-colors hover:border-brand-peach/70 hover:bg-surface-panel/70 focus-visible:outline focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-brand-orange"
            >
              <span className="flex h-10 w-10 shrink-0 items-center justify-center border border-brand-border/30 bg-surface-panel text-content-secondary transition-colors group-hover:border-brand-peach/45 group-hover:text-brand-peach">
                {option.icon}
              </span>

              <span className="min-w-0 flex-1">
                <span className="flex flex-wrap items-center gap-2">
                  <span className="text-sm font-semibold text-content-primary">
                    {option.label}
                  </span>
                  {isRecommended ? (
                    <Badge variant="success" size="sm">
                      Recommended
                    </Badge>
                  ) : null}
                </span>
                <span className="mt-1 block text-xs leading-5 text-content-secondary">
                  {option.description}
                </span>
              </span>

              <span
                aria-hidden="true"
                className="material-symbols-outlined shrink-0 !text-[20px] !leading-none text-content-secondary transition-transform group-hover:translate-x-0.5 group-hover:text-brand-peach"
              >
                chevron_right
              </span>
            </button>
          )
        })}
      </div>
    </Modal>
  )
}

export function SponsoredTransactionsModal() {
  const location = useLocation()
  const { address, isConnected } = useAccount()
  const perpsIdentity = usePerpsIdentity()
  const legalStatus = useLegalTermsGateStore((s) => s.status)
  const legalActiveWallet = useLegalTermsGateStore((s) => s.activeWallet)
  const setPromptOpen = useSponsoredTransactionsPromptStore((s) => s.setOpen)
  const markScopeSessionResolved = useSponsoredTransactionsPromptStore((s) => s.markScopeSessionResolved)

  const preferenceScope = perpsIdentity.kernelGasPreferenceScope
  const choicePending = useSponsoredTransactionsChoicePending(preferenceScope)
  const normalizedWallet = isConnected && address ? normalizeTermsWalletAddress(address) : null
  const isLegalRoute = LEGAL_PATHS.has(location.pathname)
  const termsAcceptedForWallet =
    normalizedWallet !== null &&
    legalStatus === 'accepted' &&
    legalActiveWallet === normalizedWallet

  const isOpen =
    !isLegalRoute &&
    termsAcceptedForWallet &&
    preferenceScope !== undefined &&
    choicePending

  useEffect(() => {
    setPromptOpen(isOpen)
    return () => {
      setPromptOpen(false)
    }
  }, [isOpen, setPromptOpen])

  const handleConfirm = useCallback(
    (mode: GasPaymentMode) => {
      if (!preferenceScope) return
      const saved = writeGasPaymentPreference(preferenceScope, mode)
      if (!saved) {
        markScopeSessionResolved(gasPaymentPreferenceScopeKey(preferenceScope))
      }
      trackPerpsButtonClicked('onboarding_sponsored_transactions_choice', {
        account_mode: 'kernel',
        gas_payment_mode: mode,
      })
    },
    [markScopeSessionResolved, preferenceScope],
  )

  if (!preferenceScope) {
    return null
  }

  return (
    <SponsoredTransactionsModalView
      key={gasPaymentPreferenceScopeKey(preferenceScope)}
      isOpen={isOpen}
      onConfirm={handleConfirm}
    />
  )
}
