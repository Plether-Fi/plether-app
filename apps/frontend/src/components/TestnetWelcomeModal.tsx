import { PERPS_RELEASE_IS_DEPLOYED, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { useEffect, useRef, useState } from 'react'
import { isAddress } from 'viem'
import { useAccount } from 'wagmi'
import { useLocation, useNavigate } from 'react-router-dom'
import type { TestnetFaucetClaim } from '../api/types'
import { useWalletActions } from '../wallet/useWalletActions'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { isLegalTermsGateBlocking, useLegalTermsGateStore } from '../stores/legalTermsGateStore'
import { useSettingsStore } from '../stores/settingsStore'
import { useSponsoredTransactionsChoicePending } from '../stores/sponsoredTransactionsPromptStore'
import { usePerpsIdentity } from '../perps-aa'
import { useTestnetFunding, type TestnetFundingPhase } from '../hooks/useTestnetFunding'
import { getInsightsTxUrl } from '../utils/insights'
import { Alert, Button, Input, Modal, ModalActions, ModalSection, TransactionHashLink } from './ui'

const MOCK_TOKEN_LABEL = PERPS_SETTLEMENT_TOKEN_LABEL

interface TestnetWelcomeModalViewProps {
  isOpen: boolean
  isWalletConnected: boolean
  isWalletConnectionReady?: boolean
  walletConnectionStatus?: string
  walletAddress: string
  fieldError?: string
  submitError?: string
  recipientError?: string
  claim?: TestnetFaucetClaim | null
  isSubmitting?: boolean
  fundingPhase?: TestnetFundingPhase
  isTradingAccountRecipient?: boolean
  isKernelAccount?: boolean
  onClose: () => void
  onConnectWallet: () => void
  onWalletAddressChange: (address: string) => void
  onRequestFunds: () => void
  onDeposit?: () => void
}

export function TestnetWelcomeModalView({
  isOpen,
  isWalletConnected,
  isWalletConnectionReady = true,
  walletConnectionStatus,
  walletAddress,
  fieldError,
  submitError,
  recipientError,
  claim,
  isSubmitting = false,
  fundingPhase = 'idle',
  isTradingAccountRecipient = false,
  isKernelAccount = false,
  onClose,
  onConnectWallet,
  onWalletAddressChange,
  onRequestFunds,
  onDeposit,
}: TestnetWelcomeModalViewProps) {
  const activeClaim = isWalletConnected ? claim : null
  const isPendingClaim = activeClaim?.status === 'submitted'
  const isCompletedClaim = !!activeClaim && !isPendingClaim
  const isAutomaticFunding = isTradingAccountRecipient && isSubmitting
  const isDeposited = fundingPhase === 'deposited'
  const isDirectFunding = activeClaim?.destination === 'margin'
  const isLegacyFunding = !!activeClaim && !isDirectFunding
  const isDoneFunding = isDeposited || (isCompletedClaim && !isSubmitting)
  const handleCompleteAction = onDeposit ?? onClose
  const isRecipientReady =
    isWalletConnected &&
    (!isTradingAccountRecipient || walletAddress.trim().length > 0) &&
    !recipientError
  const isPreparingRecipient =
    isWalletConnected &&
    isTradingAccountRecipient &&
    !isRecipientReady &&
    !recipientError
  const primaryLabel = isDeposited
    ? 'Start trading'
    : isCompletedClaim && !isSubmitting
      ? 'Deposit'
      : isRecipientReady
        ? fundingPhase === 'waiting' ? `Waiting for ${MOCK_TOKEN_LABEL}`
          : fundingPhase === 'approving' ? 'Preparing margin funding'
          : fundingPhase === 'depositing' ? `Depositing ${MOCK_TOKEN_LABEL}`
          : isPendingClaim ? isDirectFunding ? 'Check funding' : 'Check confirmation' : `Get 100,000 ${MOCK_TOKEN_LABEL}`
        : isWalletConnected
          ? recipientError ? 'Trading Account unavailable' : 'Preparing Trading Account'
          : 'Connect wallet'

  return (
    <Modal
      isOpen={isOpen}
      onClose={onClose}
      title="Welcome to Plether on Sepolia"
      size="lg"
      footer={
        <ModalActions
          secondary={
            isDeposited ? undefined : (
              <Button
                type="button"
                variant="secondary"
                onClick={onClose}
              >
                {activeClaim || isSubmitting ? 'Close' : 'Maybe later'}
              </Button>
            )
          }
          primary={
            <Button
              type="button"
              variant={
                isDoneFunding
                  ? 'primary'
                  : !isWalletConnected
                    ? 'accent'
                    : isRecipientReady
                      ? 'primary'
                      : 'secondary'
              }
              onClick={
                isDoneFunding
                  ? handleCompleteAction
                  : isWalletConnected
                    ? onRequestFunds
                    : onConnectWallet
              }
              isLoading={!isDoneFunding && (isRecipientReady ? isSubmitting : isPreparingRecipient)}
              disabled={
                isDoneFunding
                  ? false
                  : !isWalletConnected
                    ? !isWalletConnectionReady
                    : !isRecipientReady || (!!activeClaim && !isPendingClaim && !submitError)
              }
            >
              {!isWalletConnected && (
                <span aria-hidden="true" className="material-symbols-outlined text-xl">
                  account_balance_wallet
                </span>
              )}
              {/* Keep the label element stable when a translator replaces its text nodes. */}
              <span>{primaryLabel}</span>
            </Button>
          }
        />
      }
    >
      <div className="space-y-4 text-sm leading-6 text-content-secondary sm:space-y-5">
        {!isWalletConnected && walletConnectionStatus ? <p role="status">{walletConnectionStatus}</p> : null}
        <p>Try deposits and trades on Arbitrum Sepolia with test USDG.</p>
        <p>
          {!isWalletConnected
            ? 'Connect your wallet to get 100,000 USDG.'
            : recipientError
              ? 'We could not prepare your Trading Account. Please refresh and try again.'
            : isRecipientReady
              ? isTradingAccountRecipient && !isLegacyFunding
                ? 'Plether will add 100,000 USDG directly to your Margin Account. No wallet approval is needed.'
                : `We will send 100,000 USDG to your ${isTradingAccountRecipient ? 'Trading Account and deposit it into your Margin Account' : 'wallet'}. Confirm in your wallet when prompted.`
              : 'Preparing your Trading Account to receive USDG.'}
        </p>
        <p>
          {isTradingAccountRecipient
            ? 'Plether covers gas for minting and depositing your test USDG. You do not need Arbitrum Sepolia ETH for this funding flow.'
            : 'Plether covers gas to mint your test USDG.'}
        </p>
        <p>Test funds have no real value. Balances and positions may be reset.</p>

        {isRecipientReady ? (
          <Input
            label={isTradingAccountRecipient ? 'Trading Account address' : 'Wallet address'}
            value={walletAddress}
            onChange={(event) => {
              onWalletAddressChange(event.target.value)
            }}
            placeholder="0x..."
            disabled={isTradingAccountRecipient}
            error={fieldError}
            spellCheck={false}
            autoComplete="off"
          />
        ) : null}

        {recipientError ? (
          <Alert variant="error" hideIcon>{recipientError}</Alert>
        ) : null}

        {isRecipientReady && submitError ? (
          <Alert variant="error" hideIcon>{submitError}</Alert>
        ) : null}

        {activeClaim ? (
          isPendingClaim ? (
            <ModalSection className="space-y-2 text-sm text-content-primary">
              <p className="font-semibold">
                {isDirectFunding
                  ? 'Plether is funding your Margin Account.'
                  : 'Faucet transaction submitted. Waiting for Arbitrum Sepolia confirmation.'}
              </p>
              <p className="text-content-secondary">
                {isDirectFunding
                  ? 'Funding continues in the background. No wallet approval is needed. Use Check funding to check its progress.'
                  : 'Use “Check confirmation” to refresh the transaction status.'}
              </p>
              {activeClaim.txHash ? (
                <div className="flex flex-wrap items-center gap-1.5 text-xs text-content-secondary">
                  <span>Transaction:</span>
                  <TransactionHashLink
                    hash={activeClaim.txHash}
                    href={getInsightsTxUrl(activeClaim.txHash)}
                    size="sm"
                    tone="secondary"
                  />
                </div>
              ) : null}
            </ModalSection>
          ) : (
            <Alert
              variant="success"
              hideIcon
              title={
                isDeposited
                  ? `${MOCK_TOKEN_LABEL} deposited into your Margin Account.${isKernelAccount ? '' : ' You are ready to trade.'}`
                  : isDirectFunding
                    ? 'Plether is funding your Margin Account.'
                    : activeClaim.status === 'already_funded'
                      ? `${MOCK_TOKEN_LABEL} is already available for this ${isTradingAccountRecipient ? 'Trading Account' : 'wallet'}.`
                      : activeClaim.status === 'already_claimed'
                        ? `${MOCK_TOKEN_LABEL} was already claimed for this ${isTradingAccountRecipient ? 'Trading Account' : 'wallet'}.`
                        : `${MOCK_TOKEN_LABEL} minted to your ${isTradingAccountRecipient ? 'Trading Account' : 'wallet'}.`
              }
            >
              <div className="space-y-2">
                <p>
                  {isDeposited
                    ? isDirectFunding ? 'Your backend-funded deposit is confirmed.' : 'Your sponsored deposit is confirmed.'
                    : isDirectFunding ? 'Funding continues in the background. No wallet approval is needed. Use Check funding to check its progress.'
                    : isAutomaticFunding
                    ? fundingPhase === 'depositing'
                      ? `Depositing ${MOCK_TOKEN_LABEL} into your Margin Account. Confirm in your wallet if prompted.`
                      : `Waiting for ${MOCK_TOKEN_LABEL} to arrive. Your sponsored deposit will start automatically.`
                    : 'Deposit your USDG into your Margin Account to start trading.'}
                </p>
                {isTradingAccountRecipient ? (
                  <p>
                    {isKernelAccount
                      ? 'If you pay your own gas, add Arbitrum Sepolia ETH to your Trading Account before trading.'
                      : 'Plether covers gas for eligible trades. Wallet transfers need Arbitrum Sepolia ETH for gas.'}
                  </p>
                ) : (
                  <p>
                    You also need some Arbitrum Sepolia ETH to pay transaction fees.{' '}
                    <a
                      href="https://www.alchemy.com/faucets/arbitrum-sepolia"
                      target="_blank"
                      rel="noreferrer"
                      className="group text-positive transition-colors hover:text-positive/90"
                    >
                      <span className="button-underline-label">Get Arbitrum Sepolia ETH from Alchemy.</span>
                    </a>
                  </p>
                )}
                {activeClaim.txHash ? (
                  <div className="flex flex-wrap items-center gap-1.5 text-xs text-content-secondary">
                    <span>Transaction:</span>
                    <TransactionHashLink
                      hash={activeClaim.txHash}
                      href={getInsightsTxUrl(activeClaim.txHash)}
                      size="sm"
                      tone="secondary"
                    />
                  </div>
                ) : null}
              </div>
            </Alert>
          )
        ) : null}
      </div>

    </Modal>
  )
}

export function TestnetWelcomeModal() {
  return PERPS_RELEASE_IS_DEPLOYED ? <LiveTestnetWelcomeModal /> : null
}

function LiveTestnetWelcomeModal() {
  const { connect, ready: walletReady, configured: walletConfigured } = useWalletActions()
  const { address: connectedAddress, isConnected } = useAccount()
  const perpsIdentity = usePerpsIdentity()
  const faucetRecipient = perpsIdentity.isAaManifestConfigured
    ? perpsIdentity.accountAddress
    : connectedAddress
  const location = useLocation()
  const navigate = useNavigate()
  const legalGateBlocking = useLegalTermsGateStore(isLegalTermsGateBlocking)
  const sponsoredChoicePending = useSponsoredTransactionsChoicePending(perpsIdentity.kernelGasPreferenceScope)
  const isLegalRoute = location.pathname === '/terms' || location.pathname === '/privacy' || location.pathname === '/risk'
  const dismissed = useSettingsStore((s) => s.sepoliaWelcomeDismissed)
  const dismiss = useSettingsStore((s) => s.dismissSepoliaWelcome)
  const requestMarginAction = usePerpsUiStore((s) => s.requestMarginAction)
  const [walletAddress, setWalletAddress] = useState(faucetRecipient ?? '')
  const [fieldError, setFieldError] = useState<string | null>(null)
  const previousConnectedAddressRef = useRef<string | undefined>(faucetRecipient)
  const displayedWalletAddress = perpsIdentity.isAaManifestConfigured
    ? faucetRecipient ?? ''
    : walletAddress
  const { claim, phase, error: submitError, requestFunds: fundAccount } = useTestnetFunding(
    displayedWalletAddress, isConnected
  )
  const isSubmitting = phase === 'claiming' || phase === 'approving' || phase === 'waiting' || phase === 'depositing'
  const displayedClaim =
    claim?.address.toLowerCase() === displayedWalletAddress.toLowerCase() ? claim : null
  const recipientError =
    isConnected &&
    perpsIdentity.isAaManifestConfigured &&
    perpsIdentity.status !== 'ready' &&
    perpsIdentity.status !== 'loading' &&
    perpsIdentity.status !== 'disconnected'
      ? perpsIdentity.error?.message ??
        'The Trading Account configuration needs attention before testing can continue.'
      : undefined

  useEffect(() => {
    if (!faucetRecipient) return

    setWalletAddress((currentAddress) => {
      const previousConnectedAddress = previousConnectedAddressRef.current
      const shouldUseConnectedAddress =
        currentAddress.trim().length === 0 ||
        (previousConnectedAddress !== undefined && currentAddress === previousConnectedAddress)

      return shouldUseConnectedAddress ? faucetRecipient : currentAddress
    })
    previousConnectedAddressRef.current = faucetRecipient
  }, [faucetRecipient])

  async function requestFunds() {
    const trimmedAddress = displayedWalletAddress.trim()
    if (!isAddress(trimmedAddress)) {
      setFieldError('Enter a valid wallet address.')
      return
    }
    setFieldError(null)
    await fundAccount(trimmedAddress)
  }

  return (
    <TestnetWelcomeModalView
      isOpen={!dismissed && !isLegalRoute && !legalGateBlocking && !sponsoredChoicePending}
      isWalletConnected={isConnected}
      isWalletConnectionReady={walletReady && walletConfigured}
      walletConnectionStatus={!walletConfigured ? 'Wallet connection is not configured for this deployment.' : !walletReady ? 'Preparing wallet connection…' : undefined}
      onClose={dismiss}
      onConnectWallet={() => {
        setFieldError(null)
        connect()
      }}
      walletAddress={displayedWalletAddress}
      fieldError={fieldError ?? undefined}
      submitError={submitError ?? undefined}
      recipientError={recipientError}
      claim={displayedClaim}
      isSubmitting={isSubmitting}
      fundingPhase={phase}
      isTradingAccountRecipient={perpsIdentity.isAaManifestConfigured}
      isKernelAccount={perpsIdentity.manifest !== null}
      onWalletAddressChange={(nextAddress) => {
        if (perpsIdentity.isAaManifestConfigured) return
        setWalletAddress(nextAddress)
        setFieldError(null)
      }}
      onRequestFunds={() => { void requestFunds() }}
      onDeposit={() => {
        dismiss()
        if (phase !== 'deposited') requestMarginAction('deposit')
        void navigate('/')
      }}
    />
  )
}
