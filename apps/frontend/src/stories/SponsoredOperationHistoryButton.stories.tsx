import { useEffect, useLayoutEffect, useMemo, type ReactNode } from 'react'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createConfig, WagmiProvider } from 'wagmi'
import { arbitrumSepolia, mainnet, sepolia } from 'wagmi/chains'
import { custom } from 'viem'
import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, userEvent, waitFor, within } from 'storybook/test'
import type { Address, Hex } from 'viem'
import { SponsoredOperationHistoryButton } from '../components/SponsoredOperationActivity'
import { PerpsTradeTicket } from '../components/PerpsTradeTicket'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { SPONSORED_OPERATION_STORAGE_NAME } from '../perps-aa/operationStore'
import { anvil } from '../config/wagmi'
import { PerpsAaRuntimeContext, type PerpsAaSmartAccountRuntime, type SimplePerpsAaSmartAccountRuntime } from '../perps-aa/runtimeContext'
import type { PerpsAaDeploymentManifestV2 } from '../perps-aa/manifest'
import type { PreparationStatusV1 } from '../perps-aa/preparedOperation'
import { registerOperationRecoveryCheck } from '../perps-aa/requestOperationRecovery'
import { PreparationRecoveryError } from '../perps-aa/walletRecovery'
import {
  PerpsIdentityContext,
  isSponsoredOperationTerminal,
  type PerpsAaDeploymentManifest,
  type PerpsIdentityContextValue,
  type SponsoredOperation,
  type SponsoredOperationStatus,
  useSponsoredOperationStore,
} from '../perps-aa'

const OWNER_ADDRESS =
  '0x1111111111111111111111111111111111111111' as Address
const ACCOUNT_ADDRESS =
  '0x2222222222222222222222222222222222222222' as Address
const NOW = Date.UTC(2026, 6, 16, 15, 30)

const MANIFEST: PerpsAaDeploymentManifest = {
  version: 'perps-aa-arbitrum-sepolia-v2',
    orderInterfaceVersion: 3,
  chainId: 421614,
  entryPoint: '0x4337084D9E255Ff0702461CF8895CE9E3b5Ff108',
  entryPointVersion: '0.8',
  pimlicoRpcUrl: '/api/perps/v1/aa/pimlico',
  smartAccountMode: 'simple',
  smartAccountVersion: 'permissionless-simple-v0.8',
  smartAccountIndex: '0',
  smartAccountFactory: '0x13E9ed32155810FDbd067D4522C492D6f68E5944',
  settlementToken: '0x4b44312d1f94d3d79a36a875691d768dd6c0575f',
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null,
  settlementTokenEip712Version: null,
  marginClearinghouse: '0xe91f82bd0e1a3ebc78ee0d7c9c745029c2d324c7',
  cfdEngine: '0x55e5d20ebc41234584fe0ba3c6ddcf71b3cbb2cb',
  orderRouter: '0x9b9ddc783780a14e4930dbbcd94d6356a82725e8',
  orderLifecycleBook: '0x519f57a34fb440c42bfd2d8328d2f80349af3872',
  policyEvaluator: '0xf550cada6b7d477b23069c8b4f254d19088f28c8',
  positionProtectionBook: '0xa7e2132ff262ac97cdeaeeb158f0ee5c8c30e312',
  userOperationExplorerUrlTemplate:
    'https://arbitrum-sepolia.blockscout.com/op/{userOperationHash}',
  transactionExplorerUrlTemplate:
    'https://arbitrum-sepolia.blockscout.com/tx/{transactionHash}',
  testnetFaucet: null,
  sponsorshipEnabled: true,
}

const IDENTITY: PerpsIdentityContextValue = {
  status: 'ready',
  ownerAddress: OWNER_ADDRESS,
  accountAddress: ACCOUNT_ADDRESS,
  chainId: MANIFEST.chainId,
  isAaManifestConfigured: true,
  sponsorshipEnabled: true,
  manifest: MANIFEST,
  identity: null,
  proposedIdentity: null,
  changedIdentityFields: [],
  error: null,
  confirmIdentityAfterContinuityCheck: () => false,
  reloadIdentity: () => undefined,
}

function hash(byte: string): Hex {
  return `0x${byte.repeat(64)}` as Hex
}

function operation(input: {
  id: string
  action: SponsoredOperation['action']
  status: SponsoredOperationStatus
  minutesAgo: number
  userOperationHash?: Hex
  includedTransactionHash?: Hex
  transactionHash?: Hex
  reason?: SponsoredOperation['reason']
  retryable?: boolean
}): SponsoredOperation {
  const timestamp = NOW - input.minutesAgo * 60_000
  return {
    id: input.id,
    ownerAddress: OWNER_ADDRESS,
    accountAddress: ACCOUNT_ADDRESS,
    chainId: MANIFEST.chainId,
    accountMode: MANIFEST.smartAccountMode,
    manifestVersion: MANIFEST.version,
    action: input.action,
    lane: 'default',
    status: input.status,
    sponsorshipAccepted:
      input.status !== 'building' && input.status !== 'failed',
    userOperationHash: input.userOperationHash,
    includedTransactionHash: input.includedTransactionHash,
    inclusionObservedAt:
      input.includedTransactionHash === undefined ? undefined : timestamp,
    inclusionEvidenceRevision:
      input.includedTransactionHash === undefined ? undefined : 1,
    transactionHash: input.transactionHash,
    transactionHashVerified:
      input.transactionHash === undefined ? undefined : true,
    reason: input.reason,
    retryable: input.retryable,
    retryCount: 0,
    createdAt: timestamp - 5_000,
    updatedAt: timestamp,
    statusTimestamps: {
      [input.status]: timestamp,
    },
  }
}

const confirmedOperations = [
  operation({
    id: 'deposit-confirmed',
    action: 'deposit',
    status: 'confirmed',
    minutesAgo: 12,
    userOperationHash: hash('1'),
    transactionHash: hash('2'),
  }),
  operation({
    id: 'order-confirmed',
    action: 'place-order',
    status: 'confirmed',
    minutesAgo: 4,
    userOperationHash: hash('3'),
    transactionHash: hash('4'),
  }),
]

const pendingOperations = [
  operation({
    id: 'order-pending',
    action: 'place-order',
    status: 'confirming',
    minutesAgo: 1,
    userOperationHash: hash('5'),
  }),
]

const includedOperations = [
  operation({
    id: 'order-included',
    action: 'place-order',
    status: 'confirming',
    minutesAgo: 1,
    userOperationHash: hash('7'),
    includedTransactionHash: hash('8'),
  }),
]

const successFeedbackOperations = [
  operation({
    id: 'deposit-success-feedback',
    action: 'deposit',
    status: 'confirming',
    minutesAgo: 0,
    userOperationHash: hash('6'),
  }),
]

const failedOperations = [
  operation({
    id: 'withdraw-failed',
    action: 'withdraw',
    status: 'failed',
    minutesAgo: 3,
    reason: 'POLICY_DENIED',
    retryable: false,
  }),
]

const mixedOperations = [
  ...confirmedOperations,
  ...pendingOperations,
  ...includedOperations,
  ...failedOperations,
]

function operationStorageEntries() {
  return Array.from({ length: localStorage.length }, (_, index) => localStorage.key(index))
    .filter((key): key is string => key !== null && (
      key === SPONSORED_OPERATION_STORAGE_NAME || key.startsWith(`${SPONSORED_OPERATION_STORAGE_NAME}:`)
    ))
    .map(key => [key, localStorage.getItem(key)!] as const)
}

function clearOperationStorage() {
  for (const [key] of operationStorageEntries()) localStorage.removeItem(key)
}

function WalletHeaderPreview({
  operations,
  confirmOperationId,
  runtime,
  children,
}: {
  operations: SponsoredOperation[]
  confirmOperationId?: string
  runtime?: PerpsAaSmartAccountRuntime
  children?: ReactNode
}) {
  useLayoutEffect(() => {
    const previousOperations =
      useSponsoredOperationStore.getState().operations
    const previousActiveLanes =
      useSponsoredOperationStore.getState().activeLanes
    const previousActivityRequest = usePerpsUiStore.getState().activityRequest
    const previousStorage = operationStorageEntries()
    // Recovery deliberately rehydrates durable per-operation journals. Give
    // each preview its own journal as well as its in-memory fixture, otherwise
    // a saved deposit from an earlier story can reappear during order recovery.
    clearOperationStorage()
    usePerpsUiStore.setState({ activityRequest: null })
    const activeOperation = operations
      .filter((operation) => !isSponsoredOperationTerminal(operation.status))
      .sort((left, right) => right.updatedAt - left.updatedAt)
      .at(0)

    useSponsoredOperationStore.setState({
      operations,
      activeLanes: activeOperation
        ? {
            [`${activeOperation.accountAddress.toLowerCase()}:${activeOperation.lane}`]:
              activeOperation.id,
          }
        : {},
    })

    const confirmationTimeoutId = confirmOperationId
      ? window.setTimeout(() => {
          useSponsoredOperationStore
            .getState()
            .transition(confirmOperationId, 'confirmed')
        }, 900)
      : null

    return () => {
      if (confirmationTimeoutId !== null) {
        window.clearTimeout(confirmationTimeoutId)
      }
      clearOperationStorage()
      useSponsoredOperationStore.setState({
        operations: previousOperations,
        activeLanes: previousActiveLanes,
      })
      clearOperationStorage()
      for (const [key, value] of previousStorage) localStorage.setItem(key, value)
      usePerpsUiStore.setState({ activityRequest: previousActivityRequest })
    }
  }, [confirmOperationId, operations])

  return (
    <PerpsAaRuntimeContext value={runtime}>
    <PerpsIdentityContext.Provider value={IDENTITY}>
      <div className="min-h-40 bg-app-bg p-8">
        <div className="ml-auto flex w-fit items-center gap-4 border border-brand-border/30 bg-surface-panel p-4">
          <span className="border border-warning/30 bg-warning-bg px-2 py-0.5 text-xs font-medium text-warning">
            Arbitrum Sepolia
          </span>
          <SponsoredOperationHistoryButton />
          <button
            type="button"
            className="flex items-center gap-2 border border-[#FF572D] bg-[#FF572D] px-4 py-2 text-[#FFF5F9]"
          >
            <span className="h-2 w-2 rounded-full bg-positive" />
            <span className="text-sm font-medium">0x1111...1111</span>
          </button>
        </div>
        {children}
      </div>
    </PerpsIdentityContext.Provider>
    </PerpsAaRuntimeContext>
  )
}

const meta: Meta<typeof SponsoredOperationHistoryButton> = {
  title: 'Perps/Trading Account Activity',
  component: SponsoredOperationHistoryButton,
  parameters: {
    layout: 'fullscreen',
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const Empty: Story = {
  render: () => <WalletHeaderPreview operations={[]} />,
}

export const Confirmed: Story = {
  render: () => (
    <WalletHeaderPreview operations={confirmedOperations} />
  ),
}

export const SuccessFeedback: Story = {
  name: 'Success feedback (5 seconds)',
  render: () => (
    <WalletHeaderPreview
      operations={successFeedbackOperations}
      confirmOperationId="deposit-success-feedback"
    />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const confirmationButton = await canvas.findByRole('button', {
      name: 'Transaction confirmed. Open Trading Account activity.',
    }, { timeout: 2_500 })

    expect(confirmationButton).toHaveClass('rounded-full')
    await waitFor(() => {
      expect(
        within(confirmationButton).getByTestId(
          'sponsored-operation-success-icon'
        )
      ).toBeVisible()
    })
  },
}

export const Pending: Story = {
  render: () => (
    <WalletHeaderPreview operations={pendingOperations} />
  ),
}

export const IncludedAwaitingSafeConfirmation: Story = {
  name: 'Included onchain (background verification)',
  render: () => (
    <WalletHeaderPreview operations={includedOperations} />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const activityButton = await canvas.findByRole('button', {
      name: 'Open Trading Account activity. 1 action included onchain.',
    })
    const activityIcon = activityButton.querySelector(
      '.sponsored-activity-base-icon'
    )
    expect(activityIcon).toHaveTextContent('check_circle')
    expect(activityIcon).not.toHaveClass('animate-spin')

    await userEvent.click(activityButton)

    const dialog = await within(document.body).findByRole('dialog')
    expect(within(dialog).getByText('1 action included onchain')).toBeVisible()
    expect(within(dialog).getByText(
      'Safety verification continues in the background. No action is required.'
    )).toBeVisible()
    expect(within(dialog).getByRole('region', {
      name: 'Included onchain',
    })).toBeVisible()
    expect(within(dialog).queryByRole('region', { name: 'In progress' }))
      .not.toBeInTheDocument()
    await userEvent.click(within(dialog).getByText('Technical details', { exact: true }))
    expect(within(dialog).getByRole('link', {
      name: 'View included transaction on Plether Insights',
    })).toBeVisible()
  },
}

export const PendingAndIncluded: Story = {
  name: 'Pending + included onchain',
  render: () => (
    <WalletHeaderPreview
      operations={[...pendingOperations, ...includedOperations]}
    />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const activityButton = await canvas.findByRole('button', {
      name:
        'Open Trading Account activity. 1 action in progress; 1 action included onchain.',
    })
    const activityIcon = activityButton.querySelector(
      '.sponsored-activity-base-icon'
    )
    expect(activityIcon).toHaveTextContent('progress_activity')
    expect(activityIcon).toHaveClass('animate-spin')

    await userEvent.click(activityButton)

    const dialog = await within(document.body).findByRole('dialog')
    expect(within(dialog).getByRole('region', { name: 'In progress' }))
      .toBeVisible()
    expect(within(dialog).getByRole('region', { name: 'Included onchain' }))
      .toBeVisible()
  },
}

export const Failed: Story = {
  render: () => (
    <WalletHeaderPreview operations={failedOperations} />
  ),
}

export const MixedHistory: Story = {
  render: () => (
    <WalletHeaderPreview operations={mixedOperations} />
  ),
}

export const ModalOpen: Story = {
  render: () => (
    <WalletHeaderPreview operations={mixedOperations} />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(
      await canvas.findByRole('button', {
        name:
          'Open Trading Account activity. 1 action needs attention; 1 action in progress; 1 action included onchain.',
      })
    )

    expect(
      await within(document.body).findByRole('dialog')
    ).toBeVisible()
  },
}

const NATIVE_MANIFEST: PerpsAaDeploymentManifestV2 = {
  ...MANIFEST,
  version: 'perps-aa-arbitrum-sepolia-v2',
    orderInterfaceVersion: 3,
  bundlerRpcUrl: '/storybook/aa/rpc',
  paymasterRpcUrl: '/storybook/aa/rpc',
  paymasterAddress: '0x3333333333333333333333333333333333333333',
  paymasterVersion: 'plether-verifying-v1',
  preparationRpcVersion: 1,
}

function recoveryFixture(action: SponsoredOperation['action'], interrupted = false): SponsoredOperation {
  const id = hash(action === 'deposit' ? 'a' : 'b')
  return {
    ...operation({ id, action, status: interrupted ? 'preparation-pending' : 'signature-declined', minutesAgo: 1 }),
    walletPreparationOutcome: interrupted ? 'unknown' : 'declined',
    walletPreparationRevision: 1,
    nativePreparation: {
      version: 1, preparationId: id, manifest: NATIVE_MANIFEST,
      action: { kind: action, account: ACCOUNT_ADDRESS, calls: [] },
    },
    preparedOperation: {
      version: 1, expectedHash: hash('c'), validUntil: '2000000000',
      operation: {
        sender: ACCOUNT_ADDRESS, nonce: '0', callData: '0x', callGasLimit: '100000',
        verificationGasLimit: '100000', preVerificationGas: '50000',
        maxFeePerGas: '10000000', maxPriorityFeePerGas: '1000000',
      },
    },
  }
}

const RESUMABLE_STATUS: PreparationStatusV1 = {
  version: 1, authorizationState: 'signed', phase: 'prepared', reason: 'RESUMABLE',
  recoverable: true, freshReviewAllowed: true, validUntil: '2000000000',
  serverTime: String(NOW / 1000), safeBlockTimestamp: String(NOW / 1000 - 60),
  userOperationHash: hash('c'), transactionHash: null,
}

function previewRuntime(status: PreparationStatusV1): SimplePerpsAaSmartAccountRuntime {
  // Status is local fixture data. Signing/submission are deliberately unavailable
  // in these visual examples; never connect a Storybook fixture to a real wallet.
  const unavailable = async (): Promise<never> => {
    throw new Error('This Storybook example previews recovery controls. Wallet signing is available in the app.')
  }
  return {
    chainId: MANIFEST.chainId, ownerAddress: OWNER_ADDRESS,
    factoryAddress: MANIFEST.smartAccountFactory,
    accountVersion: MANIFEST.smartAccountVersion, accountIndex: MANIFEST.smartAccountIndex,
    smartAccount: {
      accountAddress: ACCOUNT_ADDRESS, entryPoint: MANIFEST.entryPoint,
      getPreparationStatus: async () => status,
      prepareUserOperation: unavailable, signUserOperation: unavailable,
      sendUserOperation: unavailable, getUserOperationReceipt: unavailable,
      getUserOperationStatus: unavailable, getUserOperationHash: () => hash('c'),
    },
  }
}

function recoveryStory(action: SponsoredOperation['action'], status = RESUMABLE_STATUS, interrupted = false): Story {
  const operations = [recoveryFixture(action, interrupted)]
  const runtime = previewRuntime(status)
  return {
    parameters: { docs: { description: { story: 'Real activity UI with a mocked preparation-status response. Wallet signing and submission are unavailable in this visual preview.' } } },
    render: () => <WalletHeaderPreview operations={operations} runtime={runtime} />,
    play: async ({ canvasElement }) => {
      await userEvent.click(await within(canvasElement).findByRole('button', { name: /Open Trading Account activity/ }))
      const dialog = within(await within(document.body).findByRole('dialog'))
      await waitFor(() => {
        if (status.recoverable) expect(dialog.getByRole('button', { name: /^Resume / })).toBeEnabled()
        else expect(dialog.queryByRole('button', { name: /^Resume / })).not.toBeInTheDocument()
        if (status.freshReviewAllowed && !interrupted) expect(dialog.getByRole('button', { name: 'Discard saved transaction' })).toBeEnabled()
        else expect(dialog.getByRole('button', { name: 'Discard saved transaction' })).toBeDisabled()
      })
    },
  }
}

export const SignatureDeclinedDeposit: Story = recoveryStory('deposit')
export const SignatureDeclinedOrder: Story = recoveryStory('place-order')
export const InterruptedWalletRecovery: Story = recoveryStory('deposit', RESUMABLE_STATUS, true)
export const SponsorshipReservationWait: Story = recoveryStory('place-order', {
  ...RESUMABLE_STATUS, phase: 'expiry-awaiting-reconciliation', reason: 'SAFE_EXPIRY_WAIT',
  recoverable: false, freshReviewAllowed: false,
})

const recoveryPreviewTransport = custom({
  request: async () => {
    throw new Error('Live RPC calls are unavailable in this recovery preview.')
  },
}, { retryCount: 0 })
const recoveryTradeConfig = createConfig({
  chains: [mainnet, sepolia, arbitrumSepolia, anvil],
  storage: null,
  transports: {
    [mainnet.id]: recoveryPreviewTransport,
    [sepolia.id]: recoveryPreviewTransport,
    [arbitrumSepolia.id]: recoveryPreviewTransport,
    [anvil.id]: recoveryPreviewTransport,
  },
})
recoveryTradeConfig.setState((state) => ({ ...state, chainId: arbitrumSepolia.id }))
const recoveryTradeQueryClient = new QueryClient({
  defaultOptions: { queries: { retry: false, refetchOnWindowFocus: false } },
})
const recoveryTradeOperations = [recoveryFixture('deposit')]
const recoveryTradeRuntime = previewRuntime(RESUMABLE_STATUS)

export const RecoveryFromTradeForm: Story = {
  parameters: {
    docs: {
      description: {
        story: 'The real trade form with a saved, declined deposit. Review saved transaction leads to Resume and Discard. Status is mocked; wallet signing and live RPC calls are unavailable.',
      },
    },
  },
  render: () => (
    <WagmiProvider config={recoveryTradeConfig}>
      <QueryClientProvider client={recoveryTradeQueryClient}>
        <WalletHeaderPreview operations={recoveryTradeOperations} runtime={recoveryTradeRuntime}>
          <div className="mx-auto mt-6 max-w-md">
            <PerpsTradeTicket
              enableLiveTrading
              availableToTradeRaw={1_000_000_000n}
              oraclePriceRaw={98_300_000n}
              oraclePriceDisplay="98.30"
            />
          </div>
        </WalletHeaderPreview>
      </QueryClientProvider>
    </WagmiProvider>
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    const recoveryButton = await canvas.findByRole('button', { name: 'Review saved transaction' })
    expect(await canvas.findByText(/A saved transaction needs attention/)).toBeVisible()
    expect(canvas.queryByText('A Trading Account action is in progress. Wait for it to finish.')).not.toBeInTheDocument()
    await userEvent.click(recoveryButton)
    const dialog = within(await within(document.body).findByRole('dialog'))
    await waitFor(() => {
      expect(dialog.getByRole('button', { name: /^Resume / })).toBeEnabled()
      expect(dialog.getByRole('button', { name: 'Discard saved transaction' })).toBeEnabled()
    })
    await userEvent.click(dialog.getByRole('button', { name: 'Close dialog' }))
    await waitFor(() => expect(within(document.body).queryByRole('dialog')).not.toBeInTheDocument())
    expect(recoveryButton).toBeVisible()
  },
}

const expiredSignedStatus: PreparationStatusV1 & { recoveryVerified: true; canRetire: boolean } = {
  ...RESUMABLE_STATUS, phase: 'resolved', authorizationState: 'expired',
  recoverable: false, reason: 'PREPARATION_UNUSABLE', recoveryVerified: true as const, canRetire: true,
}
const savedWithdrawalOperations = [recoveryFixture('withdraw-to-owner')]
const savedWithdrawalRuntime: PerpsAaSmartAccountRuntime = {
  ...previewRuntime(expiredSignedStatus),
  preparationRecovery: {
    // Simulate ownership verification locally so both steps can be previewed.
    verify: async () => {},
    status: async () => expiredSignedStatus,
    retire: async () => ({ version: 1, recoveryState: 'retired', reason: 'PREPARATION_RETIRED', canRetire: false, operationHashes: [] }),
    headers: () => ({}), bindOperation: () => {}, operationHeaders: () => ({}),
  },
}
export const SavedTransactionVerifyBeforeDiscard: Story = {
  parameters: { docs: { description: { story: 'Expired, declined withdrawal with two recovery steps: verify the owner wallet, then discard. Verification is simulated locally; no wallet request or transaction is sent.' } } },
  render: () => <WalletHeaderPreview operations={savedWithdrawalOperations} runtime={savedWithdrawalRuntime} />,
  play: async ({ canvasElement }) => {
    await userEvent.click(await within(canvasElement).findByRole('button', { name: /Open Trading Account activity/ }))
    const dialog = within(await within(document.body).findByRole('dialog'))
    expect(await dialog.findByText('1. Verify your wallet')).toBeVisible()
    expect(dialog.getByText('2. Discard the saved transaction')).toBeVisible()
    expect(dialog.queryByRole('button', { name: 'Check recovery again' })).not.toBeInTheDocument()
    expect(dialog.getByRole('button', { name: 'Verify wallet to recover' })).toBeEnabled()
    expect(dialog.getByRole('button', { name: 'Discard saved transaction' })).toBeDisabled()
  },
}
export const SavedTransactionReadyToDiscard: Story = {
  ...SavedTransactionVerifyBeforeDiscard,
  play: async context => {
    await SavedTransactionVerifyBeforeDiscard.play?.(context)
    const dialog = within(await within(document.body).findByRole('dialog'))
    await userEvent.click(dialog.getByRole('button', { name: 'Verify wallet to recover' }))
    expect(await dialog.findByText('Completed')).toBeVisible()
    await waitFor(() => expect(dialog.getByRole('button', { name: 'Discard saved transaction' })).toBeEnabled())
  },
}
const signedRecoveryOperations: SponsoredOperation[] = [{
  ...recoveryFixture('place-order'), status: 'receipt-timeout', userOperationHash: hash('c'),
}]
const signedRecoveryRuntime: SimplePerpsAaSmartAccountRuntime = {
  ...previewRuntime(expiredSignedStatus),
  preparationRecovery: {
    // Local UI simulation only: no wallet, signing, or submission is connected.
    verify: async () => {},
    status: async () => expiredSignedStatus,
    retire: async () => { throw new Error('Signed attempts cannot be discarded in this preview') },
    headers: () => ({}), bindOperation: () => {}, operationHeaders: () => ({}),
  },
}
export const SignedRecoveryVerifyFirst: Story = {
  parameters: { docs: { description: { story: 'An expired sponsorship with an unconfirmed signed transaction. Verification is simulated locally; no wallet request or transaction is sent.' } } },
  render: () => <WalletHeaderPreview operations={signedRecoveryOperations} runtime={signedRecoveryRuntime} />,
  play: async ({ canvasElement }) => {
    await userEvent.click(await within(canvasElement).findByRole('button', { name: /Open Trading Account activity/ }))
    const dialog = within(await within(document.body).findByRole('dialog'))
    expect(await dialog.findByText('1. Verify your wallet')).toBeVisible()
    expect(dialog.queryByRole('button', { name: 'Check recovery again' })).not.toBeInTheDocument()
    expect(dialog.queryByText(/sponsorship has.*expired/)).not.toBeInTheDocument()
  },
}
export const SignedRecoveryCheckingOutcome: Story = {
  ...SignedRecoveryVerifyFirst,
  play: async context => {
    await SignedRecoveryVerifyFirst.play?.(context)
    const dialog = within(await within(document.body).findByRole('dialog'))
    await userEvent.click(dialog.getByRole('button', { name: 'Verify wallet to recover' }))
    expect(await dialog.findByText('2. Check transaction outcome')).toBeVisible()
    expect(dialog.getByText('1. Verify your wallet')).toBeVisible()
    expect(dialog.getByText('Completed')).toBeVisible()
    expect(dialog.getByRole('button', { name: 'Wallet verified' })).toBeDisabled()
    expect(await dialog.findByText('We couldn’t confirm this transaction')).toBeVisible()
    expect(dialog.queryByRole('button', { name: 'Verify wallet to recover' })).not.toBeInTheDocument()
    expect(dialog.getByRole('button', { name: 'Check recovery again' })).toBeEnabled()
  },
}


type RecoveryPreviewResult = 'uncertain' | 'expired' | 'confirmed' | 'timeout' | 'verification-expired'

function recoveryResultRuntime(result: RecoveryPreviewResult): SimplePerpsAaSmartAccountRuntime {
  let checksSinceVerification = 0
  return {
    ...signedRecoveryRuntime,
    preparationRecovery: {
      ...signedRecoveryRuntime.preparationRecovery,
      retire: async () => { throw new Error('Signed attempts cannot be discarded in this preview') },
      headers: () => ({}), bindOperation: () => {}, operationHeaders: () => ({}),
      verify: async () => { checksSinceVerification = 0 },
      status: async () => {
        checksSinceVerification += 1
        // The first read follows wallet verification. The next read shows
        // the selected result when the visitor clicks Check recovery again.
        if (checksSinceVerification === 2) {
          if (result === 'timeout') throw new PreparationRecoveryError('RECOVERY_TIMEOUT')
          if (result === 'verification-expired') throw new PreparationRecoveryError('RECOVERY_VERIFICATION_REQUIRED')

        }
        return expiredSignedStatus
      },
    },
  }
}

function RecoveryResultPreview({ result }: { result: RecoveryPreviewResult }) {
  const runtime = useMemo(() => recoveryResultRuntime(result), [result])
  const client = useMemo(() => new QueryClient({ defaultOptions: { queries: { retry: false } } }), [])
  useLayoutEffect(() => {
    const originalFetch = window.fetch
    const previewFetch: typeof fetch = async (input, init) => {
      const url = new URL(input instanceof Request ? input.url : String(input), window.location.origin)
      if (url.pathname.endsWith(`/perps/accounts/${ACCOUNT_ADDRESS}/orders`)) {
        return new Response(JSON.stringify({ data: { orders: [{
          orderId: '42', account: ACCOUNT_ADDRESS, clientOrderId: hash('e'),
          commitTxHash: hash('d'), side: 0, commitTimestamp: Math.floor(NOW / 1000),
        }] } }), { headers: { 'Content-Type': 'application/json' } })
      }
      return originalFetch(input, init)
    }
    window.fetch = previewFetch
    return () => { window.fetch = originalFetch; client.clear() }
  }, [client])
  useEffect(() => {
    let checks = 0
    return registerOperationRecoveryCheck(id => {
      if (id !== signedRecoveryOperations[0].id) return undefined
      checks += 1
      // Simulate an authoritative chain check, separate from preparation status.
      if (checks > 1) {
        const store = useSponsoredOperationStore.getState()
        if (result === 'confirmed') {
          store.recordTransactionHash(id, hash('d'))
          store.transition(id, 'confirmed')
        } else if (result === 'expired') {
          store.failOperation({ id, status: 'expired', reason: 'expired', retryable: false })
        }
      }
      return Promise.resolve('checked')
    })
  }, [result])
  return <QueryClientProvider client={client}><WalletHeaderPreview operations={signedRecoveryOperations} runtime={runtime} /></QueryClientProvider>
}

function recoveryResultStory(result: RecoveryPreviewResult, description: string): Story {
  return {
    parameters: { docs: { description: { story: `${description} Local simulation only: no wallet, RPC, or transaction is used. Reload the story to replay the flow.` } } },
    render: () => <RecoveryResultPreview result={result} />,
    play: async context => {
      await SignedRecoveryCheckingOutcome.play?.(context)
      const dialog = within(await within(document.body).findByRole('dialog'))
      await userEvent.click(dialog.getByRole('button', { name: 'Check recovery again' }))
      if (result === 'expired' || result === 'confirmed') {
        const message = result === 'expired'
          ? 'Transaction didn’t go through'
          : 'Order submitted'
        expect(await dialog.findByText(message)).toBeVisible()
        if (result === 'confirmed') expect(await dialog.findByText('Awaiting execution')).toBeVisible()
        expect(dialog.queryByRole('button', { name: 'Check recovery again' })).not.toBeInTheDocument()
        expect(useSponsoredOperationStore.getState().getActiveOperation(ACCOUNT_ADDRESS)).toBeUndefined()
      } else if (result === 'verification-expired') {
        expect(await dialog.findByRole('button', { name: 'Verify wallet to recover' })).toBeEnabled()
        expect(dialog.getByText('1. Verify your wallet')).toBeVisible()
        expect(dialog.queryByText('Completed')).not.toBeInTheDocument()
        expect(dialog.queryByRole('button', { name: 'Check recovery again' })).not.toBeInTheDocument()
      } else {
        if (result === 'timeout') expect(await dialog.findByRole('alert')).toHaveTextContent('timed out')
        expect(dialog.getByRole('button', { name: 'Wallet verified' })).toBeDisabled()
        expect(dialog.getByText('Completed')).toBeVisible()
        expect(dialog.getByRole('button', { name: 'Check recovery again' })).toBeEnabled()
      }
      if (result !== 'expired' && result !== 'confirmed') {
        expect(useSponsoredOperationStore.getState().getActiveOperation(ACCOUNT_ADDRESS)?.id).toBe(signedRecoveryOperations[0].id)
      }
    },
  }
}

export const SignedRecoveryStillUncertain = recoveryResultStory('uncertain',
  'The check cannot establish the transaction outcome. Wallet verification stays completed and the transaction remains blocked.')
export const SignedRecoverySafelyExpired = recoveryResultStory('expired',
  'A simulated chain check proves expiry without inclusion. The saved operation becomes Expired and its account lock clears.')
export const SignedRecoveryCommitConfirmed = recoveryResultStory('confirmed',
  'A simulated chain check confirms the order commitment. The account lock clears; order execution must still be checked separately.')
export const SignedRecoveryTemporaryError = recoveryResultStory('timeout',
  'The status request times out. Verification remains completed, the lock stays, and another check is available.')
export const SignedRecoveryVerificationExpired = recoveryResultStory('verification-expired',
  'The recovery session expires. Step 1 becomes active again and the lock remains until the transaction is resolved.')

export const SignedRecoveryLateWalletApproval: Story = {
  ...SignedRecoveryVerifyFirst,
  parameters: { docs: { description: { story: 'Wallet approval arrived too late to submit. The signed attempt stays protected until safe chain evidence permits a fresh review.' } } },
  render: () => <WalletHeaderPreview operations={signedRecoveryOperations.map(operation => ({
    ...operation, reason: 'DEADLINE_TOO_CLOSE',
  }))} runtime={signedRecoveryRuntime} />,
  play: async context => {
    await SignedRecoveryVerifyFirst.play?.(context)
    await expect(within(document.body).getByText(/Wallet approval finished too late, so Plether did not send/)).toBeVisible()
  },
}

const expiredOrderFixture = recoveryFixture('place-order')
const expiredOrderId = 'e152dbe4-6c9c-49b1-85d9-210d864858dc'
const expiredOrderOperations: SponsoredOperation[] = [{
  ...expiredOrderFixture, id: expiredOrderId,
  nativePreparation: { ...expiredOrderFixture.nativePreparation!, preparationId: expiredOrderId }, status: 'sponsorship-refused', reason: 'INVALID_ORDER_DEADLINE',
  preparedOperation: undefined,
  orderDraft: { version: 1, direction: 'short', orderQuantity: '200', leverage: 3, slippage: 0.5,
    reduceOnly: false, fullClose: false, maxOpen: false, protectionEnabled: false,
    protection: { mode: 'price', takeProfit: '', stopLoss: '' } },
}]
const expiredOrderRuntime: SimplePerpsAaSmartAccountRuntime = {
  ...previewRuntime({ ...RESUMABLE_STATUS, recoverable: false, reason: 'PREPARATION_UNUSABLE' }),
  preparationRecovery: {
    verify: async () => {},
    status: async () => ({ version: 1, recoveryState: 'missing', reason: 'PREPARATION_NOT_CREATED', canRetire: true, operationHashes: [] }),
    retire: async () => ({ version: 1, recoveryState: 'retired', reason: 'PREPARATION_RETIRED', canRetire: false, operationHashes: [] }),
    headers: () => ({}), bindOperation: () => {}, operationHeaders: () => ({}),
  },
}
export const ExpiredOrderFreshReview: Story = {
  parameters: { docs: { description: { story: 'Expired order recovery through verified retirement and restored editable inputs. Recovery is simulated locally; signing and submission are unavailable.' } } },
  render: () => <WagmiProvider config={recoveryTradeConfig}>
    <QueryClientProvider client={recoveryTradeQueryClient}>
      <WalletHeaderPreview operations={expiredOrderOperations} runtime={expiredOrderRuntime}>
        <div className="mx-auto mt-6 max-w-md"><PerpsTradeTicket enableLiveTrading availableToTradeRaw={1_000_000_000n}
          oraclePriceRaw={98_300_000n} oraclePriceDisplay="98.30" /></div>
      </WalletHeaderPreview>
    </QueryClientProvider>
  </WagmiProvider>,
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(await canvas.findByRole('button', { name: 'Review order again' }))
    const dialog = within(await within(document.body).findByRole('dialog'))
    expect(dialog.queryByRole('button', { name: /^Resume/ })).not.toBeInTheDocument()
    expect(dialog.getByRole('button', { name: 'Review order again' })).toBeDisabled()
    await userEvent.click(dialog.getByRole('button', { name: 'Verify wallet to recover' }))
    await waitFor(() => expect(dialog.getByRole('button', { name: 'Review order again' })).toBeEnabled())
    await userEvent.click(dialog.getByRole('button', { name: 'Review order again' }))
    await waitFor(() => expect(within(document.body).queryByRole('dialog')).not.toBeInTheDocument())
    expect(canvas.getByLabelText('Order quantity')).toHaveValue('200')
    expect(canvas.getByRole('button', { name: 'Review Short' })).toBeVisible()
    expect(useSponsoredOperationStore.getState().operations.find(operation => operation.id === expiredOrderId))
      .toMatchObject({ status: 'cancelled', preparationResolved: true })
    expect(useSponsoredOperationStore.getState().getActiveOperation(ACCOUNT_ADDRESS)).toBeUndefined()
    expect(canvas.queryByRole('region', { name: 'Pending Trading Account action' })).not.toBeInTheDocument()
  },
}
