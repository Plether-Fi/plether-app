import { act, fireEvent, render, screen, within } from '@testing-library/react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import type { Address, Hex } from 'viem'
import { PerpsAaRuntimeContext, type PerpsAaSmartAccountRuntime } from '../../perps-aa/runtimeContext'
import type { PerpsIdentityStatus } from '../../perps-aa/PerpsIdentityContext'
import type { GasPaymentPreferenceScope } from '../../perps-aa/gasPaymentPreference'
import type { KernelOperationAttempt } from '../../perps-aa/kernelOperationJournal'

vi.mock('../../hooks/usePerpsHistory', () => ({ usePerpsHistory: () => ({ orderHistory: [], refetch: vi.fn() }) }))
vi.mock('../KernelEthFunding', () => ({ KernelEthFunding: () => <div data-testid="kernel-eth-funding" /> }))
vi.mock('../TradingStatus', () => ({ TradingStatus: () => <div data-testid="trading-status">Trading status</div> }))
vi.mock('../../perps-aa/KernelAttemptRecoveryControls', () => ({
  KernelAttemptRecoveryControls: ({ attempt }: { attempt: KernelOperationAttempt }) => (
    <div data-testid={`recovery-controls-${attempt.prepared.userOperationHash}`} />
  ),
}))

const identityMocks = vi.hoisted(() => ({
  ownerAddress: '0x1111111111111111111111111111111111111111' as Address,
  accountAddress: '0x2222222222222222222222222222222222222222' as Address,
  chainId: 421614,
}))

const gasPreferenceMocks = vi.hoisted(() => ({
  status: 'ready' as PerpsIdentityStatus,
  scope: undefined as GasPaymentPreferenceScope | undefined,
}))

const kernelActivity = vi.hoisted(() => ({
  attempts: [] as KernelOperationAttempt[],
  error: undefined as string | undefined,
}))
vi.mock('../../perps-aa/useKernelAttempts', () => ({
  useKernelAttempts: () => ({ attempts: kernelActivity.attempts, error: kernelActivity.error, refresh: vi.fn() }),
}))

vi.mock('../../perps-aa', async (importOriginal) => {
  const actual = await importOriginal<typeof import('../../perps-aa')>()
  return {
    ...actual,
    usePerpsIdentity: () => ({
      status: gasPreferenceMocks.status,
      ownerAddress: identityMocks.ownerAddress,
      accountAddress: gasPreferenceMocks.status === 'ready' ? identityMocks.accountAddress : undefined,
      chainId: identityMocks.chainId,
      isAaManifestConfigured: true,
      sponsorshipEnabled: gasPreferenceMocks.status === 'ready',
      kernelGasPreferenceScope: gasPreferenceMocks.scope,
      manifest: gasPreferenceMocks.status === 'ready' ? {
        version: 'perps-aa-kernel-v1:kernel-sepolia-direct-v1',
        smartAccountMode: 'kernel',
        entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009' as Address,
        entryPointVersion: '0.9',
        smartAccountFactory: '0x9999999999999999999999999999999999999999' as Address,
        kernel: {
          paymaster: '0x8888888888888888888888888888888888888888' as Address,
        },
        userOperationExplorerUrlTemplate:
          'https://arbitrum-sepolia.blockscout.com/op/{userOperationHash}',
        transactionExplorerUrlTemplate:
          'https://arbitrum-sepolia.blockscout.com/tx/{transactionHash}',
      } : null,
      identity: null,
      proposedIdentity: null,
      changedIdentityFields: [],
      error: null,
      confirmIdentityAfterContinuityCheck: () => false,
      reloadIdentity: () => undefined,
    }),
  }
})

import { SponsoredOperationHistoryButton } from '../SponsoredOperationActivity'
import { usePerpsUiStore } from '../../stores/perpsUiStore'

const OTHER_ACCOUNT = '0x3333333333333333333333333333333333333333' as Address
const USER_OPERATION_HASH = `0x${'12'.repeat(32)}` as Hex
const OTHER_USER_OPERATION_HASH = `0x${'56'.repeat(32)}` as Hex
const TRANSACTION_HASH = `0x${'34'.repeat(32)}` as Hex
const KERNEL_ENTRY_POINT = '0x433709009b8330fda32311df1c2afa402ed8d009' as Address

function createKernelRuntime(options?: {
  sponsoredReady?: boolean
  ethReady?: boolean
  walletReady?: boolean
  paysEthFromWallet?: boolean
  gatewayUnavailable?: boolean
  readBundledInclusion?: boolean
}): PerpsAaSmartAccountRuntime {
  return {
    chainId: identityMocks.chainId,
    ownerAddress: identityMocks.ownerAddress,
    gasPayment: {
      scope: {
        chainId: identityMocks.chainId,
        deployment: 'fresh-kernel',
        ownerAddress: identityMocks.ownerAddress,
        sender: identityMocks.accountAddress,
      },
      readiness: {
        sponsored: options?.sponsoredReady ?? false,
        eth: options?.ethReady ?? true,
        ...(options?.walletReady !== undefined ? { wallet: options.walletReady } : {}),
      },
      paysEthFromWallet: options?.paysEthFromWallet,
      gatewayUnavailable: options?.gatewayUnavailable,
    },
    smartAccount: {
      accountAddress: identityMocks.accountAddress,
      entryPoint: KERNEL_ENTRY_POINT,
    },
    kernel: {
      scope: {
        chainId: identityMocks.chainId,
        deployment: 'fresh-kernel',
        sender: identityMocks.accountAddress,
        entryPoint: KERNEL_ENTRY_POINT,
      },
      readBundledInclusion: options?.readBundledInclusion ? vi.fn() : undefined,
    },
  } as unknown as PerpsAaSmartAccountRuntime
}

function kernelAttempt(overrides: Partial<KernelOperationAttempt> & {
  phase: KernelOperationAttempt['phase']
  mode?: 'sponsored' | 'eth'
  transport?: 'bundler' | 'wallet'
  userOperationHash?: Hex
}): KernelOperationAttempt {
  return {
    scope: {
      chainId: identityMocks.chainId,
      deployment: 'fresh-kernel',
      sender: identityMocks.accountAddress,
      entryPoint: KERNEL_ENTRY_POINT,
    },
    action: overrides.action ?? 'place-order',
    phase: overrides.phase,
    createdAt: overrides.createdAt ?? Date.now(),
    updatedAt: overrides.updatedAt ?? Date.now(),
    prepared: {
      mode: overrides.mode ?? 'sponsored',
      transport: overrides.transport ?? 'bundler',
      userOperationHash: overrides.userOperationHash ?? USER_OPERATION_HASH,
      userOperation: { nonce: 1n },
      ...(overrides.prepared ?? {}),
    },
    receipt: overrides.receipt,
    observedReceipt: overrides.observedReceipt,
    outerReceipt: overrides.outerReceipt,
    walletSubmission: overrides.walletSubmission,
    cancellation: overrides.cancellation,
  } as unknown as KernelOperationAttempt
}

describe('SponsoredOperationHistoryButton', () => {
  const kernelRuntime = createKernelRuntime()

  beforeEach(() => {
    usePerpsUiStore.setState({ activityRequest: null })
    kernelActivity.attempts = []
    kernelActivity.error = undefined
    gasPreferenceMocks.status = 'ready'
    gasPreferenceMocks.scope = undefined
    globalThis.localStorage.clear()
  })

  afterEach(() => {
    vi.useRealTimers()
    vi.restoreAllMocks()
    vi.unstubAllGlobals()
  })

  it('opens gas settings without a saved transaction and preserves the explicit choice during an outage', () => {
    const activity = <PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>
    usePerpsUiStore.getState().requestActivity({ ...identityMocks })
    const { unmount } = render(activity)
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })
    expect(within(dialog).getByText('No Trading Account activity saved on this device.')).toBeInTheDocument()
    expect(within(dialog).getByText('Sponsorship is currently unavailable.')).toBeInTheDocument()
    expect(within(dialog).getByTestId('trading-status')).toBeInTheDocument()
    const headerButton = screen.getByRole('button', { name: 'Open Trading Account activity.', hidden: true })
    expect(headerButton).toHaveTextContent('history')
    expect(within(headerButton).queryByTestId('sponsored-operation-sponsorship-off-icon')).not.toBeInTheDocument()

    const toggle = within(dialog).getByRole('switch', { name: 'Gas sponsorship' })
    expect(toggle).toBeChecked()
    expect(within(toggle).getByText('On')).toBeInTheDocument()
    fireEvent.click(toggle)
    expect(toggle).not.toBeChecked()
    expect(within(toggle).getByText('Off')).toBeInTheDocument()
    expect(within(dialog).getByText('Pay with ETH')).toBeInTheDocument()
    expect(within(headerButton).getByTestId('sponsored-operation-sponsorship-off-icon')).toBeInTheDocument()
    expect(headerButton).not.toHaveTextContent('history')
    expect(headerButton).toHaveAttribute('title', 'Trading Account activity · Gas sponsorship off')

    unmount()
    render(activity)
    const persistedToggle = screen.getByRole('switch', { name: 'Gas sponsorship' })
    expect(persistedToggle).not.toBeChecked()
    expect(within(persistedToggle).getByText('Off')).toBeInTheDocument()
    expect(screen.getByTestId('sponsored-operation-sponsorship-off-icon')).toBeInTheDocument()

    fireEvent.click(persistedToggle)
    expect(persistedToggle).toBeChecked()
    expect(screen.queryByTestId('sponsored-operation-sponsorship-off-icon')).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Open Trading Account activity.', hidden: true })).toHaveTextContent('history')
  })

  it('labels ETH mode as Pay from wallet when paysEthFromWallet is enabled', () => {
    const walletRuntime = createKernelRuntime({ sponsoredReady: true, ethReady: true, paysEthFromWallet: true })
    render(<PerpsAaRuntimeContext value={walletRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })
    const toggle = within(dialog).getByRole('switch', { name: 'Gas sponsorship' })
    expect(within(dialog).getByText('Sponsored by Plether')).toBeInTheDocument()
    fireEvent.click(toggle)
    expect(within(dialog).getByText('Pay from wallet')).toBeInTheDocument()
  })

  it('shows gateway-offline notice while keeping Pay from wallet available when wallet readiness is true', () => {
    const offlineRuntime = createKernelRuntime({
      sponsoredReady: false,
      ethReady: false,
      walletReady: true,
      paysEthFromWallet: true,
      gatewayUnavailable: true,
    })
    render(<PerpsAaRuntimeContext value={offlineRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })
    expect(
      within(dialog).getByText(/Plether gateway is temporarily unavailable/i),
    ).toBeInTheDocument()
    fireEvent.click(within(dialog).getByRole('switch', { name: 'Gas sponsorship' }))
    expect(within(dialog).getByText('Pay from wallet')).toBeInTheDocument()
    expect(within(dialog).queryByText('ETH payments are currently unavailable.')).not.toBeInTheDocument()
  })

  it.each(['loading', 'blocked'] as const)('saves the gas preference while the Kernel identity is %s and keeps Activity open when it resolves', status => {
    const scope = {
      chainId: identityMocks.chainId,
      deployment: 'fresh-kernel',
      ownerAddress: identityMocks.ownerAddress,
    }
    gasPreferenceMocks.status = status
    gasPreferenceMocks.scope = scope
    const activity = (runtime?: PerpsAaSmartAccountRuntime) => (
      <PerpsAaRuntimeContext value={runtime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>
    )

    const { unmount } = render(activity())
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    let dialog = within(screen.getByRole('dialog', { name: 'Trading Account activity' }))
    let toggle = dialog.getByRole('switch', { name: 'Gas sponsorship' })
    expect(toggle).toBeEnabled()
    expect(toggle).toBeChecked()
    fireEvent.click(toggle)
    expect(toggle).not.toBeChecked()
    expect(dialog.getByText('Pay with ETH')).toBeInTheDocument()

    unmount()
    const { rerender } = render(activity())
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    dialog = within(screen.getByRole('dialog', { name: 'Trading Account activity' }))
    toggle = dialog.getByRole('switch', { name: 'Gas sponsorship' })
    expect(toggle).not.toBeChecked()

    gasPreferenceMocks.status = 'ready'
    gasPreferenceMocks.scope = { ...scope, sender: identityMocks.accountAddress }
    rerender(activity(kernelRuntime))
    expect(screen.getByRole('dialog', { name: 'Trading Account activity' })).toBeInTheDocument()
    expect(screen.getByRole('switch', { name: 'Gas sponsorship' })).not.toBeChecked()
  })

  it('keeps the gas settings shortcut open when account verification becomes unavailable', () => {
    gasPreferenceMocks.scope = {
      chainId: identityMocks.chainId,
      deployment: 'fresh-kernel',
      ownerAddress: identityMocks.ownerAddress,
      sender: identityMocks.accountAddress,
    }
    usePerpsUiStore.getState().requestActivity({ ...identityMocks })
    const { rerender } = render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    expect(screen.getByRole('switch', { name: 'Gas sponsorship' })).toBeEnabled()

    gasPreferenceMocks.status = 'blocked'
    rerender(<PerpsAaRuntimeContext value={undefined}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    expect(screen.getByRole('switch', { name: 'Gas sponsorship' })).toBeEnabled()
    expect(screen.getByText('Trading Account history is temporarily unavailable.')).toBeInTheDocument()
  })

  it('keeps the verified ETH charge visible for an included revert during a sponsor outage', () => {
    kernelActivity.attempts = [
      kernelAttempt({
        phase: 'included',
        mode: 'eth',
        receipt: {
          success: false,
          actualGasCost: 10n ** 15n,
          logs: [],
          receipt: { transactionHash: TRANSACTION_HASH },
        } as unknown as KernelOperationAttempt['receipt'],
      }),
    ]
    render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const recent = within(screen.getByRole('region', { name: 'Recent activity' }))
    expect(recent.getByText('Failed onchain')).toBeInTheDocument()
    expect(recent.getByText('Network gas paid by Trading Account')).toBeInTheDocument()
    expect(recent.getByText('0.001 ETH')).toBeInTheDocument()
    expect(recent.queryByText('Order submitted')).not.toBeInTheDocument()
  })

  it('shows Owner Wallet gas attribution for wallet-paid ETH attempts', () => {
    const walletRuntime = createKernelRuntime({ sponsoredReady: true, ethReady: true, paysEthFromWallet: true })
    kernelActivity.attempts = [
      kernelAttempt({
        phase: 'included',
        mode: 'eth',
        transport: 'wallet',
        outerReceipt: {
          transactionHash: TRANSACTION_HASH,
          gasUsed: 100_000n,
          effectiveGasPrice: 10_000_000_000n,
        } as unknown as KernelOperationAttempt['outerReceipt'],
        receipt: {
          success: true,
          actualGasCost: 500_000_000_000_000n,
          logs: [],
          receipt: { transactionHash: TRANSACTION_HASH },
        } as unknown as KernelOperationAttempt['receipt'],
      }),
    ]
    render(<PerpsAaRuntimeContext value={walletRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const recent = within(screen.getByRole('region', { name: 'Recent activity' }))
    expect(recent.getByText('Confirmed onchain')).toBeInTheDocument()
    expect(recent.getByText('Pay from wallet')).toBeInTheDocument()
    expect(recent.getByText('Network gas paid by Owner Wallet')).toBeInTheDocument()
    expect(recent.getByText('0.001 ETH')).toBeInTheDocument()
  })

  it.each([
    { chainId: 1 },
    { accountAddress: OTHER_ACCOUNT },
    { ownerAddress: OTHER_ACCOUNT },
  ])('ignores an activity shortcut for another identity: %j', changedIdentity => {
    usePerpsUiStore.getState().requestActivity({ ...identityMocks, operationId: 'other-wallet', ...changedIdentity })
    render(<SponsoredOperationHistoryButton />)
    expect(screen.queryByRole('dialog')).not.toBeInTheDocument()
    expect(usePerpsUiStore.getState().activityRequest).toBeNull()
  })

  it('surfaces signed/sending attempts in Needs attention and acknowledges the header warning when opened', () => {
    kernelActivity.attempts = [
      kernelAttempt({ phase: 'signed', userOperationHash: USER_OPERATION_HASH }),
      kernelAttempt({ phase: 'submitted', userOperationHash: OTHER_USER_OPERATION_HASH }),
    ]
    render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)

    const button = screen.getByRole('button', {
      name: 'Open Trading Account activity. 1 action needs attention; 2 actions in progress.',
    })
    expect(button).toHaveAttribute('title', '1 action needs attention')

    fireEvent.click(button)
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })
    expect(within(dialog).getByRole('region', { name: 'Needs attention' })).toBeInTheDocument()
    expect(within(dialog).getByRole('region', { name: 'In progress' })).toBeInTheDocument()
    expect(within(dialog).getByTestId(`recovery-controls-${USER_OPERATION_HASH}`)).toBeInTheDocument()

    // Opening acknowledges the unreviewed warning badge on the header button.
    expect(button).toHaveAttribute('aria-label', 'Open Trading Account activity. 2 actions in progress.')
  })

  it('shows temporary confirmation feedback on the header button when an attempt confirms onchain', async () => {
    vi.useFakeTimers()
    kernelActivity.attempts = [kernelAttempt({ phase: 'submitted' })]
    const ui = () => (
      <PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>
    )
    const { rerender } = render(ui())
    expect(screen.queryByTestId('sponsored-operation-success-icon')).not.toBeInTheDocument()

    kernelActivity.attempts = [
      kernelAttempt({
        phase: 'included',
        receipt: {
          success: true,
          actualGasCost: 10n ** 15n,
          logs: [],
          receipt: { transactionHash: TRANSACTION_HASH },
        } as unknown as KernelOperationAttempt['receipt'],
      }),
    ]
    rerender(ui())
    await act(async () => {
      await Promise.resolve()
    })
    expect(screen.getByTestId('sponsored-operation-success-icon')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: /Transaction confirmed\./ })).toHaveAttribute('title', 'Transaction confirmed')

    act(() => {
      vi.advanceTimersByTime(5_240)
    })
    expect(screen.queryByTestId('sponsored-operation-success-icon')).not.toBeInTheDocument()
  })

  it('renders Account details with Plether Insights links for Owner Wallet, Trading Account, Wallet Ledger, and verified contracts', () => {
    render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })
    expect(within(dialog).getByRole('link', { name: 'Open Trading Account Kernel v4 inspector on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}`)
    expect(within(dialog).getByRole('link', { name: 'Open Sponsored AA and Paymaster health on Plether Insights' }))
      .toHaveAttribute('href', 'https://insights.plether.com/sponsored')
    expect(within(dialog).getByRole('link', { name: 'Inspect Kernel v4 operations on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}`)
    expect(within(dialog).getByRole('link', { name: 'Inspect trade history on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/wallets/${identityMocks.accountAddress.toLowerCase()}?tab=trades`)
    expect(within(dialog).getByRole('link', { name: 'View Owner Wallet on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/wallets/${identityMocks.ownerAddress.toLowerCase()}`)
    expect(within(dialog).getByRole('link', { name: 'View Trading Account on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}`)
    expect(within(dialog).getByRole('link', { name: 'View Trading Account ledger on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/wallets/${identityMocks.accountAddress.toLowerCase()}`)
    expect(within(dialog).getByRole('link', { name: 'View EntryPoint v0.9 on Plether Insights' }))
      .toHaveAttribute('href', `https://insights.plether.com/protocol?contract=${KERNEL_ENTRY_POINT}#contracts`)
    expect(within(dialog).getByRole('link', { name: 'View Paymaster on Plether Insights' }))
      .toHaveAttribute('href', 'https://insights.plether.com/protocol?contract=0x8888888888888888888888888888888888888888#contracts')
  })

  it('routes UserOperation deep links by gas mode and finality and exposes visible tx links', () => {
    const ethUserOpHash = `0x${'aa'.repeat(32)}` as Hex
    const pendingSponsoredHash = `0x${'bb'.repeat(32)}` as Hex
    const cancelHash = `0x${'cc'.repeat(32)}` as Hex
    kernelActivity.attempts = [
      kernelAttempt({
        phase: 'submitted',
        mode: 'sponsored',
        userOperationHash: pendingSponsoredHash,
        cancellation: {
          prepared: { userOperationHash: cancelHash },
          signature: '0x1234',
          phase: 'submitted',
        } as unknown as KernelOperationAttempt['cancellation'],
      }),
      kernelAttempt({
        phase: 'included',
        mode: 'sponsored',
        userOperationHash: USER_OPERATION_HASH,
        receipt: {
          success: true,
          actualGasCost: 10n ** 14n,
          logs: [],
          receipt: { transactionHash: TRANSACTION_HASH },
        } as unknown as KernelOperationAttempt['receipt'],
      }),
      kernelAttempt({
        phase: 'included',
        mode: 'eth',
        userOperationHash: ethUserOpHash,
        receipt: {
          success: true,
          actualGasCost: 2n * 10n ** 14n,
          logs: [],
          receipt: { transactionHash: TRANSACTION_HASH },
        } as unknown as KernelOperationAttempt['receipt'],
      }),
    ]

    render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: /Open Trading Account activity\./ }))
    const dialog = screen.getByRole('dialog', { name: 'Trading Account activity' })

    const inProgress = within(within(dialog).getByRole('region', { name: 'In progress' }))
    expect(inProgress.getByRole('link', { name: 'Open UserOperation on Plether Insights' }))
      .toHaveAttribute(
        'href',
        `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}?op=${pendingSponsoredHash}#operations`,
      )
    expect(inProgress.getByRole('link', { name: 'Open Cancellation UserOp on Plether Insights' }))
      .toHaveAttribute(
        'href',
        `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}?op=${cancelHash}#operations`,
      )

    const recent = within(within(dialog).getByRole('region', { name: 'Recent activity' }))
    const userOpLinks = recent.getAllByRole('link', { name: 'Open UserOperation on Plether Insights' })
    expect(userOpLinks[0]).toHaveAttribute('href', `https://insights.plether.com/sponsored?op=${USER_OPERATION_HASH}`)
    expect(userOpLinks[1]).toHaveAttribute(
      'href',
      `https://insights.plether.com/trading-accounts/${identityMocks.accountAddress.toLowerCase()}?op=${ethUserOpHash}#operations`,
    )
    const recentTxLinks = recent.getAllByRole('link', { name: 'Open transaction on Plether Insights' })
    expect(recentTxLinks.length).toBeGreaterThanOrEqual(2)
    expect(recentTxLinks[0]).toHaveTextContent(`${TRANSACTION_HASH.slice(0, 6)}…${TRANSACTION_HASH.slice(-4)}`)
    expect(recent.getAllByRole('button', { name: 'Copy tx hash' }).length).toBeGreaterThanOrEqual(2)
  })

  it('filters recent activity when more than three completed attempts exist', () => {
    kernelActivity.attempts = [
      kernelAttempt({
        phase: 'included',
        action: 'deposit',
        userOperationHash: `0x${'01'.repeat(32)}` as Hex,
        receipt: { success: true, actualGasCost: 1n, logs: [], receipt: { transactionHash: TRANSACTION_HASH } } as unknown as KernelOperationAttempt['receipt'],
      }),
      kernelAttempt({
        phase: 'included',
        action: 'place-order',
        userOperationHash: `0x${'02'.repeat(32)}` as Hex,
        receipt: { success: false, actualGasCost: 1n, logs: [], receipt: { transactionHash: TRANSACTION_HASH } } as unknown as KernelOperationAttempt['receipt'],
      }),
      kernelAttempt({
        phase: 'sponsorship_expired',
        action: 'withdraw',
        userOperationHash: `0x${'03'.repeat(32)}` as Hex,
      }),
      kernelAttempt({
        phase: 'included',
        action: 'add-margin',
        userOperationHash: `0x${'04'.repeat(32)}` as Hex,
        receipt: { success: true, actualGasCost: 1n, logs: [], receipt: { transactionHash: TRANSACTION_HASH } } as unknown as KernelOperationAttempt['receipt'],
      }),
    ]

    render(<PerpsAaRuntimeContext value={kernelRuntime}><SponsoredOperationHistoryButton /></PerpsAaRuntimeContext>)
    fireEvent.click(screen.getByRole('button', { name: 'Open Trading Account activity.' }))
    const recent = within(screen.getByRole('region', { name: 'Recent activity' }))

    expect(recent.getByText('Deposit margin')).toBeInTheDocument()
    expect(recent.getByText('Commit order')).toBeInTheDocument()
    expect(recent.getByText('Withdraw margin')).toBeInTheDocument()

    fireEvent.click(recent.getByRole('button', { name: 'Failed' }))
    expect(recent.getByText('Commit order')).toBeInTheDocument()
    expect(recent.queryByText('Deposit margin')).not.toBeInTheDocument()
    expect(recent.queryByText('Withdraw margin')).not.toBeInTheDocument()

    fireEvent.click(recent.getByRole('button', { name: 'Other' }))
    expect(recent.getByText('Withdraw margin')).toBeInTheDocument()
    expect(recent.queryByText('Commit order')).not.toBeInTheDocument()
  })
})
