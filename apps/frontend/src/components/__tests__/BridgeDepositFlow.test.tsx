import { act, fireEvent, render, screen, within } from '@testing-library/react'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import type { Address } from 'viem'

const hookMocks = vi.hoisted(() => ({
  balances: {
    tokenBalances: new Map<string, bigint>(),
    getTokenBalance: vi.fn(),
    nativeBalance: 100_000_000_000_000_000n as bigint | undefined,
    isLoading: false,
    refetch: vi.fn(),
  },
  quoteState: {
    quote: undefined as Record<string, unknown> | undefined,
    error: undefined as { message: string } | undefined,
    isLoading: false,
    isFetching: false,
    isDebouncing: false,
    isStale: false,
    priceImpact: null as { impactBps: number | null; level: 'normal' | 'warning' | 'confirm' | 'blocked' } | null,
    refetch: vi.fn(),
  },
  chainId: 8453,
}))

vi.mock('../../config/wagmi', () => ({ anvil: { id: 31337 } }))

vi.mock('wagmi', () => ({
  useChainId: () => hookMocks.chainId,
  useSwitchChain: () => ({ switchChainAsync: vi.fn(), isPending: false }),
}))

vi.mock('../../hooks/useBridgeBalances', () => ({
  useBridgeBalances: () => hookMocks.balances,
}))

vi.mock('../../hooks/useBridgeQuote', () => ({
  useBridgeQuote: () => hookMocks.quoteState,
}))

import * as registry from '../../bridge/registry'
import { BridgeRouteUnavailableError, type BridgeQuote, type BridgeRuntimeConfig } from '../../bridge/types'
import type { UseBridgeDepositResult } from '../../hooks/useBridgeDeposit'
import type { UseDepositAddressResult } from '../../hooks/useDepositAddress'
import { usePerpsUiStore } from '../../stores/perpsUiStore'
import { BridgeDepositFlow } from '../BridgeDepositFlow'
import { DepositAddressFlow } from '../DepositAddressFlow'
import { Modal } from '../ui/Modal'
import { WrongNetworkBanner } from '../wallet/WrongNetworkBanner'

const OWNER: Address = '0x1111111111111111111111111111111111111111'
const BASE_USDC: Address = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913'
const ROUTER: Address = '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE'

function sampleQuote(): BridgeQuote {
  const now = Date.now()
  return {
    id: 'q-ui',
    provider: 'lifi',
    tool: 'across',
    toolName: 'Across',
    fromChainId: 8453,
    toChainId: 42161,
    fromToken: BASE_USDC,
    toToken: registry.BRIDGE_DESTINATION_USDG_ADDRESS,
    fromAddress: OWNER,
    toAddress: OWNER,
    fromAmount: '100000000',
    toAmount: '99850000',
    toAmountMin: '99350000',
    approvalAddress: ROUTER,
    executionDurationSeconds: 15,
    gasCostsUsd: '0.02',
    feeCostsUsd: '0.10',
    fromAmountUsd: '100.00',
    toAmountUsd: '99.85',
    transactionRequest: { chainId: 8453, to: ROUTER, data: '0xdeadbeef', value: '0' },
    quotedAtMs: now,
    expiresAtMs: now + 30_000,
  }
}

function createDepositStub(overrides: Partial<UseBridgeDepositResult> = {}): UseBridgeDepositResult {
  return {
    stage: 'idle',
    pendingRecord: null,
    status: null,
    depositableAmount: 0n,
    creditedAmount: 0n,
    error: null,
    isBusy: false,
    executeBridge: vi.fn(async () => undefined),
    completeMarginDeposit: vi.fn(async () => undefined),
    dismissPending: vi.fn(async () => undefined),
    resetError: vi.fn(),
    restoreDestinationChainIfSwitched: vi.fn(),
    ...overrides,
  }
}

beforeEach(() => {
  vi.clearAllMocks()
  usePerpsUiStore.setState({ bridgeDepositModalOpen: false })
  hookMocks.chainId = 8453
  hookMocks.balances.tokenBalances = new Map([[BASE_USDC.toLowerCase(), 250_000_000n]])
  hookMocks.balances.getTokenBalance.mockImplementation((addr: Address) =>
    hookMocks.balances.tokenBalances.get(addr.toLowerCase()),
  )
  hookMocks.balances.nativeBalance = 100_000_000_000_000_000n
  hookMocks.quoteState.quote = sampleQuote() as unknown as Record<string, unknown>
  hookMocks.quoteState.error = undefined
  hookMocks.quoteState.isLoading = false
  hookMocks.quoteState.isStale = false
  hookMocks.quoteState.priceImpact = { impactBps: 15, level: 'normal' }
})

describe('BridgeDepositFlow', () => {
  it('only offers a separate wallet funding route for an unavailable mainnet quote', () => {
    const build = vi.spyOn(registry, 'isBridgeDepositBuildEnabled').mockReturnValue(false)
    const config: BridgeRuntimeConfig = {
      enabled: true, provider: 'lifi', destinationChainId: 42161,
      destinationToken: registry.BRIDGE_DESTINATION_USDG_ADDRESS, allowedOriginChainIds: [8453],
      defaultSlippageBps: 25, maxSlippageBps: 50, priceImpactWarningBps: 30,
      priceImpactConfirmBps: 100, priceImpactBlockBps: 200, quoteTtlMs: 30_000,
    }
    const deposit = createDepositStub()
    const flow = () => (
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        bridgeConfig={config}
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={deposit}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />
    )
    try {
      hookMocks.quoteState.quote = undefined
      hookMocks.quoteState.error = new BridgeRouteUnavailableError()
      const { rerender } = render(flow())
      fireEvent.change(screen.getByLabelText('Amount'), { target: { value: '100' } })
      const alternative = () => screen.queryByRole('link', { name: /Bitpont/ })
      expect(alternative()).toBeNull()
      build.mockReturnValue(true)
      rerender(flow())
      expect(alternative()).toHaveAttribute('href', 'https://www.bitpont.com/bridge/base/usdc/arbitrum/usdg/')
      expect(alternative()).toHaveAttribute('rel', 'noopener noreferrer')
      expect(screen.getByText(/Owner Wallet.*separately/)).toBeVisible()
      expect(deposit.executeBridge).not.toHaveBeenCalled()

      hookMocks.balances.isLoading = true
      rerender(flow())
      expect(alternative()).toBeNull()
      hookMocks.balances.isLoading = false
      hookMocks.balances.nativeBalance = undefined
      rerender(flow())
      expect(alternative()).toBeNull()
      hookMocks.balances.nativeBalance = 0n
      rerender(flow())
      expect(alternative()).toBeNull()
      hookMocks.balances.nativeBalance = 100_000_000_000_000_000n
      hookMocks.balances.getTokenBalance.mockReturnValueOnce(undefined)
      rerender(flow())
      expect(alternative()).toBeNull()
      hookMocks.balances.getTokenBalance.mockReturnValueOnce(99_000_000n)
      rerender(flow())
      expect(alternative()).toBeNull()
      rerender(flow())
      expect(alternative()).toBeVisible()
      expect(screen.getByText(/Bitpont can earn fees/)).toBeVisible()
      hookMocks.quoteState.error = { message: 'Invalid quote' }
      rerender(flow())
      expect(alternative()).toBeNull()
    } finally {
      build.mockRestore()
    }
  })

  it('renders a stable Route placeholder before an amount is entered', () => {
    hookMocks.quoteState.quote = undefined
    hookMocks.quoteState.priceImpact = null
    render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub()}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    expect(screen.getByText('Route')).toBeVisible()
    expect(screen.getByText('Enter an amount to preview')).toBeVisible()
    expect(screen.getByText('Estimated received')).toBeVisible()
    expect(screen.getByText('Arbitrum One · Owner Wallet → Margin')).toBeVisible()
  })

  it('requires explicit confirmation for 1%–2% price impact and blocks above 2%', () => {
    hookMocks.quoteState.priceImpact = { impactBps: 145, level: 'confirm' }
    const deposit = createDepositStub()
    const { rerender } = render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={deposit}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    fireEvent.change(screen.getByLabelText('Amount'), { target: { value: '100' } })
    const submitBtn = screen.getByRole('button', { name: /^Bridge USDC$/i })
    expect(submitBtn).toBeDisabled()

    fireEvent.click(screen.getByRole('checkbox'))
    expect(submitBtn).toBeEnabled()
    fireEvent.click(submitBtn)
    expect(deposit.executeBridge).toHaveBeenCalledTimes(1)

    hookMocks.quoteState.priceImpact = { impactBps: 240, level: 'blocked' }
    rerender(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={deposit}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )
    expect(screen.getByText(/exceeds the 2\.00% safety limit/i)).toBeVisible()
    expect(screen.getByRole('button', { name: /^Bridge USDC$/i })).toBeDisabled()
  })

  it('opens custom network and stablecoin icon listboxes and switches selections', () => {
    render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub()}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    fireEvent.click(screen.getByRole('combobox', { name: 'From network' }))
    const networkListbox = screen.getByRole('listbox')
    expect(networkListbox).toHaveClass('popover-enter', 'popover-enter-bottom', 'motion-reduce:animate-none')
    expect(networkListbox).toHaveAttribute('data-menu-placement', 'bottom')
    fireEvent.click(within(networkListbox).getByRole('button', { name: /Ethereum/i }))
    expect(screen.getByRole('combobox', { name: 'From network' })).toHaveTextContent('Ethereum')
    // Even while connected to Base (8453), CTA stays directly actionable (chain switch runs automatically on submit).
    expect(screen.queryByRole('button', { name: /Switch to Ethereum/i })).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: /^Bridge /i })).toBeInTheDocument()

    fireEvent.click(screen.getByRole('combobox', { name: 'Stablecoin' }))
    const tokenListbox = screen.getByRole('listbox')
    expect(tokenListbox).toHaveClass('popover-enter', 'popover-enter-bottom', 'motion-reduce:animate-none')
    expect(tokenListbox).toHaveAttribute('data-menu-placement', 'bottom')
    fireEvent.click(within(tokenListbox).getByRole('button', { name: /USDT/i }))
    expect(screen.getByRole('combobox', { name: 'Stablecoin' })).toHaveTextContent('USDT')
  })

  it('sorts non-zero stablecoin balances to the top across 6- and 18-decimal tokens and auto-selects the largest balance', () => {
    const ethUsdg = '0xe343167631d89B6Ffc58B88d6b7fB0228795491D'
    const ethUsdc = '0xA0b86991c6218b36c1d19D4a2e9Eb0cE3606eB48'
    const ethDai = '0x6B175474E89094C44Da98b954EedeAC495271d0F'
    hookMocks.chainId = 1
    hookMocks.balances.tokenBalances = new Map([
      [ethUsdg.toLowerCase(), 0n],
      [ethUsdc.toLowerCase(), 40_000_000n], // 40.00 USDC (6 decimals)
      [ethDai.toLowerCase(), 15_000_000_000_000_000_000n], // 15.00 DAI (18 decimals)
    ])

    render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={1}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub()}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    // Auto-selects the highest non-zero stablecoin (40.00 USDC > 15.00 DAI > 0.00 USDG).
    expect(screen.getByRole('combobox', { name: 'Stablecoin' })).toHaveTextContent('USDC')
    expect(screen.getByRole('combobox', { name: 'Stablecoin' })).toHaveTextContent('40.00')

    fireEvent.click(screen.getByRole('combobox', { name: 'Stablecoin' }))
    const options = within(screen.getByRole('listbox')).getAllByRole('option')
    expect(options[0]).toHaveTextContent('USDC')
    expect(options[0]).toHaveTextContent('40.00')
    expect(options[1]).toHaveTextContent('DAI')
    expect(options[1]).toHaveTextContent('15.00')
    expect(options[2]).toHaveTextContent('USDG')
  })

  it('offers 1-click Arbitrum swap recovery on PARTIAL delivery and margin handoff on ready_to_deposit', () => {
    const completeMarginDeposit = vi.fn(async () => undefined)
    const dismissPending = vi.fn(async () => undefined)
    const pendingRecord = {
      ownerAddress: OWNER,
      originTxHash: `0x${'aa'.repeat(32)}` as const,
      fromChainId: 8453 as const,
      fromToken: BASE_USDC,
      fromTokenSymbol: 'USDC',
      fromTokenDecimals: 6,
      fromAmount: '100000000',
      tool: 'across',
      toolName: 'Across',
      expectedUsdgAmount: '99850000',
      expectedUsdgMin: '99350000',
      preBridgeArbUsdgBalance: '0',
      createdAtMs: Date.now(),
    }

    const { rerender } = render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={42161}
        isConnected
        ownerArbUsdgBalance={99_850_000n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub({
          stage: 'ready_to_deposit',
          pendingRecord,
          depositableAmount: 99_850_000n,
          completeMarginDeposit,
        })}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    fireEvent.click(screen.getByRole('button', { name: /^Deposit to margin$/i }))
    expect(completeMarginDeposit).toHaveBeenCalledTimes(1)

    rerender(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={42161}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub({
          stage: 'partial_received',
          pendingRecord,
          dismissPending,
          status: {
            status: 'DONE',
            substatus: 'PARTIAL',
            sending: { txHash: pendingRecord.originTxHash, chainId: 8453 },
            receiving: {
              txHash: `0x${'bb'.repeat(32)}`,
              chainId: 42161,
              amount: '99800000',
              token: {
                address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831',
                symbol: 'USDC',
                decimals: 6,
              },
            },
          },
        })}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    fireEvent.click(screen.getByRole('button', { name: /Swap USDC to USDG/i }))
    expect(dismissPending).toHaveBeenCalledTimes(1)
  })

  it('shows 1-click atomic margin destination and CTA when BridgeDepositAdapter is configured', () => {
    const tradingAccount: Address = '0x2222222222222222222222222222222222222222'
    const adapter: Address = '0x4444444444444444444444444444444444444444'
    hookMocks.quoteState.quote = {
      ...sampleQuote(),
      depositMode: 'atomic_margin',
      beneficiary: tradingAccount,
      depositAdapterAddress: adapter,
    } as unknown as Record<string, unknown>

    render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        tradingAccountAddress={tradingAccount}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        bridgeConfig={{
          enabled: true,
          provider: 'lifi',
          depositMode: 'atomic_margin',
          depositAdapterAddress: adapter,
          destinationChainId: 42161,
          destinationToken: registry.BRIDGE_DESTINATION_USDG_ADDRESS,
          allowedOriginChainIds: [42161, 1, 8453, 10, 137, 56, 43114, 57073, 59144],
          defaultSlippageBps: 25,
          maxSlippageBps: 50,
          priceImpactWarningBps: 30,
          priceImpactConfirmBps: 100,
          priceImpactBlockBps: 200,
          quoteTtlMs: 30_000,
        }}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub()}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    fireEvent.change(screen.getByLabelText('Amount'), { target: { value: '100' } })
    expect(screen.getByText(/Arbitrum One · Margin Account \(1-click\)/i)).toBeVisible()
    expect(screen.getByRole('button', { name: /^Bridge & deposit$/i })).toBeEnabled()
  })

  it('formats entered and pasted bridge amounts when unfocused and shows raw digits while focused', () => {
    hookMocks.balances.tokenBalances = new Map([[BASE_USDC.toLowerCase(), 2_500_500_000n]])
    render(
      <BridgeDepositFlow
        ownerAddress={OWNER}
        connectedChainId={8453}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        bridgeDeposit={createDepositStub()}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    const amountInput = screen.getByLabelText('Amount')
    fireEvent.focus(amountInput)
    fireEvent.change(amountInput, { target: { value: '1500' } })
    expect(amountInput).toHaveValue('1500')

    fireEvent.blur(amountInput)
    expect(amountInput).toHaveValue('1 500')

    fireEvent.focus(amountInput)
    expect(amountInput).toHaveValue('1500')

    fireEvent.change(amountInput, { target: { value: '1,250.25' } })
    expect(amountInput).toHaveValue('1250.25')
    fireEvent.blur(amountInput)
    expect(amountInput).toHaveValue('1 250.25')

    fireEvent.click(screen.getByRole('button', { name: /Max:/i }))
    expect(amountInput).toHaveValue('2 500.5')
  })
})

describe('WrongNetworkBanner during Bridge Deposit modal', () => {
  it('suppresses the wrong-network warning on Base only while the Bridge Deposit modal is open', () => {
    hookMocks.chainId = 8453
    usePerpsUiStore.setState({ bridgeDepositModalOpen: true })
    const { rerender } = render(<WrongNetworkBanner />)
    expect(screen.queryByText(/Please connect to Ethereum Mainnet/i)).not.toBeInTheDocument()

    act(() => {
      usePerpsUiStore.setState({ bridgeDepositModalOpen: false })
    })
    rerender(<WrongNetworkBanner />)
    expect(screen.getByText(/Please connect to Ethereum Mainnet/i)).toBeVisible()
  })
})

function createDepositAddressStub(overrides: Partial<UseDepositAddressResult> = {}): UseDepositAddressResult {
  return {
    stage: 'idle',
    activeRecord: null,
    status: null,
    depositableAmount: 0n,
    creditedAmount: 0n,
    error: null,
    isBusy: false,
    generateDepositAddress: vi.fn(async () => undefined),
    completeMarginDeposit: vi.fn(async () => undefined),
    resetDepositAddress: vi.fn(async () => undefined),
    resetError: vi.fn(),
    ...overrides,
  }
}

describe('DepositAddressFlow (v2 Transfer / CEX)', () => {
  it('requires a valid Solana refund address when Solana is selected and renders QR + copyable address when active', () => {
    const generateDepositAddress = vi.fn(async () => undefined)
    const stub = createDepositAddressStub({ generateDepositAddress })
    const { rerender } = render(
      <DepositAddressFlow
        ownerAddress={OWNER}
        connectedChainId={42161}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        depositAddress={stub}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    // Default EVM (Base) enables Get deposit address without refund input.
    expect(screen.getByRole('button', { name: /Get deposit address/i })).toBeEnabled()

    // Switch to Solana -> requires valid Base58 refund address.
    fireEvent.click(screen.getByRole('combobox', { name: 'Send from network' }))
    fireEvent.click(within(screen.getByRole('listbox')).getByRole('button', { name: /Solana/i }))
    const submitBtn = screen.getByRole('button', { name: /Get deposit address/i })
    expect(submitBtn).toBeDisabled()

    fireEvent.change(screen.getByLabelText('Solana refund address'), {
      target: { value: 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ' },
    })
    expect(submitBtn).toBeEnabled()
    fireEvent.click(submitBtn)
    expect(generateDepositAddress).toHaveBeenCalledWith(expect.objectContaining({
      originChainId: 792703809,
      refundTo: 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ',
    }))

    // Active deposit address state shows QR SVG and exact deposit address.
    const activeAddress = '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY'
    rerender(
      <DepositAddressFlow
        ownerAddress={OWNER}
        connectedChainId={42161}
        isConnected
        ownerArbUsdgBalance={0n}
        usesGaslessMarginDeposit
        depositAddress={createDepositAddressStub({
          stage: 'awaiting_transfer',
          activeRecord: {
            ownerAddress: OWNER,
            originChainId: 792703809,
            originToken: 'EPjFWdd5AufqSSqeM2qN1xzybapC8G4wEGGkZwyTDt1v',
            originTokenSymbol: 'USDC',
            originTokenDecimals: 6,
            depositAddress: activeAddress,
            depositAddressType: 'open',
            requestId: `0x${'ab'.repeat(32)}`,
            refundTo: 'GThUX1Atko4tqhN2NaiTazWSeFWMuiUvfFnyJyUghFMJ',
            estimatedUsdgFormatted: '99.91',
            relayerFeeUsd: '0.07',
            gasFeeUsd: '0.001',
            timeEstimateSeconds: 1,
            preBridgeArbUsdgBalance: '0',
            createdAtMs: Date.now(),
            expiresAtMs: Date.now() + 86_400_000,
          },
        })}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    expect(screen.getByText(activeAddress)).toBeVisible()
    expect(screen.getByRole('img', { name: /Solana USDC deposit address QR code/i })).toBeVisible()
    expect(screen.getByText(/Send only/i)).toBeVisible()
  })

  it('portals network and token listboxes outside Modal dialog overflow without closing the modal on Escape or selection', () => {
    const onModalClose = vi.fn()
    render(
      <Modal isOpen onClose={onModalClose} title="Deposit">
        <DepositAddressFlow
          ownerAddress={OWNER}
          connectedChainId={42161}
          isConnected
          ownerArbUsdgBalance={0n}
          usesGaslessMarginDeposit
          depositAddress={createDepositAddressStub()}
          onConnect={vi.fn()}
          onClose={onModalClose}
        />
      </Modal>,
    )

    const dialog = screen.getByRole('dialog')
    fireEvent.click(screen.getByRole('combobox', { name: 'Send from network' }))
    const listbox = screen.getByRole('listbox')
    expect(dialog.contains(listbox)).toBe(false)
    expect(dialog.parentElement?.contains(listbox)).toBe(true)

    // Escape closes only the dropdown, not the enclosing Modal.
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('listbox')).not.toBeInTheDocument()
    expect(document.body.querySelector('[data-menu-state="exiting"]')).toHaveClass('popover-exit', 'pointer-events-none')
    expect(onModalClose).not.toHaveBeenCalled()

    // Reopen and pick Solana — modal remains open.
    fireEvent.click(screen.getByRole('combobox', { name: 'Send from network' }))
    fireEvent.click(within(screen.getByRole('listbox')).getByRole('button', { name: /Solana/i }))
    expect(screen.getByRole('combobox', { name: 'Send from network' })).toHaveTextContent('Solana')
    expect(onModalClose).not.toHaveBeenCalled()
  })

  it('renders the funds arrived view with 3-step progress and triggers margin handoff', () => {
    const completeMarginDeposit = vi.fn(async () => undefined)
    const activeRecord = {
      ownerAddress: OWNER,
      originChainId: 8453 as const,
      originToken: BASE_USDC,
      originTokenSymbol: 'USDC',
      originTokenDecimals: 6,
      depositAddress: '0xA3a94f91e9073343589013950D8ceE140651F849',
      depositAddressType: 'open' as const,
      requestId: `0x${'ab'.repeat(32)}`,
      refundTo: OWNER,
      estimatedUsdgFormatted: '99.92',
      relayerFeeUsd: '0.06',
      gasFeeUsd: '0.001',
      timeEstimateSeconds: 1,
      preBridgeArbUsdgBalance: '0',
      createdAtMs: Date.now(),
      expiresAtMs: Date.now() + 86_400_000,
    }

    render(
      <DepositAddressFlow
        ownerAddress={OWNER}
        connectedChainId={42161}
        isConnected
        ownerArbUsdgBalance={249_820_000n}
        usesGaslessMarginDeposit
        depositAddress={createDepositAddressStub({
          stage: 'ready_to_deposit',
          activeRecord,
          status: {
            provider: 'relay',
            status: 'success',
            requestId: activeRecord.requestId,
            originTxHash: `0x${'ab'.repeat(32)}`,
            destinationTxHash: `0x${'cd'.repeat(32)}`,
            receivedUsdgAmount: '249820000',
            revertReason: null,
            updatedAtMs: Date.now(),
          },
          depositableAmount: 249_820_000n,
          completeMarginDeposit,
        })}
        onConnect={vi.fn()}
        onClose={vi.fn()}
      />,
    )

    expect(screen.getByText('Funds arrived')).toBeVisible()
    expect(screen.getByText(/arrived in your Owner Wallet/i)).toBeVisible()
    expect(screen.getByText(/Received USDC on Base/i)).toBeVisible()
    expect(screen.getByText(/Settled 249\.82 USDG to Owner Wallet/i)).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: /^Deposit to margin$/i }))
    expect(completeMarginDeposit).toHaveBeenCalledTimes(1)
  })
})
