import { useState } from 'react'
import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, userEvent, waitFor, within } from 'storybook/test'
import { formatUnits, type Address } from 'viem'
import { Button, Input, Modal, ModalActions, ModalStatusCard, SegmentedTabs, TokenAmount, TokenLabel, TransactionHashLink } from '../components/ui'
import { useContentTransition } from '../hooks/useContentTransition'
import { BridgeNetworkIcon } from '../components/BridgeNetworkIcon'
import { BridgeNetworkSelect } from '../components/BridgeNetworkSelect'
import { BridgeProgressCard } from '../components/BridgeProgressCard'
import { BridgeQuoteSummary } from '../components/BridgeQuoteSummary'
import { BridgeTokenIcon } from '../components/BridgeTokenIcon'
import { BridgeTokenSelect } from '../components/BridgeTokenSelect'
import { DepositAddressFlow } from '../components/DepositAddressFlow'
import {
  BRIDGE_DESTINATION_USDG_ADDRESS,
  BRIDGE_ORIGIN_CHAINS,
  getBridgeChain,
  getBridgeToken,
  RELAY_SOLANA_CHAIN_ID,
} from '../bridge/registry'
import type { ActiveDepositAddressRecord, BridgeOriginChainId, BridgeQuote, PendingBridgeRecord } from '../bridge/types'
import { formatBridgeTokenAmount, parseBridgeTokenInput } from '../bridge/validation'
import type { BridgeDepositStage } from '../hooks/useBridgeDeposit'
import type { DepositAddressStage, UseDepositAddressResult } from '../hooks/useDepositAddress'

const OWNER = '0x1111111111111111111111111111111111111111' as const
const TRADING_ACCOUNT = '0x2222222222222222222222222222222222222222' as const
const ADAPTER = '0x4444444444444444444444444444444444444444' as const
const BASE_USDC = '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913' as const
const ROUTER = '0x1231DEB6f5749EF6cE6943a275A1D3E7486F4EaE' as const

const sampleQuote: BridgeQuote = {
  id: 'story-quote',
  provider: 'lifi',
  depositMode: 'atomic_margin',
  beneficiary: TRADING_ACCOUNT,
  depositAdapterAddress: ADAPTER,
  tool: 'across',
  toolName: 'Across',
  fromChainId: 8453,
  toChainId: 42161,
  fromToken: BASE_USDC,
  toToken: BRIDGE_DESTINATION_USDG_ADDRESS,
  fromAddress: OWNER,
  toAddress: OWNER,
  fromAmount: '500000000',
  toAmount: '499250000',
  toAmountMin: '496750000',
  approvalAddress: ROUTER,
  executionDurationSeconds: 15,
  gasCostsUsd: '0.02',
  feeCostsUsd: '0.18',
  fromAmountUsd: '500.00',
  toAmountUsd: '499.25',
  transactionRequest: { chainId: 8453, to: ROUTER, data: '0xdeadbeef', value: '0' },
  quotedAtMs: 1_796_730_000_000,
  expiresAtMs: 1_796_730_030_000,
}

const samplePendingRecord: PendingBridgeRecord = {
  ownerAddress: OWNER,
  depositMode: 'atomic_margin',
  beneficiary: TRADING_ACCOUNT,
  depositAdapterAddress: ADAPTER,
  originTxHash: `0x${'ab'.repeat(32)}`,
  fromChainId: 8453,
  fromToken: BASE_USDC,
  fromTokenSymbol: 'USDC',
  fromTokenDecimals: 6,
  fromAmount: '500000000',
  tool: 'across',
  toolName: 'Across',
  expectedUsdgAmount: '499250000',
  expectedUsdgMin: '496750000',
  preBridgeArbUsdgBalance: '0',
  createdAtMs: 1_796_730_000_000,
}

function InteractiveDepositModalPreview() {
  const [tab, setTab] = useState<'direct' | 'bridge' | 'transfer'>('bridge')
  const [chainId, setChainId] = useState<BridgeOriginChainId>(8453)
  const chain = getBridgeChain(chainId) ?? BRIDGE_ORIGIN_CHAINS[0]
  const [tokenAddr, setTokenAddr] = useState<Address>(chain.tokens[0].address)
  const token = getBridgeToken(chain.chainId, tokenAddr) ?? chain.tokens[0]
  const [amount, setAmount] = useState('500')
  const [directAmount, setDirectAmount] = useState('500')
  const [directConfirmedAmount, setDirectConfirmedAmount] = useState<string | null>(null)
  const [slippageBps, setSlippageBps] = useState(25)
  const [highImpactConfirmed, setHighImpactConfirmed] = useState(false)
  const [stage, setStage] = useState<BridgeDepositStage>('idle')
  const [depositAddrStage, setDepositAddrStage] = useState<DepositAddressStage>('idle')
  const [depositAddrRecord, setDepositAddrRecord] = useState<ActiveDepositAddressRecord | null>(null)

  const storyDepositAddressStub: UseDepositAddressResult = {
    stage: depositAddrStage,
    activeRecord: depositAddrRecord,
    status: depositAddrRecord
      ? {
          provider: 'relay',
          status:
            depositAddrStage === 'ready_to_deposit' || depositAddrStage === 'completed'
              ? 'success'
              : depositAddrStage === 'processing'
                ? 'pending'
                : 'waiting',
          requestId: depositAddrRecord.requestId,
          originTxHash:
            depositAddrStage === 'processing' || depositAddrStage === 'ready_to_deposit' || depositAddrStage === 'completed'
              ? `0x${'ab'.repeat(32)}`
              : undefined,
          destinationTxHash: depositAddrStage === 'ready_to_deposit' || depositAddrStage === 'completed'
            ? `0x${'cd'.repeat(32)}`
            : undefined,
          receivedUsdgAmount: '249820000',
          revertReason: null,
          updatedAtMs: 1_796_730_000_000,
        }
      : null,
    depositableAmount: depositAddrStage === 'ready_to_deposit' ? 249_820_000n : 0n,
    creditedAmount: depositAddrStage === 'completed' ? 249_820_000n : 0n,
    error: null,
    isBusy: false,
    generateDepositAddress: async ({ originChainId, originToken, refundTo }) => {
      const isSol = originChainId === RELAY_SOLANA_CHAIN_ID
      const isTron = originChainId === 728126428
      setDepositAddrRecord({
        ownerAddress: OWNER,
        originChainId,
        originToken,
        originTokenSymbol: isTron ? 'USDT' : 'USDC',
        originTokenDecimals: 6,
        depositAddress: isSol
          ? '7TWyMToy7DVxiN19GAj35uj2eVu1LpxtG3auTKmoRraY'
          : isTron
            ? 'TRpLooMdduhyZ1ggyyfutnVUKb8Y9iaHTv'
            : '0xA3a94f91e9073343589013950D8ceE140651F849',
        depositAddressType: 'open',
        requestId: `0x${'ab'.repeat(32)}`,
        refundTo: refundTo ?? OWNER,
        estimatedUsdgFormatted: '99.92',
        relayerFeeUsd: '0.06',
        gasFeeUsd: '0.001',
        timeEstimateSeconds: 1,
        preBridgeArbUsdgBalance: '0',
        createdAtMs: 1_796_730_000_000,
        expiresAtMs: 1_797_334_800_000,
      })
      setDepositAddrStage('awaiting_transfer')
    },
    completeMarginDeposit: async () => {
      setDepositAddrStage('completed')
    },
    resetDepositAddress: async () => {
      setDepositAddrRecord(null)
      setDepositAddrStage('idle')
    },
    resetError: () => {},
  }

  const balances = new Map<string, bigint>(
    chain.tokens.map((t, index) => [
      t.address.toLowerCase(),
      (index === 0 ? 1_250n : 400n) * 10n ** BigInt(t.decimals),
    ]),
  )
  const selectedBalance = balances.get(token.address.toLowerCase()) ?? 0n
  const parsedAmount = parseBridgeTokenInput(amount, token.decimals)
  const isNativeUsdgOft = token.symbol === 'USDG'
  const normalizedUsdg = parsedAmount > 0n
    ? (parsedAmount * 1_000_000n) / 10n ** BigInt(token.decimals)
    : 0n
  const feeBps = isNativeUsdgOft ? 0n : chain.isSameChainSwap ? 8n : 15n
  const expectedUsdg = normalizedUsdg > 0n ? (normalizedUsdg * (10_000n - feeBps)) / 10_000n : 0n
  const minUsdg = expectedUsdg > 0n ? (expectedUsdg * BigInt(10_000 - slippageBps)) / 10_000n : 0n
  const dynamicQuote: BridgeQuote | undefined = parsedAmount > 0n
    ? {
        ...sampleQuote,
        fromChainId: chain.chainId,
        fromToken: token.address,
        fromAmount: parsedAmount.toString(),
        toAmount: expectedUsdg.toString(),
        toAmountMin: minUsdg.toString(),
        tool: isNativeUsdgOft ? 'stargateV2' : chain.isSameChainSwap ? 'odos' : 'across',
        toolName: isNativeUsdgOft ? 'Stargate / LayerZero OFT' : chain.isSameChainSwap ? 'Odos (Arbitrum)' : 'Across + Uniswap',
        executionDurationSeconds: chain.isSameChainSwap ? 5 : isNativeUsdgOft ? 35 : 15,
        fromAmountUsd: Number(formatUnits(normalizedUsdg, 6)).toFixed(2),
        toAmountUsd: Number(formatUnits(expectedUsdg, 6)).toFixed(2),
      }
    : undefined

  const contentKey = tab === 'direct' && directConfirmedAmount ? 'direct-confirmed' : tab
  const contentTransition = useContentTransition(contentKey)
  const displayedView = contentTransition.displayedKey

  return (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" scrollResetKey={displayedView} onClose={() => {}}>
        <div className="space-y-4 sm:space-y-5">
          <SegmentedTabs
            ariaLabel="Deposit funding method"
            value={tab}
            tabs={[
              { id: 'direct', label: 'Arbitrum USDG' },
              { id: 'bridge', label: 'Bridge / Swap' },
              { id: 'transfer', label: 'Transfer / CEX' },
            ]}
            onChange={(nextTab) => {
              setTab(nextTab)
              setStage('idle')
              if (nextTab === 'direct') {
                setDirectConfirmedAmount(null)
              }
            }}
          />

          <div
            data-modal-content-transition={contentTransition.phase}
            className={contentTransition.className}
          >
          {displayedView === 'direct' || displayedView === 'direct-confirmed' ? (
            displayedView === 'direct-confirmed' && directConfirmedAmount ? (
              <div className="space-y-4">
                <ModalStatusCard
                  tone="success"
                  title="Margin Account funded"
                  description={`${directConfirmedAmount} USDG has been deposited into your Plether Margin Account and is available to trade.`}
                />
                <div className="flex items-center justify-between border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
                  <span className="text-content-secondary">Arbitrum transaction</span>
                  <TransactionHashLink
                    hash={`0x${'cd'.repeat(32)}`}
                    href={`https://arbiscan.io/tx/0x${'cd'.repeat(32)}`}
                    ariaLabel="Open Arbitrum transaction on explorer"
                  />
                </div>
                <ModalActions
                  primary={
                    <Button
                      type="button"
                      variant="accent"
                      onClick={() => { setDirectConfirmedAmount(null) }}
                    >
                      Start trading
                    </Button>
                  }
                />
              </div>
            ) : (
              <div className="space-y-4">
                <p className="text-sm leading-6 text-content-secondary">
                  Authorize USDG from the Owner Wallet, then deposit it atomically into the Plether Trading Account Margin Account. Plether sponsors network gas; USDG protocol costs still apply.
                </p>
                <div className="space-y-2">
                  <Input
                    label="Amount"
                    value={directAmount}
                    onChange={(event) => {
                      if (event.target.value === '' || /^\d*(?:\.\d*)?$/.test(event.target.value)) {
                        setDirectAmount(event.target.value)
                      }
                    }}
                    rightElement={
                      <span className="inline-flex items-center gap-1.5">
                        <BridgeTokenIcon symbol="USDG" size={18} />
                        <TokenLabel token="USDG" />
                      </span>
                    }
                  />
                  <div className="flex justify-end">
                    <button
                      type="button"
                      className="cursor-pointer inline-flex items-center gap-1 text-xs font-semibold text-content-secondary hover:text-brand-peach"
                      onClick={() => { setDirectAmount('1250') }}
                    >
                      <span>Max:</span>
                      <TokenAmount token="USDG" amount="1,250.00" />
                    </button>
                  </div>
                </div>
                <div className="space-y-2 border border-brand-border/20 bg-app-bg p-4 text-xs">
                  <div className="flex items-center justify-between gap-3">
                    <span className="text-content-secondary">Available to trade</span>
                    <span className="font-semibold text-content-primary">
                      <TokenAmount token="USDG" amount="420.00" />
                    </span>
                  </div>
                  <div className="flex items-center justify-between gap-3">
                    <span className="text-content-secondary">Destination</span>
                    <span className="inline-flex items-center gap-1.5 text-content-primary">
                      <BridgeNetworkIcon chainId={42161} size={14} />
                      <span>Arbitrum One · Margin Account</span>
                    </span>
                  </div>
                  <div className="flex items-center justify-between gap-3">
                    <span className="text-content-secondary">Network gas</span>
                    <span className="font-semibold text-positive">Sponsored by Plether</span>
                  </div>
                </div>
                <ModalActions
                  secondary={<Button type="button" variant="secondary">Cancel</Button>}
                  primary={
                    <Button
                      type="button"
                      variant="accent"
                      disabled={parseBridgeTokenInput(directAmount, 6) <= 0n}
                      onClick={() => {
                        const parsed = parseBridgeTokenInput(directAmount, 6)
                        if (parsed > 0n) {
                          setDirectConfirmedAmount(formatBridgeTokenAmount(parsed, 6))
                        }
                      }}
                    >
                      Deposit
                    </Button>
                  }
                />
              </div>
            )
          ) : displayedView === 'transfer' ? (
            <div className="space-y-3">
              <DepositAddressFlow
                ownerAddress={OWNER}
                connectedChainId={42161}
                isConnected
                ownerArbUsdgBalance={0n}
                usesGaslessMarginDeposit
                depositAddress={storyDepositAddressStub}
                onConnect={() => {}}
                onClose={() => {
                  setDepositAddrRecord(null)
                  setDepositAddrStage('idle')
                }}
              />
              {depositAddrStage === 'awaiting_transfer' || depositAddrStage === 'processing' ? (
                <div className="flex flex-wrap items-center justify-between gap-2 border border-dashed border-brand-border/30 bg-app-bg/60 px-3 py-2 text-xs text-content-secondary">
                  <span>Storybook preview:</span>
                  <div className="flex items-center gap-2">
                    {depositAddrStage === 'awaiting_transfer' ? (
                      <button
                        type="button"
                        onClick={() => { setDepositAddrStage('processing') }}
                        className="cursor-pointer border border-brand-border/30 px-2 py-1 text-xs font-medium text-content-primary hover:border-brand-peach hover:text-brand-peach"
                      >
                        Simulate incoming
                      </button>
                    ) : null}
                    <button
                      type="button"
                      onClick={() => { setDepositAddrStage('ready_to_deposit') }}
                      className="cursor-pointer border border-positive/40 bg-positive/10 px-2 py-1 text-xs font-medium text-positive hover:bg-positive/20"
                    >
                      Simulate funds arrived
                    </button>
                  </div>
                </div>
              ) : null}
            </div>
          ) : stage !== 'idle' ? (
            <BridgeProgressCard
              stage={stage}
              pendingRecord={{
                ...samplePendingRecord,
                fromChainId: chain.chainId,
                fromToken: token.address,
                fromTokenSymbol: token.symbol,
                fromTokenDecimals: token.decimals,
                fromAmount: parsedAmount.toString(),
                toolName: dynamicQuote?.toolName ?? 'Across',
              }}
              status={{
                status: stage === 'ready_to_deposit' || stage === 'completed' ? 'DONE' : 'PENDING',
                substatus: stage === 'ready_to_deposit' || stage === 'completed' ? 'COMPLETED' : 'WAIT_DESTINATION_TRANSACTION',
                sending: { txHash: samplePendingRecord.originTxHash, chainId: chain.chainId },
                receiving: stage === 'ready_to_deposit' || stage === 'completed'
                  ? {
                      txHash: `0x${'cd'.repeat(32)}`,
                      chainId: 42161,
                      amount: expectedUsdg.toString(),
                      token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
                    }
                  : undefined,
              }}
              depositableAmount={expectedUsdg}
              creditedAmount={stage === 'completed' ? expectedUsdg : 0n}
              error={null}
              connectedChainId={42161}
              usesGaslessMarginDeposit
              onCompleteMarginDeposit={() => { setStage('completed') }}
              onRecoverPartialToken={() => { setStage('idle') }}
              onDismiss={() => { setStage('idle') }}
              onCloseModal={() => { setStage('idle') }}
            />
          ) : (
            <div className="space-y-4">
              <p className="text-sm leading-6 text-content-secondary">
                {chain.isSameChainSwap
                  ? 'Swap an Arbitrum stablecoin and deposit USDG straight into your Margin Account in one transaction.'
                  : 'Bridge any supported EVM stablecoin straight into your Arbitrum Margin Account in one click — no Arbitrum ETH required.'}
              </p>

              <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
                <BridgeNetworkSelect
                  chains={BRIDGE_ORIGIN_CHAINS}
                  value={chain.chainId}
                  onChange={(next) => {
                    const nextChain = getBridgeChain(next)
                    setChainId(next)
                    if (nextChain?.tokens[0]) setTokenAddr(nextChain.tokens[0].address)
                  }}
                />
                <BridgeTokenSelect
                  tokens={chain.tokens}
                  value={token.address}
                  balances={balances}
                  onChange={setTokenAddr}
                />
              </div>

              <div className="space-y-2">
                <Input
                  label="Amount"
                  value={amount}
                  onChange={(event) => {
                    if (event.target.value === '' || /^\d*(?:\.\d*)?$/.test(event.target.value)) {
                      setAmount(event.target.value)
                    }
                  }}
                  rightElement={
                    <span className="inline-flex items-center gap-1.5">
                      <BridgeTokenIcon symbol={token.symbol} size={18} />
                      <TokenLabel token={token.symbol} />
                    </span>
                  }
                />
                <div className="flex items-center justify-between gap-2 text-xs text-content-secondary">
                  <label className="inline-flex items-center gap-1.5">
                    <span>Max slippage</span>
                    <select
                      aria-label="Max bridge slippage"
                      value={slippageBps}
                      onChange={(event) => { setSlippageBps(Number(event.target.value)) }}
                      className="border border-brand-border/25 bg-app-bg px-2 py-0.5 text-xs font-medium text-content-primary"
                    >
                      {[10, 25, 50].map((bps) => (
                        <option key={bps} value={bps} className="bg-app-bg">
                          {(bps / 100).toFixed(2)}%
                        </option>
                      ))}
                    </select>
                  </label>
                  <button
                    type="button"
                    className="cursor-pointer inline-flex shrink-0 items-center gap-1 font-semibold text-content-secondary hover:text-brand-peach"
                    onClick={() => { setAmount(formatUnits(selectedBalance, token.decimals)) }}
                  >
                    <span>Max:</span>
                    <TokenAmount token={token.symbol} amount={formatBridgeTokenAmount(selectedBalance, token.decimals)} />
                  </button>
                </div>
              </div>

              <BridgeQuoteSummary
                quote={dynamicQuote}
                priceImpact={{ impactBps: Number(feeBps), level: 'normal' }}
                isLoading={false}
                isFetching={false}
                isStale={false}
                highImpactConfirmed={highImpactConfirmed}
                onHighImpactConfirmedChange={setHighImpactConfirmed}
                onRefresh={() => {}}
              />

              <ModalActions
                secondary={<Button type="button" variant="secondary">Cancel</Button>}
                primary={
                  <Button
                    type="button"
                    variant="accent"
                    disabled={!dynamicQuote}
                    onClick={() => { setStage('completed') }}
                  >
                    {chain.isSameChainSwap
                      ? 'Swap & deposit'
                      : 'Bridge & deposit'}
                  </Button>
                }
              />
            </div>
          )}
          </div>
        </div>
      </Modal>
    </div>
  )
}

const meta: Meta<typeof BridgeProgressCard> = {
  title: 'Perps/Bridge Deposit',
  component: BridgeProgressCard,
  parameters: {
    layout: 'fullscreen',
    controls: { disable: true },
  },
}

export default meta
type Story = StoryObj<typeof meta>

export const FullDepositModal: Story = {
  render: () => <InteractiveDepositModalPreview />,
  play: async ({ canvasElement }) => {
    const doc = canvasElement.ownerDocument
    const dialog = await waitFor(() => within(doc.body).getByRole('dialog', { name: 'Deposit margin' }))
    const modal = within(dialog)

    const indicator = dialog.querySelector('[data-segmented-tab-indicator]') as HTMLElement | null
    if (!indicator) throw new Error('Deposit tab indicator not found')

    const bridgeTab = modal.getByRole('tab', { name: 'Bridge / Swap' })
    const transferTab = modal.getByRole('tab', { name: 'Transfer / CEX' })
    const directTab = modal.getByRole('tab', { name: 'Arbitrum USDG' })

    const expectAlignedWith = (tabButton: HTMLElement) => {
      const indicatorRect = indicator.getBoundingClientRect()
      const tabRect = tabButton.getBoundingClientRect()
      expect(Math.abs(indicatorRect.left - tabRect.left)).toBeLessThan(1.5)
      expect(Math.abs(indicatorRect.right - tabRect.right)).toBeLessThan(1.5)
    }

    expectAlignedWith(bridgeTab)

    await userEvent.click(transferTab)
    expect(transferTab).toHaveAttribute('aria-selected', 'true')
    await waitFor(() => {
      expectAlignedWith(transferTab)
      const content = dialog.querySelector('[data-modal-content-transition]')
      expect(content).toHaveAttribute('data-modal-content-transition', 'visible')
    })

    await userEvent.click(directTab)
    expect(directTab).toHaveAttribute('aria-selected', 'true')
    await waitFor(() => {
      expectAlignedWith(directTab)
      expect(modal.getByRole('button', { name: 'Deposit' })).toBeVisible()
    })
  },
}

export const BridgeSwapQuote: Story = {
  render: () => <InteractiveDepositModalPreview />,
}

export const QuoteHighImpactConfirm: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <BridgeQuoteSummary
          quote={{ ...sampleQuote, toAmountUsd: '493.00', toAmount: '493000000', toAmountMin: '490500000' }}
          priceImpact={{ impactBps: 140, level: 'confirm' }}
          isLoading={false}
          isFetching={false}
          isStale={false}
          highImpactConfirmed={false}
          onHighImpactConfirmedChange={() => {}}
          onRefresh={() => {}}
        />
      </Modal>
    </div>
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement.ownerDocument.body)
    await expect(canvas.getByText(/High price impact \(1\.40%\)/i)).toBeVisible()
    await userEvent.click(canvas.getByRole('checkbox'))
  },
}

export const BridgingInProgress: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <BridgeProgressCard
          stage="bridging"
          pendingRecord={samplePendingRecord}
          status={{
            status: 'PENDING',
            substatus: 'WAIT_DESTINATION_TRANSACTION',
            sending: { txHash: samplePendingRecord.originTxHash, chainId: 8453 },
          }}
          depositableAmount={499_250_000n}
          error={null}
          connectedChainId={42161}
          usesGaslessMarginDeposit
          onCompleteMarginDeposit={() => {}}
          onRecoverPartialToken={() => {}}
          onDismiss={() => {}}
          onCloseModal={() => {}}
        />
      </Modal>
    </div>
  ),
}

export const ReadyForGaslessMarginHandoff: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <BridgeProgressCard
          stage="ready_to_deposit"
          pendingRecord={samplePendingRecord}
          status={{
            status: 'DONE',
            substatus: 'COMPLETED',
            sending: { txHash: samplePendingRecord.originTxHash, chainId: 8453 },
            receiving: {
              txHash: `0x${'cd'.repeat(32)}`,
              chainId: 42161,
              amount: '499250000',
              token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
            },
          }}
          depositableAmount={499_250_000n}
          error={null}
          connectedChainId={42161}
          usesGaslessMarginDeposit
          onCompleteMarginDeposit={() => {}}
          onRecoverPartialToken={() => {}}
          onDismiss={() => {}}
          onCloseModal={() => {}}
        />
      </Modal>
    </div>
  ),
}

export const PartialSwapRecovery: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <BridgeProgressCard
          stage="partial_received"
          pendingRecord={samplePendingRecord}
          status={{
            status: 'DONE',
            substatus: 'PARTIAL',
            sending: { txHash: samplePendingRecord.originTxHash, chainId: 8453 },
            receiving: {
              txHash: `0x${'ef'.repeat(32)}`,
              chainId: 42161,
              amount: '499000000',
              token: {
                address: '0xaf88d065e77c8cC2239327C5EDb3A432268e5831',
                symbol: 'USDC',
                decimals: 6,
              },
            },
          }}
          depositableAmount={0n}
          error={null}
          connectedChainId={42161}
          usesGaslessMarginDeposit
          onCompleteMarginDeposit={() => {}}
          onRecoverPartialToken={() => {}}
          onDismiss={() => {}}
          onCloseModal={() => {}}
        />
      </Modal>
    </div>
  ),
}

const sampleDepositAddressRecord: ActiveDepositAddressRecord = {
  ownerAddress: OWNER,
  originChainId: 8453,
  originToken: BASE_USDC,
  originTokenSymbol: 'USDC',
  originTokenDecimals: 6,
  depositAddress: '0xA3a94f91e9073343589013950D8ceE140651F849',
  depositAddressType: 'open',
  requestId: `0x${'ab'.repeat(32)}`,
  refundTo: OWNER,
  estimatedUsdgFormatted: '99.92',
  relayerFeeUsd: '0.06',
  gasFeeUsd: '0.001',
  timeEstimateSeconds: 1,
  preBridgeArbUsdgBalance: '0',
  createdAtMs: 1_796_730_000_000,
  expiresAtMs: 1_797_334_800_000,
}

function TransferCexFundsArrivedPreview() {
  const [stage, setStage] = useState<'ready_to_deposit' | 'completed'>('ready_to_deposit')
  return (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <DepositAddressFlow
          ownerAddress={OWNER}
          connectedChainId={42161}
          isConnected
          ownerArbUsdgBalance={249_820_000n}
          usesGaslessMarginDeposit
          depositAddress={{
            stage,
            activeRecord: stage === 'ready_to_deposit' ? sampleDepositAddressRecord : null,
            status: {
              provider: 'relay',
              status: 'success',
              requestId: sampleDepositAddressRecord.requestId,
              originTxHash: `0x${'ab'.repeat(32)}`,
              destinationTxHash: `0x${'cd'.repeat(32)}`,
              receivedUsdgAmount: '249820000',
              revertReason: null,
              updatedAtMs: 1_796_730_000_000,
            },
            depositableAmount: stage === 'ready_to_deposit' ? 249_820_000n : 0n,
            creditedAmount: stage === 'completed' ? 249_820_000n : 0n,
            error: null,
            isBusy: false,
            generateDepositAddress: async () => undefined,
            completeMarginDeposit: async () => { setStage('completed') },
            resetDepositAddress: async () => { setStage('ready_to_deposit') },
            resetError: () => {},
          }}
          onConnect={() => {}}
          onClose={() => { setStage('ready_to_deposit') }}
        />
      </Modal>
    </div>
  )
}

export const TransferCexDepositAddress: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <DepositAddressFlow
          ownerAddress={OWNER}
          connectedChainId={42161}
          isConnected
          ownerArbUsdgBalance={0n}
          usesGaslessMarginDeposit
          depositAddress={{
            stage: 'awaiting_transfer',
            activeRecord: sampleDepositAddressRecord,
            status: {
              provider: 'relay',
              status: 'waiting',
              requestId: sampleDepositAddressRecord.requestId,
              revertReason: null,
              updatedAtMs: 1_796_730_000_000,
            },
            depositableAmount: 0n,
            creditedAmount: 0n,
            error: null,
            isBusy: false,
            generateDepositAddress: async () => undefined,
            completeMarginDeposit: async () => undefined,
            resetDepositAddress: async () => undefined,
            resetError: () => {},
          }}
          onConnect={() => {}}
          onClose={() => {}}
        />
      </Modal>
    </div>
  ),
}

export const TransferCexFundsArrived: Story = {
  render: () => <TransferCexFundsArrivedPreview />,
}

export const MarginAccountFunded: Story = {
  render: () => (
    <div className="min-h-screen bg-app-bg p-6">
      <Modal isOpen title="Deposit margin" size="md" onClose={() => {}}>
        <BridgeProgressCard
          stage="completed"
          pendingRecord={samplePendingRecord}
          status={{
            status: 'DONE',
            substatus: 'COMPLETED',
            sending: { txHash: samplePendingRecord.originTxHash, chainId: 8453 },
            receiving: {
              txHash: `0x${'cd'.repeat(32)}`,
              chainId: 42161,
              amount: '499250000',
              token: { address: BRIDGE_DESTINATION_USDG_ADDRESS, symbol: 'USDG', decimals: 6 },
            },
          }}
          depositableAmount={0n}
          creditedAmount={499_250_000n}
          error={null}
          connectedChainId={42161}
          usesGaslessMarginDeposit
          onCompleteMarginDeposit={() => {}}
          onRecoverPartialToken={() => {}}
          onDismiss={() => {}}
          onCloseModal={() => {}}
        />
      </Modal>
    </div>
  ),
}
