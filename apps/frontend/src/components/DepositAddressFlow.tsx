import { useMemo, useState } from 'react'
import type { Address } from 'viem'
import {
  Alert,
  Badge,
  Button,
  Input,
  ModalActions,
  ModalStatusCard,
  ModalStepList,
  Spinner,
  TokenAmount,
  TransactionHashLink,
  type ModalStepItem,
} from './ui'
import {
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_DECIMALS,
  DEPOSIT_ADDRESS_CHAINS,
  getDepositAddressChain,
  getDepositAddressExplorerTxUrl,
  getDepositAddressToken,
  isValidDepositOriginAddress,
  RELAY_SOLANA_CHAIN_ID,
  RELAY_TRON_CHAIN_ID,
} from '../bridge/registry'
import type { BridgeRuntimeConfig, RelayDepositChainId } from '../bridge/types'
import { formatBridgeDuration, formatBridgeTokenAmount } from '../bridge/validation'
import type { DepositAddressStage, UseDepositAddressResult } from '../hooks/useDepositAddress'
import { BridgeNetworkIcon } from './BridgeNetworkIcon'
import { BridgeNetworkSelect } from './BridgeNetworkSelect'
import { BridgeTokenIcon } from './BridgeTokenIcon'
import { BridgeTokenSelect } from './BridgeTokenSelect'
import { DepositQrCode } from './DepositQrCode'

export interface DepositAddressFlowProps {
  ownerAddress?: Address
  connectedChainId?: number
  isConnected: boolean
  ownerArbUsdgBalance?: bigint
  bridgeConfig?: BridgeRuntimeConfig
  usesGaslessMarginDeposit: boolean
  depositAddress: UseDepositAddressResult
  onConnect: () => void
  onClose: () => void
}

function truncateAddress(value: string): string {
  if (value.length <= 14) return value
  return `${value.slice(0, 6)}...${value.slice(-4)}`
}

function formatUsdCost(value: string): string {
  const numeric = Number(value)
  if (!Number.isFinite(numeric) || numeric <= 0) return '0.00'
  if (numeric < 0.01) return '<0.01'
  return numeric.toFixed(2)
}

function buildDepositAddressSteps(params: {
  stage: DepositAddressStage
  originChainName: string
  originTokenSymbol: string
  receivedDisplay?: string
  usesGaslessMarginDeposit: boolean
}): ModalStepItem[] {
  const { stage, originChainName, originTokenSymbol, receivedDisplay, usesGaslessMarginDeposit } = params

  const receiveStatus: ModalStepItem['status'] =
    stage === 'depositing' ? 'confirming' : 'completed'

  const convertStatus: ModalStepItem['status'] =
    stage === 'depositing'
      ? 'pending'
      : stage === 'processing' || stage === 'verifying_receipt'
        ? 'confirming'
        : 'completed'

  const marginStatus: ModalStepItem['status'] =
    stage === 'depositing_margin'
      ? 'in_progress'
      : stage === 'completed'
        ? 'completed'
        : 'pending'

  return [
    {
      label:
        stage === 'depositing'
          ? `Confirming ${originTokenSymbol} on ${originChainName}`
          : `Received ${originTokenSymbol} on ${originChainName}`,
      detail: stage === 'depositing' ? 'Incoming transfer detected on origin network.' : undefined,
      status: receiveStatus,
    },
    {
      label: receivedDisplay
        ? `Settled ${receivedDisplay} USDG to Owner Wallet`
        : 'Convert to Arbitrum One USDG',
      detail:
        stage === 'processing'
          ? 'Converting to Arbitrum One USDG via Relay...'
          : stage === 'verifying_receipt'
            ? 'Verifying USDG balance on Arbitrum One...'
            : undefined,
      status: convertStatus,
    },
    {
      label: 'Deposit USDG into Plether Margin Account',
      detail:
        stage === 'ready_to_deposit'
          ? usesGaslessMarginDeposit
            ? 'Ready — sign one gasless authorization below.'
            : 'Ready — confirm below to credit free trading margin.'
          : stage === 'depositing_margin'
            ? 'Crediting your Plether Margin Account...'
            : undefined,
      status: marginStatus,
    },
  ]
}

export function DepositAddressFlow({
  ownerAddress,
  connectedChainId,
  isConnected,
  ownerArbUsdgBalance,
  bridgeConfig,
  usesGaslessMarginDeposit,
  depositAddress,
  onConnect,
  onClose,
}: DepositAddressFlowProps) {
  const allowedChains = useMemo(() => {
    const allowedSet = bridgeConfig?.allowedDepositAddressChainIds
      ? new Set(bridgeConfig.allowedDepositAddressChainIds)
      : null
    const filtered = allowedSet
      ? DEPOSIT_ADDRESS_CHAINS.filter((chain) => allowedSet.has(chain.chainId))
      : DEPOSIT_ADDRESS_CHAINS
    return filtered.length > 0 ? filtered : DEPOSIT_ADDRESS_CHAINS
  }, [bridgeConfig])

  const defaultChainId: RelayDepositChainId =
    allowedChains.find((chain) => chain.chainId === 8453)?.chainId ?? allowedChains[0].chainId

  const [selectedChainId, setSelectedChainId] = useState<RelayDepositChainId>(defaultChainId)
  const selectedChain = getDepositAddressChain(selectedChainId) ?? allowedChains[0]
  const [selectedTokenAddress, setSelectedTokenAddress] = useState<string>(
    () => selectedChain.tokens[0].address,
  )
  const [refundAddressInput, setRefundAddressInput] = useState('')
  const [copied, setCopied] = useState(false)

  const selectedToken = getDepositAddressToken(selectedChain.chainId, selectedTokenAddress) ?? selectedChain.tokens[0]
  const requiresRefundInput = selectedChain.vmType !== 'evm'
  const refundAddressTrimmed = refundAddressInput.trim()
  const refundAddressValid = !requiresRefundInput || (
    refundAddressTrimmed.length > 0 && isValidDepositOriginAddress(selectedChain.chainId, refundAddressTrimmed)
  )

  const handleChainChange = (nextChainId: RelayDepositChainId) => {
    const nextChain = getDepositAddressChain(nextChainId)
    setSelectedChainId(nextChainId)
    if (nextChain?.tokens[0]) {
      setSelectedTokenAddress(nextChain.tokens[0].address)
    }
    setRefundAddressInput('')
    depositAddress.resetError()
  }

  const handleCopyAddress = async (addr: string) => {
    try {
      await navigator.clipboard.writeText(addr)
      setCopied(true)
      window.setTimeout(() => { setCopied(false) }, 2_000)
    } catch {
      setCopied(false)
    }
  }

  const { stage, activeRecord, status, depositableAmount, creditedAmount, error } = depositAddress

  const destTxHash = status?.destinationTxHash
  const destTxHref = destTxHash
    ? getDepositAddressExplorerTxUrl(BRIDGE_DESTINATION_CHAIN_ID, destTxHash)
    : undefined

  if (stage === 'completed') {
    const creditedDisplay = creditedAmount > 0n
      ? formatBridgeTokenAmount(creditedAmount, BRIDGE_DESTINATION_USDG_DECIMALS)
      : null
    return (
      <div className="space-y-4">
        <ModalStatusCard
          tone="success"
          title="Margin Account funded"
          description={
            creditedDisplay
              ? `${creditedDisplay} USDG has been deposited into your Plether Margin Account and is available to trade.`
              : 'Your transferred USDG has been deposited into your Plether Margin Account and is available to trade.'
          }
        />
        {destTxHash ? (
          <div className="flex items-center justify-between border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
            <span className="text-content-secondary">Arbitrum transaction</span>
            <TransactionHashLink hash={destTxHash} href={destTxHref} ariaLabel="Open Arbitrum transaction on explorer" />
          </div>
        ) : null}
        <ModalActions
          primary={
            <Button type="button" variant="accent" onClick={onClose}>
              Start trading
            </Button>
          }
        />
      </div>
    )
  }

  if (stage === 'refunded' && activeRecord) {
    const originChain = getDepositAddressChain(activeRecord.originChainId)
    return (
      <div className="space-y-4">
        <ModalStatusCard
          tone="error"
          title="Transfer refunded"
          description={`The transfer could not be converted to USDG and was refunded to ${truncateAddress(activeRecord.refundTo)} on ${originChain?.name ?? 'the origin network'}.`}
        />
        <ModalActions
          primary={
            <Button
              type="button"
              variant="accent"
              onClick={() => { void depositAddress.resetDepositAddress() }}
            >
              New deposit address
            </Button>
          }
        />
      </div>
    )
  }

  if (activeRecord && (stage === 'ready_to_deposit' || stage === 'depositing_margin')) {
    const activeChain = getDepositAddressChain(activeRecord.originChainId)
    const activeChainName = activeChain?.name ?? 'origin network'
    const originTxHash = status?.originTxHash
    const originTxHref = originTxHash
      ? getDepositAddressExplorerTxUrl(activeRecord.originChainId, originTxHash)
      : undefined
    const receivedDisplay = formatBridgeTokenAmount(depositableAmount, BRIDGE_DESTINATION_USDG_DECIMALS)
    const needsArbitrumSwitch = connectedChainId !== undefined && connectedChainId !== BRIDGE_DESTINATION_CHAIN_ID
    const steps = buildDepositAddressSteps({
      stage,
      originChainName: activeChainName,
      originTokenSymbol: activeRecord.originTokenSymbol,
      receivedDisplay,
      usesGaslessMarginDeposit,
    })

    return (
      <div className="space-y-4">
        <div className="space-y-2.5 border border-positive/35 bg-positive/10 p-4 text-sm text-content-primary">
          <div className="flex flex-wrap items-center justify-between gap-2">
            <span className="inline-flex items-center gap-1.5 text-xs font-semibold uppercase tracking-wider text-positive">
              <span className="material-symbols-outlined text-base">check_circle</span>
              <span>Funds arrived</span>
            </span>
            <span className="inline-flex items-center gap-1.5 text-xs text-content-secondary">
              <BridgeNetworkIcon chainId={activeRecord.originChainId} size={14} />
              <span>{activeChain?.shortName ?? activeChainName} {activeRecord.originTokenSymbol}</span>
              <span aria-hidden="true">→</span>
              <BridgeNetworkIcon chainId={BRIDGE_DESTINATION_CHAIN_ID} size={14} />
              <span className="text-content-primary">USDG</span>
            </span>
          </div>
          <p className="text-lg font-semibold leading-snug text-content-primary">
            <TokenAmount token="USDG" amount={receivedDisplay} /> arrived in your Owner Wallet
          </p>
          <p className="text-xs leading-5 text-content-secondary">
            {usesGaslessMarginDeposit
              ? 'Sign one gas-sponsored authorization below to deposit these USDG directly into your Margin Account — no Arbitrum ETH required.'
              : 'Confirm below to deposit these USDG into your Margin Account.'}
          </p>
        </div>

        <ModalStepList steps={steps} numbered />

        {(originTxHash || destTxHash) ? (
          <div className="space-y-2 border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
            {originTxHash ? (
              <div className="flex items-center justify-between gap-3">
                <span className="text-content-secondary">{activeChain?.shortName ?? 'Origin'} tx</span>
                <TransactionHashLink hash={originTxHash} href={originTxHref} ariaLabel={`Open ${activeChainName} transaction`} />
              </div>
            ) : null}
            {destTxHash ? (
              <div className="flex items-center justify-between gap-3">
                <span className="text-content-secondary">Arbitrum tx</span>
                <TransactionHashLink hash={destTxHash} href={destTxHref} ariaLabel="Open Arbitrum transaction on explorer" />
              </div>
            ) : null}
          </div>
        ) : null}

        {error ? (
          <Alert variant="error" hideIcon>
            {error}
          </Alert>
        ) : null}

        <ModalActions
          secondary={
            <Button
              type="button"
              variant="secondary"
              disabled={stage === 'depositing_margin'}
              onClick={() => { void depositAddress.resetDepositAddress() }}
            >
              Deposit later
            </Button>
          }
          primary={
            <Button
              type="button"
              variant="accent"
              isLoading={stage === 'depositing_margin'}
              disabled={depositableAmount <= 0n || stage === 'depositing_margin'}
              onClick={() => { void depositAddress.completeMarginDeposit() }}
            >
              {needsArbitrumSwitch ? 'Switch & deposit' : 'Deposit to margin'}
            </Button>
          }
        />
      </div>
    )
  }

  if (activeRecord && (
    stage === 'depositing' ||
    stage === 'processing' ||
    stage === 'verifying_receipt'
  )) {
    const activeChain = getDepositAddressChain(activeRecord.originChainId)
    const activeChainName = activeChain?.name ?? 'origin network'
    const originTxHash = status?.originTxHash
    const originTxHref = originTxHash
      ? getDepositAddressExplorerTxUrl(activeRecord.originChainId, originTxHash)
      : undefined
    const steps = buildDepositAddressSteps({
      stage,
      originChainName: activeChainName,
      originTokenSymbol: activeRecord.originTokenSymbol,
      usesGaslessMarginDeposit,
    })

    return (
      <div className="space-y-4">
        <div className="flex items-center justify-between gap-2 border border-brand-border/25 bg-app-bg px-3.5 py-2.5 text-xs">
          <div className="flex items-center gap-2 font-semibold text-content-primary">
            <BridgeNetworkIcon chainId={activeRecord.originChainId} size={18} />
            <span>{activeChainName}</span>
            <span className="text-content-secondary">·</span>
            <BridgeTokenIcon symbol={activeRecord.originTokenSymbol} size={16} />
            <span>{activeRecord.originTokenSymbol}</span>
          </div>
          <span className="inline-flex items-center gap-1.5 text-brand-peach">
            <Spinner size="sm" />
            <span>{stage === 'depositing' ? 'Confirming transfer' : 'Settling USDG'}</span>
          </span>
        </div>

        <ModalStepList steps={steps} numbered />

        {(originTxHash || destTxHash) ? (
          <div className="space-y-2 border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
            {originTxHash ? (
              <div className="flex items-center justify-between gap-3">
                <span className="text-content-secondary">{activeChain?.shortName ?? 'Origin'} tx</span>
                <TransactionHashLink hash={originTxHash} href={originTxHref} ariaLabel={`Open ${activeChainName} transaction`} />
              </div>
            ) : null}
            {destTxHash ? (
              <div className="flex items-center justify-between gap-3">
                <span className="text-content-secondary">Arbitrum tx</span>
                <TransactionHashLink hash={destTxHash} href={destTxHref} ariaLabel="Open Arbitrum transaction on explorer" />
              </div>
            ) : null}
          </div>
        ) : null}

        <ModalActions
          secondary={
            <Button type="button" variant="secondary" onClick={onClose}>
              Close (tracks in background)
            </Button>
          }
        />
      </div>
    )
  }

  if (activeRecord && stage === 'awaiting_transfer') {
    const activeChain = getDepositAddressChain(activeRecord.originChainId)
    const activeChainName = activeChain?.name ?? 'origin network'
    const originTxHash = status?.originTxHash
    const originTxHref = originTxHash
      ? getDepositAddressExplorerTxUrl(activeRecord.originChainId, originTxHash)
      : undefined
    const statusLabel = 'Waiting for transfer...'

    const estFeeUsd = (Number(activeRecord.relayerFeeUsd) + Number(activeRecord.gasFeeUsd)).toFixed(6)

    return (
      <div className="space-y-4">
        <div className="flex items-center justify-between gap-2 border border-brand-border/25 bg-app-bg px-3.5 py-2.5">
          <div className="flex items-center gap-2 text-xs font-semibold text-content-primary">
            <BridgeNetworkIcon chainId={activeRecord.originChainId} size={18} />
            <span>{activeChainName}</span>
            <span className="text-content-secondary">·</span>
            <BridgeTokenIcon symbol={activeRecord.originTokenSymbol} size={16} />
            <span>{activeRecord.originTokenSymbol}</span>
          </div>
          <span className="inline-flex items-center gap-1.5 text-xs text-brand-peach">
            <Spinner size="sm" />
            <span>{statusLabel}</span>
          </span>
        </div>

        <div className="flex flex-col items-center gap-4 border border-brand-border/20 bg-app-bg p-4 sm:flex-row sm:items-start">
          <DepositQrCode
            value={activeRecord.depositAddress}
            size={132}
            label={`${activeChainName} ${activeRecord.originTokenSymbol} deposit address QR code`}
          />
          <div className="min-w-0 flex-1 space-y-2.5">
            <div className="flex items-center justify-between gap-2">
              <span className="whitespace-nowrap text-xs font-medium uppercase tracking-wider text-content-secondary">
                Address
              </span>
              <span className="shrink-0 whitespace-nowrap">
                <Badge variant="default" size="sm">Any amount</Badge>
              </span>
            </div>
            <p className="select-all break-all border border-brand-border/20 bg-surface-panel/60 px-2.5 py-2 font-mono text-xs leading-5 text-content-primary">
              {activeRecord.depositAddress}
            </p>
            <Button
              type="button"
              variant="secondary"
              size="sm"
              className="w-full"
              onClick={() => { void handleCopyAddress(activeRecord.depositAddress) }}
            >
              {copied ? 'Copied address' : 'Copy address'}
            </Button>
          </div>
        </div>

        <Alert variant="warning" hideIcon>
          Send only <strong>{activeRecord.originTokenSymbol}</strong> on <strong>{activeChainName}</strong>. Sending any other asset or network may result in permanent loss.
        </Alert>

        <div className="space-y-1.5 border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Destination</span>
            <span className="inline-flex items-center gap-1.5 text-content-primary">
              <BridgeNetworkIcon chainId={BRIDGE_DESTINATION_CHAIN_ID} size={14} />
              <span>Arbitrum One USDG · Owner Wallet</span>
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Settlement speed</span>
            <span className="text-content-primary">
              {formatBridgeDuration(activeRecord.timeEstimateSeconds)} after confirmation
            </span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Est. relay fee</span>
            <span className="text-content-secondary">~{formatUsdCost(estFeeUsd)} USD equivalent</span>
          </div>
          <div className="flex items-center justify-between gap-3">
            <span className="text-content-secondary">Refunds to</span>
            <span className="font-mono text-content-secondary">{truncateAddress(activeRecord.refundTo)}</span>
          </div>
          {originTxHash ? (
            <div className="flex items-center justify-between gap-3 pt-1">
              <span className="text-content-secondary">{activeChain?.shortName ?? 'Origin'} tx</span>
              <TransactionHashLink hash={originTxHash} href={originTxHref} ariaLabel="Open origin transaction" />
            </div>
          ) : null}
        </div>

        <ModalActions
          secondary={
            <Button
              type="button"
              variant="secondary"
              onClick={() => { void depositAddress.resetDepositAddress() }}
            >
              Change network
            </Button>
          }
          primary={
            <Button type="button" variant="secondary" onClick={onClose}>
              Close
            </Button>
          }
        />
      </div>
    )
  }

  const networkOptions = allowedChains.map((chain) => ({
    chainId: chain.chainId,
    name: chain.name,
    shortName: chain.shortName,
    badgeLabel:
      chain.chainId === RELAY_SOLANA_CHAIN_ID
        ? 'SPL'
        : chain.chainId === RELAY_TRON_CHAIN_ID
          ? 'TRC-20'
          : undefined,
  }))

  const canGenerate = Boolean(
    isConnected &&
    ownerAddress &&
    refundAddressValid &&
    stage !== 'generating',
  )

  return (
    <div className="space-y-4">
      <p className="text-sm leading-6 text-content-secondary">
        Withdraw from an exchange (Binance, Coinbase, Kraken) or send from Solana, Tron, or any wallet. No origin wallet connection or Arbitrum ETH required.
      </p>

      <div className="grid grid-cols-1 gap-3 sm:grid-cols-2">
        <BridgeNetworkSelect
          id="deposit-address-network"
          label="Send from network"
          chains={networkOptions}
          value={selectedChain.chainId}
          disabled={depositAddress.isBusy}
          onChange={handleChainChange}
        />
        <BridgeTokenSelect
          id="deposit-address-token"
          tokens={selectedChain.tokens}
          value={selectedToken.address}
          disabled={depositAddress.isBusy}
          onChange={(next) => {
            setSelectedTokenAddress(next)
            depositAddress.resetError()
          }}
        />
      </div>

      {selectedChain.feeNote ? (
        <Alert variant="warning" hideIcon>
          {selectedChain.feeNote}
        </Alert>
      ) : null}

      {requiresRefundInput ? (
        <div className="space-y-1.5">
          <Input
            label={`${selectedChain.name} refund address`}
            placeholder={selectedChain.chainId === RELAY_SOLANA_CHAIN_ID ? 'Your Solana wallet address' : 'Your Tron (T...) wallet address'}
            value={refundAddressInput}
            disabled={depositAddress.isBusy}
            onChange={(event) => {
              setRefundAddressInput(event.target.value)
              depositAddress.resetError()
            }}
          />
          <p className="text-xs leading-5 text-content-secondary">
            Used only if a transfer fails or expires. Never paste an exchange deposit address.
          </p>
          {refundAddressTrimmed.length > 0 && !refundAddressValid ? (
            <Alert variant="error" hideIcon>
              Enter a valid {selectedChain.name} wallet address.
            </Alert>
          ) : null}
        </div>
      ) : (
        <p className="text-xs leading-5 text-content-secondary">
          Funds convert automatically to Arbitrum One USDG in your Owner Wallet. If a transfer fails, it refunds to your self-custody EVM Owner Wallet — never back to an exchange hot wallet.
        </p>
      )}

      {error ? (
        <Alert variant="error" hideIcon>
          {error}
        </Alert>
      ) : null}

      <ModalActions
        secondary={
          <Button type="button" variant="secondary" disabled={depositAddress.isBusy} onClick={onClose}>
            Cancel
          </Button>
        }
        primary={
          <Button
            type="button"
            variant="accent"
            disabled={isConnected ? !canGenerate : false}
            isLoading={stage === 'generating'}
            onClick={() => {
              if (!isConnected) {
                onConnect()
                return
              }
              void depositAddress.generateDepositAddress({
                originChainId: selectedChain.chainId,
                originToken: selectedToken.address,
                refundTo: requiresRefundInput ? refundAddressTrimmed : undefined,
                preBridgeArbUsdgBalance: ownerArbUsdgBalance ?? 0n,
              })
            }}
          >
            {isConnected ? 'Get deposit address' : 'Connect wallet'}
          </Button>
        }
      />
    </div>
  )
}
