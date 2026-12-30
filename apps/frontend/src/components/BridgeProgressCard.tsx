import { useState } from 'react'
import { Alert, Button, ModalActions, ModalStatusCard, ModalStepList, TokenAmount, TransactionHashLink, type ModalStepItem } from './ui'
import {
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_DECIMALS,
  getBridgeChain,
  getBridgeExplorerTxUrl,
} from '../bridge/registry'
import type { BridgeStatus, PendingBridgeRecord } from '../bridge/types'
import { formatBridgeTokenAmount } from '../bridge/validation'
import type { BridgeDepositStage } from '../hooks/useBridgeDeposit'

export interface BridgeProgressCardProps {
  stage: BridgeDepositStage
  pendingRecord: PendingBridgeRecord | null
  status: BridgeStatus | null
  depositableAmount: bigint
  creditedAmount?: bigint
  error: string | null
  connectedChainId?: number
  usesGaslessMarginDeposit: boolean
  onCompleteMarginDeposit: () => void
  onRecoverPartialToken: (tokenAddress: `0x${string}`, amountRaw?: string) => void
  onDismiss: () => void
  onRestartPending?: () => void
  onCloseModal: () => void
}

function buildBridgeSteps(
  stage: BridgeDepositStage,
  originChainName: string,
  tokenSymbol: string,
  isSameChainSwap: boolean,
  isAtomic: boolean,
): ModalStepItem[] {
  const originStepStatus = (): ModalStepItem['status'] => {
    if (stage === 'switching_origin_chain' || stage === 'checking_allowance' || stage === 'resetting_allowance' || stage === 'approving' || stage === 'signing_bridge') {
      return 'in_progress'
    }
    if (stage === 'waiting_origin_tx' || (stage === 'verifying_receipt' && isSameChainSwap)) return 'confirming'
    if (stage === 'failed' || stage === 'refunded' || stage === 'origin_replaced') return 'error'
    return 'completed'
  }

  const relayStepStatus = (): ModalStepItem['status'] => {
    if (stage === 'switching_origin_chain' || stage === 'checking_allowance' || stage === 'resetting_allowance' || stage === 'approving' || stage === 'signing_bridge' || stage === 'waiting_origin_tx') {
      return 'pending'
    }
    if (stage === 'bridging' || stage === 'verifying_receipt') return 'confirming'
    if (stage === 'partial_received' || stage === 'refunded' || stage === 'failed' || stage === 'origin_replaced') return 'error'
    return 'completed'
  }

  const marginStepStatus = (): ModalStepItem['status'] => {
    if (stage === 'depositing_margin') return 'in_progress'
    if (stage === 'completed') return 'completed'
    return 'pending'
  }

  const originLabel =
    stage === 'switching_origin_chain'
      ? `Connect to ${originChainName}`
      : stage === 'resetting_allowance'
        ? `Reset ${tokenSymbol} allowance on ${originChainName}`
        : stage === 'approving'
          ? `Approve exact ${tokenSymbol} on ${originChainName}`
          : isSameChainSwap
            ? isAtomic
              ? `Swap ${tokenSymbol} & deposit USDG into Margin Account`
              : `Swap ${tokenSymbol} to USDG on Arbitrum`
            : `Send ${tokenSymbol} from ${originChainName}`

  const steps: ModalStepItem[] = [
    { label: originLabel, status: originStepStatus() },
  ]

  if (isAtomic) {
    if (!isSameChainSwap) {
      steps.push({
        label: 'Settle & deposit USDG into Margin Account',
        detail:
          stage === 'bridging'
            ? 'Waiting for cross-chain settlement...'
            : stage === 'verifying_receipt'
              ? 'Verifying Margin Account credit...'
              : undefined,
        status: relayStepStatus(),
      })
    }
    if (stage === 'ready_to_deposit' || stage === 'depositing_margin') {
      steps.push({
        label: 'Finish depositing USDG into Margin Account',
        detail:
          stage === 'ready_to_deposit'
            ? 'USDG arrived in your Owner Wallet — confirm below.'
            : 'Confirm in your wallet and wait for Arbitrum confirmation...',
        status: marginStepStatus(),
      })
    }
    return steps
  }

  if (!isSameChainSwap) {
    steps.push({
      label: 'Settle USDG to your Owner Wallet on Arbitrum One',
      detail: stage === 'bridging' ? 'Waiting for cross-chain settlement...' : undefined,
      status: relayStepStatus(),
    })
  }

  steps.push({
    label: 'Deposit USDG into Plether Margin Account',
    detail:
      stage === 'ready_to_deposit'
        ? 'Ready — confirm below to credit free trading margin.'
        : stage === 'depositing_margin'
          ? 'Confirm in your wallet and wait for Arbitrum confirmation...'
          : undefined,
    status: marginStepStatus(),
  })

  return steps
}

export function BridgeProgressCard({
  stage,
  pendingRecord,
  status,
  depositableAmount,
  creditedAmount = 0n,
  error,
  usesGaslessMarginDeposit,
  onCompleteMarginDeposit,
  onRecoverPartialToken,
  onDismiss,
  onRestartPending,
  onCloseModal,
}: BridgeProgressCardProps) {
  const [showRestartConfirmation, setShowRestartConfirmation] = useState(false)
  const [restartAcknowledged, setRestartAcknowledged] = useState(false)
  const originChain = pendingRecord ? getBridgeChain(pendingRecord.fromChainId) : undefined
  const originChainName = originChain?.name ?? 'origin network'
  const tokenSymbol = pendingRecord?.fromTokenSymbol ?? 'stablecoin'
  const isSameChainSwap = pendingRecord?.fromChainId === BRIDGE_DESTINATION_CHAIN_ID
  const isAtomic = pendingRecord?.depositMode === 'atomic_margin'
  const steps = buildBridgeSteps(stage, originChainName, tokenSymbol, isSameChainSwap, isAtomic)

  const originTxHash = status?.sending.txHash ?? pendingRecord?.originTxHash
  const originTxHref = originTxHash && pendingRecord
    ? getBridgeExplorerTxUrl(pendingRecord.fromChainId, originTxHash)
    : undefined
  const destTxHash = status?.receiving?.txHash
  const destTxHref = destTxHash
    ? getBridgeExplorerTxUrl(BRIDGE_DESTINATION_CHAIN_ID, destTxHash)
    : undefined
  const canRestartPending = Boolean(onRestartPending && pendingRecord && status?.status !== 'DONE' && (
    stage === 'waiting_origin_tx' ||
    stage === 'bridging' ||
    stage === 'origin_replaced' ||
    stage === 'verifying_receipt'
  ))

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
              : 'Your bridged USDG has been deposited into your Plether Margin Account and is available to trade.'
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
            <Button type="button" variant="accent" onClick={onCloseModal}>
              Start trading
            </Button>
          }
        />
      </div>
    )
  }

  if (stage === 'partial_received') {
    const receiving = status?.receiving
    const receivedToken = receiving?.token
    const receivedAmount = receiving?.amount
    const receivedAmountText = receivedToken && receivedAmount
      ? `${formatBridgeTokenAmount(BigInt(receivedAmount), receivedToken.decimals)} ${receivedToken.symbol}`
      : 'tokens'
    return (
      <div className="space-y-4">
        <ModalStatusCard
          tone="error"
          title="Bridge arrived as intermediate token"
          description={`The destination swap to USDG could not complete, so ${receivedAmountText} was delivered safely to your Owner Wallet on Arbitrum One.`}
        />
        {destTxHash ? (
          <div className="flex items-center justify-between border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
            <span className="text-content-secondary">Arbitrum transaction</span>
            <TransactionHashLink hash={destTxHash} href={destTxHref} ariaLabel="Open Arbitrum transaction on explorer" />
          </div>
        ) : null}
        <ModalActions
          secondary={
            <Button type="button" variant="secondary" onClick={onDismiss}>
              Dismiss
            </Button>
          }
          primary={
            receivedToken ? (
              <Button
                type="button"
                variant="accent"
                onClick={() => {
                  onRecoverPartialToken(receivedToken.address, receivedAmount)
                }}
              >
                Swap {receivedToken.symbol} to USDG
              </Button>
            ) : (
              <Button type="button" variant="accent" onClick={onDismiss}>
                Back to Deposit
              </Button>
            )
          }
        />
      </div>
    )
  }

  if (stage === 'refunded') {
    return (
      <div className="space-y-4">
        <ModalStatusCard
          tone="error"
          title="Bridge refunded"
          description={`The bridge could not be completed and your ${tokenSymbol} was refunded to your Owner Wallet on ${originChainName}.`}
        />
        {originTxHash ? (
          <div className="flex items-center justify-between border border-brand-border/20 bg-app-bg px-4 py-3 text-xs">
            <span className="text-content-secondary">{originChainName} transaction</span>
            <TransactionHashLink hash={originTxHash} href={originTxHref} ariaLabel={`Open ${originChainName} transaction`} />
          </div>
        ) : null}
        <ModalActions
          primary={
            <Button type="button" variant="accent" onClick={onDismiss}>
              Start new deposit
            </Button>
          }
        />
      </div>
    )
  }

  const receivedUsdgDisplay = formatBridgeTokenAmount(depositableAmount, BRIDGE_DESTINATION_USDG_DECIMALS)

  return (
    <div className="space-y-4">
      <ModalStepList steps={steps} numbered />

      {(originTxHash || destTxHash) ? (
        <div className="space-y-2 border border-brand-border/20 bg-app-bg p-3 text-xs">
          {originTxHash ? (
            <div className="flex items-center justify-between gap-2">
              <span className="text-content-secondary">{originChainName} tx</span>
              <TransactionHashLink hash={originTxHash} href={originTxHref} ariaLabel={`Open ${originChainName} transaction`} />
            </div>
          ) : null}
          {destTxHash && destTxHash !== originTxHash ? (
            <div className="flex items-center justify-between gap-2">
              <span className="text-content-secondary">Arbitrum tx</span>
              <TransactionHashLink hash={destTxHash} href={destTxHref} ariaLabel="Open Arbitrum transaction" />
            </div>
          ) : null}
        </div>
      ) : null}

      {stage === 'ready_to_deposit' ? (
        <div className="border border-positive/35 bg-positive/10 p-3 text-sm text-content-primary">
          <p className="font-semibold">
            <TokenAmount token="USDG" amount={receivedUsdgDisplay} /> arrived in your Owner Wallet
          </p>
          <p className="mt-1 text-xs leading-5 text-content-secondary">
            {isAtomic
              ? usesGaslessMarginDeposit
                ? 'Automatic margin credit could not complete, so your USDG was delivered safely to your Owner Wallet. Sign one gas-sponsored authorization below to finish depositing (no Arbitrum ETH required).'
                : 'Automatic margin credit could not complete, so your USDG was delivered safely to your Owner Wallet. Confirm below to finish depositing into your Margin Account.'
              : usesGaslessMarginDeposit
                ? 'Sign one gas-sponsored authorization to deposit these USDG directly into your Margin Account (no Arbitrum ETH required).'
                : 'Confirm the deposit to credit these USDG into your Margin Account.'}
          </p>
        </div>
      ) : null}

      {error ? (
        <Alert variant={canRestartPending ? 'warning' : 'error'} hideIcon>
          {error}
        </Alert>
      ) : null}

      {canRestartPending ? (
        <div className="space-y-3">
          {showRestartConfirmation ? (
            <>
              <Alert variant="warning" title="Check the original transaction first">
                The saved transaction may still complete. Starting another deposit could convert and deposit twice your intended amount and incur additional fees. Check its status in your wallet or the block explorer before continuing.
              </Alert>
              <label className="flex items-start gap-2 text-sm text-content-secondary">
                <input
                  type="checkbox"
                  checked={restartAcknowledged}
                  onChange={(event) => { setRestartAcknowledged(event.target.checked) }}
                />
                I understand the original transaction may still complete.
              </label>
              <Button type="button" variant="danger" disabled={!restartAcknowledged} onClick={onRestartPending}>
                Stop tracking and start a new deposit
              </Button>
            </>
          ) : (
            <Button type="button" variant="secondary" onClick={() => { setShowRestartConfirmation(true) }}>
              Stop tracking this transaction
            </Button>
          )}
        </div>
      ) : null}

      {stage === 'ready_to_deposit' || stage === 'depositing_margin' ? (
        <ModalActions
          secondary={
            <Button
              type="button"
              variant="secondary"
              disabled={stage === 'depositing_margin'}
              onClick={onDismiss}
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
              onClick={onCompleteMarginDeposit}
            >
              Deposit to margin
            </Button>
          }
        />
      ) : stage === 'failed' ? (
        <ModalActions
          secondary={
            <Button type="button" variant="secondary" onClick={onCloseModal}>
              Close
            </Button>
          }
          primary={
            <Button type="button" variant="accent" onClick={onDismiss}>
              Try again
            </Button>
          }
        />
      ) : (
        <ModalActions
          secondary={
            <Button
              type="button"
              variant="secondary"
              disabled={
                stage === 'switching_origin_chain' ||
                stage === 'checking_allowance' ||
                stage === 'resetting_allowance' ||
                stage === 'approving' ||
                stage === 'signing_bridge'
              }
              onClick={onCloseModal}
            >
              Close (tracks in background)
            </Button>
          }
        />
      )}
    </div>
  )
}
