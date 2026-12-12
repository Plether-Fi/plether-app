import { useCallback, useEffect, useRef, useState } from 'react'
import { Result } from 'better-result'
import type { Address } from 'viem'
import { bridgeClient } from '../bridge/client'
import {
  clearActiveDepositAddress,
  getActiveDepositAddress,
  getPendingBridge,
  subscribeBridgeJournal,
  updateActiveDepositAddressStatus,
  updatePendingBridgeStatus,
} from '../bridge/journal'
import {
  BRIDGE_DESTINATION_USDG_DECIMALS,
  getBridgeChain,
  getDepositAddressChain,
} from '../bridge/registry'
import type {
  ActiveDepositAddressRecord,
  PendingBridgeRecord,
} from '../bridge/types'
import { formatBridgeTokenAmount } from '../bridge/validation'

const BACKGROUND_POLL_INTERVAL_MS = 8_000
const MIN_DIRECT_DEPOSIT_BALANCE_USDG_RAW = 1_000_000n // 1.00 USDG (6 decimals)

export interface PendingBridgeSummary {
  status: 'in_progress' | 'ready' | 'action_required'
  originChainName: string
  tokenSymbol: string
  amountDisplay?: string
  isAtomic: boolean
}

export interface PendingDepositAddressSummary {
  status: 'waiting' | 'settling' | 'ready' | 'refunded'
  originChainName: string
  tokenSymbol: string
  amountDisplay?: string
}

export interface UsePendingDepositWatcherParams {
  ownerAddress?: Address
  enabled: boolean
  depositAddressEnabled: boolean
  modalOpen: boolean
  onFundsArrived?: () => void
}

export interface UsePendingDepositWatcherResult {
  bridgeDeposit: PendingBridgeSummary | null
  depositAddress: PendingDepositAddressSummary | null
  refresh: () => void
  dismissWaitingDepositAddress: () => void
}

function parsePositiveRawAmount(raw: string | undefined): bigint | null {
  if (!raw || !/^\d+$/.test(raw)) return null
  try {
    const parsed = BigInt(raw)
    return parsed > 0n ? parsed : null
  } catch {
    return null
  }
}

function summarizeBridgeRecord(record: PendingBridgeRecord): PendingBridgeSummary {
  const originChainName = getBridgeChain(record.fromChainId)?.shortName ?? 'origin'
  const isAtomic = record.depositMode === 'atomic_margin'
  const lastStatus = record.lastStatus

  if (lastStatus?.status === 'DONE') {
    if (lastStatus.substatus === 'PARTIAL') {
      return {
        status: 'action_required',
        originChainName,
        tokenSymbol: record.fromTokenSymbol,
        isAtomic,
      }
    }
    const rawAmount = parsePositiveRawAmount(lastStatus.receiving?.amount)
      ?? parsePositiveRawAmount(record.expectedUsdgAmount)
    return {
      status: 'ready',
      originChainName,
      tokenSymbol: record.fromTokenSymbol,
      amountDisplay: rawAmount !== null
        ? formatBridgeTokenAmount(rawAmount, BRIDGE_DESTINATION_USDG_DECIMALS)
        : undefined,
      isAtomic,
    }
  }

  if (lastStatus?.status === 'FAILED' || lastStatus?.substatus === 'REFUNDED') {
    return {
      status: 'action_required',
      originChainName,
      tokenSymbol: record.fromTokenSymbol,
      isAtomic,
    }
  }

  return {
    status: 'in_progress',
    originChainName,
    tokenSymbol: record.fromTokenSymbol,
    isAtomic,
  }
}

function summarizeDepositAddressRecord(record: ActiveDepositAddressRecord): PendingDepositAddressSummary {
  const originChainName = getDepositAddressChain(record.originChainId)?.shortName ?? 'origin'
  const lastStatus = record.lastStatus

  if (lastStatus?.status === 'success') {
    const rawAmount = parsePositiveRawAmount(lastStatus.receivedUsdgAmount)
    return {
      status: 'ready',
      originChainName,
      tokenSymbol: record.originTokenSymbol,
      amountDisplay: rawAmount !== null
        ? formatBridgeTokenAmount(rawAmount, BRIDGE_DESTINATION_USDG_DECIMALS)
        : undefined,
    }
  }

  if (lastStatus?.status === 'refund' || lastStatus?.status === 'failure') {
    return {
      status: 'refunded',
      originChainName,
      tokenSymbol: record.originTokenSymbol,
    }
  }

  if (
    lastStatus?.status === 'depositing' ||
    lastStatus?.status === 'pending' ||
    lastStatus?.status === 'submitted'
  ) {
    return {
      status: 'settling',
      originChainName,
      tokenSymbol: record.originTokenSymbol,
    }
  }

  return {
    status: 'waiting',
    originChainName,
    tokenSymbol: record.originTokenSymbol,
  }
}

export function usePendingDepositWatcher({
  ownerAddress,
  enabled,
  depositAddressEnabled,
  modalOpen,
  onFundsArrived,
}: UsePendingDepositWatcherParams): UsePendingDepositWatcherResult {
  const [bridgeRecord, setBridgeRecord] = useState<PendingBridgeRecord | null>(null)
  const [depositAddressRecord, setDepositAddressRecord] = useState<ActiveDepositAddressRecord | null>(null)
  const [hydrationTick, setHydrationTick] = useState(0)
  const notifiedArrivalsRef = useRef<Set<string>>(new Set())
  const onFundsArrivedRef = useRef(onFundsArrived)
  const bridgeRecordRef = useRef<PendingBridgeRecord | null>(null)
  const depositAddressRecordRef = useRef<ActiveDepositAddressRecord | null>(null)

  useEffect(() => {
    onFundsArrivedRef.current = onFundsArrived
  }, [onFundsArrived])

  useEffect(() => {
    bridgeRecordRef.current = bridgeRecord
  }, [bridgeRecord])

  useEffect(() => {
    depositAddressRecordRef.current = depositAddressRecord
  }, [depositAddressRecord])

  const refresh = useCallback(() => {
    setHydrationTick((prev) => prev + 1)
  }, [])

  const dismissWaitingDepositAddress = useCallback(() => {
    if (!ownerAddress) return
    const current = depositAddressRecordRef.current
    if (!current) return
    const summary = summarizeDepositAddressRecord(current)
    if (summary.status !== 'waiting') return
    setDepositAddressRecord(null)
    void clearActiveDepositAddress(ownerAddress)
  }, [ownerAddress])

  // Subscribe to in-tab journal updates so creating, settling, or clearing deposits
  // updates the trade ticket banner immediately.
  useEffect(() => {
    if (!enabled || !ownerAddress) return undefined
    return subscribeBridgeJournal(() => {
      setHydrationTick((prev) => prev + 1)
    })
  }, [enabled, ownerAddress])

  // Hydrate persisted bridge + deposit-address records from IndexedDB on load,
  // owner switch, modal close, or journal change.
  useEffect(() => {
    if (!enabled || !ownerAddress) {
      queueMicrotask(() => {
        setBridgeRecord(null)
        setDepositAddressRecord(null)
      })
      return undefined
    }

    let cancelled = false
    void Promise.all([
      getPendingBridge(ownerAddress),
      depositAddressEnabled ? getActiveDepositAddress(ownerAddress) : Promise.resolve(undefined),
    ]).then(([savedBridge, savedDepositAddr]) => {
      if (cancelled) return
      setBridgeRecord(savedBridge ?? null)
      if (savedDepositAddr && Date.now() >= savedDepositAddr.expiresAtMs) {
        void clearActiveDepositAddress(ownerAddress)
        setDepositAddressRecord(null)
      } else {
        setDepositAddressRecord(savedDepositAddr ?? null)
      }
    })

    return () => {
      cancelled = true
    }
  }, [depositAddressEnabled, enabled, hydrationTick, modalOpen, ownerAddress])

  const bridgeSummary = bridgeRecord ? summarizeBridgeRecord(bridgeRecord) : null
  const depositAddressSummary = depositAddressRecord
    ? summarizeDepositAddressRecord(depositAddressRecord)
    : null

  const shouldPollBridge = Boolean(
    enabled &&
    !modalOpen &&
    ownerAddress &&
    bridgeRecord &&
    bridgeSummary?.status === 'in_progress',
  )

  const shouldPollDepositAddress = Boolean(
    enabled &&
    depositAddressEnabled &&
    !modalOpen &&
    ownerAddress &&
    depositAddressRecord &&
    (depositAddressSummary?.status === 'waiting' || depositAddressSummary?.status === 'settling'),
  )

  const bridgeOriginTxHash = bridgeRecord?.originTxHash
  const depositAddressValue = depositAddressRecord?.depositAddress

  // Gently poll Relay / LI.FI in the background while the Deposit modal is closed
  // so the trade ticket banner updates to "Funds arrived" automatically.
  // Keyed on stable primitive identifiers so updating lastStatus does not restart the poll timer.
  useEffect(() => {
    if (!ownerAddress || (!shouldPollBridge && !shouldPollDepositAddress)) return undefined
    let cancelled = false
    const isCancelled = () => cancelled
    let timerId: number | undefined

    const pollOnce = async () => {
      if (isCancelled()) return
      if (typeof document !== 'undefined' && document.visibilityState === 'hidden') {
        timerId = window.setTimeout(() => { void pollOnce() }, BACKGROUND_POLL_INTERVAL_MS)
        return
      }

      const activeBridge = bridgeRecordRef.current
      if (shouldPollBridge && activeBridge) {
        const res = await bridgeClient.getStatus({
          txHash: activeBridge.originTxHash,
          fromChainId: activeBridge.fromChainId,
          bridge: activeBridge.tool,
        })
        if (isCancelled()) return
        if (Result.isOk(res)) {
          const nextStatus = res.value
          const prevStatus = activeBridge.lastStatus
          const bridgeChanged =
            prevStatus?.status !== nextStatus.status ||
            prevStatus.substatus !== nextStatus.substatus ||
            prevStatus.receiving?.txHash !== nextStatus.receiving?.txHash ||
            prevStatus.receiving?.amount !== nextStatus.receiving?.amount
          if (bridgeChanged) {
            await updatePendingBridgeStatus(ownerAddress, activeBridge.originTxHash, nextStatus)
          }
          if (isCancelled()) return
          if (
            nextStatus.status === 'DONE' &&
            nextStatus.substatus !== 'PARTIAL' &&
            !notifiedArrivalsRef.current.has(`bridge:${activeBridge.originTxHash}`)
          ) {
            notifiedArrivalsRef.current.add(`bridge:${activeBridge.originTxHash}`)
            onFundsArrivedRef.current?.()
          }
        }
      }

      const activeDeposit = depositAddressRecordRef.current
      if (shouldPollDepositAddress && activeDeposit) {
        const res = await bridgeClient.getDepositAddressStatus({
          requestId: activeDeposit.requestId,
          depositAddress: activeDeposit.depositAddress,
        })
        if (isCancelled()) return
        if (Result.isOk(res)) {
          const nextStatus = res.value
          const prevStatus = activeDeposit.lastStatus
          const depositChanged =
            prevStatus?.status !== nextStatus.status ||
            prevStatus.requestId !== nextStatus.requestId ||
            prevStatus.originTxHash !== nextStatus.originTxHash ||
            prevStatus.destinationTxHash !== nextStatus.destinationTxHash ||
            prevStatus.receivedUsdgAmount !== nextStatus.receivedUsdgAmount
          if (depositChanged) {
            await updateActiveDepositAddressStatus(
              ownerAddress,
              activeDeposit.depositAddress,
              nextStatus,
            )
          }
          if (isCancelled()) return
          if (
            nextStatus.status === 'success' &&
            !notifiedArrivalsRef.current.has(`deposit:${activeDeposit.depositAddress}`)
          ) {
            notifiedArrivalsRef.current.add(`deposit:${activeDeposit.depositAddress}`)
            onFundsArrivedRef.current?.()
          }
        }
      }

      if (!isCancelled()) {
        timerId = window.setTimeout(() => { void pollOnce() }, BACKGROUND_POLL_INTERVAL_MS)
      }
    }

    const handleVisibilityChange = () => {
      if (document.visibilityState === 'visible') {
        if (timerId !== undefined) window.clearTimeout(timerId)
        void pollOnce()
      }
    }

    void pollOnce()
    if (typeof document !== 'undefined') {
      document.addEventListener('visibilitychange', handleVisibilityChange)
    }

    return () => {
      cancelled = true
      if (timerId !== undefined) window.clearTimeout(timerId)
      if (typeof document !== 'undefined') {
        document.removeEventListener('visibilitychange', handleVisibilityChange)
      }
    }
  }, [
    bridgeOriginTxHash,
    depositAddressValue,
    ownerAddress,
    shouldPollBridge,
    shouldPollDepositAddress,
  ])

  return {
    bridgeDeposit: enabled ? bridgeSummary : null,
    depositAddress: enabled && depositAddressEnabled ? depositAddressSummary : null,
    refresh,
    dismissWaitingDepositAddress,
  }
}

export interface PendingDepositBannerDescriptor {
  tab: 'bridge' | 'transfer'
  tone: 'arrived' | 'active' | 'attention'
  label: string
  ctaLabel: string
  dismissible?: boolean
}

export function getPendingDepositBanner(
  bridgeDeposit: PendingBridgeSummary | null,
  depositAddress: PendingDepositAddressSummary | null,
): PendingDepositBannerDescriptor | null {
  if (depositAddress?.status === 'ready') {
    return {
      tab: 'transfer',
      tone: 'arrived',
      label: depositAddress.amountDisplay
        ? `${depositAddress.amountDisplay} USDG arrived`
        : 'USDG arrived',
      ctaLabel: 'Deposit to margin',
    }
  }
  if (bridgeDeposit?.status === 'ready') {
    if (bridgeDeposit.isAtomic) {
      return {
        tab: 'bridge',
        tone: 'arrived',
        label: bridgeDeposit.amountDisplay
          ? `${bridgeDeposit.amountDisplay} USDG deposited`
          : 'Margin deposit settled',
        ctaLabel: 'View details',
      }
    }
    return {
      tab: 'bridge',
      tone: 'arrived',
      label: bridgeDeposit.amountDisplay
        ? `${bridgeDeposit.amountDisplay} USDG arrived`
        : 'USDG arrived',
      ctaLabel: 'Deposit to margin',
    }
  }
  if (bridgeDeposit?.status === 'action_required') {
    return {
      tab: 'bridge',
      tone: 'attention',
      label: 'Bridge needs attention',
      ctaLabel: 'View details',
    }
  }
  if (depositAddress?.status === 'refunded') {
    return {
      tab: 'transfer',
      tone: 'attention',
      label: 'Transfer refunded',
      ctaLabel: 'View details',
    }
  }
  if (bridgeDeposit?.status === 'in_progress') {
    return {
      tab: 'bridge',
      tone: 'active',
      label: 'Bridge deposit in progress',
      ctaLabel: 'View status',
    }
  }
  if (depositAddress?.status === 'settling') {
    return {
      tab: 'transfer',
      tone: 'active',
      label: `Settling ${depositAddress.originChainName} ${depositAddress.tokenSymbol}...`,
      ctaLabel: 'View status',
    }
  }
  if (depositAddress?.status === 'waiting') {
    return {
      tab: 'transfer',
      tone: 'active',
      label: `${depositAddress.originChainName} ${depositAddress.tokenSymbol} deposit active`,
      ctaLabel: 'View address',
      dismissible: true,
    }
  }
  return null
}

export function selectDefaultDepositTab(params: {
  preferredTab?: 'direct' | 'bridge' | 'transfer'
  isBridgeDepositAvailable: boolean
  isDepositAddressAvailable: boolean
  pendingBridge: PendingBridgeSummary | null
  pendingDepositAddress: PendingDepositAddressSummary | null
  ownerWalletBalance: bigint
  tradingAccountBalance: bigint
  isEmbeddedOwnerWallet: boolean
}): 'direct' | 'bridge' | 'transfer' {
  const {
    preferredTab,
    isBridgeDepositAvailable,
    isDepositAddressAvailable,
    pendingBridge,
    pendingDepositAddress,
    ownerWalletBalance,
    tradingAccountBalance,
    isEmbeddedOwnerWallet,
  } = params

  if (!isBridgeDepositAvailable) return 'direct'
  if (preferredTab) {
    if (preferredTab === 'transfer' && !isDepositAddressAvailable) return 'bridge'
    return preferredTab
  }

  if (isDepositAddressAvailable && pendingDepositAddress?.status === 'ready') return 'transfer'
  if (pendingBridge?.status === 'ready') return 'bridge'
  if (pendingBridge !== null) return 'bridge'
  if (isDepositAddressAvailable && pendingDepositAddress !== null) return 'transfer'

  if (
    ownerWalletBalance < MIN_DIRECT_DEPOSIT_BALANCE_USDG_RAW &&
    tradingAccountBalance < MIN_DIRECT_DEPOSIT_BALANCE_USDG_RAW
  ) {
    return isEmbeddedOwnerWallet && isDepositAddressAvailable ? 'transfer' : 'bridge'
  }

  return 'direct'
}
