import { useCallback, useEffect, useRef, useState } from 'react'
import { Result } from 'better-result'
import { getPublicClient } from '@wagmi/core'
import type { Address, PublicClient } from 'viem'
import { useConfig } from 'wagmi'
import { trackPerpsBridgeEvent } from '../analytics/perps'
import { bridgeClient } from '../bridge/client'
import {
  clearActiveDepositAddress,
  getActiveDepositAddress,
  saveActiveDepositAddress,
  updateActiveDepositAddressStatus,
} from '../bridge/journal'
import {
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_ADDRESS,
  getDepositAddressChain,
  getDepositAddressToken,
} from '../bridge/registry'
import type {
  ActiveDepositAddressRecord,
  RelayDepositAddressStatus,
  RelayDepositChainId,
} from '../bridge/types'
import { computeDepositableBridgeAmount } from '../bridge/validation'
import { ERC20_ABI } from '../contracts/abis'
import { parseTransactionError } from '../utils/errors'
import { useSwitchEvmChain } from './useSwitchEvmChain'

const DEPOSIT_ADDRESS_POLL_INTERVAL_MS = 4_000

export type DepositAddressStage =
  | 'idle'
  | 'generating'
  | 'awaiting_transfer'
  | 'depositing'
  | 'processing'
  | 'verifying_receipt'
  | 'ready_to_deposit'
  | 'depositing_margin'
  | 'completed'
  | 'refunded'
  | 'failed'

export interface UseDepositAddressParams {
  ownerAddress?: Address
  connectedChainId?: number
  currentOwnerUsdgBalance?: bigint
  onBalanceRefresh?: () => void
  onDepositToMargin: (amount: bigint) => Promise<void>
}

export interface UseDepositAddressResult {
  stage: DepositAddressStage
  activeRecord: ActiveDepositAddressRecord | null
  status: RelayDepositAddressStatus | null
  depositableAmount: bigint
  creditedAmount: bigint
  error: string | null
  isBusy: boolean
  generateDepositAddress: (params: {
    originChainId: RelayDepositChainId
    originToken: string
    refundTo?: string
    preBridgeArbUsdgBalance: bigint
  }) => Promise<void>
  completeMarginDeposit: () => Promise<void>
  resetDepositAddress: () => Promise<void>
  resetError: () => void
}

function parseReadableError(error: unknown, fallback: string): string {
  const parsed = parseTransactionError(error)
  if (parsed._tag === 'UserRejectedError') return 'Request rejected in your wallet.'
  if (error instanceof Error && error.message.trim().length > 0) return error.message
  return parsed.message || fallback
}

function stageFromRelayStatus(status: RelayDepositAddressStatus['status']): DepositAddressStage {
  switch (status) {
    case 'waiting':
      return 'awaiting_transfer'
    case 'depositing':
      return 'depositing'
    case 'pending':
    case 'submitted':
      return 'processing'
    case 'refund':
      return 'refunded'
    case 'failure':
      return 'failed'
    case 'success':
      return 'verifying_receipt'
  }
}

export function useDepositAddress({
  ownerAddress,
  connectedChainId,
  currentOwnerUsdgBalance,
  onBalanceRefresh,
  onDepositToMargin,
}: UseDepositAddressParams): UseDepositAddressResult {
  const wagmiConfig = useConfig()
  const { switchToChain } = useSwitchEvmChain()
  const [stage, setStage] = useState<DepositAddressStage>('idle')
  const [activeRecord, setActiveRecord] = useState<ActiveDepositAddressRecord | null>(null)
  const [status, setStatus] = useState<RelayDepositAddressStatus | null>(null)
  const [depositableAmount, setDepositableAmount] = useState<bigint>(0n)
  const [creditedAmount, setCreditedAmount] = useState<bigint>(0n)
  const [error, setError] = useState<string | null>(null)
  const activeRunIdRef = useRef(0)

  const readArbitrumUsdgBalance = useCallback(async (account: Address): Promise<bigint> => {
    const arbClient = getPublicClient(wagmiConfig, { chainId: BRIDGE_DESTINATION_CHAIN_ID }) as PublicClient | undefined
    if (!arbClient) return currentOwnerUsdgBalance ?? 0n
    try {
      return await arbClient.readContract({
        address: BRIDGE_DESTINATION_USDG_ADDRESS,
        abi: ERC20_ABI,
        functionName: 'balanceOf',
        args: [account],
      })
    } catch {
      return currentOwnerUsdgBalance ?? 0n
    }
  }, [currentOwnerUsdgBalance, wagmiConfig])

  const finalizeSettledUsdg = useCallback(async (
    record: ActiveDepositAddressRecord,
    settledStatus: RelayDepositAddressStatus | null,
    runId: number,
  ) => {
    setStage('verifying_receipt')
    const latestBalance = await readArbitrumUsdgBalance(record.ownerAddress)
    if (activeRunIdRef.current !== runId) return
    const preBalance = BigInt(record.preBridgeArbUsdgBalance || '0')
    const computed = computeDepositableBridgeAmount({
      reportedReceivedAmount: settledStatus?.receivedUsdgAmount,
      preBridgeBalance: preBalance,
      currentOwnerBalance: latestBalance,
    })
    const fallbackAmount = computed > 0n ? computed : latestBalance
    setDepositableAmount(fallbackAmount)
    setStage('ready_to_deposit')
    onBalanceRefresh?.()
  }, [onBalanceRefresh, readArbitrumUsdgBalance])

  const finalizeSettledUsdgRef = useRef(finalizeSettledUsdg)
  useEffect(() => {
    finalizeSettledUsdgRef.current = finalizeSettledUsdg
  }, [finalizeSettledUsdg])

  // Hydrate any saved active deposit address from IndexedDB when ownerAddress changes.
  useEffect(() => {
    const runId = ++activeRunIdRef.current
    if (!ownerAddress) {
      queueMicrotask(() => {
        if (activeRunIdRef.current !== runId) return
        setActiveRecord(null)
        setStatus(null)
        setDepositableAmount(0n)
        setCreditedAmount(0n)
        setStage('idle')
        setError(null)
      })
      return
    }
    let cancelled = false
    void getActiveDepositAddress(ownerAddress).then((saved) => {
      if (cancelled || activeRunIdRef.current !== runId) return
      if (!saved || Date.now() >= saved.expiresAtMs) {
        if (saved) void clearActiveDepositAddress(ownerAddress)
        setActiveRecord(null)
        setStatus(null)
        setDepositableAmount(0n)
        setCreditedAmount(0n)
        setStage('idle')
        return
      }
      setActiveRecord(saved)
      setStatus(saved.lastStatus ?? null)
      if (saved.lastStatus?.status === 'success') {
        void finalizeSettledUsdgRef.current(saved, saved.lastStatus, runId)
      } else if (saved.lastStatus?.status === 'refund') {
        setStage('refunded')
      } else if (saved.lastStatus?.status === 'failure') {
        setStage('failed')
        setError(saved.lastStatus.revertReason ?? 'Deposit could not be completed and is being refunded.')
      } else {
        setStage(saved.lastStatus ? stageFromRelayStatus(saved.lastStatus.status) : 'awaiting_transfer')
      }
    })
    return () => {
      cancelled = true
    }
  }, [ownerAddress])

  // Poll Relay status while awaiting or settling a deposit address transfer.
  useEffect(() => {
    const isPollingStage =
      stage === 'awaiting_transfer' || stage === 'depositing' || stage === 'processing'
    if (!isPollingStage || !activeRecord) return undefined
    const runId = activeRunIdRef.current
    let cancelled = false
    let timerId: number | undefined
    const isStaleRun = () => cancelled || activeRunIdRef.current !== runId

    const pollOnce = async () => {
      const result = await bridgeClient.getDepositAddressStatus({
        requestId: activeRecord.requestId,
        depositAddress: activeRecord.depositAddress,
      })
      if (isStaleRun()) return

      if (Result.isOk(result)) {
        const nextStatus = result.value
        setStatus(nextStatus)
        await updateActiveDepositAddressStatus(
          activeRecord.ownerAddress,
          activeRecord.depositAddress,
          nextStatus,
        )
        if (isStaleRun()) return

        if (nextStatus.status === 'success') {
          trackPerpsBridgeEvent('deposit_address_settled', {
            from_chain: activeRecord.originChainId,
            from_token: activeRecord.originTokenSymbol,
          })
          await finalizeSettledUsdgRef.current(activeRecord, nextStatus, runId)
          return
        }
        if (nextStatus.status === 'refund') {
          await clearActiveDepositAddress(activeRecord.ownerAddress)
          setStage('refunded')
          return
        }
        if (nextStatus.status === 'failure') {
          setStage('failed')
          setError(nextStatus.revertReason ?? 'Transfer could not be settled. Funds will be returned to your refund address.')
          return
        }
        const nextStage = stageFromRelayStatus(nextStatus.status)
        if (nextStage !== stage) {
          setStage(nextStage)
        }
      }

      if (!isStaleRun()) {
        timerId = window.setTimeout(() => {
          void pollOnce()
        }, DEPOSIT_ADDRESS_POLL_INTERVAL_MS)
      }
    }

    void pollOnce()
    return () => {
      cancelled = true
      if (timerId !== undefined) window.clearTimeout(timerId)
    }
  }, [activeRecord, stage])

  const generateDepositAddress = useCallback(async ({
    originChainId,
    originToken,
    refundTo,
    preBridgeArbUsdgBalance,
  }: {
    originChainId: RelayDepositChainId
    originToken: string
    refundTo?: string
    preBridgeArbUsdgBalance: bigint
  }) => {
    if (!ownerAddress) {
      setError('Sign in or connect a wallet before generating a deposit address.')
      setStage('failed')
      return
    }
    const chain = getDepositAddressChain(originChainId)
    const token = getDepositAddressToken(originChainId, originToken)
    if (!chain || !token) {
      setError('Selected network or stablecoin is not supported.')
      setStage('failed')
      return
    }

    const runId = ++activeRunIdRef.current
    setError(null)
    setCreditedAmount(0n)
    setDepositableAmount(0n)
    setStage('generating')

    const result = await bridgeClient.createDepositAddress({
      originChainId,
      originToken: token.address,
      recipient: ownerAddress,
      refundTo,
    })
    if (activeRunIdRef.current !== runId) return

    if (Result.isError(result)) {
      setError(result.error.message)
      setStage('failed')
      return
    }

    const quote = result.value
    const record: ActiveDepositAddressRecord = {
      ownerAddress,
      originChainId,
      originToken: token.address,
      originTokenSymbol: token.symbol,
      originTokenDecimals: token.decimals,
      depositAddress: quote.depositAddress,
      depositAddressType: quote.depositAddressType,
      requestId: quote.requestId,
      refundTo: quote.refundTo,
      estimatedUsdgFormatted: quote.estimatedUsdgFormatted,
      relayerFeeUsd: quote.relayerFeeUsd,
      gasFeeUsd: quote.gasFeeUsd,
      timeEstimateSeconds: quote.timeEstimateSeconds,
      preBridgeArbUsdgBalance: preBridgeArbUsdgBalance.toString(),
      createdAtMs: quote.createdAtMs,
      expiresAtMs: quote.expiresAtMs,
    }
    await saveActiveDepositAddress(record)
    if (activeRunIdRef.current !== runId) return

    trackPerpsBridgeEvent('deposit_address_created', {
      from_chain: originChainId,
      from_token: token.symbol,
    })
    setActiveRecord(record)
    setStatus({
      provider: 'relay',
      status: 'waiting',
      requestId: quote.requestId,
      revertReason: null,
      updatedAtMs: Date.now(),
    })
    setStage('awaiting_transfer')
  }, [ownerAddress])

  const completeMarginDeposit = useCallback(async () => {
    if (!ownerAddress || depositableAmount <= 0n) {
      setError('No settled USDG balance available to deposit into margin.')
      return
    }
    setError(null)
    try {
      if (connectedChainId !== undefined && connectedChainId !== BRIDGE_DESTINATION_CHAIN_ID) {
        const switched = await switchToChain(BRIDGE_DESTINATION_CHAIN_ID, 'Arbitrum One')
        if (!switched) {
          setError('Switch your wallet back to Arbitrum One to deposit USDG into your Margin Account.')
          return
        }
      }
      setStage('depositing_margin')
      await onDepositToMargin(depositableAmount)
      await clearActiveDepositAddress(ownerAddress)
      trackPerpsBridgeEvent('handoff_deposited', {
        from_chain: activeRecord?.originChainId,
        from_token: activeRecord?.originTokenSymbol,
        tool: 'relay-deposit-address',
      })
      setCreditedAmount(depositableAmount)
      setActiveRecord(null)
      setStage('completed')
      onBalanceRefresh?.()
    } catch (cause) {
      setStage('ready_to_deposit')
      setError(parseReadableError(cause, 'USDG is safely in your Owner Wallet, but the Margin Account deposit did not complete. Retry below.'))
    }
  }, [activeRecord, connectedChainId, depositableAmount, onBalanceRefresh, onDepositToMargin, ownerAddress, switchToChain])

  const resetDepositAddress = useCallback(async () => {
    activeRunIdRef.current += 1
    if (ownerAddress) await clearActiveDepositAddress(ownerAddress)
    setActiveRecord(null)
    setStatus(null)
    setDepositableAmount(0n)
    setCreditedAmount(0n)
    setError(null)
    setStage('idle')
  }, [ownerAddress])

  const resetError = useCallback(() => {
    setError(null)
    if (stage === 'failed') setStage('idle')
  }, [stage])

  return {
    stage,
    activeRecord,
    status,
    depositableAmount,
    creditedAmount,
    error,
    isBusy: stage === 'generating' || stage === 'verifying_receipt' || stage === 'depositing_margin',
    generateDepositAddress,
    completeMarginDeposit,
    resetDepositAddress,
    resetError,
  }
}
