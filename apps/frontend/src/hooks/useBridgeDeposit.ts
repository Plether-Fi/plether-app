import { useCallback, useEffect, useRef, useState } from 'react'
import { marginClearinghouseFundingAbi } from '@plether-fi/perps-aa-client'
import { Result } from 'better-result'
import { getPublicClient, getWalletClient } from '@wagmi/core'
import { isAddressEqual, parseEventLogs, zeroAddress, type Address, type Hex, type Log, type PublicClient, type WalletClient } from 'viem'
import { useConfig } from 'wagmi'
import { trackPerpsBridgeEvent, perpsErrorProperties } from '../analytics/perps'
import { bridgeClient } from '../bridge/client'
import {
  clearPendingBridge,
  getPendingBridge,
  savePendingBridge,
  updatePendingBridgeStatus,
} from '../bridge/journal'
import {
  BRIDGE_DESTINATION_CHAIN_ID,
  BRIDGE_DESTINATION_USDG_ADDRESS,
  BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS,
  getBridgeChain,
  NON_STANDARD_ERC20_APPROVE_ABI,
} from '../bridge/registry'
import type {
  BridgeQuote,
  BridgeStatus,
  BridgeTokenDefinition,
  PendingBridgeRecord,
} from '../bridge/types'
import {
  computeDepositableBridgeAmount,
  isBridgeTokenMatchedAddress,
  validateBridgeQuote,
} from '../bridge/validation'
import { ERC20_ABI } from '../contracts/abis'
import { formatReadableWalletError } from '../utils/errors'
import { useSwitchEvmChain } from './useSwitchEvmChain'

const STATUS_POLL_INTERVAL_MS = 5_000
const RECEIPT_TIMEOUT_MS = 120_000

export type BridgeDepositStage =
  | 'idle'
  | 'switching_origin_chain'
  | 'checking_allowance'
  | 'resetting_allowance'
  | 'approving'
  | 'signing_bridge'
  | 'waiting_origin_tx'
  | 'origin_replaced'
  | 'bridging'
  | 'verifying_receipt'
  | 'ready_to_deposit'
  | 'depositing_margin'
  | 'completed'
  | 'partial_received'
  | 'refunded'
  | 'failed'

export interface UseBridgeDepositParams {
  ownerAddress?: Address
  tradingAccountAddress?: Address
  depositAdapterAddress?: Address | null
  verifyTradingAccount?: () => Promise<Address>
  connectedChainId?: number
  currentOwnerUsdgBalance?: bigint
  onBalanceRefresh?: () => void
  onDepositToMargin: (amount: bigint) => Promise<void>
}

export interface UseBridgeDepositResult {
  stage: BridgeDepositStage
  pendingRecord: PendingBridgeRecord | null
  status: BridgeStatus | null
  depositableAmount: bigint
  creditedAmount: bigint
  error: string | null
  isBusy: boolean
  executeBridge: (params: {
    quote: BridgeQuote
    token: BridgeTokenDefinition
    preBridgeArbUsdgBalance: bigint
  }) => Promise<void>
  completeMarginDeposit: () => Promise<void>
  dismissPending: (acknowledgeUnconfirmedOrigin?: boolean) => Promise<void>
  resetError: () => void
  restoreDestinationChainIfSwitched: () => void
}

function isBusyStage(stage: BridgeDepositStage): boolean {
  return (
    stage === 'switching_origin_chain' ||
    stage === 'checking_allowance' ||
    stage === 'resetting_allowance' ||
    stage === 'approving' ||
    stage === 'signing_bridge' ||
    stage === 'waiting_origin_tx' ||
    stage === 'bridging' ||
    stage === 'verifying_receipt' ||
    stage === 'depositing_margin'
  )
}

function parseReadableError(error: unknown, fallback: string): string {
  return formatReadableWalletError(error, fallback)
}

function extractDepositForAmountFromLogs(
  logs: readonly Log[] | undefined,
  params: { beneficiary?: Address; adapterAddress?: Address },
): bigint {
  if (!logs || logs.length === 0 || !params.beneficiary) return 0n
  try {
    const parsed = parseEventLogs({
      abi: marginClearinghouseFundingAbi,
      eventName: 'DepositFor',
      logs: [...logs],
    })
    let total = 0n
    for (const entry of parsed) {
      if (!isAddressEqual(entry.address, BRIDGE_MARGIN_CLEARINGHOUSE_ADDRESS)) continue
      if (!isAddressEqual(entry.args.account, params.beneficiary)) continue
      if (params.adapterAddress && !isAddressEqual(entry.args.payer, params.adapterAddress)) continue
      total += entry.args.amount
    }
    return total
  } catch {
    return 0n
  }
}

export function useBridgeDeposit({
  ownerAddress,
  tradingAccountAddress,
  depositAdapterAddress,
  verifyTradingAccount,
  connectedChainId,
  currentOwnerUsdgBalance,
  onBalanceRefresh,
  onDepositToMargin,
}: UseBridgeDepositParams): UseBridgeDepositResult {
  const wagmiConfig = useConfig()
  const { switchToChain } = useSwitchEvmChain()
  const [stage, setStage] = useState<BridgeDepositStage>('idle')
  const [pendingRecord, setPendingRecord] = useState<PendingBridgeRecord | null>(null)
  const [status, setStatus] = useState<BridgeStatus | null>(null)
  const [depositableAmount, setDepositableAmount] = useState<bigint>(0n)
  const [creditedAmount, setCreditedAmount] = useState<bigint>(0n)
  const [error, setError] = useState<string | null>(null)
  const activeRunIdRef = useRef(0)
  const isExecutingRef = useRef(false)
  const hydratedOwnerRef = useRef<Address | undefined>(undefined)
  const switchedFromArbitrumRef = useRef(false)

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

  const finalizeReceiptCheck = useCallback(async (
    record: PendingBridgeRecord,
    finalStatus: BridgeStatus | null,
    runId: number,
  ) => {
    setStage('verifying_receipt')
    const latestBalance = await readArbitrumUsdgBalance(record.ownerAddress)
    if (activeRunIdRef.current !== runId) return
    const preBalance = BigInt(record.preBridgeArbUsdgBalance || '0')
    const reportedAmount =
      finalStatus?.receiving?.token &&
      isBridgeTokenMatchedAddress(finalStatus.receiving.token.address, BRIDGE_DESTINATION_USDG_ADDRESS)
        ? finalStatus.receiving.amount
        : undefined
    const computed = computeDepositableBridgeAmount({
      reportedReceivedAmount: reportedAmount,
      preBridgeBalance: preBalance,
      currentOwnerBalance: latestBalance,
    })
    const fallbackAmount = computed > 0n
      ? computed
      : latestBalance > 0n
        ? (BigInt(record.expectedUsdgMin) <= latestBalance ? BigInt(record.expectedUsdgMin) : latestBalance)
        : 0n
    setDepositableAmount(fallbackAmount)
    setStage('ready_to_deposit')
    onBalanceRefresh?.()
  }, [onBalanceRefresh, readArbitrumUsdgBalance])

  const finalizeAtomicReceiptCheck = useCallback(async (
    record: PendingBridgeRecord,
    finalStatus: BridgeStatus | null,
    runId: number,
    knownReceiptLogs?: readonly Log[],
  ) => {
    if (finalStatus?.substatus === 'PARTIAL') {
      if (isBridgeTokenMatchedAddress(finalStatus.receiving?.token?.address, BRIDGE_DESTINATION_USDG_ADDRESS)) {
        // Adapter reverted on Arbitrum and LI.FI Receiver safely sent USDG to Owner Wallet.
        // Fall back smoothly to the 1-click gasless Margin Account handoff.
        await finalizeReceiptCheck(record, finalStatus, runId)
        return
      }
      setStage('partial_received')
      onBalanceRefresh?.()
      return
    }

    setStage('verifying_receipt')
    let logs = knownReceiptLogs
    let receiptChecked = knownReceiptLogs !== undefined
    if (!logs && finalStatus?.receiving?.txHash) {
      const arbClient = getPublicClient(wagmiConfig, { chainId: BRIDGE_DESTINATION_CHAIN_ID }) as PublicClient | undefined
      if (arbClient) {
        try {
          const destReceipt = await arbClient.getTransactionReceipt({ hash: finalStatus.receiving.txHash })
          logs = destReceipt.logs
          receiptChecked = true
        } catch {
          receiptChecked = false
        }
      }
    }
    if (activeRunIdRef.current !== runId) return

    const verifiedCredit = extractDepositForAmountFromLogs(logs, {
      beneficiary: record.beneficiary ?? tradingAccountAddress,
      adapterAddress: record.depositAdapterAddress,
    })

    if (verifiedCredit > 0n) {
      await clearPendingBridge(record.ownerAddress)
      if (activeRunIdRef.current !== runId) return
      trackPerpsBridgeEvent('atomic_deposited', {
        from_chain: record.fromChainId,
        from_token: record.fromTokenSymbol,
        tool: record.tool,
      })
      setCreditedAmount(verifiedCredit)
      setDepositableAmount(0n)
      setPendingRecord(null)
      setStage('completed')
      onBalanceRefresh?.()
      return
    }

    // If DepositFor was not observed in receipt logs, inspect Owner Wallet USDG balance
    // to catch a silent Receiver fallback to toFallbackAddress.
    const latestOwnerBalance = await readArbitrumUsdgBalance(record.ownerAddress)
    if (activeRunIdRef.current !== runId) return
    const preBalance = BigInt(record.preBridgeArbUsdgBalance || '0')
    if (latestOwnerBalance > preBalance) {
      await finalizeReceiptCheck(record, finalStatus, runId)
      return
    }

    if (!receiptChecked && finalStatus?.status === 'DONE' && finalStatus.substatus === 'COMPLETED') {
      const estimatedCredit =
        finalStatus.receiving?.amount && /^[1-9]\d*$/.test(finalStatus.receiving.amount)
          ? BigInt(finalStatus.receiving.amount)
          : BigInt(record.expectedUsdgAmount)
      await clearPendingBridge(record.ownerAddress)
      if (activeRunIdRef.current !== runId) return
      trackPerpsBridgeEvent('atomic_deposited', {
        from_chain: record.fromChainId,
        from_token: record.fromTokenSymbol,
        tool: record.tool,
      })
      setCreditedAmount(estimatedCredit)
      setDepositableAmount(0n)
      setPendingRecord(null)
      setStage('completed')
      onBalanceRefresh?.()
      return
    }

    setStage('failed')
    setError('The Arbitrum settlement completed, but the Margin Account credit could not be verified yet. Check your transaction on Arbiscan.')
    onBalanceRefresh?.()
  }, [finalizeReceiptCheck, onBalanceRefresh, readArbitrumUsdgBalance, tradingAccountAddress, wagmiConfig])

  const finalizeReceiptCheckRef = useRef(finalizeReceiptCheck)
  useEffect(() => {
    finalizeReceiptCheckRef.current = finalizeReceiptCheck
  }, [finalizeReceiptCheck])

  const finalizeAtomicReceiptCheckRef = useRef(finalizeAtomicReceiptCheck)
  useEffect(() => {
    finalizeAtomicReceiptCheckRef.current = finalizeAtomicReceiptCheck
  }, [finalizeAtomicReceiptCheck])

  const confirmOriginReceipt = useCallback(async (record: PendingBridgeRecord, runId: number) => {
    let replacementReason: 'cancelled' | 'replaced' | 'repriced' | undefined
    let replacementHash: Hex | undefined

    try {
      const originClient = getPublicClient(wagmiConfig, { chainId: record.fromChainId }) as PublicClient | undefined
      if (!originClient) throw new Error('Origin network RPC is unavailable.')
      const receipt = await originClient.waitForTransactionReceipt({
        hash: record.originTxHash,
        timeout: RECEIPT_TIMEOUT_MS,
        onReplaced: ({ reason, transaction }) => {
          replacementReason = reason
          replacementHash = transaction.hash
        },
      })
      if (activeRunIdRef.current !== runId) return true

      if (replacementReason === 'cancelled' || replacementReason === 'replaced') {
        setStage('origin_replaced')
        setError('Your origin transaction was replaced by a different transaction. Check your wallet activity before starting another deposit.')
        return true
      }

      const confirmedRecord = replacementHash && replacementHash !== record.originTxHash
        ? {
            ...record,
            originTxHash: replacementHash,
            ...(record.lastStatus ? {
              lastStatus: {
                ...record.lastStatus,
                sending: { ...record.lastStatus.sending, txHash: replacementHash },
              },
            } : {}),
          }
        : record
      if (confirmedRecord !== record) {
        await savePendingBridge(confirmedRecord)
        if (activeRunIdRef.current !== runId) return true
        setPendingRecord(confirmedRecord)
        setStatus((current) => current
          ? { ...current, sending: { ...current.sending, txHash: confirmedRecord.originTxHash } }
          : current)
      }

      if (receipt.status !== 'success') {
        await clearPendingBridge(confirmedRecord.ownerAddress)
        if (activeRunIdRef.current !== runId) return true
        setStage('failed')
        setError(`The ${record.fromChainId === BRIDGE_DESTINATION_CHAIN_ID ? 'swap' : 'bridge'} transaction reverted on ${getBridgeChain(record.fromChainId)?.name ?? 'the origin network'}.`)
        return true
      }

      setError(null)
      if (record.fromChainId === BRIDGE_DESTINATION_CHAIN_ID) {
        const doneStatus: BridgeStatus = {
          status: 'DONE',
          substatus: 'COMPLETED',
          sending: { txHash: confirmedRecord.originTxHash, chainId: BRIDGE_DESTINATION_CHAIN_ID, amount: record.fromAmount },
          receiving: {
            txHash: confirmedRecord.originTxHash,
            chainId: BRIDGE_DESTINATION_CHAIN_ID,
            token: {
              address: BRIDGE_DESTINATION_USDG_ADDRESS,
              symbol: 'USDG',
              decimals: 6,
            },
          },
        }
        setStatus(doneStatus)
        await updatePendingBridgeStatus(confirmedRecord.ownerAddress, confirmedRecord.originTxHash, doneStatus)
        if (activeRunIdRef.current !== runId) return true
        if (confirmedRecord.depositMode === 'atomic_margin') {
          await finalizeAtomicReceiptCheckRef.current(confirmedRecord, doneStatus, runId, receipt.logs)
        } else {
          await finalizeReceiptCheckRef.current(confirmedRecord, doneStatus, runId)
        }
      } else {
        setStage('bridging')
      }
      return true
    } catch {
      if (activeRunIdRef.current !== runId) return true
      // An unavailable receipt leaves the submitted transaction's outcome unknown.
      setStage(record.fromChainId === BRIDGE_DESTINATION_CHAIN_ID ? 'verifying_receipt' : 'bridging')
      setError('The origin transaction has not been confirmed yet. Plether will keep checking the saved transaction hash.')
      return false
    }
  }, [wagmiConfig])

  const confirmOriginReceiptRef = useRef(confirmOriginReceipt)
  useEffect(() => {
    confirmOriginReceiptRef.current = confirmOriginReceipt
  }, [confirmOriginReceipt])

  // Hydrate any in-flight bridge from IndexedDB only when ownerAddress genuinely changes.
  // Never abort an active executeBridge() run when wagmi/Privy momentarily flickers
  // ownerAddress to undefined during a cross-chain wallet_switchEthereumChain call.
  useEffect(() => {
    if (isExecutingRef.current) {
      if (
        !ownerAddress ||
        (hydratedOwnerRef.current && isAddressEqual(hydratedOwnerRef.current, ownerAddress))
      ) {
        return
      }
    }
    if (
      ownerAddress &&
      hydratedOwnerRef.current &&
      isAddressEqual(hydratedOwnerRef.current, ownerAddress)
    ) {
      return
    }
    hydratedOwnerRef.current = ownerAddress
    const runId = ++activeRunIdRef.current
    if (!ownerAddress) {
      queueMicrotask(() => {
        if (activeRunIdRef.current !== runId) return
        setPendingRecord(null)
        setStatus(null)
        setDepositableAmount(0n)
        setCreditedAmount(0n)
        setStage('idle')
        setError(null)
      })
      return
    }
    let cancelled = false
    void getPendingBridge(ownerAddress).then((saved) => {
      if (cancelled || activeRunIdRef.current !== runId) return
      if (!saved) {
        setPendingRecord(null)
        setStatus(null)
        setDepositableAmount(0n)
        setCreditedAmount(0n)
        setStage('idle')
        return
      }
      setPendingRecord(saved)
      setStatus(saved.lastStatus ?? null)
      if (saved.lastStatus?.status === 'DONE') {
        if (saved.lastStatus.substatus === 'REFUNDED') {
          setStage('refunded')
        } else if (saved.depositMode === 'atomic_margin') {
          void finalizeAtomicReceiptCheckRef.current(saved, saved.lastStatus, runId)
        } else if (saved.lastStatus.substatus === 'PARTIAL') {
          setStage('partial_received')
        } else {
          void finalizeReceiptCheckRef.current(saved, saved.lastStatus, runId)
        }
      } else if (saved.lastStatus?.status === 'FAILED') {
        setStage('failed')
        setError(saved.lastStatus.substatusMessage ?? 'Bridge transfer failed. Check your origin wallet activity.')
      } else {
        setStage(saved.fromChainId === BRIDGE_DESTINATION_CHAIN_ID ? 'verifying_receipt' : 'bridging')
      }
    })
    return () => {
      cancelled = true
    }
  }, [ownerAddress])

  // Same-chain swaps have no bridge settlement to poll. Resume the saved
  // origin receipt after a reload or an RPC timeout.
  useEffect(() => {
    if (
      stage !== 'verifying_receipt' ||
      pendingRecord?.fromChainId !== BRIDGE_DESTINATION_CHAIN_ID ||
      pendingRecord.lastStatus?.status === 'DONE' ||
      status?.status === 'DONE'
    ) return undefined

    const runId = activeRunIdRef.current
    let cancelled = false
    let timerId: number | undefined
    const checkReceipt = async () => {
      const resolved = await confirmOriginReceiptRef.current(pendingRecord, runId)
      if (!resolved && !cancelled && activeRunIdRef.current === runId) {
        timerId = window.setTimeout(() => { void checkReceipt() }, STATUS_POLL_INTERVAL_MS)
      }
    }
    void checkReceipt()
    return () => {
      cancelled = true
      if (timerId !== undefined) window.clearTimeout(timerId)
    }
  }, [pendingRecord, stage, status?.status])

  // Poll /api/bridge/v1/status while in 'bridging' stage.
  useEffect(() => {
    if (stage !== 'bridging' || !pendingRecord) return undefined
    const runId = activeRunIdRef.current
    let cancelled = false
    let timerId: number | undefined
    const isStaleRun = () => cancelled || activeRunIdRef.current !== runId

    const pollOnce = async () => {
      const result = await bridgeClient.getStatus({
        txHash: pendingRecord.originTxHash,
        fromChainId: pendingRecord.fromChainId,
        bridge: pendingRecord.tool,
      })
      if (isStaleRun()) return

      if (Result.isOk(result)) {
        const nextStatus = result.value
        setStatus(nextStatus)
        await updatePendingBridgeStatus(pendingRecord.ownerAddress, pendingRecord.originTxHash, nextStatus)
        if (isStaleRun()) return

        if (nextStatus.status === 'DONE') {
          setError(null)
          trackPerpsBridgeEvent('settled', {
            status: nextStatus.status,
            substatus: nextStatus.substatus,
            from_chain: pendingRecord.fromChainId,
            from_token: pendingRecord.fromTokenSymbol,
            tool: pendingRecord.tool,
          })
          if (nextStatus.substatus === 'REFUNDED') {
            await clearPendingBridge(pendingRecord.ownerAddress)
            setStage('refunded')
            return
          }
          if (pendingRecord.depositMode === 'atomic_margin') {
            await finalizeAtomicReceiptCheckRef.current(pendingRecord, nextStatus, runId)
            return
          }
          if (nextStatus.substatus === 'PARTIAL') {
            setStage('partial_received')
            onBalanceRefresh?.()
            return
          }
          await finalizeReceiptCheckRef.current(pendingRecord, nextStatus, runId)
          return
        }

        if (nextStatus.status === 'FAILED') {
          trackPerpsBridgeEvent('failed', {
            status: nextStatus.status,
            substatus: nextStatus.substatus,
            from_chain: pendingRecord.fromChainId,
            from_token: pendingRecord.fromTokenSymbol,
            tool: pendingRecord.tool,
          })
          setStage('failed')
          setError(nextStatus.substatusMessage ?? 'Bridge transfer did not complete. Check explorer for refund details.')
          return
        }
      }

      if (!isStaleRun()) {
        timerId = window.setTimeout(() => {
          void pollOnce()
        }, STATUS_POLL_INTERVAL_MS)
      }
    }

    void pollOnce()
    return () => {
      cancelled = true
      if (timerId !== undefined) window.clearTimeout(timerId)
    }
  }, [onBalanceRefresh, pendingRecord, stage])

  const executeBridge = useCallback(async ({
    quote,
    token,
    preBridgeArbUsdgBalance,
  }: {
    quote: BridgeQuote
    token: BridgeTokenDefinition
    preBridgeArbUsdgBalance: bigint
  }) => {
    if (!ownerAddress) {
      setError('Connect an EVM wallet before bridging.')
      setStage('failed')
      return
    }
    if (isExecutingRef.current || pendingRecord) {
      setError('A submitted deposit is still being tracked. Check its status before starting another.')
      return
    }
    const originChain = getBridgeChain(quote.fromChainId)
    if (!originChain) {
      setError('Selected origin network is not supported.')
      setStage('failed')
      return
    }
    const isAtomic = quote.depositMode === 'atomic_margin'
    const validation = validateBridgeQuote(quote, {
      fromChainId: originChain.chainId,
      fromToken: token.address,
      fromAmount: BigInt(quote.fromAmount),
      fromAddress: ownerAddress,
      beneficiary: isAtomic ? tradingAccountAddress : undefined,
      expectedAdapterAddress: isAtomic ? (depositAdapterAddress ?? undefined) : undefined,
    })
    if (Result.isError(validation)) {
      setError(validation.error.message)
      setStage('failed')
      return
    }

    const runId = ++activeRunIdRef.current
    isExecutingRef.current = true
    hydratedOwnerRef.current = ownerAddress
    setError(null)
    setCreditedAmount(0n)
    const fromAmount = BigInt(quote.fromAmount)

    const acquireWalletClientOnOrigin = async (): Promise<WalletClient> => {
      let lastError: unknown
      for (let attempt = 0; attempt < 12; attempt += 1) {
        try {
          const client = await getWalletClient(wagmiConfig, { chainId: originChain.chainId }) as WalletClient
          const activeChainId = await client.getChainId()
          if (activeChainId === originChain.chainId) return client
          lastError = new Error(`Switch your wallet to ${originChain.name} to continue.`)
        } catch (cause) {
          lastError = cause
        }
        if (attempt < 11) {
          await new Promise((resolve) => {
            window.setTimeout(resolve, 150)
          })
        }
      }
      if (lastError instanceof Error) throw lastError
      throw new Error(`Switch your wallet to ${originChain.name} to continue.`)
    }

    const assertSameOwner = async (walletClient: WalletClient) => {
      const addresses = await walletClient.getAddresses()
      const selected = addresses.at(0)
      if (activeRunIdRef.current !== runId || !selected || !isAddressEqual(selected, ownerAddress)) {
        throw new Error('The connected wallet changed. Restart the bridge deposit.')
      }
      const activeChainId = await walletClient.getChainId()
      if (activeChainId !== originChain.chainId) {
        throw new Error(`Switch your wallet to ${originChain.name} to continue.`)
      }
    }

    try {
      if (isAtomic) {
        if (!quote.beneficiary || isAddressEqual(quote.beneficiary, zeroAddress)) {
          throw new Error('Your Plether Margin Account address could not be verified.')
        }
        if (verifyTradingAccount) {
          const verifiedBeneficiary = await verifyTradingAccount()
          if (activeRunIdRef.current !== runId) return
          if (!isAddressEqual(verifiedBeneficiary, quote.beneficiary)) {
            throw new Error('The Margin Account recipient could not be verified. Refresh the quote and retry.')
          }
        }
      }
      if (connectedChainId !== originChain.chainId) {
        setStage('switching_origin_chain')
        const switched = await switchToChain(originChain.chainId, originChain.name)
        if (!switched) {
          setStage('failed')
          setError(`Switch your wallet to ${originChain.name} before continuing.`)
          return
        }
        if (
          connectedChainId === BRIDGE_DESTINATION_CHAIN_ID &&
          originChain.chainId !== BRIDGE_DESTINATION_CHAIN_ID
        ) {
          switchedFromArbitrumRef.current = true
        }
      }
      if (activeRunIdRef.current !== runId) return

      const originPublicClient = getPublicClient(wagmiConfig, { chainId: originChain.chainId }) as PublicClient | undefined
      if (!originPublicClient) {
        throw new Error(`RPC client for ${originChain.name} is unavailable.`)
      }
      const originWalletClient = await acquireWalletClientOnOrigin()
      await assertSameOwner(originWalletClient)

      // Exact ERC-20 approval handling (with zero-reset for Ethereum Mainnet USDT).
      if (quote.approvalAddress) {
        setStage('checking_allowance')
        const currentAllowance = await originPublicClient.readContract({
          address: token.address,
          abi: ERC20_ABI,
          functionName: 'allowance',
          args: [ownerAddress, quote.approvalAddress],
        })
        if (currentAllowance < fromAmount) {
          const approveAbi = token.requiresZeroApprovalReset ? NON_STANDARD_ERC20_APPROVE_ABI : ERC20_ABI
          if (token.requiresZeroApprovalReset && currentAllowance > 0n) {
            setStage('resetting_allowance')
            await assertSameOwner(originWalletClient)
            const resetHash = await originWalletClient.writeContract({
              account: ownerAddress,
              chain: originPublicClient.chain,
              address: token.address,
              abi: approveAbi,
              functionName: 'approve',
              args: [quote.approvalAddress, 0n],
            })
            const resetReceipt = await originPublicClient.waitForTransactionReceipt({
              hash: resetHash,
              timeout: RECEIPT_TIMEOUT_MS,
            })
            if (resetReceipt.status !== 'success') {
              throw new Error(`Failed to reset existing ${token.symbol} approval on ${originChain.name}.`)
            }
          }

          setStage('approving')
          await assertSameOwner(originWalletClient)
          const approveHash = await originWalletClient.writeContract({
            account: ownerAddress,
            chain: originPublicClient.chain,
            address: token.address,
            abi: approveAbi,
            functionName: 'approve',
            args: [quote.approvalAddress, fromAmount],
          })
          const approveReceipt = await originPublicClient.waitForTransactionReceipt({
            hash: approveHash,
            timeout: RECEIPT_TIMEOUT_MS,
          })
          if (approveReceipt.status !== 'success') {
            throw new Error(`${token.symbol} approval reverted on ${originChain.name}.`)
          }
          const verifiedAllowance = await originPublicClient.readContract({
            address: token.address,
            abi: ERC20_ABI,
            functionName: 'allowance',
            args: [ownerAddress, quote.approvalAddress],
          })
          if (verifiedAllowance < fromAmount) {
            throw new Error(`${token.symbol} approval did not confirm for the requested amount.`)
          }
        }
      }

      // Origin native gas + messaging fee (tx.value) preflight check.
      const txValue = BigInt(quote.transactionRequest.value)
      const [nativeBalance, gasPrice, estimatedGas] = await Promise.all([
        originPublicClient.getBalance({ address: ownerAddress }),
        originPublicClient.getGasPrice(),
        originPublicClient.estimateGas({
          account: ownerAddress,
          to: quote.transactionRequest.to,
          data: quote.transactionRequest.data,
          value: txValue,
        }).catch(() => (quote.transactionRequest.gasLimit ? BigInt(quote.transactionRequest.gasLimit) : 350_000n)),
      ])
      const requiredNative = estimatedGas * gasPrice + txValue
      if (nativeBalance < requiredNative) {
        throw new Error(
          `Insufficient ${originChain.nativeSymbol} on ${originChain.name} to cover network gas${txValue > 0n ? ' and bridge messaging fees' : ''}.`,
        )
      }

      setStage('signing_bridge')
      await assertSameOwner(originWalletClient)
      const txHash: Hex = await originWalletClient.sendTransaction({
        account: ownerAddress,
        chain: originPublicClient.chain,
        to: quote.transactionRequest.to,
        data: quote.transactionRequest.data,
        value: txValue,
        ...(quote.transactionRequest.gasLimit ? { gas: BigInt(quote.transactionRequest.gasLimit) } : {}),
      })

      const record: PendingBridgeRecord = {
        ownerAddress,
        depositMode: quote.depositMode ?? 'owner_wallet',
        ...(quote.beneficiary ? { beneficiary: quote.beneficiary } : {}),
        ...(quote.depositAdapterAddress ? { depositAdapterAddress: quote.depositAdapterAddress } : {}),
        originTxHash: txHash,
        fromChainId: originChain.chainId,
        fromToken: token.address,
        fromTokenSymbol: token.symbol,
        fromTokenDecimals: token.decimals,
        fromAmount: quote.fromAmount,
        tool: quote.tool,
        toolName: quote.toolName,
        expectedUsdgAmount: quote.toAmount,
        expectedUsdgMin: quote.toAmountMin,
        preBridgeArbUsdgBalance: preBridgeArbUsdgBalance.toString(),
        createdAtMs: Date.now(),
      }
      await savePendingBridge(record)
      setPendingRecord(record)
      if (switchedFromArbitrumRef.current) {
        switchedFromArbitrumRef.current = false
        void switchToChain(BRIDGE_DESTINATION_CHAIN_ID, 'Arbitrum One').catch(() => undefined)
      }
      setStatus({
        status: 'PENDING',
        substatus: 'WAIT_SOURCE_CONFIRMATIONS',
        sending: { txHash, chainId: originChain.chainId, amount: quote.fromAmount },
      })
      trackPerpsBridgeEvent('submitted', {
        from_chain: originChain.chainId,
        from_token: token.symbol,
        tool: quote.tool,
      })

      setStage('waiting_origin_tx')
      await confirmOriginReceipt(record, runId)
    } catch (cause) {
      if (activeRunIdRef.current !== runId) return
      setStage('failed')
      setError(parseReadableError(cause, 'Bridge deposit failed. Check your wallet activity and retry.'))
      trackPerpsBridgeEvent('failed', {
        from_chain: originChain.chainId,
        from_token: token.symbol,
        tool: quote.tool,
        ...perpsErrorProperties(cause),
      })
    } finally {
      if (activeRunIdRef.current === runId) {
        isExecutingRef.current = false
      }
    }
  }, [connectedChainId, confirmOriginReceipt, depositAdapterAddress, ownerAddress, pendingRecord, switchToChain, tradingAccountAddress, verifyTradingAccount, wagmiConfig])

  const completeMarginDeposit = useCallback(async () => {
    if (!ownerAddress || depositableAmount <= 0n) {
      setError('No received USDG balance available to deposit into margin.')
      return
    }
    setError(null)
    try {
      if (connectedChainId !== BRIDGE_DESTINATION_CHAIN_ID) {
        const switched = await switchToChain(BRIDGE_DESTINATION_CHAIN_ID, 'Arbitrum One')
        if (!switched) {
          setError('Switch your wallet back to Arbitrum One to deposit USDG into your Margin Account.')
          return
        }
      }
      setStage('depositing_margin')
      await onDepositToMargin(depositableAmount)
      await clearPendingBridge(ownerAddress)
      trackPerpsBridgeEvent('handoff_deposited', {
        from_chain: pendingRecord?.fromChainId,
        from_token: pendingRecord?.fromTokenSymbol,
        tool: pendingRecord?.tool,
      })
      setCreditedAmount(depositableAmount)
      setPendingRecord(null)
      setStatus(null)
      setStage('completed')
      onBalanceRefresh?.()
    } catch (cause) {
      setStage('ready_to_deposit')
      setError(parseReadableError(cause, 'USDG is safely in your Owner Wallet, but the Margin Account deposit did not complete. Retry below.'))
    }
  }, [connectedChainId, depositableAmount, onBalanceRefresh, onDepositToMargin, ownerAddress, pendingRecord, switchToChain])

  const dismissPending = useCallback(async (acknowledgeUnconfirmedOrigin = false) => {
    if (
      pendingRecord &&
      (stage === 'waiting_origin_tx' || stage === 'verifying_receipt' || stage === 'bridging' || stage === 'origin_replaced') &&
      !acknowledgeUnconfirmedOrigin
    ) return
    if (pendingRecord && (!ownerAddress || !isAddressEqual(ownerAddress, pendingRecord.ownerAddress))) return
    activeRunIdRef.current += 1
    if (acknowledgeUnconfirmedOrigin && pendingRecord) isExecutingRef.current = false
    if (ownerAddress) await clearPendingBridge(ownerAddress)
    setPendingRecord(null)
    setStatus(null)
    setDepositableAmount(0n)
    setCreditedAmount(0n)
    setError(null)
    setStage('idle')
  }, [ownerAddress, pendingRecord, stage])

  const resetError = useCallback(() => {
    setError(null)
    if (stage === 'failed') setStage('idle')
  }, [stage])

  const restoreDestinationChainIfSwitched = useCallback(() => {
    if (!switchedFromArbitrumRef.current) return
    switchedFromArbitrumRef.current = false
    void switchToChain(BRIDGE_DESTINATION_CHAIN_ID, 'Arbitrum One').catch(() => undefined)
  }, [switchToChain])

  return {
    stage,
    pendingRecord,
    status,
    depositableAmount,
    creditedAmount,
    error,
    isBusy: isBusyStage(stage),
    executeBridge,
    completeMarginDeposit,
    dismissPending,
    resetError,
    restoreDestinationChainIfSwitched,
  }
}
