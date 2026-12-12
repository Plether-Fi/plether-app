import { useEffect, useMemo, useRef } from 'react'
import { isAddressEqual, zeroAddress, type Address } from 'viem'
import type { BridgeRuntimeConfig } from '../bridge/types'
import { useBridgeDeposit, type BridgeDepositStage } from '../hooks/useBridgeDeposit'
import { usePerpsAaRuntime } from '../perps-aa/runtimeContext'
import { usePerpsUiStore } from '../stores/perpsUiStore'
import { BridgeDepositFlow } from './BridgeDepositFlow'

export interface PerpsBridgeDepositTabProps {
  ownerAddress?: Address
  tradingAccountAddress?: Address
  connectedChainId?: number
  isConnected: boolean
  ownerArbUsdgBalance?: bigint
  bridgeConfig?: BridgeRuntimeConfig
  usesGaslessMarginDeposit: boolean
  onBalanceRefresh?: () => void
  onDepositToMargin: (amount: bigint) => Promise<void>
  onConnect: () => void
  onClose: () => void
  onSigningBusyChange: (busy: boolean) => void
  onPendingChange: (hasPending: boolean) => void
}

function isSigningLockStage(stage: BridgeDepositStage): boolean {
  return (
    stage === 'switching_origin_chain' ||
    stage === 'checking_allowance' ||
    stage === 'resetting_allowance' ||
    stage === 'approving' ||
    stage === 'signing_bridge' ||
    stage === 'depositing_margin'
  )
}

export function PerpsBridgeDepositTab({
  ownerAddress,
  tradingAccountAddress,
  connectedChainId,
  isConnected,
  ownerArbUsdgBalance,
  bridgeConfig,
  usesGaslessMarginDeposit,
  onBalanceRefresh,
  onDepositToMargin,
  onConnect,
  onClose,
  onSigningBusyChange,
  onPendingChange,
}: PerpsBridgeDepositTabProps) {
  const setBridgeDepositModalOpen = usePerpsUiStore((state) => state.setBridgeDepositModalOpen)
  const runtime = usePerpsAaRuntime()

  const verifyTradingAccount = useMemo(() => {
    if (!runtime || !ownerAddress) return undefined
    return async (): Promise<Address> => {
      const verified = await runtime.kernel.verifyAccount()
      if (
        !isAddressEqual(verified.ownerAddress, ownerAddress) ||
        isAddressEqual(verified.address, zeroAddress)
      ) {
        throw new Error('The Margin Account recipient could not be verified.')
      }
      return verified.address
    }
  }, [ownerAddress, runtime])

  const bridgeDeposit = useBridgeDeposit({
    ownerAddress,
    tradingAccountAddress,
    depositAdapterAddress: bridgeConfig?.depositAdapterAddress,
    verifyTradingAccount,
    connectedChainId,
    currentOwnerUsdgBalance: ownerArbUsdgBalance,
    onBalanceRefresh,
    onDepositToMargin,
  })

  const signingBusy = isSigningLockStage(bridgeDeposit.stage)
  const hasPending = bridgeDeposit.pendingRecord !== null
  const restoreDestinationChainRef = useRef(bridgeDeposit.restoreDestinationChainIfSwitched)

  useEffect(() => {
    restoreDestinationChainRef.current = bridgeDeposit.restoreDestinationChainIfSwitched
  }, [bridgeDeposit.restoreDestinationChainIfSwitched])

  useEffect(() => {
    setBridgeDepositModalOpen(true)
    return () => {
      setBridgeDepositModalOpen(false)
      onSigningBusyChange(false)
      restoreDestinationChainRef.current()
    }
  }, [onSigningBusyChange, setBridgeDepositModalOpen])

  useEffect(() => {
    onSigningBusyChange(signingBusy)
  }, [onSigningBusyChange, signingBusy])

  useEffect(() => {
    onPendingChange(hasPending)
  }, [hasPending, onPendingChange])

  return (
    <BridgeDepositFlow
      ownerAddress={ownerAddress}
      tradingAccountAddress={tradingAccountAddress}
      connectedChainId={connectedChainId}
      isConnected={isConnected}
      ownerArbUsdgBalance={ownerArbUsdgBalance}
      bridgeConfig={bridgeConfig}
      usesGaslessMarginDeposit={usesGaslessMarginDeposit}
      bridgeDeposit={bridgeDeposit}
      onConnect={onConnect}
      onClose={onClose}
    />
  )
}
