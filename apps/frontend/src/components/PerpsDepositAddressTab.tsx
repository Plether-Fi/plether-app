import { useEffect } from 'react'
import type { Address } from 'viem'
import type { BridgeRuntimeConfig } from '../bridge/types'
import { useDepositAddress } from '../hooks/useDepositAddress'
import { DepositAddressFlow } from './DepositAddressFlow'

export interface PerpsDepositAddressTabProps {
  ownerAddress?: Address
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

export function PerpsDepositAddressTab({
  ownerAddress,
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
}: PerpsDepositAddressTabProps) {
  const depositAddress = useDepositAddress({
    ownerAddress,
    connectedChainId,
    currentOwnerUsdgBalance: ownerArbUsdgBalance,
    onBalanceRefresh,
    onDepositToMargin,
  })

  const signingBusy = depositAddress.stage === 'depositing_margin'
  const hasPending = depositAddress.activeRecord !== null

  useEffect(() => {
    onSigningBusyChange(signingBusy)
    return () => {
      onSigningBusyChange(false)
    }
  }, [onSigningBusyChange, signingBusy])

  useEffect(() => {
    onPendingChange(hasPending)
  }, [hasPending, onPendingChange])

  return (
    <DepositAddressFlow
      ownerAddress={ownerAddress}
      connectedChainId={connectedChainId}
      isConnected={isConnected}
      ownerArbUsdgBalance={ownerArbUsdgBalance}
      bridgeConfig={bridgeConfig}
      usesGaslessMarginDeposit={usesGaslessMarginDeposit}
      depositAddress={depositAddress}
      onConnect={onConnect}
      onClose={onClose}
    />
  )
}
