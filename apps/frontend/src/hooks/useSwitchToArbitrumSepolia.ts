import { useCallback, useState } from 'react'
import { useSwitchChain } from 'wagmi'
import { PERPS_ACTIVE_CHAIN_ID, PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import { isWalletConnectChainNotApprovedError } from '../wallet/walletConnectSession'

function getErrorText(error: unknown): string {
  if (!error) return ''
  if (typeof error === 'string') return error
  if (error instanceof Error) return `${error.name} ${error.message}`.trim()

  if (typeof error === 'object') {
    const errorRecord = error as Record<string, unknown>
    return [
      errorRecord.name,
      errorRecord.shortMessage,
      errorRecord.message,
      errorRecord.details,
    ]
      .filter((item): item is string => typeof item === 'string')
      .join(' ')
  }

  return ''
}

function getSwitchHelpMessage(error: unknown): string {
  if (isWalletConnectChainNotApprovedError(error)) {
    return `Your WalletConnect session does not include ${PERPS_NETWORK_NAME}. Select or enable ${PERPS_NETWORK_NAME} in your wallet, then disconnect and reconnect.`
  }

  const errorText = getErrorText(error).toLowerCase()

  if (errorText.includes('wallet_addethereumchain') || errorText.includes('missing or invalid')) {
    return `Your wallet did not add ${PERPS_NETWORK_NAME} automatically. Open the wallet network selector and choose ${PERPS_NETWORK_NAME}, or add it manually.`
  }

  if (errorText.includes('user rejected') || errorText.includes('rejected the request')) {
    return `Network switch was rejected in the wallet. Confirm the request, or choose ${PERPS_NETWORK_NAME} manually.`
  }

  return `Could not switch automatically. Choose ${PERPS_NETWORK_NAME} in your wallet or the network selector.`
}

export function useSwitchToArbitrumSepolia() {
  const { switchChainAsync, isPending } = useSwitchChain()
  const [isSwitching, setIsSwitching] = useState(false)
  const [switchError, setSwitchError] = useState<string | null>(null)

  const switchToArbitrumSepolia = useCallback(async () => {
    setSwitchError(null)
    setIsSwitching(true)

    try {
      await switchChainAsync({ chainId: PERPS_ACTIVE_CHAIN_ID })
      return true
    } catch (switchChainError) {
      setSwitchError(getSwitchHelpMessage(switchChainError))
    } finally {
      setIsSwitching(false)
    }
    return false
  }, [switchChainAsync])

  const clearSwitchError = useCallback(() => {
    setSwitchError(null)
  }, [])

  return {
    switchToArbitrumSepolia,
    isSwitching: isPending || isSwitching,
    switchError,
    clearSwitchError,
  }
}
