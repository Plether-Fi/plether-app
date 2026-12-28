import { useCallback, useState } from 'react'
import { useSwitchChain } from 'wagmi'
import type { BridgeOriginChainId } from '../bridge/types'
import { transactionFailureCode } from '../utils/transactionFailure'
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

function getSwitchHelpMessage(error: unknown, chainName: string): string {
  if (isWalletConnectChainNotApprovedError(error)) {
    return `Your WalletConnect session does not include ${chainName}. Select or enable ${chainName} in your wallet, then disconnect and reconnect.`
  }
  const errorText = getErrorText(error).toLowerCase()
  if (errorText.includes('wallet_addethereumchain') || errorText.includes('missing or invalid')) {
    return `Your wallet did not add ${chainName} automatically. Open your wallet network selector and choose ${chainName}, or add it manually.`
  }
  if (
    transactionFailureCode(error) === 'WALLET_DECLINED' ||
    errorText.includes('user rejected') ||
    errorText.includes('user disapproved') ||
    errorText.includes('rejected the request')
  ) {
    return `Network switch was rejected in the wallet. Confirm the request, or choose ${chainName} manually.`
  }
  return `Could not switch automatically. Choose ${chainName} in your wallet or the network selector.`
}

export function useSwitchEvmChain() {
  const { switchChainAsync, isPending } = useSwitchChain()
  const [isSwitching, setIsSwitching] = useState(false)
  const [switchError, setSwitchError] = useState<string | null>(null)

  const switchToChain = useCallback(async (chainId: BridgeOriginChainId, chainName: string): Promise<boolean> => {
    setSwitchError(null)
    setIsSwitching(true)
    try {
      await switchChainAsync({ chainId })
      return true
    } catch (error) {
      setSwitchError(getSwitchHelpMessage(error, chainName))
      return false
    } finally {
      setIsSwitching(false)
    }
  }, [switchChainAsync])

  const clearSwitchError = useCallback(() => {
    setSwitchError(null)
  }, [])

  return {
    switchToChain,
    isSwitching: isPending || isSwitching,
    switchError,
    clearSwitchError,
  }
}
