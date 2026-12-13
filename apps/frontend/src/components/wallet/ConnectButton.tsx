import { Suspense } from 'react'
import { lazyWithRetry as lazy } from '../../utils/lazyWithRetry'
import { useAccount, useChainId } from 'wagmi'
import { arbitrum, arbitrumSepolia, mainnet, sepolia } from 'wagmi/chains'
import { useLocation } from 'react-router-dom'
import { BRIDGE_ORIGIN_CHAIN_IDS, getBridgeChain } from '../../bridge/registry'
import { anvil } from '../../config/wagmi'
import { PERPS_ACTIVE_CHAIN_ID, PERPS_NETWORK_NAME } from '../../contracts/perpsChain'
import { formatAddress } from '../../utils/formatters'
import { useSwitchToArbitrumSepolia } from '../../hooks/useSwitchToArbitrumSepolia'
import { usePerpsUiStore } from '../../stores/perpsUiStore'
import { useWalletActions } from '../../wallet/useWalletActions'

const SponsoredOperationHistoryButton = lazy(() => import('../SponsoredOperationActivity').then((module) => ({ default: module.SponsoredOperationHistoryButton })))

const SUPPORTED_CHAIN_IDS: number[] = [mainnet.id, sepolia.id, arbitrum.id, arbitrumSepolia.id, anvil.id]
const WALLET_BUTTON_CLASS =
  'group inline-flex min-h-11 shrink-0 items-center justify-center gap-1.5 whitespace-nowrap border border-[#FF572D] bg-[#FF572D] px-2 py-2 text-[#FFF5F9] transition-[color,background-color,border-color,box-shadow] duration-[260ms] ease-[cubic-bezier(0.22,1,0.36,1)] enabled:hover:border-[#FFF5F9] enabled:hover:bg-[#FFF5F9] enabled:hover:text-[#250917] enabled:hover:shadow-[0_0_16px_-4px_rgba(255,245,249,0.4)] motion-reduce:transition-none sm:gap-2 sm:px-4'
const SWITCH_NETWORK_BUTTON_CLASS =
  'group inline-flex h-11 w-11 shrink-0 cursor-pointer items-center justify-center gap-2 whitespace-nowrap border border-[#FFAB96] bg-[#FFAB96] px-2 py-2 text-xs font-semibold text-[#250917] transition-[color,background-color,border-color,box-shadow] duration-[260ms] ease-[cubic-bezier(0.22,1,0.36,1)] enabled:hover:border-[#FFAB96] enabled:hover:bg-[#250917] enabled:hover:text-[#FFAB96] motion-reduce:transition-none disabled:cursor-not-allowed disabled:opacity-50 xl:w-auto xl:px-3'

export function ConnectButton() {
  const { address, isConnected } = useAccount()
  const { connect, openAccount, ready, configured, authenticated, connectionPending, connectionError, retryConnection, error } = useWalletActions()
  const {
    switchToArbitrumSepolia,
    isSwitching: isSwitchingNetwork,
    switchError,
    clearSwitchError,
  } = useSwitchToArbitrumSepolia()
  const chainId = useChainId()
  const location = useLocation()
  const bridgeDepositModalOpen = usePerpsUiStore((state) => state.bridgeDepositModalOpen)
  const isBridgingOriginChain =
    bridgeDepositModalOpen &&
    BRIDGE_ORIGIN_CHAIN_IDS.includes(chainId as (typeof BRIDGE_ORIGIN_CHAIN_IDS)[number])

  const getNetworkName = () => {
    switch (chainId) {
      case mainnet.id:
        return 'Mainnet'
      case sepolia.id:
        return 'Sepolia'
      case arbitrum.id:
        return 'Arbitrum One'
      case arbitrumSepolia.id:
        return 'Arbitrum Sepolia'
      case anvil.id:
        return 'Anvil - dev'
      default:
        return getBridgeChain(chainId)?.shortName ?? 'Unknown'
    }
  }

  const isWrongNetwork = !SUPPORTED_CHAIN_IDS.includes(chainId) && !isBridgingOriginChain
  const isPerpsChain = chainId === PERPS_ACTIVE_CHAIN_ID
  const isPerpsRoute = location.pathname === '/'
  const isArbitrumPerpsRoute = isPerpsRoute
    || location.pathname === '/vaults'
    || location.pathname.startsWith('/vaults/')
  const shouldShowPerpsNetworkSwitch = isArbitrumPerpsRoute && !isPerpsChain && !isBridgingOriginChain
  if (!isConnected || connectionPending || connectionError) {
    // A restored Privy login can still need an explicit trading-wallet choice.
    // Keep that distinct from signing in; authentication alone is not a signer.
    const pending = configured && !connectionError && (!ready || connectionPending)
    const label = connectionError ? 'Retry connection' : pending ? 'Connecting…' : authenticated ? 'Select Wallet' : 'Connect Wallet'
    return (
      <div className="flex max-w-xs flex-col items-end gap-1">
        <button
          type="button"
          aria-label={label}
          aria-busy={pending}
          onClick={() => {
            clearSwitchError()
            if (connectionError) retryConnection?.()
            else connect()
          }}
          disabled={connectionError ? !retryConnection : pending || !ready || !configured}
          className={`${WALLET_BUTTON_CLASS} text-xs font-medium sm:text-sm`}
        >
          <span className={`material-symbols-outlined text-lg${pending ? ' animate-spin' : ''}`} aria-hidden="true">
            {connectionError ? 'error' : pending ? 'progress_activity' : 'account_balance_wallet'}
          </span>
          <span className="button-underline-label hidden min-[340px]:inline">
            {label}
          </span>
        </button>
        {!configured ? <p role="status" className="text-right text-xs text-content-secondary">Wallet login is not configured for this deployment.</p> : null}
        {error ? <p role="alert" className="text-right text-xs text-brand-orange">{error}</p> : null}
      </div>
    )
  }

  return (
    <div className="flex min-w-0 max-w-full flex-col items-end gap-1">
      <div className="flex min-w-0 max-w-full items-center gap-1.5 sm:gap-2 lg:gap-4">
        {/* Network badge */}
        <span className={`
          hidden max-w-36 truncate whitespace-nowrap border px-2 py-0.5 text-xs font-medium xl:inline-block
          ${isWrongNetwork
            ? 'bg-brand-orange/20 text-brand-orange border-brand-orange/30'
            : chainId === sepolia.id || chainId === arbitrumSepolia.id
              ? 'bg-warning-bg text-warning border-warning/30'
              : chainId === mainnet.id || chainId === arbitrum.id
                ? 'bg-positive/20 text-positive border-positive/30'
                : 'bg-surface-muted text-content-secondary border-brand-border/30'
          }
        `}>
          {isWrongNetwork ? 'Wrong Network' : getNetworkName()}
        </span>

        {shouldShowPerpsNetworkSwitch ? (
          <button
            type="button"
            aria-label={`Switch wallet network to ${PERPS_NETWORK_NAME}`}
            onClick={() => { void switchToArbitrumSepolia() }}
            disabled={isSwitchingNetwork}
            className={SWITCH_NETWORK_BUTTON_CLASS}
            title={`Switch wallet network to ${PERPS_NETWORK_NAME}`}
          >
            {isSwitchingNetwork ? (
              <>
                <span className="relative h-4 w-4 shrink-0">
                  <span className="absolute inset-0 rounded-full border-2 border-[#250917]/30 border-t-[#250917] animate-spin" />
                </span>
                <span className="button-underline-label hidden xl:inline">
                  Switching...
                </span>
              </>
            ) : (
              <>
                <span className="material-symbols-outlined text-base">swap_horiz</span>
                <span className="button-underline-label hidden xl:inline">
                  Switch Network
                </span>
              </>
            )}
          </button>
        ) : null}

        {isPerpsRoute ? (
          <Suspense fallback={null}>
            <SponsoredOperationHistoryButton />
          </Suspense>
        ) : null}

        {/* Account button */}
        <button
          onClick={() => {
            void openAccount()
          }}
          disabled={!ready}
          title="Open wallet account"
          aria-label={`Open wallet account ${formatAddress(address ?? '')}`}
          className={`group h-11 w-11 !px-0 sm:w-auto sm:!px-3 ${WALLET_BUTTON_CLASS}`}
        >
          {isPerpsRoute ? (
            <span className="material-symbols-outlined text-lg sm:hidden" aria-hidden="true">account_balance_wallet</span>
          ) : null}
          <div className={`w-2 h-2 rounded-full bg-positive ${isPerpsRoute ? 'hidden sm:block' : ''}`} />
          <span className="button-underline-label hidden whitespace-nowrap text-xs font-medium sm:inline sm:text-sm">
            {formatAddress(address ?? '')}
          </span>
        </button>

      </div>
      {error ? <p role="alert" className="max-w-md text-right text-xs text-brand-orange">{error}</p> : null}
      {switchError && shouldShowPerpsNetworkSwitch ? (
        <p className="max-w-md text-right text-xs leading-4 text-[#FFAB96]">
          {switchError}
        </p>
      ) : null}
    </div>
  )
}
