import { Suspense, useEffect, useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import { QueryClientProvider, type QueryClient } from '@tanstack/react-query'
import { useAccount, WagmiContext } from 'wagmi'
import { config } from '../config/wagmi'
import { useHydrated } from '../hooks/useHydrated'
import { lazyWithRetry } from '../utils/lazyWithRetry'
import { unavailableWalletActions, useWalletActions, WalletActionsContext, type WalletActions } from './useWalletActions'
import { appId, selectionKey } from './walletConfig'
import { WalletTelemetry } from './WalletTelemetry'

const WalletProvider = lazyWithRetry(() => import('./WalletProvider').then(module => ({ default: module.WalletProvider })))

// These hints only start the SDK. WalletProvider still verifies the session,
// the OAuth return and the selected signer before enabling any wallet action.
function shouldRestoreWallet(): boolean {
  if (!appId || typeof window === 'undefined') return false
  if ([...new URLSearchParams(window.location.search).keys()].some(key => key.startsWith('privy_oauth_'))) return true
  try {
    if (/(?:^|;\s*)privy-(?:session|token|refresh-token|id-token)=/.test(document.cookie)) return true
    for (const storage of [window.localStorage, window.sessionStorage]) {
      const owner = storage.getItem(selectionKey)
      if ((owner && owner !== 'disconnected') || storage.getItem(`${selectionKey}.google-login`)) return true
      for (let i = 0; i < storage.length; i++) {
        if (storage.key(i)?.startsWith('privy:')) return true
      }
    }
    return false
  } catch {
    // Let Privy attempt restoration when a browser blocks one of the stores.
    return true
  }
}

interface WalletSnapshot {
  actions: WalletActions
  address?: string
  connectorId?: string
}

function PublishWallet({ onChange, connectOnReady }: { onChange: (snapshot: WalletSnapshot) => void; connectOnReady: boolean }) {
  const actions = useWalletActions()
  const { address, connector } = useAccount()
  const connectRequested = useRef(connectOnReady)
  useLayoutEffect(() => {
    onChange({ actions, address, connectorId: connector?.uid })
  }, [actions, address, connector, onChange])

  useEffect(() => {
    if (!connectRequested.current) return
    if (!actions.connectionError && (!actions.ready || actions.connectionPending)) return
    connectRequested.current = false
    if (!actions.connectionError && !actions.signerReady && !actions.modalOpen) actions.connect()
  }, [actions])
  return null
}

export function DeferredWalletProvider({ children, queryClient }: { children: ReactNode; queryClient: QueryClient }) {
  const [mode, setMode] = useState<'idle' | 'restore' | 'connect'>(() => shouldRestoreWallet() ? 'restore' : 'idle')
  const [wallet, setWallet] = useState<WalletSnapshot>()
  const { address, connector, status } = useAccount({ config })

  const hydrated = useHydrated()
  const pending = hydrated && mode !== 'idle'
  const initialActions = useMemo<WalletActions>(() => appId ? {
    ...unavailableWalletActions,
    configured: true,
    ready: !pending,
    connectionPending: pending,
    connect: () => { setMode('connect') },
  } : unavailableWalletActions, [pending])

  // Keep the app mounted while Privy loads. The SDK owns the only Wagmi
  // hydration, and both trees subscribe to the same config and query cache.
  const runtime = useMemo(() => mode !== 'idle' && (
    <Suspense fallback={null}>
      <WalletProvider queryClient={queryClient}>
        <WalletTelemetry />
        <PublishWallet onChange={setWallet} connectOnReady={mode === 'connect'} />
      </WalletProvider>
    </Suspense>
  ), [mode, queryClient])

  // A Wagmi update can arrive just before the new Privy snapshot. Never
  // forward a previous account's signer readiness during that render.
  const actions = wallet?.actions ?? initialActions
  const stale = actions.signerReady && (
    status !== 'connected' || wallet?.address !== address || wallet.connectorId !== connector.uid
  )
  return (
    <QueryClientProvider client={queryClient}>
      <WagmiContext value={config}>
        <WalletActionsContext value={stale ? { ...actions, signerReady: false, connectionPending: true } : actions}>
          {children}
        </WalletActionsContext>
      </WagmiContext>
      {hydrated && runtime}
    </QueryClientProvider>
  )
}
