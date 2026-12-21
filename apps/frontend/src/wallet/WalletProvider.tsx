import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import {
  PrivyProvider,
  useActiveWallet,
  useConnectWallet,
  useCreateWallet,
  useLogin,
  useLoginWithOAuth,
  useLoginWithPasskey,
  useLinkAccount,
  useModalStatus,
  useExportWallet,
  usePrivy,
  useSetWalletRecovery,
  useWallets,
  type ConnectedWallet,
  type PrivyClientConfig,
} from '@privy-io/react-auth'
import { WagmiProvider } from '@privy-io/wagmi'
import { WalletsDialog, usePletherWalletPickerClose } from '@privy-io/react-auth/ui'
import { QueryClientProvider, type QueryClient } from '@tanstack/react-query'
import { useAccount, WagmiProvider as ReadOnlyWagmiProvider } from 'wagmi'
import { arbitrum, arbitrumSepolia } from 'wagmi/chains'
import { config, walletChains } from '../config/wagmi'
import { isSepoliaDeployment } from '../utils/deployment'
import { WalletActionsContext, type WalletActions } from './useWalletActions'
import { loadWalletSelection, saveWalletSelection, selectedWallet, type WalletSelection } from './selection'
import {
  createSigningGuard,
  EXPIRED_WALLET_SESSION_MESSAGE,
  isMissingPrivyAuthTokenError,
} from './signingGuard'
import { reconcileWalletConnectChain } from './walletConnectSession'
import { EmailLoginOption } from './EmailLoginOption'
import { isPasskeyOriginSupported } from './passkeyOrigin'
import { WalletMfaSettings } from './WalletMfaSettings'
import { clearGoogleLoginIntent, isGoogleLoginReturn, saveGoogleLoginIntent } from './googleLoginIntent'
import { useModalBackButton } from '../hooks/useModalBackButton'
import { WalletModalHistory } from './WalletModalHistory'
import { WalletConnectionError } from './WalletConnectionError'

const dialogNetworks = walletChains.filter(chain => chain.id !== 31337).map(chain => ({ id: chain.id }))

type LoginMethod = 'email' | 'google' | 'passkey'

function parseConnectedChainId(value: unknown): number | undefined {
  if (typeof value === 'number' && Number.isInteger(value)) return value
  if (typeof value !== 'string') return undefined
  const parsed = Number(value.replace(/^eip155:/, ''))
  return Number.isInteger(parsed) ? parsed : undefined
}

function optionalAccessTokenReader(value: unknown): (() => Promise<string | null>) | undefined {
  return typeof value === 'function' ? (value as () => Promise<string | null>) : undefined
}

function publicId(value: unknown): string | undefined {
  return typeof value === 'string' && value.trim().length > 0 ? value.trim() : undefined
}

const appId = publicId(import.meta.env.VITE_PRIVY_APP_ID)
const clientId = publicId(import.meta.env.VITE_PRIVY_CLIENT_ID)
const selectionKey = `plether.privy.${appId ?? 'unconfigured'}.owner`
const configuredChainId = Number(import.meta.env.VITE_DEFAULT_CHAIN_ID)
const fallbackChainId = isSepoliaDeployment() ? arbitrumSepolia.id : arbitrum.id
const defaultChain = walletChains.find(chain => chain.id === configuredChainId)
  ?? walletChains.find(chain => chain.id === fallbackChainId)
  ?? walletChains[0]
const privySupportedChains = [
  defaultChain,
  ...walletChains.filter(chain => chain.id !== defaultChain.id),
]
const preferredChainIds = privySupportedChains.map(chain => chain.id)

const privyConfig: PrivyClientConfig = {
  loginMethods: ['email', 'google', 'passkey'],
  appearance: {
    theme: '#250917',
    accentColor: '#FF572D',
    logo: '/logomark.svg',
    landingHeader: 'Connect',
    showWalletLoginFirst: false,
    walletChainType: 'ethereum-only',
    walletList: ['metamask', 'coinbase_wallet', 'rainbow', 'detected_ethereum_wallets', 'wallet_connect'],
  },
  // Omit `defaultChain` while keeping the active deployment chain first in
  // `supportedChains`. Privy still derives `defaultChain` from
  // `supportedChains[0]` for embedded wallets without setting
  // `shouldEnforceDefaultChainOnConnect`, which otherwise forces WalletConnect
  // `EthereumProvider.chainId` onto an unapproved testnet/L2 chain and breaks
  // `SignClient.isValidRequest` during offchain signing.
  supportedChains: privySupportedChains,
  embeddedWallets: {
    ethereum: { createOnLogin: 'users-without-wallets' },
    showWalletUIs: false,
  },
}

function SyncedWalletActions({
  actions,
  expectedAddress,
  sessionVerified,
  onStaleConnection,
  children,
}: {
  actions: WalletActions
  expectedAddress: string | undefined
  sessionVerified: boolean
  onStaleConnection: () => void
  children: ReactNode
}) {
  const { address, isConnecting, isReconnecting } = useAccount()
  useEffect(() => {
    if (actions.ready && address && address.toLowerCase() !== expectedAddress?.toLowerCase()) {
      onStaleConnection()
    }
  }, [actions.ready, address, expectedAddress, onStaleConnection])
  // The bridge updates its connector asynchronously. Keep wallet controls
  // disabled while it is still exposing the previous owner's signer.
  const signerReady = actions.ready && sessionVerified && expectedAddress !== undefined && !isConnecting && !isReconnecting
    && address?.toLowerCase() === expectedAddress.toLowerCase()
  const connectionPending = !actions.connectionError && (!actions.ready || isConnecting || isReconnecting
    || (expectedAddress !== undefined && !signerReady))
  const value = useMemo<WalletActions>(
    () => ({ ...actions, signerReady, connectionPending }),
    [actions, signerReady, connectionPending]
  )
  return (
    <WalletActionsContext value={value}>
      {children}
    </WalletActionsContext>
  )
}

function ConfiguredWalletProvider({ children }: { children: ReactNode }) {
  const { ready: authReady, authenticated, user, logout, error: initializationError, getAccessToken } = usePrivy()
  const closeWalletPicker = usePletherWalletPickerClose()
  const { isOpen: authModalOpen } = useModalStatus()
  useModalBackButton(authModalOpen, () => {
    // Use the screen's own close handler: the SDK's generic Escape handler
    // does not cancel a standalone promptMfa() flow. This also keeps underlying
    // app modals open instead of broadcasting Escape through the document.
    const close = document.querySelector<HTMLButtonElement>('#privy-dialog button[aria-label="close modal"]')
    if (close) {
      if (close.disabled) return false
      close.click()
      return
    }
    window.dispatchEvent(new KeyboardEvent('keydown', { key: 'Escape', bubbles: true, cancelable: true }))
  })
  const { wallets, ready: walletsReady } = useWallets()
  const { wallet: nativeWallet, connect: openNativeWallets, setActiveWallet: setNativeWallet } = useActiveWallet()
  const [accountOpen, setAccountOpen] = useState(false)
  const nativeWalletRef = useRef(nativeWallet)
  useLayoutEffect(() => { nativeWalletRef.current = nativeWallet }, [nativeWallet])
  const { exportWallet } = useExportWallet()
  const { setWalletRecovery } = useSetWalletRecovery()
  const [selection, setSelection] = useState<WalletSelection>(() => loadWalletSelection(selectionKey))
  const [signingGuard] = useState(() => createSigningGuard(selection, { preferredChainIds }))
  const [freshLoginAddress, setFreshLoginAddress] = useState<string | null>(null)
  const [verifiedTokenOwner, setVerifiedTokenOwner] = useState<string | null>(null)
  const [bridgeRevision, setBridgeRevision] = useState(0)
  const connectionIntent = useRef<number | undefined>(undefined)
  const pendingChainSwitchAddress = useRef<string | null>(null)
  const [googleReturn] = useState(() => isGoogleLoginReturn(selectionKey, selection))
  const loginIntent = useRef<number | undefined>(googleReturn ? signingGuard.revision : undefined)
  const accountIntent = useRef<{ revision: number } | undefined>(undefined)
  const loginVerified = useRef(false)
  const loginStarted = useRef(googleReturn)
  const passkeyPickerClose = useRef<(() => void | Promise<void>) | null>(null)
  const headlessLogin = useRef<'google' | 'passkey' | null>(googleReturn ? 'google' : null)
  const [embeddedWalletRequest, setEmbeddedWalletRequest] = useState<{ userId: string; revision: number } | null>(null)
  const embeddedWalletCreation = useRef<{ userId: string; revision: number } | null>(null)
  const bridgeSelection = useMemo(() => ({ owner: selection, retry: bridgeRevision }), [selection, bridgeRevision])
  const [error, setError] = useState<string | null>(null)
  const [retrying, setRetrying] = useState(false)
  const ready = authReady && walletsReady && !retrying
  const [initializationTimedOut, setInitializationTimedOut] = useState(false)
  useEffect(() => {
    if (ready) return
    const timeout = window.setTimeout(() => { setInitializationTimedOut(true) }, 20_000)
    return () => {
      window.clearTimeout(timeout)
      setInitializationTimedOut(false)
    }
  }, [ready])
  const connectionError = !ready && (initializationError || initializationTimedOut)
    ? 'We couldn’t connect to the wallet service. Please try again in a moment.'
    : null
  useEffect(() => {
    if (!connectionError || !authModalOpen) return
    // Replace a stalled SDK dialog with our recoverable error state.
    void closeWalletPicker().catch(() => { /* The error and header retry remain available. */ })
  }, [connectionError, authModalOpen, closeWalletPicker])
  const session = useRef({ ready, authenticated, userId: user?.id })
  useLayoutEffect(() => { session.current = { ready, authenticated, userId: user?.id } }, [ready, authenticated, user?.id])
  const prevAuthenticatedRef = useRef(authenticated)
  useEffect(() => {
    if (prevAuthenticatedRef.current && !authenticated) {
      setFreshLoginAddress(null)
      setVerifiedTokenOwner(null)
    }
    prevAuthenticatedRef.current = authenticated
  }, [authenticated])
  const selectedOwnerWallet = selectedWallet(wallets, selection)
  const isEmbeddedSelected = selectedOwnerWallet?.walletClientType === 'privy'
  const embeddedSessionAuthorized = !isEmbeddedSelected
    || authenticated
    || selectedOwnerWallet.address.toLowerCase() === freshLoginAddress?.toLowerCase()
  const availableOwner = embeddedSessionAuthorized ? selectedOwnerWallet?.address : undefined
  const accessTokenReader = optionalAccessTokenReader(getAccessToken)
  const requiresTokenCheck =
    ready && isEmbeddedSelected && embeddedSessionAuthorized && availableOwner !== undefined && accessTokenReader !== undefined
  const sessionVerified = !requiresTokenCheck || verifiedTokenOwner === availableOwner.toLowerCase()
  useLayoutEffect(() => {
    signingGuard.setReady(ready && availableOwner !== undefined && sessionVerified)
    return () => { signingGuard.setReady(false) }
  }, [ready, availableOwner, sessionVerified, signingGuard])

  const retryConnection = useCallback(() => {
    // A pending SDK session request can survive a provider remount. Reload to
    // cancel it, keeping persisted login data and the selected owner intact.
    signingGuard.setReady(false)
    setRetrying(true)
    config.setState(state => ({ ...state, connections: new Map(), current: null, status: 'disconnected' }))
    window.location.reload()
  }, [signingGuard])

  const updateSelection = useCallback((address: string | null) => {
    clearGoogleLoginIntent(selectionKey)
    // Update signing authority synchronously, before React or the bridge catches up.
    signingGuard.select(address)
    saveWalletSelection(selectionKey, address)
    setSelection(address?.toLowerCase() ?? null)
    setBridgeRevision(signingGuard.revision)
  }, [signingGuard])

  const resetStaleConnection = useCallback(() => {
    config.setState(state => ({ ...state, connections: new Map(), current: null, status: 'disconnected' }))
    setBridgeRevision(revision => revision + 1)
  }, [])

  const handleExpiredEmbeddedSession = useCallback(() => {
    connectionIntent.current = undefined
    loginIntent.current = undefined
    accountIntent.current = undefined
    setAccountOpen(false)
    loginVerified.current = false
    setFreshLoginAddress(null)
    setVerifiedTokenOwner(null)
    clearGoogleLoginIntent(selectionKey)
    updateSelection(null)
    config.setState(state => ({ ...state, connections: new Map(), current: null, status: 'disconnected' }))
    setError(EXPIRED_WALLET_SESSION_MESSAGE)
    void logout().catch(() => { /* Session is already cleared locally. */ })
  }, [logout, updateSelection])

  useLayoutEffect(() => {
    signingGuard.setOnAuthTokenMissing(handleExpiredEmbeddedSession)
    return () => { signingGuard.setOnAuthTokenMissing(undefined) }
  }, [handleExpiredEmbeddedSession, signingGuard])

  useEffect(() => {
    if (!ready || !isEmbeddedSelected || !embeddedSessionAuthorized || availableOwner === undefined || accessTokenReader === undefined) {
      return undefined
    }
    const owner = availableOwner.toLowerCase()
    const revision = signingGuard.revision
    let cancelled = false
    let verificationInFlight = false

    const verifyAccessToken = () => {
      if (verificationInFlight) return
      verificationInFlight = true
      void Promise.resolve(accessTokenReader()).then(token => {
        if (cancelled || signingGuard.revision !== revision) return
        if (typeof token === 'string' && token.trim().length > 0) {
          setVerifiedTokenOwner(owner)
          return
        }
        handleExpiredEmbeddedSession()
      }).catch((cause: unknown) => {
        if (cancelled || signingGuard.revision !== revision) return
        if (isMissingPrivyAuthTokenError(cause)) {
          handleExpiredEmbeddedSession()
        }
      }).finally(() => {
        verificationInFlight = false
      })
    }

    verifyAccessToken()

    const handleVisibilityChange = () => {
      if (document.visibilityState === 'visible') verifyAccessToken()
    }
    window.addEventListener('focus', verifyAccessToken)
    document.addEventListener('visibilitychange', handleVisibilityChange)
    return () => {
      cancelled = true
      window.removeEventListener('focus', verifyAccessToken)
      document.removeEventListener('visibilitychange', handleVisibilityChange)
    }
  }, [ready, isEmbeddedSelected, embeddedSessionAuthorized, availableOwner, accessTokenReader, handleExpiredEmbeddedSession, signingGuard])

  const chooseWallet = useCallback((address: string) => {
    if (!ready || !wallets.some(wallet => wallet.address.toLowerCase() === address.toLowerCase())) return
    setError(null)
    updateSelection(address)
  }, [ready, wallets, updateSelection])

  const chooseNativeWallet = useCallback((address: string) => {
    const intent = accountIntent.current
    if (intent?.revision !== signingGuard.revision) return
    chooseWallet(address)
    intent.revision = signingGuard.revision
  }, [chooseWallet, signingGuard])

  useEffect(() => {
    if (accountOpen && nativeWallet?.type === 'ethereum') chooseNativeWallet(nativeWallet.address)
  }, [accountOpen, nativeWallet, chooseNativeWallet])

  const selectConnectedOwner = (address: string) => {
    const owner = signingGuard.selection
    // Preserve an available owner when connecting an additional wallet. A
    // successful explicit connection can replace an owner no longer available.
    if (typeof owner !== 'string' || !wallets.some(wallet => wallet.address.toLowerCase() === owner)) {
      updateSelection(address)
    }
  }
  const onWalletConnected = ({ wallet }: { wallet: { address: string } }) => {
    if (connectionIntent.current !== signingGuard.revision) return
    connectionIntent.current = undefined
    pendingChainSwitchAddress.current = wallet.address.toLowerCase()
    selectConnectedOwner(wallet.address)
  }

  useEffect(() => {
    const targetAddress = pendingChainSwitchAddress.current
    if (!targetAddress) return
    const connected = wallets.find(wallet => wallet.address.toLowerCase() === targetAddress)
    if (!connected) return
    pendingChainSwitchAddress.current = null
    if (connected.walletClientType === 'privy') return

    const maybeSwitchToDefaultChain = async () => {
      if (typeof connected.getEthereumProvider === 'function') {
        try {
          const provider = await connected.getEthereumProvider()
          const wcState = reconcileWalletConnectChain(provider, connected.address, preferredChainIds)
          // WalletConnect UniversalProvider updates its local defaultChain on
          // wallet_switchEthereumChain even when the wallet does not emit a
          // session_update for the new chain, which breaks subsequent SignClient
          // requests (e.g. Terms personal_sign). Only auto-switch WalletConnect
          // sessions that already approved the default chain; otherwise let the
          // user sign on an approved chain and switch manually when needed.
          if (wcState.wcProvider && wcState.approvedChainIds.length > 0 && !wcState.approvedChainIds.includes(defaultChain.id)) {
            return
          }
        } catch {
          // Proceed with standard auto-switch if provider inspection fails.
        }
      }
      if (parseConnectedChainId(connected.chainId) === defaultChain.id) return
      if (typeof connected.switchChain === 'function') {
        await connected.switchChain(defaultChain.id)
      }
    }

    void maybeSwitchToDefaultChain().catch(() => {
      // Declined or unsupported auto-switch is non-fatal; WrongNetworkBanner offers manual retry.
    })
  }, [wallets])
  const onConnectionError = (code: string) => {
    if (headlessLogin.current === 'passkey') {
      loginIntent.current = undefined
      loginVerified.current = false
      passkeyPickerClose.current = null
      clearGoogleLoginIntent(selectionKey)
    }
    connectionIntent.current = undefined
    // Privy reports closing its wallet picker as generic_connect_wallet_error.
    // The SDK also handles generic connection failures inside that picker.
    const dismissed = code === 'generic_connect_wallet_error'
      || code === 'exited_auth_flow' || code === 'exited_link_flow'
    setError(dismissed ? null : 'Wallet connection could not be completed. Try again.')
  }
  const activateEmbeddedWallet = useCallback((address: string) => {
    if (!loginVerified.current || loginIntent.current !== signingGuard.revision) return
    loginIntent.current = undefined
    loginVerified.current = false
    headlessLogin.current = null
    clearGoogleLoginIntent(selectionKey)
    setFreshLoginAddress(address.toLowerCase())
    updateSelection(address)
    const close = passkeyPickerClose.current
    passkeyPickerClose.current = null
    void close?.()
  }, [signingGuard, updateSelection])
  const loginCallbacks: NonNullable<Parameters<typeof useLogin>[0]> = {
    onComplete: ({ user, loginMethod, wasAlreadyAuthenticated }) => {
      // Privy also emits login callbacks while restoring an existing session.
      // The native UI also offers passkeys alongside other login methods.
      // Accept its completed supported method, never a restored session or SIWE.
      if (loginIntent.current !== signingGuard.revision || wasAlreadyAuthenticated
        || !['email', 'google', 'passkey'].some(method => method === loginMethod)) return
      if (headlessLogin.current && loginMethod !== headlessLogin.current) return
      clearGoogleLoginIntent(selectionKey)
      loginVerified.current = true
      const wallet = user.linkedAccounts.filter(account => account.type === 'wallet')
        .find(account => account.chainType === 'ethereum' && account.walletClientType === 'privy')
        ?? (user.wallet?.chainType === 'ethereum' && user.wallet.walletClientType === 'privy' ? user.wallet : undefined)
      if (wallet) activateEmbeddedWallet(wallet.address)
      else if (loginMethod === 'google' || (loginMethod === 'passkey' && headlessLogin.current === 'passkey')) setEmbeddedWalletRequest({ userId: user.id, revision: signingGuard.revision })
    },
    onError: (code) => {
      // Headless passkey errors also arrive here without the original error.
      // Its promise handles cancellation and failures with the full context.
      // Closing a previous picker can report cancellation of an earlier login.
      if (!loginStarted.current || (headlessLogin.current === 'passkey' && !['exited_auth_flow'].includes(code))) return
      if (loginIntent.current === undefined) return
      loginIntent.current = undefined
      loginVerified.current = false
      passkeyPickerClose.current = null
      clearGoogleLoginIntent(selectionKey)
      onConnectionError(code)
    },
  }
  const { login } = useLogin(loginCallbacks)
  const { loginWithPasskey } = useLoginWithPasskey({ onComplete: loginCallbacks.onComplete })
  // Automatic embedded-wallet creation may finish after authentication.
  const { createWallet } = useCreateWallet({ onSuccess: ({ wallet }) => {
    // Explicit headless wallet creation is correlated through its own promise.
    // Global SDK creation events can arrive after the selected owner changes.
    if (headlessLogin.current || embeddedWalletCreation.current) return
    if (wallet.chainType === 'ethereum') activateEmbeddedWallet(wallet.address)
  } })
  const { initOAuth } = useLoginWithOAuth()
  useEffect(() => {
    const request = embeddedWalletRequest
    if (!request || embeddedWalletCreation.current) return
    if (loginIntent.current !== request.revision || signingGuard.revision !== request.revision || !loginVerified.current) return
    // Headless login does not automatically provision an embedded wallet.
    // Wait until the SDK has installed the verified user's session first.
    if (!authenticated || user?.id !== request.userId || !walletsReady) return
    embeddedWalletCreation.current = request
    void createWallet().then(wallet => {
      if (loginIntent.current === request.revision && signingGuard.revision === request.revision
        && session.current.authenticated && session.current.userId === request.userId) activateEmbeddedWallet(wallet.address)
    }).catch(() => {
      if (loginIntent.current !== request.revision || signingGuard.revision !== request.revision
        || !session.current.authenticated || session.current.userId !== request.userId) return
      loginIntent.current = undefined
      loginVerified.current = false
      setError('Signed in, but your wallet could not be prepared. Choose Use email wallet to retry.')
    }).finally(() => {
      if (embeddedWalletCreation.current !== request) return
      embeddedWalletCreation.current = null
      setEmbeddedWalletRequest(pending => pending === request ? null : pending ? { ...pending } : null)
    })
  }, [embeddedWalletRequest, authenticated, user?.id, walletsReady, createWallet, signingGuard, activateEmbeddedWallet])
  const { connectWallet } = useConnectWallet({ onSuccess: onWalletConnected, onError: onConnectionError })

  const { linkGoogle, linkPasskey } = useLinkAccount({
    onSuccess: () => { setError(null) },
    onError: (code: string, details) => {
      if (details.linkMethod !== 'google' && details.linkMethod !== 'passkey') return
      setError(code === 'exited_link_flow' || code === 'exited_auth_flow' ? null
        : 'Could not link this sign-in method. It may already belong to another account. Try again from the original account.')
    },
  })

  const handleLink = async (method: 'google' | 'passkey', close: () => void | Promise<void>) => {
    if (method === 'passkey' && !isPasskeyOriginSupported()) return
    if (!ready || !authenticated) return
    connectionIntent.current = undefined
    loginIntent.current = undefined
    loginVerified.current = false
    headlessLogin.current = null
    accountIntent.current = undefined
    setAccountOpen(false)
    clearGoogleLoginIntent(selectionKey)
    setError(null)
    const revision = signingGuard.revision
    const ownerId = user?.id
    try {
      await close()
      if (signingGuard.revision !== revision || !ownerId || !session.current.ready
        || !session.current.authenticated || session.current.userId !== ownerId) return
      // SDK 3.51.2 exposes void types here but returns initialization promises.
      // Observe them so an unavailable linking service remains recoverable.
      const startLink: () => unknown = method === 'google' ? linkGoogle : linkPasskey
      await startLink()
    } catch { setError('Could not open account linking. Try again.') }
  }

  const handleEmbeddedWallet = async (close: () => void | Promise<void>, method: LoginMethod = 'email') => {
    if (method === 'passkey' && !isPasskeyOriginSupported()) return
    if (!ready) return
    connectionIntent.current = undefined
    accountIntent.current = undefined
    setAccountOpen(false)
    loginIntent.current = undefined
    loginVerified.current = false
    loginStarted.current = false
    passkeyPickerClose.current = null
    headlessLogin.current = method === 'google' || method === 'passkey' ? method : null
    clearGoogleLoginIntent(selectionKey)
    setError(null)
    const embedded = authenticated ? wallets.find(wallet => wallet.walletClientType === 'privy') : undefined
    if (embedded) {
      chooseWallet(embedded.address)
      await close()
      return
    }
    if (signingGuard.selection === undefined || !selectedWallet(wallets, signingGuard.selection)) updateSelection(null)
    const intent = signingGuard.revision
    loginIntent.current = intent
    loginVerified.current = authenticated
    try {
      if (method !== 'passkey' || authenticated) await close()
      if (loginIntent.current !== intent || signingGuard.revision !== intent) return
      if (authenticated) {
        const linked = user?.linkedAccounts.filter(account => account.type === 'wallet')
          .find(account => account.chainType === 'ethereum' && account.walletClientType === 'privy')
        if (linked) activateEmbeddedWallet(linked.address)
        else {
          const wallet = await createWallet()
          activateEmbeddedWallet(wallet.address)
        }
      } else {
        loginStarted.current = true
        saveGoogleLoginIntent(selectionKey, signingGuard.selection)
        if (method === 'google') await initOAuth({ provider: 'google' })
        else if (method === 'passkey') {
          passkeyPickerClose.current = close
          await loginWithPasskey()
        } else login({ loginMethods: [method] })
      }
    } catch (error) {
      if (loginIntent.current === intent) {
        loginIntent.current = undefined
        loginVerified.current = false
        clearGoogleLoginIntent(selectionKey)
        const cancelled = method === 'passkey' && error !== null && typeof error === 'object'
          && (('privyErrorCode' in error && error.privyErrorCode === 'passkey_not_allowed')
            || ('name' in error && (error.name === 'NotAllowedError' || error.name === 'AbortError')))
        if (method === 'passkey') {
          setError(null)
          passkeyPickerClose.current = null
          connectionIntent.current = signingGuard.revision
          if (!cancelled) return 'Could not sign in with passkey. Try again or use email or Google.'
        } else setError(authenticated ? 'Could not prepare your email wallet. Try again.' : 'Could not start sign-in. Try again.')
      }
    }
  }

  const connectionDescription = (close: () => void | Promise<void>, native = false) => {
    const content = <EmailLoginOption label={authenticated ? 'Use email wallet' : 'Log in with Email'}
      onClick={() => { void handleEmbeddedWallet(close) }}
      options={authenticated ? [
        { label: user?.linkedAccounts.some(account => account.type === 'google_oauth') ? 'Google linked' : 'Link Google account',
          disabled: user?.linkedAccounts.some(account => account.type === 'google_oauth'), icon: 'google', onClick: () => { void handleLink('google', close) } },
      ] : [
        { label: 'Log in with Google', icon: 'google', onClick: () => { void handleEmbeddedWallet(close, 'google') } },
        { label: 'Log in with passkey', kind: 'passkey-login', onClick: () => handleEmbeddedWallet(close, 'passkey') },
      ]} />
    return native ? <WalletModalHistory onClose={() => { void close() }}>{content}</WalletModalHistory> : content
  }

  const selectForWagmi = useCallback(({ wallets: connectedWallets }: { wallets: ConnectedWallet[] }) => {
    if (!ready) return undefined
    const selected = selectedWallet(connectedWallets, bridgeSelection.owner)
    if (selected?.walletClientType === 'privy'
      && !authenticated
      && selected.address.toLowerCase() !== freshLoginAddress?.toLowerCase()) {
      return undefined
    }
    if (selected && bridgeSelection.owner === undefined && signingGuard.selection === undefined) {
      updateSelection(selected.address)
    }
    return selected ? signingGuard.wrapWallet(selected) : undefined
  }, [ready, authenticated, freshLoginAddress, bridgeSelection, signingGuard, updateSelection])

  const connectionDescriptionRef = useRef(connectionDescription)
  useLayoutEffect(() => { connectionDescriptionRef.current = connectionDescription })

  const walletOptions = useMemo(() => wallets.map(wallet => ({
    address: wallet.address,
    name: wallet.walletClientType === 'privy' ? 'Social wallet' : wallet.meta.name,
    embedded: wallet.walletClientType === 'privy',
  })), [wallets])

  const connect = useCallback(() => {
    if (!ready) return
    accountIntent.current = undefined
    setAccountOpen(false)
    setError(null)
    loginIntent.current = undefined
    loginVerified.current = false
    clearGoogleLoginIntent(selectionKey)
    connectionIntent.current = signingGuard.revision
    connectWallet({
      description: connectionDescriptionRef.current(closeWalletPicker),
    })
  }, [ready, signingGuard, connectWallet, closeWalletPicker])

  const openAccount = useCallback(async () => {
    if (!ready || accountIntent.current) return
    setError(null)
    const intent = { revision: signingGuard.revision }
    accountIntent.current = intent
    const owner = selectedWallet(wallets, signingGuard.selection)
    if (owner) setNativeWallet(owner)
    setAccountOpen(true)
    try {
      const result = await openNativeWallets()
      const chosen = result.wallet ?? nativeWalletRef.current
      if (accountIntent.current === intent && chosen?.type === 'ethereum') chooseNativeWallet(chosen.address)
    } catch {
      if (accountIntent.current === intent) setError('Could not open wallet details. Try again.')
    } finally {
      if (accountIntent.current === intent) {
        accountIntent.current = undefined
        setAccountOpen(false)
      }
    }
  }, [ready, signingGuard, wallets, setNativeWallet, openNativeWallets, chooseNativeWallet])

  const disconnect = useCallback(async () => {
    if (!ready) return
    setError(null)
    connectionIntent.current = undefined
    loginIntent.current = undefined
    accountIntent.current = undefined
    setAccountOpen(false)
    loginVerified.current = false
    setFreshLoginAddress(null)
    setVerifiedTokenOwner(null)
    clearGoogleLoginIntent(selectionKey)
    // Clear the active signer even when an injected wallet cannot revoke
    // its site permission programmatically. Persist that choice on reload.
    updateSelection(null)
    try {
      wallets.forEach(wallet => { wallet.disconnect() })
      if (authenticated) await logout()
    } catch {
      setError('Could not finish signing out. Try again.')
    }
  }, [ready, updateSelection, wallets, authenticated, logout])

  const handleExportWallet = useCallback(async (address: string) => {
    if (!ready || !authenticated) return
    if (!wallets.some(wallet => wallet.walletClientType === 'privy' && wallet.address.toLowerCase() === address.toLowerCase())) return
    setError(null)
    try {
      await exportWallet({ address })
    } catch {
      setError('Could not open wallet export. Try again.')
    }
  }, [ready, authenticated, wallets, exportWallet])

  const setRecovery = useCallback(async () => {
    if (!ready || !authenticated) return
    setError(null)
    try {
      await setWalletRecovery()
    } catch {
      setError('Could not open wallet recovery settings. Try again.')
    }
  }, [ready, authenticated, setWalletRecovery])

  const clearError = useCallback(() => { setError(null) }, [])

  const actions = useMemo<WalletActions>(() => ({
    configured: true,
    ready,
    signerReady: false,
    connectionPending: !ready,
    connectionError,
    retryConnection,
    authenticated,
    modalOpen: authModalOpen || accountOpen,
    wallets: walletOptions,
    error: connectionError ?? error,
    connect,
    openAccount,
    selectWallet: chooseWallet,
    disconnect,
    exportWallet: handleExportWallet,
    setRecovery,
    clearError,
  }), [
    ready,
    connectionError,
    retryConnection,
    authenticated,
    authModalOpen,
    accountOpen,
    walletOptions,
    error,
    connect,
    openAccount,
    chooseWallet,
    disconnect,
    handleExportWallet,
    setRecovery,
    clearError,
  ])

  return (
    <WagmiProvider config={config} setActiveWalletForWagmi={selectForWagmi}>
      <SyncedWalletActions
        actions={actions}
        expectedAddress={availableOwner}
        sessionVerified={sessionVerified}
        onStaleConnection={resetStaleConnection}
      >
        <WalletsDialog networks={dialogNetworks}
          connectionDescription={close => connectionDescription(close, true)} accountActions={close => <WalletModalHistory onClose={close}>
            <WalletMfaSettings onAddPasskey={() => { void handleLink('passkey', close) }} />
            <div style={{ marginTop: 16, paddingTop: 16, borderTop: '1px solid var(--privy-color-foreground-4)' }}>
              <button type="button" disabled={!ready} onClick={() => {
                // Revoke the signer before closing; ignore any late result
                // from the native account picker through the existing guard.
                void disconnect()
                close()
              }} style={{ width: '100%', minHeight: 44, padding: '12px 16px', display: 'flex', alignItems: 'center', gap: 8,
                border: '1px solid var(--privy-color-accent)', borderRadius: 0,
                background: 'var(--privy-color-accent)', color: '#FFF5F9',
                fontSize: 16, fontWeight: 500, textAlign: 'left', cursor: 'pointer' }}>
                <span className="material-symbols-outlined text-lg" aria-hidden="true">logout</span>
                Disconnect wallet
              </button>
            </div>
          </WalletModalHistory>} />
        {children}
        {connectionError ? <WalletConnectionError message={connectionError} onRetry={retryConnection} /> : null}
      </SyncedWalletActions>
    </WagmiProvider>
  )
}

export function WalletProvider({ children, queryClient }: { children: ReactNode; queryClient: QueryClient }) {
  if (!appId) {
    return (
      <QueryClientProvider client={queryClient}>
        <ReadOnlyWagmiProvider config={config} reconnectOnMount={false}>
          {children}
        </ReadOnlyWagmiProvider>
      </QueryClientProvider>
    )
  }

  return (
    <PrivyProvider appId={appId} clientId={clientId} config={privyConfig}>
      <QueryClientProvider client={queryClient}>
        <ConfiguredWalletProvider>{children}</ConfiguredWalletProvider>
      </QueryClientProvider>
    </PrivyProvider>
  )
}
