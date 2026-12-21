import type { EIP1193Provider } from '@privy-io/react-auth'
import type { WalletSelection } from './selection'
import {
  getApprovedWalletConnectEvmChainIds,
  getWalletConnectProvider,
  isWalletConnectUnapprovedChainError,
  parseRejectedWalletConnectChainId,
  parseRpcChainIdParam,
  pickApprovedWalletConnectChainId,
  reconcileWalletConnectChain,
  setWalletConnectActiveChain,
  waitForWalletConnectApprovedChain,
  WalletConnectChainNotApprovedError,
} from './walletConnectSession'

interface ProviderWallet {
  address: string
  walletClientType?: string
  meta?: { id: string }
  getEthereumProvider: () => Promise<EIP1193Provider>
}

function requiresSelectedOwner(method: string): boolean {
  return method === 'personal_sign'
    || method.startsWith('eth_sign')
    || method.startsWith('eth_send')
    || method.startsWith('wallet_sign')
    || method.startsWith('wallet_send')
    || method === 'wallet_grantPermissions'
    || method === 'wallet_revokePermissions'
    || method === 'wallet_switchEthereumChain'
    || method === 'wallet_addEthereumChain'
}

function isOffchainSignatureMethod(method: string): boolean {
  return method === 'personal_sign'
    || method === 'eth_sign'
    || method === 'eth_signTypedData'
    || method === 'eth_signTypedData_v3'
    || method === 'eth_signTypedData_v4'
}

function isChainBoundTransactionMethod(method: string): boolean {
  return method === 'eth_sendTransaction'
    || method === 'eth_signTransaction'
    || method === 'wallet_sendCalls'
}

export const EXPIRED_WALLET_SESSION_MESSAGE = 'Your wallet session expired. Please sign in again.'

export function isMissingPrivyAuthTokenError(error: unknown): boolean {
  let current: unknown = error
  for (let depth = 0; depth < 6 && current !== undefined && current !== null; depth += 1) {
    const message = typeof current === 'string'
      ? current
      : current instanceof Error
        ? current.message
        : typeof current === 'object' && 'message' in current && typeof current.message === 'string'
          ? current.message
          : undefined
    if (message && /missing auth token/i.test(message)) return true
    current = typeof current === 'object' && 'cause' in current ? current.cause : undefined
  }
  return false
}

export interface SigningGuardOptions {
  onAuthTokenMissing?: () => void
  preferredChainIds?: readonly number[]
  sessionUpdateTimeoutMs?: number
}

// A bridge connector can finish initializing after its owner was deselected.
// Check the selected owner on every write, outside the asynchronous connector
// lifecycle. A cached provider becomes usable again only if its owner is
// explicitly selected again and is available through the initialized SDK.
export function createSigningGuard(initialOwner: WalletSelection, options?: SigningGuardOptions) {
  let owner = initialOwner?.toLowerCase() ?? initialOwner
  let ready = false
  let revision = 0
  let onAuthTokenMissing = options?.onAuthTokenMissing
  const preferredChainIds = options?.preferredChainIds
  const sessionUpdateTimeoutMs = options?.sessionUpdateTimeoutMs

  const assertSelected = (address: string) => {
    if (!ready || owner !== address.toLowerCase()) {
      throw new Error('The selected wallet changed or is not ready. Reconnect or select an owner wallet before signing.')
    }
  }

  return {
    get revision() { return revision },
    get selection() { return owner },
    setReady(value: boolean) {
      ready = value
    },
    setOnAuthTokenMissing(handler: (() => void) | undefined) {
      onAuthTokenMissing = handler
    },
    select(address: string | null) {
      const nextOwner = address?.toLowerCase() ?? null
      if (owner === nextOwner) return
      owner = nextOwner
      revision += 1
    },
    wrapWallet<T extends ProviderWallet>(wallet: T): T {
      const address = wallet.address.toLowerCase()
      // Privy's bridge otherwise identifies every account in an external
      // extension by the same connector ID, reusing the previous owner's
      // guarded provider. Scope our bridge's identity to the chosen owner.
      const connectorMeta = wallet.meta && wallet.walletClientType !== 'privy'
        ? { ...wallet.meta, id: `${wallet.meta.id}.${address}` }
        : wallet.meta
      return new Proxy(wallet, {
        get(target, property) {
          if (property === 'meta') return connectorMeta
          if (property === 'getEthereumProvider') {
            return async () => {
              const provider = await target.getEthereumProvider()
              reconcileWalletConnectChain(provider, address, preferredChainIds)
              return new Proxy(provider, {
                get(providerTarget, providerProperty) {
                  if (providerProperty === 'request') {
                    return async (args: Parameters<EIP1193Provider['request']>[0]) => {
                      const requiresOwner = requiresSelectedOwner(args.method)
                      if (requiresOwner) assertSelected(address)

                      if (args.method === 'wallet_switchEthereumChain') {
                        const wcProvider = getWalletConnectProvider(providerTarget)
                        const targetChainId = parseRpcChainIdParam(args.params)
                        const approvedBefore = wcProvider
                          ? getApprovedWalletConnectEvmChainIds(wcProvider.session, address)
                          : []
                        const previousApprovedChainId = wcProvider && approvedBefore.length > 0
                          ? pickApprovedWalletConnectChainId(wcProvider, address, preferredChainIds)
                          : undefined
                        try {
                          const result: unknown = await providerTarget.request(args)
                          if (wcProvider && targetChainId !== undefined && approvedBefore.length > 0) {
                            const approved = await waitForWalletConnectApprovedChain(
                              wcProvider,
                              targetChainId,
                              address,
                              sessionUpdateTimeoutMs,
                            )
                            if (!approved) {
                              const fallbackChainId = previousApprovedChainId
                                ?? pickApprovedWalletConnectChainId(wcProvider, address, preferredChainIds)
                              if (fallbackChainId !== undefined) {
                                setWalletConnectActiveChain(wcProvider, fallbackChainId)
                              }
                              throw new WalletConnectChainNotApprovedError(targetChainId)
                            }
                          }
                          return result
                        } catch (error) {
                          if (wcProvider && previousApprovedChainId !== undefined) {
                            const approvedNow = getApprovedWalletConnectEvmChainIds(wcProvider.session, address)
                            if (
                              approvedNow.length > 0 &&
                              (typeof wcProvider.chainId !== 'number' || !approvedNow.includes(wcProvider.chainId))
                            ) {
                              setWalletConnectActiveChain(wcProvider, previousApprovedChainId)
                            }
                          }
                          if (requiresOwner && wallet.walletClientType === 'privy' && isMissingPrivyAuthTokenError(error)) {
                            onAuthTokenMissing?.()
                            throw new Error(EXPIRED_WALLET_SESSION_MESSAGE, { cause: error })
                          }
                          throw error
                        }
                      }

                      if (isChainBoundTransactionMethod(args.method)) {
                        const wcProvider = getWalletConnectProvider(providerTarget)
                        if (wcProvider) {
                          const approvedChainIds = getApprovedWalletConnectEvmChainIds(wcProvider.session, address)
                          if (
                            approvedChainIds.length > 0 &&
                            typeof wcProvider.chainId === 'number' &&
                            !approvedChainIds.includes(wcProvider.chainId)
                          ) {
                            throw new WalletConnectChainNotApprovedError(wcProvider.chainId)
                          }
                        }
                      }

                      const isOffchainSignature = isOffchainSignatureMethod(args.method)
                      const wcState = isOffchainSignature || args.method === 'wallet_addEthereumChain'
                        ? reconcileWalletConnectChain(providerTarget, address, preferredChainIds)
                        : undefined

                      try {
                        const result: unknown = await providerTarget.request(args)
                        if (
                          args.method === 'wallet_addEthereumChain' &&
                          wcState?.wcProvider &&
                          wcState.approvedChainIds.length > 0
                        ) {
                          const driftedChainId = typeof wcState.wcProvider.chainId === 'number'
                            ? wcState.wcProvider.chainId
                            : undefined
                          if (
                            driftedChainId !== undefined &&
                            !getApprovedWalletConnectEvmChainIds(wcState.wcProvider.session, address).includes(driftedChainId)
                          ) {
                            const approved = await waitForWalletConnectApprovedChain(
                              wcState.wcProvider,
                              driftedChainId,
                              address,
                              sessionUpdateTimeoutMs,
                            )
                            if (!approved) {
                              const fallbackChainId = wcState.activeChainId
                                ?? pickApprovedWalletConnectChainId(wcState.wcProvider, address, preferredChainIds)
                              if (fallbackChainId !== undefined) {
                                setWalletConnectActiveChain(wcState.wcProvider, fallbackChainId)
                              }
                              throw new WalletConnectChainNotApprovedError(driftedChainId)
                            }
                          }
                        }
                        return result
                      } catch (error) {
                        if (isOffchainSignature && isWalletConnectUnapprovedChainError(error) && wcState?.wcProvider) {
                          const rejectedChainId = parseRejectedWalletConnectChainId(error)
                            ?? (typeof wcState.wcProvider.chainId === 'number' ? wcState.wcProvider.chainId : undefined)
                          const fallbackChainId = pickApprovedWalletConnectChainId(
                            wcState.wcProvider,
                            address,
                            preferredChainIds,
                            rejectedChainId,
                          )
                          if (fallbackChainId !== undefined) {
                            setWalletConnectActiveChain(wcState.wcProvider, fallbackChainId)
                            if (wcState.wcProvider.chainId === fallbackChainId) {
                              const retryResult: unknown = await providerTarget.request(args)
                              return retryResult
                            }
                            if (typeof wcState.wcProvider.signer?.request === 'function') {
                              const retryResult: unknown = await wcState.wcProvider.signer.request(
                                args,
                                `eip155:${String(fallbackChainId)}`,
                              )
                              return retryResult
                            }
                          }
                        }
                        if (requiresOwner && wallet.walletClientType === 'privy' && isMissingPrivyAuthTokenError(error)) {
                          onAuthTokenMissing?.()
                          throw new Error(EXPIRED_WALLET_SESSION_MESSAGE, { cause: error })
                        }
                        throw error
                      }
                    }
                  }
                  return boundMember(providerTarget, providerProperty)
                },
              })
            }
          }
          return boundMember(target, property)
        },
      })
    },
  }
}

function boundMember(target: object, property: PropertyKey): unknown {
  const value: unknown = Reflect.get(target, property, target)
  if (typeof value !== 'function') return value
  return (...args: unknown[]) => {
    const result: unknown = Reflect.apply(value, target, args)
    return result
  }
}
