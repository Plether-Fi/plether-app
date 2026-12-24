export interface WalletConnectNamespace {
  accounts?: readonly string[]
  chains?: readonly string[]
  methods?: readonly string[]
  defaultChain?: string | number
}

export interface WalletConnectSession {
  topic?: string
  namespaces?: Record<string, WalletConnectNamespace | undefined>
}

export interface WalletConnectUniversalProvider {
  session?: WalletConnectSession
  namespaces?: Record<string, WalletConnectNamespace | undefined>
  rpcProviders?: Record<string, { chainId?: number | string } | undefined>
  request?: (
    args: { method: string; params?: unknown },
    chain?: string,
    expiry?: number,
  ) => Promise<unknown>
  setDefaultChain?: (chain: string) => void
}

export interface WalletConnectEthereumProvider {
  isWalletConnect?: boolean
  chainId?: number
  session?: WalletConnectSession
  signer?: WalletConnectUniversalProvider
  setChainIds?: (chains: string[]) => void
  on?: (event: string, listener: (...args: unknown[]) => void) => unknown
  removeListener?: (event: string, listener: (...args: unknown[]) => void) => unknown
  off?: (event: string, listener: (...args: unknown[]) => void) => unknown
}

export interface WalletConnectReconcileResult {
  wcProvider?: WalletConnectEthereumProvider
  approvedChainIds: number[]
  activeChainId?: number
  reconciled: boolean
}

const UNAPPROVED_CHAIN_ERROR_PATTERN = /missing or invalid\.\s*request\(\)\s*chainid:\s*(?:eip155:(\d+))?/i

export class WalletConnectChainNotApprovedError extends Error {
  readonly chainId: number

  constructor(chainId: number, options?: { cause?: unknown }) {
    super(
      `Your WalletConnect session does not include network ${String(chainId)}. Enable or select that network in your wallet, then disconnect and reconnect.`,
      options,
    )
    this.name = 'WalletConnectChainNotApprovedError'
    this.chainId = chainId
  }
}

function isObjectRecord(value: unknown): value is Record<string, unknown> {
  return typeof value === 'object' && value !== null
}

function parsePositiveChainId(value: unknown): number | undefined {
  if (typeof value === 'number') {
    return Number.isSafeInteger(value) && value > 0 ? value : undefined
  }
  if (typeof value !== 'string') return undefined
  const trimmed = value.trim()
  if (trimmed.length === 0) return undefined
  const withoutNamespace = trimmed.startsWith('eip155:') ? trimmed.slice('eip155:'.length) : trimmed
  if (!/^(?:0x[0-9a-f]+|\d+)$/i.test(withoutNamespace)) return undefined
  const parsed = Number(withoutNamespace)
  return Number.isSafeInteger(parsed) && parsed > 0 ? parsed : undefined
}

function isWalletConnectEthereumProvider(candidate: unknown): candidate is WalletConnectEthereumProvider {
  if (!isObjectRecord(candidate)) return false
  if (candidate.isWalletConnect === true) return true
  const session = isObjectRecord(candidate.session) ? candidate.session : undefined
  const signer = isObjectRecord(candidate.signer) ? candidate.signer : undefined
  return Boolean(
    session &&
    isObjectRecord(session.namespaces) &&
    signer &&
    typeof signer.request === 'function',
  )
}

export function getWalletConnectProvider(provider: unknown): WalletConnectEthereumProvider | undefined {
  if (isWalletConnectEthereumProvider(provider)) return provider
  if (!isObjectRecord(provider)) return undefined
  const inner = provider.walletProvider
  if (isWalletConnectEthereumProvider(inner)) {
    return inner
  }
  return undefined
}

/**
 * Extracts approved EVM chain IDs matching `@walletconnect/utils`'s
 * `isValidNamespacesChainId`, which checks CAIP-10 entries in
 * `session.namespaces[*].accounts`.
 */
export function getApprovedWalletConnectEvmChainIds(
  session: WalletConnectSession | undefined,
  accountAddress?: string,
): number[] {
  const namespaces = session?.namespaces
  if (!isObjectRecord(namespaces)) return []

  const normalizedAccount = accountAddress?.trim().toLowerCase()
  const matchingAccountChains: number[] = []
  const matchingSeen = new Set<number>()
  const allChains: number[] = []
  const allSeen = new Set<number>()

  for (const namespace of Object.values(namespaces)) {
    if (!namespace || !Array.isArray(namespace.accounts)) continue
    for (const entry of namespace.accounts) {
      if (typeof entry !== 'string') continue
      const parts = entry.split(':')
      if (parts.length < 3 || parts[0] !== 'eip155') continue
      const chainId = parsePositiveChainId(parts[1])
      if (chainId === undefined) continue
      if (!allSeen.has(chainId)) {
        allSeen.add(chainId)
        allChains.push(chainId)
      }
      if (normalizedAccount && parts[2]?.toLowerCase() === normalizedAccount && !matchingSeen.has(chainId)) {
        matchingSeen.add(chainId)
        matchingAccountChains.push(chainId)
      }
    }
  }

  return matchingAccountChains.length > 0 ? matchingAccountChains : allChains
}

function readUniversalDefaultChainId(wcProvider: WalletConnectEthereumProvider): number | undefined {
  const signer = wcProvider.signer
  if (!signer) return undefined
  const rpcChainId = parsePositiveChainId(signer.rpcProviders?.eip155?.chainId)
  if (rpcChainId !== undefined) return rpcChainId
  return parsePositiveChainId(signer.namespaces?.eip155?.defaultChain)
}

export function pickApprovedWalletConnectChainId(
  wcProvider: WalletConnectEthereumProvider,
  accountAddress?: string,
  preferredChainIds?: readonly number[],
  excludeChainId?: number,
): number | undefined {
  const approved = getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress)
  const candidates = excludeChainId === undefined
    ? approved
    : approved.filter((chainId) => chainId !== excludeChainId)
  if (candidates.length === 0) return undefined

  if (typeof wcProvider.chainId === 'number' && candidates.includes(wcProvider.chainId)) {
    return wcProvider.chainId
  }

  const universalDefault = readUniversalDefaultChainId(wcProvider)
  if (universalDefault !== undefined && candidates.includes(universalDefault)) {
    return universalDefault
  }

  if (preferredChainIds) {
    for (const preferred of preferredChainIds) {
      if (candidates.includes(preferred)) return preferred
    }
  }

  return candidates[0]
}

export function setWalletConnectActiveChain(
  wcProvider: WalletConnectEthereumProvider,
  chainId: number,
): void {
  const caipChainId = `eip155:${String(chainId)}`
  if (typeof wcProvider.signer?.setDefaultChain === 'function') {
    try {
      wcProvider.signer.setDefaultChain(caipChainId)
    } catch {
      // Fall through to EthereumProvider.setChainIds below if signer could not switch.
    }
  }
  if (wcProvider.chainId !== chainId && typeof wcProvider.setChainIds === 'function') {
    try {
      wcProvider.setChainIds([caipChainId])
    } catch {
      // Ignore provider-specific sync failures; caller checks active chainId.
    }
  }
}

export function reconcileWalletConnectChain(
  provider: unknown,
  accountAddress?: string,
  preferredChainIds?: readonly number[],
): WalletConnectReconcileResult {
  const wcProvider = getWalletConnectProvider(provider)
  if (!wcProvider) {
    return { approvedChainIds: [], reconciled: false }
  }

  const approvedChainIds = getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress)
  if (approvedChainIds.length === 0) {
    return {
      wcProvider,
      approvedChainIds,
      activeChainId: wcProvider.chainId,
      reconciled: false,
    }
  }

  if (typeof wcProvider.chainId === 'number' && approvedChainIds.includes(wcProvider.chainId)) {
    return {
      wcProvider,
      approvedChainIds,
      activeChainId: wcProvider.chainId,
      reconciled: false,
    }
  }

  const fallbackChainId = pickApprovedWalletConnectChainId(wcProvider, accountAddress, preferredChainIds)
  if (fallbackChainId === undefined) {
    return {
      wcProvider,
      approvedChainIds,
      activeChainId: wcProvider.chainId,
      reconciled: false,
    }
  }

  setWalletConnectActiveChain(wcProvider, fallbackChainId)
  return {
    wcProvider,
    approvedChainIds,
    activeChainId: fallbackChainId,
    reconciled: true,
  }
}

export function parseRpcChainIdParam(params: unknown): number | undefined {
  if (!Array.isArray(params) || params.length === 0) return undefined
  const first: unknown = params[0]
  if (!isObjectRecord(first)) return undefined
  return parsePositiveChainId(first.chainId)
}

function collectErrorText(error: unknown): string {
  const parts: string[] = []
  let current: unknown = error
  for (let depth = 0; depth < 6 && current !== undefined && current !== null; depth += 1) {
    if (typeof current === 'string') {
      parts.push(current)
      break
    }
    if (current instanceof Error) {
      parts.push(current.message)
    }
    if (isObjectRecord(current)) {
      if (typeof current.shortMessage === 'string') parts.push(current.shortMessage)
      if (typeof current.details === 'string') parts.push(current.details)
      if (!(current instanceof Error) && typeof current.message === 'string') parts.push(current.message)
      current = current.cause
    } else {
      break
    }
  }
  return parts.join(' ')
}

export function isWalletConnectUnapprovedChainError(error: unknown): boolean {
  return UNAPPROVED_CHAIN_ERROR_PATTERN.test(collectErrorText(error))
}

export function parseRejectedWalletConnectChainId(error: unknown): number | undefined {
  const match = UNAPPROVED_CHAIN_ERROR_PATTERN.exec(collectErrorText(error))
  return match?.[1] ? parsePositiveChainId(match[1]) : undefined
}

export function isWalletConnectChainNotApprovedError(error: unknown): boolean {
  let current: unknown = error
  for (let depth = 0; depth < 6 && current !== undefined && current !== null; depth += 1) {
    if (current instanceof WalletConnectChainNotApprovedError) return true
    if (isObjectRecord(current)) {
      if (current.name === 'WalletConnectChainNotApprovedError') return true
      current = current.cause
    } else {
      break
    }
  }
  return false
}

export async function waitForWalletConnectApprovedChain(
  wcProvider: WalletConnectEthereumProvider,
  targetChainId: number,
  accountAddress?: string,
  timeoutMs = 500,
): Promise<boolean> {
  if (getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress).includes(targetChainId)) {
    return true
  }
  if (timeoutMs <= 0 || typeof wcProvider.on !== 'function') {
    return false
  }

  return new Promise<boolean>((resolve) => {
    let settled = false
    let timer: ReturnType<typeof setTimeout> | undefined

    const cleanup = () => {
      if (timer !== undefined) {
        clearTimeout(timer)
        timer = undefined
      }
      if (typeof wcProvider.removeListener === 'function') {
        wcProvider.removeListener('session_update', onSessionUpdate)
      } else if (typeof wcProvider.off === 'function') {
        wcProvider.off('session_update', onSessionUpdate)
      }
    }

    const finish = (approved: boolean) => {
      if (settled) return
      settled = true
      cleanup()
      resolve(approved)
    }

    const onSessionUpdate = () => {
      if (getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress).includes(targetChainId)) {
        finish(true)
      }
    }

    wcProvider.on?.('session_update', onSessionUpdate)
    // Re-check after subscribing in case session updated right before attaching.
    if (getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress).includes(targetChainId)) {
      finish(true)
      return
    }
    timer = setTimeout(() => {
      finish(getApprovedWalletConnectEvmChainIds(wcProvider.session, accountAddress).includes(targetChainId))
    }, timeoutMs)
  })
}
