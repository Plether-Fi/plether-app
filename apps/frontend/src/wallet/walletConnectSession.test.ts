import { describe, expect, it, vi } from 'vitest'
import {
  getApprovedWalletConnectEvmChainIds,
  getWalletConnectProvider,
  isWalletConnectChainNotApprovedError,
  isWalletConnectUnapprovedChainError,
  parseRejectedWalletConnectChainId,
  parseRpcChainIdParam,
  pickApprovedWalletConnectChainId,
  reconcileWalletConnectChain,
  waitForWalletConnectApprovedChain,
  WalletConnectChainNotApprovedError,
  type WalletConnectEthereumProvider,
} from './walletConnectSession'

const OWNER = '0x1111111111111111111111111111111111111111'
const OTHER = '0x2222222222222222222222222222222222222222'

describe('walletConnectSession helpers', () => {
  it('extracts approved eip155 chain IDs from session accounts matching the selected owner', () => {
    const session = {
      namespaces: {
        eip155: {
          accounts: [
            `eip155:10:${OTHER}`,
            `eip155:1:${OWNER}`,
            `eip155:42161:${OWNER.toLowerCase()}`,
            `eip155:1:${OWNER}`,
          ],
          chains: ['eip155:421614'],
        },
        solana: {
          accounts: ['solana:5eykt4UsFv8P8NJdTREpY1vzqKqZKvdp:abc'],
        },
      },
    }

    expect(getApprovedWalletConnectEvmChainIds(session, OWNER)).toEqual([1, 42161])
    expect(getApprovedWalletConnectEvmChainIds(session, '0x3333333333333333333333333333333333333333')).toEqual([10, 1, 42161])
  })

  it('unwraps Privy proxyProvider.walletProvider to detect WalletConnect EthereumProvider', () => {
    const wcProvider: WalletConnectEthereumProvider = {
      isWalletConnect: true,
      chainId: 421614,
      session: { namespaces: { eip155: { accounts: [`eip155:1:${OWNER}`] } } },
    }
    const proxyProvider = { walletProvider: wcProvider, request: vi.fn() }

    expect(getWalletConnectProvider(wcProvider)).toBe(wcProvider)
    expect(getWalletConnectProvider(proxyProvider)).toBe(wcProvider)
    expect(getWalletConnectProvider({ request: vi.fn() })).toBeUndefined()
  })

  it('reconciles a WalletConnect provider stuck on unapproved chain 421614 back to an approved session chain', () => {
    const setDefaultChain = vi.fn((caipChain: string) => {
      wcProvider.chainId = Number(caipChain.replace('eip155:', ''))
    })
    const wcProvider: WalletConnectEthereumProvider = {
      isWalletConnect: true,
      chainId: 421614,
      session: {
        namespaces: {
          eip155: {
            accounts: [`eip155:1:${OWNER}`, `eip155:42161:${OWNER}`],
          },
        },
      },
      signer: {
        rpcProviders: { eip155: { chainId: 1 } },
        setDefaultChain,
      },
    }

    const result = reconcileWalletConnectChain({ walletProvider: wcProvider }, OWNER, [421614, 42161, 1])
    expect(result.reconciled).toBe(true)
    expect(result.activeChainId).toBe(1)
    expect(wcProvider.chainId).toBe(1)
    expect(setDefaultChain).toHaveBeenCalledWith('eip155:1')
  })

  it('prefers configured chain order when both EthereumProvider and UniversalProvider are on an unapproved chain', () => {
    const wcProvider: WalletConnectEthereumProvider = {
      isWalletConnect: true,
      chainId: 421614,
      session: {
        namespaces: {
          eip155: {
            accounts: [`eip155:1:${OWNER}`, `eip155:42161:${OWNER}`],
          },
        },
      },
      signer: {
        rpcProviders: { eip155: { chainId: 421614 } },
        setDefaultChain: vi.fn((caipChain: string) => {
          wcProvider.chainId = Number(caipChain.replace('eip155:', ''))
        }),
      },
    }

    expect(pickApprovedWalletConnectChainId(wcProvider, OWNER, [421614, 42161, 1])).toBe(42161)
    expect(pickApprovedWalletConnectChainId(wcProvider, OWNER, [421614, 42161, 1], 42161)).toBe(1)
  })

  it('detects viem-wrapped SignClient unapproved chain errors and parses the rejected chain ID', () => {
    const wrapped = Object.assign(
      new Error('An unknown RPC error occurred. Details: Missing or invalid. request() chainId: eip155:421614 Version: viem@2.58.14'),
      {
        cause: new Error('Missing or invalid. request() chainId: eip155:421614'),
      },
    )

    expect(isWalletConnectUnapprovedChainError(wrapped)).toBe(true)
    expect(parseRejectedWalletConnectChainId(wrapped)).toBe(421614)
    expect(isWalletConnectUnapprovedChainError(new Error('User rejected request'))).toBe(false)
  })

  it('detects WalletConnectChainNotApprovedError even when wrapped as a cause', () => {
    const root = new WalletConnectChainNotApprovedError(421614)
    const wrapped = new Error('Switch chain failed', { cause: root })

    expect(isWalletConnectChainNotApprovedError(root)).toBe(true)
    expect(isWalletConnectChainNotApprovedError(wrapped)).toBe(true)
    expect(isWalletConnectChainNotApprovedError(new Error('Other'))).toBe(false)
  })

  it('parses chainId RPC params in hex and decimal formats', () => {
    expect(parseRpcChainIdParam([{ chainId: '0x66eee' }])).toBe(421614)
    expect(parseRpcChainIdParam([{ chainId: '42161' }])).toBe(42161)
    expect(parseRpcChainIdParam([{ chainId: 1 }])).toBe(1)
    expect(parseRpcChainIdParam([])).toBeUndefined()
  })

  it('waits for session_update when switching to a newly approved chain and times out cleanly otherwise', async () => {
    const listeners = new Set<(...args: unknown[]) => void>()
    const wcProvider: WalletConnectEthereumProvider = {
      isWalletConnect: true,
      chainId: 421614,
      session: { namespaces: { eip155: { accounts: [`eip155:1:${OWNER}`] } } },
      on: vi.fn((event: string, fn: (...args: unknown[]) => void) => {
        if (event === 'session_update') listeners.add(fn)
      }),
      removeListener: vi.fn((event: string, fn: (...args: unknown[]) => void) => {
        if (event === 'session_update') listeners.delete(fn)
      }),
    }

    const pending = waitForWalletConnectApprovedChain(wcProvider, 421614, OWNER, 200)
    wcProvider.session = {
      namespaces: { eip155: { accounts: [`eip155:1:${OWNER}`, `eip155:421614:${OWNER}`] } },
    }
    listeners.forEach((fn) => { fn() })
    await expect(pending).resolves.toBe(true)
    expect(listeners.size).toBe(0)

    await expect(waitForWalletConnectApprovedChain(wcProvider, 11155111, OWNER, 10)).resolves.toBe(false)
    expect(listeners.size).toBe(0)
  })
})
