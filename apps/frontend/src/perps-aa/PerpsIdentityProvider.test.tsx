vi.mock('../contracts/perpsAddresses', async () => (await import('../test/perpsReleaseFixture')).fixturePerpsAddresses)
import { act, renderHook, waitFor } from '@testing-library/react'
import type { ReactNode } from 'react'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import type { Address } from 'viem'
import { entryPoint09Address } from 'viem/account-abstraction'
import {
  PerpsIdentityProvider,
  type PerpsAccountAddressResolver,
} from './PerpsIdentityProvider'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from './kernelDeploymentPins'
import type { PerpsAaDeploymentManifest } from './manifest'
import {
  createPersistedPerpsIdentity,
  readPersistedPerpsIdentity,
  writePersistedPerpsIdentity,
} from './identityPersistence'
import { usePerpsIdentity } from './usePerpsIdentity'
import { UnsupportedEmbeddedOwnerError } from './embeddedOwner'
import { KernelRpcError } from './kernelRpc'

const ownerAddress =
  '0x1111111111111111111111111111111111111111' as Address
const accountAddress =
  '0x2222222222222222222222222222222222222222' as Address

function validManifest(deployment = kernelSepoliaCanaryProfile.deployment): PerpsAaDeploymentManifest {
  const profile = { ...kernelSepoliaCanaryProfile, deployment }
  return {
    version: `perps-aa-kernel-v1:${deployment}`,
    kernel: {
      version: 1,
      perpsRelease: 'v2.1.0',
      profile,
      readiness: { sponsored: true, eth: true },
      paymaster: kernelSepoliaCanaryPaymaster?.address ?? null,
      protectionCommitsEnabled: true,
      settlementToken: '0x0000000000000000000000000000000000000001',
      marginClearinghouse: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
      cfdEngine: '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb',
      orderRouter: '0xcccccccccccccccccccccccccccccccccccccccc',
      positionProtectionBook: '0x0000000000000000000000000000000000000019',
    },
    orderInterfaceVersion: 3,
    chainId: 421614,
    entryPoint: entryPoint09Address,
    entryPointVersion: '0.9',
    smartAccountMode: 'kernel',
    smartAccountVersion: 'kernel-v4-uups',
    smartAccountIndex: '0',
    smartAccountFactory: kernelSepoliaCanaryProfile.factory,
    settlementToken: '0x0000000000000000000000000000000000000001',
    settlementTokenSupportsEip3009: false,
    settlementTokenEip712Name: null,
    settlementTokenEip712Version: null,
    marginClearinghouse: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
    cfdEngine: '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb',
    orderRouter: '0xcccccccccccccccccccccccccccccccccccccccc',
    orderLifecycleBook: '0xdddddddddddddddddddddddddddddddddddddddd',
    positionProtectionBook: '0x0000000000000000000000000000000000000019',
    policyEvaluator: '0xeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee',
    userOperationExplorerUrlTemplate:
      'https://explorer.example.com/user-op/{userOperationHash}',
    transactionExplorerUrlTemplate:
      'https://explorer.example.com/tx/{transactionHash}',
    testnetFaucet: null,
    sponsorshipEnabled: true,
  }
}

function kernelResolver(resolvedAddress = accountAddress): PerpsAccountAddressResolver {
  return vi.fn(async () => ({
    accountAddress: resolvedAddress,
    accountVersion: 'kernel-v4-uups',
    accountIndex: '0',
    entryPoint: entryPoint09Address,
    entryPointVersion: '0.9',
    factoryAddress: kernelSepoliaCanaryProfile.factory,
  }))
}

describe('PerpsIdentityProvider', () => {
  beforeEach(() => {
    globalThis.localStorage.clear()
  })

  afterEach(() => {
    vi.useRealTimers()
    vi.restoreAllMocks()
  })

  it('blocks perps when no Kernel manifest loader is configured', () => {
    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })

    expect(result.current).toMatchObject({
      status: 'blocked',
      ownerAddress,
      accountAddress: undefined,
      isAaManifestConfigured: true,
      sponsorshipEnabled: false,
      error: { code: 'SPONSORSHIP_MANIFEST_REQUIRED' },
    })
  })

  it('fails closed when a manifest loader lacks a concrete account resolver', () => {
    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={async () => validManifest()}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })

    expect(result.current).toMatchObject({
      status: 'blocked',
      ownerAddress,
      accountAddress: undefined,
      isAaManifestConfigured: true,
      sponsorshipEnabled: false,
      error: { code: 'ACCOUNT_RESOLVER_MISSING' },
    })
  })

  it('keeps Kernel gas settings available while account resolution is unavailable', async () => {
    const loadManifest = async () => { throw new Error('Gateway unavailable') }
    const accountAddressResolver = vi.fn<PerpsAccountAddressResolver>()
    function wrapper({ children }: { children: ReactNode }) {
      return <PerpsIdentityProvider
        ownerAddress={ownerAddress}
        chainId={421614}
        kernelDeployment="fresh-kernel"
        loadManifest={loadManifest}
        accountAddressResolver={accountAddressResolver}
      >{children}</PerpsIdentityProvider>
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })
    await waitFor(() => expect(result.current.status).toBe('blocked'))
    expect(result.current).toMatchObject({
      accountAddress: undefined,
      sponsorshipEnabled: false,
      kernelGasPreferenceScope: { chainId: 421614, deployment: 'fresh-kernel', ownerAddress },
    })
    expect(accountAddressResolver).not.toHaveBeenCalled()
  })

  it('blocks an unsupported embedded owner with actionable guidance and retains saved identity', async () => {
    const previousIdentity = createPersistedPerpsIdentity({
      chainId: 421614,
      ownerAddress,
      accountAddress,
      accountMode: 'kernel',
      accountVersion: 'kernel-v4-uups',
      accountIndex: '0',
      entryPoint: entryPoint09Address,
      entryPointVersion: '0.9',
      factoryAddress: kernelSepoliaCanaryProfile.factory,
      manifestVersion: validManifest().version,
    })
    writePersistedPerpsIdentity(localStorage, previousIdentity)
    const before = { ...localStorage }
    const write = vi.spyOn(Storage.prototype, 'setItem')
    function wrapper({ children }: { children: ReactNode }) {
      return <PerpsIdentityProvider
        ownerAddress={ownerAddress}
        chainId={421614}
        kernelDeployment={kernelSepoliaCanaryProfile.deployment}
        loadManifest={async () => validManifest()}
        accountAddressResolver={async () => { throw new UnsupportedEmbeddedOwnerError() }}
      >{children}</PerpsIdentityProvider>
    }
    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })
    await waitFor(() => expect(result.current.status).toBe('blocked'))
    expect(result.current.accountAddress).toBeUndefined()
    expect(result.current.error).toMatchObject({
      code: 'UNSUPPORTED_OWNER_WALLET',
      message: expect.stringContaining('Switch to your EOA'),
    })
    expect(write).not.toHaveBeenCalled()
    expect({ ...localStorage }).toEqual(before)
  })

  it('automatically persists a newly derived Kernel account', async () => {
    const loadManifest = vi.fn(async () => validManifest())
    const accountAddressResolver = kernelResolver()

    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={loadManifest}
          accountAddressResolver={accountAddressResolver}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })

    await waitFor(() => {
      expect(result.current.status).toBe('ready')
    })
    expect(result.current).toMatchObject({
      accountAddress,
      isAaManifestConfigured: true,
      sponsorshipEnabled: true,
      proposedIdentity: null,
    })
    expect(
      readPersistedPerpsIdentity(
        globalThis.localStorage,
        421614,
        ownerAddress,
        kernelSepoliaCanaryProfile.deployment
      ).status
    ).toBe('found')
  })

  it('blocks trading when a persisted Kernel deployment binding changes unexpectedly', async () => {
    const previousIdentity = createPersistedPerpsIdentity({
      chainId: 421614,
      ownerAddress,
      accountAddress,
      accountMode: 'kernel',
      entryPoint: entryPoint09Address,
      entryPointVersion: '0.9',
      factoryAddress: kernelSepoliaCanaryProfile.factory,
      accountVersion: 'kernel-v4-uups',
      accountIndex: '0',
      manifestVersion: validManifest().version,
    })
    expect(
      writePersistedPerpsIdentity(globalThis.localStorage, previousIdentity).ok
    ).toBe(true)

    const changedAccount = '0x3333333333333333333333333333333333333333' as Address
    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={async () => validManifest()}
          accountAddressResolver={kernelResolver(changedAccount)}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })

    await waitFor(() => {
      expect(result.current.status).toBe('blocked')
    })
    expect(result.current.error).toMatchObject({
      code: 'ACCOUNT_RESOLUTION_FAILED',
      message: expect.stringContaining('Trading Account binding changed'),
    })
  })

  it('retains the verified identity while a background refresh is in flight', async () => {
    let resolveRefresh: ((manifest: PerpsAaDeploymentManifest) => void) | undefined
    const refreshManifest = new Promise<PerpsAaDeploymentManifest>((resolve) => {
      resolveRefresh = resolve
    })
    const loadManifest = vi.fn()
      .mockResolvedValueOnce(validManifest())
      .mockImplementationOnce(() => refreshManifest)
    const accountAddressResolver = kernelResolver()

    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={loadManifest}
          accountAddressResolver={accountAddressResolver}
          refreshIntervalMs={false}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })

    await waitFor(() => {
      expect(result.current.status).toBe('ready')
    })

    act(() => {
      result.current.reloadIdentity()
    })
    await waitFor(() => {
      expect(loadManifest).toHaveBeenCalledTimes(2)
    })

    expect(result.current).toMatchObject({
      status: 'ready',
      ownerAddress,
      accountAddress,
      sponsorshipEnabled: true,
    })

    act(() => {
      resolveRefresh?.(validManifest())
    })
    await waitFor(() => {
      expect(result.current.status).toBe('ready')
    })
  })

  it('refreshes every 30 seconds only while visible and revalidates on return', async () => {
    vi.useFakeTimers()
    let visibilityState: DocumentVisibilityState = 'visible'
    vi.spyOn(document, 'visibilityState', 'get').mockImplementation(
      () => visibilityState
    )

    const loadManifest = vi.fn(async () => validManifest())
    const accountAddressResolver = kernelResolver()

    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={loadManifest}
          accountAddressResolver={accountAddressResolver}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })
    await act(async () => {
      await vi.advanceTimersByTimeAsync(0)
    })
    expect(result.current.status).toBe('ready')
    expect(loadManifest).toHaveBeenCalledTimes(1)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(30_000)
    })
    expect(loadManifest).toHaveBeenCalledTimes(2)

    visibilityState = 'hidden'
    act(() => {
      document.dispatchEvent(new Event('visibilitychange'))
    })
    await act(async () => {
      await vi.advanceTimersByTimeAsync(120_000)
    })
    expect(loadManifest).toHaveBeenCalledTimes(2)

    visibilityState = 'visible'
    await act(async () => {
      document.dispatchEvent(new Event('visibilitychange'))
      await vi.advanceTimersByTimeAsync(0)
    })
    expect(loadManifest).toHaveBeenCalledTimes(3)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(29_999)
    })
    expect(loadManifest).toHaveBeenCalledTimes(3)

    await act(async () => {
      await vi.advanceTimersByTimeAsync(1)
    })
    expect(loadManifest).toHaveBeenCalledTimes(4)
  })

  it('preserves a verified ready identity on transient 429 refresh errors while still blocking on non-retryable manifest errors', async () => {
    const loadManifest = vi.fn()
      .mockResolvedValueOnce(validManifest())
      .mockRejectedValueOnce(new KernelRpcError('RATE_LIMITED', 'Rate limited', true))
      .mockRejectedValueOnce(new KernelRpcError('INVALID_RESPONSE', 'Malformed manifest', false))
    const accountAddressResolver = kernelResolver()

    function wrapper({ children }: { children: ReactNode }) {
      return (
        <PerpsIdentityProvider
          ownerAddress={ownerAddress}
          chainId={421614}
          kernelDeployment={kernelSepoliaCanaryProfile.deployment}
          loadManifest={loadManifest}
          accountAddressResolver={accountAddressResolver}
          refreshIntervalMs={false}
        >
          {children}
        </PerpsIdentityProvider>
      )
    }

    const { result } = renderHook(() => usePerpsIdentity(), { wrapper })
    await waitFor(() => expect(result.current.status).toBe('ready'))

    act(() => {
      result.current.reloadIdentity()
    })
    await waitFor(() => expect(loadManifest).toHaveBeenCalledTimes(2))
    expect(result.current).toMatchObject({
      status: 'ready',
      accountAddress,
      sponsorshipEnabled: true,
    })

    act(() => {
      result.current.reloadIdentity()
    })
    await waitFor(() => expect(result.current.status).toBe('blocked'))
    expect(result.current.error?.code).toBe('MANIFEST_LOAD_FAILED')
  })
})
