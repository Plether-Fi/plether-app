import { lazyWithRetry as lazy } from '../utils/lazyWithRetry'
import {
  Suspense,
  useCallback,
  useMemo,
  useRef,
  useState,
  type ReactNode,
} from 'react'
import { isAddressEqual } from 'viem'
import { usePublicClient, useWalletClient } from 'wagmi'
import { useWalletActions } from '../wallet/useWalletActions'
import {
  PERPS_ARBITRUM_SEPOLIA,
  PERPS_CHAIN_ID,
  PERPS_RELEASE_IS_DEPLOYED,
} from '../contracts/perpsAddresses'
import { getKernelProfileForChain } from './kernelDeploymentPins'
import {
  WagmiPerpsIdentityProvider,
  type PerpsAccountAddressResolver,
} from './PerpsIdentityProvider'
import { PerpsAaRuntimeProvider } from './runtime'
import type { PerpsAaSmartAccountRuntime } from './runtimeContext'
import { usePerpsIdentity } from './usePerpsIdentity'

const KernelOperationRecovery = lazy(async () => {
  const module = await import('./useKernelAttempts')
  return { default: module.KernelOperationRecovery }
})

function configuredKernelDeployment(): string | undefined {
  if (!PERPS_RELEASE_IS_DEPLOYED) return undefined
  const activeProfile = getKernelProfileForChain(PERPS_CHAIN_ID)
  if (!activeProfile) return undefined
  const value: unknown = import.meta.env.VITE_PERPS_KERNEL_AA_DEPLOYMENT
  if (typeof value === 'string' && value.trim() !== '') return value.trim()
  return activeProfile.deployment
}

function ConnectedPerpsAaRuntime({
  runtime,
  children,
}: {
  runtime: PerpsAaSmartAccountRuntime | undefined
  children: ReactNode
}) {
  const identity = usePerpsIdentity()
  const effectiveRuntime = runtime && (
    identity.status !== 'ready' ||
    identity.chainId !== runtime.chainId ||
    identity.manifest?.smartAccountMode !== 'kernel' ||
    identity.manifest.version !== runtime.manifestVersion ||
    identity.manifest.kernel.profile.deployment !== runtime.kernel.scope.deployment ||
    !identity.ownerAddress ||
    !isAddressEqual(identity.ownerAddress, runtime.ownerAddress) ||
    !identity.accountAddress ||
    !isAddressEqual(identity.accountAddress, runtime.smartAccount.accountAddress)
  ) ? undefined : runtime

  return (
    <PerpsAaRuntimeProvider runtime={effectiveRuntime}>
      <Suspense fallback={null}>
        {PERPS_RELEASE_IS_DEPLOYED && effectiveRuntime ? (
          <KernelOperationRecovery
            scope={effectiveRuntime.kernel.scope}
            isObservationReorged={effectiveRuntime.kernel.isObservationReorged}
            readWalletOutcome={effectiveRuntime.kernel.readWalletOutcome}
            readBundledInclusion={effectiveRuntime.kernel.readBundledInclusion}
          />
        ) : null}
      </Suspense>
      {children}
    </PerpsAaRuntimeProvider>
  )
}

export function PerpsAaProvider({
  children,
  kernelDeployment: kernelDeploymentOverride,
  runtime,
}: {
  children: ReactNode
  kernelDeployment?: string
  runtime?: PerpsAaSmartAccountRuntime
}) {
  const publicClient = usePublicClient()
  const { data: connectedWalletClient } = useWalletClient()
  const wallet = useWalletActions()
  const walletClient = wallet.configured && !wallet.signerReady ? undefined : connectedWalletClient
  const kernelDeployment = kernelDeploymentOverride ?? configuredKernelDeployment()
  const payEthFromWallet = true
  const [resolvedRuntime, setResolvedRuntime] = useState<{
    connectionKey: string
    runtime: PerpsAaSmartAccountRuntime
  }>()
  const runtimeCache = useRef<{
    key: string
    promise: Promise<PerpsAaSmartAccountRuntime>
  } | undefined>(undefined)
  const connectionKey = walletClient && kernelDeployment
    ? [
        publicClient.uid,
        walletClient.uid,
        publicClient.chain.id,
        walletClient.chain.id,
        walletClient.account.address.toLowerCase(),
        kernelDeployment,
      ].join(':')
    : 'wallet-unavailable'

  const getRuntime = useCallback(
    async ({
      ownerAddress,
      chainId,
      manifest,
      signal,
    }: Parameters<PerpsAccountAddressResolver>[0]) => {
      if (runtime) return runtime
      if (!walletClient) {
        throw new Error('The connected wallet client is unavailable')
      }

      const key = [
        chainId,
        ownerAddress.toLowerCase(),
        publicClient.uid,
        walletClient.uid,
        JSON.stringify(manifest.kernel),
        payEthFromWallet,
      ].join(':')
      let cacheEntry = runtimeCache.current
      if (cacheEntry?.key !== key) {
        const promise = import('./kernelRuntime').then(({ createKernelRuntime }) =>
          createKernelRuntime({
            manifest,
            ownerAddress,
            walletClient,
            publicClient,
            payEthFromWallet,
          })
        )
        cacheEntry = {
          key,
          promise,
        }
        runtimeCache.current = cacheEntry
      }
      const runtimePromise = cacheEntry.promise
      let nextRuntime: PerpsAaSmartAccountRuntime
      try {
        nextRuntime = await runtimePromise
      } catch (error) {
        if (runtimeCache.current === cacheEntry) {
          runtimeCache.current = undefined
        }
        throw error
      }
      signal.throwIfAborted()
      return nextRuntime
    },
    [payEthFromWallet, publicClient, runtime, walletClient]
  )

  const effectiveRuntime = runtime ??
    (
      resolvedRuntime?.connectionKey === connectionKey
        ? resolvedRuntime.runtime
        : undefined
    )
  const accountAddressResolver = useMemo<
    PerpsAccountAddressResolver
  >(() => {
    return async ({ ownerAddress, chainId, manifest, signal }) => {
      signal.throwIfAborted()
      const nextRuntime = await getRuntime({
        ownerAddress,
        chainId,
        manifest,
        signal,
      })
      if (
        nextRuntime.chainId !== chainId ||
        nextRuntime.chainId !== manifest.chainId ||
        manifest.chainId !== PERPS_CHAIN_ID ||
        !isAddressEqual(nextRuntime.ownerAddress, ownerAddress) ||
        !isAddressEqual(
          nextRuntime.factoryAddress,
          manifest.smartAccountFactory
        ) ||
        nextRuntime.accountVersion !== manifest.smartAccountVersion ||
        nextRuntime.accountIndex !== manifest.smartAccountIndex ||
        !isAddressEqual(manifest.settlementToken, PERPS_ARBITRUM_SEPOLIA.settlementToken) ||
        !isAddressEqual(
          manifest.marginClearinghouse,
          PERPS_ARBITRUM_SEPOLIA.marginClearinghouse
        ) ||
        !isAddressEqual(
          manifest.cfdEngine,
          PERPS_ARBITRUM_SEPOLIA.cfdEngine
        ) ||
        !isAddressEqual(
          manifest.orderRouter,
          PERPS_ARBITRUM_SEPOLIA.orderRouter
        ) ||
        !isAddressEqual(
          nextRuntime.smartAccount.entryPoint,
          manifest.entryPoint
        )
      ) {
        throw new Error(
          'Smart-account runtime owner, chain, or deployment metadata does not match the reviewed manifest'
        )
      }
      setResolvedRuntime((previous) =>
        previous?.connectionKey === connectionKey && previous.runtime === nextRuntime
          ? previous
          : { connectionKey, runtime: nextRuntime }
      )
      return {
        accountAddress: nextRuntime.smartAccount.accountAddress,
        accountVersion: nextRuntime.accountVersion,
        accountIndex: nextRuntime.accountIndex,
        entryPoint: nextRuntime.smartAccount.entryPoint,
        entryPointVersion: manifest.entryPointVersion,
        factoryAddress: nextRuntime.factoryAddress,
      }
    }
  }, [connectionKey, getRuntime])

  const loadManifest = useMemo(() => kernelDeployment === undefined
    ? undefined
    : async (signal: AbortSignal) => (await import('./kernelManifest')).loadKernelTradingManifest(kernelDeployment, signal), [kernelDeployment])

  return (
    <WagmiPerpsIdentityProvider
      loadManifest={loadManifest}
      kernelDeployment={kernelDeployment}
      accountAddressResolver={accountAddressResolver}
    >
      <ConnectedPerpsAaRuntime runtime={effectiveRuntime}>
        {children}
      </ConnectedPerpsAaRuntime>
    </WagmiPerpsIdentityProvider>
  )
}
