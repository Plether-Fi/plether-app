import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { createStore, set } from 'idb-keyval'
import { useEffect, useState } from 'react'
import { expect, userEvent, within } from 'storybook/test'
import { parseEther, zeroAddress, type Address, type Hex } from 'viem'
import { SponsoredOperationHistoryButton } from '../components/SponsoredOperationActivity'
import {
  PerpsIdentityContext,
  type PerpsAaDeploymentManifest,
  type PerpsIdentityContextValue,
} from '../perps-aa'
import {
  kernelSepoliaCanaryPaymaster,
  kernelSepoliaCanaryProfile,
} from '../perps-aa/kernelDeploymentPins'
import {
  kernelAttemptScopeKey,
  type KernelOperationAttempt,
} from '../perps-aa/kernelOperationJournal'
import {
  PerpsAaRuntimeContext,
  type PerpsAaSmartAccountRuntime,
} from '../perps-aa/runtimeContext'

const OWNER_ADDRESS = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B' as Address
const ACCOUNT_ADDRESS = '0x9314586D4068C73B23a64d7406Ca8FfEeCc2cBFc' as Address
const CHAIN_ID = 421614
const STORY_JOURNAL = createStore('plether-perps-kernel-operations', 'attempts')

const MANIFEST: PerpsAaDeploymentManifest = {
  version: `perps-aa-kernel-v1:${kernelSepoliaCanaryProfile.deployment}`,
  kernel: {
    version: 1,
    perpsRelease: 'v2.1.0',
    profile: kernelSepoliaCanaryProfile,
    readiness: { sponsored: true, eth: true },
    paymaster: kernelSepoliaCanaryPaymaster?.address ?? null,
    protectionCommitsEnabled: true,
    settlementToken: '0x4b44312d1f94d3d79a36a875691d768dd6c0575f',
    marginClearinghouse: '0xe91f82bd0e1a3ebc78ee0d7c9c745029c2d324c7',
    cfdEngine: '0x55e5d20ebc41234584fe0ba3c6ddcf71b3cbb2cb',
    orderRouter: '0x9b9ddc783780a14e4930dbbcd94d6356a82725e8',
    positionProtectionBook: '0xa7e2132ff262ac97cdeaeeb158f0ee5c8c30e312',
  },
  orderInterfaceVersion: 3,
  chainId: CHAIN_ID,
  entryPoint: kernelSepoliaCanaryProfile.entryPoint,
  entryPointVersion: '0.9',
  smartAccountMode: 'kernel',
  smartAccountVersion: 'kernel-v4-uups',
  smartAccountIndex: '0',
  smartAccountFactory: kernelSepoliaCanaryProfile.factory,
  settlementToken: '0x4b44312d1f94d3d79a36a875691d768dd6c0575f',
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null,
  settlementTokenEip712Version: null,
  marginClearinghouse: '0xe91f82bd0e1a3ebc78ee0d7c9c745029c2d324c7',
  cfdEngine: '0x55e5d20ebc41234584fe0ba3c6ddcf71b3cbb2cb',
  orderRouter: '0x9b9ddc783780a14e4930dbbcd94d6356a82725e8',
  orderLifecycleBook: '0x519f57a34fb440c42bfd2d8328d2f80349af3872',
  policyEvaluator: '0xf550cada6b7d477b23069c8b4f254d19088f28c8',
  positionProtectionBook: '0xa7e2132ff262ac97cdeaeeb158f0ee5c8c30e312',
  userOperationExplorerUrlTemplate:
    'https://arbitrum-sepolia.blockscout.com/op/{userOperationHash}',
  transactionExplorerUrlTemplate:
    'https://arbitrum-sepolia.blockscout.com/tx/{transactionHash}',
  testnetFaucet: null,
  sponsorshipEnabled: true,
}

function buildStoryScope(deployment: string) {
  return {
    deployment,
    chainId: CHAIN_ID,
    entryPoint: kernelSepoliaCanaryProfile.entryPoint,
    sender: ACCOUNT_ADDRESS,
  }
}

function buildStoryAttempt(
  deployment: string,
  overrides: {
    action: KernelOperationAttempt['action']
    phase: KernelOperationAttempt['phase']
    mode: 'sponsored' | 'eth'
    nonce: bigint
    userOperationHash: Hex
    createdAtOffsetMs: number
    txHash?: Hex
    success?: boolean
    actualGasCost?: bigint
  },
): KernelOperationAttempt {
  const scope = buildStoryScope(deployment)
  const timestamp = Date.now() - overrides.createdAtOffsetMs
  return {
    version: 1,
    scope,
    ownerAddress: OWNER_ADDRESS,
    action: overrides.action,
    phase: overrides.phase,
    nonceKey: 0n,
    expectedPaymaster:
      overrides.mode === 'sponsored'
        ? (kernelSepoliaCanaryPaymaster?.address ?? zeroAddress)
        : zeroAddress,
    signature: `0x${'ab'.repeat(65)}` as Hex,
    createdAt: timestamp,
    updatedAt: timestamp,
    prepared: {
      version: 1,
      preparationId: `0x${'11'.repeat(32)}` as Hex,
      mode: overrides.mode,
      entryPoint: scope.entryPoint,
      operation: {
        sender: ACCOUNT_ADDRESS,
        nonce: overrides.nonce,
        callData: '0x1234',
        signature: '0x',
        callGasLimit: 180_000n,
        verificationGasLimit: 120_000n,
        preVerificationGas: 60_000n,
        maxFeePerGas: 100_000_000n,
        maxPriorityFeePerGas: 0n,
      },
      userOperationHash: overrides.userOperationHash,
      maxNetworkGasWei: parseEther('0.0005'),
      expiresAt: Math.floor(Date.now() / 1000) + 300,
      recoveryToken: 'storybook-token',
    },
    receipt: overrides.txHash
      ? ({
          userOpHash: overrides.userOperationHash,
          sender: ACCOUNT_ADDRESS,
          nonce: overrides.nonce,
          success: overrides.success ?? true,
          actualGasCost: overrides.actualGasCost ?? parseEther('0.000091'),
          actualGasUsed: 120_000n,
          logs: [],
          receipt: {
            transactionHash: overrides.txHash,
            blockHash: `0x${'ef'.repeat(32)}` as Hex,
            blockNumber: 334_269_684n,
            status: 'success',
          },
        } as unknown as KernelOperationAttempt['receipt'])
      : undefined,
  } as KernelOperationAttempt
}

interface StoryFrameProps {
  deployment: string
  sponsoredReady?: boolean
  ethReady?: boolean
  paysEthFromWallet?: boolean
  accountEth?: bigint
  entrypointEth?: bigint
  marginUsdg?: bigint
  attempts?: KernelOperationAttempt[]
}

function StoryFrame({
  deployment,
  sponsoredReady = true,
  ethReady = true,
  paysEthFromWallet = false,
  accountEth = parseEther('0.0145'),
  entrypointEth = parseEther('0.002'),
  marginUsdg = 12_450_000_000n,
  attempts = [],
}: StoryFrameProps) {
  const [seeded, setSeeded] = useState(false)
  const [queryClient] = useState(() => {
    const qc = new QueryClient({
      defaultOptions: {
        queries: {
          enabled: false,
          retry: false,
          staleTime: Infinity,
          refetchInterval: false,
        },
      },
    })
    qc.setQueryData(['kernel-eth-funding', deployment, CHAIN_ID, ACCOUNT_ADDRESS], {
      address: ACCOUNT_ADDRESS,
      account: accountEth,
      entrypoint: entrypointEth,
      margin: marginUsdg,
    })
    return qc
  })

  useEffect(() => {
    let active = true
    const scope = buildStoryScope(deployment)
    void set(kernelAttemptScopeKey(scope), attempts, STORY_JOURNAL).finally(() => {
      if (active) setSeeded(true)
    })
    return () => {
      active = false
    }
  }, [attempts, deployment])

  const identity: PerpsIdentityContextValue = {
    status: 'ready',
    ownerAddress: OWNER_ADDRESS,
    accountAddress: ACCOUNT_ADDRESS,
    chainId: CHAIN_ID,
    isAaManifestConfigured: true,
    sponsorshipEnabled: sponsoredReady,
    kernelGasPreferenceScope: {
      chainId: CHAIN_ID,
      deployment,
      ownerAddress: OWNER_ADDRESS,
      sender: ACCOUNT_ADDRESS,
    },
    manifest: MANIFEST,
    identity: {
      schemaVersion: 2,
      chainId: CHAIN_ID,
      ownerAddress: OWNER_ADDRESS,
      accountAddress: ACCOUNT_ADDRESS,
      accountMode: 'kernel',
      entryPoint: kernelSepoliaCanaryProfile.entryPoint,
      entryPointVersion: '0.9',
      factoryAddress: kernelSepoliaCanaryProfile.factory,
      accountVersion: 'kernel-v4-uups',
      accountIndex: '0',
      manifestVersion: MANIFEST.version,
    },
    proposedIdentity: null,
    changedIdentityFields: [],
    error: null,
    confirmIdentityAfterContinuityCheck: () => false,
    reloadIdentity: () => undefined,
  }

  const runtime = {
    chainId: CHAIN_ID,
    ownerAddress: OWNER_ADDRESS,
    factoryAddress: kernelSepoliaCanaryProfile.factory,
    accountVersion: 'kernel-v4-uups',
    accountIndex: '0',
    manifestVersion: MANIFEST.version,
    smartAccount: {
      accountAddress: ACCOUNT_ADDRESS,
      entryPoint: kernelSepoliaCanaryProfile.entryPoint,
    },
    gasPayment: {
      scope: {
        chainId: CHAIN_ID,
        deployment,
        ownerAddress: OWNER_ADDRESS,
        sender: ACCOUNT_ADDRESS,
      },
      readiness: { sponsored: sponsoredReady, eth: ethReady },
      paysEthFromWallet,
    },
    kernel: {
      scope: buildStoryScope(deployment),
    },
  } as unknown as PerpsAaSmartAccountRuntime

  if (!seeded) return null

  return (
    <QueryClientProvider client={queryClient}>
      <PerpsIdentityContext value={identity}>
        <PerpsAaRuntimeContext value={runtime}>
          <div className="flex min-h-32 items-center justify-end bg-app-bg p-6">
            <SponsoredOperationHistoryButton />
          </div>
        </PerpsAaRuntimeContext>
      </PerpsIdentityContext>
    </QueryClientProvider>
  )
}

const meta: Meta<typeof SponsoredOperationHistoryButton> = {
  title: 'Perps/SponsoredOperationHistoryButton',
  component: SponsoredOperationHistoryButton,
  parameters: {
    layout: 'fullscreen',
  },
}

export default meta

type Story = StoryObj<typeof meta>

export const EmptyActivity: Story = {
  render: () => (
    <StoryFrame deployment="storybook-empty-activity" paysEthFromWallet />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(
      await canvas.findByRole('button', { name: /Open Trading Account activity/i }),
    )
    const dialog = within(document.body).getByRole('dialog', {
      name: 'Trading Account activity',
    })
    await expect(within(dialog).getByText('Gas sponsorship')).toBeInTheDocument()
    await expect(within(dialog).getByText('Sponsored by Plether')).toBeInTheDocument()
    await expect(
      within(dialog).getByRole('link', {
        name: 'Open Trading Account Kernel v4 inspector on Plether Insights',
      }),
    ).toBeInTheDocument()
  },
}

const MIXED_DEPLOYMENT = 'storybook-active-operations'
const MIXED_ATTEMPTS: KernelOperationAttempt[] = [
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'place-order',
    phase: 'signed',
    mode: 'sponsored',
    nonce: 37n,
    userOperationHash: `0x${'9a'.repeat(32)}` as Hex,
    createdAtOffsetMs: 45_000,
  }),
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'deposit',
    phase: 'submitted',
    mode: 'sponsored',
    nonce: 36n,
    userOperationHash: `0x${'8b'.repeat(32)}` as Hex,
    createdAtOffsetMs: 90_000,
  }),
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'place-protected-order',
    phase: 'included',
    mode: 'sponsored',
    nonce: 35n,
    userOperationHash: `0x${'4f'.repeat(32)}` as Hex,
    txHash: `0x${'b7'.repeat(32)}` as Hex,
    success: true,
    actualGasCost: parseEther('0.000089'),
    createdAtOffsetMs: 420_000,
  }),
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'add-margin',
    phase: 'included',
    mode: 'eth',
    nonce: 34n,
    userOperationHash: `0x${'2c'.repeat(32)}` as Hex,
    txHash: `0x${'81'.repeat(32)}` as Hex,
    success: true,
    actualGasCost: parseEther('0.00012'),
    createdAtOffsetMs: 1_800_000,
  }),
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'place-order',
    phase: 'included',
    mode: 'sponsored',
    nonce: 33n,
    userOperationHash: `0x${'f0'.repeat(32)}` as Hex,
    txHash: `0x${'09'.repeat(32)}` as Hex,
    success: false,
    actualGasCost: parseEther('0.000074'),
    createdAtOffsetMs: 3_600_000,
  }),
  buildStoryAttempt(MIXED_DEPLOYMENT, {
    action: 'withdraw',
    phase: 'sponsorship_expired',
    mode: 'sponsored',
    nonce: 32n,
    userOperationHash: `0x${'7e'.repeat(32)}` as Hex,
    createdAtOffsetMs: 5_400_000,
  }),
]

export const ActiveAndRecentOperations: Story = {
  render: () => (
    <StoryFrame
      deployment={MIXED_DEPLOYMENT}
      attempts={MIXED_ATTEMPTS}
    />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(
      await canvas.findByRole('button', {
        name: /Open Trading Account activity\. 1 action needs attention/i,
      }),
    )
    const dialog = within(document.body).getByRole('dialog', {
      name: 'Trading Account activity',
    })
    await expect(
      await within(dialog).findByRole('region', { name: 'Needs attention' }),
    ).toBeInTheDocument()
    await expect(within(dialog).getByRole('region', { name: 'In progress' })).toBeInTheDocument()
    await expect(within(dialog).getByRole('region', { name: 'Recent activity' })).toBeInTheDocument()
  },
}

export const SponsorshipPausedWithEthFunding: Story = {
  render: () => (
    <StoryFrame
      deployment="storybook-sponsorship-paused"
      sponsoredReady={false}
      ethReady
      paysEthFromWallet={false}
      accountEth={parseEther('0.025')}
      entrypointEth={parseEther('0.005')}
      marginUsdg={4_850_000_000n}
    />
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(
      await canvas.findByRole('button', { name: /Open Trading Account activity/i }),
    )
    const dialog = within(document.body).getByRole('dialog', {
      name: 'Trading Account activity',
    })
    await expect(within(dialog).getByText('Sponsorship is currently unavailable.')).toBeInTheDocument()
    await expect(within(dialog).getByText('ETH for gas')).toBeInTheDocument()
  },
}
