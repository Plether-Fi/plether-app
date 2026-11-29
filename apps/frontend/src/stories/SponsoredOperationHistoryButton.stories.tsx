import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useState } from 'react'
import { expect, userEvent, within } from 'storybook/test'
import { SponsoredOperationHistoryButton } from '../components/SponsoredOperationActivity'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from '../perps-aa/kernelDeploymentPins'
import { PerpsAaRuntimeContext, type PerpsAaSmartAccountRuntime } from '../perps-aa/runtimeContext'
import {
  PerpsIdentityContext,
  type PerpsAaDeploymentManifest,
  type PerpsIdentityContextValue,
} from '../perps-aa'

const OWNER_ADDRESS = '0x5a71a4094Ec81165Ada48AA4c27dA48ec27E0d6B'
const ACCOUNT_ADDRESS = '0x9314586D4068C73B23a64d7406Ca8FfEeCc2cBFc'
const CHAIN_ID = 421614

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

const IDENTITY: PerpsIdentityContextValue = {
  status: 'ready',
  ownerAddress: OWNER_ADDRESS,
  accountAddress: ACCOUNT_ADDRESS,
  chainId: CHAIN_ID,
  isAaManifestConfigured: true,
  sponsorshipEnabled: true,
  kernelGasPreferenceScope: {
    chainId: CHAIN_ID,
    deployment: kernelSepoliaCanaryProfile.deployment,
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

const RUNTIME = {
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
      deployment: kernelSepoliaCanaryProfile.deployment,
      ownerAddress: OWNER_ADDRESS,
      sender: ACCOUNT_ADDRESS,
    },
    readiness: { sponsored: true, eth: true },
    paysEthFromWallet: true,
  },
  kernel: {
    scope: {
      deployment: kernelSepoliaCanaryProfile.deployment,
      chainId: CHAIN_ID,
      entryPoint: kernelSepoliaCanaryProfile.entryPoint,
      sender: ACCOUNT_ADDRESS,
    },
  },
} as unknown as PerpsAaSmartAccountRuntime

function StoryFrame() {
  const [queryClient] = useState(() => new QueryClient())
  return (
    <QueryClientProvider client={queryClient}>
      <PerpsIdentityContext value={IDENTITY}>
        <PerpsAaRuntimeContext value={RUNTIME}>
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
  render: () => <StoryFrame />,
}

export default meta

type Story = StoryObj<typeof meta>

export const EmptyActivity: Story = {
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await userEvent.click(
      canvas.getByRole('button', { name: /Open Trading Account activity/i })
    )
    const dialog = within(document.body).getByRole('dialog', {
      name: 'Trading Account activity',
    })
    await expect(within(dialog).getByText('Gas sponsorship')).toBeInTheDocument()
    await expect(within(dialog).getByText('Sponsored by Plether')).toBeInTheDocument()
  },
}
