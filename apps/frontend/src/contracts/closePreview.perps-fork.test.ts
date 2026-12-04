import { describe, expect, it } from 'vitest'
import { createPublicClient, http, isAddress, type Address } from 'viem'
import { arbitrumSepolia } from 'viem/chains'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from '../perps-aa/kernelDeploymentPins'
import type { PerpsAaDeploymentManifest } from '../perps-aa/manifest'
import { PERPS_POSITION_PROTECTION_BOOK_ABI, PERPS_PUBLIC_LENS_ABI } from './abis'
import { preparePerpsOrderV3 } from './preparePerpsOrderV3'
import { verifyClosePreviewDeployment } from './verifyPerpsV3Bindings'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_RELEASE_IS_DEPLOYED, PERPS_CLOSE_PREVIEW_ADDRESS } from './perpsAddresses'
import { integrationPrerequisitesAvailable } from '../test/integrationPrerequisites'

const url = process.env.ARB_SEPOLIA_RPC_URL ?? process.env.ARBITRUM_SEPOLIA_RPC_URL
const account = process.env.PERPS_INTEGRATION_ACCOUNT as Address | undefined
const size = process.env.PERPS_INTEGRATION_CLOSE_SIZE
const manifest: PerpsAaDeploymentManifest | undefined = PERPS_RELEASE_IS_DEPLOYED ? {
  version: `perps-aa-kernel-v1:${kernelSepoliaCanaryProfile.deployment}`,
  kernel: {
    version: 1,
    profile: kernelSepoliaCanaryProfile,
    readiness: { sponsored: true, eth: true },
    paymaster: kernelSepoliaCanaryPaymaster?.address ?? null,
    protectionCommitsEnabled: true,
    settlementToken: PERPS_ARBITRUM_SEPOLIA.settlementToken,
    marginClearinghouse: PERPS_ARBITRUM_SEPOLIA.marginClearinghouse,
    cfdEngine: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
    orderRouter: PERPS_ARBITRUM_SEPOLIA.orderRouter,
    positionProtectionBook: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
  },
  orderInterfaceVersion: 3,
  chainId: 421614,
  entryPoint: kernelSepoliaCanaryProfile.entryPoint,
  entryPointVersion: '0.9',
  smartAccountMode: 'kernel',
  smartAccountVersion: 'kernel-v4-uups',
  smartAccountIndex: '0',
  smartAccountFactory: kernelSepoliaCanaryProfile.factory,
  settlementToken: PERPS_ARBITRUM_SEPOLIA.settlementToken,
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null,
  settlementTokenEip712Version: null,
  marginClearinghouse: PERPS_ARBITRUM_SEPOLIA.marginClearinghouse,
  cfdEngine: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
  orderRouter: PERPS_ARBITRUM_SEPOLIA.orderRouter,
  orderLifecycleBook: PERPS_ARBITRUM_SEPOLIA.orderLifecycleBook,
  positionProtectionBook: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
  policyEvaluator: PERPS_ARBITRUM_SEPOLIA.policyEvaluator,
  userOperationExplorerUrlTemplate: 'https://sepolia.arbiscan.io/op/{userOperationHash}',
  transactionExplorerUrlTemplate: 'https://sepolia.arbiscan.io/tx/{transactionHash}',
  testnetFaucet: null,
  sponsorshipEnabled: true,
} : undefined
const configured = integrationPrerequisitesAvailable('PERPS_FORK_REQUIRED', 'Close-preview fork integration', [
  { available: Boolean(url), requirement: 'ARB_SEPOLIA_RPC_URL or ARBITRUM_SEPOLIA_RPC_URL' },
  { available: Boolean(manifest), requirement: 'the current deployed canonical release and matching manifest' },
  { available: Boolean(account && isAddress(account)), requirement: 'an explicit valid PERPS_INTEGRATION_ACCOUNT' },
  { available: Boolean(size && /^[1-9]\d*$/.test(size)), requirement: 'a positive integer PERPS_INTEGRATION_CLOSE_SIZE' },
])

// Read-only current-release check. Prepared configuration has no chain target;
// historical samples require their matching archived consumer and ABI.
describe.skipIf(!configured)('deployed close-preview frontend compatibility', () => {
  it('verifies the current lens and reviews an explicitly supplied close', async () => {
    if (!url || !account || !size || !manifest) throw new Error('Current deployment inputs are required')
    const client = createPublicClient({ chain: arbitrumSepolia, transport: http(url) })
    const block = await client.getBlock({ blockTag: 'latest' })
    await expect(verifyClosePreviewDeployment(client, manifest, block.number)).resolves.toBe(PERPS_CLOSE_PREVIEW_ADDRESS)
    const [position, activeProtectionId] = await Promise.all([
      client.readContract({
        address: PERPS_ARBITRUM_SEPOLIA.perpsPublicLens,
        abi: PERPS_PUBLIC_LENS_ABI,
        functionName: 'getPosition',
        args: [account],
        blockNumber: block.number,
      }),
      client.readContract({
        address: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
        abi: PERPS_POSITION_PROTECTION_BOOK_ABI,
        functionName: 'activePositionProtectionId',
        args: [account],
        blockNumber: block.number,
      }),
    ])
    const side = Number(position.side)
    const prepared = await preparePerpsOrderV3(client, manifest, {
      account, direction: side === 1 ? 'short' : 'long', side, isClose: true,
      sizeDelta: BigInt(size), marginDelta: 0n,
      slippagePercent: 0.1, selectedMaxLeverageBps: 0,
    })
    expect(prepared.account).toBe(account)
    expect(prepared.executionBountyAssets).toBe(0n)
    expect(prepared.request.isClose).toBe(true)
    if (activeProtectionId > 0n) {
      expect(prepared.cancelPositionProtection?.protectionId).toBe(activeProtectionId)
    }
  })
})
