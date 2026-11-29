import { describe, expect, it, vi } from 'vitest'
import type { Address, Hex } from 'viem'
import type { UserOperationReceipt } from 'viem/account-abstraction'
import { executeSponsoredPerpsAction } from '../execution'
import { kernelSepoliaCanaryPaymaster, kernelSepoliaCanaryProfile } from '../kernelDeploymentPins'
import type { PerpsAaDeploymentManifest } from '../manifest'
import type { PerpsAaSmartAccountRuntime } from '../runtimeContext'

const OWNER = '0x1111111111111111111111111111111111111111' as Address
const ACCOUNT = '0x2222222222222222222222222222222222222222' as Address
const HASH = `0x${'11'.repeat(32)}` as Hex
const TX_HASH = `0x${'22'.repeat(32)}` as Hex

const manifest: PerpsAaDeploymentManifest = {
  version: `perps-aa-kernel-v1:${kernelSepoliaCanaryProfile.deployment}`,
  kernel: {
    version: 1,
    perpsRelease: 'v2.1.0',
    profile: kernelSepoliaCanaryProfile,
    readiness: { sponsored: true, eth: true },
    paymaster: kernelSepoliaCanaryPaymaster?.address ?? null,
    protectionCommitsEnabled: true,
    settlementToken: '0x0000000000000000000000000000000000000001',
    marginClearinghouse: '0x0000000000000000000000000000000000000002',
    cfdEngine: '0x0000000000000000000000000000000000000003',
    orderRouter: '0x0000000000000000000000000000000000000017',
    positionProtectionBook: '0x0000000000000000000000000000000000000019',
  },
  orderInterfaceVersion: 3,
  chainId: 421614,
  entryPoint: kernelSepoliaCanaryProfile.entryPoint,
  entryPointVersion: '0.9',
  smartAccountMode: 'kernel',
  smartAccountVersion: 'kernel-v4-uups',
  smartAccountIndex: '0',
  smartAccountFactory: kernelSepoliaCanaryProfile.factory,
  settlementToken: '0x0000000000000000000000000000000000000001',
  settlementTokenSupportsEip3009: false,
  settlementTokenEip712Name: null,
  settlementTokenEip712Version: null,
  marginClearinghouse: '0x0000000000000000000000000000000000000002',
  cfdEngine: '0x0000000000000000000000000000000000000003',
  orderRouter: '0x0000000000000000000000000000000000000017',
  orderLifecycleBook: '0x0000000000000000000000000000000000000016',
  positionProtectionBook: '0x0000000000000000000000000000000000000019',
  policyEvaluator: '0x0000000000000000000000000000000000000010',
  userOperationExplorerUrlTemplate: 'https://sepolia.arbiscan.io/op/{userOperationHash}',
  transactionExplorerUrlTemplate: 'https://sepolia.arbiscan.io/tx/{transactionHash}',
  testnetFaucet: null,
  sponsorshipEnabled: true,
}

const action = {
  kind: 'place-order' as const,
  account: ACCOUNT,
  calls: [{ to: manifest.orderRouter, value: 0n, data: '0x1234' as Hex }],
}

describe('executeSponsoredPerpsAction', () => {
  it('delegates directly to the Kernel runtime when the manifest version matches', async () => {
    const receipt = { success: true, receipt: { status: 'success', transactionHash: TX_HASH } } as unknown as UserOperationReceipt<'0.9'>
    const execute = vi.fn(async () => ({ userOperationHash: HASH, receipt, transactionHash: TX_HASH }))
    const runtime = {
      chainId: 421614,
      ownerAddress: OWNER,
      factoryAddress: kernelSepoliaCanaryProfile.factory,
      accountVersion: 'kernel-v4-uups',
      accountIndex: '0',
      manifestVersion: manifest.version,
      smartAccount: { accountAddress: ACCOUNT, entryPoint: kernelSepoliaCanaryProfile.entryPoint },
      gasPayment: {
        scope: { chainId: 421614, deployment: kernelSepoliaCanaryProfile.deployment, ownerAddress: OWNER, sender: ACCOUNT },
        readiness: { sponsored: true, eth: true },
        paysEthFromWallet: true,
      },
      kernel: { execute },
    } as unknown as PerpsAaSmartAccountRuntime

    await expect(executeSponsoredPerpsAction({ manifest, ownerAddress: OWNER, action, runtime }))
      .resolves.toEqual({ userOperationHash: HASH, receipt, transactionHash: TX_HASH })
    expect(execute).toHaveBeenCalledOnce()
  })

  it('rejects execution when the runtime manifest version does not match', async () => {
    const execute = vi.fn()
    const runtime = {
      manifestVersion: 'perps-aa-kernel-v1:other-deployment',
      kernel: { execute },
    } as unknown as PerpsAaSmartAccountRuntime

    await expect(executeSponsoredPerpsAction({ manifest, ownerAddress: OWNER, action, runtime }))
      .rejects.toThrow('Kernel Trading Account does not match the reviewed deployment')
    expect(execute).not.toHaveBeenCalled()
  })
})
