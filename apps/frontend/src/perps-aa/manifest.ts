import type { Address } from 'viem'
import type { KernelManifest } from './kernelRpc'

export const KERNEL_DEPLOYMENT_PATTERN = /^[a-z0-9._-]{1,96}$/
export const KERNEL_MANIFEST_VERSION_PREFIX = 'perps-aa-kernel-v1:'
export type PerpsSmartAccountMode = 'kernel'
export type PerpsEntryPointVersion = '0.9'
export type PerpsSmartAccountVersion = 'kernel-v4-uups'

export interface KernelPerpsAaDeploymentManifest {
  version: `${typeof KERNEL_MANIFEST_VERSION_PREFIX}${string}`
  kernel: KernelManifest
  orderInterfaceVersion: 3
  chainId: number
  entryPoint: Address
  entryPointVersion: PerpsEntryPointVersion
  smartAccountMode: PerpsSmartAccountMode
  smartAccountVersion: PerpsSmartAccountVersion
  smartAccountIndex: string
  smartAccountFactory: Address
  settlementToken: Address
  settlementTokenSupportsEip3009: boolean
  settlementTokenEip712Name: string | null
  settlementTokenEip712Version: string | null
  marginClearinghouse: Address
  cfdEngine: Address
  orderRouter: Address
  orderLifecycleBook: Address
  positionProtectionBook: Address
  policyEvaluator: Address
  userOperationExplorerUrlTemplate: string
  transactionExplorerUrlTemplate: string
  testnetFaucet: string | null
  sponsorshipEnabled: boolean
}

export type PerpsAaDeploymentManifest = KernelPerpsAaDeploymentManifest
