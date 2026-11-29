import type {
  PerpsActionPlan,
  SponsoredExecutionStatus,
} from '@plether-fi/perps-aa-client'
import type { Address, Hex } from 'viem'
import type { UserOperationReceipt } from 'viem/account-abstraction'
import type { PersistedPerpsOrderRequestV3 } from '../contracts/perpsOrderV3'
import type { PersistedProtectionIntent } from '../contracts/positionProtection'
import type { KernelActionQuote } from './kernelRuntime'
import type { PerpsAaDeploymentManifest } from './manifest'
import type { PerpsAaSmartAccountRuntime } from './runtimeContext'

export interface ExecuteSponsoredPerpsActionInput {
  manifest: PerpsAaDeploymentManifest
  ownerAddress: Address
  action: PerpsActionPlan
  runtime: PerpsAaSmartAccountRuntime
  authorizationTokenToClearOnConfirmation?: Address
  authorizationNonceToClearOnConfirmation?: Hex
  orderRequestV3?: PersistedPerpsOrderRequestV3
  protectionIntent?: PersistedProtectionIntent
  kernelQuote?: KernelActionQuote
  onStatus?: (status: SponsoredExecutionStatus) => void
  onIncluded?: (result: ExecuteSponsoredPerpsActionResult) => void
}

export interface ExecuteSponsoredPerpsActionResult {
  userOperationHash: Hex
  receipt: UserOperationReceipt<'0.9'>
  transactionHash: Hex
}

export async function executeSponsoredPerpsAction(
  input: ExecuteSponsoredPerpsActionInput
): Promise<ExecuteSponsoredPerpsActionResult> {
  if (input.manifest.version !== input.runtime.manifestVersion) {
    throw new Error('The Kernel Trading Account does not match the reviewed deployment')
  }
  return input.runtime.kernel.execute(input)
}
