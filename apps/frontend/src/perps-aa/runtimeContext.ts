import { createContext, use } from 'react'
import type { Address } from 'viem'
import type { GasPaymentPreferenceScope } from './gasPaymentPreference'
import type { KernelRuntime } from './kernelRuntime'
import type { ReviewedActionStateInput } from './reviewedActionState'

export interface KernelSmartAccountIdentity {
  accountAddress: Address
  entryPoint: Address
}

export interface KernelPerpsAaSmartAccountRuntime {
  readReviewedActionState?(input: ReviewedActionStateInput): Promise<string>
  chainId: number
  ownerAddress: Address
  factoryAddress: Address
  accountVersion: string
  accountIndex: string
  manifestVersion?: string
  walletFamily?: string
  walletVersion?: string
  smartAccount: KernelSmartAccountIdentity
  kernel: KernelRuntime
  gasPayment: {
    scope: GasPaymentPreferenceScope & { sender: Address }
    readiness: { sponsored: boolean; eth: boolean; wallet?: boolean }
    paysEthFromWallet?: boolean
    gatewayUnavailable?: boolean
  }
}

export type PerpsAaSmartAccountRuntime = KernelPerpsAaSmartAccountRuntime

export const PerpsAaRuntimeContext = createContext<
  PerpsAaSmartAccountRuntime | undefined
>(undefined)

export function usePerpsAaRuntime(): PerpsAaSmartAccountRuntime | undefined {
  return use(PerpsAaRuntimeContext)
}
