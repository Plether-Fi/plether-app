import type { Address, Hex } from 'viem'
import type { KernelDeploymentProfile } from './kernelRpc'

// Shared contracts retain the Arbitrum Sepolia runtime hashes attested at safe
// block 331404971. This profile authorizes direct factory deployment only.
export const kernelSepoliaCanaryProfile = Object.freeze({
  deployment: 'kernel-sepolia-direct-v1',
  chainId: 421614,
  entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009',
  entryPointVersion: '0.9',
  entryPointCodeHash: '0x66104e61203e3b9cf29303ececd9367b6329f6caa2bb063361ea75b7b92a7678',
  factory: '0xa299a4efee7bbfb2ea5668b30218c45fff78356c',
  factoryCodeHash: '0x0813fbfc2432a3ea3f7c06a1ac6a7a118faba748ab602aa711f567f212958426',
  implementation: '0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2',
  implementationCodeHash: '0x0cf809e8e95a40ca07da3762911609871facd76a6d717e5a95b813ba03e6e5c0',
  validator: '0x439cde78158d8d5249395e40467b44182d57e4ec',
  validatorCodeHash: '0x9ceb47b953e8d105f632c46394c66b9a4498cbea889fd45feab855feed4608fe',
  accountCodeHash: '0xaaa52c8cc8a0e3fd27ce756cc6b4e70c51423e9b597b11f32d3e49f8b1fc890d',
  accountVersion: 'kernel-v4-uups',
  accountIndex: 0,
} as const satisfies KernelDeploymentProfile)

// Direct-factory paymaster confirmed by both RPCs at safe block 331475162.
export const kernelSepoliaCanaryPaymaster: Readonly<{ address: Address; codeHash: Hex }> | undefined = Object.freeze({
  address: '0x9ff288e30489c4e29b13d6ba960612b5d6db8d50',
  codeHash: '0x0ff0bb843a663a4a22dbcc64b2efda8654eca777298d867a812db9073cd8c115',
})

// Arbitrum One (42161) Kernel v4 direct-factory pins attested identically
// across independent Arbitrum One RPCs (arb1.arbitrum.io and Alchemy).
export const kernelMainnetProfile: KernelDeploymentProfile = Object.freeze({
  deployment: 'kernel-mainnet-direct-v1',
  chainId: 42161,
  entryPoint: '0x433709009b8330fda32311df1c2afa402ed8d009',
  entryPointVersion: '0.9',
  entryPointCodeHash: '0x366bdda453c3f5701b236ddf48347220c1ea6404a7f01861d79a30d25bb6eb74',
  factory: '0xa299a4efee7bbfb2ea5668b30218c45fff78356c',
  factoryCodeHash: '0x0813fbfc2432a3ea3f7c06a1ac6a7a118faba748ab602aa711f567f212958426',
  implementation: '0xc842fe2ac44046ae3cef033a16c67a9bc287cbd2',
  implementationCodeHash: '0x737c9e5a1dad75884b0356764e4ef77d1c025d704a9cc755d4c72b54a0608a8e',
  validator: '0x439cde78158d8d5249395e40467b44182d57e4ec',
  validatorCodeHash: '0x9ceb47b953e8d105f632c46394c66b9a4498cbea889fd45feab855feed4608fe',
  accountCodeHash: '0xaaa52c8cc8a0e3fd27ce756cc6b4e70c51423e9b597b11f32d3e49f8b1fc890d',
  accountVersion: 'kernel-v4-uups',
  accountIndex: 0,
} as const satisfies KernelDeploymentProfile)
// Direct-factory paymaster confirmed by independent Arbitrum One RPCs at block 531641958.
export const kernelMainnetPaymaster: Readonly<{ address: Address; codeHash: Hex }> | undefined = Object.freeze({
  address: '0x9eef397e778812e2aec79170605efcca40b5e4b5',
  codeHash: '0x209523e4314d6a23916d4938ab7d2701c3f17153d90d59793d9126af40765e65',
})

export interface SettlementTokenEip712DomainPin {
  readonly chainId: 421614 | 42161
  readonly token: Address
  readonly name: string
  readonly version: string
}

// Verified onchain against Arbitrum One Global Dollar (USDG) DOMAIN_SEPARATOR()
// 0x7391a9981c0db2d0877a1675128126c7c69badfeb3a80f6d1e194720ce92aefa and
// RECEIVE_WITH_AUTHORIZATION_TYPEHASH()
// 0xd099cc98ef71107a616c4f0f941f04c322d8e254fe26b3c6668db87aae413de8.
export const kernelMainnetSettlementTokenEip712Domain: SettlementTokenEip712DomainPin = Object.freeze({
  chainId: 42161,
  token: '0x004b506865409877c9fa29bfb1eba929984b9bbc',
  name: 'Global Dollar',
  version: '1',
})

export function getKernelProfileForChain(chainId: 421614 | 42161): KernelDeploymentProfile | undefined {
  return chainId === 421614 ? kernelSepoliaCanaryProfile : kernelMainnetProfile
}

export function getKernelPaymasterForChain(chainId: 421614 | 42161): Readonly<{ address: Address; codeHash: Hex }> | undefined {
  return chainId === 421614 ? kernelSepoliaCanaryPaymaster : kernelMainnetPaymaster
}

export function getSettlementTokenEip712DomainForChain(
  chainId: 421614 | 42161,
  settlementToken: Address,
): SettlementTokenEip712DomainPin | undefined {
  if (
    chainId === kernelMainnetSettlementTokenEip712Domain.chainId &&
    settlementToken.toLowerCase() === kernelMainnetSettlementTokenEip712Domain.token
  ) {
    return kernelMainnetSettlementTokenEip712Domain
  }
  return undefined
}
