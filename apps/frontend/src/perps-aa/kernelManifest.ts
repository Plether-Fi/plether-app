import { PERPS_ARBITRUM_SEPOLIA, PERPS_CHAIN_ID, PERPS_RELEASE, PERPS_SETTLEMENT_TOKEN } from '../contracts/perpsAddresses'
import { getExplorerTxUrl, getExplorerUserOperationUrl } from '../utils/explorer'
import { getKernelProfileForChain, getSettlementTokenEip712DomainForChain } from './kernelDeploymentPins'
import { fetchKernelManifest, isKernelGatewayUnavailableError, type KernelManifest } from './kernelRpc'
import { KERNEL_MANIFEST_VERSION_PREFIX, type KernelPerpsAaDeploymentManifest } from './manifest'

/** Build a local compiled manifest for direct Pay-from-wallet operation when
 * the Plether gateway is unreachable. Onchain contract bindings and Kernel
 * bytecode hashes are still verified directly against Arbitrum before use. */
export function buildFallbackKernelManifest(deployment: string): KernelManifest {
  const expectedProfile = getKernelProfileForChain(PERPS_CHAIN_ID)
  const expectedRelease = PERPS_RELEASE.release.version
  if (deployment !== expectedProfile?.deployment || !PERPS_RELEASE.isDeployed || !expectedRelease) {
    throw new Error('No reviewed Kernel deployment is configured')
  }
  return {
    version: 1,
    profile: expectedProfile,
    perpsRelease: expectedRelease,
    settlementToken: PERPS_ARBITRUM_SEPOLIA.settlementToken,
    marginClearinghouse: PERPS_ARBITRUM_SEPOLIA.marginClearinghouse,
    orderRouter: PERPS_ARBITRUM_SEPOLIA.orderRouter,
    cfdEngine: PERPS_ARBITRUM_SEPOLIA.cfdEngine,
    positionProtectionBook: PERPS_ARBITRUM_SEPOLIA.positionProtectionBook,
    protectionCommitsEnabled: false,
    paymaster: null,
    readiness: { eth: false, sponsored: false, wallet: true },
    gatewayUnavailable: true,
  }
}

export async function loadKernelTradingManifest(deployment: string, signal: AbortSignal): Promise<KernelPerpsAaDeploymentManifest> {
  const expectedProfile = getKernelProfileForChain(PERPS_CHAIN_ID)
  if (deployment !== expectedProfile?.deployment || !PERPS_RELEASE.isDeployed) {
    throw new Error('No reviewed Kernel deployment is configured')
  }
  let kernel: KernelManifest
  try {
    kernel = await fetchKernelManifest(signal)
  } catch (error) {
    if (signal.aborted || !isKernelGatewayUnavailableError(error)) {
      throw error
    }
    kernel = buildFallbackKernelManifest(deployment)
  }
  const { profile } = kernel
  if (profile.deployment !== deployment) {
    throw new Error('Kernel gateway does not match the configured deployment')
  }
  const eip712Domain = PERPS_SETTLEMENT_TOKEN.supportsReceiveWithAuthorization
    ? getSettlementTokenEip712DomainForChain(profile.chainId, kernel.settlementToken)
    : undefined
  return {
    version: `${KERNEL_MANIFEST_VERSION_PREFIX}${deployment}`,
    kernel,
    orderInterfaceVersion: 3,
    chainId: profile.chainId,
    entryPoint: profile.entryPoint,
    entryPointVersion: '0.9',
    smartAccountMode: 'kernel',
    smartAccountVersion: 'kernel-v4-uups',
    smartAccountIndex: '0',
    smartAccountFactory: profile.factory,
    settlementToken: kernel.settlementToken,
    settlementTokenSupportsEip3009: eip712Domain !== undefined,
    settlementTokenEip712Name: eip712Domain?.name ?? null,
    settlementTokenEip712Version: eip712Domain?.version ?? null,
    marginClearinghouse: kernel.marginClearinghouse,
    cfdEngine: kernel.cfdEngine,
    orderRouter: kernel.orderRouter,
    orderLifecycleBook: PERPS_ARBITRUM_SEPOLIA.orderLifecycleBook,
    positionProtectionBook: kernel.positionProtectionBook,
    policyEvaluator: PERPS_ARBITRUM_SEPOLIA.policyEvaluator,
    userOperationExplorerUrlTemplate: getExplorerUserOperationUrl(profile.chainId, '{userOperationHash}'),
    transactionExplorerUrlTemplate: getExplorerTxUrl(profile.chainId, '{transactionHash}'),
    testnetFaucet: null,
    sponsorshipEnabled: kernel.readiness.sponsored,
  }
}
