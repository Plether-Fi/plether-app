import { arbitrum, arbitrumSepolia, mainnet, sepolia } from 'wagmi/chains'
import {
  getInsightsSponsoredOperationUrl,
  getInsightsTxUrl,
} from './insights'

function isPerpsArbitrumChain(chainId: number | undefined): boolean {
  return chainId === arbitrumSepolia.id || chainId === arbitrum.id
}

function l1ExplorerBaseUrl(chainId: number | undefined): string {
  return chainId === mainnet.id
    ? 'https://etherscan.io'
    : chainId === sepolia.id
      ? 'https://sepolia.etherscan.io'
      : 'https://sepolia.etherscan.io'
}

export function getExplorerTxUrl(chainId: number | undefined, hash: string): string {
  if (isPerpsArbitrumChain(chainId)) {
    return getInsightsTxUrl(hash)
  }
  return `${l1ExplorerBaseUrl(chainId)}/tx/${hash}`
}

export function getExplorerUserOperationUrl(chainId: number | undefined, hash: string): string {
  if (isPerpsArbitrumChain(chainId)) {
    return getInsightsSponsoredOperationUrl(hash)
  }
  return `${l1ExplorerBaseUrl(chainId)}/op/${hash}`
}
