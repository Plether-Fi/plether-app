import { describe, expect, it } from 'vitest'
import { arbitrum, arbitrumSepolia, mainnet } from 'wagmi/chains'
import { getExplorerTxUrl, getExplorerUserOperationUrl } from './explorer'
import { INSIGHTS_BASE_URL } from './insights'

describe('explorer links', () => {
  it('routes Arbitrum Perps transaction and UserOperation links to Plether Insights', () => {
    const txHash = '{transactionHash}'
    const operationHash = '{userOperationHash}'

    for (const chainId of [arbitrumSepolia.id, arbitrum.id]) {
      const transaction = getExplorerTxUrl(chainId, txHash)
      const operation = getExplorerUserOperationUrl(chainId, operationHash)

      expect(transaction).toBe(`${INSIGHTS_BASE_URL}/tx/${txHash}`)
      expect(operation).toBe(`${INSIGHTS_BASE_URL}/sponsored?op=${operationHash}`)
      expect(new URL(operation).origin).toBe(new URL(transaction).origin)
    }
  })

  it('retains Ethereum L1 mainnet transaction links on Etherscan', () => {
    expect(getExplorerTxUrl(mainnet.id, '0xabc')).toBe('https://etherscan.io/tx/0xabc')
  })
})
