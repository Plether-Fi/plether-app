import { describe, expect, it } from 'vitest'
import { hashDomain } from 'viem'
import {
  getSettlementTokenEip712DomainForChain,
  kernelMainnetSettlementTokenEip712Domain,
} from '../kernelDeploymentPins'

const ARBITRUM_ONE_USDG = '0x004B506865409877C9fA29bfb1ebA929984B9bbC' as const
const ONCHAIN_USDG_DOMAIN_SEPARATOR =
  '0x7391a9981c0db2d0877a1675128126c7c69badfeb3a80f6d1e194720ce92aefa' as const

describe('Kernel settlement token EIP-712 domain pins', () => {
  it('matches the onchain Arbitrum One USDG DOMAIN_SEPARATOR', () => {
    const domain = getSettlementTokenEip712DomainForChain(42161, ARBITRUM_ONE_USDG)
    expect(domain).toEqual(kernelMainnetSettlementTokenEip712Domain)
    expect(domain).toMatchObject({
      chainId: 42161,
      name: 'Global Dollar',
      version: '1',
    })

    const computed = hashDomain({
      domain: {
        name: domain!.name,
        version: domain!.version,
        chainId: domain!.chainId,
        verifyingContract: ARBITRUM_ONE_USDG,
      },
      types: {
        EIP712Domain: [
          { name: 'name', type: 'string' },
          { name: 'version', type: 'string' },
          { name: 'chainId', type: 'uint256' },
          { name: 'verifyingContract', type: 'address' },
        ],
      },
    })
    expect(computed).toBe(ONCHAIN_USDG_DOMAIN_SEPARATOR)
  })

  it('returns undefined on Sepolia and for unpinned token addresses', () => {
    expect(getSettlementTokenEip712DomainForChain(421614, ARBITRUM_ONE_USDG)).toBeUndefined()
    expect(
      getSettlementTokenEip712DomainForChain(42161, '0x0000000000000000000000000000000000000001'),
    ).toBeUndefined()
  })
})
