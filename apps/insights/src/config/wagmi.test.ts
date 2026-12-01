import { describe, expect, it } from 'vitest'
import { resolveInsightsChain } from './wagmi'

describe('Insights wagmi chain resolution', () => {
  it('resolves Arbitrum One (42161) with default or overridden RPC', () => {
    const defaultMainnet = resolveInsightsChain(42161)
    expect(defaultMainnet.chain.id).toBe(42161)
    expect(defaultMainnet.rpcUrl).toBe('https://arb1.arbitrum.io/rpc')

    const customMainnet = resolveInsightsChain(42161, {
      arbitrumOneRpcUrl: 'https://rpc.example.com/arb1',
    })
    expect(customMainnet.chain.id).toBe(42161)
    expect(customMainnet.rpcUrl).toBe('https://rpc.example.com/arb1')
  })

  it('resolves Arbitrum Sepolia (421614) with default or overridden RPC', () => {
    const defaultSepolia = resolveInsightsChain(421614)
    expect(defaultSepolia.chain.id).toBe(421614)
    expect(defaultSepolia.rpcUrl).toBe('https://sepolia-rollup.arbitrum.io/rpc')

    const customSepolia = resolveInsightsChain(421614, {
      arbitrumSepoliaRpcUrl: 'https://rpc.example.com/arb-sepolia',
    })
    expect(customSepolia.chain.id).toBe(421614)
    expect(customSepolia.rpcUrl).toBe('https://rpc.example.com/arb-sepolia')
  })
})
