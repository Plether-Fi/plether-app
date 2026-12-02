import { describe, expect, it } from 'vitest'
import { encodeErrorResult, encodeFunctionData } from 'viem'
import { loadContractAbiBundle } from '../contracts/registry'
import { decodeTraceTree } from './traceDecode'

describe('decodeTraceTree', () => {
  it('decodes function inputs, contract labels, and CfdOrderPolicyEvaluator revert arguments', async () => {
    const bundle = await loadContractAbiBundle()
    const evaluatorAbi = bundle.contracts.cfdOrderPolicyEvaluator.abi
    const slippageData = encodeErrorResult({
      abi: evaluatorAbi,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_750_000n],
    })
    const approveData = encodeFunctionData({
      abi: bundle.contracts.settlementToken.abi,
      functionName: 'approve',
      args: ['0x1111111111111111111111111111111111111111', 5_000_000n],
    })

    const knownAddresses = new Map([
      ['0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa', { label: 'USDG', contractKey: 'settlementToken' }],
      ['0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb', { label: 'CfdOrderPolicyEvaluator', contractKey: 'cfdOrderPolicyEvaluator' }],
    ])

    const { root, revertPath } = decodeTraceTree(
      {
        type: 'CALL',
        from: '0x6e57819f6c3a4357b22d2d757e7b58ab54a26128',
        to: '0x433709009b8330fda32311df1c2afa402ed8d009',
        value: '0x0',
        gas: '0x60000',
        gasUsed: '0x21000',
        input: '0x765e827f',
        output: null,
        error: null,
        revertReason: null,
        contractError: null,
        revertSelector: null,
        revertMessage: null,
        calls: [
          {
            type: 'CALL',
            from: '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6',
            to: '0xaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa',
            value: '0x0',
            gas: '0x20000',
            gasUsed: '0x7000',
            input: approveData,
            output: '0x0000000000000000000000000000000000000000000000000000000000000001',
            error: null,
            revertReason: null,
            contractError: null,
            revertSelector: null,
            revertMessage: null,
            calls: [],
          },
          {
            type: 'STATICCALL',
            from: '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6',
            to: '0xbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb',
            value: null,
            gas: '0x15000',
            gasUsed: '0x4200',
            input: '0x12345678',
            output: slippageData,
            error: 'execution reverted',
            revertReason: null,
            contractError: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
            revertSelector: slippageData.slice(0, 10),
            revertMessage: "Max slippage is too tight against the protocol's on-chain mark price.",
            calls: [],
          },
        ],
      },
      {
        abiBundle: bundle,
        knownAddresses,
        tradingAccountAddress: '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6',
      },
    )

    expect(root.toLabel).toBe('EntryPoint v0.9')
    expect(root.hasErrorInSubtree).toBe(true)
    expect(root.calls[0].functionName).toBe('approve')
    expect(root.calls[0].decodedInputs).toHaveLength(2)
    expect(root.calls[0].hasErrorInSubtree).toBe(false)

    const leaf = root.calls[1]
    expect(leaf.toLabel).toBe('CfdOrderPolicyEvaluator')
    expect(leaf.toContractKey).toBe('cfdOrderPolicyEvaluator')
    expect(leaf.isDeepestError).toBe(true)
    expect(leaf.contractError).toBe('CfdOrderPolicyEvaluator__SlippageToleranceTooTight')
    expect(leaf.decodedRevertArgs.length).toBe(2)
    expect(leaf.decodedRevertArgs.map((a) => a.value)).toEqual(['99,500,000', '99,750,000'])
    expect(revertPath.map((n) => n.toLabel)).toEqual(['EntryPoint v0.9', 'CfdOrderPolicyEvaluator'])
  })
})
