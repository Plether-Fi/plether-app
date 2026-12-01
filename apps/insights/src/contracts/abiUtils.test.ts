import { describe, expect, it } from 'vitest'
import { encodeErrorResult, type Abi } from 'viem'
import {
  buildCastCommand,
  buildParameterTemplate,
  buildSafeTxJson,
  decodeRevertError,
  encodeMethodCalldata,
  humanHintForSolidityValue,
  inspectContractAbi,
  maxUintValue,
  parseSolidityInput,
  scaleIntegerInput,
} from './abiUtils'

const SAMPLE_ABI: Abi = [
  {
    type: 'function',
    name: 'maxPendingOrders',
    stateMutability: 'view',
    inputs: [],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'balanceOf',
    stateMutability: 'view',
    inputs: [{ name: 'account', type: 'address' }],
    outputs: [{ name: '', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'commitOrder',
    stateMutability: 'nonpayable',
    inputs: [
      {
        name: 'req',
        type: 'tuple',
        components: [
          { name: 'account', type: 'address' },
          { name: 'notionalAssets', type: 'uint256' },
          { name: 'isLong', type: 'bool' },
        ],
      },
    ],
    outputs: [{ name: 'orderId', type: 'uint256' }],
  },
  {
    type: 'function',
    name: 'setMaxPendingOrders',
    stateMutability: 'nonpayable',
    inputs: [{ name: 'nextMax', type: 'uint8' }],
    outputs: [],
  },
  {
    type: 'function',
    name: 'executeOrder',
    stateMutability: 'payable',
    inputs: [
      { name: 'orderId', type: 'uint256' },
      { name: 'priceUpdateData', type: 'bytes[]' },
    ],
    outputs: [],
  },
  {
    type: 'event',
    name: 'OrderCommitted',
    anonymous: false,
    inputs: [
      { name: 'orderId', type: 'uint256', indexed: true },
      { name: 'account', type: 'address', indexed: true },
      { name: 'notionalAssets', type: 'uint256', indexed: false },
    ],
  },
  {
    type: 'error',
    name: 'OrderRouter__OrderLimitExceeded',
    inputs: [
      { name: 'current', type: 'uint256' },
      { name: 'limit', type: 'uint256' },
    ],
  },
]

describe('abiUtils', () => {
  it('inspects ABI into sorted read, write, event, and error descriptors with selectors', () => {
    const inspected = inspectContractAbi(SAMPLE_ABI)

    expect(inspected.readFunctions.map((f) => f.name)).toEqual(['maxPendingOrders', 'balanceOf'])
    expect(inspected.readFunctions[0].isZeroArg).toBe(true)
    expect(inspected.readFunctions[1].selector).toBe('0x70a08231')

    expect(inspected.writeFunctions.map((f) => f.name)).toEqual([
      'commitOrder',
      'executeOrder',
      'setMaxPendingOrders',
    ])
    const setMax = inspected.writeFunctions.find((f) => f.name === 'setMaxPendingOrders')
    const execute = inspected.writeFunctions.find((f) => f.name === 'executeOrder')
    const commit = inspected.writeFunctions.find((f) => f.name === 'commitOrder')
    expect(setMax?.isLikelyAdmin).toBe(true)
    expect(commit?.isLikelyAdmin).toBe(false)
    expect(execute?.isPayable).toBe(true)

    expect(inspected.events).toHaveLength(1)
    expect(inspected.events[0].topic0).toMatch(/^0x[0-9a-f]{64}$/)

    expect(inspected.errors).toHaveLength(1)
    expect(inspected.errors[0].selector).toMatch(/^0x[0-9a-f]{8}$/)
  })

  it('parses primitives and nested tuples with strict bounds checks', () => {
    const addr = parseSolidityInput('0x000000000000000000000000000000000000dEaD', {
      name: 'a',
      type: 'address',
    })
    expect(addr).toBe('0x000000000000000000000000000000000000dEaD')

    expect(parseSolidityInput('true', { name: 'b', type: 'bool' })).toBe(true)
    expect(parseSolidityInput('0', { name: 'b', type: 'bool' })).toBe(false)
    expect(parseSolidityInput('1_000_000', { name: 'n', type: 'uint256' })).toBe(1_000_000n)

    expect(() => parseSolidityInput('256', { name: 'x', type: 'uint8' })).toThrow(/Out of range/)
    expect(() => parseSolidityInput('-1', { name: 'x', type: 'uint256' })).toThrow(/Out of range/)
    expect(() => parseSolidityInput('0x1234', { name: 'h', type: 'bytes32' })).toThrow(/32 bytes/)

    const inspected = inspectContractAbi(SAMPLE_ABI)
    const commitFn = inspected.writeFunctions.find((f) => f.name === 'commitOrder')!
    const template = buildParameterTemplate(commitFn.inputs[0])
    const encoded = encodeMethodCalldata(commitFn, [template])
    expect(encoded.ok).toBe(true)
    if (encoded.ok) {
      expect(encoded.calldata.startsWith(commitFn.selector)).toBe(true)
    }
  })

  it('returns per-field validation errors when calldata encoding fails', () => {
    const inspected = inspectContractAbi(SAMPLE_ABI)
    const balanceOf = inspected.readFunctions.find((f) => f.name === 'balanceOf')!
    const bad = encodeMethodCalldata(balanceOf, ['not-an-address'])
    expect(bad.ok).toBe(false)
    if (!bad.ok) {
      expect(bad.fieldErrors[0]).toMatch(/valid 20-byte 0x address/i)
    }
  })

  it('scales decimal inputs and computes max uint bounds', () => {
    expect(scaleIntegerInput('12.5', 6)).toBe('12500000')
    expect(scaleIntegerInput('1', 18)).toBe('1000000000000000000')
    expect(maxUintValue('uint8')).toBe('255')
    expect(maxUintValue('uint256')).toBe(((1n << 256n) - 1n).toString())
  })

  it('provides human hints for assets, bps, wad, and timestamps', () => {
    expect(humanHintForSolidityValue('notionalAssets', 'uint256', 125_000_000n)).toBe(
      '125.00 USDG',
    )
    expect(humanHintForSolidityValue('initialMarginBps', 'uint16', 30n)).toBe('0.30%')
    expect(
      humanHintForSolidityValue('vpiFactorWad', 'uint256', 10_000_000_000_000_000n),
    ).toBe('0.0100 (1e18)')
    expect(humanHintForSolidityValue('lastMarkTime', 'uint64', 1_795_000_000n)).toContain('2026')
  })

  it('decodes custom Solidity errors across provided ABIs', () => {
    const revertHex = encodeErrorResult({
      abi: SAMPLE_ABI,
      errorName: 'OrderRouter__OrderLimitExceeded',
      args: [5n, 5n],
    })
    const decoded = decodeRevertError({ cause: { data: revertHex } }, [SAMPLE_ABI])
    expect(decoded.name).toBe('OrderRouter__OrderLimitExceeded')
    expect(decoded.summary).toBe('OrderRouter__OrderLimitExceeded(5, 5)')
    expect(decoded.rawData).toBe(revertHex)
  })

  it('builds cast CLI commands and Safe transaction JSON', () => {
    const cmd = buildCastCommand({
      mode: 'send',
      to: '0xB4c7548ba764e22107964637e31558af724c1c3E',
      calldata: '0x12345678',
      from: '0x1111111111111111111111111111111111111111',
      valueWei: 1000n,
      rpcUrl: 'https://sepolia-rollup.arbitrum.io/rpc',
    })
    expect(cmd).toContain('cast send 0xB4c7548ba764e22107964637e31558af724c1c3E 0x12345678')
    expect(cmd).toContain('--from 0x1111111111111111111111111111111111111111')
    expect(cmd).toContain('--value 1000')

    const safeJson = JSON.parse(
      buildSafeTxJson({
        chainId: 421614,
        to: '0xB4c7548ba764e22107964637e31558af724c1c3E',
        calldata: '0x12345678',
        valueWei: 0n,
      }),
    ) as Record<string, unknown>
    expect(safeJson).toEqual({
      chainId: 421614,
      to: '0xB4c7548ba764e22107964637e31558af724c1c3E',
      value: '0',
      data: '0x12345678',
    })
  })
})
