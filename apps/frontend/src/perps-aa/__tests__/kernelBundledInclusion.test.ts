import { describe, expect, it, vi } from 'vitest'
import { encodeAbiParameters, toEventSelector, toHex, type Address, type Hex, type PublicClient } from 'viem'
import { readKernelBundledInclusion } from '../kernelBundledInclusion'
import type { KernelOperationAttempt } from '../kernelOperationJournal'

const entryPoint = '0x433709009b8330fda32311df1c2afa402ed8d009' as Address
const sender = '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6' as Address
const paymaster = '0x9ff288e30489c4e29b13d6ba960612b5d6db8d50' as Address
const userOpHash = toHex(1n, { size: 32 })
const txHash = toHex(2n, { size: 32 })
const blockHash = toHex(3n, { size: 32 })
const opTopic = toEventSelector('UserOperationEvent(bytes32,address,address,uint256,bool,uint256,uint256)')
const execTopic = toEventSelector('BeforeExecution()')

function makeAttempt(nonce = 6n): KernelOperationAttempt {
  return {
    expectedPaymaster: paymaster,
    prepared: {
      entryPoint,
      userOperationHash: userOpHash,
      operation: { sender, nonce },
    },
  } as unknown as KernelOperationAttempt
}

function makeMatchedLog(blockNumber: bigint, nonce = 6n) {
  return {
    address: entryPoint,
    blockHash,
    blockNumber,
    transactionHash: txHash,
    logIndex: 1,
    removed: false,
    args: {
      userOpHash,
      sender,
      paymaster,
      nonce,
      success: true,
      actualGasCost: 12_345n,
      actualGasUsed: 54_321n,
    },
  }
}

function makeClient(head: bigint, matchAtChunk: number, nonce = 6n) {
  const matchedBlock = head - BigInt(matchAtChunk) * 1_000n - 50n
  const eventData = encodeAbiParameters(
    [{ type: 'uint256' }, { type: 'bool' }, { type: 'uint256' }, { type: 'uint256' }],
    [nonce, true, 12_345n, 54_321n]
  )
  const padded = (addr: Address): Hex => `0x000000000000000000000000${addr.slice(2).toLowerCase()}`
  let callIndex = 0
  const getLogs = vi.fn().mockImplementation(async () => {
    const current = callIndex
    callIndex += 1
    return current === matchAtChunk ? [makeMatchedLog(matchedBlock, nonce)] : []
  })
  const client = {
    getBlockNumber: vi.fn().mockResolvedValue(head),
    getLogs,
    getTransactionReceipt: vi.fn().mockResolvedValue({
      transactionHash: txHash,
      blockHash,
      blockNumber: matchedBlock,
      status: 'success',
      logs: [
        { address: entryPoint, blockHash, blockNumber: matchedBlock, transactionHash: txHash, logIndex: 0, removed: false, topics: [execTopic], data: '0x' },
        {
          address: entryPoint,
          blockHash,
          blockNumber: matchedBlock,
          transactionHash: txHash,
          logIndex: 1,
          removed: false,
          topics: [opTopic, userOpHash, padded(sender), padded(paymaster)],
          data: eventData,
        },
      ],
    }),
    getBlock: vi.fn().mockResolvedValue({ number: matchedBlock, hash: blockHash }),
  } as unknown as PublicClient
  return { client, getLogs }
}

describe('readKernelBundledInclusion', () => {
  it('stops on the first 1,000-block chunk when the op is in the latest window', async () => {
    const { client, getLogs } = makeClient(10_000n, 0)
    const receipt = await readKernelBundledInclusion(client, makeAttempt())
    expect(receipt).toMatchObject({ userOpHash, success: true, actualGasCost: 12_345n })
    expect(getLogs).toHaveBeenCalledTimes(1)
    expect(getLogs).toHaveBeenCalledWith(expect.objectContaining({ fromBlock: 9_001n, toBlock: 10_000n }))
  })

  it('walks back in 1,000-block chunks to find ops older than 1,000 blocks', async () => {
    const { client, getLogs } = makeClient(10_000n, 2)
    const receipt = await readKernelBundledInclusion(client, makeAttempt())
    expect(receipt).toMatchObject({ userOpHash, success: true, actualGasCost: 12_345n })
    expect(getLogs).toHaveBeenCalledTimes(3)
    expect(getLogs).toHaveBeenNthCalledWith(1, expect.objectContaining({ fromBlock: 9_001n, toBlock: 10_000n }))
    expect(getLogs).toHaveBeenNthCalledWith(2, expect.objectContaining({ fromBlock: 8_001n, toBlock: 9_000n }))
    expect(getLogs).toHaveBeenNthCalledWith(3, expect.objectContaining({ fromBlock: 7_001n, toBlock: 8_000n }))
  })
})
