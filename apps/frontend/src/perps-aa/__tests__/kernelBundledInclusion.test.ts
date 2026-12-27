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
  const getLogs = vi.fn(async ({ fromBlock, toBlock }: { fromBlock: bigint; toBlock: bigint }) =>
    fromBlock <= matchedBlock && matchedBlock <= toBlock ? [makeMatchedLog(matchedBlock, nonce)] : [])
  const readContract = vi.fn().mockResolvedValue(nonce + 1n)
  const getBlock = vi.fn().mockResolvedValue({ number: matchedBlock, hash: blockHash })
  const client = {
    getBlockNumber: vi.fn().mockResolvedValue(head),
    getLogs,
    readContract,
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
    getBlock,
  } as unknown as PublicClient
  return { client, getLogs, readContract, getBlock }
}

describe('readKernelBundledInclusion', () => {
  it('stops on the first 1,000-block chunk when the op is in the latest window', async () => {
    const { client, getLogs, readContract } = makeClient(10_000n, 0)
    const receipt = await readKernelBundledInclusion(client, makeAttempt())
    expect(receipt).toMatchObject({ userOpHash, success: true, actualGasCost: 12_345n })
    expect(getLogs).toHaveBeenCalledTimes(1)
    expect(readContract).not.toHaveBeenCalled()
    expect(getLogs).toHaveBeenCalledWith(expect.objectContaining({ fromBlock: 9_001n, toBlock: 10_000n }))
  })

  it('does not request a nonce or older logs for a fresh pending operation', async () => {
    const { client, getLogs, readContract } = makeClient(10_000n, 6)
    await expect(readKernelBundledInclusion(client, { ...makeAttempt(), createdAt: Date.now() })).resolves.toBeUndefined()
    expect(getLogs).toHaveBeenCalledTimes(1)
    expect(readContract).not.toHaveBeenCalled()
  })

  it('skips five older windows for an unconsumed root nonce and rechecks even at the same height', async () => {
    const { client, getLogs, readContract } = makeClient(10_000n, 2)
    const attempt = { ...makeAttempt(), createdAt: Date.now() - 180_000 }
    readContract.mockResolvedValueOnce(6n)
    await expect(readKernelBundledInclusion(client, attempt)).resolves.toBeUndefined()
    expect(getLogs).toHaveBeenCalledTimes(1)
    expect(readContract).toHaveBeenCalledWith(expect.objectContaining({
      address: entryPoint, functionName: 'getNonce', args: [sender, 0n], blockNumber: 10_000n,
    }))
    await expect(readKernelBundledInclusion(client, attempt)).resolves.toMatchObject({ userOpHash, success: true })
    expect(readContract).toHaveBeenCalledTimes(2)
    expect(getLogs).toHaveBeenCalledTimes(4)
  })

  it('retains the full scan when the nonce read fails', async () => {
    const { client, getLogs, readContract } = makeClient(10_000n, 5)
    readContract.mockRejectedValueOnce(new Error('state unavailable'))
    await expect(readKernelBundledInclusion(client, makeAttempt())).resolves.toMatchObject({ userOpHash })
    expect(getLogs).toHaveBeenCalledTimes(6)
  })

  it('still rejects a reorged receipt when the nonce has advanced', async () => {
    const { client, getBlock } = makeClient(10_000n, 2)
    getBlock.mockResolvedValueOnce({ number: 7_950n, hash: toHex(4n, { size: 32 }) })
    await expect(readKernelBundledInclusion(client, makeAttempt())).resolves.toBeUndefined()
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
