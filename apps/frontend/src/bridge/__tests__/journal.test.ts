import { beforeEach, describe, expect, it } from 'vitest'
import type { Address, Hex } from 'viem'
import {
  clearPendingBridge,
  getPendingBridge,
  resetBridgeJournalMemoryForTests,
  savePendingBridge,
  updatePendingBridgeStatus,
} from '../journal'
import type { PendingBridgeRecord } from '../types'

const OWNER_A: Address = '0x1111111111111111111111111111111111111111'
const OWNER_B: Address = '0x2222222222222222222222222222222222222222'
const TX_HASH: Hex = `0x${'ab'.repeat(32)}`

function sampleRecord(ownerAddress: Address): PendingBridgeRecord {
  return {
    ownerAddress,
    originTxHash: TX_HASH,
    fromChainId: 8453,
    fromToken: '0x833589fCD6eDb6E08f4c7C32D4f71b54bdA02913',
    fromTokenSymbol: 'USDC',
    fromTokenDecimals: 6,
    fromAmount: '100000000',
    tool: 'across',
    toolName: 'Across',
    expectedUsdgAmount: '99850000',
    expectedUsdgMin: '99350000',
    preBridgeArbUsdgBalance: '0',
    createdAtMs: 1_700_000_000_000,
  }
}

beforeEach(async () => {
  resetBridgeJournalMemoryForTests()
  await clearPendingBridge(OWNER_A)
  await clearPendingBridge(OWNER_B)
})

describe('bridge journal persistence', () => {
  it('saves, updates status, isolates per owner, and clears pending bridge records', async () => {
    await savePendingBridge(sampleRecord(OWNER_A))
    expect((await getPendingBridge(OWNER_A))?.originTxHash).toBe(TX_HASH)
    expect(await getPendingBridge(OWNER_B)).toBeUndefined()

    await updatePendingBridgeStatus(OWNER_A, TX_HASH, {
      status: 'DONE',
      substatus: 'COMPLETED',
      sending: { txHash: TX_HASH, chainId: 8453 },
    })
    expect((await getPendingBridge(OWNER_A))?.lastStatus?.substatus).toBe('COMPLETED')

    await clearPendingBridge(OWNER_A)
    expect(await getPendingBridge(OWNER_A)).toBeUndefined()
  })
})
