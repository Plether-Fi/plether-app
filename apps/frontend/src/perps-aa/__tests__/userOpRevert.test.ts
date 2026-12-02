import { describe, expect, it, vi } from 'vitest'
import { encodeAbiParameters, encodeErrorResult, encodeEventTopics, parseAbi, parseAbiItem, type Address, type Hex, type PublicClient, type TransactionReceipt } from 'viem'
import { entryPoint09Address, type UserOperationReceipt } from 'viem/account-abstraction'
import { PERPS_ORDER_POLICY_EVALUATOR_ABI } from '../../contracts/abis'
import { extractOuterTxRevert, extractUserOpRevert } from '../userOpRevert'
import { getPerpsContractErrorCode, getUserOpRevertMessage } from '../../utils/perpsErrors'

const sender: Address = '0xc0234eb75d698b63a4a104ba5ab44a4a7f791ba6'
const userOpHash = `0x${'ab'.repeat(32)}` as Hex
const txHash = `0x${'cd'.repeat(32)}` as Hex
const blockHash = `0x${'ef'.repeat(32)}` as Hex

const revertEvent = parseAbiItem(
  'event UserOperationRevertReason(bytes32 indexed userOpHash, address indexed sender, uint256 nonce, bytes revertReason)'
)
const postOpRevertEvent = parseAbiItem(
  'event PostOpRevertReason(bytes32 indexed userOpHash, address indexed sender, uint256 nonce, bytes revertReason)'
)

function buildRevertLog(event: typeof revertEvent | typeof postOpRevertEvent, revertReason: Hex, nonce = 7n) {
  const topics = encodeEventTopics({
    abi: [event],
    args: { userOpHash, sender },
  })
  const data = encodeAbiParameters(
    [{ name: 'nonce', type: 'uint256' }, { name: 'revertReason', type: 'bytes' }],
    [nonce, revertReason],
  )
  return {
    address: entryPoint09Address,
    topics,
    data,
    blockHash,
    blockNumber: 100n,
    logIndex: 1,
    removed: false,
    transactionHash: txHash,
    transactionIndex: 0,
  }
}

describe('extractUserOpRevert', () => {
  it('extracts and decodes CfdOrderPolicyEvaluator__SlippageToleranceTooTight from UserOperationRevertReason', () => {
    const revertData = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [99_500_000n, 99_750_000n],
    })
    const receipt = {
      entryPoint: entryPoint09Address,
      userOpHash,
      sender,
      nonce: 7n,
      success: false,
      actualGasCost: 87_135_752_933_240n,
      actualGasUsed: 871_357n,
      logs: [buildRevertLog(revertEvent, revertData)],
      receipt: {
        status: 'success',
        transactionHash: txHash,
        blockHash,
        blockNumber: 100n,
        logs: [],
      },
    } as unknown as UserOperationReceipt<'0.9'>

    const extracted = extractUserOpRevert(receipt, { callGasLimit: 4_000_000n })
    expect(extracted).toMatchObject({
      source: 'user_op',
      revertData: revertData.toLowerCase(),
      revertSelector: revertData.slice(0, 10).toLowerCase(),
      isEmptyRevert: false,
      isOutOfGasLikely: false,
    })
    expect(getPerpsContractErrorCode(extracted?.revertData)).toBe('CfdOrderPolicyEvaluator__SlippageToleranceTooTight')
    const message = getUserOpRevertMessage(extracted, 'commit')
    expect(message).toContain('Max slippage is too tight')
    expect(message).not.toContain('CfdOrderPolicyEvaluator__')
  })

  it('extracts PostOpRevertReason when no UserOperationRevertReason is present', () => {
    const revertData = '0x024ec6ee' as Hex
    const receipt = {
      entryPoint: entryPoint09Address,
      userOpHash,
      sender,
      nonce: 7n,
      success: false,
      logs: [buildRevertLog(postOpRevertEvent, revertData)],
      receipt: { status: 'success', transactionHash: txHash, logs: [] },
    } as unknown as UserOperationReceipt<'0.9'>

    const extracted = extractUserOpRevert(receipt)
    expect(extracted).toMatchObject({
      source: 'post_op',
      revertData,
      revertSelector: '0x024ec6ee',
      isEmptyRevert: false,
    })
  })

  it('flags likely out-of-gas on empty revert reason near callGasLimit', () => {
    const receipt = {
      entryPoint: entryPoint09Address,
      userOpHash,
      sender,
      nonce: 7n,
      success: false,
      actualGasUsed: 4_050_000n,
      logs: [buildRevertLog(revertEvent, '0x')],
      receipt: { status: 'success', transactionHash: txHash, logs: [] },
    } as unknown as UserOperationReceipt<'0.9'>

    const extracted = extractUserOpRevert(receipt, { callGasLimit: 4_000_000n })
    expect(extracted).toMatchObject({
      source: 'user_op',
      isEmptyRevert: true,
      isOutOfGasLikely: true,
    })
    expect(getUserOpRevertMessage(extracted, 'commit')).toContain('ran out of gas')
  })

  it('replays a reverted outer wallet transaction and unwraps FailedOpWithRevert', async () => {
    const inner = encodeErrorResult({
      abi: PERPS_ORDER_POLICY_EVALUATOR_ABI,
      errorName: 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight',
      args: [100n, 200n],
    })
    const wrapped = encodeErrorResult({
      abi: parseAbi(['error FailedOpWithRevert(uint256 opIndex, string reason, bytes inner)']),
      errorName: 'FailedOpWithRevert',
      args: [0n, 'AA23 reverted', inner],
    })
    const publicClient = {
      getTransaction: vi.fn(async () => ({ to: entryPoint09Address, from: sender, input: '0x1234', value: 0n })),
      call: vi.fn(async () => { throw { cause: { data: wrapped } } }),
    } as unknown as PublicClient
    const outerReceipt = { status: 'reverted', transactionHash: txHash, blockNumber: 100n } as TransactionReceipt

    const extracted = await extractOuterTxRevert(publicClient, outerReceipt)
    expect(extracted).toMatchObject({
      source: 'outer_tx',
      revertData: inner.toLowerCase(),
      failedOpReason: 'AA23 reverted',
      isEmptyRevert: false,
    })
  })
})
