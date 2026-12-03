import { beforeAll, beforeEach, describe, expect, it, vi } from 'vitest'
import { concatHex, keccak256, encodeFunctionData, numberToHex, parseAbiItem, parseEventLogs, toHex, type Address, type Hex } from 'viem'
import { getUserOperationHash, toPackedUserOperation, type UserOperation } from 'viem/account-abstraction'
import { buildCancelProtectionAndCloseAction, buildPlaceOrderV3Action, buildProtectedOpenAction } from '@plether-fi/perps-aa-client'
import { relaxedProtectionCloseLimits } from '../../src/contracts/positionProtection'
import { preparePerpsOrderV3 } from '../../src/contracts/preparePerpsOrderV3'
import type { PerpsOrderRequestV3 } from '../../src/contracts/perpsOrderV3'
import { encodeKernelCalls } from '../../src/perps-aa/kernelAccount'
import { kernelSepoliaCanaryProfile } from '../../src/perps-aa/kernelDeploymentPins'
import type { PerpsAaDeploymentManifest } from '../../src/perps-aa/manifest'
import { client, createStack, read, write, rpc, warp, now, owner, sponsor, keeper, policyDeadline } from './chain'

const registry = vi.hoisted(() => ({
  addresses: {} as Record<string, Address>,
  release: { network: { chainId: 421614 }, release: { version: 'local-test' },
    contracts: {} as Record<string, { address: Address; runtimeCodeHash: Hex }> },
}))
vi.mock('../../src/contracts/perpsAddresses', () => ({
  PERPS_ARBITRUM_SEPOLIA: registry.addresses,
  PERPS_RELEASE: registry.release,
  PERPS_RELEASE_IS_DEPLOYED: true,
}))
vi.mock('../../src/analytics/readiness', () => ({ reportReadiness: vi.fn() }))

const event = parseAbiItem('event UserOperationEvent(bytes32 indexed userOpHash, address indexed sender, address indexed paymaster, uint256 nonce, bool success, uint256 actualGasCost, uint256 actualGasUsed)')
let stack: Awaited<ReturnType<typeof createStack>>
let manifest: PerpsAaDeploymentManifest
let snapshot: Hex
const realFetch = globalThis.fetch

beforeAll(async () => {
  stack = await createStack()
  Object.assign(registry.addresses, { housePool: stack.pool.address, perpsPublicLens: stack.lens.address,
    cfdEngineLens: stack.engineLens.address, cfdEngineAccountLens: stack.accountLens.address,
    pletherOracle: stack.oracle.address, cfdEngine: stack.engine.address, orderRouter: stack.router.address,
    marginClearinghouse: stack.clearinghouse.address, positionProtectionBook: stack.protection.address,
    policyEvaluator: stack.evaluator.address })
  for (const [name, contract] of Object.entries({ cfdClosePreview: stack.closePreview,
    positionProtectionBook: stack.protection, orderRouter: stack.router, orderLifecycleBook: stack.book })) {
    registry.release.contracts[name] = { address: contract.address,
      runtimeCodeHash: keccak256((await client.getCode({ address: contract.address }))!) }
  }
  manifest = {
    version: `perps-aa-kernel-v1:${kernelSepoliaCanaryProfile.deployment}`,
    kernel: {
      version: 1,
      perpsRelease: 'v2.1.0',
      profile: kernelSepoliaCanaryProfile,
      readiness: { sponsored: true, eth: true },
      paymaster: stack.paymaster.address,
      protectionCommitsEnabled: true,
      settlementToken: stack.token.address,
      marginClearinghouse: stack.clearinghouse.address,
      cfdEngine: stack.engine.address,
      orderRouter: stack.router.address,
      positionProtectionBook: stack.protection.address,
    },
    orderInterfaceVersion: 3,
    chainId: 421614,
    smartAccountMode: 'kernel',
    entryPoint: kernelSepoliaCanaryProfile.entryPoint,
    entryPointVersion: '0.9',
    smartAccountFactory: kernelSepoliaCanaryProfile.factory,
    smartAccountVersion: 'kernel-v4-uups',
    smartAccountIndex: '0',
    settlementToken: stack.token.address,
    settlementTokenSupportsEip3009: false,
    settlementTokenEip712Name: null,
    settlementTokenEip712Version: null,
    marginClearinghouse: stack.clearinghouse.address,
    cfdEngine: stack.engine.address,
    orderRouter: stack.router.address,
    orderLifecycleBook: stack.book.address,
    policyEvaluator: stack.evaluator.address,
    positionProtectionBook: stack.protection.address,
    testnetFaucet: null,
    sponsorshipEnabled: true,
    userOperationExplorerUrlTemplate: 'http://localhost/{userOperationHash}',
    transactionExplorerUrlTemplate: 'http://localhost/{transactionHash}',
  }
  vi.stubGlobal('fetch', async (input: RequestInfo | URL, init?: RequestInit) => {
    if (input === '/api/perps/v1/readiness') {
      const timestamp = Number(await now()) * 1000
      return new Response(JSON.stringify({ version: 1, observedAt: timestamp, expiresAt: timestamp + 15000, enforcementEnabled: true,
        actions: Object.fromEntries(['deposit', 'open', 'close', 'protection'].map(action => [action, [{ component: 'local_chain', status: 'ready', reason: 'READY' }]])),
      }), { headers: { Date: new Date(timestamp).toUTCString(), 'Content-Type': 'application/json' } })
    }
    return realFetch(input, init)
  })
  snapshot = await rpc('evm_snapshot') as Hex
})

beforeEach(async () => {
  await rpc('evm_revert', [snapshot]); snapshot = await rpc('evm_snapshot') as Hex
  localStorage.clear()
  await stack.mark()
})

async function review() {
  return (await preparePerpsOrderV3(client, manifest, { account: stack.account.address, direction: 'long', side: 0,
    sizeDelta: 5000n * 10n ** 18n, marginDelta: 1000_000_000n, slippagePercent: 1, isClose: false, selectedMaxLeverageBps: 60_000 })).request
}

const actionFor = (request: PerpsOrderRequestV3) => buildPlaceOrderV3Action({ account: stack.account.address, orderRouter: stack.router.address, request })
const timing = (id = 1n) => read(stack.book, 'orderTiming', [id]) as Promise<{ submitBy: bigint; executionWindowSeconds: number; commitTimestamp: bigint; executionDeadline: bigint }>
const outcome = async (id = 1n) => ({ ...await read(stack.book, 'terminalOutcome', [id]) as { status: number; reason: number }, timing: await timing(id) })

async function submitLocalUserOperation(request: PerpsOrderRequestV3, action = actionFor(request), options: { delay?: bigint; commitAt?: bigint } = {}) {
  expect(action.calls).toHaveLength(1)
  const operation: UserOperation<'0.9'> = {
    sender: stack.account.address,
    nonce: await read(stack.entryPoint, 'getNonce', [stack.account.address, 0n]) as bigint,
    callData: encodeKernelCalls(action.calls),
    callGasLimit: 3_000_000n,
    verificationGasLimit: 300_000n,
    preVerificationGas: 60_000n,
    maxFeePerGas: 1_000_000_000n,
    maxPriorityFeePerGas: 1_000_000_000n,
    paymaster: stack.paymaster.address,
    paymasterVerificationGasLimit: 100_000n,
    paymasterPostOpGasLimit: 0n,
    signature: '0x',
  }
  const timestamp = await now()
  const finalDeadline = policyDeadline(timestamp, timestamp + 600n, operation.callData)
  expect(finalDeadline).toBe(request.bounds.submitBy)
  const prefix = concatHex([numberToHex(finalDeadline, { size: 6 }), numberToHex(timestamp - 30n, { size: 6 }),
    numberToHex(10n ** 18n, { size: 16 }), stack.policyId as Hex, stack.accountHash])
  operation.paymasterData = concatHex([prefix, `0x${'00'.repeat(65)}`])
  const digest = await read(stack.paymaster, 'getSponsorshipHash', [toPackedUserOperation(operation)]) as Hex
  operation.paymasterData = concatHex([prefix, await sponsor.sign({ hash: digest })])
  const opHash = getUserOperationHash({ userOperation: operation, chainId: 421614, entryPointAddress: stack.entryPoint.address, entryPointVersion: '0.9' })
  if (options.delay) {
    await warp(await now() + options.delay)
    await stack.mark()
  }
  const signed: UserOperation<'0.9'> = { ...operation, signature: await owner.sign({ hash: opHash }) }
  if (options.commitAt) await rpc('evm_setNextBlockTimestamp', [Number(options.commitAt)])
  const tx = await write(stack.entryPoint, 'handleOps', [[toPackedUserOperation(signed)], keeper.address], keeper)
  const [log] = parseEventLogs({ abi: [event], logs: tx.logs })
  expect(log.args.userOpHash).toBe(opHash)
  expect(log.args.success).toBe(true)
  return { signed, tx }
}

describe('local V3 signed approval → sponsorship → commitment → execution', () => {
  it.each([2500n, 5000n])('executes an ordinary close of %s units with zero free settlement', async units => {
    const open = await review()
    await submitLocalUserOperation(open)
    await stack.execute(1n, (await timing()).commitTimestamp + 1n)
    await stack.mark()
    const free = await read(stack.clearinghouse, 'getFreeBuyingPowerAssets', [stack.account.address]) as bigint
    const singleMode = toHex(0n, { size: 32 })
    await write(stack.account, 'execute', [singleMode, concatHex([stack.clearinghouse.address, toHex(0n, { size: 32 }), encodeFunctionData({ abi: stack.clearinghouse.abi, functionName: 'withdrawMargin', args: [free] })])], owner)
    expect(await read(stack.clearinghouse, 'getFreeBuyingPowerAssets', [stack.account.address])).toBe(0n)
    const prepared = await preparePerpsOrderV3(client, manifest, { account: stack.account.address, direction: 'long', side: 0,
      sizeDelta: units * 10n ** 18n, marginDelta: 0n, slippagePercent: 1, isClose: true, selectedMaxLeverageBps: 60_000 })
    expect(prepared.reviewSummary).toBeDefined()
    expect(prepared.reviewSummary?.requiredFundingAssets).toBe(0n)
    expect(actionFor(prepared.request).calls).toHaveLength(1)
    await submitLocalUserOperation(prepared.request)
    await stack.execute(2n, (await timing(2n)).commitTimestamp + 1n)
    expect(await outcome(2n)).toMatchObject({ status: 2, reason: 1 })
    expect((await read(stack.engine, 'positions', [stack.account.address]) as readonly bigint[])[0]).toBe((5000n - units) * 10n ** 18n)
  })

  it('rejects changes to either signed clock or size at real EntryPoint validation', async () => {
    const request = await review()
    const { signed } = await submitLocalUserOperation(request)
    for (const changed of [
      { ...request, bounds: { ...request.bounds, submitBy: request.bounds.submitBy + 1n } },
      { ...request, bounds: { ...request.bounds, executionWindowSeconds: 61 } },
      { ...request, sizeDelta: request.sizeDelta + 1n },
    ]) {
      const mutated = { ...signed, callData: encodeKernelCalls(actionFor(changed).calls) }
      await expect(client.simulateContract({ ...stack.entryPoint, functionName: 'handleOps', args: [[toPackedUserOperation(mutated)], keeper.address], account: keeper.address }))
        .rejects.toThrow(/AA24|AA25|AA34/)
    }
  })

  it('expires a committed order at its stored deadline and preserves terminal timing', async () => {
    const request = await review()
    await submitLocalUserOperation(request)
    const committed = await timing()
    await warp(committed.executionDeadline + 1n)
    await stack.execute(1n, committed.commitTimestamp + 1n)
    expect(await outcome()).toMatchObject({ status: 3, reason: 2, timing: committed })
    expect(await read(stack.router, 'accountHeadOrderId', [stack.account.address])).toBe(0n)
  })

  it('requires historical prices after commitment, independently of review time', async () => {
    const request = await review()
    await submitLocalUserOperation(request)
    const committed = await timing()
    await warp(committed.commitTimestamp + 5n)
    expect((await stack.execute(1n, committed.commitTimestamp - 1n)).status).toBe('success')
    expect(await outcome()).toMatchObject({ status: 0 })
    expect(await read(stack.router, 'accountHeadOrderId', [stack.account.address])).toBe(1n)
    await stack.execute(1n, committed.commitTimestamp + 1n)
    expect(await outcome()).toMatchObject({ status: 2, reason: 1 })
  })

  it('uses the same clocks for protected opens through the shared SDK and backend parser', async () => {
    const request = await review()
    const action = buildProtectedOpenAction({ account: stack.account.address, book: stack.protection.address, request,
      params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } })
    await submitLocalUserOperation(request, action, { delay: 75n })
    const committed = await timing()
    expect(committed.executionDeadline - committed.commitTimestamp).toBe(60n)
    await warp(request.bounds.submitBy + 1n)
    await stack.execute(1n, committed.commitTimestamp + 1n)
    expect(await outcome()).toMatchObject({ status: 2, reason: 1 })
    expect(await read(stack.protection, 'activePositionProtectionId', [stack.account.address])).toBeGreaterThan(0n)
  })

  it('reviews and executes an atomic TP/SL cancellation and full close in one transaction', async () => {
    const open = await review()
    const openAction = buildProtectedOpenAction({ account: stack.account.address, book: stack.protection.address, request: open,
      params: { takeProfitTriggerPrice: 90_000_000n, stopLossTriggerPrice: 110_000_000n, closeLimits: relaxedProtectionCloseLimits() } })
    await submitLocalUserOperation(open, openAction)
    await stack.execute(1n, (await timing()).commitTimestamp + 1n)
    await stack.mark()
    const protectionId = await read(stack.protection, 'activePositionProtectionId', [stack.account.address]) as bigint
    expect(protectionId).toBeGreaterThan(0n)

    const prepared = await preparePerpsOrderV3(client, manifest, { account: stack.account.address, direction: 'long', side: 0,
      sizeDelta: 5000n * 10n ** 18n, marginDelta: 0n, slippagePercent: 1, isClose: true, selectedMaxLeverageBps: 0 })
    expect(prepared.cancelPositionProtection?.protectionId).toBe(protectionId)
    expect(prepared.reviewSummary?.requiredFundingAssets).toBe(0n)

    const closeAction = buildCancelProtectionAndCloseAction({
      account: stack.account.address, book: stack.protection.address, protectionId, request: prepared.request,
    })
    await submitLocalUserOperation(prepared.request, closeAction)
    expect(await read(stack.protection, 'activePositionProtectionId', [stack.account.address])).toBe(0n)
    await stack.execute(2n, (await timing(2n)).commitTimestamp + 1n)
    expect(await outcome(2n)).toMatchObject({ status: 2, reason: 1 })
    expect((await read(stack.engine, 'positions', [stack.account.address]) as readonly bigint[])[0]).toBe(0n)
  })
})
