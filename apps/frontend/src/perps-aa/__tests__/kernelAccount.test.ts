import { describe, expect, it, vi } from 'vitest'
import { concatHex, createPublicClient, custom, encodeAbiParameters, encodeFunctionResult, getAddress, keccak256, padHex, parseAbiParameters, toFunctionSelector, toHex, zeroAddress } from 'viem'
import { entryPoint09Address, getUserOperationHash, type UserOperation } from 'viem/account-abstraction'
import { privateKeyToAccount } from 'viem/accounts'
import { arbitrumSepolia } from 'viem/chains'
import { KERNEL_ACCOUNT_REVIEW_HELPER_ABI, KERNEL_ACCOUNT_REVIEW_HELPER_BYTECODE } from '../../contracts/generated/kernelAccountReviewHelper'
import { createKernelTradingAccount, encodeKernelCalls, isAllowedKernelOwnerCode, normalizeKernelSignature, verifyKernelAccountAndStateAtBlock, verifyKernelTradingAccountAtBlock, type KernelAccountProfile } from '../kernelAccount'
import type { PerpsAaDeploymentManifest } from '../manifest'
import { serializeReviewedActionState } from '../reviewedActionState'

const factory = getAddress('0xa299a4efee7bbfb2ea5668b30218c45fff78356c')
const sender = getAddress('0xb24394d3704d52aa1d1acdedd4ae08ba426c998a')
const validator = getAddress('0x439cde78158d8d5249395e40467b44182d57e4ec')
const profile: KernelAccountProfile = {
  accountVersion: 'kernel-v4-uups',
  accountIndex: 0,
  chainId: arbitrumSepolia.id,
  entryPoint: entryPoint09Address,
  entryPointVersion: '0.9',
  factory,
  validator,
}

describe('Kernel account adapter', () => {
  it('normalizes mixed-case target and data in single and batch execution calldata', () => {
    const checksummed = { to: factory, data: '0xAbCd' as const }
    const lower = { to: factory.toLowerCase() as typeof factory, data: '0xabcd' as const }
    expect(encodeKernelCalls([checksummed])).toBe(encodeKernelCalls([lower]))
    expect(encodeKernelCalls([checksummed, checksummed])).toBe(encodeKernelCalls([lower, lower]))
    expect(encodeKernelCalls([checksummed])).toContain(lower.to.slice(2))
  })

  it('encodes raw wallet recovery bits as Solidity v and rejects high-s signatures', () => {
    const low = toHex(1n, { size: 32 })
    const high = toHex(0xfffffffffffffffffffffffffffffffebaaedce6af48a03bbfd25e8cd0364140n, { size: 32 })
    expect(normalizeKernelSignature(concatHex([low, low, '0x00']))).toBe(concatHex([low, low, '0x1b']))
    expect(normalizeKernelSignature(concatHex([low, low, '0x01']))).toBe(concatHex([low, low, '0x1c']))
    expect(() => normalizeKernelSignature(concatHex([low, high, '0x1b']))).toThrow('noncanonical signature')
  })

  it('derives the same address and root nonce in both payer modes and signs the selected operation hash', async () => {
    const owner = privateKeyToAccount(toHex(1, { size: 32 }))
    const signMessage = vi.fn(owner.signMessage)
    const packageArgs = encodeAbiParameters(
      parseAbiParameters('(uint256 moduleType,address module,bytes moduleData,bytes internalData)[] initialPackages,uint256 nonce'),
      [[{ moduleType: 1n, module: validator, moduleData: owner.address, internalData: '0x' }], 0n],
    )
    const client = createPublicClient({
      chain: arbitrumSepolia,
      transport: custom({
        request: async ({ method, params }) => {
          if (method === 'eth_getCode') return '0x'
          if (method !== 'eth_call') throw new Error(`Unexpected RPC method ${method}`)
          const call = (params as [{ to: string; data: string }])[0]
          if (getAddress(call.to) === factory) {
            expect(call.data.toLowerCase()).toBe(concatHex([
              toFunctionSelector('getAddress((uint256,address,bytes,bytes)[],uint256)'), packageArgs,
            ]).toLowerCase())
            return encodeAbiParameters(parseAbiParameters('address'), [sender])
          }
          expect(getAddress(call.to)).toBe(entryPoint09Address)
          expect(call.data.endsWith('0'.repeat(64))).toBe(true)
          return encodeAbiParameters(parseAbiParameters('uint256'), [2n])
        },
      }),
    })
    const account = await createKernelTradingAccount(client, profile, { address: owner.address, signMessage })
    const factoryArgs = await account.getFactoryArgs()
    expect(factoryArgs.factory).toBe(factory)
    expect(factoryArgs.factoryData).toBe(concatHex(['0x0609747b', packageArgs]).toLowerCase())
    expect(account.address).toBe(sender)
    await expect(account.getNonce()).resolves.toBe(2n)
    await expect(account.getNonce({ key: 1n })).rejects.toThrow('root nonce')

    const eth: UserOperation<'0.9'> = {
      sender,
      nonce: 2n,
      callData: encodeKernelCalls([{ to: validator, data: '0x1234' }]),
      callGasLimit: 100_000n,
      verificationGasLimit: 150_000n,
      preVerificationGas: 50_000n,
      maxFeePerGas: 2n,
      maxPriorityFeePerGas: 1n,
      signature: '0x',
      ...factoryArgs,
    }
    const sponsored: UserOperation<'0.9'> = {
      ...eth,
      paymaster: validator,
      paymasterData: '0x1234',
      paymasterVerificationGasLimit: 50_000n,
      paymasterPostOpGasLimit: 0n,
    }
    for (const userOperation of [eth, sponsored]) {
      const hash = getUserOperationHash({
        userOperation,
        entryPointAddress: entryPoint09Address,
        entryPointVersion: '0.9',
        chainId: arbitrumSepolia.id,
      })
      await expect(account.signUserOperation(userOperation)).resolves.toBe(await owner.signMessage({ message: { raw: hash } }))
      expect(signMessage).toHaveBeenLastCalledWith({ message: { raw: hash } })
    }
    await expect(account.signUserOperation({ ...eth, sender: factory })).rejects.toThrow('Kernel account')
    await expect(account.signUserOperation({ ...eth, factoryData: '0x0609747b' })).rejects.toThrow('unsupported Kernel deployment')
    await expect(account.signUserOperation({ ...eth, factory: owner.address })).rejects.toThrow('unsupported Kernel deployment')
    expect(signMessage).toHaveBeenCalledTimes(2)
  })

  it('allows plain EOAs and canonical EIP-7702 delegated EOAs while rejecting smart-contract or malformed owner bytecode', () => {
    expect(isAllowedKernelOwnerCode(undefined)).toBe(true)
    expect(isAllowedKernelOwnerCode('0x')).toBe(true)
    expect(isAllowedKernelOwnerCode(`0xef0100${'11'.repeat(20)}`)).toBe(true)
    expect(isAllowedKernelOwnerCode(`0xEF0100${'Ab'.repeat(20)}`)).toBe(true)
    expect(isAllowedKernelOwnerCode(`0xef0100${'00'.repeat(20)}`)).toBe(false)
    expect(isAllowedKernelOwnerCode(`0xef0101${'11'.repeat(20)}`)).toBe(false)
    expect(isAllowedKernelOwnerCode(`0xef0100${'11'.repeat(19)}`)).toBe(false)
    expect(isAllowedKernelOwnerCode(`0xef0100${'11'.repeat(21)}`)).toBe(false)
    expect(isAllowedKernelOwnerCode('0x6000')).toBe(false)
  })

  it('attests the same address before funding and checks the deployed implementation and owner at one block', async () => {
    const owner = privateKeyToAccount(toHex(1, { size: 32 })).address
    const implementation = getAddress('0x4444444444444444444444444444444444444444')
    const code = '0x6000'
    const codeHash = keccak256(code)
    const pins = { ...profile, implementation, entryPointCodeHash: codeHash, factoryCodeHash: codeHash,
      implementationCodeHash: codeHash, validatorCodeHash: codeHash, accountCodeHash: codeHash }
    let deployed = false
    let ownerCode: `0x${string}` = '0x'
    let registeredOwner = owner
    let proxyImplementation = implementation
    let factoryImplementation = implementation
    let factoryCode = code
    const client = createPublicClient({ chain: arbitrumSepolia, transport: custom({
      request: async ({ method, params }) => {
        if (method === 'eth_chainId') return toHex(arbitrumSepolia.id)
        if (method === 'eth_getCode') {
          expect(params?.[1]).toBe('0x2a')
          if (params?.[0] === owner) return ownerCode
          if (params?.[0] === factory) return factoryCode
          return params?.[0] === sender && !deployed ? '0x' : code
        }
        if (method === 'eth_getStorageAt') {
          expect(params?.[2]).toBe('0x2a')
          return String(params?.[1]).startsWith('0x3608') ? padHex(proxyImplementation, { size: 32 }) : toHex(0n, { size: 32 })
        }
        if (method !== 'eth_call') throw new Error(`Unexpected RPC method ${method}`)
        const [call, block] = params as [{ data: string }, string]
        expect(block).toBe('0x2a')
        switch (call.data.slice(0, 10)) {
          case toFunctionSelector('UUPS()'):
            return encodeAbiParameters(parseAbiParameters('address'), [factoryImplementation])
          case toFunctionSelector('root()'):
            return encodeAbiParameters(parseAbiParameters('bytes21'), [concatHex(['0x01', validator])])
          case toFunctionSelector('ecdsaValidatorStorage(address)'):
            return encodeAbiParameters(parseAbiParameters('address'), [registeredOwner])
          case toFunctionSelector('getAddress((uint256,address,bytes,bytes)[],uint256)'):
            return encodeAbiParameters(parseAbiParameters('address'), [sender])
          default:
            throw new Error(`Unexpected contract call ${call.data}`)
        }
      },
    }) })

    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).resolves.toEqual({
      address: sender, ownerAddress: owner, blockNumber: 42n, deployed: false,
    })
    factoryImplementation = factory
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('could not be verified')
    factoryImplementation = implementation
    factoryCode = '0x6001'
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('could not be verified')
    factoryCode = code
    ownerCode = `0xef0100${'11'.repeat(20)}`
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).resolves.toEqual({
      address: sender, ownerAddress: owner, blockNumber: 42n, deployed: false,
    })
    ownerCode = `0xef0100${'00'.repeat(20)}`
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('externally owned wallet')
    ownerCode = code
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('externally owned wallet')
    ownerCode = '0x'
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, factory)).rejects.toThrow('could not be verified')
    deployed = true
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).resolves.toMatchObject({ deployed: true })
    registeredOwner = factory
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('root validator or owner')
    registeredOwner = owner
    proxyImplementation = factory
    await expect(verifyKernelTradingAccountAtBlock(client, pins, owner, 42n, sender)).rejects.toThrow('implementation')
  })

  it('collapses Kernel verification, nonce, execution window, and reviewed state into 1 eth_call + 2 storage reads', async () => {
    const owner = privateKeyToAccount(toHex(1, { size: 32 })).address
    const implementation = getAddress('0x4444444444444444444444444444444444444444')
    const codeHash = keccak256('0x6000')
    const pins = {
      ...profile,
      implementation,
      entryPointCodeHash: codeHash,
      factoryCodeHash: codeHash,
      implementationCodeHash: codeHash,
      validatorCodeHash: codeHash,
      accountCodeHash: codeHash,
    }
    const manifest = {
      cfdEngine: factory,
      positionProtectionBook: factory,
      orderLifecycleBook: factory,
      orderRouter: factory,
    } as PerpsAaDeploymentManifest
    const clientOrderId = `0x${'ab'.repeat(32)}` as const
    const helperResult = {
      accountAddress: sender,
      deployed: true,
      expectedNonce: 7n,
      maxExecutionWindowSeconds: 60n,
      hasPosition: true,
      position: {
        size: 100n * 10n ** 18n,
        margin: 20_000_000n,
        entryPrice: 100_000_000n,
        maxProfitAssets: 100_000_000n,
        side: 0,
        lastUpdateTime: 1_700_000_000n,
        vpiAccrued: -5_000n,
      },
      activeProtectionId: 0n,
      hasProtection: false,
      protection: {
        protectionId: 0n,
        parentOrderId: 0n,
        linkedOrderId: 0n,
        account: zeroAddress,
        side: 0,
        size: 0n,
        takeProfitTriggerPrice: 0n,
        stopLossTriggerPrice: 0n,
        triggerBountyAssets: 0n,
        armedAt: 0n,
        armedBlock: 0n,
        triggerMarkPrice: 0n,
        triggerPublishTime: 0n,
        triggeredLeg: 0,
        status: 0,
      },
      hasIntent: true,
      intent: { orderId: 0n, intentHash: `0x${'00'.repeat(32)}` as const },
    }
    const request = vi.fn(async ({ method, params }: { method: string; params?: unknown[] }) => {
      if (method === 'eth_call') {
        const [tx, blockTag] = params as [{ to?: string; data: string; gas?: string }, string]
        expect(tx.to).toBeUndefined()
        expect(tx.gas).toBeUndefined()
        expect(blockTag).toBe('0x2a')
        expect(tx.data).toContain(KERNEL_ACCOUNT_REVIEW_HELPER_BYTECODE.slice(2))
        return encodeFunctionResult({
          abi: KERNEL_ACCOUNT_REVIEW_HELPER_ABI,
          functionName: 'verifyAndRead',
          result: helperResult,
        })
      }
      if (method === 'eth_getStorageAt') {
        const [, slot, blockTag] = params as [string, string, string]
        expect(blockTag).toBe('0x2a')
        return slot.startsWith('0x3608') ? padHex(implementation, { size: 32 }) : toHex(0n, { size: 32 })
      }
      throw new Error(`Unexpected RPC ${method}`)
    })
    const client = createPublicClient({ chain: arbitrumSepolia, transport: custom({ request }, { retryCount: 0 }) })
    const result = await verifyKernelAccountAndStateAtBlock(client, pins, manifest, owner, sender, 42n, {
      action: 'place-order',
      clientOrderId,
      includeExecutionWindow: true,
    })

    expect(request).toHaveBeenCalledTimes(3)
    expect(result).toEqual({
      address: sender,
      ownerAddress: owner,
      deployed: true,
      blockNumber: 42n,
      expectedNonce: 7n,
      maxExecutionWindowSeconds: 60n,
      reviewedState: serializeReviewedActionState({
        position: [100n * 10n ** 18n, 20_000_000n, 100_000_000n, 100_000_000n, 0, 1_700_000_000n, -5_000n],
        protectionId: 0n,
        protection: undefined,
        intent: { orderId: 0n, intentHash: `0x${'00'.repeat(32)}` },
      }),
    })
  })
})
