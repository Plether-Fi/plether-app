import { describe, expect, it } from 'vitest'
import type { Address } from 'viem'
import { entryPoint09Address } from 'viem/account-abstraction'
import {
  comparePerpsIdentities,
  createPersistedPerpsIdentity,
  perpsIdentityStorageKey,
  readPersistedPerpsIdentity,
  writePersistedPerpsIdentity,
  type PerpsIdentityStorage,
} from './identityPersistence'

const ownerAddress =
  '0x1111111111111111111111111111111111111111' as Address
const accountAddress =
  '0x2222222222222222222222222222222222222222' as Address

function memoryStorage(): PerpsIdentityStorage {
  const values = new Map<string, string>()
  return {
    getItem: (key) => values.get(key) ?? null,
    setItem: (key, value) => {
      values.set(key, value)
    },
    removeItem: (key) => {
      values.delete(key)
    },
  }
}

function kernelIdentity(deployment = 'kernel-sepolia-direct-v1', account = accountAddress) {
  return createPersistedPerpsIdentity({
    chainId: 421614,
    ownerAddress,
    accountAddress: account,
    accountMode: 'kernel',
    entryPoint: entryPoint09Address,
    entryPointVersion: '0.9',
    factoryAddress: '0xa299a4efee7bbfb2ea5668b30218c45fff78356c',
    accountVersion: 'kernel-v4-uups',
    accountIndex: '0',
    manifestVersion: `perps-aa-kernel-v1:${deployment}`,
  })
}

describe('Perps identity persistence', () => {
  it('round-trips the complete deterministic Kernel Trading Account tuple', () => {
    const storage = memoryStorage()
    const identity = kernelIdentity()

    expect(writePersistedPerpsIdentity(storage, identity)).toEqual({ ok: true })
    expect(
      readPersistedPerpsIdentity(storage, identity.chainId, ownerAddress, 'kernel-sepolia-direct-v1')
    ).toEqual({ status: 'found', identity })
  })

  it('keeps Kernel continuity isolated across deployments of the same owner', () => {
    const storage = memoryStorage()
    const first = kernelIdentity('fresh.sepolia')
    const second = kernelIdentity('next.sepolia', '0x3333333333333333333333333333333333333333')
    expect(writePersistedPerpsIdentity(storage, first)).toEqual({ ok: true })
    expect(writePersistedPerpsIdentity(storage, second)).toEqual({ ok: true })
    expect(readPersistedPerpsIdentity(storage, 421614, ownerAddress, 'fresh.sepolia')).toEqual({ status: 'found', identity: first })
    expect(readPersistedPerpsIdentity(storage, 421614, ownerAddress, 'next.sepolia')).toEqual({ status: 'found', identity: second })
    expect(readPersistedPerpsIdentity(storage, 421614, ownerAddress, 'other.sepolia')).toEqual({ status: 'missing' })
  })

  it('rejects non-Kernel account modes and unsupported manifest versions', () => {
    const identity = { ...kernelIdentity() }
    delete (identity as Partial<typeof identity>).schemaVersion
    expect(() => createPersistedPerpsIdentity({
      ...identity,
      accountMode: 'simple' as 'kernel',
    } as Omit<typeof identity, 'schemaVersion'>)).toThrow(/unsupported account mode/)
    expect(() => createPersistedPerpsIdentity({
      ...identity,
      manifestVersion: 'perps-aa-arbitrum-sepolia-v2',
    } as Omit<typeof identity, 'schemaVersion'>)).toThrow(/Invalid Kernel Trading Account profile/)
  })

  it('fails closed on malformed stored identity JSON', () => {
    const storage = memoryStorage()
    storage.setItem(
      perpsIdentityStorageKey(421614, ownerAddress, 'kernel-sepolia-direct-v1'),
      '{"schemaVersion":1}'
    )

    expect(
      readPersistedPerpsIdentity(storage, 421614, ownerAddress, 'kernel-sepolia-direct-v1')
    ).toMatchObject({ status: 'invalid' })
  })

  it('detects account address continuity changes', () => {
    const comparison = comparePerpsIdentities(
      kernelIdentity('kernel-sepolia-direct-v1', accountAddress),
      kernelIdentity('kernel-sepolia-direct-v1', '0x3333333333333333333333333333333333333333')
    )

    expect(comparison).toEqual({
      matches: false,
      changedFields: ['accountAddress'],
    })
  })
})
