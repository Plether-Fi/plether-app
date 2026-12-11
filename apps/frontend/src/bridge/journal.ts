import { createStore, del, get, set } from 'idb-keyval'
import type { Address, Hex } from 'viem'
import type {
  ActiveDepositAddressRecord,
  BridgeStatus,
  PendingBridgeRecord,
  RelayDepositAddressStatus,
} from './types'

const BRIDGE_JOURNAL_DB = 'plether-perps-bridge-deposits'
const BRIDGE_JOURNAL_STORE = 'pending'
const memoryFallback = new Map<string, PendingBridgeRecord>()
const depositAddressMemoryFallback = new Map<string, ActiveDepositAddressRecord>()
const journalListeners = new Set<() => void>()

function notifyBridgeJournalChanged(): void {
  for (const listener of journalListeners) {
    listener()
  }
}

export function subscribeBridgeJournal(listener: () => void): () => void {
  journalListeners.add(listener)
  return () => {
    journalListeners.delete(listener)
  }
}

let idbStore: ReturnType<typeof createStore> | undefined
function getStore() {
  if (typeof indexedDB === 'undefined') return undefined
  idbStore ??= createStore(BRIDGE_JOURNAL_DB, BRIDGE_JOURNAL_STORE)
  return idbStore
}

function ownerKey(ownerAddress: Address): string {
  return `owner:${ownerAddress.toLowerCase()}`
}

function depositAddressKey(ownerAddress: Address): string {
  return `deposit-address:${ownerAddress.toLowerCase()}`
}

export async function getPendingBridge(ownerAddress: Address): Promise<PendingBridgeRecord | undefined> {
  const key = ownerKey(ownerAddress)
  const store = getStore()
  if (!store) return memoryFallback.get(key)
  try {
    return await get<PendingBridgeRecord>(key, store)
  } catch {
    return memoryFallback.get(key)
  }
}

export async function savePendingBridge(record: PendingBridgeRecord): Promise<void> {
  const key = ownerKey(record.ownerAddress)
  memoryFallback.set(key, record)
  const store = getStore()
  if (store) {
    try {
      await set(key, record, store)
    } catch {
      // Keep in-memory copy when IndexedDB is unavailable (e.g. private mode).
    }
  }
  notifyBridgeJournalChanged()
}

export async function updatePendingBridgeStatus(
  ownerAddress: Address,
  originTxHash: Hex,
  status: BridgeStatus,
): Promise<void> {
  const existing = await getPendingBridge(ownerAddress)
  if (existing?.originTxHash.toLowerCase() !== originTxHash.toLowerCase()) return
  await savePendingBridge({ ...existing, lastStatus: status })
}

export async function clearPendingBridge(ownerAddress: Address): Promise<void> {
  const key = ownerKey(ownerAddress)
  memoryFallback.delete(key)
  const store = getStore()
  if (store) {
    try {
      await del(key, store)
    } catch {
      // Already cleared from in-memory fallback.
    }
  }
  notifyBridgeJournalChanged()
}

export async function getActiveDepositAddress(
  ownerAddress: Address,
): Promise<ActiveDepositAddressRecord | undefined> {
  const key = depositAddressKey(ownerAddress)
  const store = getStore()
  if (!store) return depositAddressMemoryFallback.get(key)
  try {
    return await get<ActiveDepositAddressRecord>(key, store)
  } catch {
    return depositAddressMemoryFallback.get(key)
  }
}

export async function saveActiveDepositAddress(record: ActiveDepositAddressRecord): Promise<void> {
  const key = depositAddressKey(record.ownerAddress)
  depositAddressMemoryFallback.set(key, record)
  const store = getStore()
  if (store) {
    try {
      await set(key, record, store)
    } catch {
      // Keep in-memory copy when IndexedDB is unavailable.
    }
  }
  notifyBridgeJournalChanged()
}

export async function updateActiveDepositAddressStatus(
  ownerAddress: Address,
  depositAddress: string,
  status: RelayDepositAddressStatus,
): Promise<void> {
  const existing = await getActiveDepositAddress(ownerAddress)
  if (existing?.depositAddress !== depositAddress) return
  await saveActiveDepositAddress({
    ...existing,
    requestId: status.requestId || existing.requestId,
    lastStatus: status,
  })
}

export async function clearActiveDepositAddress(ownerAddress: Address): Promise<void> {
  const key = depositAddressKey(ownerAddress)
  depositAddressMemoryFallback.delete(key)
  const store = getStore()
  if (store) {
    try {
      await del(key, store)
    } catch {
      // Already cleared from in-memory fallback.
    }
  }
  notifyBridgeJournalChanged()
}

export function resetBridgeJournalMemoryForTests(): void {
  memoryFallback.clear()
  depositAddressMemoryFallback.clear()
}
