import { useCallback, useSyncExternalStore } from 'react'

interface ClockSubscriber {
  notify: () => void
  stopAtSeconds?: number
}

interface ClockStore {
  snapshot: number
  subscribers: Set<ClockSubscriber>
  timer: number | undefined
}

const clockStores = new Map<number, ClockStore>()

function readNowSeconds(): number {
  return Math.floor(Date.now() / 1_000)
}

function getClockStore(intervalMs: number): ClockStore {
  let store = clockStores.get(intervalMs)
  if (!store) {
    store = {
      snapshot: readNowSeconds(),
      subscribers: new Set(),
      timer: undefined,
    }
    clockStores.set(intervalMs, store)
  }
  return store
}

function cleanupClockStoreIfIdle(intervalMs: number, store: ClockStore): void {
  if (store.subscribers.size > 0) return
  if (store.timer !== undefined) {
    window.clearInterval(store.timer)
    store.timer = undefined
  }
  if (clockStores.get(intervalMs) === store) {
    clockStores.delete(intervalMs)
  }
}

function noopUnsubscribe(): void {
  // No active timer to tear down while the clock is disabled.
}

const noopSubscribe = () => noopUnsubscribe
const zeroSnapshot = () => 0

/**
 * Shared wall-clock seconds hook backed by `useSyncExternalStore`.
 *
 * - Runs zero timers when `enabled` is false or once `stopAtSeconds` is reached.
 * - Coalesces all active consumers sharing the same `intervalMs` onto one timer.
 * - Refreshes the snapshot when transitioning from idle to active so countdowns
 *   never flash a stale mount-time timestamp before the first interval tick.
 */
export function useLiveNowSeconds(
  intervalMs: number,
  enabled: boolean,
  stopAtSeconds?: number,
): number {
  const subscribe = useCallback((onStoreChange: () => void) => {
    if (!enabled) return noopUnsubscribe
    const store = getClockStore(intervalMs)
    if (store.subscribers.size === 0) {
      store.snapshot = readNowSeconds()
    }
    if (stopAtSeconds !== undefined && store.snapshot >= stopAtSeconds) {
      return () => {
        cleanupClockStoreIfIdle(intervalMs, store)
      }
    }

    const subscriber: ClockSubscriber = { notify: onStoreChange, stopAtSeconds }
    store.subscribers.add(subscriber)

    store.timer ??= window.setInterval(() => {
      const next = readNowSeconds()
      if (next === store.snapshot) return
      store.snapshot = next
      for (const entry of [...store.subscribers]) {
        entry.notify()
        if (entry.stopAtSeconds !== undefined && next >= entry.stopAtSeconds) {
          store.subscribers.delete(entry)
        }
      }
      cleanupClockStoreIfIdle(intervalMs, store)
    }, intervalMs)

    return () => {
      store.subscribers.delete(subscriber)
      cleanupClockStoreIfIdle(intervalMs, store)
    }
  }, [enabled, intervalMs, stopAtSeconds])

  const getSnapshot = useCallback(
    () => (enabled ? getClockStore(intervalMs).snapshot : 0),
    [enabled, intervalMs],
  )

  return useSyncExternalStore(
    enabled ? subscribe : noopSubscribe,
    enabled ? getSnapshot : zeroSnapshot,
    enabled ? getSnapshot : zeroSnapshot,
  )
}
