export type Persistence = 'browser' | 'tab' | 'memory'

const stores = [
  { get: () => window.localStorage, scope: 'browser' },
  { get: () => window.sessionStorage, scope: 'tab' },
] as const

export function readStored<T>(key: string, parse: (raw: string) => T | null, fallback: T) {
  let available: Persistence = 'memory'
  // Only a failed local write leaves a tab override. It can be more recent
  // than the local record when the browser's persistent quota is full.
  for (const { get, scope } of [...stores].reverse()) {
    try {
      const raw = get().getItem(key)
      available = scope
      const saved = raw === null ? null : parse(raw)
      if (saved !== null) return { value: saved, scope }
    } catch { /* Missing or blocked storage and older data are safe to ignore. */ }
  }
  return { value: fallback, scope: available }
}

export function saveStored(key: string, value: string, clear = false): Persistence {
  for (const { get, scope } of stores) {
    try {
      const store = get()
      if (clear && scope === 'browser') store.removeItem(key)
      else store.setItem(key, value)
      if (scope === 'browser') {
        try { window.sessionStorage.removeItem(key) } catch { /* Already saved locally. */ }
      }
      return scope
    } catch { /* Preferences still work in memory when storage is disabled. */ }
  }
  return 'memory'
}
