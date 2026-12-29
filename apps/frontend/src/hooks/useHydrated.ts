import { useSyncExternalStore } from 'react'

const subscribe = () => () => { /* The browser snapshot never changes. */ }

// Use the public snapshot during SSR and hydration only. Client navigation
// and the development server can use browser state on the first render.
export function useHydrated() {
  return useSyncExternalStore(subscribe, () => true, () => false)
}
