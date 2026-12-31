import { useLayoutEffect, useRef } from 'react'
import { WalletChangedError } from './errors'

// Capture the wallet before requesting a challenge. A locale switch must
// preserve the attempt, but even a temporary account change invalidates it.
export function useSigningGuard(address: string | undefined, chainId: number | undefined, ready: boolean) {
  const owner = address?.toLowerCase()
  const revision = useRef(0)
  useLayoutEffect(() => {
    return () => { revision.current += 1 }
  }, [owner, chainId, ready])

  return function startAttempt() {
    const started = revision.current
    return function assertCurrentWallet() {
      if (!ready || !owner || revision.current !== started) throw new WalletChangedError()
    }
  }
}
