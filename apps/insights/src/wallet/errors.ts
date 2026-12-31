export class WalletChangedError extends Error {}

export function walletRequestRejected(error: unknown): boolean {
  if (!error || typeof error !== 'object') return false
  if ('code' in error && error.code === 4001) return true
  return error instanceof Error && (error.name === 'UserRejectedRequestError'
    || /user rejected|rejected the request/i.test(error.message))
}
