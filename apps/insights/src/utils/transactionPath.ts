export function isValidTradeIdParam(value: unknown): value is string {
  return typeof value === 'string' && /^0x[0-9a-fA-F]{64}:\d{1,12}$/.test(value)
}

export function isValidLogIndexParam(value: unknown): value is string {
  return typeof value === 'string' && /^\d{1,12}$/.test(value)
}

export function extractLogIndex(eventId: string | null | undefined): string | null {
  if (!eventId) return null
  const colonIdx = eventId.lastIndexOf(':')
  if (colonIdx < 0) return null
  const suffix = eventId.slice(colonIdx + 1)
  return isValidLogIndexParam(suffix) ? suffix : null
}

export function transactionPath(txHash: string, eventId?: string | null): string {
  const logIndex = extractLogIndex(eventId)
  const base = `/tx/${txHash.toLowerCase()}`
  return logIndex ? `${base}?log=${logIndex}` : base
}
