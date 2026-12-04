// Slippage settings
export const MAX_SLIPPAGE = 1.0 // 1% protocol max
export const DEFAULT_SLIPPAGE = 0.5

// Price impact settings
export const MAX_PRICE_IMPACT = 5.0 // 5% max allowed
export const DEFAULT_MAX_PRICE_IMPACT = 2.0 // 2% default threshold

// Local storage keys
export const STORAGE_KEYS = {
  SETTINGS: 'plether_settings',
  SLIPPAGE: 'plether_slippage',
  PENDING_TXS: 'plether_pending_txs',
} as const
