const TESTNET_HOSTS = new Set([
  'app.sepolia.plether.com',
  'sepolia.plether.com',
  'plether-testnet.pages.dev',
])

const LOCAL_HOSTS = new Set(['localhost', '127.0.0.1'])
const TESTNET_CHAIN_IDS = new Set([11155111, 421614])
const DEFAULT_DEV_CHAIN_ID = 11155111

function parseChainId(value: string | undefined): number {
  const parsed = Number(value)
  return Number.isInteger(parsed) ? parsed : DEFAULT_DEV_CHAIN_ID
}

export function isSepoliaDeployment(
  hostname = typeof window === 'undefined' ? '' : window.location.hostname,
  defaultChainId = parseChainId(import.meta.env.VITE_DEFAULT_CHAIN_ID as string | undefined)
): boolean {
  const normalized = hostname.toLowerCase()
  if (TESTNET_HOSTS.has(normalized)) return true
  if (LOCAL_HOSTS.has(normalized)) return TESTNET_CHAIN_IDS.has(defaultChainId)
  return false
}
