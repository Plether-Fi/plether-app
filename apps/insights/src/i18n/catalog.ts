import { urls } from './catalogAssets'
import formats from './formats/en.json'
import shared from './shared/en.json'
import shell from './shell/en.json'
import { enabledLocales, isTranslation, type Locale, type Translation } from './locales'
import type { MessageFormatElement } from '@formatjs/icu-messageformat-parser'

export const defaults = { ...formats, ...shared, ...shell }
export type MessageId = keyof typeof defaults
// Each group lists the feature and every shared view it can mount. Keep
// dependencies explicit so a new dashboard never pulls unrelated catalogs.
const groups = {
  shell: [],
  sandbox: ['sandbox'],
  overview: ['overview', 'results'],
  results: ['results'],
  methodology: ['methodology', 'results'],
  register: ['registration'],
  referrals: ['referrals', 'results', 'analytics'],
  divisions: ['divisions', 'results'],
  divisionWallet: ['divisionWallet', 'results', 'sharing', 'analytics'],
  execution: ['execution', 'analytics', 'sharing'],
  oracle: ['oracle', 'analytics', 'sharing'],
  wallet: ['wallet', 'registry', 'analytics', 'results', 'sharing'],
  position: ['position', 'wallet', 'analytics', 'sharing'],
  transaction: ['transaction', 'liquidation', 'analytics', 'sharing'],
  liquidity: ['liquidity', 'analytics', 'sharing'],
  treasury: ['treasury', 'analytics'],
  protocol: ['protocol', 'registry', 'analytics', 'sharing'],
  contracts: ['contracts', 'registry', 'analytics'],
  keepers: ['keepers', 'analytics'],
  accounts: ['accounts', 'analytics'],
  sponsored: ['sponsored', 'analytics'],
  infra: ['infra', 'analytics'],
  archive: ['archive', 'analytics'],
  archiveRules: ['archiveRules'],
  macro: ['macro', 'sharing', 'analytics'],
  macroRules: ['macroRules'],
} as const
type Group = keyof typeof groups
type Domain = 'formats' | 'shared' | 'shell' | typeof groups[Group][number]
type Catalog = Record<string, string>
export type Messages = Catalog | Record<string, MessageFormatElement[]>

const fixtures = import.meta.env.DEV && import.meta.env.MODE === 'test'
  ? import.meta.glob<Catalog>('./*/*-*.json', { import: 'default', eager: true })
  : null
const pending = new Map<string, Promise<Catalog>>()

async function fetchDomain(domain: Domain, path: string): Promise<Catalog> {
  if (fixtures?.[path]) return fixtures[path]
  if (!urls[path]) throw new Error('Missing catalog asset')
  const response = await fetch(urls[path], { signal: AbortSignal.timeout(10_000) })
  if (!response.ok) throw new Error('Catalog unavailable')
  const json: unknown = await response.json()
  if (!json || typeof json !== 'object' || Array.isArray(json)) throw new Error('Invalid catalog')
  const messages: Catalog = {}
  for (const [id, message] of Object.entries(json)) {
    if (id.startsWith(domain + '.') && typeof message === 'string' && message.trim()) messages[id] = message
  }
  if (!Object.keys(messages).length) throw new Error('Empty catalog')
  return messages
}

function loadDomain(locale: Translation, domain: Domain) {
  const path = './' + domain + '/' + locale + '.json'
  let request = pending.get(path)
  if (!request) {
    request = fetchDomain(domain, path).catch((error: unknown) => {
      pending.delete(path)
      throw error
    })
    pending.set(path, request)
  }
  return request
}

export function routeCatalog(pathname: string): Group {
  const [, root, section, detail] = pathname.toLowerCase().split('/')
  switch (root) {
    case '': return 'overview'
    case 'sandbox': case 'hedge': return 'sandbox'
    case 'wallets': return detail === 'positions' ? 'position' : 'wallet'
    case 'tx': return 'transaction'
    case 'protocol': return detail ? 'contracts' : 'protocol'
    case 'trading-accounts': return 'accounts'
    case 'execution': case 'oracle': case 'liquidity': case 'treasury':
    case 'keepers': case 'sponsored': case 'infra': return root
    case 'divisions': return detail ? 'divisionWallet' : 'divisions'
    case 'referrals': return root
    case 'register': return 'register'
    case 'results': case 'methodology': return root
    case 'competitions': return 'archive'
    case 'archive': return detail === 'methodology' ? 'archiveRules' : 'archive'
    case 'macro': return section === 'methodology' ? 'macroRules' : 'macro'
    default: return 'shell'
  }
}

export async function loadCatalog(locale: Locale, group: Group): Promise<Messages> {
  // The pseudolocales transform a feature's source on first use.
  if (!isTranslation(locale) || !enabledLocales.includes(locale)) return defaults
  const domains: Domain[] = ['formats', 'shared', 'shell', ...groups[group]]
  const messages = await Promise.all(domains.map(domain => loadDomain(locale, domain)))
  return messages.reduce((all, next) => ({ ...all, ...next }), {})
}
