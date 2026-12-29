import { matchPath } from 'react-router-dom'

// Never use location.pathname, document.title or a matched parameter as a label.
// New routes stay anonymous until added here, including unknown 404 paths.
const routes = {
  '/': 'Overview',
  '/execution': 'Execution',
  '/macro': 'Macro events',
  '/macro/risk-scanner': 'Risk Scanner',
  '/macro/methodology': 'Macro methodology',
  '/sandbox': 'FX Sandbox',
  '/oracle': 'Oracle',
  '/oracle/updates/:id': 'Oracle update',
  '/oracle/feeds/:feedId': 'Oracle feed',
  '/liquidity': 'Liquidity',
  '/liquidity/epochs/:epoch': 'Liquidity epoch',
  '/keepers': 'Keepers',
  '/keepers/:address': 'Keeper detail',
  '/sponsored': 'Sponsored operations',
  '/trading-accounts': 'Trading accounts',
  '/trading-accounts/:address': 'Trading account',
  '/treasury': 'Treasury',
  '/protocol': 'Protocol',
  '/protocol/contracts/:contractId': 'Contract',
  '/infra': 'Infrastructure',
  '/wallets/:address': 'Wallet',
  '/wallets/:address/positions/:positionId': 'Position',
  '/tx/:txHash': 'Transaction',
  '/divisions': 'Divisions',
  '/divisions/wallets/:address': 'Divisions wallet',
  '/results': 'Weekly results',
  '/referrals': 'Referrals',
  '/register': 'Registration',
  '/archive/september-2026': 'Competition archive',
  '/archive/september-2026/methodology': 'Archive methodology',
  '/competitions/:slug/wallets/:address': 'Competition wallet',
  '/methodology': 'Divisions methodology',
} as const

export interface Page {
  path: string
  page: string
  macro_surface?: string
}

export function pageFor(pathname: string): Page {
  const match = Object.entries(routes).find(([path]) => matchPath(path, pathname))
  if (match) {
    const [path, page] = match
    if (path === '/macro') return { path, page, macro_surface: 'hub' }
    if (path === '/macro/risk-scanner') return { path, page, macro_surface: 'risk' }
    return { path, page }
  }
  const macro = /^\/macro\/(nfp|cpi|ppi|pce|gdp|fomc|ecb|boj)(-\d{4}-\d{2}-\d{2}(?:-[a-z0-9]+)*)?\/?$/.exec(pathname)
  if (macro) {
    return {
      path: macro[2] ? '/macro/:event' : '/macro/:series',
      page: macro[2] ? 'Macro release' : 'Macro series',
      macro_surface: macro[1],
    }
  }
  return { path: '/unknown', page: 'Unknown page' }
}

export function referral(raw: string) {
  try {
    const { protocol, hostname } = new URL(raw)
    if ((protocol === 'https:' || protocol === 'http:') &&
      /^[a-z0-9.-]+$/.test(hostname) && !/0x[a-f0-9]{40}|[a-f0-9]{64}/i.test(hostname)) {
      return { $referring_domain: hostname, $referrer: `${protocol}//${hostname}/` }
    }
  } catch { /* Empty and invalid referrers count as direct. */ }
  return { $referring_domain: '$direct', $referrer: '$direct' }
}
