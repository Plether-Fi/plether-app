export type NavPillarId = 'overview' | 'markets' | 'macro' | 'hedge' | 'liquidity' | 'system' | 'divisions'

export interface NavSectionTab {
  to: string
  label: string
  shortLabel: string
  description: string
}

export interface NavPillar {
  id: NavPillarId
  label: string
  to: string
  tabs: readonly NavSectionTab[]
}

export const NAV_PILLARS: readonly NavPillar[] = [
  {
    id: 'overview',
    label: 'Overview',
    to: '/',
    tabs: [],
  },
  {
    id: 'markets',
    label: 'Markets',
    to: '/execution',
    tabs: [
      {
        to: '/execution',
        label: 'Execution & FAD Risk',
        shortLabel: 'Execution',
        description: 'Order reliability, FAD liquidation watchlist, protections & trade tape',
      },
      {
        to: '/oracle',
        label: 'Oracle & FX Calendar',
        shortLabel: 'Oracle',
        description: 'Pyth 6-feed FX basket admission, value-guards & FX freeze schedule',
      },
    ],
  },
  {
    id: 'macro',
    label: 'Macro',
    to: '/macro',
    tabs: [
      {
        to: '/macro',
        label: 'Events',
        shortLabel: 'Events',
        description: 'Compare PLXY reactions, replay a release or follow the next event live',
      },
      {
        to: '/macro/risk-scanner',
        label: 'Risk scanner',
        shortLabel: 'Risk scanner',
        description: 'Compare historical adverse moves for long and short USD exposure',
      },
    ],
  },
  {
    id: 'hedge',
    label: 'FX Sandbox',
    to: '/sandbox',
    tabs: [],
  },
  {
    id: 'liquidity',
    label: 'Liquidity',
    to: '/liquidity',
    tabs: [
      {
        to: '/liquidity',
        label: 'Solvency & LP Ops',
        shortLabel: 'LP Ops',
        description: 'Pool efficiency, solvency envelope, custody parity & epoch settlements',
      },
      {
        to: '/treasury',
        label: 'Treasury',
        shortLabel: 'Treasury',
        description: 'Protocol fee revenue, treasury balances & disbursements',
      },
    ],
  },
  {
    id: 'system',
    label: 'System',
    to: '/protocol',
    tabs: [
      {
        to: '/protocol',
        label: 'Protocol & Contracts',
        shortLabel: 'Protocol',
        description: 'Verified contract manifest, live risk parameters & safety controls',
      },
      {
        to: '/keepers',
        label: 'Keepers',
        shortLabel: 'Keepers',
        description: 'Permissionless keeper fleet, latency & bounties',
      },
      {
        to: '/trading-accounts',
        label: 'Trading Accounts',
        shortLabel: 'Accounts',
        description: 'ZeroDev Kernel v4 smart wallets, ETH vs. sponsored gas & ops',
      },
      {
        to: '/sponsored',
        label: 'Sponsored AA',
        shortLabel: 'Sponsored',
        description: 'ERC-4337 Paymaster runway & UserOp receipts',
      },
      {
        to: '/infra',
        label: 'AWS Infra',
        shortLabel: 'Infra',
        description: 'ECS workers, RDS pool, Nitro RPC & bundler health',
      },
    ],
  },
  {
    id: 'divisions',
    label: 'Divisions',
    to: '/divisions',
    tabs: [
      {
        to: '/divisions',
        label: 'Live Leaderboard',
        shortLabel: 'Leaderboard',
        description: 'Current weekly Divisions standings & live returns',
      },
      {
        to: '/results',
        label: 'Weekly Results',
        shortLabel: 'Results',
        description: 'Published weekly Divisions standings & tier awards',
      },
      {
        to: '/referrals',
        label: 'Referrals',
        shortLabel: 'Referrals',
        description: 'Silver+ affiliate links, top referrers & verified connections',
      },
      {
        to: '/register',
        label: 'Link Discord',
        shortLabel: 'Link Discord',
        description: 'Register a Trading Account & Discord handle for Divisions',
      },
      {
        to: '/methodology',
        label: 'Methodology',
        shortLabel: 'Methodology',
        description: 'Divisions scoring, qualification & tier rules',
      },
      {
        to: '/archive/september-2026',
        label: 'Sept 2026 Archive',
        shortLabel: 'Archive',
        description: 'Archived September 2026 trading competition results',
      },
    ],
  },
] as const

const pillarsById = Object.fromEntries(NAV_PILLARS.map(pillar => [pillar.id, pillar])) as Record<NavPillarId, NavPillar>

function normalizePath(pathname: string): string {
  const trimmed = pathname.trim()
  if (!trimmed || trimmed === '/') return '/'
  return trimmed.endsWith('/') ? trimmed.slice(0, -1) : trimmed
}

function matchesPrefix(pathname: string, prefix: string): boolean {
  return pathname === prefix || pathname.startsWith(`${prefix}/`)
}

/**
 * Deterministically maps every route in Plether Insights to its parent pillar
 * so the sticky header always displays an unambiguous active highlight.
 */
export function resolveActivePillar(pathname: string): NavPillar {
  const p = normalizePath(pathname)

  if (
    matchesPrefix(p, '/execution') ||
    matchesPrefix(p, '/oracle') ||
    matchesPrefix(p, '/wallets') ||
    matchesPrefix(p, '/tx')
  ) {
    return pillarsById.markets
  }

  if (matchesPrefix(p, '/macro')) return pillarsById.macro
  if (p === '/sandbox') return pillarsById.hedge

  if (matchesPrefix(p, '/liquidity') || matchesPrefix(p, '/treasury')) {
    return pillarsById.liquidity
  }

  if (
    matchesPrefix(p, '/protocol') ||
    matchesPrefix(p, '/keepers') ||
    matchesPrefix(p, '/trading-accounts') ||
    matchesPrefix(p, '/sponsored') ||
    matchesPrefix(p, '/infra')
  ) {
    return pillarsById.system
  }

  if (
    matchesPrefix(p, '/divisions') ||
    matchesPrefix(p, '/results') ||
    matchesPrefix(p, '/referrals') ||
    matchesPrefix(p, '/register') ||
    matchesPrefix(p, '/methodology') ||
    matchesPrefix(p, '/archive') ||
    matchesPrefix(p, '/competitions')
  ) {
    return pillarsById.divisions
  }

  return pillarsById.overview
}

/**
 * Returns the Tier-2 section tabs to display flush below the header when on a
 * pillar's section pages, or an empty array on Overview and drill-down detail
 * pages (which render PageBreadcrumbBar instead).
 */
export function resolveSectionSubNav(pathname: string): {
  pillar: NavPillar
  activeTab: NavSectionTab | null
  show: boolean
} {
  const p = normalizePath(pathname)
  const pillar = resolveActivePillar(p)
  if (pillar.tabs.length === 0) {
    return { pillar, activeTab: null, show: false }
  }
  const activeTab = pillar.tabs.find((tab) => tab.to === p) ?? null
  return { pillar, activeTab, show: activeTab !== null }
}

function shortRouteId(raw: string): string {
  const trimmed = raw.trim()
  if (trimmed.length <= 14) return trimmed
  return `${trimmed.slice(0, 6)}…${trimmed.slice(-4)}`
}

/**
 * Resolves a route-specific browser document title so sub-routes never retain
 * stale titles after client-side navigation.
 */
export function resolveRouteTitle(pathname: string): string {
  const p = normalizePath(pathname)
  const suffix = 'Plether Insights'

  if (p === '/') return `${suffix} — Protocol Command Center`
  if (p === '/execution') return `Execution & FAD Risk — ${suffix}`
  if (p === '/macro') return `Macro Events — ${suffix}`
  if (p === '/macro/risk-scanner') return `Macro Risk Scanner — ${suffix}`
  if (p === '/macro/methodology') return `Macro Methodology — ${suffix}`
  if (p === '/macro/nfp') return `US Nonfarm Payrolls (NFP) — Plether Macro — ${suffix}`
  if (p === '/macro/cpi') return `US Consumer Price Index (CPI) — Plether Macro — ${suffix}`
  if (p === '/macro/pce') return `US PCE Price Index — Plether Macro — ${suffix}`
  if (p === '/macro/gdp') return `US Real GDP — Plether Macro — ${suffix}`
  if (p === '/macro/ppi') return `US Producer Price Index (PPI) — Plether Macro — ${suffix}`
  if (p === '/macro/fomc') return `Federal Reserve Rate Decision (FOMC) — Plether Macro — ${suffix}`
  if (p === '/macro/ecb') return `ECB Monetary Policy Decision — Plether Macro — ${suffix}`
  if (p === '/macro/boj') return `Bank of Japan Policy Decision — Plether Macro — ${suffix}`
  if (p.startsWith('/macro/')) {
    const slug = decodeURIComponent(p.slice('/macro/'.length))
    if (/^(?:nfp|cpi|ppi|pce|gdp|fomc|ecb|boj)-\d{4}-\d{2}-\d{2}(?:-[a-z0-9]+)*$/.test(slug)) {
      const [series, year, month, day] = slug.split('-')
      const labels: Record<string, string> = {
        nfp: 'US Payrolls (NFP)',
        cpi: 'US CPI',
        ppi: 'US PPI',
        pce: 'US PCE',
        gdp: 'US GDP',
        fomc: 'FOMC',
        ecb: 'ECB',
        boj: 'BoJ',
      }
      const label = labels[series] ?? series.toUpperCase()
      return `${label} ${year}-${month}-${day} — Plether Macro — ${suffix}`
    }
    return `Macro Event ${slug} — ${suffix}`
  }
  if (p === '/sandbox') return `FX Sandbox — ${suffix}`
  if (p === '/oracle') return `Oracle & FX Calendar — ${suffix}`
  if (p.startsWith('/oracle/updates/')) {
    const id = decodeURIComponent(p.slice('/oracle/updates/'.length))
    return `Oracle Update #${id} — ${suffix}`
  }
  if (p.startsWith('/oracle/feeds/')) {
    const id = decodeURIComponent(p.slice('/oracle/feeds/'.length))
    return `Pyth Feed ${shortRouteId(id)} — ${suffix}`
  }
  if (p === '/liquidity') return `Solvency & LP Ops — ${suffix}`
  if (p.startsWith('/liquidity/epochs/')) {
    const epoch = decodeURIComponent(p.slice('/liquidity/epochs/'.length))
    return `LP Epoch #${epoch} — ${suffix}`
  }
  if (p === '/treasury') return `Treasury & Revenue — ${suffix}`
  if (p === '/protocol') return `Protocol & Contracts — ${suffix}`
  if (p.startsWith('/protocol/contracts/')) {
    const id = decodeURIComponent(p.slice('/protocol/contracts/'.length))
    return `Contract ${id} — ${suffix}`
  }
  if (p === '/keepers') return `Keepers — ${suffix}`
  if (p.startsWith('/keepers/')) {
    const addr = decodeURIComponent(p.slice('/keepers/'.length))
    return `Keeper ${shortRouteId(addr)} — ${suffix}`
  }
  if (p === '/trading-accounts') return `Trading Accounts — ${suffix}`
  if (p.startsWith('/trading-accounts/')) {
    const addr = decodeURIComponent(p.slice('/trading-accounts/'.length))
    return `Smart Account ${shortRouteId(addr)} — ${suffix}`
  }
  if (p === '/sponsored') return `Sponsored AA — ${suffix}`
  if (p === '/infra') return `AWS Infrastructure — ${suffix}`
  if (p.startsWith('/wallets/')) {
    const parts = p.split('/').filter(Boolean)
    const addr = decodeURIComponent(parts[1] ?? '')
    if (parts[2] === 'positions' && parts[3]) {
      return `Position ${decodeURIComponent(parts[3])} — ${suffix}`
    }
    return `Trading Account ${shortRouteId(addr)} — ${suffix}`
  }
  if (p.startsWith('/tx/')) {
    const hash = decodeURIComponent(p.slice('/tx/'.length))
    return `Transaction ${shortRouteId(hash)} — ${suffix}`
  }
  if (p === '/divisions') return `Divisions Leaderboard — ${suffix}`
  if (p.startsWith('/divisions/wallets/')) {
    const addr = decodeURIComponent(p.slice('/divisions/wallets/'.length))
    return `Divisions ${shortRouteId(addr)} — ${suffix}`
  }
  if (p === '/results') return `Weekly Results — ${suffix}`
  if (p === '/referrals') return `Referrals — ${suffix}`
  if (p === '/register') return `Link Discord & Wallet — ${suffix}`
  if (p === '/methodology') return `Divisions Methodology — ${suffix}`
  if (p === '/archive/september-2026') return `Sept 2026 Archive — ${suffix}`
  if (p === '/archive/september-2026/methodology') return `Sept 2026 Methodology — ${suffix}`
  if (p.startsWith('/competitions/')) {
    const parts = p.split('/').filter(Boolean)
    const addr = parts[3] ? decodeURIComponent(parts[3]) : ''
    return addr ? `Competition ${shortRouteId(addr)} — ${suffix}` : `Competition Archive — ${suffix}`
  }

  return `Page Not Found — ${suffix}`
}
