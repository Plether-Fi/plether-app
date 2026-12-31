import { english, type MessageId, type Translate } from '../i18n'
import type { MacroCatalystKey } from '../macro/types'

export type NavPillarId = 'overview' | 'markets' | 'macro' | 'hedge' | 'liquidity' | 'system' | 'divisions'

export interface NavSectionTab {
  to: string
  labelId: MessageId
  shortLabelId: MessageId
  descriptionId: MessageId
}

export interface NavPillar {
  id: NavPillarId
  labelId: MessageId
  to: string
  tabs: readonly NavSectionTab[]
}

export const NAV_PILLARS: readonly NavPillar[] = [
  {
    id: 'overview',
    labelId: 'shell.pillar.overview',
    to: '/',
    tabs: [],
  },
  {
    id: 'markets',
    labelId: 'shell.pillar.markets',
    to: '/execution',
    tabs: [
      {
        to: '/execution',
        labelId: 'shell.tab.execution',
        shortLabelId: 'shell.compact.execution',
        descriptionId: 'shell.description.execution',
      },
      {
        to: '/oracle',
        labelId: 'shell.tab.oracle',
        shortLabelId: 'shell.compact.oracle',
        descriptionId: 'shell.description.oracle',
      },
    ],
  },
  {
    id: 'macro',
    labelId: 'shell.pillar.macro',
    to: '/macro',
    tabs: [
      {
        to: '/macro',
        labelId: 'shell.tab.events',
        shortLabelId: 'shell.compact.events',
        descriptionId: 'shell.description.events',
      },
      {
        to: '/macro/risk-scanner',
        labelId: 'shell.tab.scanner',
        shortLabelId: 'shell.compact.scanner',
        descriptionId: 'shell.description.scanner',
      },
    ],
  },
  {
    id: 'hedge',
    labelId: 'shell.pillar.hedge',
    to: '/sandbox',
    tabs: [],
  },
  {
    id: 'liquidity',
    labelId: 'shell.pillar.liquidity',
    to: '/liquidity',
    tabs: [
      {
        to: '/liquidity',
        labelId: 'shell.tab.liquidity',
        shortLabelId: 'shell.compact.liquidity',
        descriptionId: 'shell.description.liquidity',
      },
      {
        to: '/treasury',
        labelId: 'shell.tab.treasury',
        shortLabelId: 'shell.compact.treasury',
        descriptionId: 'shell.description.treasury',
      },
    ],
  },
  {
    id: 'system',
    labelId: 'shell.pillar.system',
    to: '/protocol',
    tabs: [
      {
        to: '/protocol',
        labelId: 'shell.tab.protocol',
        shortLabelId: 'shell.compact.protocol',
        descriptionId: 'shell.description.protocol',
      },
      {
        to: '/keepers',
        labelId: 'shell.tab.keepers',
        shortLabelId: 'shell.compact.keepers',
        descriptionId: 'shell.description.keepers',
      },
      {
        to: '/trading-accounts',
        labelId: 'shell.tab.accounts',
        shortLabelId: 'shell.compact.accounts',
        descriptionId: 'shell.description.accounts',
      },
      {
        to: '/sponsored',
        labelId: 'shell.tab.sponsored',
        shortLabelId: 'shell.compact.sponsored',
        descriptionId: 'shell.description.sponsored',
      },
      {
        to: '/infra',
        labelId: 'shell.tab.infra',
        shortLabelId: 'shell.compact.infra',
        descriptionId: 'shell.description.infra',
      },
    ],
  },
  {
    id: 'divisions',
    labelId: 'shell.pillar.divisions',
    to: '/divisions',
    tabs: [
      {
        to: '/divisions',
        labelId: 'shell.tab.divisions',
        shortLabelId: 'shell.compact.divisions',
        descriptionId: 'shell.description.divisions',
      },
      {
        to: '/results',
        labelId: 'shell.tab.results',
        shortLabelId: 'shell.compact.results',
        descriptionId: 'shell.description.results',
      },
      {
        to: '/referrals',
        labelId: 'shell.tab.referrals',
        shortLabelId: 'shell.compact.referrals',
        descriptionId: 'shell.description.referrals',
      },
      {
        to: '/register',
        labelId: 'shell.tab.register',
        shortLabelId: 'shell.compact.register',
        descriptionId: 'shell.description.register',
      },
      {
        to: '/methodology',
        labelId: 'shell.tab.methodology',
        shortLabelId: 'shell.compact.methodology',
        descriptionId: 'shell.description.methodology',
      },
      {
        to: '/archive/september-2026',
        labelId: 'shell.tab.archive',
        shortLabelId: 'shell.compact.archive',
        descriptionId: 'shell.description.archive',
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

const pageTitles: Partial<Record<string, MessageId>> = {
  '/execution': 'shell.tab.execution',
  '/macro': 'shell.title.macro',
  '/macro/risk-scanner': 'shell.title.scanner',
  '/macro/methodology': 'shell.title.macroMethodology',
  '/sandbox': 'shell.pillar.hedge',
  '/oracle': 'shell.tab.oracle',
  '/liquidity': 'shell.tab.liquidity',
  '/treasury': 'shell.title.treasury',
  '/protocol': 'shell.tab.protocol',
  '/keepers': 'shell.tab.keepers',
  '/trading-accounts': 'shell.tab.accounts',
  '/sponsored': 'shell.tab.sponsored',
  '/infra': 'shell.title.infra',
  '/divisions': 'shell.title.divisions',
  '/results': 'shell.tab.results',
  '/referrals': 'shell.tab.referrals',
  '/register': 'shell.title.register',
  '/methodology': 'shell.title.methodology',
  '/archive/september-2026': 'shell.tab.archive',
  '/archive/september-2026/methodology': 'shell.title.archiveMethodology',
}

export const macroSeriesNames = {
  nfp: { full: 'shell.series.nfp', short: 'shell.series.nfpShort' },
  cpi: { full: 'shell.series.cpi', short: 'shell.series.cpiShort' },
  pce: { full: 'shell.series.pce', short: 'shell.series.pceShort' },
  gdp: { full: 'shell.series.gdp', short: 'shell.series.gdpShort' },
  ppi: { full: 'shell.series.ppi', short: 'shell.series.ppiShort' },
  fomc: { full: 'shell.series.fomc', short: 'shell.series.fomcShort' },
  ecb: { full: 'shell.series.ecb', short: 'shell.series.ecbShort' },
  boj: { full: 'shell.series.boj', short: 'shell.series.bojShort' },
} satisfies Record<MacroCatalystKey, { full: MessageId; short: MessageId }>

function isSeries(key: string): key is MacroCatalystKey {
  return Object.hasOwn(macroSeriesNames, key)
}

// A malformed percent escape in a pasted URL must not break the header.
function decodeSegment(value: string) {
  try {
    return decodeURIComponent(value)
  } catch {
    return value
  }
}

function pageName(path: string, t: Translate, fmt: typeof english.fmt): string {
  const title = pageTitles[path]
  if (title) return t(title)

  if (path.startsWith('/macro/')) {
    const slug = decodeSegment(path.slice('/macro/'.length))
    if (isSeries(slug)) return t('shell.title.series', { name: t(macroSeriesNames[slug].full) })
    const match = /^([a-z]+)-(\d{4}-\d{2}-\d{2})(?:-[a-z0-9]+)*$/.exec(slug)
    if (match && isSeries(match[1])) {
      return t('shell.title.release', { name: t(macroSeriesNames[match[1]].short), date: fmt.calendarDay(match[2]) })
    }
    return t('shell.title.event', { slug })
  }

  const [, section, id = '', child, detail] = path.split('/')
  const shortId = shortRouteId(decodeSegment(id))
  if (section === 'oracle' && child) {
    if (id === 'updates') return t('shell.title.update', { id: decodeSegment(child) })
    if (id === 'feeds') return t('shell.title.feed', { id: shortRouteId(decodeSegment(child)) })
  }
  if (section === 'liquidity' && id === 'epochs' && child) {
    return t('shell.title.epoch', { epoch: decodeSegment(child) })
  }
  if (section === 'protocol' && id === 'contracts' && child) {
    return t('shell.title.contract', { id: decodeSegment(child) })
  }
  if (section === 'keepers' && id) return t('shell.title.keeper', { address: shortId })
  if (section === 'trading-accounts' && id) return t('shell.title.smartAccount', { address: shortId })
  if (section === 'wallets' && id) {
    if (child === 'positions' && detail) return t('shell.title.position', { id: decodeSegment(detail) })
    return t('shell.title.wallet', { address: shortId })
  }
  if (section === 'tx' && id) return t('shell.title.transaction', { hash: shortId })
  if (section === 'divisions' && id === 'wallets' && child) {
    return t('shell.title.divisionsWallet', { address: shortRouteId(decodeSegment(child)) })
  }
  if (section === 'competitions' && id) {
    return detail
      ? t('shell.title.competition', { address: shortRouteId(decodeSegment(detail)) })
      : t('shell.title.competitionArchive')
  }
  return t('shell.title.notFound')
}

export function resolveRouteTitle(pathname: string, t: Translate = english.t, fmt = english.fmt): string {
  const path = normalizePath(pathname)
  if (path === '/') return t('shell.title.overview')
  return t('shell.title.page', { page: pageName(path, t, fmt) })
}
