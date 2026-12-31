import { MOCK_USDC } from '../competitionRules.ts'
import type { LiveDivisions } from '../divisions/query'
import { TIERS } from '../divisions/rules.ts'
import type { DivisionPublication } from '../divisions/types'
import type { DivisionsWalletContextResponse } from '../divisions/walletContext'
import { networkInfo, percent, ratioPercent, traderName } from './format.ts'
import { utc } from './frame.ts'
import type { DivisionShareCardData, SummaryCard } from './types'

export function weekId(startsAt?: string | null) {
  const seconds = Date.parse(startsAt ?? '') / 1000
  return Number.isSafeInteger(seconds) && seconds > 0 ? seconds : null
}

function asset(symbol?: string) {
  return symbol === 'USDC' ? MOCK_USDC : symbol
}

export function liveDivision(
  address: string, live?: LiveDivisions | null, context?: Partial<DivisionsWalletContextResponse> | null,
): DivisionShareCardData | null {
  const account = address.toLowerCase()
  const weekStart = weekId(live?.weekStartsAt)
  if (live?.status !== 'ready' || !weekStart || !Array.isArray(live.standings)) return null
  const row = live.standings.find(item => item.address.toLowerCase() === account)
  if (!row) return null
  const snapshot = context?.liveWeek?.weekStart === weekStart ? context.liveWeek : null
  const bridge = snapshot?.equityBridge
  const exact = ratioPercent(bridge?.weeklyPnlAssets, bridge?.adjustedEquityAssets)
  // Bps may round a tiny move to zero. A missing equity bridge never proves qualification.
  const bps = row.weeklyReturnBps
  const weeklyReturnPct = bps == null ? exact : bps === 0 && exact != null ? exact : bps / 100
  const qualifying = row.activeDays < 2 || (row.weeklyReturnBps != null && row.weeklyReturnBps < 0)
    ? false : exact == null ? null : exact > 0
  const release = live.scoringRelease
  return {
    ...networkInfo(context?.network), account, kind: 'division', provisional: true,
    traderLabel: traderName(account, row.discordUsername ?? context?.identity?.discordUsername),
    releaseVersion: release?.version ?? snapshot?.releaseVersion,
    assetSymbol: asset(release?.assetSymbol ?? snapshot?.assetSymbol ?? context?.network?.settlementAssetSymbol),
    weekLabel: 'Week of ' + (utc(live.weekStartsAt)?.date ?? 'unknown'), weekStart,
    rank: row.rank, activeDays: row.activeDays, qualifying,
    weeklyReturnPct, weeklyReturnLabel: percent(weeklyReturnPct),
  }
}

export function publishedDivision(
  address: string, publication?: Partial<DivisionPublication> | null, context?: Partial<DivisionsWalletContextResponse> | null,
  week?: number | null,
): DivisionShareCardData | null {
  const account = address.toLowerCase()
  const record = Array.isArray(publication?.standings)
    ? publication.standings.find(item => item.address.toLowerCase() === account) : null
  const history = !publication && Array.isArray(context?.history)
    ? context.history.find(item => !week || (weekId(item.weekStartsAt) ?? item.weekStart) === week) : null
  const row = record ?? history
  const weekStart = weekId(publication?.week?.startsAt ?? history?.weekStartsAt) ?? history?.weekStart
  if (!row || !weekStart || (week && weekStart !== week) || publication?.migratedFromSepolia) return null
  const snapshot = context?.publishedWeek?.weekStart === weekStart ? context.publishedWeek : null
  const release = publication?.scoringRelease
  const weekClosesAt = publication?.week?.closesAt ?? history?.weekClosesAt
  const closes = utc(weekClosesAt)
  const weeklyReturnPct = ratioPercent(row.weeklyPnlAssets, row.adjustedEquityAssets)
  const symbol = asset(release?.assetSymbol ?? snapshot?.assetSymbol)
  return {
    ...networkInfo(context?.network), account, kind: 'division', provisional: false,
    traderLabel: traderName(account, row.displayName ?? context?.identity?.discordUsername),
    releaseVersion: release?.version ?? snapshot?.releaseVersion,
    assetSymbol: symbol, tier: TIERS.find(tier => tier === row.tier), rank: row.rank,
    qualifying: row.qualifying, activeDays: row.activeDays, movement: row.movement,
    weekClosesAt, weeklyReturnPct, weeklyReturnLabel: percent(weeklyReturnPct),
    // A cross-release history fallback may lack the scoring token. Omit the amount then.
    weeklyPnlAssets: symbol ? row.weeklyPnlAssets : null, weekStart,
    weekLabel: closes ? 'Ended ' + closes.date : 'Week of ' + (utc(new Date(weekStart * 1000).toISOString())?.date ?? 'unknown'),
  }
}

export function resultsCard(publication?: Partial<DivisionPublication> | null, week?: number | null): SummaryCard | null {
  if (!Array.isArray(publication?.standings) || !publication.week?.closesAt ||
    (week && weekId(publication.week.startsAt) !== week)) return null
  const rows = publication.standings
  const ranked = rows.filter(row => row.rank != null).length
  const qualified = rows.filter(row => row.qualifying).length
  const promoted = rows.filter(row => row.movement === 'promoted').length
  const count = (n: number) => n.toLocaleString('en-US')
  return {
    kind: 'summary', section: 'Divisions', title: 'Published results',
    stamp: 'Ended ' + (utc(publication.week.closesAt)?.date ?? 'unknown'),
    value: publication.migratedFromSepolia ? 'Starting badges' : count(ranked) + ' ranked',
    caption: publication.migratedFromSepolia ? 'Migrated from Arbitrum Sepolia' : count(qualified) + ' qualified · ' + count(promoted) + ' promoted',
  }
}
