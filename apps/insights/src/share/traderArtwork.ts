import { getOfficialBadgePaths } from '../divisions/badgeArtwork.ts'
import { lifecyclePoints, ratioPercent } from './format.ts'
import { INK, signedColor, SUBTLE, utc, WARNING } from './frame.ts'
import { join, sideColor, type Artwork, type CardLayout } from './layout.ts'
import type {
  AccountShareCardData, DivisionShareCardData, OpenTradeShareCardData, PositionLifecycleShareCardData,
  PositionShareCardData, ReturnOnlyShareCardData, TradeShareCardData,
} from './types'

export function accountArtwork(data: AccountShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, line, pair, numbers, copy, i18n } = layout
  const { stamp, source } = layout.stamp(data, data.observedAt)
  const pnl = numbers.assets(data.realizedPnlAssets, data.assetSymbol, true)
  const balance = numbers.assets(data.accountBalanceAssets, data.assetSymbol, false, true)
  const count = data.totalTrades
  const fills = count == null ? '' : i18n?.t('sharing.fills', { count }) ?? count.toLocaleString('en-US') + (count === 1 ? ' fill' : ' fills')
  const detail = i18n?.t('sharing.balance', { balance }) ?? 'Settlement balance ' + balance
  const title = copy('sharing.card.realized')
  const costs = copy('sharing.beforeCosts')
  return {
    section: i18n?.t('analytics.account') ?? 'Account', stamp,
    body: heading(title, { tag: data.traderLabel }) + figure(pnl, signedColor(Number(data.realizedPnlAssets))) +
      pair(detail, fills, 492) + line(costs, 568, 40),
    text: join(data.traderLabel, i18n?.t('sharing.realized', { amount: pnl }) ?? title + ' ' + pnl, costs, detail, fills, source),
  }
}

export function privateArtwork(data: ReturnOnlyShareCardData, { figure, heading, line, numbers, copy }: CardLayout): Artwork {
  const open = data.basis === 'posted margin'
  const title = copy(open ? 'sharing.card.unrealizedReturn' : 'sharing.card.closeReturn')
  const value = numbers.rate(data.returnPct)
  const detail = copy(open ? 'sharing.card.onMargin' : 'sharing.card.onNotional')
  const stamp = data.testnet ? 'Sepolia' : ''
  const costs = copy('sharing.beforeCosts')
  return {
    section: copy('sharing.card.perps'), stamp,
    body: heading(title) + figure(value, signedColor(data.returnPct), 356, 158) +
      line(detail, 496, 52, INK) + line(costs, 570, 40),
    text: join(title + ' ' + value, detail, costs, stamp),
  }
}

type Receipt = TradeShareCardData | OpenTradeShareCardData | PositionShareCardData | PositionLifecycleShareCardData

function receiptTitle(data: Receipt, { i18n }: CardLayout) {
  const side = data.side === 'long' || data.side === 'short' ? data.side : ''
  const action = data.kind === 'position_lifecycle' ? data.status[0].toUpperCase() + data.status.slice(1)
    : data.kind === 'position' ? 'Open' : data.action
  if (!i18n) return join(side ? action + ' ' + side : action, data.market)
  const label = action === 'Open fill' ? i18n.t('sharing.openFill') : action === 'Close fill' ? i18n.t('sharing.closeFill')
    : action === 'Increased' ? i18n.t('sharing.increased') : i18n.code(action)
  return join(label, i18n.code(side), data.market)
}

export function receiptArtwork(data: Receipt, layout: CardLayout): Artwork {
  const { figure, heading, highlights, line, pair, numbers, copy, i18n } = layout
  const { stamp, source } = layout.stamp(data, 'occurredAt' in data ? data.occurredAt : data.observedAt)
  const lifecycle = data.kind === 'position_lifecycle'
  const section = copy(lifecycle ? 'sharing.card.lifecycle' : data.kind === 'position' ? 'sharing.card.position' : 'sharing.card.fill')
  const title = receiptTitle(data, layout)
  const top = heading(title, {
    tag: data.traderLabel, tagColor: SUBTLE, titleColor: sideColor(data.side),
    y: highlights && data.kind !== 'open_trade' ? 215 : 229,
  })
  if (data.kind === 'open_trade') {
    const value = numbers.assets(data.notionalAssets, data.assetSymbol)
    const detail = copy('sharing.card.executedNotional')
    const price = numbers.mark(data.price)
    const at = i18n?.t('sharing.fillPrice', { price }) ?? 'Fill price ' + price
    return {
      section, stamp, body: top + figure(value) + line(detail, 490, 52, INK) + line(at, 560),
      text: join(data.traderLabel, title, i18n?.t('sharing.executedNotional', { amount: value }) ?? detail + ' ' + value, at, source),
    }
  }

  const liquidation = lifecycle && data.status === 'liquidated'
  const active = data.kind === 'position' || (lifecycle && data.status === 'open')
  const risk = active && data.liquidatable
  const raw = lifecycle ? data.netPnlAssets : data.kind === 'position' ? data.unrealizedPnlAssets : data.realizedPnlAssets
  const value = numbers.assets(raw, data.assetSymbol, true)
  const base = lifecycle ? data.peakMarginAssets : data.kind === 'position' ? data.marginAssets : data.notionalAssets
  const roi = numbers.rate(lifecycle ? lifecyclePoints(data) : ratioPercent(raw, base))
  const metric = liquidation ? 'liquidationPnl' : active ? lifecycle ? 'combined' : 'unrealized' : 'directional'
  const name = copy(`sharing.card.${metric}`)
  const basis = lifecycle ? 'sharing.returnPeak' : data.kind === 'position' ? 'sharing.returnPosted' : 'sharing.returnExecuted'
  const result = roi === numbers.na ? copy(data.kind === 'trade' ? 'sharing.card.notionalUnavailable' : 'sharing.returnUnknown')
    : i18n ? i18n.t(basis, { returnValue: roi })
      : roi + ' on ' + (lifecycle ? 'peak margin' : data.kind === 'position' ? 'posted margin' : 'executed notional')
  let extra = ''
  let tradeReturn: string | undefined
  if (data.kind === 'trade' && base) {
    const amount = numbers.assets(base, data.assetSymbol, false, true)
    extra = i18n?.t('sharing.executedNotional', { amount }) ?? 'Notional ' + amount
    if (i18n && roi !== numbers.na) tradeReturn = i18n.t('sharing.card.returnOnExecuted', { returnValue: roi, amount })
  } else if (lifecycle && data.durationLabel !== '—') {
    if (!i18n) extra = 'Held ' + data.durationLabel
    else if (data.durationSeconds != null) extra = i18n.t('sharing.held', { duration: i18n.fmt.formatDurationCompact(data.durationSeconds) })
  }
  const warning = risk ? copy('sharing.liquidatable') : ''
  const costs = copy('sharing.beforeCosts')
  const performance = join(title, warning, i18n?.t(`sharing.${metric}`, { amount: value }) ?? name + ' ' + value)
  return {
    section, stamp,
    body: top + figure(value, signedColor(Number(raw)), highlights ? 316 : 315, 132) +
      pair(name, warning || extra, highlights ? 449 : 437, 44, SUBTLE, risk ? WARNING : SUBTLE) +
      line(result, highlights ? 519 : 508, 49, INK) + line(costs, highlights ? 582 : 576, 40),
    text: join(data.traderLabel, performance, tradeReturn ?? join(result, extra), costs, source),
    // Omit optional identity and holding time before cutting any financial context.
    compactText: i18n ? join(performance, tradeReturn ?? result, costs, stamp) : undefined,
  }
}

function divisionWeek(data: DivisionShareCardData, { i18n }: CardLayout) {
  if (!i18n) return data.weekLabel
  const end = utc(data.weekClosesAt, i18n.fmt)
  const start = new Date(data.weekStart * 1000)
  if (!end && !Number.isFinite(start.getTime())) return '—'
  const date = end?.date ?? i18n.fmt.date(start, { day: 'numeric', month: 'short', year: 'numeric' })
  return i18n.t(end ? 'sharing.division.end' : 'sharing.division.start', { date })
}

export function divisionArtwork(data: DivisionShareCardData, layout: CardLayout): Artwork {
  const { figure, heading, highlights, line, numbers, copy, i18n } = layout
  const live = data.provisional
  const rank = data.rank == null ? copy('sharing.division.noRank')
    : i18n?.t('sharing.division.rank', { rank: data.rank }) ?? 'Rank #' + data.rank.toLocaleString('en-US')
  const phase = copy(live ? 'sharing.division.provisional' : 'sharing.division.published')
  const title = join(phase, rank)
  const value = i18n ? numbers.rate(data.weeklyReturnPct) : data.weeklyReturnLabel
  const tone = data.weeklyReturnPct ?? (value.startsWith('+') ? 1 : /^[−-]/.test(value) ? -1 : 0)
  const days = data.activeDays == null ? '' : i18n?.t('sharing.division.days', { days: data.activeDays })
    ?? String(data.activeDays) + (data.activeDays === 1 ? ' active day' : ' active days')
  const qualifying = data.qualifying == null ? '' : copy(!data.qualifying ? 'sharing.division.notQualified'
    : live ? 'sharing.division.onTrack' : 'sharing.division.qualified')
  const pnl = data.weeklyPnlAssets != null ? numbers.assets(data.weeklyPnlAssets, data.assetSymbol, true) : ''
  const week = divisionWeek(data, layout)
  const badge = live ? null : getOfficialBadgePaths(data.tier)
  // Use a compact local calendar date beside the official badge. Keep
  // the full end/start wording in the accessible description and post.
  const closed = Date.parse(data.weekClosesAt ?? '')
  const compact = i18n && badge && week.length > 18 && Number.isFinite(closed)
    ? i18n.t('sharing.card.weekEnd', { date: i18n.fmt.date(new Date(closed), { day: '2-digit', month: '2-digit', year: 'numeric' }) }) : week
  const stamp = join(/sepolia/i.test(data.networkName) && 'Sepolia', compact)
  const promoted = data.movement === 'promoted'
  const tier = !live && data.tier ? i18n?.t('results.tier', { tier: data.tier }) ?? data.tier : ''
  const awardText = tier && promoted ? i18n?.t('sharing.division.promoted', { tier }) ?? 'Promoted to ' + tier : tier
  // Center the official 166-unit artwork on the right edge. The 388px radius
  // leaves more room for the header than for text beside the badge center.
  const award = badge ? `<g transform="translate(1200 315) scale(4.69) translate(-82.79 -82.79)">${badge}</g>` : ''
  const width = badge ? 706 : 1080
  const subtitle = join(copy('sharing.card.weeklyReturn'), pnl)
  const details = join(days, qualifying)
  const footer = badge ? join(phase, promoted && copy('sharing.card.promoted'), details) : details
  return {
    section: 'Divisions', stamp, headerRight: badge ? 836 : undefined,
    body: heading(badge ? join(tier, rank) : title, { tag: data.traderLabel, right: 60 + width, y: highlights ? 224 : 229 }) +
      figure(value, signedColor(tone), 350, 150, width) +
      line(subtitle, highlights ? 494 : 480, 47, INK, badge ? 756 : 1080) +
      line(footer, 564, badge ? 40 : 42, SUBTLE, badge ? 796 : 1080) + award,
    text: join(data.traderLabel, title, awardText, i18n?.t('sharing.division.return', { value }) ?? value + ' weekly return',
      pnl, details, week, data.networkName),
  }
}
