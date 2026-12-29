import { getOfficialBadgePaths } from '../divisions/badgeArtwork.ts'
import { amount, lifecycleReturn, NA, percent, price, ratioPercent } from './format.ts'
import { fit, INK, signedColor, SUBTLE, WARNING } from './frame.ts'
import { join, sideColor, timestamp, type Artwork, type CardLayout } from './layout.ts'
import type {
  AccountShareCardData, DivisionShareCardData, OpenTradeShareCardData, PositionLifecycleShareCardData,
  PositionShareCardData, ReturnOnlyShareCardData, TradeShareCardData,
} from './types'

const BEFORE_COSTS = 'Before fees, VPI and settlement adjustments'

export function accountArtwork(data: AccountShareCardData, { figure, heading, line, pair }: CardLayout): Artwork {
  const stamp = timestamp(data, data.observedAt)
  const pnl = amount(data.realizedPnlAssets, data.assetSymbol, true)
  const balance = amount(data.accountBalanceAssets, data.assetSymbol, false, true)
  const fills = data.totalTrades != null ? data.totalTrades.toLocaleString('en-US') + (data.totalTrades === 1 ? ' fill' : ' fills') : ''
  const detail = 'Settlement balance ' + balance
  const title = 'Realized P&L this release'
  return {
    section: 'Account', stamp,
    body: heading(title, { tag: data.traderLabel }) + figure(pnl, signedColor(Number(data.realizedPnlAssets))) +
      pair(detail, fills, 492) + line(BEFORE_COSTS, 568, 40),
    text: join(data.traderLabel, title + ' ' + pnl, BEFORE_COSTS, detail, fills, stamp),
  }
}

export function privateArtwork(data: ReturnOnlyShareCardData, { figure, heading, line }: CardLayout): Artwork {
  const open = data.basis === 'posted margin'
  const title = open ? 'PLXY unrealized return' : 'PLXY close return'
  const value = percent(data.returnPct)
  const detail = 'On ' + data.basis
  const stamp = data.testnet ? 'Sepolia' : ''
  return {
    section: 'Perps', stamp,
    body: heading(title) + figure(value, signedColor(data.returnPct), 356, 158) +
      line(detail, 496, 52, INK) + line(BEFORE_COSTS, 570, 40),
    text: join(title + ' ' + value, detail, BEFORE_COSTS, stamp),
  }
}

type Receipt = TradeShareCardData | OpenTradeShareCardData | PositionShareCardData | PositionLifecycleShareCardData

export function receiptArtwork(data: Receipt, { figure, heading, highlights, line, pair }: CardLayout): Artwork {
  const side = data.side === 'long' || data.side === 'short' ? ' ' + data.side : ''
  const stamp = timestamp(data, 'occurredAt' in data ? data.occurredAt : data.observedAt)
  const lifecycle = data.kind === 'position_lifecycle'
  const section = lifecycle ? 'Lifecycle' : data.kind === 'position' ? 'Position' : 'Fill'
  const action = lifecycle ? data.status[0].toUpperCase() + data.status.slice(1) : data.kind === 'position' ? 'Open' : data.action
  const title = join(action + side, data.market)
  const top = heading(title, {
    tag: data.traderLabel, tagColor: SUBTLE, titleColor: sideColor(data.side),
    y: highlights && data.kind !== 'open_trade' ? 215 : 229,
  })
  if (data.kind === 'open_trade') {
    const value = amount(data.notionalAssets, data.assetSymbol)
    const detail = 'Executed notional'
    const at = 'Fill price ' + price(data.price)
    return {
      section, stamp, body: top + figure(value) + line(detail, 490, 52, INK) + line(at, 560),
      text: join(data.traderLabel, title, detail + ' ' + value, at, stamp),
    }
  }

  const liquidation = lifecycle && data.status === 'liquidated'
  const active = data.kind === 'position' || (lifecycle && data.status === 'open')
  const risk = active && data.liquidatable
  const raw = lifecycle ? data.netPnlAssets : data.kind === 'position' ? data.unrealizedPnlAssets : data.realizedPnlAssets
  const value = amount(raw, data.assetSymbol, true)
  const basis = lifecycle ? 'peak margin' : data.kind === 'position' ? 'posted margin' : 'executed notional'
  const base = lifecycle ? data.peakMarginAssets : data.kind === 'position' ? data.marginAssets : data.notionalAssets
  const roi = lifecycle ? lifecycleReturn(data) : percent(ratioPercent(raw, base))
  const metric = liquidation ? 'Estimated liquidation P&L' : active
    ? lifecycle ? 'P&L incl. unrealized' : 'Unrealized P&L'
    : 'Directional P&L'
  const result = roi === NA ? (data.kind === 'trade' ? 'Notional unavailable' : 'Return unavailable') : roi + ' on ' + basis
  const extra = data.kind === 'trade' && base ? 'Notional ' + amount(base, data.assetSymbol, false, true) :
    lifecycle && data.durationLabel !== '—' ? 'Held ' + data.durationLabel : ''
  const warning = risk ? 'Liquidatable' : ''
  return {
    section, stamp,
    body: top + figure(value, signedColor(Number(raw)), highlights ? 316 : 315, 132) +
      pair(metric, warning || extra, highlights ? 449 : 437, 44, SUBTLE, risk ? WARNING : SUBTLE) +
      line(result, highlights ? 519 : 508, 49, INK) + line(BEFORE_COSTS, highlights ? 582 : 576, 40),
    text: join(data.traderLabel, title, warning, metric + ' ' + value, result,
      extra, BEFORE_COSTS, stamp),
  }
}

export function divisionArtwork(data: DivisionShareCardData, { accent, figure, heading, highlights, label, line }: CardLayout): Artwork {
  const live = data.provisional
  const rank = data.rank == null ? 'Unranked' : 'Rank #' + data.rank.toLocaleString('en-US')
  const title = join(live ? 'Provisional' : 'Published', rank)
  const value = data.weeklyReturnLabel
  const tone = value.startsWith('+') ? 1 : /^[−-]/.test(value) ? -1 : 0
  const days = data.activeDays == null ? '' : String(data.activeDays) + (data.activeDays === 1 ? ' active day' : ' active days')
  const qualifying = data.qualifying == null ? '' : data.qualifying ? (live ? 'On track' : 'Qualified') : 'Not qualified'
  const pnl = data.weeklyPnlAssets != null ? amount(data.weeklyPnlAssets, data.assetSymbol, true) : ''
  const stamp = join(/sepolia/i.test(data.networkName) && 'Sepolia', data.weekLabel)
  const badge = live ? null : getOfficialBadgePaths(data.tier)
  const tier = !live && data.tier ? (data.movement === 'promoted' ? 'Promoted to ' : '') + data.tier : ''
  const award = badge ? `<g transform="translate(902 263) scale(1.25)">${badge}</g>` : ''
  const subtitle = join('Weekly return', pnl)
  const details = join(days, qualifying)
  return {
    section: 'Divisions', stamp,
    body: heading(title, { tag: data.traderLabel, y: highlights ? 224 : 229 }) + figure(value, signedColor(tone), 350, 150, badge ? 795 : 1080) +
      line(subtitle, highlights ? 494 : 480, 47, INK, badge ? 800 : 1080) + award +
      (tier ? label(tier, 1140, 564, fit(tier, 47, 430), accent, 'end') : '') +
      line(details, 564, 42, SUBTLE, tier ? 630 : 1080),
    text: join(data.traderLabel, title, tier, value + ' weekly return', pnl, details, data.weekLabel, data.networkName),
  }
}
