import type { ProtocolTradeRecord, TransactionDetailsResponse } from '../api/execution'
import type { PositionDetailResponse } from '../api/positions'
import type { AccountActivityRecord, WalletSummaryResponse } from '../api/wallets'
import { formatDurationCompact, formatLeverageX100 } from '../utils/positionFormat.ts'
import { deriveTradeBreakdown } from '../utils/tradeBreakdown.ts'
import { extractLogIndex, isValidLogIndexParam } from '../utils/transactionPath.ts'
import { networkInfo, ratioPercent, traderName } from './format.ts'
import type {
  AccountShareCardData, Network, OpenTradeShareCardData, PositionLifecycleShareCardData, PositionShareCardData,
  ReturnOnlyShareCardData, ShareCardOption, TradeShareCardData,
} from './types'

type TradeEvent = ProtocolTradeRecord & { logIndex?: number }
// Historical API snapshots can omit identity, ledger or performance data.
type Wallet = Pick<WalletSummaryResponse, 'account' | 'observedAt'> & Partial<WalletSummaryResponse>
type Fill = TradeShareCardData | OpenTradeShareCardData

export function eventLog(event: AccountActivityRecord & { logIndex?: number }) {
  return isValidLogIndexParam(String(event.logIndex)) ? String(event.logIndex) : extractLogIndex(event.id)
}

// An explicit log is a selection, never a hint to pick another fill.
export function selectTransactionEvent(events: TradeEvent[], log: string | null) {
  if (!Array.isArray(events)) return null
  if (log != null) return isValidLogIndexParam(log) ? events.find(event => eventLog(event) === log) ?? null : null
  return events.find(event => event.execution && ['Open', 'Close'].includes(event.activityType)) ?? events.at(0) ?? null
}

function unsigned(value?: string | null) {
  return value && /^\d+$/.test(value) ? BigInt(value) : null
}

export function fillCard(event: AccountActivityRecord, account: string, network: Network): Fill | null {
  if (!account || !['Open', 'Close'].includes(event.activityType)) return null
  // amountAssets can be a margin delta. Only the execution receipt verifies notional.
  const receipt = deriveTradeBreakdown(event.execution, event.activityType) ? event.execution?.receipt : null
  const post = unsigned(receipt?.postPositionSize)
  const delta = unsigned(event.sizeDelta)
  const notional = unsigned(receipt?.executionNotionalAssets)
  const common = {
    ...network,
    traderLabel: traderName(account), account: account.toLowerCase(), market: 'PLXY-PERP',
    side: event.side === 'long' || event.side === 'short' ? event.side : null,
    price: event.price, notionalAssets: notional && notional > 0n ? String(notional) : null,
    occurredAt: event.occurredAt, txHash: event.txHash, logIndex: eventLog(event),
  }
  if (event.activityType === 'Open') {
    const action = post != null && delta && post >= delta ? (post === delta ? 'Opened' : 'Increased') : 'Open fill'
    return { kind: 'open_trade', ...common, action }
  }
  const pnl = event.pnlAssets ?? receipt?.realizedPnlAssets
  if (!pnl || !/^-?\d+$/.test(pnl)) return null
  return { kind: 'trade', ...common, action: post == null ? 'Close fill' : post === 0n ? 'Closed' : 'Reduced', realizedPnlAssets: pnl }
}

export function walletFill(wallet: Wallet, tradeId: string) {
  const match = Array.isArray(wallet.activity) && wallet.activity.find(row => row.id === tradeId)
  if (!match || match.txHash.toLowerCase() !== tradeId.split(':')[0].toLowerCase()) return null
  return fillCard(match, wallet.account, networkInfo(wallet.network))
}

export function transactionCard(tx?: TransactionDetailsResponse | null, log: string | null = null) {
  const event = tx && selectTransactionEvent(tx.events, log)
  return event ? fillCard(event, event.account, networkInfo(tx.network)) : null
}

export function accountCard(wallet: Wallet): AccountShareCardData {
  const { account, performance, ledger, identity, network, observedAt } = wallet
  return {
    ...networkInfo(network), kind: 'account', account: account.toLowerCase(), observedAt,
    traderLabel: traderName(account, identity?.discordUsername),
    accountBalanceAssets: ledger?.settlementBalanceAssets,
    realizedPnlAssets: performance?.realizedPnlAssets,
    volumeAssets: performance?.volumeAssets,
    totalTrades: performance?.totalTrades,
    activeDays: performance?.activeDays,
  }
}

export function positionCard(wallet: Wallet): PositionShareCardData | null {
  const { account, ledger, network, observedAt } = wallet
  const pos = ledger?.hasPosition && ledger.position
  if (!pos) return null
  return {
    ...networkInfo(network), kind: 'position', account: account.toLowerCase(), observedAt,
    traderLabel: traderName(account, wallet.identity?.discordUsername),
    market: pos.market || 'PLXY-PERP', side: pos.side,
    marginAssets: pos.marginAssets, unrealizedPnlAssets: pos.unrealizedPnlAssets, liquidatable: pos.liquidatable,
  }
}

export function lifecycleCard(detail?: Partial<PositionDetailResponse> | null): PositionLifecycleShareCardData | null {
  const pos = detail?.position
  if (!detail?.account || !pos?.positionId || !['open', 'closed', 'liquidated'].includes(pos.status)) return null
  return {
    ...networkInfo(detail.network), kind: 'position_lifecycle', account: detail.account.toLowerCase(),
    traderLabel: traderName(detail.account, detail.identity?.discordUsername),
    market: pos.market || 'PLXY-PERP', side: pos.side, status: pos.status, positionId: pos.positionId,
    netPnlAssets: pos.netPnlAssets, roiBps: pos.roiBps, peakMarginAssets: pos.peakMarginAssets,
    maxLeverageLabel: formatLeverageX100(pos.maxLeverageX100), durationLabel: formatDurationCompact(pos.durationSeconds),
    durationSeconds: pos.durationSeconds,
    observedAt: pos.status === 'open' ? detail.markObservedAt ?? detail.observedAt ?? '' : pos.closedAt ?? detail.observedAt ?? '',
    liquidatable: pos.liquidatable,
  }
}

export function returnOnlyCard(data: PositionShareCardData | TradeShareCardData): ReturnOnlyShareCardData | null {
  const pct = data.kind === 'position'
    ? ratioPercent(data.unrealizedPnlAssets, data.marginAssets)
    : ratioPercent(data.realizedPnlAssets, data.notionalAssets)
  if (pct == null) return null
  return {
    kind: 'return_only', basis: data.kind === 'position' ? 'posted margin' : 'executed notional',
    returnPct: pct, testnet: /sepolia|testnet/i.test(data.networkName),
  }
}

export function walletCards(wallet?: WalletSummaryResponse, positionId?: string): ShareCardOption[] {
  if (!wallet) return []
  const options: ShareCardOption[] = [{ id: 'account-summary', label: 'Overview', data: accountCard(wallet) }]
  const current = positionCard(wallet)
  if (current) options.push({ id: 'open-position', label: 'Open position', data: { ...current, positionId } })
  let latest: TradeShareCardData | undefined
  for (const row of wallet.activity) {
    if (row.activityType !== 'Close') continue
    const fill = fillCard(row, wallet.account, networkInfo(wallet.network))
    if (fill?.kind !== 'trade') continue
    latest ??= fill
    options.push({ id: 'trade-' + row.id, label: 'Close receipt', data: fill })
  }
  const privateCard = current ? returnOnlyCard(current) : latest && returnOnlyCard(latest)
  if (privateCard) options.push({ id: 'return-only', label: 'Return only', data: privateCard })
  return options
}
