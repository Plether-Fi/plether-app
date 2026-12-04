import { manualFeeShareApproval, manualFeeShareExplanation } from '../feeShareApprovals'
import { Fragment } from 'react'
import { WalletMetric as Metric } from '../components/WalletMetric'
import { useParams } from 'react-router-dom'
import { DEFAULT_COMPETITION_SLUG, InsightsApiError, useWallet, type WalletActivity, type WalletDetails, type WalletPosition } from '../api'
import { EligibilityBadge, EmptyState, ErrorState, LoadingState, Panel, Pnl, IntegrityNotice } from '../components/ui'
import { eligibilityPresentation } from '../utils/eligibility'
import { formatCompactAssets, formatPrice, formatRoi, formatAssets, formatUtc, isWalletAddress, shortAddress, xProfileUrl } from '../utils/format'
import { TradeFee, TradeVpi, TradeNotice } from '../components/TradeBreakdown'
import { PositionBreakdown } from '../components/PositionBreakdown'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { arbiscanLinkKey } from '../utils/chain'
import { calculatePnlBreakdown } from '../utils/pnl'

function applyAssetKind(formatted: string, assetKind?: 'mock'): string {
  return assetKind === 'mock' ? formatted.replace(/ USDG$/, ' mock USDC') : formatted
}

function PositionPanel({ position, assetKind }: { position: WalletPosition | null; assetKind?: 'mock' }) {
  return (
    <Panel>
      <div className="border-b border-brand-border/20 px-5 py-4">
        <div className="flex items-center justify-between gap-3">
          <h2 className="text-lg font-semibold">Open position</h2>
          {position?.liquidatable === true ? <span className="text-xs font-semibold uppercase tracking-wide text-brand-orange">Liquidatable</span> : null}
        </div>
      </div>
      {position ? (
        <dl className="grid grid-cols-2 divide-x divide-y divide-brand-border/15 sm:grid-cols-3 lg:grid-cols-6 lg:divide-y-0">
          <Metric label="Market">{position.market}</Metric>
          <Metric label="Side">{position.side ? <span className={position.side === 'long' ? 'text-positive' : 'text-brand-orange'}>{position.side.toUpperCase()}</span> : '—'}</Metric>
          <Metric label="Entry notional">{applyAssetKind(formatCompactAssets(position.size), assetKind)}</Metric>
          <Metric label="Margin">{applyAssetKind(formatAssets(position.margin), assetKind)}</Metric>
          <Metric label="plDXY entry">{formatPrice(position.entryPrice)}</Metric>
          <Metric label="Directional unrealized P&L"><Pnl value={position.unrealizedPnl} assetKind={assetKind} /></Metric>
        </dl>
      ) : <EmptyState title="No open position" message="This trader is currently flat." />}
    </Panel>
  )
}

function activityLabel(type: string): string {
  return type.replaceAll('_', ' ').replace(/\b\w/g, (letter) => letter.toUpperCase())
}

function isTradeCostActivity(type: string): boolean {
  return type.toLowerCase() === 'open' || type.toLowerCase() === 'close'
}

function ActivityTable({ activity, activityStatus, assetKind }: {
  activity: WalletActivity[] | null
  activityStatus: 'live' | 'omitted_after_finalization'
  assetKind?: 'mock'
}) {
  if (activityStatus === 'omitted_after_finalization') {
    return (
      <EmptyState
        title="Activity history archived"
        message="The immutable final standing is shown above. Live event history is intentionally omitted after finalization."
      />
    )
  }
  if (!activity?.length) return <EmptyState title="No activity yet" message="Competition activity will appear here." />

  return (
    <>
      <p className="px-5 py-3 text-xs leading-5 text-content-secondary">Protocol fees are assessed amounts from executed receipts. VPI is shown before fees and settlement adjustments. Directional realized P&amp;L excludes costs. Open a breakdown to see exact amounts and actual account change.</p>
      <div className="activity-table-desktop overflow-x-auto">
        <table className="w-full min-w-[980px] border-collapse text-left">
          <thead><tr className="border-b border-brand-border/20 text-[11px] font-semibold uppercase tracking-[0.14em] text-content-tertiary"><th className="px-5 py-3">Time</th><th className="px-3 py-3">Activity</th><th className="px-3 py-3">Market</th><th className="px-3 py-3 text-right">Size</th><th className="px-3 py-3 text-right">plDXY price</th><th className="px-3 py-3 text-right">Protocol fee assessed</th><th className="px-3 py-3 text-right">VPI</th><th className="px-5 py-3 text-right">Directional realized P&amp;L</th></tr></thead>
          <tbody className="divide-y divide-brand-border/15">
            {(() => {
              const seenTxKeys = new Set<string>()
              return activity.map((item) => {
                const showTradeCosts = isTradeCostActivity(item.type)
                let showArbiscan = false
                if (item.txHash) {
                  const txKey = arbiscanLinkKey('tx', item.txHash)
                  if (!seenTxKeys.has(txKey)) {
                    seenTxKeys.add(txKey)
                    showArbiscan = true
                  }
                }
                return (
                  <Fragment key={item.id}><tr className="hover:bg-brand-peach/5">
                    <td className="whitespace-nowrap px-5 py-4 text-xs text-content-secondary">{formatUtc(item.occurredAt)}</td>
                    <td className="px-3 py-4"><div className="text-sm font-semibold">{activityLabel(item.type)}</div>{item.txHash ? <div className="mt-1 inline-flex items-center gap-1.5 font-mono text-xs text-content-secondary"><span title={item.txHash}>{shortAddress(item.txHash)}</span>{showArbiscan ? <ArbiscanButton kind="tx" value={item.txHash} /> : null}</div> : null}</td>
                    <td className="px-3 py-4 text-sm">{item.market ?? '—'}{item.side ? <span className={`ml-2 text-xs uppercase ${item.side === 'long' ? 'text-positive' : 'text-brand-orange'}`}>{item.side}</span> : null}</td>
                    <td className="px-3 py-4 text-right text-sm tabular-nums text-content-secondary">{item.size ? applyAssetKind(formatCompactAssets(item.size), assetKind) : '—'}</td>
                    <td className="px-3 py-4 text-right text-sm tabular-nums">{formatPrice(item.price)}</td>
                    <td className="px-3 py-4 text-right text-sm tabular-nums text-brand-orange">{showTradeCosts ? <><TradeFee item={item} assetKind={assetKind} /><TradeNotice item={item} /></> : '—'}</td>
                    <td className="px-3 py-4 text-right text-sm font-semibold">{showTradeCosts ? <TradeVpi item={item} assetKind={assetKind} /> : '—'}</td>
                    <td className="px-5 py-4 text-right text-sm font-semibold"><Pnl value={item.pnl} assetKind={assetKind} /></td>
                  </tr>
                  {showTradeCosts && <tr><td colSpan={8} className="px-5 py-3"><PositionBreakdown item={item} assetKind={assetKind} /></td></tr>}
                  </Fragment>
                )
              })
            })()}
          </tbody>
        </table>
      </div>
      <div className="activity-list-mobile divide-y divide-brand-border/15">
        {activity.map((item) => {
          const showTradeCosts = isTradeCostActivity(item.type)
          return (
            <div key={item.id} className="px-4 py-4">
              <div className="flex items-start justify-between gap-3"><div><p className="text-sm font-semibold">{activityLabel(item.type)}</p><p className="mt-1 text-xs text-content-tertiary">{formatUtc(item.occurredAt)}</p></div><Pnl value={item.pnl} assetKind={assetKind} className="text-sm font-semibold" /></div>
              <div className="mt-3 flex items-center justify-between text-xs text-content-secondary"><span>{item.market ?? 'Account'}{item.side ? ` · ${item.side}` : ''}</span><span>{item.size ? applyAssetKind(formatCompactAssets(item.size), assetKind) : ''}</span></div>
              {showTradeCosts ? (
                <dl className="mt-3 grid grid-cols-2 gap-3 border-t border-brand-border/15 pt-3 text-xs">
                  <div><dt className="text-content-tertiary">Protocol fee assessed</dt><dd className="mt-1 font-semibold tabular-nums text-brand-orange"><TradeFee item={item} assetKind={assetKind} /><TradeNotice item={item} /></dd></div>
                  <div className="text-right"><dt className="text-content-tertiary">VPI</dt><dd className="mt-1 font-semibold"><TradeVpi item={item} assetKind={assetKind} /></dd></div>
                </dl>
              ) : null}
              {showTradeCosts && <div className="mt-3"><PositionBreakdown item={item} assetKind={assetKind} /></div>}
            </div>
          )
        })}
      </div>
    </>
  )
}

function PnlReconciliation({ wallet, assetKind }: { wallet: WalletDetails; assetKind?: 'mock' }) {
  const breakdown = calculatePnlBreakdown(wallet)
  if (!breakdown) return null

  const items = [
    { label: 'Directional realized P&L', value: breakdown.realized },
    { label: 'Directional unrealized P&L', value: breakdown.unrealized },
    { label: 'Directional P&L subtotal', value: breakdown.directional },
    { label: 'Costs & adjustments (net)', value: breakdown.costsAndAdjustments },
    { label: 'Net competition P&L', value: breakdown.net, emphasized: true },
  ]

  return (
    <Panel>
      <div className="border-b border-brand-border/20 px-5 py-4">
        <h2 className="text-lg font-semibold">Net P&amp;L reconciliation</h2>
        <p className="mt-1 max-w-3xl text-xs leading-5 text-content-tertiary">
          Directional price P&amp;L is shown separately from the account costs that determine competition ranking.
        </p>
      </div>
      <dl className="grid divide-y divide-brand-border/15 sm:grid-cols-2 sm:divide-x sm:divide-y-0 lg:grid-cols-5">
        {items.map((item) => (
          <div key={item.label} className={`px-5 py-4 ${item.emphasized ? 'bg-brand-peach/5' : ''}`}>
            <dt className="text-[11px] font-semibold uppercase tracking-[0.12em] text-content-tertiary">{item.label}</dt>
            <dd className={`mt-2 font-semibold ${item.emphasized ? 'text-lg' : 'text-base'}`}><Pnl value={item.value} assetKind={assetKind} /></dd>
          </div>
        ))}
      </dl>
      <div className="border-t border-brand-border/20 bg-app-bg/45 px-5 py-3 text-xs leading-5 text-content-secondary">
        <strong className="text-content-primary">Net competition P&amp;L</strong> = directional realized P&amp;L + directional unrealized P&amp;L + the net effect of execution fees, VPI, carry, execution rewards, and competition adjustments. The total VPI contribution is capped at zero, excluding net rebates while retaining net VPI charges.
      </div>
    </Panel>
  )
}

export function WalletPage() {
  const { slug = DEFAULT_COMPETITION_SLUG, address = '' } = useParams()
  const validAddress = isWalletAddress(address)
  const query = useWallet(slug, validAddress ? address : '')

  if (!validAddress) {
    return <ErrorState title="Invalid wallet address" message="Enter a complete 0x-prefixed Ethereum wallet address." />
  }
  if (query.isLoading) {
    return <div className="space-y-6"><div className="skeleton h-40" /><Panel><LoadingState rows={5} /></Panel></div>
  }
  if (query.isError) {
    const notFound = query.error instanceof InsightsApiError && query.error.status === 404
    return <ErrorState title={notFound ? 'Trader not found' : 'Unable to load wallet'} message={notFound ? 'This wallet is not registered for the current competition.' : query.error.message} onRetry={notFound ? undefined : () => void query.refetch()} />
  }
  if (!query.data) {
    return <ErrorState title="Unable to load wallet" />
  }

  const { wallet, activity, activityStatus, competition } = query.data
  const assetKind: 'mock' | undefined = competition.slug === 'testnet-trading-2026-09' ? 'mock' : undefined
  const eligibility = eligibilityPresentation(wallet, competition.status, competition.slug)
  const profileUrl = xProfileUrl(wallet.displayName)
  return (
    <div className="space-y-6">
      <PageBreadcrumbBar
        items={[
          { label: 'Divisions', to: '/divisions' },
          { label: 'Sept 2026 Archive', to: '/archive/september-2026' },
          { label: wallet.displayName ?? shortAddress(wallet.address) },
        ]}
      />
      <IntegrityNotice competition={competition} />
      <div>
        <div className="flex flex-col items-start justify-between gap-4 sm:flex-row">
          <div className="min-w-0">
            <p className="text-xs font-semibold uppercase tracking-[0.16em] text-content-tertiary">
              {wallet.prizePlace !== null ? `Prize place #${String(wallet.prizePlace)} · ` : ''}
              {wallet.rank === null ? 'Rank pending' : `Overall rank #${String(wallet.rank)}`}
            </p>
            <h1 className="mt-2 text-3xl font-semibold sm:text-4xl">
              {profileUrl && wallet.displayName ? (
                <a
                  href={profileUrl}
                  target="_blank"
                  rel="noreferrer"
                  className="inline-flex max-w-full items-baseline gap-2 hover:text-brand-peach hover:underline"
                >
                  <span className="truncate">{wallet.displayName}</span>
                  <span aria-hidden="true" className="text-lg">↗</span>
                </a>
              ) : wallet.displayName ?? shortAddress(wallet.address)}
            </h1>
            <div className="mt-2 flex flex-wrap items-center gap-1.5 font-mono text-xs text-content-secondary sm:text-sm">
              <span className="sm:hidden">{shortAddress(wallet.address)}</span>
              <span className="hidden break-all sm:inline">{wallet.address}</span>
              <CopyButton value={wallet.address} />
              <ArbiscanButton kind="address" value={wallet.address} />
            </div>
          </div>
          <div className="max-w-sm sm:text-right">
            <EligibilityBadge standing={wallet} competitionStatus={competition.status} competitionSlug={competition.slug} />
            {eligibility.explanation ? (
              <p className="mt-2 text-sm leading-6 text-content-secondary">{eligibility.explanation}</p>
            ) : null}
          </div>
        </div>
      </div>

      {manualFeeShareApproval(competition.slug, wallet.address) ? (
        <Panel className="border-positive/30 p-5">
          <p className="text-xs font-semibold uppercase tracking-wider text-positive">Fee share</p>
          <h2 className="mt-2 text-lg font-semibold">Eligible after manual verification</h2>
          <p className="mt-2 text-sm leading-6 text-content-secondary">{manualFeeShareExplanation}</p>
          <p className="mt-2 text-xs text-content-tertiary">This approval applies to fee share only. Cash-prize eligibility remains subject to competition rules.</p>
        </Panel>
      ) : null}

      {wallet.prizeAmountAssets !== null ? (
        <div className="border border-brand-yellow/40 bg-brand-yellow/10 px-4 py-3 text-sm text-brand-yellow">
          <strong>{wallet.prizePlaces.length > 1 ? `Tied prize places ${wallet.prizePlaces.join('–')}` : `Prize place #${String(wallet.prizePlace ?? '—')}`}:</strong>{' '}
          {formatAssets(wallet.prizeAmountAssets)}
        </div>
      ) : null}

      {!wallet.eligible && wallet.eligibilityReasons.length > 0 ? (
        <div className="border border-brand-orange/35 bg-brand-orange/10 px-4 py-3 text-sm text-brand-peach">
          <strong>Cash-prize eligibility:</strong> {wallet.eligibilityReasons.join(' · ')}
        </div>
      ) : null}

      <Panel>
        <dl className="grid grid-cols-2 divide-x divide-y divide-brand-border/15 sm:grid-cols-3 lg:grid-cols-6 lg:divide-y-0">
          <Metric label="Net competition P&L"><Pnl value={wallet.pnl} assetKind={assetKind} /></Metric>
          <Metric label="Net return"><span className={wallet.roiBps !== null && wallet.roiBps >= 0 ? 'text-positive' : 'text-brand-orange'}>{formatRoi(wallet.roiBps)}</span></Metric>
          <Metric label="Current net equity">{applyAssetKind(formatAssets(wallet.equity), assetKind)}</Metric>
          <Metric label="Volume">{applyAssetKind(formatCompactAssets(wallet.volume), assetKind)}</Metric>
          <Metric label="Trades">{wallet.trades}</Metric>
          <Metric label={`Active days / ${String(competition.minActiveDays)}`}>{wallet.activeDays}</Metric>
        </dl>
      </Panel>

      <PnlReconciliation wallet={wallet} assetKind={assetKind} />

      <PositionPanel position={wallet.position ?? null} assetKind={assetKind} />

      <Panel>
        <div className="border-b border-brand-border/20 px-5 py-4"><h2 className="text-lg font-semibold">Competition activity</h2><p className="mt-1 text-xs text-content-tertiary">Finalized protocol events, newest first · realized values are directional price P&amp;L before account costs</p></div>
        <ActivityTable activity={activity ?? null} activityStatus={activityStatus} assetKind={assetKind} />
      </Panel>
    </div>
  )
}
