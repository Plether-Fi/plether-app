import { admissionCheck } from '../i18n/oracle/checks'
import { type Messages, useMessages } from '../i18n/oracle'
import { Link, useParams } from 'react-router-dom'
import { InsightsApiError, isValidOracleUpdateId, oracleFeedPath, useOracleUpdateDetail } from '../api'
import { AnalyticsPage } from '../components/AnalyticsPage'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { OracleBasketPieChart } from '../components/OracleBasketPieChart'
import { OraclePriceLink } from '../components/OraclePriceLink'
import { oracleUpdateCard } from '../share/markets'
import { ShareCardModal } from '../components/ShareCardModal'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { UncertaintyBandCell } from '../components/UncertaintyBandCell'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { currencyColor } from '../utils/currencyColor'
import { computeAggregateBasketUncertaintyBps, computeComponentBasketImpactBps } from '../utils/uncertainty'
import { shortAddress } from '../utils/format'

function statusTone(status: string | undefined): StatusTone {
  if (status === 'admitted') return 'live'
  if (status === 'warning') return 'degraded'
  if (status === 'degraded' || status === 'rejected') return 'blocked'
  return 'unknown'
}

function checkTone(status: string): StatusTone {
  if (status === 'passed') return 'live'
  if (status === 'warning') return 'degraded'
  if (status === 'failed') return 'blocked'
  return 'unknown'
}

function checkGlyph(status: string): string {
  if (status === 'passed') return '✓'
  if (status === 'warning') return '!'
  if (status === 'failed') return '✕'
  return '○'
}

function sourceLabel(i18n: Messages, source: string): string {
  if (source === 'backend_hermes_latest_v2') return i18n.t('oracle.latestStreamHermesV2')
  if (source === 'backend_hermes') return i18n.t('oracle.latestStreamLegacy')
  if (source.includes('reveal')) return i18n.t('oracle.revealBackfill')
  return source
}

function formatEightDec(i18n: Messages, raw: string | null | undefined, digits = 5): string {
  if (!raw || !/^\d+$/.test(raw)) return '—'
  const num = Number(raw) / 1e8
  if (!Number.isFinite(num)) return '—'
  return i18n.fmt.decimal(num, digits)
}

function formatRawPythPrice(i18n: Messages, raw: string, exponent: number | null): string {
  if (!/^-?\d+$/.test(raw)) return raw
  if (exponent == null || exponent === 0) return raw
  const num = Number(raw) * 10 ** exponent
  if (!Number.isFinite(num)) return raw
  return i18n.fmt.decimal(num, Math.min(6, Math.max(2, Math.abs(exponent))))
}

function formatSignedBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = bps > 0 ? '+' : ''
  return i18n.t('analytics.signBpsBps', { sign, bps: i18n.fmt.decimal(bps, 1) })
}

function formatAbsPercentFromBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.fmt.percent(Math.abs(bps) / 100, 2)
}

function formatSignedPercentFromBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = bps > 0 ? '+' : ''
  return `${sign}${i18n.fmt.percent(bps / 100, 2)}`
}

function shortFeedId(feedId: string): string {
  if (feedId.length <= 16) return feedId
  return `${feedId.slice(0, 10)}…${feedId.slice(-6)}`
}

export function OracleUpdateDetailPage() {
  const { id = 'latest' } = useParams<{ id: string }>()
  const protocol = useProtocolContext()
  const isValid = isValidOracleUpdateId(id)
  const detailQuery = useOracleUpdateDetail(id)
  const data = detailQuery.data
  const i18n = useMessages(data?.network.settlementAssetSymbol)

  const isNotFound = detailQuery.error instanceof InsightsApiError && detailQuery.error.status === 404

  const chainId = data?.network.chainId ?? protocol.chainId
  const chain = resolvePerpsChain(chainId)
  const releaseVersion = data?.network.releaseVersion ?? protocol.releaseVersion

  const bannerTone: StatusTone = !isValid
    ? 'blocked'
    : isNotFound
      ? 'unknown'
      : detailQuery.isError
        ? 'blocked'
        : data
          ? statusTone(data.update.status)
          : 'unknown'

  const bannerLabel = !isValid
    ? i18n.t('oracle.invalidOracleUpdateIdentifier')
    : isNotFound
      ? i18n.t('oracle.oracleUpdateNotFound')
      : detailQuery.isError
        ? i18n.t('oracle.oracleUpdateTelemetryUnavailable')
        : data
          ? i18n.t('oracle.oracleUpdate', {
              id: data.update.id,
              state:
                data.update.status === 'admitted'
                  ? i18n.t('oracle.admitted')
                  : data.update.status === 'warning'
                    ? i18n.t('oracle.spreadWarning')
                    : data.update.status === 'degraded'
                      ? i18n.t('oracle.guardAlert')
                      : data.update.status === 'rejected'
                        ? i18n.t('oracle.rejected')
                        : i18n.t('analytics.unknown'),
            })
          : i18n.t('oracle.loadingOraclePriceUpdate')

  const maxConfLimit = data?.thresholds.maxConfidenceRatioBps ?? 50
  const aggregateBasketUncertaintyBps = data ? computeAggregateBasketUncertaintyBps(data.components) : null
  const basketUncertaintyExceeded =
    aggregateBasketUncertaintyBps != null && maxConfLimit > 0 && aggregateBasketUncertaintyBps > maxConfLimit
  const basketUncertaintyElevated =
    !basketUncertaintyExceeded &&
    aggregateBasketUncertaintyBps != null &&
    maxConfLimit > 0 &&
    aggregateBasketUncertaintyBps >= maxConfLimit * 0.7
  const adverseMultText =
    data?.thresholds.adverseConfidenceMultiplierBps != null
      ? i18n.t('oracle.xAdverseMult', {
          adverseConfidenceMultiplierBps: i18n.fmt.decimal(
            data.thresholds.adverseConfidenceMultiplierBps / 10000,
            2,
          ),
        })
      : null
  const shareCard = oracleUpdateCard(data)

  return (
    <AnalyticsPage assetSymbol={i18n.assetSymbol} className="space-y-6 sm:space-y-8">
      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.markets'), to: '/execution' },
          { label: i18n.t('analytics.oracle'), to: '/oracle' },
          {
            label: data
              ? i18n.t('oracle.updateId', { id: data.update.id })
              : id === 'latest'
                ? i18n.t('oracle.latestUpdate2')
                : i18n.t('oracle.updateId', { id }),
          },
        ]}
        rightSlot={
          data ? (
            <nav
              aria-label={i18n.t('oracle.adjacentOracleUpdates')}
              className="flex flex-wrap items-center gap-1.5 font-mono text-xs"
            >
              {data.navigation.previousId ? (
                <Link
                  to={`/oracle/updates/${data.navigation.previousId}`}
                  className="action-target border border-brand-border/35 bg-surface-panel px-2 py-1 text-content-secondary transition-colors hover:border-brand-peach/60 hover:text-brand-peach"
                >
                  {i18n.t('oracle.prev', { previousId: data.navigation.previousId })}
                </Link>
              ) : (
                <span className="border border-brand-border/20 px-2 py-1 text-content-tertiary opacity-50">
                  {i18n.t('analytics.prev')}
                </span>
              )}

              {data.navigation.nextId ? (
                <>
                  <Link
                    to={`/oracle/updates/${data.navigation.nextId}`}
                    className="action-target border border-brand-border/35 bg-surface-panel px-2 py-1 text-content-secondary transition-colors hover:border-brand-peach/60 hover:text-brand-peach"
                  >
                    {i18n.t('oracle.next', { nextId: data.navigation.nextId })}
                  </Link>
                  <Link
                    to="/oracle/updates/latest"
                    className="action-target border border-brand-peach/45 bg-brand-peach/10 px-2 py-1 font-semibold text-brand-peach transition-colors hover:bg-brand-peach/20"
                  >
                    {i18n.t('analytics.latest')}
                  </Link>
                </>
              ) : (
                <span className="border border-neutral-info/40 bg-neutral-info/10 px-2 py-1 font-semibold text-neutral-info">
                  {i18n.t('oracle.latestUpdate3')}
                </span>
              )}
            </nav>
          ) : undefined
        }
      />

      <DataFreshnessBanner
        loading={detailQuery.isLoading}
        tone={bannerTone}
        statusLabel={bannerLabel}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={releaseVersion}
        blockNumber={null}
        observedAt={data?.observedAt ?? protocol.observedAt}
        note={i18n.t('oracle.signed6CurrencyPythHermesFx')}
      />

      {!isValid ? (
        <ErrorState
          pageHeading
          title={i18n.t('oracle.invalidOracleUpdateId')}
          message={i18n.t('oracle.isNotAValidOracleUpdate', { id })}
        />
      ) : detailQuery.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : isNotFound ? (
        <Panel className="p-6">
          <EmptyState
            pageHeading
            title={i18n.t('oracle.oracleUpdateWasNotFound', { id })}
            message={i18n.t('oracle.thisPayloadIdDoesNotExist')}
          />
          <div className="mt-4 flex justify-center gap-3 font-mono text-xs">
            <Link
              to="/oracle/updates/latest"
              className="action-target border border-brand-peach/50 bg-brand-peach/15 px-3 py-1.5 font-semibold text-brand-peach hover:bg-brand-peach/25"
            >
              {i18n.t('oracle.openLatestUpdate')}
            </Link>
            <Link
              to="/oracle"
              className="action-target border border-brand-border/35 px-3 py-1.5 text-content-secondary hover:text-content-primary"
            >
              {i18n.t('oracle.oracleHealth')}
            </Link>
          </div>
        </Panel>
      ) : detailQuery.isError ? (
        <ErrorState
          pageHeading
          title={i18n.t('oracle.unableToLoadOraclePriceUpdate')}
          message={i18n.error(detailQuery.error)}
          onRetry={() => void detailQuery.refetch()}
        />
      ) : data ? (
        <>
          <header className="flex flex-col items-start justify-between gap-4 sm:flex-row">
            <div className="min-w-0 space-y-3">
              <div className="flex flex-wrap items-center gap-2.5">
                <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('oracle.oraclePriceUpdatePayload', { id: data.update.id })}
                </p>
                <StatusPill
                  tone={statusTone(data.update.status)}
                  label={
                    data.update.status === 'admitted'
                      ? i18n.t('oracle.admitted')
                      : data.update.status === 'warning'
                        ? i18n.t('oracle.spreadWarning')
                        : data.update.status === 'degraded'
                          ? i18n.t('oracle.guardAlert')
                          : data.update.status === 'rejected'
                            ? i18n.t('oracle.rejected')
                            : i18n.t('analytics.unknown')
                  }
                />
                <span className="border border-brand-border/30 bg-surface-panel px-2 py-0.5 font-mono text-xs text-content-secondary">
                  {sourceLabel(i18n, data.update.source)}
                </span>
              </div>

              <div className="flex flex-wrap items-baseline gap-3">
                <h1 className="font-mono text-2xl font-bold tracking-tight tabular-nums sm:text-3xl">
                  {data.update.basketPrice
                    ? `${i18n.fmt.formatPrice(data.update.basketPrice)} PLXY`
                    : i18n.t('oracle.plxy')}
                </h1>
                {data.update.displayDeltaBps != null ? (
                  <span
                    className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${
                      data.update.displayDeltaBps > 0
                        ? 'border-positive/40 bg-positive/10 text-positive'
                        : data.update.displayDeltaBps < 0
                          ? 'border-negative/40 bg-negative/10 text-negative'
                          : 'border-brand-border/30 bg-surface-panel text-content-secondary'
                    }`}
                  >
                    {i18n.t('oracle.vsPrev', {
                      displayDeltaBps: formatSignedBps(i18n, data.update.displayDeltaBps),
                    })}
                  </span>
                ) : null}
              </div>

              <p className="max-w-3xl text-sm text-content-secondary">
                {i18n.rich('oracle.atomic6CurrencyPythHermesBasket', {
                  value: (
                    <span className="font-mono text-xs text-content-primary">
                      {i18n.fmt.formatTimeSecondsUtc(data.update.minPublishTime)} →{' '}
                      {i18n.fmt.formatTimeSecondsUtc(data.update.maxPublishTime)} UTC
                    </span>
                  ),
                  vaaCount: data.update.vaaCount,
                })}
              </p>
            </div>

            <div className="flex shrink-0 flex-col items-start gap-2.5 sm:items-end">
              {shareCard && (
                <ShareCardModal
                  cards={[{ id: 'oracle-update', label: i18n.t('oracle.oracleUpdate2'), data: shareCard }]}
                />
              )}
              <div className="space-y-1 font-mono text-xs text-content-tertiary sm:text-right">
                <p>
                  {i18n.t('oracle.published2')}
                  <strong className="font-medium text-content-secondary">
                    {i18n.fmt.formatUtcWithSeconds(data.update.maxPublishTime)}
                  </strong>
                </p>
                <p>
                  {i18n.t('oracle.ingested')}
                  <strong className="font-medium text-content-secondary">
                    {i18n.fmt.formatUtcWithSeconds(data.update.fetchedAt)}
                  </strong>
                </p>
              </div>
            </div>
          </header>

          {/* Unified Oracle Update Hero Panel */}
          <Panel className="overflow-hidden">
            <div className="grid gap-5 p-4 sm:p-6 lg:grid-cols-12 lg:items-center">
              <div className="lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('oracle.plxyDisplayMark')}
                </p>
                <div className="mt-1 flex flex-wrap items-center gap-3">
                  <p
                    className={`font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                      (data.update.displayChange24hBps ?? data.update.displayDeltaBps ?? 0) > 0
                        ? 'text-positive'
                        : (data.update.displayChange24hBps ?? data.update.displayDeltaBps ?? 0) < 0
                          ? 'text-negative'
                          : 'text-content-primary'
                    }`}
                  >
                    {data.update.basketPrice
                      ? i18n.fmt.formatPrice(data.update.basketPrice)
                      : i18n.t('analytics.unit.unavailable')}
                  </p>
                  {data.update.displayChange24hBps != null ? (
                    <span
                      title={
                        data.update.reference24hBasketPrice
                          ? i18n.t('oracle.period24hChangeRef', {
                              reference24hBasketPrice: i18n.fmt.formatPrice(data.update.reference24hBasketPrice),
                            })
                          : i18n.t('oracle.period24hChange')
                      }
                      className={`border px-2 py-0.5 font-mono text-xs font-semibold tabular-nums ${
                        data.update.displayChange24hBps > 0
                          ? 'border-positive/40 bg-positive/10 text-positive'
                          : data.update.displayChange24hBps < 0
                            ? 'border-negative/40 bg-negative/10 text-negative'
                            : 'border-brand-border/30 bg-surface-panel text-content-secondary'
                      }`}
                    >
                      {data.update.displayChange24hBps > 0 ? '▲ ' : data.update.displayChange24hBps < 0 ? '▼ ' : ''}
                      {formatAbsPercentFromBps(i18n, data.update.displayChange24hBps)}
                    </span>
                  ) : null}
                </div>
                <p className="mt-1 font-mono text-xs text-content-tertiary">
                  {data.update.basketPrice
                    ? i18n.t('oracle.rawBasketCap', {
                        basketPrice: formatEightDec(i18n, data.update.basketPrice),
                        displayPriceCap: formatEightDec(i18n, data.update.displayPriceCap, 2),
                      })
                    : i18n.t('oracle.rawBasketUnavailable')}
                  {data.update.reference24hBasketPrice && data.update.reference24hId ? (
                    <>
                      {i18n.t('oracle.24hRef')}
                      <Link
                        to={`/oracle/updates/${data.update.reference24hId}`}
                        className="text-brand-peach hover:underline"
                      >
                        {i18n.fmt.formatPrice(data.update.reference24hBasketPrice)} (#{data.update.reference24hId})
                      </Link>
                    </>
                  ) : null}
                </p>
              </div>

              <div className="space-y-3 lg:col-span-6">
                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-tertiary">{i18n.t('oracle.period6FeedPublishSpread')}</span>
                    <span
                      className={`font-semibold tabular-nums ${
                        data.update.spreadSeconds > data.thresholds.maxComponentDivergenceSeconds
                          ? 'text-negative'
                          : 'text-neutral-info'
                      }`}
                    >
                      {i18n.t('oracle.sS', {
                        spreadSeconds: i18n.fmt.number(data.update.spreadSeconds),
                        maxComponentDivergenceSeconds: i18n.fmt.number(data.thresholds.maxComponentDivergenceSeconds),
                      })}
                      <span className="ml-2 font-normal text-content-tertiary">
                        {i18n.t('oracle.updateLagAndVaas', {
                          lagSeconds: i18n.fmt.number(data.update.lagSeconds),
                          vaaCount: data.update.vaaCount,
                        })}
                      </span>
                    </span>
                  </div>
                  <div className="h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                    <div
                      className={
                        data.update.spreadSeconds > data.thresholds.maxComponentDivergenceSeconds
                          ? 'h-full bg-negative'
                          : 'h-full bg-neutral-info'
                      }
                      style={{
                        width: `${String(
                          data.thresholds.maxComponentDivergenceSeconds > 0
                            ? Math.min(
                                100,
                                Math.round(
                                  (data.update.spreadSeconds /
                                    data.thresholds.maxComponentDivergenceSeconds) *
                                    100,
                                ),
                              )
                            : 0,
                        )}%`,
                      }}
                    />
                  </div>
                </div>

                <dl className="grid grid-cols-1 gap-3 border-t border-brand-border/15 pt-3 font-mono text-xs sm:grid-cols-2">
                  <div>
                    <dt className="text-content-tertiary">
                      {aggregateBasketUncertaintyBps != null
                        ? i18n.t('oracle.basketUncertainty')
                        : i18n.t('oracle.peakFeedUncertainty')}
                    </dt>
                    <dd
                      className={`mt-0.5 text-base font-bold tabular-nums ${
                        aggregateBasketUncertaintyBps != null
                          ? basketUncertaintyExceeded
                            ? 'text-negative'
                            : basketUncertaintyElevated
                              ? 'text-warning'
                              : 'text-neutral-info'
                          : data.update.maxComponentConfidenceBps != null &&
                              data.update.maxComponentConfidenceBps > maxConfLimit
                            ? 'text-negative'
                            : 'text-neutral-info'
                      }`}
                    >
                      {aggregateBasketUncertaintyBps != null
                        ? i18n.t('oracle.aggregatebasketuncertaintybpsBps', {
                            aggregateBasketUncertaintyBps: i18n.fmt.decimal(aggregateBasketUncertaintyBps, 1),
                          })
                        : data.update.maxComponentConfidenceBps != null
                          ? i18n.t('oracle.maxcomponentconfidencebpsBps', {
                              maxComponentConfidenceBps: i18n.fmt.decimal(data.update.maxComponentConfidenceBps, 1),
                            })
                          : i18n.t('analytics.unit.unavailable')}
                    </dd>
                    <dd className="text-xs text-content-tertiary">
                      {aggregateBasketUncertaintyBps != null && maxConfLimit > 0
                        ? i18n.t('oracle.ofBpsBasketCap', {
                            aggregateBasketUncertaintyBps: i18n.fmt.formatCapShare(
                              (aggregateBasketUncertaintyBps / maxConfLimit) * 100,
                            ),
                            maxConfLimit: i18n.fmt.number(maxConfLimit),
                          })
                        : i18n.t('oracle.basketCapBps', { maxConfLimit: i18n.fmt.number(maxConfLimit) })}
                      {adverseMultText ? ` · ${adverseMultText}` : ''}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.ordersSettledOnUpdate')}</dt>
                    <dd className="mt-0.5 text-base font-bold tabular-nums text-content-primary">
                      {i18n.fmt.number(data.settledOrders.length)}
                    </dd>
                    <dd className="text-xs text-content-tertiary">
                      {data.settledOrders.length > 0
                        ? i18n.t('oracle.matchedOn', {
                            minPublishTime: i18n.fmt.formatTimeSecondsUtc(data.update.minPublishTime),
                            maxPublishTime: i18n.fmt.formatTimeSecondsUtc(data.update.maxPublishTime),
                          })
                        : i18n.t('oracle.noOrdersFinalizedOnThisTick')}
                    </dd>
                  </div>
                </dl>
              </div>
            </div>
          </Panel>

          <section
            aria-label={i18n.t('oracle.basketWeightsPieChartAndValue')}
            className="grid gap-6 lg:grid-cols-12"
          >
            <Panel className="min-w-0 lg:col-span-7">
              <OracleBasketPieChart
                components={data.components}
                basketPrice={data.update.basketPrice}
                reconstructedBasketPrice={data.update.reconstructedBasketPrice}
              />
            </Panel>

            <div className="min-w-0 space-y-6 lg:col-span-5">
              <Panel className="p-4 sm:p-5">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <h2 className="text-base font-semibold text-content-primary">
                    {i18n.t('oracle.basketTransformVerification')}
                  </h2>
                  {data.update.reconstructionDiffRaw != null ? (
                    <StatusPill
                      tone={data.update.reconstructionDiffRaw <= 6 ? 'live' : 'degraded'}
                      label={
                        data.update.reconstructionDiffRaw === 0
                          ? i18n.t('oracle.exactSumMatch')
                          : i18n.t('oracle.rawDiff', {
                              reconstructionDiffRaw: String(data.update.reconstructionDiffRaw),
                            })
                      }
                    />
                  ) : null}
                </div>

                <div className="mt-3 border border-brand-border/20 bg-surface-canvas/70 px-3 py-2.5 font-mono text-xs text-content-secondary">
                  <div className="text-xs uppercase tracking-kicker text-content-tertiary">
                    {i18n.t('oracle.immutableV1DisplayFormula')}
                  </div>
                  <div className="mt-1 text-content-primary">
                    {i18n.rich('oracle.plxyDisplaypricecapBasketpriceValue', {
                      displayPriceCap: formatEightDec(i18n, data.update.displayPriceCap, 5),
                      basketPrice: formatEightDec(i18n, data.update.basketPrice),
                      value: (
                        <span className="font-semibold text-content-primary">
                          {i18n.fmt.formatPrice(data.update.basketPrice)}
                        </span>
                      ),
                    })}
                  </div>
                </div>

                <dl className="mt-3 grid grid-cols-1 gap-3 font-mono text-xs wrap-anywhere xs:grid-cols-2">
                  <div className="border border-brand-border/15 bg-surface-canvas/40 p-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('oracle.storedRawBasket')}</dt>
                    <dd className="mt-0.5 font-semibold tabular-nums text-content-primary">
                      {formatEightDec(i18n, data.update.basketPrice)}
                    </dd>
                  </div>
                  <div className="border border-brand-border/15 bg-surface-canvas/40 p-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('oracle.6FxContributions')}</dt>
                    <dd className="mt-0.5 font-semibold tabular-nums text-content-primary">
                      {formatEightDec(i18n, data.update.reconstructedBasketPrice)}
                    </dd>
                  </div>
                  <div className="border border-brand-border/15 bg-surface-canvas/40 p-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('oracle.previousPlxy')}</dt>
                    <dd className="mt-0.5 font-semibold tabular-nums text-content-secondary">
                      {data.update.previousBasketPrice ? (
                        data.navigation.previousId ? (
                          <OraclePriceLink updateId={data.navigation.previousId}>
                            {i18n.fmt.formatPrice(data.update.previousBasketPrice)}
                          </OraclePriceLink>
                        ) : (
                          i18n.fmt.formatPrice(data.update.previousBasketPrice)
                        )
                      ) : (
                        '—'
                      )}
                    </dd>
                  </div>
                  <div className="border border-brand-border/15 bg-surface-canvas/40 p-2.5">
                    <dt className="text-xs text-content-tertiary">{i18n.t('oracle.targetWeightSum')}</dt>
                    <dd className="mt-0.5 font-semibold tabular-nums text-content-secondary">
                      {i18n.fmt.percent(data.update.totalTargetWeightBps / 100, 2)}
                    </dd>
                  </div>
                </dl>
              </Panel>

              <Panel>
                <div className="flex items-center justify-between border-b border-brand-border/20 px-4 py-3 sm:px-5">
                  <h2 className="text-base font-semibold text-content-primary">
                    {i18n.t('oracle.snapshotGuardChecks')}
                  </h2>
                  <span className="font-mono text-xs text-content-tertiary">
                    {i18n.t('oracle.passed', {
                      count: data.admissionChecks.filter((c) => c.status === 'passed').length,
                      count2: data.admissionChecks.length,
                    })}
                  </span>
                </div>
                <ul
                  className="divide-y divide-brand-border/15"
                  aria-label={i18n.t('oracle.snapshotAdmissionChecks')}
                >
                  {data.admissionChecks
                    .map((item) => admissionCheck(i18n, item, data))
                    .map((check) => (
                      <li
                        key={check.key}
                        className="flex flex-wrap items-center justify-between gap-2 px-4 py-2.5 sm:px-5"
                      >
                        <div className="flex min-w-0 items-center gap-2.5">
                          <span
                            aria-hidden="true"
                            className={`inline-flex h-5 w-5 shrink-0 items-center justify-center border font-mono text-xs font-bold ${
                              check.status === 'passed'
                                ? 'border-positive/50 bg-positive/15 text-positive'
                                : check.status === 'warning'
                                  ? 'border-warning/55 bg-warning/15 text-warning'
                                  : check.status === 'failed'
                                    ? 'border-negative/60 bg-negative/15 text-negative'
                                    : 'border-brand-border/35 text-content-tertiary'
                            }`}
                          >
                            {checkGlyph(check.status)}
                          </span>
                          <div className="min-w-0">
                            <div className="text-xs font-semibold text-content-primary">{check.label}</div>
                            <div className="font-mono text-xs text-content-tertiary">{check.threshold}</div>
                          </div>
                        </div>
                        <div className="flex shrink-0 items-center gap-2 font-mono text-xs">
                          <span className="text-content-primary">{check.currentValue}</span>
                          <StatusPill tone={checkTone(check.status)} label={i18n.code(check.status)} />
                        </div>
                      </li>
                    ))}
                </ul>
              </Panel>
            </div>
          </section>

          <section aria-labelledby="update-components-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <div>
                <h2 id="update-components-title" className="text-xl font-semibold">
                  {i18n.t('oracle.period6FeedPythFxComponentBreakdown')}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('oracle.signedPythPricePointsInvertedFx', { maxConfLimit: i18n.fmt.number(maxConfLimit) })}
                </p>
              </div>
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('oracle.6FeedsPersisted', {
                  state:
                    aggregateBasketUncertaintyBps != null
                      ? i18n.t('oracle.basketBpsCap', {
                          aggregateBasketUncertaintyBps: i18n.fmt.decimal(aggregateBasketUncertaintyBps, 1),
                          maxConfLimit: i18n.fmt.number(maxConfLimit),
                        })
                      : '',
                  count: i18n.fmt.number(data.components.length),
                })}
              </span>
            </div>

            <Panel>
              {data.components.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-5xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('oracle.signedPythFxComponentPricesAnd', { id: data.update.id })}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.pair')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.pythFeed')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.targetEffShare')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.normalizedFx')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('oracle.vsBase2')}
                        </th>
                        <th scope="col" className="px-4 py-3 text-right">
                          {i18n.t('analytics.contribution')}
                        </th>
                        <th
                          scope="col"
                          className="px-4 py-3"
                          title={i18n.t('oracle.pythConfidenceIntervalPerFeedAnd', {
                            maxConfLimit: i18n.fmt.number(maxConfLimit),
                          })}
                        >
                          {i18n.t('oracle.uncertainty')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.publishTime')}
                        </th>
                        <th scope="col" className="px-4 py-3">
                          {i18n.t('oracle.pythFeedId')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.components.map((comp) => {
                        const driftExceeded =
                          comp.driftFromMinSeconds != null &&
                          comp.driftFromMinSeconds > data.thresholds.maxComponentDivergenceSeconds
                        const dotColor = currencyColor(comp.symbol)
                        return (
                          <tr
                            key={comp.feedId}
                            className="border-b border-brand-border/15 last:border-0"
                          >
                            <td className="px-4 py-3">
                              <Link
                                to={oracleFeedPath(comp.feedId)}
                                className="flex items-center gap-2 font-mono text-xs font-semibold text-content-primary transition-colors hover:text-brand-peach"
                              >
                                <span
                                  className="h-2.5 w-2.5 shrink-0"
                                  style={{ backgroundColor: dotColor }}
                                  aria-hidden="true"
                                />
                                <span>{comp.symbol}</span>
                              </Link>
                            </td>
                            <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                              <div>
                                {comp.feedSymbol}
                                {comp.inverted ? i18n.t('oracle.inv') : ''}
                              </div>
                              <div className="text-xs text-content-tertiary">
                                {i18n.t('oracle.rawRawprice', {
                                  rawPrice: formatRawPythPrice(i18n, comp.rawPrice, comp.exponent),
                                })}
                              </div>
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                              <div className="font-semibold text-content-primary">
                                {comp.effectiveShareBps != null
                                  ? i18n.fmt.percent(comp.effectiveShareBps / 100, 2)
                                  : '—'}
                              </div>
                              <div className="text-xs text-content-tertiary">
                                {i18n.t('oracle.targetState', {
                                  state: comp.weightBps != null ? i18n.fmt.percent(comp.weightBps / 100, 1) : '—',
                                })}
                              </div>
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums">
                              <div className="font-semibold text-content-primary">
                                {formatEightDec(i18n, comp.price)}
                              </div>
                              <div className="text-xs text-content-tertiary">
                                {i18n.t('oracle.base', { basePrice: formatEightDec(i18n, comp.basePrice) })}
                              </div>
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs font-semibold tabular-nums">
                              <span
                                className={
                                  comp.changeFromBaseBps != null
                                    ? comp.changeFromBaseBps > 0
                                      ? 'text-positive'
                                      : comp.changeFromBaseBps < 0
                                        ? 'text-negative'
                                        : 'text-content-secondary'
                                    : 'text-content-tertiary'
                                }
                              >
                                {formatSignedPercentFromBps(i18n, comp.changeFromBaseBps)}
                              </span>
                            </td>
                            <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-primary">
                              {formatEightDec(i18n, comp.contribution)}
                            </td>
                            <td className="px-4 py-3">
                              <UncertaintyBandCell
                                confidenceBps={comp.confidenceBps}
                                basketImpactBps={computeComponentBasketImpactBps(
                                  comp.confidenceBps,
                                  comp.effectiveShareBps ?? comp.weightBps,
                                )}
                                basketCapBps={maxConfLimit}
                                basketExceeded={basketUncertaintyExceeded}
                              />
                            </td>
                            <td className="px-4 py-3 font-mono text-xs tabular-nums">
                              <div className="text-content-secondary">
                                {i18n.fmt.formatTimeSecondsUtc(comp.publishTime)}
                              </div>
                              <div
                                className={`text-xs ${
                                  driftExceeded ? 'font-semibold text-negative' : 'text-content-tertiary'
                                }`}
                              >
                                {comp.driftFromMinSeconds != null
                                  ? i18n.t('oracle.sDrift', {
                                      driftFromMinSeconds: i18n.fmt.number(comp.driftFromMinSeconds),
                                    })
                                  : '—'}
                              </div>
                            </td>
                            <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                              <Link
                                to={oracleFeedPath(comp.feedId)}
                                title={i18n.t('oracle.inspectPythFeed', {
                                  feedSymbol: comp.feedSymbol,
                                  feedId: comp.feedId,
                                })}
                                className="text-brand-peach hover:underline"
                              >
                                {shortFeedId(comp.feedId)}
                              </Link>
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('oracle.componentPricesUnavailable')}
                  message={i18n.t('oracle.thisHistoricalPayloadRowDidNot')}
                />
              )}
            </Panel>
          </section>

          {(() => {
            const settledLiquidations = data.settledLiquidations ?? []
            const hasOrders = data.settledOrders.length > 0
            const hasLiquidations = settledLiquidations.length > 0
            const summaryParts: string[] = []
            if (hasOrders) {
              summaryParts.push(
                i18n.t('oracle.orderCount', { count: data.settledOrders.length }),
              )
            }
            if (hasLiquidations) {
              summaryParts.push(
                i18n.t('oracle.liquidationCount', { count: settledLiquidations.length }),
              )
            }
            const summaryLabel =
              summaryParts.length > 0 ? summaryParts.join(' · ') : i18n.t('oracle.period0Executions')

            return (
              <section aria-labelledby="update-orders-title" className="space-y-4">
                <div className="flex flex-wrap items-baseline justify-between gap-2">
                  <div>
                    <h2 id="update-orders-title" className="text-xl font-semibold">
                      {i18n.t('oracle.ordersLiquidationsSettledWithThisPrice')}
                    </h2>
                    <p className="mt-1 text-xs text-content-tertiary">
                      {i18n.t('oracle.perpsOrdersAndPermissionlessLiquidationsExecuted', {
                        minPublishTime: i18n.fmt.formatTimeSecondsUtc(data.update.minPublishTime),
                        maxPublishTime: i18n.fmt.formatTimeSecondsUtc(data.update.maxPublishTime),
                      })}
                    </p>
                  </div>
                  <span className="font-mono text-xs text-content-tertiary">{summaryLabel}</span>
                </div>

                {hasLiquidations ? (
                  <Panel>
                    <div className="border-b border-brand-border/20 bg-app-bg/40 px-4 py-2.5 flex items-center justify-between gap-2">
                      <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                        {i18n.t('oracle.onChainLiquidations', { count: settledLiquidations.length })}
                      </span>
                      <StatusPill tone="blocked" label={i18n.t('oracle.permissionlessLiquidation')} />
                    </div>
                    <div className="overflow-x-auto">
                      <table className="w-full min-w-3xl text-left text-sm">
                        <caption className="sr-only">
                          {i18n.t('oracle.liquidationsSettledWithOraclePriceUpdate', { id: data.update.id })}
                        </caption>
                        <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                          <tr>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.event')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.account')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.side')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-right">
                              {i18n.t('oracle.sizeLiquidated')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-right">
                              {i18n.t('analytics.liquidationPrice')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-right">
                              {i18n.t('analytics.keeperBounty')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('oracle.executedUtc')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.transaction')}
                            </th>
                          </tr>
                        </thead>
                        <tbody>
                          {settledLiquidations.map((liq) => {
                            const sideLower = liq.side?.toLowerCase()
                            const isLong = sideLower === 'long' || sideLower === 'bull'
                            const isShort = sideLower === 'short' || sideLower === 'bear'
                            const eventId = `${liq.txHash}:${String(liq.logIndex)}`
                            return (
                              <tr key={eventId} className="border-b border-brand-border/15 last:border-0">
                                <td className="px-4 py-3">
                                  <StatusPill tone="blocked" label={i18n.t('analytics.liquidated')} />
                                </td>
                                <td className="px-4 py-3 font-mono text-xs">
                                  <Link
                                    to={`/wallets/${liq.account.toLowerCase()}`}
                                    className="text-brand-peach hover:underline"
                                  >
                                    {shortAddress(liq.account)}
                                  </Link>
                                </td>
                                <td className="px-4 py-3 font-mono text-xs font-semibold uppercase">
                                  <span
                                    className={
                                      isLong
                                        ? 'text-positive'
                                        : isShort
                                          ? 'text-negative'
                                          : 'text-content-secondary'
                                    }
                                  >
                                    {i18n.code(liq.side ?? '—')}
                                  </span>
                                </td>
                                <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-primary">
                                  {liq.sizeDelta ? i18n.fmt.formatPlxyQuantity(liq.sizeDelta) : '—'}
                                </td>
                                <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-primary">
                                  {liq.liquidationPrice
                                    ? `${i18n.fmt.formatPrice(liq.liquidationPrice)} PLXY`
                                    : '—'}
                                </td>
                                <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                                  {liq.keeperBountyAssets ? i18n.fmt.formatAssets(liq.keeperBountyAssets) : '—'}
                                </td>
                                <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                                  {i18n.fmt.formatUtcWithSeconds(liq.occurredAt)}
                                </td>
                                <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                                  <TxHashLink txHash={liq.txHash} eventId={eventId} />
                                </td>
                              </tr>
                            )
                          })}
                        </tbody>
                      </table>
                    </div>
                  </Panel>
                ) : null}

                {hasOrders ? (
                  <Panel>
                    {hasLiquidations ? (
                      <div className="border-b border-brand-border/20 bg-app-bg/40 px-4 py-2.5">
                        <span className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                          {i18n.t('oracle.ordersFinalized', { count: data.settledOrders.length })}
                        </span>
                      </div>
                    ) : null}
                    <div className="overflow-x-auto">
                      <table className="w-full min-w-3xl text-left text-sm">
                        <caption className="sr-only">
                          {i18n.t('oracle.perpsOrdersSettledWithOraclePrice', { id: data.update.id })}
                        </caption>
                        <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                          <tr>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.order')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.trader')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.side')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.status')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-right">
                              {i18n.t('analytics.executionPrice')}
                            </th>
                            <th scope="col" className="px-4 py-3 text-right">
                              {i18n.t('oracle.oracleMark')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('oracle.finalizedUtc')}
                            </th>
                            <th scope="col" className="px-4 py-3">
                              {i18n.t('analytics.transaction')}
                            </th>
                          </tr>
                        </thead>
                        <tbody>
                          {data.settledOrders.map((order) => {
                            const sideLower = order.side?.toLowerCase()
                            const isLong = sideLower === 'long' || sideLower === 'bull'
                            const isShort = sideLower === 'short' || sideLower === 'bear'
                            return (
                              <tr
                                key={order.orderId}
                                className="border-b border-brand-border/15 last:border-0"
                              >
                                <td className="px-4 py-3 font-mono text-xs font-semibold text-content-primary">
                                  #{order.orderId}
                                </td>
                                <td className="px-4 py-3 font-mono text-xs">
                                  {order.account ? (
                                    <Link
                                      to={`/wallets/${order.account}`}
                                      className="text-brand-peach hover:underline"
                                    >
                                      {shortAddress(order.account)}
                                    </Link>
                                  ) : (
                                    <span className="text-content-tertiary">—</span>
                                  )}
                                </td>
                                <td className="px-4 py-3 font-mono text-xs font-semibold uppercase">
                                  <span
                                    className={
                                      isLong
                                        ? 'text-positive'
                                        : isShort
                                          ? 'text-negative'
                                          : 'text-content-secondary'
                                    }
                                  >
                                    {i18n.code(order.side ?? '—')}
                                  </span>
                                </td>
                                <td className="px-4 py-3">
                                  <StatusPill
                                    tone={order.status === 'Executed' ? 'live' : 'degraded'}
                                    label={i18n.code(order.status)}
                                  />
                                </td>
                                <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-primary">
                                  {order.executionPrice
                                    ? `${i18n.fmt.formatPrice(order.executionPrice)} PLXY`
                                    : '—'}
                                </td>
                                <td className="px-4 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                                  {order.executionOraclePrice
                                    ? `${i18n.fmt.formatPrice(order.executionOraclePrice)} PLXY`
                                    : '—'}
                                </td>
                                <td className="px-4 py-3 font-mono text-xs text-content-secondary">
                                  {order.terminalTimestamp
                                    ? i18n.fmt.formatUtcWithSeconds(order.terminalTimestamp)
                                    : '—'}
                                </td>
                                <td className="whitespace-nowrap px-4 py-3 font-mono text-xs">
                                  {order.txHash ? (
                                    <TxHashLink txHash={order.txHash} />
                                  ) : (
                                    <span className="text-content-tertiary">—</span>
                                  )}
                                </td>
                              </tr>
                            )
                          })}
                        </tbody>
                      </table>
                    </div>
                  </Panel>
                ) : null}

                {!hasOrders && !hasLiquidations ? (
                  <Panel>
                    <EmptyState
                      title={i18n.t('oracle.noOrdersOrLiquidationsSettledOn')}
                      message={i18n.t('oracle.basketworkerContinuouslyCachesAdmittedPythUpdates')}
                    />
                  </Panel>
                ) : null}
              </section>
            )
          })()}
        </>
      ) : null}
    </AnalyticsPage>
  )
}
