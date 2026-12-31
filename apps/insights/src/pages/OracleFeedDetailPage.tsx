import { type Messages, useMessages } from '../i18n/oracle'
import { useState } from 'react'
import { Link, useParams } from 'react-router-dom'
import {
  InsightsApiError,
  isValidOracleFeedId,
  oracleFeedPath,
  oracleUpdatePath,
  useOracleFeedDetail,
  type OracleFeedHistoryPoint,
} from '../api'
import { ArbiscanButton, CopyButton } from '../components/ActionButtons'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { BreadcrumbActionLink, PageBreadcrumbBar } from '../components/PageBreadcrumbBar'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { TxHashLink } from '../components/TxHashLink'
import { UncertaintyBandCell } from '../components/UncertaintyBandCell'
import { EmptyState, ErrorState, LoadingState, Panel } from '../components/ui'
import { chartInspection } from '../components/chartInspection'
import { useContainerWidth } from '../hooks/useContainerWidth'
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { currencyColor } from '../utils/currencyColor'
import { shortAddress } from '../utils/format'
import { SlidingGroup } from '../components/SlidingGroup'

function formatEightDec(i18n: Messages, raw: string | null | undefined): string {
  if (!raw || !/^-?\d+$/.test(raw)) return '—'
  const n = Number(raw) / 1e8
  if (!Number.isFinite(n)) return '—'
  return i18n.fmt.decimal(n, 5)
}

function formatRawPythPrice(i18n: Messages, raw: string | null | undefined, exponent: number | null): string {
  if (!raw || !/^-?\d+$/.test(raw) || exponent == null) return '—'
  const val = Number(raw) * 10 ** exponent
  if (!Number.isFinite(val)) return '—'
  const decimals = Math.min(6, Math.max(2, Math.abs(exponent)))
  return i18n.fmt.decimal(val, decimals)
}

function numericRawPrice(raw: string, exponent: number | null): number | null {
  if (!/^-?\d+$/.test(raw) || exponent == null) return null
  const val = Number(raw) * 10 ** exponent
  return Number.isFinite(val) ? val : null
}

function numericNormalizedPrice(raw: string): number | null {
  if (!/^-?\d+$/.test(raw)) return null
  const val = Number(raw) / 1e8
  return Number.isFinite(val) ? val : null
}

function formatSignedPercentFromBps(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  const sign = pct > 0 ? '+' : ''
  return `${sign}${i18n.fmt.percent(pct, 2)}`
}

function shortFeedId(feedId: string): string {
  if (feedId.length <= 18) return feedId
  return `${feedId.slice(0, 10)}…${feedId.slice(-6)}`
}

function formatAxisTimeUtc(i18n: Messages, iso: string): string {
  const ms = Date.parse(iso)
  if (!Number.isFinite(ms)) return ''
  const d = new Date(ms)
  return i18n.fmt.date(d, { hour: '2-digit', minute: '2-digit' })
}

interface FeedPriceChartProps {
  points: readonly OracleFeedHistoryPoint[]
  mode: 'raw' | 'normalized'
  accentColor: string
  pairLabel: string
  exponent: number | null
  basePriceEightDec: string
  basketCapBps: number
}

function FeedPriceAndUncertaintyChart({
  points,
  mode,
  accentColor,
  pairLabel,
  exponent,
  basePriceEightDec,
  basketCapBps,
}: FeedPriceChartProps) {
  const i18n = useMessages()
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)
  const [chartRef, width] = useContainerWidth(960)

  const parsed = points
    .map((pt) => {
      const value =
        mode === 'raw'
          ? numericRawPrice(pt.rawPrice, pt.exponent ?? exponent)
          : numericNormalizedPrice(pt.price)
      if (value == null || value <= 0) return null
      const confBps =
        pt.confidenceBps != null && Number.isFinite(pt.confidenceBps)
          ? Math.max(0, pt.confidenceBps)
          : null
      const halfBand = value * ((confBps ?? 0) / 10_000)
      return {
        pt,
        value,
        confBps,
        low: value - halfBand,
        high: value + halfBand,
      }
    })
    .filter((item): item is NonNullable<typeof item> => item !== null)

  if (parsed.length < 2) {
    return (
      <EmptyState
        title={i18n.t('oracle.period24hFeedHistoryUnavailable')}
        message={i18n.t('oracle.needAtLeastTwoPersistedSnapshots')}
      />
    )
  }

  const height = 292
  const padLeft = 12
  const padRight = 12
  const priceTop = 20
  const priceBottom = 186
  const priceH = priceBottom - priceTop
  const dividerY = 198
  const barTop = 216
  const barBottom = 266
  const barH = barBottom - barTop
  const plotW = width - padLeft - padRight

  const spotValues = parsed.map((d) => d.value)
  const spotMin = Math.min(...spotValues)
  const spotMax = Math.max(...spotValues)
  const allValues = parsed.flatMap((d) => [d.low, d.high, d.value])
  const minVal = Math.min(...allValues)
  const maxVal = Math.max(...allValues)
  const rawSpan = maxVal - minVal
  const padding = rawSpan > 0 ? rawSpan * 0.14 : Math.max(minVal * 0.001, 1e-6)
  const domainMin = minVal - padding
  const domainMax = maxVal + padding
  const domainSpan = domainMax - domainMin

  const confValues = parsed.map((d) => d.confBps).filter((v): v is number => v != null)
  const maxObservedConf = confValues.length > 0 ? Math.max(...confValues) : 0
  const confScaleMax = Math.max(
    maxObservedConf * 1.15,
    Math.min(basketCapBps, maxObservedConf * 2.2),
    2,
  )
  const showCapLine = basketCapBps > 0 && basketCapBps <= confScaleMax

  const xAt = (i: number) => padLeft + (i / (parsed.length - 1)) * plotW
  const yPriceAt = (v: number) => priceTop + (1 - (v - domainMin) / domainSpan) * priceH
  const barWidth = Math.min(14, (plotW / parsed.length) * 0.68)

  const linePath = parsed
    .map((d, i) => `${i === 0 ? 'M' : 'L'}${xAt(i).toFixed(1)},${yPriceAt(d.value).toFixed(1)}`)
    .join(' ')

  // Ensure even ultra-tight ±0.3 bps bands render a subtle 2px envelope around the spot line
  const upperCoords = parsed.map((d, i) => {
    const yMid = yPriceAt(d.value)
    const yHigh = Math.min(yPriceAt(d.high), yMid - 1.5)
    return `${xAt(i).toFixed(1)},${Math.max(priceTop, yHigh).toFixed(1)}`
  })
  const lowerCoords = parsed
    .map((d, i) => {
      const yMid = yPriceAt(d.value)
      const yLow = Math.max(yPriceAt(d.low), yMid + 1.5)
      return `${xAt(i).toFixed(1)},${Math.min(priceBottom, yLow).toFixed(1)}`
    })
    .reverse()
  const bandPath = `M${upperCoords.join(' L')} L${lowerCoords.join(' L')} Z`

  const baseNum = mode === 'normalized' ? numericNormalizedPrice(basePriceEightDec) : null
  const showBaseLine = baseNum != null && baseNum >= domainMin && baseNum <= domainMax

  const activeIndex = hoveredIdx != null && hoveredIdx < parsed.length ? hoveredIdx : parsed.length - 1
  const active = parsed[activeIndex]
  const decimals = mode === 'raw' ? Math.min(5, Math.max(2, Math.abs(exponent ?? -5))) : 5
  const activeConfColor =
    active.confBps != null && basketCapBps > 0 && active.confBps > basketCapBps
      ? 'text-negative'
      : active.confBps != null && basketCapBps > 0 && active.confBps >= basketCapBps * 0.7
        ? 'text-warning'
        : 'text-neutral-info'

  return (
    <div className="space-y-2.5">
      <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
        <div className="flex flex-wrap items-center gap-2 text-content-secondary">
          <span className="font-semibold" style={{ color: accentColor }}>
            {pairLabel} · {i18n.fmt.decimal(active.value, decimals)}
          </span>
          {active.confBps != null ? (
            <span className={activeConfColor}>
              {i18n.t('oracle.confbpsBps', { confBps: i18n.fmt.decimal(active.confBps, 1) })}
            </span>
          ) : null}
          {active.pt.basketImpactBps != null ? (
            <span className="text-content-tertiary">
              {i18n.t('oracle.basket', {
                basketImpactBps: i18n.fmt.formatBasketImpactBps(active.pt.basketImpactBps),
              })}
            </span>
          ) : null}
        </div>
        <span className="text-xs text-content-tertiary">{i18n.fmt.formatUtcWithSeconds(active.pt.timestamp)}</span>
      </div>

      <div ref={chartRef} className="relative border border-brand-border/20 bg-app-bg/70 p-2">
        <svg
          viewBox={`0 0 ${String(width)} ${String(height)}`}
          className="h-auto w-full cursor-crosshair touch-pan-y touch-pinch-zoom select-none font-mono text-2xs"
          aria-label={i18n.t('oracle.period24HourSpotPriceAndUncertainty', { pairLabel })}
          {...chartInspection({
            count: parsed.length,
            index: activeIndex,
            width,
            xAt,
            select: setHoveredIdx,
            valueText: `${i18n.fmt.formatUtcWithSeconds(active.pt.timestamp)}, ${pairLabel} ${i18n.fmt.decimal(active.value, decimals)}, ${active.confBps == null ? i18n.t('oracle.uncertaintyUnavailable') : '±' + i18n.fmt.decimal(active.confBps, 1) + i18n.t('oracle.bps')}`,
          })}
        >
          {/* Price pane horizontal gridlines */}
          {[0, 0.5, 1].map((frac) => {
            const y = priceTop + frac * priceH
            return (
              <line
                key={frac}
                x1={padLeft}
                x2={width - padRight}
                y1={y}
                y2={y}
                stroke="color-mix(in srgb, var(--color-brand-border) 12%, transparent)"
                strokeDasharray="3 4"
              />
            )
          })}

          {showBaseLine ? (
            <line
              x1={padLeft}
              x2={width - padRight}
              y1={yPriceAt(baseNum)}
              y2={yPriceAt(baseNum)}
              stroke="color-mix(in srgb, var(--color-brand-border) 45%, transparent)"
              strokeDasharray="4 3"
            />
          ) : null}

          {/* Shaded ± uncertainty envelope */}
          <path d={bandPath} fill={accentColor} fillOpacity={0.22} />

          {/* Spot price line */}
          <path d={linePath} fill="none" stroke={accentColor} strokeWidth={2} />

          {/* Sub-pane divider & uncertainty header labels */}
          <line
            x1={padLeft}
            x2={width - padRight}
            y1={dividerY}
            y2={dividerY}
            stroke="color-mix(in srgb, var(--color-brand-border) 22%, transparent)"
          />
          <text x={padLeft + 2} y={dividerY + 13} fill="var(--color-content-tertiary)">
            <tspan className="hidden xs:inline">{i18n.t('oracle.uncertaintyBps')}</tspan>
            {i18n.t('oracle.peakBps', { maxObservedConf: i18n.fmt.decimal(maxObservedConf, 1) })}
          </text>
          <text x={width - padRight - 2} y={dividerY + 13} textAnchor="end" fill="var(--color-content-tertiary)">
            {i18n.t('oracle.scale0Bps', { confScaleMax: i18n.fmt.decimal(confScaleMax, 1) })}
          </text>

          {/* Optional basket cap reference line in uncertainty sub-pane */}
          {showCapLine ? (
            <>
              <line
                x1={padLeft}
                x2={width - padRight}
                y1={barBottom - (basketCapBps / confScaleMax) * barH}
                y2={barBottom - (basketCapBps / confScaleMax) * barH}
                stroke="color-mix(in srgb, var(--color-negative) 65%, transparent)"
                strokeDasharray="4 3"
              />
              <text
                x={width - padRight - 2}
                y={Math.max(barTop + 9, barBottom - (basketCapBps / confScaleMax) * barH - 3)}
                textAnchor="end"
                fill="var(--color-chart-accent)"
              >
                {i18n.t('oracle.bpsBasketCap', { basketCapBps: i18n.fmt.number(basketCapBps) })}
              </text>
            </>
          ) : null}

          {/* Synchronized uncertainty bars */}
          {parsed.map((d, i) => {
            if (d.confBps == null) return null
            const h = Math.max(2, Math.min(barH, (d.confBps / confScaleMax) * barH))
            const fill =
              basketCapBps > 0 && d.confBps > basketCapBps
                ? 'var(--color-negative)'
                : basketCapBps > 0 && d.confBps >= basketCapBps * 0.7
                  ? 'var(--color-warning)'
                  : 'var(--color-neutral-info)'
            const isSelected = i === activeIndex
            return (
              <rect
                key={`bar-${d.pt.timestamp}-${String(i)}`}
                x={xAt(i) - barWidth / 2}
                y={barBottom - h}
                width={barWidth}
                height={h}
                fill={fill}
                fillOpacity={isSelected ? 1 : 0.68}
              />
            )
          })}

          {/* Shared hover crosshair spanning both panes */}
          <line
            x1={xAt(activeIndex)}
            x2={xAt(activeIndex)}
            y1={priceTop}
            y2={barBottom}
            stroke="color-mix(in srgb, var(--color-content-primary) 30%, transparent)"
            strokeDasharray="2 3"
          />
          <circle
            cx={xAt(activeIndex)}
            cy={yPriceAt(active.value)}
            r={3.5}
            fill={accentColor}
            stroke="var(--color-app-bg)"
            strokeWidth={1.5}
          />

          {/* Price axis labels */}
          <text x={padLeft + 2} y={priceTop - 5} fill="var(--color-content-tertiary)">
            {i18n.t('oracle.high', { spotMax: i18n.fmt.decimal(spotMax, decimals) })}
          </text>
          <text x={padLeft + 2} y={priceBottom - 4} fill="var(--color-content-tertiary)">
            {i18n.t('oracle.lowSpotmin', { spotMin: i18n.fmt.decimal(spotMin, decimals) })}
          </text>

          {/* Shared X-axis UTC timestamps */}
          <text x={padLeft} y={height - 6} fill="var(--color-content-tertiary)">
            {formatAxisTimeUtc(i18n, parsed[0].pt.timestamp)} UTC
          </text>
          <text x={width / 2} y={height - 6} textAnchor="middle" fill="var(--color-content-tertiary)">
            <tspan className="hidden xs:inline">
              {i18n.t('oracle.timestampUtc', {
                timestamp: formatAxisTimeUtc(i18n, parsed[Math.floor(parsed.length / 2)].pt.timestamp),
              })}
            </tspan>
            {i18n.t('oracle.samples', { count: parsed.length })}
          </text>
          <text x={width - padRight} y={height - 6} textAnchor="end" fill="var(--color-content-tertiary)">
            {formatAxisTimeUtc(i18n, parsed[parsed.length - 1].pt.timestamp)} UTC
          </text>
        </svg>
      </div>
    </div>
  )
}

export function OracleFeedDetailPage() {
  const i18n = useMessages()
  const { feedId = '' } = useParams()
  const validParam = isValidOracleFeedId(feedId)
  const feedQuery = useOracleFeedDetail(feedId)
  const protocol = useProtocolContext()
  const [priceMode, setPriceMode] = useState<'raw' | 'normalized'>('raw')

  const data = feedQuery.data
  const chain = resolvePerpsChain(data?.network.chainId ?? protocol.chainId)
  const maxConfLimit = data?.thresholds.maxConfidenceRatioBps ?? 25
  const dotColor = currencyColor(data?.feed.symbol ?? '')

  const awaitingDeploy =
    feedQuery.isError &&
    feedQuery.error instanceof InsightsApiError &&
    feedQuery.error.status === 404 &&
    !validParam

  const age = data?.latest.ageSeconds
  const limit = data?.thresholds.orderStalenessLimitSeconds
  const ageTone: StatusTone = age == null || limit == null ? 'info' : age > limit ? 'stale' : 'live'

  const basketExceeded =
    data?.latest.aggregateBasketUncertaintyBps != null &&
    maxConfLimit > 0 &&
    data.latest.aggregateBasketUncertaintyBps > maxConfLimit

  const pythContract = data?.feed.pythContractAddress ?? null
  const updateHex = data?.latest.latestUpdateDataHex ?? null
  const updateHexByteLength = updateHex ? Math.max(0, (updateHex.replace(/^0x/, '').length) / 2) : 0
  const publishUnix =
    data?.latest.publishTime != null ? Math.floor(Date.parse(data.latest.publishTime) / 1000) : null

  const castVerifyCommand =
    data && pythContract && updateHex && publishUnix != null
      ? `cast call ${pythContract} "parsePriceFeedUpdates(bytes[],bytes32[],uint64,uint64)((bytes32,(int64,uint64,int32,uint256),(int64,uint64,int32,uint256))[])" "[${updateHex.slice(0, 26)}...]" "[${data.feed.feedId}]" ${String(publishUnix)} ${String(publishUnix + 1)} --value 1wei --rpc-url <ARBITRUM_RPC_URL>`
      : null

  const fullCastVerifyCommand =
    data && pythContract && updateHex && publishUnix != null
      ? `cast call ${pythContract} "parsePriceFeedUpdates(bytes[],bytes32[],uint64,uint64)((bytes32,(int64,uint64,int32,uint256),(int64,uint64,int32,uint256))[])" "[${updateHex}]" "[${data.feed.feedId}]" ${String(publishUnix)} ${String(publishUnix + 1)} --value 1wei --rpc-url <ARBITRUM_RPC_URL>`
      : null

  const bannerTone: StatusTone = !validParam
    ? 'blocked'
    : feedQuery.isError
      ? 'degraded'
      : data
        ? 'live'
        : 'unknown'

  const bannerStatus = !validParam
    ? i18n.t('oracle.invalidPythFxFeedIdentifier')
    : feedQuery.isError
      ? i18n.t('oracle.pythFeedTelemetryUnavailable')
      : data
        ? `${data.feed.pythSymbol} · ${data.feed.inverted ? i18n.t('oracle.invertedTo', { symbol: data.feed.symbol }) : data.feed.symbol}`
        : i18n.t('oracle.loadingPythFxFeedTelemetry')

  return (
    <div className="space-y-8">
      <DataFreshnessBanner
        loading={feedQuery.isLoading}
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? protocol.releaseVersion}
        observedAt={data?.observedAt}
        tone={bannerTone}
        statusLabel={bannerStatus}
      />

      <PageBreadcrumbBar
        items={[
          { label: i18n.t('analytics.markets'), to: '/execution' },
          { label: i18n.t('analytics.oracle'), to: '/oracle' },
          { label: data ? data.feed.pythSymbol : shortFeedId(feedId) },
        ]}
        rightSlot={
          data ? (
            <>
              {data.allFeeds.length > 0 ? (
                <SlidingGroup
                  as="nav"
                  indicatorClassName="border border-brand-peach/60 bg-brand-peach/15"
                  aria-label={i18n.t('oracle.switchPythFxFeed')}
                  className="grid w-full grid-cols-3 gap-1.5 xs:flex xs:w-auto xs:flex-wrap"
                >
                  {data.allFeeds.map((item) => {
                    const active = item.feedId.toLowerCase() === data.feed.feedId.toLowerCase()
                    const itemColor = currencyColor(item.symbol)
                    return (
                      <Link
                        key={item.feedId}
                        aria-current={active ? 'page' : undefined}
                        to={oracleFeedPath(item.feedId)}
                        className={`inline-flex min-h-touch items-center justify-center gap-1.5 border px-2 font-mono text-xs leading-none transition-colors lg:min-h-control ${
                          active
                            ? 'border-transparent font-semibold text-brand-peach'
                            : 'border-brand-border/25 text-content-secondary hover:border-brand-peach/50 hover:text-content-primary'
                        }`}
                      >
                        <span
                          className="h-2 w-2 shrink-0"
                          style={{ backgroundColor: itemColor }}
                          aria-hidden="true"
                        />
                        <span>{item.symbol.split('/')[0]}</span>
                      </Link>
                    )
                  })}
                </SlidingGroup>
              ) : null}
              {data.latest.updateId ? (
                <BreadcrumbActionLink to={oracleUpdatePath(data.latest.updateId)}>
                  {i18n.t('oracle.latestUpdate', { updateId: data.latest.updateId })}
                </BreadcrumbActionLink>
              ) : null}
            </>
          ) : null
        }
      />

      {!validParam ? (
        <Panel className="p-6">
          <EmptyState
            pageHeading
            title={i18n.t('oracle.invalidPythFxFeedIdentifier')}
            message={i18n.t('oracle.provideOneOfThe6Canonical')}
          />
        </Panel>
      ) : feedQuery.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : awaitingDeploy ? (
        <Panel className="p-6">
          <EmptyState
            pageHeading
            title={i18n.t('oracle.pythFeedEndpointAwaitingBackendDeployment')}
            message={i18n.t('oracle.deployGetApiInsightsV1OracleFeedsFeedid')}
          />
        </Panel>
      ) : feedQuery.isError ? (
        <ErrorState
          pageHeading
          title={i18n.t('oracle.unableToLoadPythFeedTelemetry')}
          message={i18n.error(feedQuery.error)}
          onRetry={() => void feedQuery.refetch()}
        />
      ) : data ? (
        <>
          {/* Hero: Feed identity, live quote, and Plether basket role */}
          <Panel className="p-5 sm:p-6">
            <div className="grid gap-6 lg:grid-cols-12">
              <div className="space-y-4 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center gap-2">
                  <span className="h-3 w-3 shrink-0" style={{ backgroundColor: dotColor }} aria-hidden="true" />
                  <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('oracle.pythFxFeed', { pythSymbol: data.feed.pythSymbol })}
                  </p>
                  <StatusPill
                    tone={ageTone}
                    label={
                      age == null
                        ? i18n.t('oracle.persisted')
                        : i18n.t('oracle.stateAgeOld', {
                            state: ageTone === 'stale' ? i18n.t('analytics.stale') : i18n.t('oracle.persisted'),
                            age: i18n.fmt.formatDurationCompact(age),
                          })
                    }
                    title={age == null ? undefined : i18n.t('oracle.persistedFeedSOld', { age: i18n.fmt.number(age) })}
                  />
                  <span className="border border-brand-border/30 bg-app-bg px-2 py-0.5 font-mono text-xs text-content-secondary">
                    {data.feed.historyChannel}
                  </span>
                  {data.feed.inverted ? (
                    <span className="border border-neutral-info/40 bg-neutral-info/10 px-2 py-0.5 font-mono text-xs text-neutral-info">
                      {i18n.t('oracle.inverted', { symbol: data.feed.symbol })}
                    </span>
                  ) : null}
                </div>

                <div className="flex flex-wrap items-end justify-between gap-3">
                  <div>
                    <h1 className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {priceMode === 'raw'
                        ? formatRawPythPrice(i18n, data.latest.rawPrice, data.feed.exponent)
                        : formatEightDec(i18n, data.latest.price)}
                      <span className="ml-2 text-xl font-medium text-content-secondary">
                        {priceMode === 'raw' ? data.feed.feedSymbol : data.feed.symbol}
                      </span>
                    </h1>
                    <div className="mt-1.5 flex flex-wrap items-center gap-3 font-mono text-xs tabular-nums">
                      {data.latest.confidenceBps != null ? (
                        <span
                          className={
                            basketExceeded ||
                            (maxConfLimit > 0 && data.latest.confidenceBps > maxConfLimit)
                              ? 'text-negative'
                              : maxConfLimit > 0 &&
                                  data.latest.confidenceBps >= maxConfLimit * 0.7
                                ? 'text-warning'
                                : 'text-neutral-info'
                          }
                        >
                          {i18n.t('oracle.bpsUncertainty', {
                            confidenceBps: i18n.fmt.decimal(data.latest.confidenceBps, 1),
                          })}
                        </span>
                      ) : null}
                      {data.latest.change24hBps != null ? (
                        <span
                          className={
                            data.latest.change24hBps > 0
                              ? 'text-positive'
                              : data.latest.change24hBps < 0
                                ? 'text-negative'
                                : 'text-content-secondary'
                          }
                        >
                          {i18n.t('oracle.change24hbps24h', {
                            change24hBps: formatSignedPercentFromBps(i18n, data.latest.change24hBps),
                          })}
                        </span>
                      ) : null}
                      {data.latest.changeFromBaseBps != null ? (
                        <span className="text-content-tertiary">
                          {i18n.t('oracle.vsBase', {
                            changeFromBaseBps: formatSignedPercentFromBps(i18n, data.latest.changeFromBaseBps),
                            basePrice: formatEightDec(i18n, data.feed.basePrice),
                          })}
                        </span>
                      ) : null}
                    </div>
                  </div>

                  {/* Raw vs Normalized toggle */}
                  <SlidingGroup
                    indicatorClassName="bg-brand-peach/20"
                    role="group"
                    aria-label={i18n.t('oracle.priceDisplayOrientation')}
                    className="inline-flex border border-brand-border/35 bg-app-bg p-0.5 font-mono text-xs"
                  >
                    <button
                      type="button"
                      aria-pressed={priceMode === 'raw'}
                      onClick={() => {
                        setPriceMode('raw')
                      }}
                      className={`min-h-touch px-2.5 py-1 transition-colors lg:min-h-control ${
                        priceMode === 'raw'
                          ? 'font-semibold text-brand-peach'
                          : 'text-content-tertiary hover:text-content-primary'
                      }`}
                    >
                      {i18n.t('oracle.rawFeedsymbol', { feedSymbol: data.feed.feedSymbol })}
                    </button>
                    <button
                      type="button"
                      aria-pressed={priceMode === 'normalized'}
                      onClick={() => {
                        setPriceMode('normalized')
                      }}
                      className={`min-h-touch px-2.5 py-1 transition-colors lg:min-h-control ${
                        priceMode === 'normalized'
                          ? 'font-semibold text-brand-peach'
                          : 'text-content-tertiary hover:text-content-primary'
                      }`}
                    >
                      {i18n.t('oracle.normalized', { symbol: data.feed.symbol })}
                    </button>
                  </SlidingGroup>
                </div>

                {/* Hex Feed ID + verification links */}
                <div className="space-y-2 border-t border-brand-border/15 pt-3">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <span className="font-mono text-xs uppercase tracking-kicker text-content-tertiary">
                      {i18n.t('oracle.pythHermesFeedIdBytes32')}
                    </span>
                    <CopyButton
                      value={data.feed.feedId}
                      hoverLabel={i18n.t('oracle.copyId')}
                      ariaLabel={i18n.t('oracle.copyPythFeedId', { feedId: data.feed.feedId })}
                    />
                  </div>
                  <code className="block break-all border border-brand-border/20 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-primary">
                    {data.feed.feedId}
                  </code>
                  <div className="flex flex-wrap items-center gap-4 pt-0.5 font-mono text-xs">
                    <a
                      href={data.feed.pythRegistryUrl}
                      target="_blank"
                      rel="noreferrer"
                      className="text-brand-peach hover:underline"
                    >
                      {i18n.t('oracle.verifyOnPythRegistry')}
                    </a>
                    <a
                      href={data.feed.pythMetadataUrl}
                      target="_blank"
                      rel="noreferrer"
                      className="text-content-secondary hover:text-brand-peach hover:underline"
                    >
                      {i18n.t('oracle.publicMetadataJson')}
                    </a>
                  </div>
                </div>
              </div>

              {/* Right: Plether Basket Role & 24h Telemetry */}
              <div className="flex flex-col justify-between gap-4 lg:col-span-6">
                <dl className="grid grid-cols-1 gap-4 font-mono text-xs sm:grid-cols-2">
                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">{i18n.t('oracle.plxyBasketShare')}</dt>
                    <dd className="mt-1 text-xl font-bold tabular-nums text-content-primary">
                      {data.latest.effectiveShareBps != null
                        ? i18n.fmt.percent(data.latest.effectiveShareBps / 100, 2)
                        : i18n.fmt.percent(data.feed.weightBps / 100, 1)}
                    </dd>
                    <dd className="mt-0.5 text-xs text-content-tertiary">
                      {i18n.t('oracle.target', {
                        weightBps: i18n.fmt.percent(data.feed.weightBps / 100, 1),
                        state: data.latest.contribution
                          ? i18n.t('oracle.contrib', {
                              contribution: formatEightDec(i18n, data.latest.contribution),
                            })
                          : '',
                      })}
                    </dd>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">{i18n.t('oracle.basketUncertaintyImpact')}</dt>
                    <dd
                      className={`mt-1 text-xl font-bold tabular-nums ${
                        basketExceeded ? 'text-negative' : 'text-neutral-info'
                      }`}
                    >
                      {data.latest.basketImpactBps != null
                        ? i18n.fmt.formatBasketImpactBps(data.latest.basketImpactBps)
                        : '—'}
                    </dd>
                    <dd className="mt-0.5 text-xs text-content-tertiary">
                      {data.latest.aggregateBasketUncertaintyBps != null
                        ? i18n.t('oracle.basketBpsOfCap', {
                            aggregateBasketUncertaintyBps: i18n.fmt.decimal(
                              data.latest.aggregateBasketUncertaintyBps,
                              1,
                            ),
                            aggregateBasketUncertaintyBps2: i18n.fmt.formatCapShare(
                              (data.latest.aggregateBasketUncertaintyBps / maxConfLimit) * 100,
                            ),
                            maxConfLimit: i18n.fmt.number(maxConfLimit),
                          })
                        : i18n.t('oracle.aggregateBasketCapBps', { maxConfLimit: i18n.fmt.number(maxConfLimit) })}
                    </dd>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">{i18n.t('oracle.period24hUncertaintyP50P95Peak')}</dt>
                    <dd className="mt-1 text-base font-bold tabular-nums text-content-primary">
                      {data.stats24h.medianConfidenceBps != null
                        ? `±${i18n.fmt.decimal(data.stats24h.medianConfidenceBps, 1)}`
                        : '—'}{' '}
                      /{' '}
                      {data.stats24h.p95ConfidenceBps != null
                        ? `±${i18n.fmt.decimal(data.stats24h.p95ConfidenceBps, 1)}`
                        : '—'}{' '}
                      /{' '}
                      <span
                        className={
                          data.stats24h.maxConfidenceBps != null &&
                          data.stats24h.maxConfidenceBps >= maxConfLimit * 0.7
                            ? 'text-warning'
                            : 'text-neutral-info'
                        }
                      >
                        {data.stats24h.maxConfidenceBps != null
                          ? i18n.t('oracle.maxconfidencebpsBps', {
                              maxConfidenceBps: i18n.fmt.decimal(data.stats24h.maxConfidenceBps, 1),
                            })
                          : '—'}
                      </span>
                    </dd>
                    <dd className="mt-0.5 text-xs text-content-tertiary">
                      {i18n.t('oracle.maxBasketImpactConfRej24h', {
                        state:
                          data.stats24h.maxBasketImpactBps != null
                            ? i18n.fmt.formatBasketImpactBps(data.stats24h.maxBasketImpactBps)
                            : '—',
                        confidenceRejections24h: i18n.fmt.number(data.stats24h.confidenceRejections24h),
                      })}
                    </dd>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">{i18n.t('oracle.period24hPublishDriftSync')}</dt>
                    <dd className="mt-1 text-base font-bold tabular-nums text-content-primary">
                      {data.stats24h.avgDriftSeconds != null
                        ? i18n.t('oracle.avgS', {
                            avgDriftSeconds: i18n.fmt.decimal(data.stats24h.avgDriftSeconds, 1),
                          })
                        : '—'}{' '}
                      ·{' '}
                      <span
                        className={
                          data.stats24h.maxDriftSeconds != null &&
                          data.stats24h.maxDriftSeconds > data.thresholds.maxComponentDivergenceSeconds
                            ? 'text-negative'
                            : 'text-content-secondary'
                        }
                      >
                        {data.stats24h.maxDriftSeconds != null
                          ? i18n.t('oracle.maxS', { maxDriftSeconds: i18n.fmt.number(data.stats24h.maxDriftSeconds) })
                          : '—'}
                      </span>
                    </dd>
                    <dd className="mt-0.5 text-xs text-content-tertiary">
                      {i18n.t('oracle.oldestLegInSamplesSSpread', {
                        laggingLegCount: i18n.fmt.number(data.stats24h.laggingLegCount),
                        sampleCount: data.stats24h.sampleCount,
                        maxComponentDivergenceSeconds: i18n.fmt.number(data.thresholds.maxComponentDivergenceSeconds),
                      })}
                    </dd>
                  </div>
                </dl>

                <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-3 font-mono text-xs text-content-tertiary">
                  <span>
                    {i18n.rich('oracle.exponentFxMarketHours', {
                      strong: (
                        <strong className="text-content-secondary">
                          {data.feed.exponent != null ? String(data.feed.exponent) : '—'}
                        </strong>
                      ),
                      strong2: (
                        <strong className="text-content-secondary">{i18n.t('oracle.period245Sun1700Fri')}</strong>
                      ),
                    })}
                  </span>
                  <Link to="/protocol/contracts/pletherOracle" className="text-brand-peach hover:underline">
                    {i18n.t('oracle.pletheroracleContract')}
                  </Link>
                </div>
              </div>
            </div>
          </Panel>

          {/* Combined 24h Price + Synchronized Uncertainty Sub-Pane */}
          <section aria-label={i18n.t('oracle.24HourSpotPriceAndUncertaintyChart')}>
            <Panel className="min-w-0 p-4 sm:p-5">
              <div className="mb-3 flex flex-wrap items-baseline justify-between gap-2">
                <div>
                  <h2 className="text-base font-semibold text-content-primary">
                    {i18n.t('oracle.period24hSpotPriceUncertaintyBps')}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('oracle.period15MinutePersistedHermesPointsWith', {
                      state: priceMode === 'normalized' ? i18n.t('oracle.dashedLineBasePrice') : '',
                    })}
                  </p>
                </div>
                <span className="font-mono text-xs text-content-tertiary">
                  {i18n.t('oracle.period24hRange', {
                    state:
                      priceMode === 'raw'
                        ? `${formatRawPythPrice(i18n, data.stats24h.minRawPrice, data.feed.exponent)} – ${formatRawPythPrice(i18n, data.stats24h.maxRawPrice, data.feed.exponent)}`
                        : `${formatEightDec(i18n, data.stats24h.minPrice)} – ${formatEightDec(i18n, data.stats24h.maxPrice)}`,
                  })}
                </span>
              </div>
              <FeedPriceAndUncertaintyChart
                points={data.history24h}
                mode={priceMode}
                accentColor={dotColor}
                pairLabel={priceMode === 'raw' ? data.feed.feedSymbol : data.feed.symbol}
                exponent={data.feed.exponent}
                basePriceEightDec={data.feed.basePrice}
                basketCapBps={maxConfLimit}
              />
            </Panel>
          </section>

          {/* Cryptographic Proof & On-Chain Verification */}
          <section aria-labelledby="feed-proof-title">
            <Panel className="p-4 sm:p-5">
              <div className="flex flex-wrap items-baseline justify-between gap-2">
                <div>
                  <h2 id="feed-proof-title" className="text-base font-semibold text-content-primary">
                    {i18n.t('oracle.signedPythPayloadOnChainVerification')}
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    {i18n.t('oracle.exactSignedHermesAccumulatorPayloadPersisted', { name: chain.name })}
                  </p>
                </div>
              </div>

              <div className="mt-4 grid gap-4 lg:grid-cols-12">
                <dl className="grid min-w-0 grid-cols-1 gap-3 font-mono text-xs sm:grid-cols-2 lg:col-span-6 xl:col-span-5">
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.latestUpdate2')}</dt>
                    <dd className="mt-0.5 text-content-primary">
                      {data.latest.updateId ? (
                        <Link
                          to={oracleUpdatePath(data.latest.updateId)}
                          className="font-semibold text-brand-peach hover:underline"
                        >
                          #{data.latest.updateId}
                        </Link>
                      ) : (
                        '—'
                      )}{' '}
                      <span className="wrap-anywhere text-content-tertiary">
                        ({data.latest.source ?? i18n.t('analytics.unknown')})
                      </span>
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.publishedUtc')}</dt>
                    <dd className="mt-0.5 tabular-nums text-content-primary">
                      {data.latest.publishTime ? i18n.fmt.formatUtcWithSeconds(data.latest.publishTime) : '—'}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.onChainPythContract')}</dt>
                    <dd className="mt-0.5 flex items-center gap-1.5 text-content-primary">
                      {pythContract ? (
                        <>
                          <span title={pythContract}>{shortAddress(pythContract)}</span>
                          <ArbiscanButton
                            kind="address"
                            value={pythContract}
                            chainId={chain.chainId}
                          />
                        </>
                      ) : (
                        '—'
                      )}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.pletheroracleContract2')}</dt>
                    <dd className="mt-0.5 text-content-primary">
                      {data.feed.pletherOracleAddress ? (
                        <Link
                          to="/protocol/contracts/pletherOracle"
                          className="text-brand-peach hover:underline"
                        >
                          {shortAddress(data.feed.pletherOracleAddress)} →
                        </Link>
                      ) : (
                        '—'
                      )}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.arbitrumSettlementTx')}</dt>
                    <dd className="mt-0.5 flex items-center gap-1.5 text-content-primary">
                      {data.latest.settlementTxHash ? (
                        <>
                          <TxHashLink txHash={data.latest.settlementTxHash} />
                          <ArbiscanButton
                            kind="tx"
                            value={data.latest.settlementTxHash}
                            chainId={chain.chainId}
                          />
                        </>
                      ) : (
                        <span
                          className="text-content-tertiary"
                          title={i18n.t('oracle.persistedOffChainFromHermesNo')}
                        >
                          {i18n.t('oracle.offChainHermes')}
                        </span>
                      )}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('oracle.payloadSize')}</dt>
                    <dd className="mt-0.5 tabular-nums text-content-primary">
                      {i18n.t('oracle.vaaCount', {
                        vaaCount: data.latest.vaaCount,
                        state:
                          updateHexByteLength > 0
                            ? i18n.t('oracle.bytes', { updateHexByteLength: updateHexByteLength })
                            : '',
                      })}
                    </dd>
                  </div>
                </dl>

                <div className="min-w-0 space-y-3 lg:col-span-6 xl:col-span-7">
                  {updateHex ? (
                    <div className="min-w-0 space-y-1.5">
                      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
                        <span className="text-content-tertiary">{i18n.t('oracle.signedUpdateDataHermesVaa')}</span>
                        <CopyButton
                          value={updateHex}
                          hoverLabel={i18n.t('oracle.copyHex')}
                          ariaLabel={i18n.t('oracle.copySignedPythVaaHex')}
                        />
                      </div>
                      <code className="block max-w-full truncate border border-brand-border/20 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-secondary">
                        {updateHex}
                      </code>
                    </div>
                  ) : null}

                  {castVerifyCommand && fullCastVerifyCommand ? (
                    <div className="min-w-0 space-y-1.5">
                      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-xs">
                        <span className="text-content-tertiary">
                          {i18n.rich('oracle.independentVerificationViaFoundry', {
                            code: <code className="text-content-secondary">{'cast'}</code>,
                          })}
                        </span>
                        <CopyButton
                          value={fullCastVerifyCommand}
                          hoverLabel={i18n.t('oracle.copyCast')}
                          ariaLabel={i18n.t('oracle.copyFullFoundryCastVerificationCommand')}
                        />
                      </div>
                      <code
                        className="block max-w-full truncate border border-brand-border/20 bg-app-bg px-2.5 py-1.5 font-mono text-xs text-content-secondary"
                        title={castVerifyCommand}
                      >
                        {castVerifyCommand}
                      </code>
                    </div>
                  ) : null}

                  <p className="text-xs leading-relaxed text-content-tertiary">
                    {i18n.t('oracle.pythDoesNotPubliclyEnumerateIndividual')}
                  </p>
                </div>
              </div>
            </Panel>
          </section>

          {/* Recent Updates Table */}
          <section aria-labelledby="feed-recent-updates-title" className="space-y-4">
            <div className="flex flex-wrap items-baseline justify-between gap-2">
              <div>
                <h2 id="feed-recent-updates-title" className="text-xl font-semibold">
                  {i18n.t('oracle.recentPersistedUpdates', { pythSymbol: data.feed.pythSymbol })}
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  {i18n.t('oracle.latestSignedBasketUpdatesContainingPer', { feedSymbol: data.feed.feedSymbol })}
                </p>
              </div>
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('oracle.recentUpdates', { count: data.recentUpdates.length })}
              </span>
            </div>

            <Panel>
              {data.recentUpdates.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-2xl text-left text-sm">
                    <caption className="sr-only">
                      {i18n.t('oracle.recentPersistedPythUpdatesFor', { pythSymbol: data.feed.pythSymbol })}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-3 py-3">
                          {i18n.t('oracle.update')}
                        </th>
                        <th scope="col" className="px-3 py-3">
                          {i18n.t('oracle.publishTime')}
                        </th>
                        <th scope="col" className="px-3 py-3 text-right">
                          {i18n.t('oracle.rawFeedsymbol', { feedSymbol: data.feed.feedSymbol })}
                        </th>
                        <th scope="col" className="px-3 py-3 text-right">
                          {i18n.t('oracle.normalized', { symbol: data.feed.symbol })}
                        </th>
                        <th
                          scope="col"
                          className="px-3 py-3"
                          title={i18n.t('oracle.pythConfidenceIntervalAndWeightedContribution', {
                            maxConfLimit: i18n.fmt.number(maxConfLimit),
                          })}
                        >
                          {i18n.t('oracle.uncertainty')}
                        </th>
                        <th scope="col" className="px-3 py-3 text-right">
                          {i18n.t('oracle.drift')}
                        </th>
                        <th scope="col" className="px-3 py-3">
                          {i18n.t('oracle.onChainTx')}
                        </th>
                      </tr>
                    </thead>
                    <tbody>
                      {data.recentUpdates.map((upd) => {
                        const driftExceeded =
                          upd.driftFromMinSeconds > data.thresholds.maxComponentDivergenceSeconds
                        return (
                          <tr
                            key={upd.updateId}
                            className="border-b border-brand-border/15 last:border-0"
                          >
                            <td className="px-3 py-3 font-mono text-xs">
                              <Link
                                to={oracleUpdatePath(upd.updateId)}
                                className="font-semibold text-brand-peach hover:underline"
                              >
                                #{upd.updateId}
                              </Link>
                              <div className="max-w-32 truncate text-xs text-content-tertiary" title={upd.source}>
                                {upd.source}
                              </div>
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums text-content-secondary">
                              {i18n.fmt.formatTimeSecondsUtc(upd.publishTime)}
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs font-semibold tabular-nums text-content-primary">
                              {formatRawPythPrice(i18n, upd.rawPrice, upd.exponent ?? data.feed.exponent)}
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums text-content-secondary">
                              {formatEightDec(i18n, upd.price)}
                            </td>
                            <td className="px-3 py-3">
                              <UncertaintyBandCell
                                confidenceBps={upd.confidenceBps}
                                basketImpactBps={upd.basketImpactBps}
                                basketCapBps={maxConfLimit}
                                basketExceeded={basketExceeded}
                              />
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                              <span
                                className={driftExceeded ? 'font-semibold text-negative' : 'text-content-secondary'}
                              >
                                {i18n.t('oracle.driftfromminsecondsS', {
                                  driftFromMinSeconds: i18n.fmt.number(upd.driftFromMinSeconds),
                                })}
                              </span>
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums text-content-primary">
                              {upd.settlementTxHash ? (
                                <div>
                                  <TxHashLink txHash={upd.settlementTxHash} />
                                  {upd.ordersSettledCount > 0 ? (
                                    <div className="mt-0.5 text-xs text-content-tertiary">
                                      {i18n.t('oracle.settledOrders', {
                                        ordersSettledCount: upd.ordersSettledCount,
                                      })}
                                    </div>
                                  ) : null}
                                </div>
                              ) : upd.ordersSettledCount > 0 ? (
                                <Link
                                  to={oracleUpdatePath(upd.updateId)}
                                  className="whitespace-nowrap text-brand-peach hover:underline"
                                >
                                  {i18n.t('oracle.settled', { ordersSettledCount: i18n.fmt.number(upd.ordersSettledCount) })}
                                </Link>
                              ) : (
                                <span
                                  className="text-content-tertiary"
                                  title={i18n.t('oracle.persistedOffChainFromHermesNo')}
                                >
                                  {i18n.t('oracle.offChainHermes')}
                                </span>
                              )}
                            </td>
                          </tr>
                        )
                      })}
                    </tbody>
                  </table>
                </div>
              ) : (
                <EmptyState
                  title={i18n.t('oracle.noRecentPersistedUpdates')}
                  message={i18n.t('oracle.noRecentSignedBasketUpdatesWere')}
                />
              )}
            </Panel>
          </section>
        </>
      ) : null}
    </div>
  )
}
