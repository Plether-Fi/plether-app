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
import { useProtocolContext } from '../hooks/useProtocolContext'
import { resolvePerpsChain } from '../utils/chain'
import { currencyColor } from '../utils/currencyColor'
import {
  formatTimeSecondsUtc,
  formatUtcWithSeconds,
  shortAddress,
} from '../utils/format'
import { formatBasketImpactBps, formatCapShare } from '../utils/uncertainty'
import { SlidingGroup } from '../components/SlidingGroup'

function formatEightDec(raw: string | null | undefined): string {
  if (!raw || !/^-?\d+$/.test(raw)) return '—'
  const n = Number(raw) / 1e8
  if (!Number.isFinite(n)) return '—'
  return n.toFixed(5)
}

function formatRawPythPrice(raw: string | null | undefined, exponent: number | null): string {
  if (!raw || !/^-?\d+$/.test(raw) || exponent == null) return '—'
  const val = Number(raw) * 10 ** exponent
  if (!Number.isFinite(val)) return '—'
  const decimals = Math.min(6, Math.max(2, Math.abs(exponent)))
  return val.toFixed(decimals)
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

function formatSignedPercentFromBps(bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const pct = bps / 100
  const sign = pct > 0 ? '+' : ''
  return `${sign}${pct.toFixed(2)}%`
}

function shortFeedId(feedId: string): string {
  if (feedId.length <= 18) return feedId
  return `${feedId.slice(0, 10)}…${feedId.slice(-6)}`
}

function formatAxisTimeUtc(iso: string): string {
  const ms = Date.parse(iso)
  if (!Number.isFinite(ms)) return ''
  const d = new Date(ms)
  const hh = String(d.getUTCHours()).padStart(2, '0')
  const mm = String(d.getUTCMinutes()).padStart(2, '0')
  return `${hh}:${mm}`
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
  const [hoveredIdx, setHoveredIdx] = useState<number | null>(null)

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
        title="24h feed history unavailable"
        message="Need at least two persisted snapshots in the last 24 hours to plot the price and uncertainty envelope."
      />
    )
  }

  const width = 960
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
  const barWidth = Math.max(3, Math.min(14, (plotW / parsed.length) * 0.68))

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
      ? 'text-brand-orange'
      : active.confBps != null && basketCapBps > 0 && active.confBps >= basketCapBps * 0.7
        ? 'text-brand-yellow'
        : 'text-positive'

  return (
    <div className="space-y-2.5">
      <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
        <div className="flex flex-wrap items-center gap-2 text-content-secondary">
          <span className="font-semibold text-content-primary">
            {pairLabel} · {active.value.toFixed(decimals)}
          </span>
          {active.confBps != null ? (
            <span className={activeConfColor}>±{active.confBps.toFixed(1)} bps</span>
          ) : null}
          {active.pt.basketImpactBps != null ? (
            <span className="text-content-tertiary">
              (Basket: {formatBasketImpactBps(active.pt.basketImpactBps)})
            </span>
          ) : null}
        </div>
        <span className="text-[11px] text-content-tertiary">
          {formatUtcWithSeconds(active.pt.timestamp)}
        </span>
      </div>

      <div className="relative border border-brand-border/20 bg-app-bg/70 p-2">
        <svg
          viewBox={`0 0 ${String(width)} ${String(height)}`}
          className="h-72 w-full select-none"
          role="img"
          aria-label={`24-hour ${pairLabel} spot price and uncertainty chart`}
          onMouseLeave={() => {
            setHoveredIdx(null)
          }}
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
          <text
            x={padLeft + 2}
            y={dividerY + 13}
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            Uncertainty (± bps) · Peak ±{maxObservedConf.toFixed(1)} bps
          </text>
          <text
            x={width - padRight - 2}
            y={dividerY + 13}
            textAnchor="end"
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            Scale 0–±{confScaleMax.toFixed(1)} bps
          </text>

          {/* Optional basket cap reference line in uncertainty sub-pane */}
          {showCapLine ? (
            <>
              <line
                x1={padLeft}
                x2={width - padRight}
                y1={barBottom - (basketCapBps / confScaleMax) * barH}
                y2={barBottom - (basketCapBps / confScaleMax) * barH}
                stroke="color-mix(in srgb, var(--color-brand-orange) 65%, transparent)"
                strokeDasharray="4 3"
              />
              <text
                x={width - padRight - 2}
                y={Math.max(barTop + 9, barBottom - (basketCapBps / confScaleMax) * barH - 3)}
                textAnchor="end"
                fill="var(--color-chart-accent)"
                fontSize="9"
                fontFamily="ui-monospace, monospace"
              >
                ±{String(basketCapBps)} bps basket cap
              </text>
            </>
          ) : null}

          {/* Synchronized uncertainty bars */}
          {parsed.map((d, i) => {
            if (d.confBps == null) return null
            const h = Math.max(2, Math.min(barH, (d.confBps / confScaleMax) * barH))
            const fill =
              basketCapBps > 0 && d.confBps > basketCapBps
                ? 'var(--color-brand-orange)'
                : basketCapBps > 0 && d.confBps >= basketCapBps * 0.7
                  ? 'var(--color-brand-yellow)'
                  : 'var(--color-positive)'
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

          {/* Interactive hit slices covering both panes */}
          {parsed.map((d, i) => {
            const sliceW = plotW / parsed.length
            const x = Math.max(padLeft, xAt(i) - sliceW / 2)
            return (
              <rect
                key={`${d.pt.timestamp}-${String(i)}`}
                x={x}
                y={priceTop}
                width={sliceW}
                height={barBottom - priceTop}
                fill="transparent"
                onMouseEnter={() => {
                  setHoveredIdx(i)
                }}
              />
            )
          })}

          {/* Price axis labels */}
          <text
            x={padLeft + 2}
            y={priceTop - 5}
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            High {spotMax.toFixed(decimals)}
          </text>
          <text
            x={padLeft + 2}
            y={priceBottom - 4}
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            Low {spotMin.toFixed(decimals)}
          </text>

          {/* Shared X-axis UTC timestamps */}
          <text
            x={padLeft}
            y={height - 6}
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            {formatAxisTimeUtc(parsed[0].pt.timestamp)} UTC
          </text>
          <text
            x={width / 2}
            y={height - 6}
            textAnchor="middle"
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            {formatAxisTimeUtc(parsed[Math.floor(parsed.length / 2)].pt.timestamp)} UTC ·{' '}
            {String(parsed.length)} samples
          </text>
          <text
            x={width - padRight}
            y={height - 6}
            textAnchor="end"
            fill="var(--color-content-tertiary)"
            fontSize="10"
            fontFamily="ui-monospace, monospace"
          >
            {formatAxisTimeUtc(parsed[parsed.length - 1].pt.timestamp)} UTC
          </text>
        </svg>
      </div>
    </div>
  )
}

export function OracleFeedDetailPage() {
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
    ? 'Invalid Pyth FX feed identifier'
    : feedQuery.isError
      ? 'Pyth feed telemetry unavailable'
      : data
        ? `${data.feed.pythSymbol} · ${data.feed.inverted ? `Inverted to ${data.feed.symbol}` : data.feed.symbol}`
        : 'Loading Pyth FX feed telemetry'

  return (
    <div className="space-y-8">
      <DataFreshnessBanner
        networkName={chain.name}
        isTestnet={chain.isTestnet}
        releaseVersion={data?.network.releaseVersion ?? protocol.releaseVersion}
        observedAt={data?.observedAt}
        tone={bannerTone}
        statusLabel={bannerStatus}
      />

      <PageBreadcrumbBar
        items={[
          { label: 'Markets', to: '/execution' },
          { label: 'Oracle', to: '/oracle' },
          { label: data ? data.feed.pythSymbol : shortFeedId(feedId) },
        ]}
        rightSlot={
          data ? (
            <>
              {data.allFeeds.length > 0 ? (
                <SlidingGroup
                  as="nav"
                  indicatorClassName="border border-brand-peach/60 bg-brand-peach/15"
                  aria-label="Switch Pyth FX feed"
                  className="flex flex-wrap items-center gap-1.5"
                >
                  {data.allFeeds.map((item) => {
                    const active = item.feedId.toLowerCase() === data.feed.feedId.toLowerCase()
                    const itemColor = currencyColor(item.symbol)
                    return (
                      <Link
                        key={item.feedId}
                        aria-current={active ? 'page' : undefined}
                        to={oracleFeedPath(item.feedId)}
                        className={`inline-flex h-7 items-center gap-1.5 border px-2 font-mono text-[11px] leading-none transition-colors ${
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
                  Latest Update #{data.latest.updateId} →
                </BreadcrumbActionLink>
              ) : null}
            </>
          ) : null
        }
      />

      {!validParam ? (
        <Panel className="p-6">
          <EmptyState
            title="Invalid Pyth FX feed identifier"
            message="Provide one of the 6 canonical PLXY 32-byte Pyth feed IDs (0x...) or currency pair slugs (e.g. eur-usd, usd-jpy)."
          />
        </Panel>
      ) : feedQuery.isLoading ? (
        <Panel>
          <LoadingState rows={5} />
        </Panel>
      ) : awaitingDeploy ? (
        <Panel className="p-6">
          <EmptyState
            title="Pyth Feed endpoint awaiting backend deployment"
            message="Deploy GET /api/insights/v1/oracle/feeds/:feedId to inspect per-feed Pyth FX telemetry."
          />
        </Panel>
      ) : feedQuery.isError ? (
        <ErrorState
          title="Unable to load Pyth feed telemetry"
          message={feedQuery.error.message}
          onRetry={() => void feedQuery.refetch()}
        />
      ) : data ? (
        <>
          {/* Hero: Feed identity, live quote, and Plether basket role */}
          <Panel className="p-5 sm:p-6">
            <div className="grid gap-6 lg:grid-cols-12">
              <div className="space-y-4 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center gap-2">
                  <span
                    className="h-3 w-3 shrink-0"
                    style={{ backgroundColor: dotColor }}
                    aria-hidden="true"
                  />
                  <p className="font-mono text-xs font-semibold uppercase tracking-[0.16em] text-brand-peach">
                    Pyth FX Feed · {data.feed.pythSymbol}
                  </p>
                  <StatusPill
                    tone={
                      data.latest.ageSeconds != null &&
                      data.thresholds.orderStalenessLimitSeconds != null &&
                      data.latest.ageSeconds > data.thresholds.orderStalenessLimitSeconds
                        ? 'degraded'
                        : 'live'
                    }
                    label={
                      data.latest.ageSeconds != null
                        ? `Persisted · ${String(data.latest.ageSeconds)}s old`
                        : 'Persisted'
                    }
                  />
                  <span className="border border-brand-border/30 bg-app-bg px-2 py-0.5 font-mono text-[11px] text-content-secondary">
                    {data.feed.historyChannel}
                  </span>
                  {data.feed.inverted ? (
                    <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-2 py-0.5 font-mono text-[11px] text-brand-yellow">
                      Inverted → {data.feed.symbol}
                    </span>
                  ) : null}
                </div>

                <div className="flex flex-wrap items-end justify-between gap-3">
                  <div>
                    <h1 className="font-mono text-3xl font-bold tracking-tight tabular-nums text-content-primary sm:text-4xl">
                      {priceMode === 'raw'
                        ? formatRawPythPrice(data.latest.rawPrice, data.feed.exponent)
                        : formatEightDec(data.latest.price)}
                      <span className="ml-2 text-lg font-medium text-content-secondary">
                        {priceMode === 'raw' ? data.feed.feedSymbol : data.feed.symbol}
                      </span>
                    </h1>
                    <div className="mt-1.5 flex flex-wrap items-center gap-3 font-mono text-xs tabular-nums">
                      {data.latest.confidenceBps != null ? (
                        <span
                          className={
                            basketExceeded ||
                            (maxConfLimit > 0 && data.latest.confidenceBps > maxConfLimit)
                              ? 'text-brand-orange'
                              : maxConfLimit > 0 &&
                                  data.latest.confidenceBps >= maxConfLimit * 0.7
                                ? 'text-brand-yellow'
                                : 'text-positive'
                          }
                        >
                          ±{data.latest.confidenceBps.toFixed(1)} bps uncertainty
                        </span>
                      ) : null}
                      {data.latest.change24hBps != null ? (
                        <span
                          className={
                            data.latest.change24hBps > 0
                              ? 'text-positive'
                              : data.latest.change24hBps < 0
                                ? 'text-brand-orange'
                                : 'text-content-secondary'
                          }
                        >
                          {formatSignedPercentFromBps(data.latest.change24hBps)} (24h)
                        </span>
                      ) : null}
                      {data.latest.changeFromBaseBps != null ? (
                        <span className="text-content-tertiary">
                          {formatSignedPercentFromBps(data.latest.changeFromBaseBps)} vs base{' '}
                          {formatEightDec(data.feed.basePrice)}
                        </span>
                      ) : null}
                    </div>
                  </div>

                  {/* Raw vs Normalized toggle */}
                  <SlidingGroup
                    indicatorClassName="bg-brand-peach/20"
                    role="group"
                    aria-label="Price display orientation"
                    className="inline-flex border border-brand-border/35 bg-app-bg p-0.5 font-mono text-[11px]"
                  >
                    <button
                      type="button"
                      aria-pressed={priceMode === 'raw'}
                      onClick={() => {
                        setPriceMode('raw')
                      }}
                      className={`px-2.5 py-1 transition-colors ${
                        priceMode === 'raw'
                          ? 'font-semibold text-brand-peach'
                          : 'text-content-tertiary hover:text-content-primary'
                      }`}
                    >
                      Raw ({data.feed.feedSymbol})
                    </button>
                    <button
                      type="button"
                      aria-pressed={priceMode === 'normalized'}
                      onClick={() => {
                        setPriceMode('normalized')
                      }}
                      className={`px-2.5 py-1 transition-colors ${
                        priceMode === 'normalized'
                          ? 'font-semibold text-brand-peach'
                          : 'text-content-tertiary hover:text-content-primary'
                      }`}
                    >
                      Normalized ({data.feed.symbol})
                    </button>
                  </SlidingGroup>
                </div>

                {/* Hex Feed ID + verification links */}
                <div className="space-y-2 border-t border-brand-border/15 pt-3">
                  <div className="flex flex-wrap items-center justify-between gap-2">
                    <span className="font-mono text-[11px] uppercase tracking-[0.12em] text-content-tertiary">
                      Pyth Hermes Feed ID (bytes32)
                    </span>
                    <CopyButton
                      value={data.feed.feedId}
                      hoverLabel="Copy ID"
                      ariaLabel={`Copy Pyth Feed ID ${data.feed.feedId}`}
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
                      Verify on Pyth Registry ↗
                    </a>
                    <a
                      href={data.feed.pythMetadataUrl}
                      target="_blank"
                      rel="noreferrer"
                      className="text-content-secondary hover:text-brand-peach hover:underline"
                    >
                      Public Metadata JSON ↗
                    </a>
                  </div>
                </div>
              </div>

              {/* Right: Plether Basket Role & 24h Telemetry */}
              <div className="flex flex-col justify-between gap-4 lg:col-span-6">
                <dl className="grid grid-cols-1 gap-4 font-mono text-xs sm:grid-cols-2">
                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">PLXY Basket Share</dt>
                    <dd className="mt-1 text-lg font-bold tabular-nums text-content-primary">
                      {data.latest.effectiveShareBps != null
                        ? `${(data.latest.effectiveShareBps / 100).toFixed(2)}%`
                        : `${(data.feed.weightBps / 100).toFixed(1)}%`}
                    </dd>
                    <p className="mt-0.5 text-[11px] text-content-tertiary">
                      Target {(data.feed.weightBps / 100).toFixed(1)}%
                      {data.latest.contribution
                        ? ` · Contrib ${formatEightDec(data.latest.contribution)}`
                        : ''}
                    </p>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">Basket Uncertainty Impact</dt>
                    <dd
                      className={`mt-1 text-lg font-bold tabular-nums ${
                        basketExceeded ? 'text-brand-orange' : 'text-positive'
                      }`}
                    >
                      {data.latest.basketImpactBps != null
                        ? formatBasketImpactBps(data.latest.basketImpactBps)
                        : '—'}
                    </dd>
                    <p className="mt-0.5 text-[11px] text-content-tertiary">
                      {data.latest.aggregateBasketUncertaintyBps != null
                        ? `Basket ±${data.latest.aggregateBasketUncertaintyBps.toFixed(1)} bps (${formatCapShare((data.latest.aggregateBasketUncertaintyBps / maxConfLimit) * 100)} of ±${String(maxConfLimit)} cap)`
                        : `Aggregate basket cap ±${String(maxConfLimit)} bps`}
                    </p>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">24h Uncertainty (p50 / p95 / peak)</dt>
                    <dd className="mt-1 text-base font-bold tabular-nums text-content-primary">
                      {data.stats24h.medianConfidenceBps != null
                        ? `±${data.stats24h.medianConfidenceBps.toFixed(1)}`
                        : '—'}{' '}
                      /{' '}
                      {data.stats24h.p95ConfidenceBps != null
                        ? `±${data.stats24h.p95ConfidenceBps.toFixed(1)}`
                        : '—'}{' '}
                      /{' '}
                      <span
                        className={
                          data.stats24h.maxConfidenceBps != null &&
                          data.stats24h.maxConfidenceBps >= maxConfLimit * 0.7
                            ? 'text-brand-yellow'
                            : 'text-positive'
                        }
                      >
                        {data.stats24h.maxConfidenceBps != null
                          ? `±${data.stats24h.maxConfidenceBps.toFixed(1)} bps`
                          : '—'}
                      </span>
                    </dd>
                    <p className="mt-0.5 text-[11px] text-content-tertiary">
                      Max basket impact{' '}
                      {data.stats24h.maxBasketImpactBps != null
                        ? formatBasketImpactBps(data.stats24h.maxBasketImpactBps)
                        : '—'}{' '}
                      · {String(data.stats24h.confidenceRejections24h)} conf rej (24h)
                    </p>
                  </div>

                  <div className="border border-brand-border/20 bg-app-bg/50 p-3">
                    <dt className="text-content-tertiary">24h Publish Drift &amp; Sync</dt>
                    <dd className="mt-1 text-base font-bold tabular-nums text-content-primary">
                      {data.stats24h.avgDriftSeconds != null
                        ? `avg +${data.stats24h.avgDriftSeconds.toFixed(1)}s`
                        : '—'}{' '}
                      ·{' '}
                      <span
                        className={
                          data.stats24h.maxDriftSeconds != null &&
                          data.stats24h.maxDriftSeconds > data.thresholds.maxComponentDivergenceSeconds
                            ? 'text-brand-orange'
                            : 'text-content-secondary'
                        }
                      >
                        {data.stats24h.maxDriftSeconds != null
                          ? `max +${String(data.stats24h.maxDriftSeconds)}s`
                          : '—'}
                      </span>
                    </dd>
                    <p className="mt-0.5 text-[11px] text-content-tertiary">
                      Oldest leg in {String(data.stats24h.laggingLegCount)}/
                      {String(data.stats24h.sampleCount)} samples · ≤
                      {String(data.thresholds.maxComponentDivergenceSeconds)}s spread cap
                    </p>
                  </div>
                </dl>

                <div className="flex flex-wrap items-center justify-between gap-2 border-t border-brand-border/15 pt-3 font-mono text-[11px] text-content-tertiary">
                  <span>
                    Exponent:{' '}
                    <strong className="text-content-secondary">
                      {data.feed.exponent != null ? String(data.feed.exponent) : '—'}
                    </strong>{' '}
                    · FX Market Hours: <strong className="text-content-secondary">24/5 (Sun 17:00–Fri 17:00 ET)</strong>
                  </span>
                  <Link
                    to="/protocol/contracts/pletherOracle"
                    className="text-brand-peach hover:underline"
                  >
                    PletherOracle Contract →
                  </Link>
                </div>
              </div>
            </div>
          </Panel>

          {/* Combined 24h Price + Synchronized Uncertainty Sub-Pane */}
          <section aria-label="24-hour spot price and uncertainty chart">
            <Panel className="min-w-0 p-4 sm:p-5">
              <div className="mb-3 flex flex-wrap items-baseline justify-between gap-2">
                <div>
                  <h2 className="text-base font-semibold text-content-primary">
                    24h Spot Price &amp; Uncertainty (± bps)
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    15-minute persisted Hermes points with shaded ± confidence envelope and
                    synchronized uncertainty bars (narrower / shorter is tighter
                    {priceMode === 'normalized' ? '; dashed line = base price' : ''})
                  </p>
                </div>
                <span className="font-mono text-[11px] text-content-tertiary">
                  24h range:{' '}
                  {priceMode === 'raw'
                    ? `${formatRawPythPrice(data.stats24h.minRawPrice, data.feed.exponent)} – ${formatRawPythPrice(data.stats24h.maxRawPrice, data.feed.exponent)}`
                    : `${formatEightDec(data.stats24h.minPrice)} – ${formatEightDec(data.stats24h.maxPrice)}`}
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
                    Signed Pyth Payload &amp; On-Chain Verification
                  </h2>
                  <p className="mt-0.5 text-xs text-content-tertiary">
                    Exact signed Hermes accumulator payload persisted with the latest update for
                    independent verification against {chain.name}&apos;s Pyth contract
                  </p>
                </div>
              </div>

              <div className="mt-4 grid gap-4 lg:grid-cols-12">
                <dl className="grid min-w-0 grid-cols-1 gap-3 font-mono text-xs sm:grid-cols-2 lg:col-span-5">
                  <div>
                    <dt className="text-content-tertiary">Latest Update</dt>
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
                      <span className="text-content-tertiary">
                        ({data.latest.source ?? 'unknown'})
                      </span>
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">Published (UTC)</dt>
                    <dd className="mt-0.5 tabular-nums text-content-primary">
                      {data.latest.publishTime ? formatUtcWithSeconds(data.latest.publishTime) : '—'}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">On-Chain Pyth Contract</dt>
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
                    <dt className="text-content-tertiary">PletherOracle Contract</dt>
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
                    <dt className="text-content-tertiary">Arbitrum Settlement Tx</dt>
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
                          title="Persisted off-chain from Hermes; no order or liquidation submitted this tick on Arbitrum."
                        >
                          Off-chain (Hermes)
                        </span>
                      )}
                    </dd>
                  </div>
                  <div>
                    <dt className="text-content-tertiary">Payload Size</dt>
                    <dd className="mt-0.5 tabular-nums text-content-primary">
                      {String(data.latest.vaaCount)} VAA
                      {data.latest.vaaCount === 1 ? '' : 's'}
                      {updateHexByteLength > 0
                        ? ` · ${updateHexByteLength.toLocaleString('en-US')} bytes`
                        : ''}
                    </dd>
                  </div>
                </dl>

                <div className="min-w-0 space-y-3 lg:col-span-7">
                  {updateHex ? (
                    <div className="min-w-0 space-y-1.5">
                      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px]">
                        <span className="text-content-tertiary">Signed Update Data (Hermes VAA)</span>
                        <CopyButton
                          value={updateHex}
                          hoverLabel="Copy Hex"
                          ariaLabel="Copy signed Pyth VAA hex"
                        />
                      </div>
                      <code className="block max-w-full truncate border border-brand-border/20 bg-app-bg px-2.5 py-1.5 font-mono text-[11px] text-content-secondary">
                        {updateHex}
                      </code>
                    </div>
                  ) : null}

                  {castVerifyCommand && fullCastVerifyCommand ? (
                    <div className="min-w-0 space-y-1.5">
                      <div className="flex flex-wrap items-center justify-between gap-2 font-mono text-[11px]">
                        <span className="text-content-tertiary">
                          Independent Verification via Foundry <code className="text-content-secondary">cast</code>
                        </span>
                        <CopyButton
                          value={fullCastVerifyCommand}
                          hoverLabel="Copy cast"
                          ariaLabel="Copy full Foundry cast verification command"
                        />
                      </div>
                      <code
                        className="block max-w-full truncate border border-brand-border/20 bg-app-bg px-2.5 py-1.5 font-mono text-[11px] text-content-secondary"
                        title={castVerifyCommand}
                      >
                        {castVerifyCommand}
                      </code>
                    </div>
                  ) : null}

                  <p className="text-[11px] leading-relaxed text-content-tertiary">
                    Pyth does not publicly enumerate individual publisher quotes per feed; price
                    authenticity is verified cryptographically via Wormhole guardian signatures in
                    the signed payload above.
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
                  Recent Persisted Updates ({data.feed.pythSymbol})
                </h2>
                <p className="mt-1 text-xs text-content-tertiary">
                  Latest signed basket updates containing {data.feed.feedSymbol}, per-update ±
                  uncertainty and weighted basket impact, publish-time drift, and settled orders
                </p>
              </div>
              <span className="font-mono text-xs text-content-tertiary">
                {String(data.recentUpdates.length)} recent updates
              </span>
            </div>

            <Panel>
              {data.recentUpdates.length > 0 ? (
                <div className="overflow-x-auto">
                  <table className="w-full min-w-[720px] text-left text-sm">
                    <caption className="sr-only">
                      Recent persisted Pyth updates for {data.feed.pythSymbol}
                    </caption>
                    <thead className="border-b border-brand-border/25 text-xs text-content-tertiary">
                      <tr>
                        <th scope="col" className="px-3 py-3.5">Update</th>
                        <th scope="col" className="px-3 py-3.5">Publish Time</th>
                        <th scope="col" className="px-3 py-3.5">Raw ({data.feed.feedSymbol})</th>
                        <th scope="col" className="px-3 py-3.5">Normalized ({data.feed.symbol})</th>
                        <th
                          scope="col"
                          className="px-3 py-3.5"
                          title={`Pyth ± confidence interval and weighted contribution toward ±${String(maxConfLimit)} bps basket cap (narrower is tighter)`}
                        >
                          Uncertainty (±)
                        </th>
                        <th scope="col" className="px-3 py-3.5">Drift</th>
                        <th scope="col" className="px-3 py-3.5">On-Chain Tx</th>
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
                              <div className="max-w-[132px] truncate text-[11px] text-content-tertiary" title={upd.source}>
                                {upd.source}
                              </div>
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums text-content-secondary">
                              {formatTimeSecondsUtc(upd.publishTime)}
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs font-semibold tabular-nums text-content-primary">
                              {formatRawPythPrice(upd.rawPrice, upd.exponent ?? data.feed.exponent)}
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums text-content-secondary">
                              {formatEightDec(upd.price)}
                            </td>
                            <td className="px-3 py-3">
                              <UncertaintyBandCell
                                confidenceBps={upd.confidenceBps}
                                basketImpactBps={upd.basketImpactBps}
                                basketCapBps={maxConfLimit}
                                basketExceeded={basketExceeded}
                              />
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums">
                              <span
                                className={
                                  driftExceeded
                                    ? 'font-semibold text-brand-orange'
                                    : 'text-content-secondary'
                                }
                              >
                                +{String(upd.driftFromMinSeconds)}s
                              </span>
                            </td>
                            <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums text-content-primary">
                              {upd.settlementTxHash ? (
                                <div>
                                  <TxHashLink txHash={upd.settlementTxHash} />
                                  {upd.ordersSettledCount > 0 ? (
                                    <div className="mt-0.5 text-[11px] text-content-tertiary">
                                      {String(upd.ordersSettledCount)} order
                                      {upd.ordersSettledCount === 1 ? '' : 's'} settled
                                    </div>
                                  ) : null}
                                </div>
                              ) : upd.ordersSettledCount > 0 ? (
                                <Link
                                  to={oracleUpdatePath(upd.updateId)}
                                  className="whitespace-nowrap text-brand-peach hover:underline"
                                >
                                  {String(upd.ordersSettledCount)} settled →
                                </Link>
                              ) : (
                                <span
                                  className="text-content-tertiary"
                                  title="Persisted off-chain from Hermes; no order or liquidation submitted this tick on Arbitrum."
                                >
                                  Off-chain (Hermes)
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
                  title="No recent persisted updates"
                  message="No recent signed basket updates were found for this feed."
                />
              )}
            </Panel>
          </section>
        </>
      ) : null}
    </div>
  )
}
