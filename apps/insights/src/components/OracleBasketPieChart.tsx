import { type Messages, useMessages } from '../i18n/oracle'
import { useMemo, useState } from 'react'
import type { OracleBasketComponent } from '../api'
import { currencyColor } from '../utils/currencyColor'
import { SlidingGroup } from './SlidingGroup'

export type BasketChartMode = 'value' | 'weight'

interface OracleBasketPieChartProps {
  components: OracleBasketComponent[]
  basketPrice: string | null
  reconstructedBasketPrice?: string | null
}

interface SliceItem {
  symbol: string
  feedSymbol: string
  feedId: string
  color: string
  targetWeightBps: number
  effectiveShareBps: number | null
  activeBps: number
  fraction: number
  contributionNum: number | null
  normalizedPriceNum: number | null
  basePriceNum: number | null
  changeFromBaseBps: number | null
  inverted: boolean
  startAngle: number
  endAngle: number
}

const DONUT_VIEWBOX_SIZE = 240
const DONUT_CENTER = DONUT_VIEWBOX_SIZE / 2
const DONUT_OUTER_RADIUS = 108
const DONUT_FOCUSED_OUTER_RADIUS = 114
const DONUT_INNER_RADIUS = 76
const DONUT_TRACK_WIDTH = DONUT_OUTER_RADIUS - DONUT_INNER_RADIUS
const DONUT_TRACK_RADIUS = DONUT_INNER_RADIUS + DONUT_TRACK_WIDTH / 2

function parseEightDec(value: string | null | undefined): number | null {
  if (!value || !/^\d+$/.test(value)) return null
  const num = Number(value) / 1e8
  return Number.isFinite(num) ? num : null
}

function polarToCartesian(cx: number, cy: number, radius: number, angleDeg: number) {
  const rad = ((angleDeg - 90) * Math.PI) / 180
  return {
    x: cx + radius * Math.cos(rad),
    y: cy + radius * Math.sin(rad),
  }
}

function describeDonutArc(
  cx: number,
  cy: number,
  outerR: number,
  innerR: number,
  startAngle: number,
  endAngle: number,
): string {
  const sweep = endAngle - startAngle
  if (sweep <= 0.1) return ''
  // Clamp near-full circle so SVG arc renders reliably if only 1 component exists
  const clampedEnd = sweep >= 359.8 ? startAngle + 359.8 : endAngle
  const outerStart = polarToCartesian(cx, cy, outerR, startAngle)
  const outerEnd = polarToCartesian(cx, cy, outerR, clampedEnd)
  const innerEnd = polarToCartesian(cx, cy, innerR, clampedEnd)
  const innerStart = polarToCartesian(cx, cy, innerR, startAngle)
  const largeArc = clampedEnd - startAngle > 180 ? 1 : 0

  return [
    `M ${outerStart.x.toFixed(2)} ${outerStart.y.toFixed(2)}`,
    `A ${String(outerR)} ${String(outerR)} 0 ${String(largeArc)} 1 ${outerEnd.x.toFixed(2)} ${outerEnd.y.toFixed(2)}`,
    `L ${innerEnd.x.toFixed(2)} ${innerEnd.y.toFixed(2)}`,
    `A ${String(innerR)} ${String(innerR)} 0 ${String(largeArc)} 0 ${innerStart.x.toFixed(2)} ${innerStart.y.toFixed(2)}`,
    'Z',
  ].join(' ')
}

function formatBpsPercent(i18n: Messages, bps: number | null): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.fmt.percent(bps / 100, 2)
}

function formatSignedBpsPercent(i18n: Messages, bps: number | null): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const sign = bps > 0 ? '+' : ''
  return `${sign}${i18n.fmt.percent(bps / 100, 2)}`
}

export function OracleBasketPieChart({
  components,
  basketPrice,
  reconstructedBasketPrice,
}: OracleBasketPieChartProps) {
  const i18n = useMessages()
  const hasEffectiveShares = components.some((c) => c.effectiveShareBps != null && c.effectiveShareBps > 0)
  const [mode, setMode] = useState<BasketChartMode>(hasEffectiveShares ? 'value' : 'weight')
  const [hoveredSymbol, setHoveredSymbol] = useState<string | null>(null)
  const [pinnedSymbol, setPinnedSymbol] = useState<string | null>(null)

  const activeMode: BasketChartMode = hasEffectiveShares ? mode : 'weight'
  const focusedSymbol = hoveredSymbol ?? pinnedSymbol

  const slices = useMemo<SliceItem[]>(() => {
    const rawItems = components.map((comp, idx) => {
      const targetWeightBps = comp.weightBps ?? 0
      const effectiveShareBps = comp.effectiveShareBps ?? null
      const activeBps =
        activeMode === 'value' && effectiveShareBps != null ? effectiveShareBps : targetWeightBps
      return {
        symbol: comp.symbol,
        feedSymbol: comp.feedSymbol,
        feedId: comp.feedId,
        color: currencyColor(comp.symbol, idx),
        targetWeightBps,
        effectiveShareBps,
        activeBps: Math.max(0, activeBps),
        contributionNum: parseEightDec(comp.contribution),
        normalizedPriceNum: parseEightDec(comp.price),
        basePriceNum: parseEightDec(comp.basePrice),
        changeFromBaseBps: comp.changeFromBaseBps ?? null,
        inverted: comp.inverted,
      }
    })

    const total = rawItems.reduce((acc, item) => acc + item.activeBps, 0)
    const gapDeg = rawItems.length > 1 ? 1.1 : 0
    const usableDeg = Math.max(0, 360 - gapDeg * rawItems.length)

    return rawItems.reduce<SliceItem[]>((acc, item) => {
      const startAngle =
        acc.length > 0 ? acc[acc.length - 1].endAngle + gapDeg : 0
      const fraction = total > 0 ? item.activeBps / total : 0
      const sweep = fraction * usableDeg
      const endAngle = startAngle + sweep
      acc.push({
        ...item,
        fraction,
        startAngle,
        endAngle,
      })
      return acc
    }, [])
  }, [components, activeMode])

  const activeSlice = useMemo(
    () => (focusedSymbol ? slices.find((s) => s.symbol === focusedSymbol) ?? null : null),
    [slices, focusedSymbol],
  )

  const rawBasketNum = parseEightDec(reconstructedBasketPrice ?? basketPrice)
  const displayMark = basketPrice ? i18n.fmt.formatPrice(basketPrice) : '—'

  if (slices.length === 0) {
    return (
      <div className="p-6 text-center text-sm text-content-tertiary">
        {i18n.t('oracle.noFxComponentWeightsRecordedFor')}
      </div>
    )
  }

  return (
    <div className="space-y-5 p-4 sm:p-6">
      <div className="flex flex-wrap items-start justify-between gap-3">
        <div className="min-w-0">
          <h2 className="text-base font-semibold text-content-primary sm:text-xl">
            {i18n.t('oracle.plxyCurrencyBasketComposition')}
          </h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            {activeMode === 'value'
              ? i18n.t('oracle.realizedValueShareOfEachCurrency')
              : i18n.t('oracle.canonicalContractTargetWeightsSummingTo')}
          </p>
        </div>

        <SlidingGroup
          indicatorClassName="bg-brand-peach/20"
          className="grid w-full grid-cols-2 border border-brand-border/35 bg-surface-canvas p-0.5 font-mono text-xs xs:inline-flex xs:w-auto"
          role="group"
          aria-label={i18n.t('oracle.basketPieChartMode')}
        >
          <button
            type="button"
            aria-pressed={activeMode === 'value'}
            disabled={!hasEffectiveShares}
            onClick={() => {
              setMode('value')
            }}
            className={`min-h-touch px-2.5 py-1 transition-colors sm:min-h-control ${
              activeMode === 'value'
                ? 'font-semibold text-brand-peach'
                : 'text-content-secondary hover:text-content-primary disabled:cursor-not-allowed disabled:opacity-40'
            }`}
          >
            {i18n.t('oracle.effectiveValueShare')}
          </button>
          <button
            type="button"
            aria-pressed={activeMode === 'weight'}
            onClick={() => {
              setMode('weight')
            }}
            className={`min-h-touch px-2.5 py-1 transition-colors sm:min-h-control ${
              activeMode === 'weight'
                ? 'font-semibold text-brand-peach'
                : 'text-content-secondary hover:text-content-primary'
            }`}
          >
            {i18n.t('oracle.targetWeights')}
          </button>
        </SlidingGroup>
      </div>

      <div className="grid items-center gap-6 sm:grid-cols-[var(--spacing-chart-key)_minmax(0,1fr)]">
        <div className="mx-auto flex w-full max-w-chart-key flex-col items-center">
          <div className="relative flex w-full items-center justify-center">
            <svg
              viewBox={`0 0 ${String(DONUT_VIEWBOX_SIZE)} ${String(DONUT_VIEWBOX_SIZE)}`}
              className="h-auto w-full overflow-visible"
              role="img"
              aria-label={
                activeMode === 'value'
                  ? i18n.t('oracle.pieChartOfEffectivePlxyCurrency')
                  : i18n.t('oracle.pieChartOfTargetPlxyCurrency')
              }
            >
              <circle
                cx={DONUT_CENTER}
                cy={DONUT_CENTER}
                r={DONUT_TRACK_RADIUS}
                fill="none"
                stroke="color-mix(in srgb, var(--color-content-primary) 4%, transparent)"
                strokeWidth={DONUT_TRACK_WIDTH}
              />
              {slices.map((slice) => {
                const isFocused = activeSlice?.symbol === slice.symbol
                const isDimmed = activeSlice != null && !isFocused
                const path = describeDonutArc(
                  DONUT_CENTER,
                  DONUT_CENTER,
                  isFocused ? DONUT_FOCUSED_OUTER_RADIUS : DONUT_OUTER_RADIUS,
                  DONUT_INNER_RADIUS,
                  slice.startAngle,
                  slice.endAngle,
                )
                return (
                  <path
                    key={slice.feedId}
                    d={path}
                    fill={slice.color}
                    fillOpacity={isDimmed ? 0.35 : 0.94}
                    stroke={
                      isFocused
                        ? 'var(--color-content-primary)'
                        : 'color-mix(in srgb, var(--color-app-bg) 70%, transparent)'
                    }
                    strokeWidth={isFocused ? 1.75 : 1}
                    className="cursor-pointer transition-all duration-150"
                    aria-hidden="true"
                    onMouseEnter={() => {
                      setHoveredSymbol(slice.symbol)
                    }}
                    onMouseLeave={() => {
                      setHoveredSymbol(null)
                    }}
                    onClick={() => {
                      setPinnedSymbol((prev) => (prev === slice.symbol ? null : slice.symbol))
                    }}
                  />
                )
              })}
            </svg>

            <div className="pointer-events-none absolute inset-0 flex flex-col items-center justify-center px-chart-inset text-center">
              {activeSlice ? (
                <>
                  <span
                    className="font-mono text-xs font-semibold leading-tight uppercase tracking-label"
                    style={{ color: activeSlice.color }}
                  >
                    {activeSlice.symbol}
                  </span>
                  <span className="mt-0.5 font-mono text-xl font-bold leading-tight tabular-nums text-content-primary">
                    {formatBpsPercent(i18n, activeSlice.activeBps)}
                  </span>
                  <span className="mt-0.5 font-mono text-xs leading-tight tabular-nums text-content-secondary">
                    {activeSlice.contributionNum != null
                      ? i18n.t('oracle.contributionnumRaw', {
                          contributionNum: i18n.fmt.decimal(activeSlice.contributionNum, 5),
                        })
                      : i18n.t('oracle.targetweightbpsWeight', {
                          targetWeightBps: i18n.fmt.percent(activeSlice.targetWeightBps / 100, 1),
                        })}
                  </span>
                  {activeSlice.changeFromBaseBps != null ? (
                    <span
                      className={`mt-0.5 font-mono text-2xs font-semibold leading-tight tabular-nums ${
                        activeSlice.changeFromBaseBps > 0
                          ? 'text-positive'
                          : activeSlice.changeFromBaseBps < 0
                            ? 'text-negative'
                            : 'text-content-tertiary'
                      }`}
                    >
                      {i18n.t('oracle.changefrombasebpsVsBase', {
                        changeFromBaseBps: formatSignedBpsPercent(i18n, activeSlice.changeFromBaseBps),
                      })}
                    </span>
                  ) : null}
                </>
              ) : (
                <>
                  <span className="font-mono text-2xs leading-tight uppercase tracking-kicker text-content-tertiary">
                    {i18n.t('oracle.plxyMark')}
                  </span>
                  <span className="mt-0.5 font-mono text-xl font-bold leading-tight tabular-nums text-content-primary">
                    {displayMark}
                  </span>
                  {rawBasketNum != null ? (
                    <span className="mt-0.5 font-mono text-xs leading-tight tabular-nums text-content-secondary">
                      {i18n.t('oracle.rawbasketnumRaw', { rawBasketNum: i18n.fmt.decimal(rawBasketNum, 5) })}
                    </span>
                  ) : null}
                </>
              )}
            </div>
          </div>

          <p className="mt-2.5 text-center font-mono text-2xs uppercase tracking-kicker text-brand-detail">
            {activeMode === 'value' ? i18n.t('oracle.period6FxValueShare') : i18n.t('oracle.period6FxTargetWt')}
          </p>
        </div>

        {/* Each slice has a full-size, keyboard-operable target in the legend. */}
        <ul className="min-w-0 space-y-2" aria-label={i18n.t('oracle.currencyBasketShareBreakdown')}>
          {slices.map((slice) => {
            const isFocused = activeSlice?.symbol === slice.symbol
            const driftFromTargetBps =
              slice.effectiveShareBps != null
                ? slice.effectiveShareBps - slice.targetWeightBps
                : null
            return (
              <li key={slice.feedId}>
                <button
                  type="button"
                  onMouseEnter={() => {
                    setHoveredSymbol(slice.symbol)
                  }}
                  onMouseLeave={() => {
                    setHoveredSymbol(null)
                  }}
                  onFocus={() => {
                    setHoveredSymbol(slice.symbol)
                  }}
                  onBlur={() => {
                    setHoveredSymbol(null)
                  }}
                  onClick={() => {
                    setPinnedSymbol((prev) => (prev === slice.symbol ? null : slice.symbol))
                  }}
                  aria-label={`${slice.symbol} ${formatBpsPercent(i18n, slice.activeBps)}`}
                  aria-pressed={pinnedSymbol === slice.symbol}
                  className={`min-h-touch w-full cursor-pointer border px-3 py-2 text-left transition-colors ${
                    isFocused
                      ? 'border-brand-peach/55 bg-brand-peach/10'
                      : 'border-brand-border/20 bg-surface-canvas/45 hover:border-brand-border/40'
                  }`}
                >
                  <div className="flex flex-wrap items-center justify-between gap-x-2 gap-y-1">
                    <div className="flex min-w-0 items-center gap-1.5">
                      <span
                        className="h-2.5 w-2.5 shrink-0"
                        style={{ backgroundColor: slice.color }}
                        aria-hidden="true"
                      />
                      <span className="font-mono text-xs font-semibold text-content-primary">
                        {slice.symbol}
                      </span>
                      <span className="font-mono text-xs text-content-tertiary">
                        {slice.feedSymbol}
                        {slice.inverted ? i18n.t('oracle.inv') : ''}
                      </span>
                    </div>

                    <div className="flex items-baseline gap-1.5 font-mono text-xs tabular-nums">
                      <span className="font-semibold text-content-primary">
                        {formatBpsPercent(i18n, slice.activeBps)}
                      </span>
                      {activeMode === 'value' && driftFromTargetBps != null ? (
                        <span className="text-xs text-content-tertiary">
                          {i18n.t('oracle.vsTarget', {
                            driftFromTargetBps: formatSignedBpsPercent(i18n, driftFromTargetBps),
                          })}
                        </span>
                      ) : slice.effectiveShareBps != null ? (
                        <span className="text-xs text-content-tertiary">
                          {i18n.t('oracle.effEffectivesharebps', {
                            effectiveShareBps: formatBpsPercent(i18n, slice.effectiveShareBps),
                          })}
                        </span>
                      ) : null}
                    </div>
                  </div>

                  <div className="mt-1.5 flex flex-wrap items-center justify-between gap-x-3 gap-y-0.5 font-mono text-xs tabular-nums text-content-tertiary">
                    <span>
                      {i18n.t('oracle.contribution')}
                      <strong className="font-medium text-content-secondary">
                        {slice.contributionNum != null ? i18n.fmt.decimal(slice.contributionNum, 5) : '—'}
                      </strong>
                    </span>
                    <span
                      className={
                        slice.changeFromBaseBps != null
                          ? slice.changeFromBaseBps > 0
                            ? 'text-positive'
                            : slice.changeFromBaseBps < 0
                              ? 'text-negative'
                              : 'text-content-tertiary'
                          : 'text-content-tertiary'
                      }
                    >
                      {slice.changeFromBaseBps != null
                        ? i18n.t('oracle.changefrombasebpsVsBase', {
                            changeFromBaseBps: formatSignedBpsPercent(i18n, slice.changeFromBaseBps),
                          })
                        : i18n.t('oracle.baseDrift')}
                    </span>
                  </div>

                  <div className="mt-1.5 h-1 w-full bg-brand-border/20">
                    <div
                      className="h-full transition-all duration-150"
                      style={{
                        width: `${String(Math.max(2, Math.round(slice.fraction * 100)))}%`,
                        backgroundColor: slice.color,
                      }}
                    />
                  </div>
                </button>
              </li>
            )
          })}
        </ul>
      </div>
    </div>
  )
}
