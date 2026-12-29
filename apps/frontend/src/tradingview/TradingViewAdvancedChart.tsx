import { PERPS_RELEASE, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'
import { memo, useCallback, useEffect, useMemo, useRef, useState } from 'react'
import { useQueryClient } from '@tanstack/react-query'
import { apiQueryKeys, type PerpsCandleIntervalSeconds } from '../api'
import { Alert } from '../components/ui'
import { useLiveNowSeconds } from '../hooks/useLiveNowSeconds'
import type { DxyBasketChartInterval } from '../components/dxyBasketChartConfig'
import type { PerpsMarketPhase } from '../utils/perpsMarketSchedule'
import {
  PLXY_TRADINGVIEW_SYMBOL,
  PletherDxyDatafeed,
  TRADINGVIEW_FAVORITE_RESOLUTIONS,
  TRADINGVIEW_RESOLUTIONS,
  chartIntervalForTradingViewResolution,
  secondsForTradingViewResolution,
  tradingViewResolutionForInterval,
  type PletherVolumeCoverageState,
} from './pletherDatafeed'
import type {
  TradingViewIntervalSubscription,
  TradingViewNamespace,
  TradingViewCustomSymbolStatusAdapter,
  TradingViewChart,
  TradingViewDataLoadedSubscription,
  TradingViewEntityId,
  TradingViewIntervalChangedCallback,
  TradingViewResolution,
  TradingViewVisibleRangeChangedCallback,
  TradingViewVisibleRangeSubscription,
  TradingViewVisibleTimeRange,
  TradingViewWidget,
} from './types'
import { PLETHER_TRADINGVIEW_CUSTOM_THEMES } from './pletherTheme'
import type { OrderMarker } from './orderMarkers'
import {
  PLETHER_DIRECTIONAL_VOLUME_STUDY_NAME,
  getPletherCustomIndicators,
} from './pletherDirectionalVolumeStudy'

const APP_BACKGROUND = '#250917'
const PANEL_BACKGROUND = '#3B212D'
const GRID_COLOR = 'rgba(255, 171, 150, 0.12)'
const BORDER_COLOR = 'rgba(255, 171, 150, 0.22)'
const TEXT_COLOR = '#D8CBD0'
const BRAND_PEACH = '#FFAB96'
const BRAND_ORANGE = '#FF572D'
const POSITIVE_COLOR = '#00FF99'
// Font Awesome caret icons supported by TradingView's single-point icon drawing.
const BUY_TRIANGLE_ICON = 0xf0d8
const SELL_TRIANGLE_ICON = 0xf0d7
const ORDER_MARKER_MIN_PRICE_GAP = 0.0001
const ORDER_MARKER_PIXEL_GAP = 18
const LIQUIDATION_COLOR = '#F7D977'
// TradingView's `small` pane uses a 0.3:1 volume-to-price stretch ratio, making
// its original share 3/13 of the plot area. Half that absolute height is 3/26.
// Basing this on the total height keeps remounts from repeatedly shrinking it.
const DIRECTIONAL_VOLUME_PANE_HEIGHT_SHARE = 3 / 26
const MARKET_STATUS_ICON = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 20 20" fill="currentColor"><circle cx="10" cy="10" r="5" /></svg>'
const CHART_STYLE_OVERRIDES = {
  volumePaneSize: 'small',
  'paneProperties.backgroundType': 'solid',
  'paneProperties.background': APP_BACKGROUND,
  'paneProperties.vertGridProperties.color': GRID_COLOR,
  'paneProperties.horzGridProperties.color': GRID_COLOR,
  'paneProperties.crossHairProperties.color': BRAND_PEACH,
  'paneProperties.crossHairProperties.transparency': 65,
  'paneProperties.separatorColor': BORDER_COLOR,
  'paneProperties.legendProperties.showBackground': false,
  'scalesProperties.lineColor': BORDER_COLOR,
  'scalesProperties.textColor': TEXT_COLOR,
  'scalesProperties.fontSize': 12,
  'mainSeriesProperties.statusViewStyle.showExchange': false,
  'mainSeriesProperties.priceLineColor': BRAND_PEACH,
  'mainSeriesProperties.candleStyle.upColor': POSITIVE_COLOR,
  'mainSeriesProperties.candleStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.candleStyle.borderUpColor': POSITIVE_COLOR,
  'mainSeriesProperties.candleStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.candleStyle.wickUpColor': POSITIVE_COLOR,
  'mainSeriesProperties.candleStyle.wickDownColor': BRAND_ORANGE,
  'mainSeriesProperties.hollowCandleStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.hollowCandleStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.hollowCandleStyle.wickDownColor': BRAND_ORANGE,
  'mainSeriesProperties.haStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.haStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.haStyle.wickDownColor': BRAND_ORANGE,
  'mainSeriesProperties.barStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.volCandlesStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.volCandlesStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.volCandlesStyle.wickDownColor': BRAND_ORANGE,
  'mainSeriesProperties.columnStyle.upColor': POSITIVE_COLOR,
  'mainSeriesProperties.columnStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.renkoStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.renkoStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.renkoStyle.wickDownColor': BRAND_ORANGE,
  'mainSeriesProperties.pbStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.pbStyle.borderDownColor': BRAND_ORANGE,
  'mainSeriesProperties.kagiStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.pnfStyle.downColor': BRAND_ORANGE,
  'mainSeriesProperties.lineStyle.color': BRAND_PEACH,
  'mainSeriesProperties.lineStyle.linewidth': 2,
  'mainSeriesProperties.areaStyle.color1': 'rgba(255, 171, 150, 0.32)',
  'mainSeriesProperties.areaStyle.color2': 'rgba(255, 171, 150, 0.04)',
  'mainSeriesProperties.areaStyle.linecolor': BRAND_PEACH,
  'mainSeriesProperties.areaStyle.linewidth': 2,
  'mainSeriesProperties.baselineStyle.baselineColor': BORDER_COLOR,
  'mainSeriesProperties.baselineStyle.topFillColor1': 'rgba(0, 255, 153, 0.28)',
  'mainSeriesProperties.baselineStyle.topFillColor2': 'rgba(0, 255, 153, 0.04)',
  'mainSeriesProperties.baselineStyle.bottomFillColor1': 'rgba(255, 87, 45, 0.04)',
  'mainSeriesProperties.baselineStyle.bottomFillColor2': 'rgba(255, 87, 45, 0.28)',
  'mainSeriesProperties.baselineStyle.topLineColor': POSITIVE_COLOR,
  'mainSeriesProperties.baselineStyle.bottomLineColor': BRAND_ORANGE,
} satisfies Record<string, string | number | boolean>
const VOLUME_STUDY_OVERRIDES = {
  'volume.volume.color.0': BRAND_PEACH,
  'volume.volume.color.1': BRAND_PEACH,
  'volume.volume.transparency': 20,
  'volume.volume ma:plot.color': BRAND_PEACH,
  'volume.volume ma:plot.transparency': 35,
  'volume.volume ma:plot.linewidth': 1,
} satisfies Record<string, string | number | boolean>
const TRADINGVIEW_TIME_FRAMES = [
  { text: '1y', resolution: '1D', description: '1 Year' },
  { text: '30d', title: '1m', resolution: '60', description: '1 Month' },
  { text: '5d', resolution: '15', description: '5 Days' },
  { text: '1d', resolution: '5', description: '1 Day' },
] as const

const libraryPromises = new Map<string, Promise<TradingViewNamespace>>()

interface PletherMarketStatus {
  phase: PerpsMarketPhase
  currentDuration?: string
}

function escapeTradingViewHtml(value: string): string {
  return value
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&#039;')
}

function marketPhaseDescription(phase: PerpsMarketPhase): string {
  switch (phase) {
    case 'open':
      return 'Plether trading is open.'
    case 'close-only':
      return 'Plether is currently in close-only mode.'
    case 'closed':
      return 'Plether trading is currently closed.'
    case 'degraded':
      return 'Plether is currently in degraded mode.'
    case 'paused':
      return 'Plether trading is currently paused.'
  }
}

function applyPletherMarketStatus(
  adapter: TradingViewCustomSymbolStatusAdapter,
  status: PletherMarketStatus
): void {
  const isOpen = status.phase === 'open'
  const title = isOpen ? 'Market open' : 'Market closed'
  const color = isOpen ? POSITIVE_COLOR : BRAND_ORANGE
  const content = [marketPhaseDescription(status.phase)]
  const duration = status.currentDuration?.trim()

  if (duration) {
    content.push(
      '<br/><br/>',
      `It'll ${isOpen ? 'close' : 'open'} in ${escapeTradingViewHtml(duration)}.`
    )
  } else if (!isOpen) {
    content.push('<br/><br/>', 'A reopening time is not available yet.')
  }
  content.push('<br/><br/>', 'Exchange timezone: UTC')

  adapter.setIcon(MARKET_STATUS_ICON)
  adapter.setColor(color)
  adapter.setTooltip(title)
  adapter.setDropDownContent([{ title, color, content }])
  adapter.setVisible(true)
}

function normalizeLibraryPath(): string {
  const configuredPath = (import.meta.env.VITE_TRADINGVIEW_LIBRARY_PATH as string | undefined)?.trim()
  const path = configuredPath?.length ? configuredPath : `${import.meta.env.BASE_URL}charting_library/`
  return path.endsWith('/') ? path : `${path}/`
}

function loadTradingViewLibrary(libraryPath: string): Promise<TradingViewNamespace> {
  if (window.TradingView) return Promise.resolve(window.TradingView)

  const pending = libraryPromises.get(libraryPath)
  if (pending) return pending

  const promise = new Promise<TradingViewNamespace>((resolve, reject) => {
    const script = document.createElement('script')
    script.src = `${libraryPath}charting_library.standalone.js`
    script.async = true
    script.dataset.tradingviewChartingLibrary = 'true'
    script.addEventListener('load', () => {
      if (window.TradingView) {
        resolve(window.TradingView)
      } else {
        reject(new Error('TradingView Advanced Charts loaded without exposing its widget API'))
      }
    })
    script.addEventListener('error', () => {
      script.remove()
      libraryPromises.delete(libraryPath)
      reject(new Error(`TradingView Advanced Charts assets are unavailable at ${libraryPath}`))
    })
    document.head.append(script)
  })

  libraryPromises.set(libraryPath, promise)
  return promise
}

export interface TradingViewAdvancedChartProps {
  interval: DxyBasketChartInterval
  entryPrice?: number
  liquidationPrice?: number
  takeProfitPrice?: number
  stopLossPrice?: number
  marketPhase?: PerpsMarketPhase
  marketCurrentDuration?: string
  onIntervalChange?: (interval: DxyBasketChartInterval) => void
  orderMarkers?: OrderMarker[]
}

const EMPTY_ORDER_MARKERS: OrderMarker[] = []

export const TradingViewAdvancedChart = memo(function TradingViewAdvancedChart({
  interval,
  entryPrice,
  liquidationPrice,
  takeProfitPrice,
  stopLossPrice,
  marketPhase = 'open',
  marketCurrentDuration,
  onIntervalChange,
  orderMarkers = EMPTY_ORDER_MARKERS,
}: TradingViewAdvancedChartProps) {
  const queryClient = useQueryClient()
  const orderMarkerSignature = useMemo(() => JSON.stringify(orderMarkers), [orderMarkers])
  const containerRef = useRef<HTMLDivElement | null>(null)
  const widgetRef = useRef<TradingViewWidget | null>(null)
  const marketStatusAdapterRef = useRef<TradingViewCustomSymbolStatusAdapter | null>(null)
  const liquidationLineRef = useRef<TradingViewEntityId | null>(null)
  const liquidationLineRevisionRef = useRef(0)
  const marketStatusRef = useRef<PletherMarketStatus>({
    phase: marketPhase,
    currentDuration: marketCurrentDuration,
  })
  const intervalRef = useRef(interval)
  const readyRef = useRef(false)
  const liquidationPriceRef = useRef(liquidationPrice)
  const positionPricesRef = useRef({ entryPrice, takeProfitPrice, stopLossPrice })
  const positionLinesRef = useRef<TradingViewEntityId[]>([])
  const positionRevisionRef = useRef(0)
  const orderMarkersRef = useRef(orderMarkers)
  const datafeedRef = useRef<PletherDxyDatafeed | null>(null)
  const orderMarkerSignatureRef = useRef(orderMarkerSignature)
  const orderMarkerStateRef = useRef<string | null>(null)
  const orderMarkerIdsRef = useRef<TradingViewEntityId[]>([])
  const orderMarkerRevisionRef = useRef(0)
  const orderMarkerDataReadyRef = useRef(false)
  const onIntervalChangeRef = useRef(onIntervalChange)
  const [shouldLoad, setShouldLoad] = useState(() => typeof IntersectionObserver === 'undefined')
  const [unavailable, setUnavailable] = useState(false)
  const [volumeCoverageByInterval, setVolumeCoverageByInterval] = useState<
    Partial<Record<PerpsCandleIntervalSeconds, PletherVolumeCoverageState>>
  >({})
  const activeCandleInterval = secondsForTradingViewResolution(
    tradingViewResolutionForInterval(interval)
  ) as PerpsCandleIntervalSeconds
  const volumeUnavailable =
    volumeCoverageByInterval[activeCandleInterval] === 'unavailable'
  const shouldTrackDailyVolumeWindow = activeCandleInterval === 86400 && volumeUnavailable
  const nowSeconds = useLiveNowSeconds(60_000, shouldTrackDailyVolumeWindow)

  const syncLiquidationLine = useCallback((chart: TradingViewChart, price: number | undefined) => {
    const revision = ++liquidationLineRevisionRef.current
    const previousLine = liquidationLineRef.current
    liquidationLineRef.current = null
    if (previousLine !== null) chart.removeEntity(previousLine)

    if (price === undefined || !Number.isFinite(price) || price < 0) return

    void chart.createShape(
      { price },
      {
        shape: 'horizontal_line',
        text: 'Liquidation',
        lock: true,
        disableSelection: true,
        disableSave: true,
        disableUndo: true,
        showInObjectsTree: false,
        zOrder: 'top',
        overrides: {
          linecolor: LIQUIDATION_COLOR,
          linestyle: 2,
          linewidth: 2,
          showPrice: true,
          textcolor: LIQUIDATION_COLOR,
          fontsize: 12,
          bold: true,
          horzLabelsAlign: 'right',
          vertLabelsAlign: 'middle',
        },
      }
    ).then((lineId) => {
      if (revision !== liquidationLineRevisionRef.current) {
        if (readyRef.current) chart.removeEntity(lineId)
        return
      }
      if (!readyRef.current) return
      liquidationLineRef.current = lineId
    }).catch(() => {
      // The account panel still exposes the liquidation price if a chart drawing cannot be created.
    })
  }, [])

  const syncPositionLines = useCallback((chart: TradingViewChart, prices: { entryPrice?: number; takeProfitPrice?: number; stopLossPrice?: number }) => {
    const revision = ++positionRevisionRef.current
    for (const id of positionLinesRef.current) chart.removeEntity(id)
    positionLinesRef.current = []
    for (const [text, price, color] of [
      ['Entry', prices.entryPrice, BRAND_PEACH],
      ['Take profit', prices.takeProfitPrice, '#4ade80'],
      ['Stop loss', prices.stopLossPrice, '#fb7185'],
    ] as const) {
      if (price === undefined || !Number.isFinite(price) || price <= 0) continue
      void chart.createShape({ price }, { shape: 'horizontal_line', text, lock: true, disableSelection: true, disableSave: true, disableUndo: true, showInObjectsTree: false, zOrder: 'top', overrides: { linecolor: color, textcolor: color, linestyle: 2, linewidth: 2, showPrice: true, fontsize: 12, horzLabelsAlign: 'right' } }).then(id => {
        if (revision !== positionRevisionRef.current) { if (readyRef.current) chart.removeEntity(id); return }
        if (readyRef.current) positionLinesRef.current.push(id)
      }).catch(() => { /* The account panel remains authoritative if a chart drawing fails. */ })
    }
  }, [])
  const syncOrderMarkers = useCallback((chart: TradingViewChart, resolution: string) => {
    if (!TRADINGVIEW_RESOLUTIONS.includes(resolution as TradingViewResolution)) return
    const typedResolution = resolution as TradingViewResolution
    const bucketSeconds = secondsForTradingViewResolution(typedResolution)
    const markers = [...orderMarkersRef.current]
      .sort((left, right) => left.time - right.time || left.key.localeCompare(right.key))
      .map((marker) => {
        const time = Math.floor(marker.time / bucketSeconds) * bucketSeconds
        // Wait for the candle itself so the icon stays beyond its wick and
        // TradingView does not snap older orders to an unrelated loaded bar.
        const bar = datafeedRef.current?.getLoadedPriceBar(typedResolution, time)
        return bar ? { marker, time, bar } : null
      })
      .filter((entry) => entry !== null)
    const state = `${resolution}:${orderMarkerSignatureRef.current}:${JSON.stringify(markers.map(({ time, bar }) => [time, bar.low, bar.high]))}`
    if (orderMarkerStateRef.current === state) return
    orderMarkerStateRef.current = state
    const revision = ++orderMarkerRevisionRef.current
    for (const id of orderMarkerIdsRef.current) chart.removeEntity(id)
    orderMarkerIdsRef.current = []

    const mainPane = chart.getPanes().find((pane) => pane.hasMainSeries())
    const priceRange = mainPane?.getMainSourcePriceScale?.()?.getVisiblePriceRange()
    const priceGap = priceRange && mainPane && mainPane.getHeight() > 0
      ? Math.max(ORDER_MARKER_MIN_PRICE_GAP, Math.abs(priceRange.to - priceRange.from) / mainPane.getHeight() * ORDER_MARKER_PIXEL_GAP)
      : ORDER_MARKER_MIN_PRICE_GAP
    const sideCountsByCandle = new Map<string, number>()
    for (const { marker, time, bar } of markers) {
      const buy = marker.side === 'buy'
      const countKey = `${String(time)}:${marker.side}`
      const stackIndex = sideCountsByCandle.get(countKey) ?? 0
      sideCountsByCandle.set(countKey, stackIndex + 1)
      void chart.createShape(
        {
          time,
          price: buy
            ? bar.low - priceGap * (stackIndex + 1)
            : bar.high + priceGap * (stackIndex + 1),
        },
        {
          shape: 'icon',
          icon: buy ? BUY_TRIANGLE_ICON : SELL_TRIANGLE_ICON,
          lock: true,
          disableSelection: true,
          disableSave: true,
          disableUndo: true,
          showInObjectsTree: false,
          zOrder: 'top',
          overrides: { color: buy ? POSITIVE_COLOR : BRAND_ORANGE, size: 14 },
        }
      ).then(id => {
        if (revision !== orderMarkerRevisionRef.current) {
          if (readyRef.current) chart.removeEntity(id)
          return
        }
        if (readyRef.current) orderMarkerIdsRef.current.push(id)
      }).catch(() => { /* Order history remains available in the account panel. */ })
    }
  }, [])
  useEffect(() => {
    orderMarkersRef.current = orderMarkers
    orderMarkerSignatureRef.current = orderMarkerSignature
    if (readyRef.current && orderMarkerDataReadyRef.current && widgetRef.current) {
      const chart = widgetRef.current.activeChart()
      syncOrderMarkers(chart, chart.resolution())
    }
  }, [orderMarkers, orderMarkerSignature, syncOrderMarkers])
  useEffect(() => {
    positionPricesRef.current = { entryPrice, takeProfitPrice, stopLossPrice }
    if (readyRef.current && widgetRef.current) syncPositionLines(widgetRef.current.activeChart(), positionPricesRef.current)
  }, [entryPrice, takeProfitPrice, stopLossPrice, syncPositionLines])

  useEffect(() => {
    onIntervalChangeRef.current = onIntervalChange
  }, [onIntervalChange])

  useEffect(() => {
    liquidationPriceRef.current = liquidationPrice
    const widget = widgetRef.current
    if (!widget || !readyRef.current) return
    syncLiquidationLine(widget.activeChart(), liquidationPrice)
  }, [liquidationPrice, syncLiquidationLine])

  useEffect(() => {
    const status = { phase: marketPhase, currentDuration: marketCurrentDuration }
    marketStatusRef.current = status
    if (marketStatusAdapterRef.current) {
      applyPletherMarketStatus(marketStatusAdapterRef.current, status)
    }
  }, [marketCurrentDuration, marketPhase])

  useEffect(() => {
    const container = containerRef.current
    if (!container) return

    // Load once as the chart approaches the viewport. Keep the widget and
    // its subscriptions alive when the trader scrolls down to the ticket.
    if (!shouldLoad) {
      const observer = new IntersectionObserver((entries) => {
        if (entries.some((entry) => entry.isIntersecting)) setShouldLoad(true)
      }, { rootMargin: '200px 0px' })
      observer.observe(container)
      return () => { observer.disconnect() }
    }

    let cancelled = false
    let intervalSubscription: TradingViewIntervalSubscription | undefined
    let handleIntervalChange: TradingViewIntervalChangedCallback | undefined
    let visibleRangeSubscription: TradingViewVisibleRangeSubscription | undefined
    let handleVisibleRangeChange: TradingViewVisibleRangeChangedCallback | undefined
    let dataLoadedSubscription: TradingViewDataLoadedSubscription | undefined
    let handleDataLoaded: (() => void) | undefined
    let lastStableVisibleRange: TradingViewVisibleTimeRange | undefined
    const libraryPath = normalizeLibraryPath()
    const datafeed = new PletherDxyDatafeed({
      queryClient,
      onHistoryGap: (intervalSeconds) => {
        const candleQueryKey = apiQueryKeys.perps.basketCandlesAll()
        void queryClient.invalidateQueries({
          queryKey: candleQueryKey,
          predicate: intervalSeconds !== undefined
            ? (query) => {
                const suffix = query.queryKey.slice(candleQueryKey.length)
                return suffix[0] === intervalSeconds || (
                  suffix[0] === 'current' && suffix[1] === intervalSeconds
                )
              }
            : undefined,
        }).finally(() => {
          widgetRef.current?.activeChart().resetData()
        })
      },
      onVolumeCoverageChange: ({ intervalSeconds, state }) => {
        if (cancelled) return
        setVolumeCoverageByInterval((previous) => (
          previous[intervalSeconds] === state
            ? previous
            : { ...previous, [intervalSeconds]: state }
        ))
      },
    })
    datafeedRef.current = datafeed

    void loadTradingViewLibrary(libraryPath)
      .then((tradingView) => {
        if (cancelled) return

        const widget = new tradingView.widget({
          container,
          datafeed,
          interval: tradingViewResolutionForInterval(intervalRef.current),
          symbol: PLXY_TRADINGVIEW_SYMBOL,
          library_path: libraryPath,
          locale: 'en',
          timezone: 'Etc/UTC',
          timeframe: '5D',
          autosize: true,
          theme: 'dark',
          custom_themes: PLETHER_TRADINGVIEW_CUSTOM_THEMES,
          toolbar_bg: PANEL_BACKGROUND,
          custom_css_url: '../tradingview-chart.css?v=20260808-2',
          disabled_features: [
            'header_symbol_search',
            'symbol_search_hot_key',
            'header_compare',
            'header_screenshot',
            'header_fullscreen_button',
            'header_quick_search',
            'display_market_status',
            'volume_force_overlay',
            'create_volume_indicator_by_default',
          ],
          enabled_features: [
            'determine_first_data_request_size_using_visible_range',
            'hide_left_toolbar_by_default',
            'iframe_loading_compatibility_mode',
            'move_logo_to_main_pane',
            'remove_library_container_border',
          ],
          favorites: {
            intervals: TRADINGVIEW_FAVORITE_RESOLUTIONS,
          },
          time_frames: TRADINGVIEW_TIME_FRAMES.map((timeFrame) => ({ ...timeFrame })),
          custom_font_family: 'Uncut Sans, ui-sans-serif, system-ui, sans-serif',
          loading_screen: {
            backgroundColor: APP_BACKGROUND,
            foregroundColor: BRAND_PEACH,
          },
          overrides: { ...CHART_STYLE_OVERRIDES },
          settings_overrides: { ...CHART_STYLE_OVERRIDES },
          studies_overrides: { ...VOLUME_STUDY_OVERRIDES },
          custom_indicators_getter: getPletherCustomIndicators,
        })
        widgetRef.current = widget
        void Promise.all([widget.chartReady(), widget.headerReady()])
          .then(() => {
            if (cancelled) return

            const chart = widget.activeChart()
            void chart.createStudy(
              PLETHER_DIRECTIONAL_VOLUME_STUDY_NAME,
              false,
              true
            ).then((studyId) => {
              if (cancelled || studyId === null) return
              const panes = chart.getPanes()
              const volumePane = panes.find((pane) => !pane.hasMainSeries())
              if (!volumePane) return
              const totalPaneHeight = panes.reduce((height, pane) => height + pane.getHeight(), 0)
              volumePane.setHeight(
                Math.round(totalPaneHeight * DIRECTIONAL_VOLUME_PANE_HEIGHT_SHARE)
              )
            }).catch(() => {
              // Price remains useful if the optional direction pane cannot initialize.
            })
            lastStableVisibleRange = chart.getVisibleRange()
            visibleRangeSubscription = chart.onVisibleRangeChanged()
            handleVisibleRangeChange = (range) => {
              const visibleInterval = chartIntervalForTradingViewResolution(chart.resolution())
              if (visibleInterval !== intervalRef.current) return
              lastStableVisibleRange = { ...range }
            }
            visibleRangeSubscription.subscribe(null, handleVisibleRangeChange)

            intervalSubscription = chart.onIntervalChanged()
            dataLoadedSubscription = chart.onDataLoaded()
            handleDataLoaded = () => {
              if (cancelled) return
              orderMarkerDataReadyRef.current = true
              syncOrderMarkers(chart, chart.resolution())
            }
            dataLoadedSubscription.subscribe(null, handleDataLoaded)
            handleIntervalChange = (resolution, parameters = {}) => {
              if (parameters.timeframe === undefined) {
                const visibleRange = lastStableVisibleRange ?? chart.getVisibleRange()
                if (
                  Number.isFinite(visibleRange.from) &&
                  Number.isFinite(visibleRange.to) &&
                  visibleRange.from >= 0 &&
                  visibleRange.from < visibleRange.to
                ) {
                  // Resolution controls should change candle size, not the
                  // complete visible time domain. This intentionally includes
                  // any empty time to the right of the latest candle.
                  parameters.timeframe = {
                    type: 'time-range',
                    from: visibleRange.from,
                    to: visibleRange.to,
                  }
                }
              }

              const nextInterval = chartIntervalForTradingViewResolution(resolution)
              orderMarkerDataReadyRef.current = false
              if (!nextInterval || nextInterval === intervalRef.current) return

              intervalRef.current = nextInterval
              onIntervalChangeRef.current?.(nextInterval)
            }
            intervalSubscription.subscribe(null, handleIntervalChange)
            const marketStatusAdapter = widget
              .customSymbolStatus()
              .symbol(widget.activeChart().symbol())
            marketStatusAdapterRef.current = marketStatusAdapter
            applyPletherMarketStatus(marketStatusAdapter, marketStatusRef.current)
            readyRef.current = true
            syncLiquidationLine(widget.activeChart(), liquidationPriceRef.current)
            syncPositionLines(widget.activeChart(), positionPricesRef.current)
            void chart.dataReady().then((ready) => {
              if (cancelled || ready === false) return
              orderMarkerDataReadyRef.current = true
              syncOrderMarkers(chart, chart.resolution())
            }).catch(() => {
              // onDataLoaded also syncs order markers once candle data loads.
            })

            const desiredResolution = tradingViewResolutionForInterval(intervalRef.current)
            if (widget.activeChart().resolution() !== desiredResolution) {
              void widget.activeChart().setResolution(desiredResolution)
            }
          })
          .catch(() => {
            if (!cancelled) {
              setUnavailable(true)
            }
          })
      })
      .catch(() => {
        if (!cancelled) {
          setUnavailable(true)
        }
      })

    return () => {
      cancelled = true
      readyRef.current = false
      liquidationLineRevisionRef.current += 1
      positionRevisionRef.current += 1
      orderMarkerRevisionRef.current += 1
      orderMarkerDataReadyRef.current = false
      orderMarkerStateRef.current = null
      orderMarkerIdsRef.current = []
      positionLinesRef.current = []
      if (intervalSubscription && handleIntervalChange) {
        intervalSubscription.unsubscribe(null, handleIntervalChange)
      }
      if (visibleRangeSubscription && handleVisibleRangeChange) {
        visibleRangeSubscription.unsubscribe(null, handleVisibleRangeChange)
      }
      if (dataLoadedSubscription && handleDataLoaded) {
        dataLoadedSubscription.unsubscribe(null, handleDataLoaded)
      }
      marketStatusAdapterRef.current?.setVisible(false)
      marketStatusAdapterRef.current = null
      liquidationLineRef.current = null
      widgetRef.current?.remove()
      widgetRef.current = null
      datafeed.destroy()
      if (datafeedRef.current === datafeed) datafeedRef.current = null
    }
  }, [queryClient, shouldLoad, syncLiquidationLine, syncOrderMarkers, syncPositionLines])

  useEffect(() => {
    intervalRef.current = interval
    const widget = widgetRef.current
    if (!widget || !readyRef.current) return

    const resolution = tradingViewResolutionForInterval(interval)
    if (widget.activeChart().resolution() === resolution) return
    void widget.activeChart().setResolution(resolution)
  }, [interval])

  const releaseStart = PERPS_RELEASE.integration.volumeHistoryStartTimestamp ?? 0
  const freshDailyVolume = activeCandleInterval === 86400 &&
    nowSeconds >= releaseStart &&
    nowSeconds < Math.ceil(releaseStart / 86400) * 86400 + 86400

  return (
    <div
      className="relative h-[450px] w-full overflow-hidden border border-brand-border/30 bg-app-bg sm:h-[580px]"
      role="region"
      aria-label="Interactive TradingView chart for the PLXY perpetual market"
    >
      <div ref={containerRef} className="h-full w-full" />
      <div className="pointer-events-none absolute inset-0 -z-10 bg-app-bg" />
      {!unavailable && volumeUnavailable ? (
        <div className="pointer-events-none absolute inset-x-4 bottom-4 z-10 sm:right-auto sm:max-w-md">
          <Alert variant="warning" title={freshDailyVolume ? `Daily volume: 0 ${PERPS_SETTLEMENT_TOKEN_LABEL}` : 'Volume temporarily unavailable'}>
            {freshDailyVolume
              ? '0 is a placeholder until the first full UTC day is indexed, not a verified daily total. Price data is still live.'
              : '— Price data is still live. Volume is being indexed for this market.'}
          </Alert>
        </div>
      ) : null}
      {unavailable ? (
        <div className="pointer-events-none absolute inset-0 z-10 flex items-center justify-center p-4">
          <div className="pointer-events-auto w-full max-w-lg shadow-2xl">
            <Alert variant="warning" title="TradingView chart unavailable">
              The interactive market chart could not be loaded. Refresh the page or try again later.
            </Alert>
          </div>
        </div>
      ) : null}
    </div>
  )
})
