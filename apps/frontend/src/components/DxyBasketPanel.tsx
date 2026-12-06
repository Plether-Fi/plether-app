import { memo, useMemo, useState } from 'react'
import {
  DEFAULT_DXY_BASKET_CHART_INTERVAL,
  type DxyBasketChartInterval,
} from './dxyBasketChartConfig'
import { TradingViewAdvancedChart } from '../tradingview/TradingViewAdvancedChart'
import type { PerpsMarketPhase } from '../utils/perpsMarketSchedule'
import { liquidationDisplayPrice } from '../utils/perpsRisk'
import { oraclePriceToDisplayDxyPrice } from '../utils/perps'
import type { PerpsOrderHistoryRow } from '../hooks/usePerpsHistory'
import { orderHistoryToMarkers } from '../tradingview/orderMarkers'

const EMPTY_ORDER_HISTORY: PerpsOrderHistoryRow[] = []

export interface DxyBasketPanelProps {
  entryPriceRaw?: bigint
  liquidationPriceRaw?: bigint
  capPrice?: bigint
  takeProfitPriceRaw?: bigint
  stopLossPriceRaw?: bigint
  marketPhase?: PerpsMarketPhase
  marketCurrentDuration?: string
  orderHistory?: PerpsOrderHistoryRow[]
}

export const DxyBasketPanel = memo(function DxyBasketPanel({
  entryPriceRaw,
  liquidationPriceRaw,
  capPrice = 200_000_000n,
  takeProfitPriceRaw,
  stopLossPriceRaw,
  marketPhase,
  marketCurrentDuration,
  orderHistory = EMPTY_ORDER_HISTORY,
}: DxyBasketPanelProps) {
  const [chartInterval, setChartInterval] = useState<DxyBasketChartInterval>(
    DEFAULT_DXY_BASKET_CHART_INTERVAL
  )
  const liquidationPrice = useMemo(() => {
    const displayPrice = liquidationDisplayPrice(liquidationPriceRaw, capPrice)
    if (displayPrice === undefined || displayPrice < 0n) return undefined
    return Number(displayPrice) / 1e8
  }, [liquidationPriceRaw, capPrice])
  const orderMarkers = useMemo(() => orderHistoryToMarkers(orderHistory), [orderHistory])

  return (
    <TradingViewAdvancedChart
      interval={chartInterval}
      entryPrice={entryPriceRaw ? Number(oraclePriceToDisplayDxyPrice(entryPriceRaw)) / 1e8 : undefined}
      liquidationPrice={liquidationPrice}
      takeProfitPrice={takeProfitPriceRaw ? Number(oraclePriceToDisplayDxyPrice(takeProfitPriceRaw)) / 1e8 : undefined}
      stopLossPrice={stopLossPriceRaw ? Number(oraclePriceToDisplayDxyPrice(stopLossPriceRaw)) / 1e8 : undefined}
      marketPhase={marketPhase}
      marketCurrentDuration={marketCurrentDuration}
      orderMarkers={orderMarkers}
      onIntervalChange={setChartInterval}
    />
  )
})
