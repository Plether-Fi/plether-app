import type { PositionBasketSnapshot, PositionDetailResponse, PositionStepEvent } from '../api/positions'
import type { TradeExecution } from '../api/types'

export const start = 1_797_320_000
export const size = 10_000n * 10n ** 18n
export function snapshot(timestamp: number, eurChange = 0): PositionBasketSnapshot {
  return {
    updateId: String(timestamp - start + 101), timestamp,
    basketPrice: String(100_000_000 + eurChange),
    contributions: {
      'EUR/USD': String(57_600_000 + eurChange), 'JPY/USD': '13600000', 'GBP/USD': '11900000',
      'CAD/USD': '9100000', 'SEK/USD': '4200000', 'CHF/USD': '3600000',
    },
  }
}

function fill(close: boolean): PositionStepEvent {
  const timestamp = close ? start + 3600 : start
  return {
    timestamp, occurredAt: new Date(timestamp * 1000).toISOString(),
    id: close ? 'exit' : 'entry', action: close ? 'Close' : 'Open', activityType: close ? 'Close' : 'Open',
    orderId: close ? '2' : '1', txHash: '0x' + (close ? '2' : '1').repeat(64), blockNumber: close ? '200' : '100',
    price: close ? '98840000' : '99990000', sizeDelta: (close ? -size : size).toString(),
    resultingSize: close ? '0' : String(size), resultingEntryPrice: '99990000',
    resultingEntryCostAssets: close ? '0' : '9999000000',
    marginDeltaAssets: close ? '-500000000' : '500000000', resultingMarginAssets: close ? '0' : '500000000',
    resultingNotionalAssets: close ? '0' : '9999000000', resultingLeverageX100: close ? 0 : 2000,
    pnlAssets: close ? '115000000' : null, feeAssets: '4000000', vpiAssets: close ? '-1000000' : '5000000',
  }
}

function execution(close: boolean): TradeExecution {
  return {
    orderId: close ? '2' : '1', status: 'complete', protocolVersion: 'v1.2.3', settlements: [],
    receipt: {
      postPositionSize: close ? '0' : String(size),
      preSettlementBalanceAssets: close ? '990500000' : '1000000000',
      postSettlementBalanceAssets: close ? '1101000000' : '990750000',
      preTraderClaimBalanceAssets: '0', postTraderClaimBalanceAssets: '0',
      realizedPnlAssets: close ? '115000000' : '0', executionFeeAssets: '4000000',
      executionBountyAssets: close ? '0' : '250000', frozenSpreadAssets: '0',
      vpiAssets: close ? '-1000000' : '5000000', carryAssets: close ? '1750000' : '0',
      commitmentCarryAssets: close ? '250000' : '0',
    },
  }
}

// 117 USDG in currency movement, −2 from fill prices and −14 in fill costs.
export function examplePosition(): PositionDetailResponse {
  const entry = fill(false)
  const exit = fill(true)
  const closeOracle = {
    ...snapshot(exit.timestamp), basketPrice: '98830000',
    contributions: {
      'EUR/USD': '56355000', 'JPY/USD': '14082000', 'GBP/USD': '11579000',
      'CAD/USD': '8976000', 'SEK/USD': '4283000', 'CHF/USD': '3555000',
    },
  }
  return {
    network: { chainId: 42161, settlementAssetSymbol: 'USDG', releaseVersion: 'v2.3.0' },
    account: '0x' + 'b'.repeat(40), identity: { discordUsername: 'macro_fox' },
    observedAt: exit.occurredAt, markObservedAt: exit.occurredAt, currentMarkPrice: closeOracle.basketPrice,
    maintenanceMarginBps: 10, candleIntervalSeconds: 60, protections: [], events: [entry, exit],
    position: {
      positionId: 'pos-100-2', market: 'PLXY-PERP', side: 'long', status: 'closed',
      openedAt: entry.occurredAt, closedAt: exit.occurredAt, durationSeconds: 3600,
      entryPrice: '99990000', exitPrice: '98840000', currentSize: '0', peakSize: String(size),
      peakNotionalAssets: '9999000000', peakMarginAssets: '500000000', entryLeverageX100: 2000,
      maxLeverageX100: 2000, currentLeverageX100: 0, realizedPnlAssets: '115000000', unrealizedPnlAssets: '0',
      netPnlAssets: '115000000', roiBps: 2300, totalFeesAssets: '8000000', totalVpiAssets: '4000000',
      totalKeeperBountyAssets: '0', mfePnlAssets: '115000000', mfeBps: 2300, mfePrice: exit.price!,
      mfeOccurredAt: exit.occurredAt, maePnlAssets: '0', maeBps: 0, maePrice: null, maeOccurredAt: null,
      liquidationPrice: null, closestLiquidationBps: 490, closestLiquidationAt: entry.occurredAt,
      currentLiquidationBps: null, liquidatable: false, fillCount: 2, scaleInCount: 0,
      partialCloseCount: 0, marginAddCount: 0, openTxHash: entry.txHash, closeTxHash: exit.txHash,
      openOrderId: '1', captureRatioBps: 10000, remainingMarginAssets: '0', entryCostAssets: '9999000000',
    },
    priceSeries: [],
    attribution: {
      fills: {
        entry: { oracle: snapshot(start), execution: execution(false) },
        exit: { oracle: closeOracle, execution: execution(true) },
      },
      samples: [snapshot(start + 1800, -500_000)], mark: null,
    },
  }
}

export function replayPosition() {
  const data = examplePosition()
  const attribution = data.attribution!
  const entry = attribution.fills.entry!.oracle
  const exit = attribution.fills.exit!.oracle

  // Give each currency its own path between the fixture's two verified fills.
  const minutes = (exit.timestamp - entry.timestamp) / 60
  attribution.samples = Array.from({ length: minutes - 1 }, (_, index) => {
    const t = (index + 1) / minutes
    const contributions = Object.fromEntries(
      Object.entries(entry.contributions).map(([pair, start], i) => {
        const progress = t + 0.12 * Math.sin((i + 2) * Math.PI * t)
        const change = Number(exit.contributions[pair]) - Number(start)
        return [pair, String(Number(start) + Math.round(change * progress))]
      }),
    )
    return {
      timestamp: entry.timestamp + (index + 1) * 60,
      updateId: String(Number(entry.updateId) + (index + 1) * 60),
      basketPrice: String(Object.values(contributions).reduce((sum, value) => sum + Number(value), 0)),
      contributions,
    }
  })

  data.priceSeries = [entry, ...attribution.samples, exit].map(({ timestamp, basketPrice }, i) => {
    const closed = i === minutes
    const rawPrice = closed ? data.position.exitPrice! : i === 0 ? data.position.entryPrice : basketPrice
    const pnl = (BigInt(data.position.entryPrice) - BigInt(rawPrice)) * size / 10n ** 20n
    return {
      timestamp, occurredAt: new Date(timestamp * 1000).toISOString(),
      rawPrice, rawHigh: rawPrice, rawLow: rawPrice,
      unrealizedPnlAssets: closed ? '0' : String(pnl),
      positionSize: closed ? '0' : String(size),
      leverageX100: closed ? 0 : data.position.entryLeverageX100,
      liquidationPrice: null, distanceToLiquidationBps: null,
    }
  })
  return data
}
