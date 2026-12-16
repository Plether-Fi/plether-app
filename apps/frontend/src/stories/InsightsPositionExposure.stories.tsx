import type { Meta, StoryObj } from '@storybook/react-vite'
import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { useMemo } from 'react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { expect, userEvent, within } from 'storybook/test'
import type {
  PositionDetailResponse,
  WalletExposureResponse,
} from '../../../insights/src/api/positions'
import { PositionAttributionSection } from '../../../insights/src/components/PositionAttributionSection'
import { WalletExposureSection } from '../../../insights/src/components/WalletExposureSection'
import { PositionLifecyclePage } from '../../../insights/src/pages/PositionLifecyclePage'
import { examplePosition, size } from '../../../insights/src/test/positionAttribution'
import './InsightsPositionBreakdown.css'

const DEMO_ACCOUNT = '0x7c9a4e10d2b8f6132904a5c1b8e2d74f6091a3b2'

const DEMO_EXPOSURE: WalletExposureResponse = {
  network: {
    chainId: 421614,
    releaseVersion: 'v2.0.0',
    settlementAssetSymbol: 'USDG',
  },
  account: DEMO_ACCOUNT,
  observedAt: '2026-11-27T10:30:00Z',
  currentMarkPrice: '94743619',
  markObservedAt: '2026-11-27T10:29:48Z',
  maintenanceMarginBps: 10,
  activeExposure: {
    positionId: 'pos-333090210-4',
    market: 'PLXY-PERP',
    side: 'long',
    size: '42000000000000000000000',
    notionalAssets: '39792320000',
    marginAssets: '2800000000',
    entryPrice: '95120000',
    markPrice: '94743619',
    liquidationPrice: '101420000',
    distanceToLiquidationBps: 634,
    closestLiquidationBps: 382,
    effectiveLeverageX100: 1421,
    unrealizedPnlAssets: '158080000',
    marginUtilizationBps: 4450,
    liquidatable: false,
    openedAt: '2026-11-27T04:10:00Z',
    durationSeconds: 22800,
    mfePnlAssets: '248500000',
    maePnlAssets: '-92400000',
  },
  summary: {
    totalPositions: 6,
    openPositions: 1,
    closedPositions: 4,
    liquidatedPositions: 1,
    winCount: 3,
    lossCount: 2,
    winRateBps: 6000,
    longPositions: 4,
    shortPositions: 2,
    longNotionalAssets: '128400000000',
    shortNotionalAssets: '54200000000',
    longNotionalShareBps: 7032,
    shortNotionalShareBps: 2968,
    longRealizedPnlAssets: '742000000',
    shortRealizedPnlAssets: '-185000000',
    longHoldSeconds: 86400,
    shortHoldSeconds: 31200,
    avgEntryLeverageX100: 1580,
    maxLeverageX100: 3420,
    currentLeverageX100: 1421,
    avgHoldSeconds: 19600,
    medianHoldSeconds: 16200,
    avgNotionalAssets: '30433000000',
    peakNotionalAssets: '45200000000',
    avgMfeAssets: '392000000',
    avgMaeAssets: '-164000000',
    tightestLiquidationBps: 142,
  },
  exposureTimeline: [
    {
      timestamp: 1795400000,
      occurredAt: '2026-11-23T09:00:00Z',
      blockNumber: '332400000',
      signedNotionalAssets: '24500000000',
      absNotionalAssets: '24500000000',
      marginAssets: '1600000000',
      leverageX100: 1531,
      side: 'long',
      eventType: 'Open',
      positionId: 'pos-332400000-2',
    },
    {
      timestamp: 1795414400,
      occurredAt: '2026-11-23T13:00:00Z',
      blockNumber: '332425000',
      signedNotionalAssets: '38200000000',
      absNotionalAssets: '38200000000',
      marginAssets: '2100000000',
      leverageX100: 1819,
      side: 'long',
      eventType: 'Scale-in',
      positionId: 'pos-332400000-2',
    },
    {
      timestamp: 1795432400,
      occurredAt: '2026-11-23T18:00:00Z',
      blockNumber: '332460000',
      signedNotionalAssets: '0',
      absNotionalAssets: '0',
      marginAssets: '0',
      leverageX100: 0,
      side: 'flat',
      eventType: 'Close',
      positionId: 'pos-332400000-2',
    },
    {
      timestamp: 1795490000,
      occurredAt: '2026-11-24T10:00:00Z',
      blockNumber: '332580000',
      signedNotionalAssets: '-29800000000',
      absNotionalAssets: '29800000000',
      marginAssets: '1100000000',
      leverageX100: 2709,
      side: 'short',
      eventType: 'Open',
      positionId: 'pos-332580000-5',
    },
    {
      timestamp: 1795508000,
      occurredAt: '2026-11-24T15:00:00Z',
      blockNumber: '332615000',
      signedNotionalAssets: '0',
      absNotionalAssets: '0',
      marginAssets: '0',
      leverageX100: 0,
      side: 'flat',
      eventType: 'Liquidated',
      positionId: 'pos-332580000-5',
    },
    {
      timestamp: 1795580000,
      occurredAt: '2026-11-25T11:00:00Z',
      blockNumber: '332760000',
      signedNotionalAssets: '45200000000',
      absNotionalAssets: '45200000000',
      marginAssets: '2600000000',
      leverageX100: 1738,
      side: 'long',
      eventType: 'Open',
      positionId: 'pos-332760000-3',
    },
    {
      timestamp: 1795605200,
      occurredAt: '2026-11-25T18:00:00Z',
      blockNumber: '332810000',
      signedNotionalAssets: '0',
      absNotionalAssets: '0',
      marginAssets: '0',
      leverageX100: 0,
      side: 'flat',
      eventType: 'Close',
      positionId: 'pos-332760000-3',
    },
    {
      timestamp: 1795670000,
      occurredAt: '2026-11-26T12:00:00Z',
      blockNumber: '332940000',
      signedNotionalAssets: '-24400000000',
      absNotionalAssets: '24400000000',
      marginAssets: '1500000000',
      leverageX100: 1626,
      side: 'short',
      eventType: 'Open',
      positionId: 'pos-332940000-1',
    },
    {
      timestamp: 1795684400,
      occurredAt: '2026-11-26T16:00:00Z',
      blockNumber: '332970000',
      signedNotionalAssets: '0',
      absNotionalAssets: '0',
      marginAssets: '0',
      leverageX100: 0,
      side: 'flat',
      eventType: 'Close',
      positionId: 'pos-332940000-1',
    },
    {
      timestamp: 1795752600,
      occurredAt: '2026-11-27T04:10:00Z',
      blockNumber: '333090210',
      signedNotionalAssets: '39792320000',
      absNotionalAssets: '39792320000',
      marginAssets: '2800000000',
      leverageX100: 1421,
      side: 'long',
      eventType: 'Open',
      positionId: 'pos-333090210-4',
    },
    {
      timestamp: 1795775400,
      occurredAt: '2026-11-27T10:30:00Z',
      blockNumber: '333122000',
      signedNotionalAssets: '39792320000',
      absNotionalAssets: '39792320000',
      marginAssets: '2800000000',
      leverageX100: 1421,
      side: 'long',
      eventType: 'Live',
      positionId: 'pos-333090210-4',
    },
  ],
  positions: [
    {
      positionId: 'pos-333090210-4',
      market: 'PLXY-PERP',
      status: 'open',
      side: 'long',
      openedAt: '2026-11-27T04:10:00Z',
      closedAt: null,
      durationSeconds: 22800,
      entryPrice: '95120000',
      exitPrice: null,
      currentSize: '42000000000000000000000',
      peakSize: '42000000000000000000000',
      peakNotionalAssets: '39950400000',
      peakMarginAssets: '2800000000',
      entryLeverageX100: 1427,
      maxLeverageX100: 1510,
      currentLeverageX100: 1421,
      realizedPnlAssets: '0',
      unrealizedPnlAssets: '158080000',
      netPnlAssets: '158080000',
      roiBps: 564,
      totalFeesAssets: '15980000',
      totalVpiAssets: '2400000',
      totalKeeperBountyAssets: '0',
      mfePnlAssets: '248500000',
      mfeBps: 56,
      mfePrice: '94530000',
      mfeOccurredAt: '2026-11-27T08:40:00Z',
      maePnlAssets: '-92400000',
      maeBps: -21,
      maePrice: '95340000',
      maeOccurredAt: '2026-11-27T05:25:00Z',
      liquidationPrice: '101420000',
      closestLiquidationBps: 382,
      closestLiquidationAt: '2026-11-27T05:25:00Z',
      currentLiquidationBps: 634,
      liquidatable: false,
      fillCount: 1,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: '0x1111111111111111111111111111111111111111111111111111111111111111',
      closeTxHash: null,
      openOrderId: '512',
    },
    {
      positionId: 'pos-332760000-3',
      market: 'PLXY-PERP',
      status: 'closed',
      side: 'long',
      openedAt: '2026-11-25T11:00:00Z',
      closedAt: '2026-11-25T18:00:00Z',
      durationSeconds: 25200,
      entryPrice: '95400000',
      exitPrice: '94150000',
      currentSize: '0',
      peakSize: '47500000000000000000000',
      peakNotionalAssets: '45200000000',
      peakMarginAssets: '2600000000',
      entryLeverageX100: 1520,
      maxLeverageX100: 1850,
      currentLeverageX100: 0,
      realizedPnlAssets: '562000000',
      unrealizedPnlAssets: '0',
      netPnlAssets: '562000000',
      roiBps: 2161,
      totalFeesAssets: '36100000',
      totalVpiAssets: '4200000',
      totalKeeperBountyAssets: '0',
      mfePnlAssets: '718000000',
      mfeBps: 145,
      mfePrice: '93880000',
      mfeOccurredAt: '2026-11-25T16:15:00Z',
      maePnlAssets: '-148000000',
      maeBps: -31,
      maePrice: '95720000',
      maeOccurredAt: '2026-11-25T12:10:00Z',
      liquidationPrice: '100850000',
      closestLiquidationBps: 492,
      closestLiquidationAt: '2026-11-25T12:10:00Z',
      currentLiquidationBps: null,
      liquidatable: false,
      fillCount: 4,
      scaleInCount: 1,
      partialCloseCount: 1,
      marginAddCount: 1,
      openTxHash: '0x2222222222222222222222222222222222222222222222222222222222222222',
      closeTxHash: '0x3333333333333333333333333333333333333333333333333333333333333333',
      openOrderId: '478',
    },
    {
      positionId: 'pos-332940000-1',
      market: 'PLXY-PERP',
      status: 'closed',
      side: 'short',
      openedAt: '2026-11-26T12:00:00Z',
      closedAt: '2026-11-26T16:00:00Z',
      durationSeconds: 14400,
      entryPrice: '94600000',
      exitPrice: '95520000',
      currentSize: '0',
      peakSize: '25800000000000000000000',
      peakNotionalAssets: '24400000000',
      peakMarginAssets: '1500000000',
      entryLeverageX100: 1626,
      maxLeverageX100: 1710,
      currentLeverageX100: 0,
      realizedPnlAssets: '225000000',
      unrealizedPnlAssets: '0',
      netPnlAssets: '225000000',
      roiBps: 1500,
      totalFeesAssets: '19500000',
      totalVpiAssets: '-1900000',
      totalKeeperBountyAssets: '0',
      mfePnlAssets: '310000000',
      mfeBps: 114,
      mfePrice: '95800000',
      mfeOccurredAt: '2026-11-26T15:10:00Z',
      maePnlAssets: '-82000000',
      maeBps: -30,
      maePrice: '94280000',
      maeOccurredAt: '2026-11-26T12:55:00Z',
      liquidationPrice: '89050000',
      closestLiquidationBps: 142,
      closestLiquidationAt: '2026-11-26T12:55:00Z',
      currentLiquidationBps: null,
      liquidatable: false,
      fillCount: 2,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: '0x4444444444444444444444444444444444444444444444444444444444444444',
      closeTxHash: '0x5555555555555555555555555555555555555555555555555555555555555555',
      openOrderId: '495',
    },
    {
      positionId: 'pos-332580000-5',
      market: 'PLXY-PERP',
      status: 'liquidated',
      side: 'short',
      openedAt: '2026-11-24T10:00:00Z',
      closedAt: '2026-11-24T15:00:00Z',
      durationSeconds: 18000,
      entryPrice: '94900000',
      exitPrice: '91650000',
      currentSize: '0',
      peakSize: '31400000000000000000000',
      peakNotionalAssets: '29800000000',
      peakMarginAssets: '1100000000',
      entryLeverageX100: 2709,
      maxLeverageX100: 3420,
      currentLeverageX100: 0,
      realizedPnlAssets: '-410000000',
      unrealizedPnlAssets: '0',
      netPnlAssets: '-410000000',
      roiBps: -3727,
      totalFeesAssets: '11920000',
      totalVpiAssets: '1500000',
      totalKeeperBountyAssets: '14900000',
      mfePnlAssets: '68000000',
      mfeBps: 21,
      mfePrice: '95120000',
      mfeOccurredAt: '2026-11-24T10:45:00Z',
      maePnlAssets: '-1020000000',
      maeBps: -309,
      maePrice: '91650000',
      maeOccurredAt: '2026-11-24T15:00:00Z',
      liquidationPrice: '91650000',
      closestLiquidationBps: 0,
      closestLiquidationAt: '2026-11-24T15:00:00Z',
      currentLiquidationBps: null,
      liquidatable: false,
      fillCount: 2,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: '0x6666666666666666666666666666666666666666666666666666666666666666',
      closeTxHash: '0x7777777777777777777777777777777777777777777777777777777777777777',
      openOrderId: '441',
    },
  ],
}

const DEMO_CLOSED_LIFECYCLE: PositionDetailResponse = {
  network: DEMO_EXPOSURE.network,
  account: DEMO_ACCOUNT,
  observedAt: '2026-11-27T10:30:00Z',
  identity: { discordUsername: 'macro_fox' },
  currentMarkPrice: '94743619',
  markObservedAt: '2026-11-27T10:29:48Z',
  maintenanceMarginBps: 10,
  candleIntervalSeconds: 300,
  position: {
    ...DEMO_EXPOSURE.positions[1],
    captureRatioBps: 7827,
    remainingMarginAssets: '0',
    entryCostAssets: '45200000000',
  },
  priceSeries: [
    { timestamp: 1795580000, occurredAt: '2026-11-25T11:00:00Z', rawPrice: '95480000', rawHigh: '95560000', rawLow: '95390000', unrealizedPnlAssets: '0', positionSize: '27500000000000000000000', leverageX100: 1520, liquidationPrice: '101400000', distanceToLiquidationBps: 566 },
    { timestamp: 1795584200, occurredAt: '2026-11-25T12:10:00Z', rawPrice: '95720000', rawHigh: '95780000', rawLow: '95510000', unrealizedPnlAssets: '-148000000', positionSize: '27500000000000000000000', leverageX100: 1680, liquidationPrice: '101400000', distanceToLiquidationBps: 492 },
    { timestamp: 1795587200, occurredAt: '2026-11-25T13:00:00Z', rawPrice: '95280000', rawHigh: '95420000', rawLow: '95180000', unrealizedPnlAssets: '55000000', positionSize: '47500000000000000000000', leverageX100: 1850, liquidationPrice: '100450000', distanceToLiquidationBps: 494 },
    { timestamp: 1795590800, occurredAt: '2026-11-25T14:00:00Z', rawPrice: '94920000', rawHigh: '95150000', rawLow: '94800000', unrealizedPnlAssets: '228000000', positionSize: '47500000000000000000000', leverageX100: 1610, liquidationPrice: '100850000', distanceToLiquidationBps: 564 },
    { timestamp: 1795594400, occurredAt: '2026-11-25T15:00:00Z', rawPrice: '94350000', rawHigh: '94600000', rawLow: '94220000', unrealizedPnlAssets: '498000000', positionSize: '25000000000000000000000', leverageX100: 1580, liquidationPrice: '100850000', distanceToLiquidationBps: 615 },
    { timestamp: 1795598900, occurredAt: '2026-11-25T16:15:00Z', rawPrice: '93880000', rawHigh: '94180000', rawLow: '93820000', unrealizedPnlAssets: '718000000', positionSize: '25000000000000000000000', leverageX100: 1540, liquidationPrice: '100850000', distanceToLiquidationBps: 656 },
    { timestamp: 1795601600, occurredAt: '2026-11-25T17:00:00Z', rawPrice: '94080000', rawHigh: '94220000', rawLow: '93950000', unrealizedPnlAssets: '612000000', positionSize: '25000000000000000000000', leverageX100: 1560, liquidationPrice: '100850000', distanceToLiquidationBps: 639 },
    { timestamp: 1795605200, occurredAt: '2026-11-25T18:00:00Z', rawPrice: '94150000', rawHigh: '94240000', rawLow: '94020000', unrealizedPnlAssets: '562000000', positionSize: '0', leverageX100: 0, liquidationPrice: '100850000', distanceToLiquidationBps: 632 },
  ],
  events: [
    {
      id: '0x2222222222222222222222222222222222222222222222222222222222222222:3',
      action: 'Open',
      activityType: 'Open',
      orderId: '478',
      txHash: '0x2222222222222222222222222222222222222222222222222222222222222222',
      blockNumber: '332760000',
      timestamp: 1795580000,
      occurredAt: '2026-11-25T11:00:00Z',
      price: '95480000',
      sizeDelta: '27500000000000000000000',
      resultingSize: '27500000000000000000000',
      resultingEntryPrice: '95480000',
      marginDeltaAssets: '1720000000',
      resultingMarginAssets: '1720000000',
      resultingNotionalAssets: '26257000000',
      resultingLeverageX100: 1526,
      resultingLiquidationPrice: '101400000',
      pnlAssets: null,
      feeAssets: '10500000',
      vpiAssets: '1800000',
      keeperBountyAssets: null,
      orderProtections: null,
    },
    {
      id: '0x2222222222222222222222222222222222222222222222222222222222222223:6',
      action: 'Scale-in',
      activityType: 'Open',
      orderId: '481',
      txHash: '0x2222222222222222222222222222222222222222222222222222222222222223',
      blockNumber: '332774000',
      timestamp: 1795587200,
      occurredAt: '2026-11-25T13:00:00Z',
      price: '95280000',
      sizeDelta: '20000000000000000000000',
      resultingSize: '47500000000000000000000',
      resultingEntryPrice: '95400000',
      marginDeltaAssets: '730000000',
      resultingMarginAssets: '2450000000',
      resultingNotionalAssets: '45258000000',
      resultingLeverageX100: 1847,
      resultingLiquidationPrice: '100450000',
      pnlAssets: null,
      feeAssets: '7620000',
      vpiAssets: '2400000',
      keeperBountyAssets: null,
      orderProtections: null,
    },
    {
      id: '0x2222222222222222222222222222222222222222222222222222222222222224:2',
      action: 'Add margin',
      activityType: 'Add margin',
      orderId: null,
      txHash: '0x2222222222222222222222222222222222222222222222222222222222222224',
      blockNumber: '332781000',
      timestamp: 1795590800,
      occurredAt: '2026-11-25T14:00:00Z',
      price: null,
      sizeDelta: '0',
      resultingSize: '47500000000000000000000',
      resultingEntryPrice: '95400000',
      marginDeltaAssets: '350000000',
      resultingMarginAssets: '2800000000',
      resultingNotionalAssets: '45258000000',
      resultingLeverageX100: 1616,
      resultingLiquidationPrice: '100850000',
      pnlAssets: null,
      feeAssets: null,
      vpiAssets: null,
      keeperBountyAssets: null,
      orderProtections: null,
    },
    {
      id: '0x2222222222222222222222222222222222222222222222222222222222222225:5',
      action: 'Partial close',
      activityType: 'Close',
      orderId: '485',
      txHash: '0x2222222222222222222222222222222222222222222222222222222222222225',
      blockNumber: '332792000',
      timestamp: 1795594400,
      occurredAt: '2026-11-25T15:00:00Z',
      price: '94350000',
      sizeDelta: '-22500000000000000000000',
      resultingSize: '25000000000000000000000',
      resultingEntryPrice: '95400000',
      marginDeltaAssets: '-1326000000',
      resultingMarginAssets: '1474000000',
      resultingNotionalAssets: '23587500000',
      resultingLeverageX100: 1600,
      resultingLiquidationPrice: '100850000',
      pnlAssets: '242000000',
      feeAssets: '8490000',
      vpiAssets: '0',
      keeperBountyAssets: null,
      orderProtections: null,
    },
    {
      id: '0x3333333333333333333333333333333333333333333333333333333333333333:8',
      action: 'Close',
      activityType: 'Close',
      orderId: '490',
      txHash: '0x3333333333333333333333333333333333333333333333333333333333333333',
      blockNumber: '332810000',
      timestamp: 1795605200,
      occurredAt: '2026-11-25T18:00:00Z',
      price: '94150000',
      sizeDelta: '-25000000000000000000000',
      resultingSize: '0',
      resultingEntryPrice: '95400000',
      marginDeltaAssets: '-1474000000',
      resultingMarginAssets: '0',
      resultingNotionalAssets: '0',
      resultingLeverageX100: 0,
      resultingLiquidationPrice: null,
      pnlAssets: '320000000',
      feeAssets: '9490000',
      vpiAssets: '0',
      keeperBountyAssets: null,
      orderProtections: null,
    },
  ],
  protections: [
    {
      protectionId: '104',
      blockNumber: '332760020',
      logIndex: 4,
      txHash: '0x8888888888888888888888888888888888888888888888888888888888888888',
      eventName: 'ProtectionCreated',
      eventData: {},
      snapshot: { kind: 'take_profit', triggerPrice: '93950000' },
    },
    {
      protectionId: '105',
      blockNumber: '332760020',
      logIndex: 7,
      txHash: '0x8888888888888888888888888888888888888888888888888888888888888888',
      eventName: 'ProtectionCreated',
      eventData: {},
      snapshot: { kind: 'stop_loss', triggerPrice: '96200000' },
    },
  ],
}

function replayPosition() {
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

const DEMO_REPLAY = replayPosition()

function WalletExposureStoryHost({ data }: { data: WalletExposureResponse }) {
  return (
    <MemoryRouter>
      <div className="min-h-screen bg-[#14080e] p-6 text-[#f5efe6] sm:p-10">
        <div className="mx-auto max-w-6xl">
          <WalletExposureSection
            address={data.account}
            data={data}
            isLoading={false}
            isError={false}
            awaitingDeploy={false}
            releaseVersion="v2.0.0"
            onRetry={() => undefined}
          />
        </div>
      </div>
    </MemoryRouter>
  )
}

function PositionLifecycleStoryHost({ data }: { data: PositionDetailResponse }) {
  const queryClient = useMemo(() => {
    const client = new QueryClient({
      defaultOptions: {
        queries: {
          enabled: false,
          retry: false,
          refetchInterval: false,
          staleTime: Infinity,
        },
      },
    })
    client.setQueryData(['insights', 'status'], {
      chainId: data.network.chainId,
      network: data.network,
      blockNumber: '333122000',
      observedAt: data.observedAt,
    })
    client.setQueryData(
      ['insights', 'wallets', data.account.toLowerCase(), 'positions', data.position.positionId],
      data,
    )
    return client
  }, [data])

  return (
    <QueryClientProvider client={queryClient}>
      <MemoryRouter initialEntries={[`/wallets/${data.account}/positions/${data.position.positionId}`]}>
        <div className="min-h-screen bg-[#14080e] p-6 text-[#f5efe6] sm:p-10">
          <div className="mx-auto max-w-6xl">
            <Routes>
              <Route path="/wallets/:address/positions/:positionId" element={<PositionLifecyclePage />} />
            </Routes>
          </div>
        </div>
      </MemoryRouter>
    </QueryClientProvider>
  )
}

const meta: Meta = {
  title: 'Insights/Market Exposure & Position Lifecycle',
  parameters: {
    layout: 'fullscreen',
  },
}

export default meta

type Story = StoryObj

export const CurrencyPnlReplay: Story = {
  name: 'P&L by currency',
  render: () => (
    <MemoryRouter>
      <div className="min-h-screen bg-app-bg p-3 text-content-primary sm:p-6">
        <div className="mx-auto max-w-6xl">
          <PositionAttributionSection data={DEMO_REPLAY} />
        </div>
      </div>
    </MemoryRouter>
  ),
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await expect(canvas.getByText('+101.00 USDG')).toBeVisible()
    await expect(canvas.getByRole('slider', { name: 'Replay currency contributions' })).toHaveAttribute('max', '60')
    await expect(canvas.queryByRole('button', { name: /share/i })).toBeNull()
    await userEvent.click(canvas.getByRole('button', { name: 'Previous snapshot' }))
    await expect(canvas.getByText('Market snapshot')).toBeVisible()
    await userEvent.click(canvas.getByRole('button', { name: 'Latest' }))
    await expect(canvas.getByText('+101.00 USDG')).toBeVisible()
  },
}

export const CurrencyPnlInContext: Story = {
  name: 'P&L by currency · full position',
  render: () => <PositionLifecycleStoryHost data={DEMO_REPLAY} />,
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement)
    await expect(canvas.getByRole('link', { name: /Explain P&L/ })).toHaveAttribute('href', '#currency-pnl')
    await expect(canvas.getByRole('heading', { name: 'P&L by currency' })).toHaveAttribute('id', 'currency-pnl')
    await expect(canvas.getByText('+101.00 USDG')).toBeVisible()
  },
}

export const WalletExposureSummary: Story = {
  render: () => <WalletExposureStoryHost data={DEMO_EXPOSURE} />,
}

export const ClosedMultiFillPositionLifecycle: Story = {
  render: () => <PositionLifecycleStoryHost data={DEMO_CLOSED_LIFECYCLE} />,
}
