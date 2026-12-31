import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter, Route, Routes } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import {
  InsightsApiError,
  classifyLiquidationBuffer,
  describeDirectionalBias,
  formatDurationCompact,
  formatLeverageX100,
  rawToDisplayPrice,
  type PositionDetailResponse,
  type WalletExposureResponse,
} from '../api'
import { LanguageSelector } from '../i18n/LanguageSelector'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { WalletExposureSection } from '../components/WalletExposureSection'
import { examplePosition } from '../test/positionAttribution'
import { resolvePerpsChain } from '../utils/chain'
import { PositionLifecyclePage } from './PositionLifecyclePage'

const protocolContext = vi.hoisted(() => vi.fn())
const positionDetailQuery = vi.hoisted(() => vi.fn())

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../api', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api')>()),
  useWalletPositionDetail: positionDetailQuery,
}))

const testAccount = `0x${'b'.repeat(40)}`

const sampleExposure: WalletExposureResponse = {
  network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
  account: testAccount,
  observedAt: '2026-11-27T10:00:00Z',
  currentMarkPrice: '94740000',
  markObservedAt: '2026-11-27T09:59:45Z',
  maintenanceMarginBps: 10,
  activeExposure: {
    positionId: 'pos-332900100-4',
    market: 'PLXY-PERP',
    side: 'long',
    size: '25000000000000000000000',
    notionalAssets: '23685000000',
    marginAssets: '1650000000',
    entryPrice: '95100000',
    markPrice: '94740000',
    liquidationPrice: '101400000',
    distanceToLiquidationBps: 632,
    closestLiquidationBps: 410,
    effectiveLeverageX100: 1435,
    unrealizedPnlAssets: '90000000',
    marginUtilizationBps: 4200,
    liquidatable: false,
    openedAt: '2026-11-27T06:00:00Z',
    durationSeconds: 14400,
    mfePnlAssets: '145000000',
    maePnlAssets: '-55000000',
  },
  summary: {
    totalPositions: 2,
    openPositions: 1,
    closedPositions: 1,
    liquidatedPositions: 0,
    winCount: 1,
    lossCount: 0,
    winRateBps: 10000,
    longPositions: 1,
    shortPositions: 1,
    longNotionalAssets: '24000000000',
    shortNotionalAssets: '12000000000',
    longNotionalShareBps: 6667,
    shortNotionalShareBps: 3333,
    longRealizedPnlAssets: '0',
    shortRealizedPnlAssets: '320000000',
    longHoldSeconds: 14400,
    shortHoldSeconds: 21600,
    avgEntryLeverageX100: 1450,
    maxLeverageX100: 1850,
    currentLeverageX100: 1435,
    avgHoldSeconds: 18000,
    medianHoldSeconds: 21600,
    avgNotionalAssets: '18000000000',
    peakNotionalAssets: '24000000000',
    avgMfeAssets: '280000000',
    avgMaeAssets: '-80000000',
    tightestLiquidationBps: 185,
  },
  exposureTimeline: [
    {
      timestamp: 1795650000,
      occurredAt: '2026-11-26T08:00:00Z',
      blockNumber: '332800000',
      signedNotionalAssets: '-12000000000',
      absNotionalAssets: '12000000000',
      marginAssets: '800000000',
      leverageX100: 1500,
      side: 'short',
      eventType: 'Open',
      positionId: 'pos-332800000-2',
    },
    {
      timestamp: 1795671600,
      occurredAt: '2026-11-26T14:00:00Z',
      blockNumber: '332850000',
      signedNotionalAssets: '0',
      absNotionalAssets: '0',
      marginAssets: '0',
      leverageX100: 0,
      side: 'flat',
      eventType: 'Close',
      positionId: 'pos-332800000-2',
    },
    {
      timestamp: 1795759200,
      occurredAt: '2026-11-27T06:00:00Z',
      blockNumber: '332900100',
      signedNotionalAssets: '23685000000',
      absNotionalAssets: '23685000000',
      marginAssets: '1650000000',
      leverageX100: 1435,
      side: 'long',
      eventType: 'Open',
      positionId: 'pos-332900100-4',
    },
  ],
  positions: [
    {
      positionId: 'pos-332900100-4',
      market: 'PLXY-PERP',
      status: 'open',
      side: 'long',
      openedAt: '2026-11-27T06:00:00Z',
      closedAt: null,
      durationSeconds: 14400,
      entryPrice: '95100000',
      exitPrice: null,
      currentSize: '25000000000000000000000',
      peakSize: '25000000000000000000000',
      peakNotionalAssets: '23775000000',
      peakMarginAssets: '1650000000',
      entryLeverageX100: 1440,
      maxLeverageX100: 1480,
      currentLeverageX100: 1435,
      realizedPnlAssets: '0',
      unrealizedPnlAssets: '90000000',
      netPnlAssets: '90000000',
      roiBps: 545,
      totalFeesAssets: '9510000',
      totalVpiAssets: '1200000',
      totalKeeperBountyAssets: '0',
      mfePnlAssets: '145000000',
      mfeBps: 55,
      mfePrice: '94520000',
      mfeOccurredAt: '2026-11-27T08:15:00Z',
      maePnlAssets: '-55000000',
      maeBps: -21,
      maePrice: '95320000',
      maeOccurredAt: '2026-11-27T06:45:00Z',
      liquidationPrice: '101400000',
      closestLiquidationBps: 410,
      closestLiquidationAt: '2026-11-27T06:45:00Z',
      currentLiquidationBps: 632,
      liquidatable: false,
      fillCount: 1,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: `0x${'1'.repeat(64)}`,
      closeTxHash: null,
      openOrderId: '402',
    },
    {
      positionId: 'pos-332800000-2',
      market: 'PLXY-PERP',
      status: 'closed',
      side: 'short',
      openedAt: '2026-11-26T08:00:00Z',
      closedAt: '2026-11-26T14:00:00Z',
      durationSeconds: 21600,
      entryPrice: '94200000',
      exitPrice: '96700000',
      currentSize: '0',
      peakSize: '12800000000000000000000',
      peakNotionalAssets: '12057600000',
      peakMarginAssets: '800000000',
      entryLeverageX100: 1507,
      maxLeverageX100: 1850,
      currentLeverageX100: 0,
      realizedPnlAssets: '320000000',
      unrealizedPnlAssets: '0',
      netPnlAssets: '320000000',
      roiBps: 4000,
      totalFeesAssets: '9600000',
      totalVpiAssets: '-800000',
      totalKeeperBountyAssets: '0',
      mfePnlAssets: '415000000',
      mfeBps: 306,
      mfePrice: '97440000',
      mfeOccurredAt: '2026-11-26T12:30:00Z',
      maePnlAssets: '-105000000',
      maeBps: -77,
      maePrice: '93380000',
      maeOccurredAt: '2026-11-26T09:15:00Z',
      liquidationPrice: '88400000',
      closestLiquidationBps: 185,
      closestLiquidationAt: '2026-11-26T09:15:00Z',
      currentLiquidationBps: null,
      liquidatable: false,
      fillCount: 2,
      scaleInCount: 0,
      partialCloseCount: 0,
      marginAddCount: 0,
      openTxHash: `0x${'2'.repeat(64)}`,
      closeTxHash: `0x${'3'.repeat(64)}`,
      openOrderId: '389',
    },
  ],
}

const sampleDetail: PositionDetailResponse = {
  network: sampleExposure.network,
  account: testAccount,
  observedAt: '2026-11-27T10:00:00Z',
  identity: { discordUsername: 'macro_fox' },
  currentMarkPrice: '94740000',
  markObservedAt: '2026-11-27T09:59:45Z',
  maintenanceMarginBps: 10,
  candleIntervalSeconds: 300,
  position: {
    ...sampleExposure.positions[1],
    captureRatioBps: 7710,
    remainingMarginAssets: '0',
    entryCostAssets: '12057600000',
  },
  priceSeries: [
    {
      timestamp: 1795650000,
      occurredAt: '2026-11-26T08:00:00Z',
      rawPrice: '94200000',
      rawHigh: '94300000',
      rawLow: '94100000',
      unrealizedPnlAssets: '0',
      positionSize: '12800000000000000000000',
      leverageX100: 1507,
      liquidationPrice: '88400000',
      distanceToLiquidationBps: 548,
    },
    {
      timestamp: 1795654500,
      occurredAt: '2026-11-26T09:15:00Z',
      rawPrice: '93380000',
      rawHigh: '93800000',
      rawLow: '93380000',
      unrealizedPnlAssets: '-105000000',
      positionSize: '12800000000000000000000',
      leverageX100: 1850,
      liquidationPrice: '88400000',
      distanceToLiquidationBps: 185,
    },
    {
      timestamp: 1795666200,
      occurredAt: '2026-11-26T12:30:00Z',
      rawPrice: '97440000',
      rawHigh: '97440000',
      rawLow: '96900000',
      unrealizedPnlAssets: '415000000',
      positionSize: '12800000000000000000000',
      leverageX100: 1490,
      liquidationPrice: '88400000',
      distanceToLiquidationBps: 880,
    },
    {
      timestamp: 1795671600,
      occurredAt: '2026-11-26T14:00:00Z',
      rawPrice: '96700000',
      rawHigh: '96800000',
      rawLow: '96500000',
      unrealizedPnlAssets: '320000000',
      positionSize: '0',
      leverageX100: 0,
      liquidationPrice: '88400000',
      distanceToLiquidationBps: 800,
    },
  ],
  events: [
    {
      id: `0x${'2'.repeat(64)}:2`,
      action: 'Open',
      activityType: 'Open',
      orderId: '389',
      txHash: `0x${'2'.repeat(64)}`,
      blockNumber: '332800000',
      timestamp: 1795650000,
      occurredAt: '2026-11-26T08:00:00Z',
      price: '94200000',
      sizeDelta: '12800000000000000000000',
      resultingSize: '12800000000000000000000',
      resultingEntryPrice: '94200000',
      marginDeltaAssets: '800000000',
      resultingMarginAssets: '800000000',
      resultingNotionalAssets: '12057600000',
      resultingLeverageX100: 1507,
      resultingLiquidationPrice: '88400000',
      pnlAssets: null,
      feeAssets: '4820000',
      vpiAssets: '-800000',
      keeperBountyAssets: null,
      orderProtections: null,
    },
    {
      id: `0x${'3'.repeat(64)}:4`,
      action: 'Close',
      activityType: 'Close',
      orderId: '395',
      txHash: `0x${'3'.repeat(64)}`,
      blockNumber: '332850000',
      timestamp: 1795671600,
      occurredAt: '2026-11-26T14:00:00Z',
      price: '96700000',
      sizeDelta: '-12800000000000000000000',
      resultingSize: '0',
      resultingEntryPrice: '94200000',
      marginDeltaAssets: '-800000000',
      resultingMarginAssets: '0',
      resultingNotionalAssets: '0',
      resultingLeverageX100: 0,
      resultingLiquidationPrice: null,
      pnlAssets: '320000000',
      feeAssets: '4780000',
      vpiAssets: '0',
      keeperBountyAssets: null,
      orderProtections: null,
    },
  ],
  protections: [
    {
      protectionId: '77',
      blockNumber: '332800040',
      logIndex: 5,
      txHash: `0x${'4'.repeat(64)}`,
      eventName: 'ProtectionCreated',
      eventData: {},
      snapshot: { kind: 'take_profit', triggerPrice: '97500000' },
    },
  ],
}

beforeEach(() => {
  protocolContext.mockReturnValue({
    chainId: 421614,
    chain: resolvePerpsChain(421614),
    releaseVersion: 'v2.0.0',
    blockNumber: '332900500',
    observedAt: '2026-11-27T10:00:00Z',
  })
  positionDetailQuery.mockReturnValue({
    data: sampleDetail,
    isLoading: false,
    isError: false,
    error: null,
    refetch: vi.fn(),
  })
})

describe('position exposure helpers', () => {
  it('formats leverage, durations, display prices, liquidation buffers, and bias', () => {
    expect(formatLeverageX100(1436)).toBe('14.4×')
    expect(formatLeverageX100(525)).toBe('5.25×')
    expect(formatLeverageX100(0)).toBe('—')
    expect(formatDurationCompact(45)).toBe('45s')
    expect(formatDurationCompact(14400)).toBe('4h')
    expect(formatDurationCompact(93600)).toBe('1d 2h')
    expect(rawToDisplayPrice('94740000')).toBeCloseTo(1.0526, 4)
    expect(classifyLiquidationBuffer(40)).toMatchObject({ tone: 'negative', label: 'Critical' })
    expect(classifyLiquidationBuffer(185)).toMatchObject({ tone: 'warning', label: 'Tight' })
    expect(classifyLiquidationBuffer(632)).toMatchObject({ tone: 'positive', label: 'Safe' })
    expect(describeDirectionalBias(6667)).toMatchObject({ label: 'Long biased', tone: 'positive' })
    expect(describeDirectionalBias(3000)).toMatchObject({ label: 'Short biased', tone: 'negative' })
    expect(describeDirectionalBias(5000)).toMatchObject({ label: 'Balanced', tone: 'neutral' })
  })
})

describe('WalletExposureSection', () => {
  it('renders directional bias, leverage profile, excursion metrics, chart toggle, and position drill-down links', () => {
    const { container } = render(
      <MemoryRouter>
        <WalletExposureSection
          address={testAccount}
          data={sampleExposure}
          isLoading={false}
          isError={false}
          awaitingDeploy={false}
          releaseVersion="v2.0.0"
          onRetry={vi.fn()}
        />
      </MemoryRouter>,
    )

    expect(screen.getByText('67% Long')).toBeInTheDocument()
    expect(screen.getByText('14.5× avg')).toBeInTheDocument()
    expect(screen.getAllByText('1.85%').length).toBeGreaterThanOrEqual(2)
    expect(screen.getByText('Long vs Short Directional Split')).toBeInTheDocument()
    expect(container.textContent).not.toContain('$')

    // Switch chart from Net Exposure to Leverage
    fireEvent.click(screen.getByRole('button', { name: 'Leverage (×)' }))
    const exposure = screen.getByRole('slider', { name: /Wallet effective leverage over time/i })
    fireEvent.keyDown(exposure, { key: 'Home' })
    expect(exposure.getAttribute('aria-valuetext')).toContain('short')
    expect(exposure.querySelector('path[stroke]')).toHaveAttribute('stroke', 'var(--color-chart-accent)')
    expect(screen.getByText('Leverage').nextElementSibling).toHaveClass('text-chart-accent')
    exposure.getBoundingClientRect = () => new DOMRect(30, 0, 360, 236)
    fireEvent.pointerDown(exposure, { pointerType: 'touch', clientX: 100 })
    expect(exposure.getAttribute('aria-valuetext')).toContain('flat, notional 0.00 USDG, leverage 0×')
    fireEvent.keyDown(exposure, { key: 'End' })
    expect(exposure.getAttribute('aria-valuetext')).toContain('long')

    // Filter positions table to Short only
    const table = screen.getByRole('table', { name: /Reconstructed Trading Account position lifecycles/i })
    expect(within(table).getByRole('columnheader', { name: 'Directional PnL' })).toBeInTheDocument()
    expect(screen.getByText(/ROI on peak margin exclude fees/)).toBeInTheDocument()
    expect(within(table).getAllByRole('link', { name: /Lifecycle →/i })).toHaveLength(2)
    fireEvent.click(screen.getByRole('button', { name: 'Short' }))
    expect(within(table).getAllByRole('link', { name: /Lifecycle →/i })).toHaveLength(1)
  })
})

describe('PositionLifecyclePage', () => {
  function show(path = `/wallets/${testAccount}/positions/pos-332800000-2`) {
    return render(
      <MemoryRouter initialEntries={[path]}>
        <Routes>
          <Route path="/wallets/:address/positions/:positionId" element={<PositionLifecyclePage />} />
        </Routes>
      </MemoryRouter>,
    )
  }

  it('keeps the replay frame, chart mode, asset and oracle link when changing language', async () => {
    const data = examplePosition()
    const snapshot = structuredClone(data)
    positionDetailQuery.mockReturnValue({ data })
    render(
      <MemoryRouter initialEntries={[`/wallets/${data.account}/positions/${data.position.positionId}`]}>
        <LocaleProvider initial="en">
          <LanguageSelector />
          <Routes>
            <Route path="/wallets/:address/positions/:positionId" element={<PositionLifecyclePage />} />
          </Routes>
        </LocaleProvider>
      </MemoryRouter>,
    )

    fireEvent.click(screen.getByRole('button', { name: 'Unrealized PnL' }))
    fireEvent.click(screen.getByRole('button', { name: 'Previous snapshot' }))
    const slider = screen.getByRole('slider', { name: 'Replay currency contributions' })
    const link = screen.getByRole('link', { name: /Oracle #1901/ })
    expect(slider).toHaveAttribute('aria-valuetext', expect.stringContaining('+39.75 USDG'))
    const chart = screen.getByRole('slider', { name: 'Position pnl trajectory chart' })
    fireEvent.keyDown(chart, { key: 'Home' })
    const marker = chart.getAttribute('aria-valuenow')
    const language = screen.getByRole('combobox')
    fireEvent.change(language, { target: { value: 'de-DE' } })

    expect(await screen.findByRole('button', { name: 'Unrealisierte GuV', pressed: true })).toBeVisible()
    expect(chart).toHaveAccessibleName('Positionsdiagramm für GuV')
    expect(chart).toHaveAttribute('aria-valuenow', marker)
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringContaining('Markpreis'))
    expect(slider).toHaveAccessibleName('Währungsbeiträge wiedergeben')
    expect(slider).toHaveAttribute('aria-valuetext', expect.stringContaining('+39,75 USDG'))
    expect(link).toHaveAttribute('href', '/oracle/updates/1901')
    expect(link).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /GuV erläutern/ })).toHaveAttribute('href', '#currency-pnl')
    expect(screen.getByRole('button', { name: 'Karte teilen' })).toBeVisible()
    expect(document.body).toHaveTextContent('+115,00 USDG')
    expect(positionDetailQuery).toHaveBeenLastCalledWith(data.account, data.position.positionId)
    expect(data).toEqual(snapshot)

    fireEvent.change(language, { target: { value: 'en' } })
    expect(slider).toHaveAttribute('aria-valuetext', expect.stringContaining('+39.75 USDG'))
    expect(chart).toHaveAccessibleName('Position pnl trajectory chart')
  })

  it('keeps the release asset across headers, events and charts without enabling USDG-only attribution', async () => {
    const data = examplePosition()
    data.network.settlementAssetSymbol = 'mock USDC'
    positionDetailQuery.mockReturnValue({ data })
    render(
      <MemoryRouter initialEntries={[`/wallets/${data.account}/positions/${data.position.positionId}`]}>
        <LocaleProvider initial="de-DE">
          <Routes>
            <Route path="/wallets/:address/positions/:positionId" element={<PositionLifecyclePage />} />
          </Routes>
        </LocaleProvider>
      </MemoryRouter>,
    )
    fireEvent.click(await screen.findByRole('button', { name: 'Unrealisierte GuV' }))
    const chart = screen.getByRole('slider', { name: 'Positionsdiagramm für GuV' })
    expect(chart).toHaveAttribute('aria-valuetext', expect.stringContaining('+115,00 mock USDC'))
    expect(screen.getAllByText('+115,00 mock USDC').length).toBeGreaterThanOrEqual(2)
    expect(document.body).not.toHaveTextContent('USDG')
    expect(screen.queryByRole('slider', { name: 'Währungsbeiträge wiedergeben' })).toBeNull()
  })

  it('replays per-currency moves and links to the selected oracle without a separate share card', () => {
    const data = examplePosition()
    positionDetailQuery.mockReturnValue({ data })
    show(`/wallets/${testAccount}/positions/pos-100-2`)
    const slider = screen.getByRole('slider', { name: 'Replay currency contributions' })
    expect(screen.getByRole('link', { name: /Explain P&L/ })).toHaveAttribute('href', '#currency-pnl')
    expect(screen.getByText('VPI').parentElement).toHaveTextContent('Charge −4.00 USDG')
    expect(screen.getByText('+124.50 USDG')).toBeInTheDocument()
    expect(screen.getByText('+101.00 USDG')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Previous snapshot' }))
    expect(screen.getByText('+39.75 USDG')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Oracle #1901/ })).toHaveAttribute('href', '/oracle/updates/1901')
    expect(screen.queryByRole('button', { name: 'Share breakdown' })).not.toBeInTheDocument()
    fireEvent.change(slider, { target: { value: '0' } })
    expect(screen.getByText('−10.25 USDG')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: 'Latest' }))
    expect(screen.queryByRole('checkbox', { name: 'Exact amounts' })).not.toBeInTheDocument()
    expect(screen.getByText('+101.00 USDG')).toBeInTheDocument()
    expect(slider).toHaveAttribute('aria-valuetext', expect.stringContaining('+101.00 USDG'))
    expect(screen.queryByRole('button', { name: 'Share breakdown' })).not.toBeInTheDocument()
    expect(screen.getAllByRole('button', { name: 'Share card' })).toHaveLength(1)
  })

  it('renders full open-to-close trajectory, MFE/MAE anatomy, protections, and timeline without $ prefixes', () => {
    const { container } = show()
    expect(screen.getByText(/Breakdown unavailable/)).toBeInTheDocument()

    expect(screen.getByText(/PLXY-PERP/)).toBeInTheDocument()
    expect(screen.getByText(/Captured 77\.10% of peak MFE/)).toBeInTheDocument()
    const performance = screen.getByText('PnL and ROI exclude fees, VPI and settlement adjustments.').parentElement
    expect(performance).toHaveTextContent('Directional realized PnL')
    expect(performance).toHaveTextContent('+320.00 USDG')
    expect(performance).toHaveTextContent('+40.00% ROI on 800.00 USDG peak margin')
    expect(screen.queryByText(/Net PnL/i)).not.toBeInTheDocument()
    expect(screen.getByText('Rebate +0.80 USDG')).toHaveClass('text-positive')
    expect(screen.getByText(/#77 · ProtectionCreated/)).toBeInTheDocument()
    const breadcrumb = screen.getByRole('navigation', { name: 'Breadcrumb' })
    expect(within(breadcrumb).getByRole('link', { name: '@macro_fox' })).toHaveAttribute(
      'href',
      `/wallets/${testAccount}`,
    )
    expect(container.textContent).not.toContain('$')

    // Verify split green/orange gradient in Price & Levels mode (Short: orange above entry, green below)
    const priceSvg = screen.getByRole('slider', { name: /Position price trajectory chart/i })
    expect(screen.getByText('Open / Scale-in')).toBeInTheDocument()
    expect(screen.getByText('Partial / Close')).toBeInTheDocument()
    expect(screen.queryByText(/^(Add margin|Liquidated)$/)).not.toBeInTheDocument()
    const priceStops = Array.from(priceSvg.querySelectorAll('linearGradient stop')).map((s) =>
      s.getAttribute('stop-color'),
    )
    expect(priceStops).toContain('var(--color-brand-orange)')
    expect(priceStops).toContain('var(--color-positive-dark)')

    // Toggle chart modes cleanly
    const eventKeys = /^(Open \/ Scale-in|Partial \/ Close|Add margin|Liquidated)$/
    fireEvent.click(screen.getByRole('button', { name: 'Unrealized PnL' }))
    const pnlSvg = screen.getByRole('slider', { name: /Position pnl trajectory chart/i })
    expect(screen.queryAllByText(eventKeys)).toHaveLength(0)
    fireEvent.keyDown(pnlSvg, { key: 'Home' })
    fireEvent.keyDown(pnlSvg, { key: 'ArrowRight' })
    expect(pnlSvg.getAttribute('aria-valuetext')).toContain('unrealized P&L -105.00 USDG')
    const pnlStops = Array.from(pnlSvg.querySelectorAll('linearGradient stop')).map((s) =>
      s.getAttribute('stop-color'),
    )
    expect(pnlStops[0]).toBe('var(--color-positive-dark)')
    expect(pnlStops[pnlStops.length - 1]).toBe('var(--color-brand-orange)')

    fireEvent.click(screen.getByRole('button', { name: 'Leverage (×)' }))
    const leverage = screen.getByRole('slider', { name: /Position leverage trajectory chart/i })
    expect(screen.queryAllByText(eventKeys)).toHaveLength(0)
    fireEvent.keyDown(leverage, { key: 'Home' })
    expect(screen.getByText('Lev').nextElementSibling).toHaveClass('text-chart-accent')
    expect(leverage.querySelector('path[stroke]')).toHaveAttribute('stroke', 'var(--color-chart-accent)')
    expect(leverage.querySelector('circle')).toHaveAttribute('fill', 'var(--color-chart-accent)')

    const timeline = screen.getByRole('table', { name: /Chronological position lifecycle events/i })
    expect(within(timeline).getByText('Open')).toBeInTheDocument()
    expect(within(timeline).getByText('Close')).toBeInTheDocument()
  })

  it('identifies unrealized PnL on an open position and keeps sub-cent costs separate', () => {
    const position = { ...sampleDetail.position, ...sampleExposure.positions[0], totalVpiAssets: '245' }
    positionDetailQuery.mockReturnValue({
      data: { ...sampleDetail, position, events: [], priceSeries: [], protections: [] },
      isLoading: false,
      isError: false,
    })

    show(`/wallets/${testAccount}/positions/${position.positionId}`)
    const performance = screen.getByText('Directional PnL (incl. unrealized)').parentElement
    expect(performance).toHaveTextContent('+90.00 USDG')
    expect(performance).toHaveTextContent('+5.45% ROI on 1.65K USDG peak margin')
    expect(performance).toHaveTextContent(/PnL and ROI exclude fees/)
    expect(screen.getByText('Net VPI').parentElement).toHaveTextContent('Charge −<0.01 USDG')
  })

  it('labels liquidation estimates and stops the replay before the unverified exit', () => {
    const data = examplePosition()
    data.position.status = 'liquidated'
    data.events[1].activityType = 'Liquidated'
    data.events[1].action = 'Liquidated'
    positionDetailQuery.mockReturnValue({ data })
    show()
    expect(screen.getAllByText('Estimated liquidation PnL')).toHaveLength(2)
    expect(screen.getByText(/Replay ends before liquidation/)).toBeInTheDocument()
    expect(screen.queryByText('+101.00 USDG')).not.toBeInTheDocument()
  })

  it('fails closed cleanly when position lifecycle returns 404', () => {
    positionDetailQuery.mockReturnValue({
      data: undefined,
      isLoading: false,
      isError: true,
      error: new InsightsApiError('Position not found', 404),
      refetch: vi.fn(),
    })

    show()
    expect(screen.getByText('Position lifecycle not found')).toBeInTheDocument()
  })
})
