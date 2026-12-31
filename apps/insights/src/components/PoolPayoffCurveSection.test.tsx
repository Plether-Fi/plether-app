import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import type { LiquiditySolvencyResponse } from '../api/liquidity'
import type { MarketFadRiskResponse } from '../api/positions'
import { PoolPayoffCurveSection } from './PoolPayoffCurveSection'

const MOCK_SOLVENCY: LiquiditySolvencyResponse = {
  network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
  observedAt: '2026-11-28T14:00:00Z',
  observedBlock: '326500000',
  solvency: {
    poolTotalAssets: '500000000000',
    poolRawAssets: '500000000000',
    excessAssets: '100000000000',
    terminalDeficitAssets: '0',
    freeSettlementAssets: '400000000000',
    withdrawalReserveAssets: '100000000000',
    effectiveSolvencyAssets: '490000000000',
    solvencyCoverageBps: 250000,
    freeLiquidityShareBps: 8000,
    maxDirectionalLiabilityAssets: '20000000000',
    totalTraderClaimsAssets: '5000000000',
    terminalLpPriceDeltaAssets: '0',
    markPrice: '100000000',
    markTime: 1795874400,
    bookVersion: 14,
    hasOpenPositions: true,
    degradedMode: false,
    seniorImpaired: false,
    canIncreaseRisk: true,
    canAcceptOrdinaryDeposits: true,
    canSettleDepositEntries: true,
    seniorReservationsWithinLimits: true,
  },
  waterfall: {
    seniorPrincipalAssets: '300000000000',
    juniorPrincipalAssets: '200000000000',
    seniorHighWaterMarkAssets: '300000000000',
    seniorHwmCoverageBps: 10000,
    seniorImpairmentAssets: '0',
    protectedSeniorExposureAssets: '300000000000',
    maxSeniorWithdrawAssets: '250000000000',
    maxJuniorWithdrawAssets: '150000000000',
    seniorDepositCapacityAssets: '200000000000',
    reservedSeniorDepositAssets: '0',
    unassignedAssets: '0',
    pendingRecapitalizationAssets: '0',
    pendingTradingRevenueAssets: '0',
    positiveVpiAssets: '0',
    negativeVpiAssets: '0',
    netVpiAccruedAssets: '0',
    carryIndex: '1000000000000000000',
    carryTimestamp: 1795874400,
  },
  policy: {
    seniorRateBps: 800,
    seniorFrozenLpFeeBps: 50,
    juniorFrozenLpFeeBps: 100,
    poolConfigActivationTime: 0,
    pendingPoolConfigTimelockActive: false,
    secondsUntilPoolConfigActivation: null,
  },
  vaultEscrows: {
    senior: {
      pendingDepositAssets: '0',
      pendingRedeemShares: '0',
      depositClaimShares: '0',
      withdrawalEscrowAssets: '0',
    },
    junior: {
      pendingDepositAssets: '0',
      pendingRedeemShares: '0',
      depositClaimShares: '0',
      withdrawalEscrowAssets: '0',
    },
  },
  custodyAudit: null,
}

const MOCK_FAD_RISK: MarketFadRiskResponse = {
  network: { chainId: 421614, releaseVersion: 'v2.0.0', settlementAssetSymbol: 'USDG' },
  observedAt: '2026-11-28T14:00:00Z',
  observedBlock: '326500000',
  markPrice: '100000000',
  accountsScanned: 1,
  calendar: {
    regime: 'Live',
    isTradingOpen: true,
    isFadWindow: false,
    isClosed: false,
    nextFadStartUtc: null,
    secondsUntilNextFad: 3600,
    nextCloseUtc: null,
    secondsUntilNextClose: 7200,
    nextOpenUtc: null,
    secondsUntilNextOpen: null,
    upcomingClosures: [],
  },
  thresholds: {
    maintenanceMarginBps: 10,
    fadMarginBps: 300,
    maxFadLeverageX100: 3333,
    baseCarryBps: 500,
    fadMaxStalenessSeconds: 60,
    engineMarkStalenessLimitSeconds: 15,
  },
  summary: {
    totalOpenPositions: 1,
    liquidatableNowCount: 0,
    wouldLiquidateCount: 0,
    criticalCount: 0,
    atRiskCount: 0,
    safeCount: 1,
    endangeredCount: 0,
    immediateLiquidationNotionalAssets: '0',
    immediateLiquidationLongNotionalAssets: '0',
    immediateLiquidationShortNotionalAssets: '0',
    totalEndangeredNotionalAssets: '0',
    endangeredLongNotionalAssets: '0',
    endangeredShortNotionalAssets: '0',
    totalMarginTopUpNeededAssets: '0',
  },
  positions: [
    {
      account: '0x1111111111111111111111111111111111111111',
      discordUsername: 'alice',
      side: 'long',
      size: '100000000000000000000000',
      notionalAssets: '100000000000',
      marginAssets: '5000000000',
      maxProfitAssets: '20000000000',
      traderClaimAssets: '0',
      unrealizedPnlAssets: '0',
      currentEquityAssets: '5000000000',
      projectedCarryToFadAssets: '0',
      projectedEquityAtFadAssets: '5000000000',
      normalRequiredMarginAssets: '100000000',
      fadRequiredMarginAssets: '3000000000',
      fadMarginBufferAssets: '2000000000',
      marginNeededToSurviveAssets: '0',
      effectiveLeverageX100: 2000,
      entryPrice: '100000000',
      markPrice: '100000000',
      normalLiquidationPrice: '104900000',
      fadLiquidationPrice: '102000000',
      distanceToFadLiquidationBps: 200,
      liquidatableNow: false,
      dangerStatus: 'safe',
    },
  ],
}

describe('PoolPayoffCurveSection', () => {
  it('can mount the chart after a missing response, then hide it again', () => {
    const unavailable = (
      <PoolPayoffCurveSection solvency={undefined} fadRisk={undefined} isLoading={false} isError={false} />
    )
    const { rerender } = render(unavailable)
    expect(screen.queryByRole('slider')).toBeNull()
    rerender(<PoolPayoffCurveSection solvency={undefined} fadRisk={undefined} isLoading isError={false} />)
    rerender(<PoolPayoffCurveSection solvency={MOCK_SOLVENCY} fadRisk={MOCK_FAD_RISK} isLoading={false} isError={false} />)
    expect(screen.getByRole('slider')).toBeVisible()
    rerender(unavailable)
    expect(screen.queryByRole('slider')).toBeNull()
  })

  it('renders interactive payoff curve, shock presets, and range selector', () => {
    render(
      <PoolPayoffCurveSection
        solvency={MOCK_SOLVENCY}
        fadRisk={MOCK_FAD_RISK}
        isLoading={false}
        isError={false}
      />,
    )

    expect(screen.getByText('LP Payoff & Solvency Curve')).toBeInTheDocument()
    expect(screen.getAllByText('Live').length).toBeGreaterThanOrEqual(1)
    expect(screen.getByText('Liq / Cap Kink')).toBeInTheDocument()

    const curve = screen.getByRole('slider')
    fireEvent.keyDown(curve, { key: 'Home' })
    expect(curve).toHaveAttribute('aria-valuenow', '0')
    expect(curve).toHaveAttribute('aria-valuetext', expect.stringContaining('LP P&L'))
    fireEvent.keyDown(curve, { key: 'ArrowRight' })
    expect(curve).toHaveAttribute('aria-valuenow', '1')

    // Click +5% shock preset (long profits -> LP loses 5k)
    fireEvent.click(screen.getByRole('button', { name: '+5%' }))
    expect(screen.getByText('+5.00%')).toBeInTheDocument()

    // Toggle Post-FAD overlay on and verify dashed overlay path + readout
    expect(screen.queryByTestId('post-fad-curve-path')).not.toBeInTheDocument()
    const postFadBtn = screen.getByRole('button', { name: /Post-FAD/i })
    fireEvent.click(postFadBtn)
    expect(postFadBtn).toHaveAttribute('aria-pressed', 'true')
    expect(screen.getByTestId('post-fad-curve-path')).toBeInTheDocument()
    expect(screen.getByText(/Post-FAD \(1 surviving\):/i)).toBeInTheDocument()

    // Switch to ±2%, then click +5% shock preset -> expands to ±5% and selects +5.00% cleanly
    fireEvent.click(screen.getByRole('button', { name: '±2%' }))
    fireEvent.click(screen.getByRole('button', { name: '+5%' }))
    expect(screen.getByText('+5.00%')).toBeInTheDocument()
  })
})
