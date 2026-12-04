import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it, vi } from 'vitest'
import { InsightsApiError } from '../api/client'
import type {
  DegradedPositionRiskRecord,
  LiquidityDegradedRiskResponse,
} from '../api/liquidity'
import { DegradedModeRiskSection } from './DegradedModeRiskSection'

function makePosition(
  overrides: Partial<DegradedPositionRiskRecord> = {},
): DegradedPositionRiskRecord {
  return {
    account: '0x1111111111111111111111111111111111111111',
    discordUsername: 'alice',
    side: 'long',
    size: '50000000000000000000000', // 50k plDXY
    notionalAssets: '50000000000',
    marginAssets: '5000000000',
    entryPrice: '100000000',
    maxProfitAssets: '50000000000',
    maxProfitShareOfLiabilityBps: 5000,
    maxProfitShareOfSideBps: 5000,
    unrealizedPnlAssets: '7000000000',
    closePreviewValid: true,
    closePreviewInvalidReason: null,
    freshTraderPayoutAssets: '7000000000',
    immediatePayoutAssets: '7000000000',
    deferredPayoutAssets: '0',
    closeTriggersDegradedMode: true,
    closePostOpDegradedMode: true,
    effectiveAssetsAfterClose: '98000000000',
    maxLiabilityAfterClose: '99000000000',
    headroomAfterCloseAssets: '-1000000000',
    headroomDeltaAssets: '-6000000000',
    headroomConsumedAssets: '6000000000',
    shareOfHeadroomConsumedBps: 12000,
    liquidatableNow: false,
    liquidationTriggersDegradedMode: false,
    liquidationPostOpDegradedMode: false,
    liquidationHeadroomAfterAssets: '5000000000',
    liquidationFreshPayoutAssets: '0',
    actionType: 'close',
    stressChecks: [],
    triggersAtStress1Pct: false,
    triggersAtStress2Pct: false,
    resolvesDegradedMode: false,
    isLiabilityAnchor: true,
    severity: 'critical',
    ...overrides,
  }
}

function makeResponse(
  overrides: Partial<LiquidityDegradedRiskResponse> = {},
): LiquidityDegradedRiskResponse {
  const triggerPos = makePosition()
  const stressPos = makePosition({
    account: '0x2222222222222222222222222222222222222222',
    discordUsername: 'bob',
    side: 'long',
    maxProfitAssets: '30000000000',
    maxProfitShareOfLiabilityBps: 3000,
    maxProfitShareOfSideBps: 3000,
    unrealizedPnlAssets: '2000000000',
    freshTraderPayoutAssets: '2000000000',
    immediatePayoutAssets: '2000000000',
    closeTriggersDegradedMode: false,
    closePostOpDegradedMode: false,
    effectiveAssetsAfterClose: '103000000000',
    maxLiabilityAfterClose: '100000000000',
    headroomAfterCloseAssets: '3000000000',
    headroomDeltaAssets: '-2000000000',
    headroomConsumedAssets: '2000000000',
    shareOfHeadroomConsumedBps: 4000,
    triggersAtStress1Pct: true,
    stressChecks: [
      {
        basketDeltaBps: -100,
        stressPrice: '97020000',
        valid: true,
        triggersDegradedMode: true,
        postOpDegradedMode: true,
        headroomAfterAssets: '-500000000',
        freshTraderPayoutAssets: '5500000000',
      },
    ],
    severity: 'high',
  })
  const anchorPos = makePosition({
    account: '0x3333333333333333333333333333333333333333',
    discordUsername: 'anchor_whale',
    side: 'short',
    marginAssets: '30000000000',
    maxProfitAssets: '95000000000',
    maxProfitShareOfLiabilityBps: 9500,
    maxProfitShareOfSideBps: 10000,
    unrealizedPnlAssets: '-2000000000',
    freshTraderPayoutAssets: '0',
    immediatePayoutAssets: '0',
    closeTriggersDegradedMode: false,
    closePostOpDegradedMode: false,
    effectiveAssetsAfterClose: '107000000000',
    maxLiabilityAfterClose: '100000000000',
    headroomAfterCloseAssets: '7000000000',
    headroomDeltaAssets: '2000000000',
    headroomConsumedAssets: '0',
    shareOfHeadroomConsumedBps: 0,
    isLiabilityAnchor: true,
    severity: 'safe',
  })

  return {
    network: { chainId: 421614, releaseVersion: 'v2.1.0', settlementAssetSymbol: 'USDG' },
    observedAt: '2026-12-04T11:00:00Z',
    observedBlock: '340000000',
    candidateAccountsScanned: 3,
    stressPassTopN: 20,
    stressPassEvaluated: 3,
    pool: {
      status: 'healthy',
      degradedMode: false,
      poolAssets: '106000000000',
      effectiveSolvencyAssets: '105000000000',
      maxLiabilityAssets: '100000000000',
      totalTraderClaimsAssets: '1000000000',
      withdrawalReservedAssets: '0',
      freeAssets: '105000000000',
      settlementBufferBps: 25,
      settlementBufferAssets: '250000000',
      headroomAssets: '5000000000',
      headroomPctOfLiabilityBps: 500,
      recapitalizationShortfallAssets: '0',
      longMaxProfitAssets: '100000000000',
      shortMaxProfitAssets: '95000000000',
      longOpenInterest: '100000000000000000000000',
      shortOpenInterest: '95000000000000000000000',
      longTotalMargin: '15000000000',
      shortTotalMargin: '30000000000',
      liabilityFloorAssets: '95000000000',
      dominantSide: 'long',
      livePrice: '98000000',
      livePriceSource: 'pyth_hermes',
      livePricePublishTime: 1796382000,
      livePricePublishTimeUtc: '2026-12-04T11:00:00Z',
      lastMarkPrice: '100000000',
      markDriftBps: -200,
    },
    summary: {
      totalOpenPositions: 3,
      singleTriggerCount: 1,
      closeTriggerCount: 1,
      liquidationTriggerCount: 0,
      nearTriggerCount: 1,
      stress1PctTriggerCount: 1,
      stress2PctTriggerCount: 0,
      clusterContributorCount: 2,
      anchorCount: 3,
      recoveryCandidateCount: 0,
      collectiveHeadroomConsumedAssets: '8000000000',
      collectiveLongHeadroomConsumedAssets: '8000000000',
      collectiveShortHeadroomConsumedAssets: '0',
      collectiveLongContributorCount: 2,
      collectiveShortContributorCount: 0,
      collectiveExceedsHeadroom: true,
      collectiveLongExceedsHeadroom: true,
      collectiveShortExceedsHeadroom: false,
      minClosesToExhaustHeadroom: 1,
      topExhaustionConsumedAssets: '6000000000',
      scannedLongMaxProfitAssets: '100000000000',
      scannedShortMaxProfitAssets: '95000000000',
      longLiabilityCoverageBps: 10000,
      shortLiabilityCoverageBps: 10000,
      completeLiabilityCoverage: true,
    },
    positions: [stressPos, anchorPos, triggerPos],
    ...overrides,
  }
}

function renderSection(props: Partial<Parameters<typeof DegradedModeRiskSection>[0]> = {}) {
  return render(
    <MemoryRouter>
      <DegradedModeRiskSection
        data={makeResponse()}
        isLoading={false}
        isError={false}
        error={null}
        onRetry={vi.fn()}
        {...props}
      />
    </MemoryRouter>,
  )
}

describe('DegradedModeRiskSection', () => {
  it('hides cleanly when endpoint returns 404 awaiting backend deploy', () => {
    const { container } = renderSection({
      data: undefined,
      isError: true,
      error: new InsightsApiError('Not found', 404),
    })
    expect(container).toBeEmptyDOMElement()
  })

  it('renders pool solvency bar, single-trigger alert banner, excludes safe and cluster rows, and sorts triggers first', () => {
    const base = makeResponse()
    const clusterPos = makePosition({
      account: '0x9999999999999999999999999999999999999999',
      discordUsername: 'mild_winner',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      headroomAfterCloseAssets: '4900000000',
      headroomDeltaAssets: '-100000000',
      headroomConsumedAssets: '100000000',
      shareOfHeadroomConsumedBps: 200,
      severity: 'medium',
    })
    renderSection({
      data: {
        ...base,
        positions: [...base.positions, clusterPos],
      },
    })

    expect(
      screen.getByRole('heading', { name: /Degraded Mode Risk & Dangerous Positions Monitor/i }),
    ).toBeInTheDocument()
    expect(screen.getByText('HEALTHY')).toBeInTheDocument()
    expect(screen.getByText('100% of L scanned')).toBeInTheDocument()
    expect(
      screen.getByText(/1 single position can trigger degraded mode now/i),
    ).toBeInTheDocument()
    expect(screen.getByText(/95\.0% of L pinned/i)).toBeInTheDocument()
    expect(screen.getByRole('tab', { name: /Trigger-Risk Positions \(2\)/i })).toBeInTheDocument()

    // Trigger-Risk table excludes safe (@anchor_whale) and medium/cluster (@mild_winner) rows,
    // sorting live trigger (@alice) before near/stress trigger (@bob)
    const table = screen.getByRole('table')
    const rows = within(table).getAllByRole('row').slice(1)
    expect(rows).toHaveLength(2)
    expect(within(rows[0]).getByText('@alice')).toBeInTheDocument()
    expect(within(rows[0]).getByText('Triggers Now')).toBeInTheDocument()
    expect(within(rows[1]).getByText('@bob')).toBeInTheDocument()
    expect(within(rows[1]).getByText('Triggers at -1% basket')).toBeInTheDocument()
    expect(within(table).queryByText('@anchor_whale')).not.toBeInTheDocument()
    expect(within(table).queryByText('@mild_winner')).not.toBeInTheDocument()
  })

  it('paginates lists to max 10 positions per page and supports Next / Prev navigation', () => {
    const base = makeResponse()
    const manyDangerous = Array.from({ length: 14 }, (_, idx) =>
      makePosition({
        account: `0x${String(idx + 1).padStart(40, '0')}`,
        discordUsername: `trader_${String(idx + 1).padStart(2, '0')}`,
        closeTriggersDegradedMode: idx === 0,
        headroomAfterCloseAssets: String((idx - 1) * 1_000_000_000),
        headroomDeltaAssets: '-3000000000',
        headroomConsumedAssets: '3000000000',
        shareOfHeadroomConsumedBps: 6000,
        severity: idx === 0 ? 'critical' : 'high',
      }),
    )

    renderSection({
      data: {
        ...base,
        summary: {
          ...base.summary,
          totalOpenPositions: 14,
          singleTriggerCount: 1,
          nearTriggerCount: 13,
        },
        positions: manyDangerous,
      },
    })

    const table = screen.getByRole('table')
    expect(within(table).getAllByRole('row').slice(1)).toHaveLength(10)
    expect(screen.getByText(/Showing 1–10 of 14/i)).toBeInTheDocument()
    expect(within(table).getByText('@trader_01')).toBeInTheDocument()
    expect(within(table).queryByText('@trader_11')).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /Next/i }))
    expect(within(screen.getByRole('table')).getAllByRole('row').slice(1)).toHaveLength(4)
    expect(screen.getByText(/Showing 11–14 of 14/i)).toBeInTheDocument()
    expect(within(screen.getByRole('table')).getByText('@trader_11')).toBeInTheDocument()
    expect(within(screen.getByRole('table')).getByText('@trader_14')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: /Prev/i }))
    expect(within(screen.getByRole('table')).getAllByRole('row').slice(1)).toHaveLength(10)
    expect(screen.getByText(/Showing 1–10 of 14/i)).toBeInTheDocument()
  })

  it('shows a clean empty state in Trigger-Risk tab when all open positions are safe or mild cluster', () => {
    const base = makeResponse()
    const safeOnly = base.positions.filter((p) => p.severity === 'safe')
    renderSection({
      data: {
        ...base,
        summary: {
          ...base.summary,
          totalOpenPositions: safeOnly.length,
          singleTriggerCount: 0,
          closeTriggerCount: 0,
          nearTriggerCount: 0,
          clusterContributorCount: 0,
          collectiveExceedsHeadroom: false,
        },
        positions: safeOnly,
      },
    })

    expect(screen.getByText(/No dangerous trigger positions/i)).toBeInTheDocument()
  })

  it('switches to Liability Anchors tab, defaults to >=10% L anchors, and toggles smaller positions', () => {
    const base = makeResponse()
    const smallPos = makePosition({
      account: '0x7777777777777777777777777777777777777777',
      discordUsername: 'small_trader',
      side: 'short',
      maxProfitAssets: '2000000000',
      maxProfitShareOfLiabilityBps: 200,
      maxProfitShareOfSideBps: 210,
      isLiabilityAnchor: false,
      severity: 'safe',
    })
    renderSection({
      data: {
        ...base,
        summary: { ...base.summary, totalOpenPositions: 4, anchorCount: 3 },
        positions: [...base.positions, smallPos],
      },
    })

    fireEvent.click(screen.getByRole('tab', { name: /Liability Anchors \(3\)/i }))

    const table = screen.getByRole('table')
    const rows = within(table).getAllByRole('row').slice(1)
    expect(rows).toHaveLength(3)
    expect(within(rows[0]).getByText('@anchor_whale')).toBeInTheDocument()
    expect(within(rows[1]).getByText('@alice')).toBeInTheDocument()
    expect(within(rows[2]).getByText('@bob')).toBeInTheDocument()
    expect(within(table).queryByText('@small_trader')).not.toBeInTheDocument()

    // Opt-in to include <10% of L positions
    fireEvent.click(screen.getByRole('checkbox', { name: /Include <10% of L/i }))
    const allRows = within(screen.getByRole('table')).getAllByRole('row').slice(1)
    expect(allRows).toHaveLength(4)
    expect(within(allRows[3]).getByText('@small_trader')).toBeInTheDocument()

    // Filter to SHORT only
    fireEvent.click(screen.getByRole('button', { name: /SHORT \(2\)/i }))
    const shortRows = within(screen.getByRole('table')).getAllByRole('row').slice(1)
    expect(shortRows).toHaveLength(2)
    expect(within(shortRows[0]).getByText('@anchor_whale')).toBeInTheDocument()
    expect(within(shortRows[1]).getByText('@small_trader')).toBeInTheDocument()
  })

  it('shows collective exhaustion banner when no single position triggers alone', () => {
    const base = makeResponse()
    const nonTriggerPositions = base.positions.map((p) => ({
      ...p,
      closeTriggersDegradedMode: false,
      severity: p.headroomConsumedAssets !== '0' ? ('medium' as const) : ('safe' as const),
    }))
    renderSection({
      data: {
        ...base,
        summary: {
          ...base.summary,
          singleTriggerCount: 0,
          closeTriggerCount: 0,
          nearTriggerCount: 0,
          collectiveExceedsHeadroom: true,
          minClosesToExhaustHeadroom: 2,
          topExhaustionConsumedAssets: '8000000000',
        },
        positions: nonTriggerPositions,
      },
    })

    expect(
      screen.getByText(/Top 2 winning positions closing together would exhaust headroom/i),
    ).toBeInTheDocument()
  })

  it('switches into Recovery Mode when degradedMode is already latched', () => {
    const base = makeResponse()
    const recoveryAnchor = makePosition({
      account: '0x4444444444444444444444444444444444444444',
      discordUsername: 'resolver',
      side: 'long',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: false,
      headroomAfterCloseAssets: '45000000000',
      headroomDeltaAssets: '50000000000',
      headroomConsumedAssets: '0',
      resolvesDegradedMode: true,
      severity: 'safe',
    })
    const worsener = makePosition({
      account: '0x5555555555555555555555555555555555555555',
      discordUsername: 'drainer',
      side: 'short',
      closeTriggersDegradedMode: false,
      closePostOpDegradedMode: true,
      headroomAfterCloseAssets: '-8000000000',
      headroomDeltaAssets: '-3000000000',
      headroomConsumedAssets: '3000000000',
      resolvesDegradedMode: false,
      severity: 'critical',
    })

    renderSection({
      data: {
        ...base,
        pool: {
          ...base.pool,
          status: 'degraded',
          degradedMode: true,
          effectiveSolvencyAssets: '95000000000',
          maxLiabilityAssets: '100000000000',
          headroomAssets: '-5000000000',
          headroomPctOfLiabilityBps: -500,
          recapitalizationShortfallAssets: '5000000000',
        },
        summary: {
          ...base.summary,
          totalOpenPositions: 2,
          singleTriggerCount: 0,
          recoveryCandidateCount: 1,
          collectiveExceedsHeadroom: false,
          minClosesToExhaustHeadroom: null,
        },
        positions: [worsener, recoveryAnchor],
      },
    })

    expect(screen.getByText('DEGRADED')).toBeInTheDocument()
    expect(screen.getByText(/Degraded Mode Latched — Recapitalization Shortfall/i)).toBeInTheDocument()
    expect(screen.getByText(/1 single position close can restore E ≥ L/i)).toBeInTheDocument()

    // Resolver should sort first in Recovery Mode
    const rows = within(screen.getByRole('table')).getAllByRole('row').slice(1)
    expect(within(rows[0]).getByText('@resolver')).toBeInTheDocument()
    expect(within(rows[0]).getByText('Restores E ≥ L')).toBeInTheDocument()
    expect(within(rows[1]).getByText('@drainer')).toBeInTheDocument()
    expect(within(rows[1]).getByText('Worsens Deficit')).toBeInTheDocument()
  })
})
