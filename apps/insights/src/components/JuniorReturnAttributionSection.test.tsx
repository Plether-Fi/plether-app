import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import type { LiquidityAttributionResponse } from '../api/liquidity'
import { JuniorReturnAttributionSection } from './JuniorReturnAttributionSection'

function buildMockAttribution(): LiquidityAttributionResponse {
  const startTs = 1795200000
  const points = Array.from({ length: 169 }, (_, i) => ({
    timestamp: startTs + i * 3600,
    blockNumber: String(325000000 + i * 1000),
    markFresh: true,
    sharePrice: i === 0 ? '1000000000000000000' : '1003000000000000000',
    totalAssets: '350000000000',
    totalSupply: '350000000000000000000000',
  }))
  const endTs = points[points.length - 1].timestamp

  return {
    range: '7d',
    intervalSeconds: 3600,
    deployment: {
      chainId: 421614,
      housePool: '0xeb5604c393843b2f3c347ec24fa9ddad6ab2131e',
      seniorVault: '0x1111111111111111111111111111111111111111',
      juniorVault: '0x2222222222222222222222222222222222222222',
    },
    coverage: {
      start: startTs,
      end: endTs,
      complete: true,
    },
    senior: { apy7d: 8.0, return7d: 0.15, points: [] },
    junior: {
      apy7d: 16.92,
      return7d: 0.3,
      points,
      returnAttribution: {
        method: 'diluted-share-price-v1',
        startTimestamp: startTs,
        endTimestamp: endTs,
        startDilutedSharePrice: '1000000000000000000',
        endDilutedSharePrice: '1003000000000000000',
        netReturnUsdg: '1050000000',
        components: {
          netVpi: { contributionPp: 0.12, amountUsdg: '420000000' },
          liquidationFees: { contributionPp: 0.04, amountUsdg: '140000000' },
          realizedCarry: { contributionPp: 0.03, amountUsdg: '105000000' },
          oracleSpread: { contributionPp: 0.02, amountUsdg: '70000000' },
          settledTraderPnl: { contributionPp: 0.15, amountUsdg: '525000000' },
          openPositionValuation: { contributionPp: 0.05, amountUsdg: '175000000' },
          seniorCoupon: { contributionPp: -0.09, amountUsdg: '-315000000' },
          maintenanceDilution: { contributionPp: -0.02, amountUsdg: '-70000000' },
        },
        notes: ['Reconciled across 169 hourly fresh-mark observations.'],
      },
    },
  }
}

describe('JuniorReturnAttributionSection', () => {
  it('renders 7d waterfall bars, summary pills, and interactive bar details', () => {
    render(
      <JuniorReturnAttributionSection
        data={buildMockAttribution()}
        isLoading={false}
        isError={false}
      />,
    )

    expect(screen.getByText('Seven-Day Junior Return Breakdown')).toBeInTheDocument()
    expect(screen.getByText('7d +0.300%')).toBeInTheDocument()

    const vpiBar = screen.getByRole('button', { name: /Net VPI/i })
    fireEvent.click(vpiBar)
    expect(screen.getByText(/\+420\.00 USDG/i)).toBeInTheDocument()
  })

  it('shows unavailable notice when attribution report is absent', () => {
    const missing = buildMockAttribution()
    missing.junior.returnAttribution = null

    render(
      <JuniorReturnAttributionSection data={missing} isLoading={false} isError={false} />,
    )

    expect(screen.getByText(/Component attribution is not available/i)).toBeInTheDocument()
  })
})
