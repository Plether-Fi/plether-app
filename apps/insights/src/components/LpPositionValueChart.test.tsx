import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it, vi } from 'vitest'
import type { LiquidityAttributionResponse } from '../api/liquidity'
import type { AccountVaultBalance } from '../api/wallets'
import { buildLpPositionValueSeries } from '../utils/lpPositionValue'
import { LpPositionValueChart } from './LpPositionValueChart'

const sampleAttribution: LiquidityAttributionResponse = {
  range: '7d',
  intervalSeconds: 3600,
  deployment: {
    chainId: 421614,
    housePool: `0x${'1'.repeat(40)}`,
    seniorVault: `0x${'2'.repeat(40)}`,
    juniorVault: `0x${'3'.repeat(40)}`,
  },
  coverage: { start: 1795600000, end: 1795607200, complete: true },
  senior: {
    apy7d: null,
    return7d: null,
    points: [
      {
        timestamp: 1795600000,
        blockNumber: '532000000',
        markFresh: true,
        sharePrice: '1010000000000000000',
        totalAssets: '100000000000',
        totalSupply: '99009900990099',
      },
      {
        timestamp: 1795603600,
        blockNumber: '532001000',
        markFresh: true,
        sharePrice: '1015000000000000000',
        totalAssets: '100500000000',
        totalSupply: '99014778325123',
      },
      {
        timestamp: 1795607200,
        blockNumber: '532002000',
        markFresh: true,
        sharePrice: '1020000000000000000',
        totalAssets: '101000000000',
        totalSupply: '99019607843137',
      },
    ],
  },
  junior: {
    apy7d: null,
    return7d: null,
    points: [
      {
        timestamp: 1795600000,
        blockNumber: '532000000',
        markFresh: true,
        sharePrice: '1000000000000000000',
        totalAssets: '200000000000',
        totalSupply: '200000000000000',
      },
      {
        timestamp: 1795603600,
        blockNumber: '532001000',
        markFresh: true,
        sharePrice: '1025000000000000000',
        totalAssets: '205000000000',
        totalSupply: '200000000000000',
      },
      {
        timestamp: 1795607200,
        blockNumber: '532002000',
        markFresh: true,
        sharePrice: '1050000000000000000',
        totalAssets: '210000000000',
        totalSupply: '200000000000000',
      },
    ],
  },
}

const juniorBalance: AccountVaultBalance = {
  tranche: 'junior',
  vaultAddress: `0x${'3'.repeat(40)}`,
  shareBalance: '0',
  unclaimedDepositShares: '10000000000000',
  withdrawalEscrowShares: '0',
  totalAttributedShares: '10000000000000',
  observedBlock: '532002071',
}

const seniorBalance: AccountVaultBalance = {
  tranche: 'senior',
  vaultAddress: `0x${'2'.repeat(40)}`,
  shareBalance: '5000000000000',
  unclaimedDepositShares: '0',
  withdrawalEscrowShares: '0',
  totalAttributedShares: '5000000000000',
  observedBlock: '532002071',
}

describe('LpPositionValueChart', () => {
  it('builds combined Senior + Junior mark-to-market valuation series aligned by timestamp', () => {
    const series = buildLpPositionValueSeries([juniorBalance, seniorBalance], sampleAttribution)
    expect(series.hasJunior).toBe(true)
    expect(series.hasSenior).toBe(true)
    expect(series.points).toHaveLength(3)
    // t=0: 10,000 * 1.00 + 5,000 * 1.01 = 15,050 USDG (15050000000)
    expect(series.points[0].totalAssets).toBe('15050000000')
    // t=2: 10,000 * 1.05 + 5,000 * 1.02 = 15,600 USDG (15600000000)
    expect(series.points[2].totalAssets).toBe('15600000000')
  })

  it('renders Position Value and Share Price modes and invokes onRangeChange for 7D/30D/90D', () => {
    const onRangeChange = vi.fn()
    render(
      <LpPositionValueChart
        balances={[juniorBalance]}
        attribution={sampleAttribution}
        range="7d"
        onRangeChange={onRangeChange}
      />,
    )

    expect(screen.getByRole('heading', { name: 'Attributed LP shares value' })).toBeInTheDocument()
    expect(screen.getByText('+500.00 USDG (+5.00%)')).toBeInTheDocument()
    expect(screen.getByText('if held 7D')).toBeInTheDocument()
    const valueChart = screen.getByRole('slider', { name: 'Attributed LP shares value chart over 7d' })
    fireEvent.keyDown(valueChart, { key: 'Home' })
    expect(valueChart).toHaveAttribute('aria-valuenow', '0')
    expect(valueChart).toHaveAttribute('aria-valuetext', expect.stringContaining('10,000.00 USDG'))

    // Switch to Share Price mode
    fireEvent.click(screen.getByRole('button', { name: 'Share Price' }))
    expect(screen.getByRole('heading', { name: 'Junior Vault share price' })).toBeInTheDocument()
    const priceChart = screen.getByRole('slider', { name: 'Junior Vault share price chart over 7d' })
    fireEvent.keyDown(priceChart, { key: 'End' })
    expect(priceChart).toHaveAttribute('aria-valuenow', '2')
    expect(priceChart).toHaveAttribute('aria-valuetext', expect.stringContaining('1.0500 USDG'))

    // Switch timeframe
    fireEvent.click(screen.getByRole('button', { name: '30D' }))
    expect(onRangeChange).toHaveBeenCalledWith('30d')
  })

  it('defaults multi-tranche Share Price mode to indexed % Return with USDG scale toggle and shows event legend', () => {
    render(
      <LpPositionValueChart
        balances={[seniorBalance, juniorBalance]}
        requestEvents={[
          {
            tranche: 'junior',
            vaultAddress: juniorBalance.vaultAddress,
            eventName: 'DepositRequest',
            requestId: '499137',
            rawAmount: '10000000000',
            txHash: `0x${'a'.repeat(64)}`,
            blockNumber: '532001000',
            occurredAt: new Date(1795603600 * 1000).toISOString(),
          },
        ]}
        attribution={sampleAttribution}
        range="7d"
        onRangeChange={vi.fn()}
      />,
    )

    expect(screen.getByTestId('stacked-senior-area')).toBeInTheDocument()
    expect(screen.getByTestId('stacked-junior-area')).toBeInTheDocument()
    expect(screen.getByText('Senior (32.7%)')).toBeInTheDocument()
    expect(screen.getByText('Junior (67.3%)')).toBeInTheDocument()
    expect(screen.getByText('Deposit event')).toBeInTheDocument()

    fireEvent.click(screen.getByRole('button', { name: 'Share Price' }))
    expect(screen.getByRole('heading', { name: 'Senior + Junior share return' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: '% Return' })).toHaveAttribute('aria-pressed', 'true')

    fireEvent.click(screen.getByRole('button', { name: 'USDG' }))
    expect(screen.getByRole('heading', { name: 'Senior + Junior share price' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'USDG' })).toHaveAttribute('aria-pressed', 'true')
  })

  it('returns null when the wallet has zero attributed shares', () => {
    const { container } = render(
      <LpPositionValueChart
        balances={[
          {
            ...juniorBalance,
            unclaimedDepositShares: '0',
            totalAttributedShares: '0',
          },
        ]}
        attribution={sampleAttribution}
        range="7d"
        onRangeChange={vi.fn()}
      />,
    )
    expect(container).toBeEmptyDOMElement()
  })

  it('shows unavailable state cleanly when attribution history fails to load', () => {
    render(
      <LpPositionValueChart
        balances={[juniorBalance]}
        attribution={undefined}
        range="7d"
        onRangeChange={vi.fn()}
        error
      />,
    )
    expect(screen.getByText('LP value history unavailable')).toBeInTheDocument()
  })
})
