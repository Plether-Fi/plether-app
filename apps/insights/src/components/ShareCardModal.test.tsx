import { fireEvent, render, screen } from '@testing-library/react'
import { describe, expect, it } from 'vitest'
import { ShareCardModal, type ShareCardOption } from './ShareCardModal'

const account = `0x${'a'.repeat(40)}`

const CARDS: ShareCardOption[] = [
  {
    id: 'division',
    label: 'Divisions Badge',
    data: {
      kind: 'division',
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      tier: 'Gold',
      rank: 2,
      weeklyReturnLabel: '+14.20%',
      activeDays: 4,
      weekLabel: 'Live Week',
      provisional: true,
    },
  },
  {
    id: 'position',
    label: 'Open Position',
    data: {
      kind: 'position',
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY-PERP',
      side: 'long',
      size: '500000000000000000000',
      entryPrice: '104500000000000000000',
      marginAssets: '200000000',
      unrealizedPnlAssets: '50000000',
      liquidatable: false,
    },
  },
]

describe('ShareCardModal', () => {
  it('keeps the open snapshot stable and uses refreshed cards on the next share', async () => {
    const { rerender } = render(<ShareCardModal cards={CARDS} initialCardId="position" />)
    const share = screen.getByRole('button', { name: 'Share card' })
    fireEvent.click(share)
    expect(await screen.findByAltText('Preview of Open Position share card')).toBeVisible()
    rerender(<ShareCardModal cards={[CARDS[0]]} />)
    expect(screen.getByAltText('Preview of Open Position share card')).toBeVisible()
    fireEvent.keyDown(document, { key: 'Escape' })
    fireEvent.click(share)
    expect(await screen.findByAltText('Preview of Divisions Badge share card')).toBeVisible()
  })

  it('opens the share studio, switches between available cards, and exposes Download PNG / Copy / X links', async () => {
    render(<ShareCardModal cards={CARDS} triggerLabel="Share card" />)

    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    expect(await screen.findByText('Shareable social card')).toBeInTheDocument()
    expect(screen.getByAltText('Preview of Divisions Badge share card')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Download PNG' })).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Copy image' })).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent(`/divisions/wallets/${account}`)),
    )

    fireEvent.click(screen.getByRole('tab', { name: 'Open Position' }))
    expect(screen.getByAltText('Preview of Open Position share card')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent(`/wallets/${account}?card=position`)),
    )

    // Clicking inside modal content keeps it open; clicking the backdrop closes it
    fireEvent.click(screen.getByText('Shareable social card'))
    expect(screen.getByRole('dialog', { name: 'Shareable social card' })).toBeInTheDocument()
    const backdrop = document.body.querySelector('[data-modal-backdrop="true"]')
    expect(backdrop).not.toBeNull()
    fireEvent.click(backdrop!)
    expect(screen.queryByRole('dialog', { name: 'Shareable social card' })).not.toBeInTheDocument()
  })

  it('renders an Oracle Price snapshot share card with canonical /oracle/updates/:id link', async () => {
    const oracleCard: ShareCardOption = {
      id: 'oracle-update-481920',
      label: 'Oracle Update #481920',
      data: {
        kind: 'oracle_price',
        networkName: 'Arbitrum Sepolia',
        releaseVersion: 'v2.0.0',
        market: 'PLXY',
        basketPrice: '94740000',
        updateId: '481920',
        regime: 'Live',
        statusTone: 'positive',
        displayDeltaBps: 12,
        maxConfidenceBps: 3.4,
        spreadSeconds: 1,
        vaaCount: 1,
        observedAt: '2026-11-28T18:30:00Z',
        priceHistory24h: [
          { timestamp: '2026-11-27T18:30:00Z', basketPrice: '95180000' },
          { timestamp: '2026-11-28T18:30:00Z', basketPrice: '94740000' },
        ],
        components: [
          { symbol: 'EUR/USD', feedSymbol: 'EUR/USD', rawPrice: '108620000', exponent: -8, weightBps: 5760, confidenceBps: 1.2, healthy: true },
          { symbol: 'JPY/USD', feedSymbol: 'USD/JPY', rawPrice: '15300000000', exponent: -8, weightBps: 1360, confidenceBps: 2.1, healthy: true },
          { symbol: 'GBP/USD', feedSymbol: 'GBP/USD', rawPrice: '126400000', exponent: -8, weightBps: 1190, confidenceBps: 1.8, healthy: true },
          { symbol: 'CAD/USD', feedSymbol: 'USD/CAD', rawPrice: '139450000', exponent: -8, weightBps: 910, confidenceBps: 2.4, healthy: true },
          { symbol: 'SEK/USD', feedSymbol: 'USD/SEK', rawPrice: '1092100000', exponent: -8, weightBps: 420, confidenceBps: 3.4, healthy: true },
          { symbol: 'CHF/USD', feedSymbol: 'USD/CHF', rawPrice: '88420000', exponent: -8, weightBps: 360, confidenceBps: 1.9, healthy: true },
        ],
      },
    }

    render(<ShareCardModal cards={[oracleCard]} />)
    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    expect(await screen.findByAltText('Preview of Oracle Update #481920 share card')).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent('/oracle/updates/481920')),
    )
  })

  it('uses canonical /wallets/:account/positions/:id and /tx/:txHash links for lifecycle and open trade cards', async () => {
    const txHash = `0x${'b'.repeat(64)}`
    const lifecycleAndOpenCards: ShareCardOption[] = [
      {
        id: 'lifecycle-pos-333903547-26',
        label: 'Position Lifecycle',
        data: {
          kind: 'position_lifecycle',
          traderLabel: '@alice_fx',
          account,
          networkName: 'Arbitrum One',
          releaseVersion: 'v2.1.0',
          market: 'PLXY-PERP',
          side: 'long',
          status: 'closed',
          positionId: 'pos-333903547-26',
          netPnlAssets: '125000000',
          roiBps: 4200,
          entryPrice: '94240442',
          exitOrMarkPrice: '93840000',
          peakNotionalAssets: '10000000000',
          maxLeverageLabel: '333×',
          mfePnlAssets: '140000000',
          maePnlAssets: '-15000000',
          liqBufferLabel: '0.18%',
          durationLabel: '15m',
        },
      },
      {
        id: `open-${txHash}:8`,
        label: 'Opened Position Receipt',
        data: {
          kind: 'open_trade',
          traderLabel: '@alice_fx',
          account,
          networkName: 'Arbitrum One',
          releaseVersion: 'v2.1.0',
          market: 'PLXY-PERP',
          side: 'short',
          price: '94240442',
          sizeDelta: '10000000000000000000000',
          notionalAssets: '10000000000',
          occurredAt: '2026-12-09T19:00:00Z',
          txHash,
        },
      },
    ]

    render(<ShareCardModal cards={lifecycleAndOpenCards} />)
    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    expect(await screen.findByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent(`/wallets/${account}/positions/pos-333903547-26`)),
    )

    fireEvent.click(screen.getByRole('tab', { name: 'Opened Position Receipt' }))
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent(`/tx/${txHash}`)),
    )
  })

  it('routes protocol_timelock, trading_summary, and partnership_lockup cards to their canonical URLs', async () => {
    const newTemplateCards: ShareCardOption[] = [
      {
        id: 'timelock-queued',
        label: 'Timelock Queued',
        data: {
          kind: 'protocol_timelock',
          networkName: 'Arbitrum One',
          phase: 'queued',
          parameterName: 'Execution Fee',
          oldValue: '0.04%',
          newValue: '0.02%',
          contractName: 'CfdEngine',
          contractId: 'cfdEngine',
          delayLabel: '48h timelock',
        },
      },
      {
        id: 'summary-tape',
        label: 'Weekly Tape',
        data: {
          kind: 'trading_summary',
          networkName: 'Arbitrum One',
          periodLabel: '7D VOLUME',
          headlineMetricAssets: '2450000000000',
          executedFills: 318,
        },
      },
      {
        id: 'partner-pyth',
        label: 'Pyth Spotlight',
        data: {
          kind: 'partnership_lockup',
          networkName: 'Arbitrum One',
          partnerName: 'Pyth Network',
          headline: '6-Currency Pyth FX Basket Live on Arbitrum One',
          shareUrl: 'https://insights.plether.com/oracle',
        },
      },
    ]

    render(<ShareCardModal cards={newTemplateCards} />)
    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))
    expect(await screen.findByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent('/protocol/contracts/cfdEngine')),
    )

    fireEvent.click(screen.getByRole('tab', { name: 'Weekly Tape' }))
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent('/execution')),
    )

    fireEvent.click(screen.getByRole('tab', { name: 'Pyth Spotlight' }))
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining(encodeURIComponent('https://insights.plether.com/oracle')),
    )
  })

  it('supports toggling, selecting, and entering a referral link for the card preview and X share URL', async () => {
    render(
      <ShareCardModal
        cards={CARDS}
        referralCodes={[
          {
            code: 'K7M3P9Q2',
            source: 'self_service',
            active: true,
            partnerLabel: null,
            eligibleTier: 'Silver',
            eligibleWeekStart: 1796590800,
            createdAt: '2026-12-01T10:00:00Z',
          },
          {
            code: 'alpha-desk',
            source: 'partner',
            active: true,
            partnerLabel: 'Alpha Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-12-01T10:00:00Z',
          },
        ]}
      />,
    )

    fireEvent.click(screen.getByRole('button', { name: 'Share card' }))

    // Unchecked by default when viewer wallet isn't connected, with unlock guidance link
    const toggle = await screen.findByRole('checkbox', { name: /Include referral link/i })
    expect(toggle).not.toBeChecked()
    expect(screen.getByText(/Silver division/i)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: /How to unlock/i })).toHaveAttribute('href', '/referrals')
    expect(screen.getByRole('link', { name: 'Post on X ↗' }).getAttribute('href')).not.toContain('ref%3D')

    // Quick-pick button enables referral with first code
    fireEvent.click(screen.getByRole('button', { name: /Use K7M3P9Q2/i }))
    expect(toggle).toBeChecked()
    expect(screen.getByRole('textbox', { name: 'Referral code' })).toHaveValue('K7M3P9Q2')
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining('ref%3DK7M3P9Q2'),
    )
    const imgWithRef = screen.getByAltText('Preview of Divisions Badge share card')
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).toContain('app.sepolia.plether.com/?ref=K7M3P9Q2')

    // Switching to partner code chip updates both SVG preview and X intent URL
    fireEvent.click(screen.getByRole('button', { name: 'alpha-desk' }))
    expect(screen.getByRole('link', { name: 'Post on X ↗' })).toHaveAttribute(
      'href',
      expect.stringContaining('ref%3Dalpha-desk'),
    )
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).toContain('app.sepolia.plether.com/?ref=alpha-desk')

    // Entering an invalid code shows validation feedback and strips ref from URL
    fireEvent.change(screen.getByRole('textbox', { name: 'Referral code' }), { target: { value: 'a' } })
    expect(screen.getByText(/Use 3–32 letters, numbers, hyphens, or underscores/i)).toBeInTheDocument()
    expect(screen.getByRole('link', { name: 'Post on X ↗' }).getAttribute('href')).not.toContain('ref%3D')

    // Turning off removes referral link cleanly
    fireEvent.click(toggle)
    expect(toggle).not.toBeChecked()
    expect(decodeURIComponent(imgWithRef.getAttribute('src') ?? '')).not.toContain('data-referral-badge')
  })
})
