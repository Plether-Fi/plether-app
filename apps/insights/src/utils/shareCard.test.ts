import { describe, expect, it } from 'vitest'
import {
  buildOgCardSvg,
  selectDivisionOgCardData,
  selectLiquidityEfficiencyOgCardData,
  selectOracleUpdateOgCardData,
  selectPositionLifecycleOgCardData,
  selectTradingSummaryOgCardData,
  selectTxOgCardData,
} from '../og/ogCardSvg.js'
import { parseOgImageRoute, resolveRouteOgMeta } from '../og/ogMeta.js'
import {
  SHARE_CARD_HEIGHT,
  SHARE_CARD_WIDTH,
  appendReferralToShareUrl,
  buildShareCardSvg,
  buildShareTweetUrl,
  escapeXml,
  shareCardFilename,
} from './shareCard'

const account = `0x${'a'.repeat(40)}`

describe('shareCard SVG & social helpers', () => {
  it('renders a 1200x630 closed-position PnL card with USDG formatting and no dollar sign', () => {
    const svg = buildShareCardSvg({
      kind: 'trade',
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY-PERP',
      side: 'long',
      realizedPnlAssets: '420500000',
      price: '104500000000000000000',
      sizeDelta: '500000000000000000000',
      notionalAssets: '5000000000',
      occurredAt: '2026-11-26T12:00:00Z',
      txHash: `0x${'1'.repeat(64)}`,
    })
    expect(svg).toContain(`width="${String(SHARE_CARD_WIDTH)}"`)
    expect(svg).toContain(`height="${String(SHARE_CARD_HEIGHT)}"`)
    expect(svg).toContain('+420.50 USDG')
    expect(svg).not.toContain('$')
    expect(svg).toContain('CLOSED LONG')
    expect(svg).toContain('@alice_fx')
    expect(svg).toContain('M48.96 36.67C48.96 52.97')
    expect(svg).toContain('M57.75 33.8V57.97H52.6')
    expect(svg).toContain('<text x="1140" y="76" text-anchor="end" fill="#ffab96" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="14" font-weight="700" letter-spacing="1.6">CLOSED POSITION RECEIPT</text>')
    expect(svg).toContain('<text x="1140" y="570" text-anchor="end" fill="#ffab96" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="15" font-weight="600">tx 0x1111…1111 · Arbitrum Sepolia · v2.0.0</text>')
    expect(svg).not.toContain('insights.plether.com')
    expect(svg).toContain('26 Nov 2026, 12:00')
    expect(svg).not.toContain('26 Nov 2026, 12:00 UTC')
    expect(svg).toContain('font-size="19" font-weight="700">26 Nov 2026, 12:00</text>')
  })

  it('renders an opened-position transaction receipt card with notional, entry price, and X share link', () => {
    const openData = {
      kind: 'open_trade' as const,
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY-PERP',
      side: 'short' as const,
      price: '1054110000000000000',
      sizeDelta: '47433000000000000000000',
      notionalAssets: '50000000000',
      occurredAt: '2026-11-23T11:53:00Z',
      txHash: `0x${'f'.repeat(64)}`,
    }
    const svg = buildShareCardSvg(openData)
    expect(svg).toContain('OPENED POSITION RECEIPT')
    expect(svg).toContain('OPENED SHORT')
    expect(svg).toContain('50,000.00 USDG')
    expect(svg).toContain('23 Nov 2026, 11:53')
    expect(svg).not.toContain('$')
    expect(shareCardFilename(openData)).toBe('plether-open_trade-alice_fx.png')
    expect(buildShareTweetUrl(openData, `https://insights.plether.com/wallets/${account}`)).toContain(
      'Opened+SHORT+PLXY-PERP',
    )
  })

  it('renders a Divisions badge card with tier crest, rank, and weekly return', () => {
    const svg = buildShareCardSvg({
      kind: 'division',
      traderLabel: '@pavilion6018',
      account,
      networkName: 'Arbitrum Sepolia',
      tier: 'Gold',
      rank: 1,
      weeklyReturnLabel: '+29.67%',
      weeklyPnlAssets: '1250000000',
      activeDays: 4,
      movement: 'promoted',
      weekLabel: 'Week of 23 Nov 2026',
      provisional: false,
    })
    expect(svg).toContain('RANK #1')
    expect(svg).toContain('>GOLD</text>')
    expect(svg).not.toContain('GOLD DIVISION')
    expect(svg).toContain('M82.9025 32.979L95.932 51.4464') // official gold.svg sunburst path
    expect(svg).toContain('+29.67% weekly return')
    expect(svg.match(/\+29\.67%/g)).toHaveLength(1) // never duplicate weekly return
    expect(svg).toContain('PROMOTED')
    expect(svg).toContain('ACTIVE FX SESSIONS')
    expect(svg).toContain('4 / 5')
    expect(svg).not.toContain('TIER STANDING')
    expect(svg).not.toContain('PLETHER DIVISIONS BADGE')

    const unrankedSvg = buildShareCardSvg({
      kind: 'division',
      traderLabel: '@pavilion6018',
      account,
      networkName: 'Arbitrum Sepolia',
      tier: null,
      rank: 1,
      weeklyReturnLabel: '+28.35%',
      activeDays: 2,
      weekLabel: 'Week of 22 Nov 2026',
      provisional: true,
    })
    expect(unrankedSvg).not.toContain('BADGE PENDING')
    expect(unrankedSvg).not.toContain('LIVE DIVISION')
    expect(unrankedSvg).not.toContain('stroke-dasharray')
    expect(unrankedSvg).toContain('PLETHER DIVISIONS LIVE STANDING')
    expect(unrankedSvg).toContain('SCORING CUTOFF')
    expect(unrankedSvg).toContain('Fri 21:00 UTC')
    expect(unrankedSvg).toContain('Pending Monday')
  })

  it('renders an Open Position flex card with ROE and escapes XML characters in trader labels', () => {
    const svg = buildShareCardSvg({
      kind: 'position',
      traderLabel: '<alpha & beta>',
      account,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.0.0',
      market: 'PLXY-PERP',
      side: 'short',
      size: '250000000000000000000',
      entryPrice: '103250000000000000000',
      marginAssets: '200000000',
      unrealizedPnlAssets: '50000000',
      liquidatable: false,
    })
    expect(svg).toContain('OPEN SHORT')
    expect(svg).toContain('+50.00 USDG')
    expect(svg).toContain('+25.00% ROE')
    expect(svg).toContain('&lt;alpha &amp; beta&gt;')
    expect(escapeXml('"test"')).toBe('&quot;test&quot;')
  })

  it('builds valid filenames and X share intent URLs', () => {
    const data = {
      kind: 'division' as const,
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      tier: 'Diamond' as const,
      rank: 2,
      weeklyReturnLabel: '+18.40%',
      activeDays: 5,
      weekLabel: 'Live Week',
      provisional: true,
    }
    expect(shareCardFilename(data)).toBe('plether-division-alice_fx.png')
    const url = buildShareTweetUrl(data, `https://insights.plether.com/wallets/${account}`)
    expect(url).toContain('https://x.com/intent/tweet?')
    expect(url).toContain('Rank+%232')
    expect(url).toContain('Diamond+Division')
  })

  it('renders a Trading Account overview card with life-long balance chart distinct from Divisions cards', () => {
    const svg = buildShareCardSvg({
      kind: 'account',
      traderLabel: '@mnitarik',
      account,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      accountBalanceAssets: '146935680000',
      realizedPnlAssets: '71572430000',
      volumeAssets: '731020000000',
      totalTrades: 17,
      activeDays: 3,
      firstActivityAt: '2026-11-18T10:00:00Z',
      tier: 'Silver',
      balancePoints: [
        { timestamp: 1794996000, balanceAssets: '100000000000' },
        { timestamp: 1795200000, balanceAssets: '122000000000' },
        { timestamp: 1795690000, balanceAssets: '146935680000' },
      ],
    })
    expect(svg).toContain('ALL-TIME REALIZED PNL')
    expect(svg).toContain('LIFE-LONG BALANCE')
    expect(svg).toContain('+71,572.43 USDG')
    expect(svg).toContain('+46.94%')
    expect(svg).toContain('100.00K → 146.94K USDG')
    expect(svg).toContain('146.94K USDG')
    expect(svg).not.toContain('SILVER DIVISION')
    expect(svg).not.toContain('$')
  })

  it('renders a Position Lifecycle Audit share card with MFE/MAE, max leverage, and X intent URL', () => {
    const lifecycleData = {
      kind: 'position_lifecycle' as const,
      traderLabel: '@alice_fx',
      account,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      positionId: 'pos-0x1111:0',
      market: 'PLXY-PERP',
      side: 'long' as const,
      status: 'closed' as const,
      netPnlAssets: '1250400000',
      roiBps: 1840,
      entryPrice: '104200000000000000000',
      exitOrMarkPrice: '106500000000000000000',
      peakNotionalAssets: '50000000000',
      maxLeverageLabel: '7.4x',
      mfePnlAssets: '1500000000',
      maePnlAssets: '-210000000',
      liqBufferLabel: '14.2%',
      durationLabel: '3h 42m',
    }
    const svg = buildShareCardSvg(lifecycleData)
    expect(svg).toContain(`width="${String(SHARE_CARD_WIDTH)}"`)
    expect(svg).toContain(`height="${String(SHARE_CARD_HEIGHT)}"`)
    expect(svg).toContain('CLOSED LONG')
    expect(svg).toContain('DIRECTIONAL REALIZED PNL')
    expect(svg).toContain('+1,250.40 USDG')
    expect(svg).toContain('+18.40% ROI before costs')
    expect(svg).toContain('7.4x')
    expect(svg).toContain('Held 3h 42m')
    expect(svg).toContain('pos-0x1111:0 · Arbitrum Sepolia · v2.0.0')
    expect(svg).not.toContain('insights.plether.com')
    expect(svg).not.toContain('$')
    expect(shareCardFilename(lifecycleData)).toBe('plether-position_lifecycle-alice_fx.png')
    const url = buildShareTweetUrl(
      lifecycleData,
      `https://insights.plether.com/wallets/${account}/positions/pos-0x1111:0`,
    )
    expect(url).toContain('https://x.com/intent/tweet?')
    expect(url).toContain('Closed+LONG+PLXY-PERP+lifecycle')
    expect(url).toContain('directional+PnL+before+costs')
    expect(url).toContain('7.4x+max+lev')

    const liquidated = { ...lifecycleData, status: 'liquidated' } as const
    expect(buildShareCardSvg(liquidated)).toContain('ESTIMATED LIQUIDATION PNL')
    expect(buildShareTweetUrl(liquidated, 'https://insights.plether.com')).toContain('estimated+liquidation+PnL+before+costs')

    const short = {
      ...lifecycleData,
      side: 'short',
      status: 'open',
      netPnlAssets: '536364',
      roiBps: 225,
      entryPrice: '92476000',
      exitOrMarkPrice: '92520304',
    } as const
    for (const card of [buildShareCardSvg(short), buildOgCardSvg(short)]) {
      expect(card).toContain('DIRECTIONAL PNL (INCL. UNREALIZED)')
      expect(card).toContain('+2.25% ROI before costs')
      expect(card).toContain('+0.54 USDG')
      expect(card).toContain('1.07524 → 1.0748')
    }
  })

  it('renders an Oracle Price Snapshot share card with a frameless 24h PLXY chart and high/low rail', () => {
    const svg = buildShareCardSvg({
      kind: 'oracle_price',
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY',
      basketPrice: '93816000',
      updateId: '1843991',
      regime: 'Admitted',
      statusTone: 'positive',
      displayDeltaBps: 1.1,
      change24hBps: 42,
      maxConfidenceBps: 1.0,
      spreadSeconds: 0,
      vaaCount: 6,
      observedAt: '2026-12-07T12:00:00Z',
      priceHistory24h: [
        { timestamp: '2026-12-06T12:00:00Z', basketPrice: '94260000' },
        { timestamp: '2026-12-06T18:00:00Z', basketPrice: '94110000' },
        { timestamp: '2026-12-07T04:00:00Z', basketPrice: '93960000' },
        { timestamp: '2026-12-07T12:00:00Z', basketPrice: '93816000' },
      ],
    })
    expect(svg).toContain('data-chart="oracle-24h"')
    expect(svg).toContain('url(#oracle-24h-area)')
    expect(svg).toContain('stroke="#00ff99" stroke-width="3.2"')
    expect(svg).toContain('>24H</text>')
    expect(svg).toContain('>1.0618</text>')
    expect(svg).toContain('>1.0574</text>')
    expect(svg).not.toContain('7D PLXY CHART')
    expect(svg).not.toContain('6-FEED FX BASKET PRICES')
    expect(svg).not.toContain('6-FEED FX BASKET WEIGHTS')

    const downSvg = buildShareCardSvg({
      kind: 'oracle_price',
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY',
      basketPrice: '95140000',
      updateId: '1843992',
      regime: 'Live',
      statusTone: 'positive',
      change24hBps: -38,
      observedAt: '2026-12-07T12:00:00Z',
      priceHistory24h: [
        { timestamp: '2026-12-06T12:00:00Z', basketPrice: '94740000' },
        { timestamp: '2026-12-07T12:00:00Z', basketPrice: '95140000' },
      ],
    })
    expect(downSvg).toContain('data-chart="oracle-24h"')
    expect(downSvg).toContain('stroke="#ff572d" stroke-width="3.2"')
    expect(downSvg).toContain('>1.0526</text>')
    expect(downSvg).toContain('>1.0486</text>')

    const flatSvg = buildShareCardSvg({
      kind: 'oracle_price',
      networkName: 'Arbitrum Sepolia',
      market: 'PLXY',
      basketPrice: '94500000',
      regime: 'Frozen',
      statusTone: 'negative',
      observedAt: '2026-12-07T12:00:00Z',
      priceHistory24h: [
        { timestamp: '2026-12-06T12:00:00Z', basketPrice: '94500000' },
        { timestamp: '2026-12-07T12:00:00Z', basketPrice: '94500000' },
      ],
    })
    const flatChartSegment = flatSvg.slice(flatSvg.indexOf('data-chart="oracle-24h"'))
    expect(flatChartSegment.match(/>1\.0550<\/text>/g)).toHaveLength(1)

    const emptySvg = buildShareCardSvg({
      kind: 'oracle_price',
      networkName: 'Arbitrum Sepolia',
      market: 'PLXY',
      basketPrice: '94500000',
      regime: 'Live',
      statusTone: 'positive',
      observedAt: '2026-12-07T12:00:00Z',
      priceHistory24h: [],
    })
    expect(emptySvg).not.toContain('data-chart="oracle-24h"')
  })

  it('uses green ambient glow when 24h oracle change is up and Plether orange when down', () => {
    const base = {
      kind: 'oracle_price' as const,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      market: 'PLXY',
      basketPrice: '94740000',
      updateId: '481920',
      regime: 'Admitted',
      statusTone: 'positive' as const,
      displayDeltaBps: 4,
      maxConfidenceBps: 2.1,
      spreadSeconds: 1,
      vaaCount: 6,
      observedAt: '2026-11-28T18:30:00Z',
      components: [
        { symbol: 'EUR/USD', feedSymbol: 'EUR/USD', rawPrice: '108620000', exponent: -8, weightBps: 5760, confidenceBps: 1.2, healthy: true },
      ],
    }

    const upSvg = buildShareCardSvg({ ...base, displayDeltaBps: 1.1, change24hBps: 42 })
    expect(upSvg).toContain('>▲ 0.42%</text>')
    expect(upSvg).toContain('<title>24h change</title>')
    expect(upSvg).not.toContain('>24h</text>')
    expect(upSvg).toContain('+1.1 bps vs prev')
    expect(upSvg).toContain('<stop offset="0%" stop-color="#00ff99" stop-opacity="0.26" />')

    const downSvg = buildShareCardSvg({ ...base, displayDeltaBps: -0.9, change24hBps: -38 })
    expect(downSvg).toContain('>▼ 0.38%</text>')
    expect(downSvg).toContain('<title>24h change</title>')
    expect(downSvg).not.toContain('>24h</text>')
    expect(downSvg).toContain('-0.9 bps vs prev')
    expect(downSvg).toContain('<stop offset="0%" stop-color="#ff572d" stop-opacity="0.26" />')
    expect(downSvg).not.toContain('<stop offset="0%" stop-color="#00ff99" stop-opacity="0.26" />')
  })

  it('renders LP Pool Capital Efficiency share card, server OG card, and /og/liquidity.png route meta', () => {
    const effData = {
      kind: 'liquidity_efficiency' as const,
      networkName: 'Arbitrum Sepolia',
      releaseVersion: 'v2.0.0',
      poolTvlAssets: '266324039691594',
      seniorTvlAssets: '40098400866815',
      juniorTvlAssets: '226225638824779',
      volume24hAssets: '176322889629990',
      volume7dAssets: '1968245457410846',
      turnover24hX100: 66,
      turnover7dAvgDailyX100: 117,
      turnover30dAvgDailyX100: 104,
      effectiveTakeRate7dBpsX100: 1252,
      annualizedFeeYield7dBps: 5344,
      currentLongOiAssets: '119554364913940',
      currentShortOiAssets: '105460606838158',
      currentGrossOiAssets: '225014971752098',
      currentNetSkewAssets: '14093758075782',
      grossOiToPoolBps: 8449,
      netSkewToPoolBps: 529,
      turnoverSeriesX100: [72, 118, 165, 262, 109, 66],
      observedAt: '2026-11-28T14:21:14Z',
    }
    const svg = buildShareCardSvg(effData)
    expect(svg).toContain('HOUSE POOL')
    expect(svg).toContain('OI 84.5% OF POOL')
    expect(svg).toContain('0.66×')
    expect(svg).toContain('1.17× / d')
    expect(svg).toContain('53.44% APR')
    expect(svg).toContain('12.52 bps')
    expect(svg).toContain('Plether LP House Pool')
    expect(svg).toContain('Arbitrum Sepolia · v2.0.0')
    expect(svg).not.toContain('insights.plether.com')
    expect(svg).not.toContain('$')
    expect(shareCardFilename(effData)).toBe('plether-liquidity-efficiency.png')
    const tweetUrl = buildShareTweetUrl(effData, 'https://insights.plether.com/liquidity')
    expect(tweetUrl).toContain('0.66x+24h+Vol%2FPool')
    expect(tweetUrl).toContain('84.5%25+OI%2FPool')

    const ogData = selectLiquidityEfficiencyOgCardData({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.0.0' },
        observedAt: effData.observedAt,
        summary: {
          poolTvlAssets: effData.poolTvlAssets,
          seniorTvlAssets: effData.seniorTvlAssets,
          juniorTvlAssets: effData.juniorTvlAssets,
          volume24hAssets: effData.volume24hAssets,
          volume7dAssets: effData.volume7dAssets,
          turnover24hX100: effData.turnover24hX100,
          turnover7dAvgDailyX100: effData.turnover7dAvgDailyX100,
          turnover30dAvgDailyX100: effData.turnover30dAvgDailyX100,
          effectiveTakeRate7dBpsX100: effData.effectiveTakeRate7dBpsX100,
          annualizedFeeYield7dBps: effData.annualizedFeeYield7dBps,
          currentLongOiAssets: effData.currentLongOiAssets,
          currentShortOiAssets: effData.currentShortOiAssets,
          currentGrossOiAssets: effData.currentGrossOiAssets,
          currentNetSkewAssets: effData.currentNetSkewAssets,
          grossOiToPoolBps: effData.grossOiToPoolBps,
          netSkewToPoolBps: effData.netSkewToPoolBps,
        },
        series7d: [{ annualizedTurnoverDailyX100: 165 }, { annualizedTurnoverDailyX100: 66 }],
      },
    })
    expect(ogData).not.toBeNull()
    const ogSvg = buildOgCardSvg(ogData)
    expect(ogSvg).toContain('HOUSE POOL')
    expect(ogSvg).toContain('OI 84.5% OF POOL')
    expect(ogSvg).toContain('0.66×')
    expect(ogSvg).toContain('53.44% APR')
    expect(ogSvg).toContain('M48.96 36.67C48.96 52.97')
    expect(ogSvg).toContain('M57.75 33.8V57.97H52.6')
    expect(ogSvg).toContain('x="1140" y="76" text-anchor="end"')
    expect(ogSvg).toContain('>LP POOL CAPITAL EFFICIENCY</text>')
    expect(ogSvg).toContain('x="1140" y="570" text-anchor="end"')
    expect(ogSvg).toContain('>Arbitrum Sepolia · v2.0.0</text>')
    expect(ogSvg).not.toContain('insights.plether.com')
    expect(ogSvg).not.toContain('$')

    expect(parseOgImageRoute('/og/liquidity.png')).toEqual({ kind: 'liquidity' })
    const meta = resolveRouteOgMeta(new URL('https://insights.plether.com/liquidity'))
    expect(meta.imageUrl).toBe('https://insights.plether.com/og/liquidity.png')
  })

  it('selects Divisions OG card data from live weeklyReturnBps and cross-release wallet history', () => {
    const mainnetLive = selectDivisionOgCardData(
      account,
      {
        meta: { chainId: 42161 },
        data: {
          status: 'ready',
          weekStartsAt: '2026-11-29T21:00:00Z',
          standings: [
            {
              address: account,
              discordUsername: 'alice_fx',
              rank: 3,
              weeklyReturnBps: -145,
              activeDays: 2,
            },
          ],
        },
      },
      null,
      {
        data: {
          network: { chainId: 42161 },
          identity: { discordUsername: 'alice_fx' },
          history: [{ tier: 'Platinum', rank: 4, movement: 'promoted' }],
        },
      },
    )
    expect(mainnetLive).toMatchObject({
      kind: 'division',
      traderLabel: '@alice_fx',
      networkName: 'Arbitrum One',
      tier: 'Platinum',
      rank: 3,
      weeklyReturnLabel: '-1.45%',
      activeDays: 2,
      movement: null,
      weekLabel: 'Week of 29 Nov 2026',
      provisional: true,
    })

    const publishedOnly = selectDivisionOgCardData(
      account,
      { meta: { chainId: 421614 }, data: { status: 'pending', weekStartsAt: '2026-11-29T21:00:00Z' } },
      null,
      {
        data: {
          network: { chainId: 421614 },
          identity: { discordUsername: 'stanislaw.plether' },
          history: [
            {
              weekStartsAt: '2026-11-22T21:00:00.000Z',
              weekClosesAt: '2026-11-27T21:00:00.000Z',
              rank: 2404,
              tier: 'Iron',
              movement: 'unchanged',
              weeklyPnlAssets: '0',
              adjustedEquityAssets: '39721747276',
              activeDays: 0,
            },
          ],
        },
      },
    )
    expect(publishedOnly).toMatchObject({
      kind: 'division',
      traderLabel: '@stanislaw.plether',
      networkName: 'Arbitrum Sepolia',
      tier: 'Iron',
      rank: 2404,
      weeklyReturnLabel: '0.00%',
      activeDays: 0,
      movement: 'unchanged',
      weekLabel: 'Ended 27 Nov 2026',
      provisional: false,
    })

    expect(
      selectDivisionOgCardData(
        account,
        { data: { status: 'pending', weekStartsAt: '2026-11-29T21:00:00Z' } },
        null,
        { data: { network: { chainId: 421614 }, identity: { discordUsername: null }, history: [] } },
      ),
    ).toBeNull()
  })

  it('selects and parses OG routes for position lifecycles, transactions, and oracle updates', () => {
    expect(parseOgImageRoute(`/og/position/${account}/pos-333903547-26.png`)).toEqual({
      kind: 'position_lifecycle',
      account,
      positionId: 'pos-333903547-26',
    })
    expect(parseOgImageRoute(`/og/position/${account}/pos-0x1111%3A0.png`)).toEqual({
      kind: 'position_lifecycle',
      account,
      positionId: 'pos-0x1111:0',
    })
    expect(parseOgImageRoute('/og/oracle.png')).toEqual({ kind: 'oracle', updateId: null })
    expect(parseOgImageRoute('/og/oracle/2055427.png')).toEqual({ kind: 'oracle', updateId: '2055427' })

    const posCard = selectPositionLifecycleOgCardData({
      data: {
        network: { chainId: 42161, releaseVersion: 'v2.1.0' },
        account,
        identity: { discordUsername: null },
        currentMarkPrice: '94154049',
        position: {
          positionId: 'pos-333903547-26',
          market: 'PLXY-PERP',
          side: 'short',
          status: 'liquidated',
          netPnlAssets: '-500000000',
          roiBps: -10000,
          entryPrice: '94240442',
          exitPrice: '95100000',
          peakNotionalAssets: '50000000000',
          maxLeverageX100: 1000,
          mfePnlAssets: '100000000',
          maePnlAssets: '-500000000',
          closestLiquidationBps: 0,
          durationSeconds: 3600,
        },
      },
    })
    expect(posCard).toMatchObject({
      kind: 'position_lifecycle',
      networkName: 'Arbitrum One',
      liqBufferLabel: '0.00% (Liq)',
      maxLeverageLabel: '10.0×',
      durationLabel: '1h',
    })
    expect(buildOgCardSvg(posCard)).toContain('LIQUIDATED SHORT')
    expect(buildOgCardSvg(posCard)).toContain('ESTIMATED LIQUIDATION PNL')
    expect(buildOgCardSvg(posCard)).toContain('-100.00% ROI before costs')

    expect(
      selectTxOgCardData({
        data: {
          network: { chainId: 421614 },
          events: [{ id: '0x1:1', activityType: 'Deposit', account, amountAssets: '1000000' }],
        },
      }),
    ).toBeNull()

    const oracleCard = selectOracleUpdateOgCardData({
      data: {
        network: { chainId: 421614, releaseVersion: 'v2.1.0' },
        update: {
          id: '2055427',
          basketPrice: '94150347',
          status: 'admitted',
          displayDeltaBps: 0.5,
          displayChange24hBps: 25,
          maxComponentConfidenceBps: 0.7,
          spreadSeconds: 0,
          vaaCount: 1,
          maxPublishTime: '2026-11-30T15:15:54Z',
        },
        components: [],
        priceHistory24h: [
          { timestamp: '2026-11-29T15:15:54Z', basketPrice: '94410000' },
          { timestamp: '2026-11-30T15:15:54Z', basketPrice: '94150347' },
        ],
      },
    })
    expect(oracleCard).toMatchObject({
      kind: 'oracle_price',
      regime: 'Admitted',
      statusTone: 'positive',
      updateId: '2055427',
    })
    const oracleOgSvg = buildOgCardSvg(oracleCard)
    expect(oracleOgSvg).toContain('data-chart="oracle-24h"')
    expect(oracleOgSvg).toContain('>24H</text>')
    expect(oracleOgSvg).toContain('>1.0585</text>')
    expect(oracleOgSvg).toContain('>1.0559</text>')
    expect(oracleOgSvg).toContain('stroke="#00ff99" stroke-width="3.2"')
    expect(oracleOgSvg).not.toContain('6-FEED FX BASKET PRICES')
  })

  it('renders protocol_timelock (queued & executed), trading_summary, and partnership_lockup cards in both client and OG renderers', () => {
    const txHash = `0x${'c'.repeat(64)}`
    const timelockQueued = {
      kind: 'protocol_timelock' as const,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0',
      phase: 'queued' as const,
      parameterName: 'Execution Fee',
      oldValue: '0.04%',
      newValue: '0.02%',
      contractName: 'CfdEngine',
      contractId: 'cfdEngine',
      delayLabel: '48h timelock',
      effectiveAt: '2026-12-22T14:00:00Z',
      rationale: 'Lower round-trip cost at 333x intraday.',
    }
    const timelockQueuedSvg = buildShareCardSvg(timelockQueued)
    expect(timelockQueuedSvg).toContain('fill="#8B5CF6"')
    expect(timelockQueuedSvg).toContain('PROTOCOL PARAM')
    expect(timelockQueuedSvg).toContain('TIMELOCK QUEUED')
    expect(timelockQueuedSvg).toContain('0.04%')
    expect(timelockQueuedSvg).toContain('0.02%')
    expect(timelockQueuedSvg).not.toContain('$')
    expect(shareCardFilename(timelockQueued)).toBe('plether-protocol_timelock-queued-execution-fee.png')
    expect(buildShareTweetUrl(timelockQueued, 'https://insights.plether.com/protocol')).toContain('Protocol+update+queued')

    const timelockExecuted = {
      ...timelockQueued,
      phase: 'executed' as const,
      blockNumber: '334120450',
      txHash,
    }
    const timelockExecOg = buildOgCardSvg(timelockExecuted)
    expect(timelockExecOg).toContain('TIMELOCK EXECUTED')
    expect(timelockExecOg).toContain('LIVE VALUE')
    expect(timelockExecOg).toContain('#334,120,450')
    expect(buildShareTweetUrl(timelockExecuted, `https://insights.plether.com/tx/${txHash}`)).toContain('Protocol+update+live')

    const verifiedDrift = {
      ...timelockQueued,
      phase: 'verified_drift' as const,
      delayLabel: null,
      blockNumber: '334120450',
    }
    const verifiedDriftSvg = buildShareCardSvg(verifiedDrift)
    expect(verifiedDriftSvg).toContain('LIVE OVERRIDE')
    expect(verifiedDriftSvg).toContain('RELEASE DEFAULT')
    expect(verifiedDriftSvg).toContain('LIVE ON-CHAIN')
    expect(verifiedDriftSvg).toContain('VERIFIED (UTC)')
    expect(verifiedDriftSvg).toContain('VERIFIED BLOCK')
    expect(verifiedDriftSvg).not.toContain('TIMELOCK EXECUTED')
    expect(buildOgCardSvg(verifiedDrift)).toContain('LIVE OVERRIDE')
    expect(buildShareTweetUrl(verifiedDrift, 'https://insights.plether.com/protocol/contracts/cfdEngine')).toContain(
      'release+default+0.04%25',
    )

    const summaryData = {
      kind: 'trading_summary' as const,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0',
      badgeLabel: 'WEEKLY TAPE',
      periodLabel: '7D NOTIONAL VOLUME',
      headlineMetricAssets: '2450000000000',
      deltaBps: 1840,
      peakOiAssets: '420000000000',
      longOiAssets: '231000000000',
      shortOiAssets: '189000000000',
      executedFills: 318,
      medianLatencySeconds: 2.4,
      activeTraders: 46,
      badDebtAssets: '0',
      dailyActivitySeries: [12, 24, 19, 38, 44, 51, 68],
      observedAt: '2026-12-19T21:00:00Z',
    }
    const summarySvg = buildShareCardSvg(summaryData)
    expect(summarySvg).toContain('fill="#F2CF71"')
    expect(summarySvg).toContain('TRADING SUMMARY')
    expect(summarySvg).toContain('0 BAD DEBT · 0 ADL')
    expect(summarySvg).toContain('2.45M USDG')
    expect(summarySvg).toContain('LONG 55%')
    expect(summarySvg).toContain('SHORT 45%')
    expect(summarySvg).toContain('<polygon points="60,352 65,342 70,352" fill="#00ff99" />')
    expect(summarySvg).not.toContain('▲')
    expect(summarySvg).not.toContain('▼')
    expect(summarySvg).not.toContain('$')
    expect(shareCardFilename(summaryData)).toBe('plether-trading_summary.png')

    const summaryOgSvg = buildOgCardSvg(summaryData)
    expect(summaryOgSvg).toContain('<polygon points="60,352 65,342 70,352" fill="#00ff99" />')
    expect(summaryOgSvg).not.toContain('▲')
    expect(summaryOgSvg).not.toContain('▼')

    expect(parseOgImageRoute('/og/execution.png')).toEqual({ kind: 'execution' })
    expect(resolveRouteOgMeta(new URL('https://insights.plether.com/execution')).imageUrl).toBe(
      'https://insights.plether.com/og/execution.png',
    )
    const ogSummary = selectTradingSummaryOgCardData(
      {
        data: {
          network: { chainId: 42161, releaseVersion: 'v2.3.0' },
          observedAt: '2026-12-19T21:00:00Z',
          volume24hAssets: '500000000000',
          orderReliability: [{ windowSeconds: 86400, executedOrders: 92, activeAccounts: 19, fillRateBps: 9850 }],
          executionLatency: { seconds: { p50: 2.5 } },
        },
      },
      {
        data: {
          network: { chainId: 42161, releaseVersion: 'v2.3.0' },
          summary: {
            volume7dAssets: '2450000000000',
            currentGrossOiAssets: '420000000000',
            currentLongOiAssets: '231000000000',
            currentShortOiAssets: '189000000000',
          },
        },
      },
    )
    expect(ogSummary).toMatchObject({
      kind: 'trading_summary',
      networkName: 'Arbitrum One',
      activityWindowLabel: '24h',
      executedFills: 92,
      fillRateBps: 9850,
      activeTraders: 19,
      medianLatencySeconds: 2.5,
      badDebtAssets: null,
    })
    const ogSummarySvg = buildOgCardSvg(ogSummary)
    expect(ogSummarySvg).toContain('2.45M USDG')
    expect(ogSummarySvg).toContain('19 active traders (24h)')
    expect(ogSummarySvg).toContain('EXECUTED FILLS (24H)')
    expect(ogSummarySvg).toContain('FILL RATE (24H)')
    expect(ogSummarySvg).toContain('98.50%')
    expect(ogSummarySvg).not.toContain('0 BAD DEBT · 0 ADL')

    const partnershipData = {
      kind: 'partnership_lockup' as const,
      networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0',
      badgeLabel: '#POWEREDBYPYTH',
      partnerName: 'Pyth & Co',
      headline:
        'Six Pyth FX Feeds Powering Up to 333x Onchain Dollar Perps Across Every Arbitrum Session With Verified Confidence Telemetry',
      subline:
        'Atomic 6-currency oracle admission with live confidence telemetry and deterministic guard verification across all active markets.',
      proofPills: ['Arbitrum One', '6 Pyth FX Feeds', 'USDG'],
      shareUrl: 'https://insights.plether.com/oracle',
    }
    const partnerSvg = buildShareCardSvg(partnershipData)
    expect(partnerSvg).toContain('fill="#3B82F6"')
    expect(partnerSvg).toContain('PARTNERSHIP')
    expect(partnerSvg).toContain('PYTH &amp; CO')
    expect(partnerSvg).toContain('#POWEREDBYPYTH')
    // Wrapped 2-line headline fills the second line cleanly instead of breaking after one word
    expect(partnerSvg).toContain('Across Every Arbitrum Session With Verified Confidence…')
    // Single-line subline truncates with ellipsis when exceeding maxChars
    expect(partnerSvg).toContain('Atomic 6-currency oracle admission with live confidence telemetry and deterministic guard…')
    expect(shareCardFilename(partnershipData)).toBe('plether-partnership-pyth-co.png')
    const partnerOgSvg = buildOgCardSvg(partnershipData)
    expect(partnerOgSvg).toContain('PYTH &amp; CO')
    expect(partnerOgSvg).toContain('Across Every Arbitrum Session With Verified Confidence…')
    expect(partnerOgSvg).toContain('Atomic 6-currency oracle admission with live confidence telemetry and deterministic guard…')
  })

  it('renders referral link badge on mainnet and Sepolia cards and preserves query params in share URLs', () => {
    const mainnetSvg = buildShareCardSvg(
      {
        kind: 'division',
        traderLabel: '@alpha_trader',
        account,
        networkName: 'Arbitrum One',
        tier: 'Gold',
        rank: 2,
        weeklyReturnLabel: '+18.40%',
        activeDays: 5,
        weekLabel: 'Ended 11 Dec 2026',
        provisional: false,
      },
      { referralCode: 'K7M3P9Q2' },
    )
    expect(mainnetSvg).toContain('data-referral-badge="true"')
    expect(mainnetSvg).toContain('>REF</text>')
    expect(mainnetSvg).toContain('>plether.com/r/K7M3P9Q2</text>')
    expect(mainnetSvg).toContain('>Arbitrum One</text>')

    const sepoliaSvg = buildShareCardSvg(
      {
        kind: 'position',
        traderLabel: '@alpha_trader',
        account,
        networkName: 'Arbitrum Sepolia',
        releaseVersion: 'v2.2.0',
        market: 'PLXY-PERP',
        side: 'long',
        size: '500000000000000000000',
        entryPrice: '94500000',
        marginAssets: '200000000',
        unrealizedPnlAssets: '50000000',
        liquidatable: false,
      },
      { referralCode: 'alpha-desk' },
    )
    expect(sepoliaSvg).toContain('data-referral-badge="true"')
    expect(sepoliaSvg).toContain('>app.sepolia.plether.com/?ref=alpha-desk</text>')

    // Invalid referral codes are ignored without emitting a badge
    const invalidSvg = buildShareCardSvg(
      {
        kind: 'division',
        traderLabel: '@alpha_trader',
        account,
        networkName: 'Arbitrum One',
        tier: 'Gold',
        rank: 2,
        weeklyReturnLabel: '+18.40%',
        activeDays: 5,
        weekLabel: 'Ended 11 Dec 2026',
        provisional: false,
      },
      { referralCode: 'bad code!' },
    )
    expect(invalidSvg).not.toContain('data-referral-badge="true"')

    expect(
      appendReferralToShareUrl(`https://insights.plether.com/wallets/${account}?card=position`, 'K7M3P9Q2'),
    ).toBe(`https://insights.plether.com/wallets/${account}?card=position&ref=K7M3P9Q2`)
    expect(
      appendReferralToShareUrl(`https://insights.plether.com/divisions/wallets/${account}`, 'alpha-desk'),
    ).toBe(`https://insights.plether.com/divisions/wallets/${account}?ref=alpha-desk`)
    expect(
      appendReferralToShareUrl(`https://insights.plether.com/wallets/${account}`, null),
    ).toBe(`https://insights.plether.com/wallets/${account}`)
  })
})
