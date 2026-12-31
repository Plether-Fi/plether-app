import { readFileSync } from 'node:fs'
import { describe, expect, it } from 'vitest'
import type { ProtocolTradeRecord } from '../api/execution'
import type { ProtocolParameterRecord } from '../api/protocol'
import { getOfficialBadgePaths } from '../divisions/badgeArtwork'
import { TIERS } from '../divisions/rules'
import { publishWeek } from '../divisions/engine'
import type { LiveDivisions } from '../divisions/query'
import {
  buildOgCardSvg, selectDivisionOgCardData, selectLiquidityEfficiencyOgCardData, selectOracleHealthOgCardData,
  selectOracleUpdateOgCardData, selectPositionLifecycleOgCardData, selectProtocolOgCardData, selectResultsOgCardData,
  selectTradingSummaryOgCardData, selectTxOgCardData, selectWalletOgCardData,
} from '../og/ogCardSvg.js'
import { parseOgImageRoute, previewQuery, resolveRouteOgMeta } from '../og/ogMeta.js'
import { liveDivision, publishedDivision, weekId } from '../share/divisions'
import { amount, networkInfo, percent } from '../share/format'
import { GREEN, INK, LONG, ORANGE, ORANGE_SUBTLE, PEACH, PLUM, RED, SHORT, WARNING } from '../share/frame'
import { protocolCards } from '../share/markets'
import { accountCard, fillCard, lifecycleCard, returnOnlyCard } from '../share/receipts'
import { input } from '../test/divisions'
import { examplePosition } from '../test/positionAttribution'
import {
  appendReferralToShareUrl,
  buildShareCardSvg, buildShareTweetUrl, cardText, escapeXml, shareCardFilename, shareCardUrl, svgToDataUrl,
  type ShareCardData,
} from './shareCard'

const origin = 'https://insights.example'
const { account, network, observedAt } = examplePosition()
const info = networkInfo(network)
const txHash = '0x' + 'a'.repeat(64)

describe('Official Plether share artwork', () => {
  it.each(['orange', 'plum'] as const)('uses the media kit outlines and proportions with the %s card ink', style => {
    const svg = buildOgCardSvg(null, style)
    const artwork = (name: string) => readFileSync('public/' + name + '.svg', 'utf8')
      .match(/<path [^>]+\/>/g)!.join('\n').replaceAll(/ fill="#[\da-f]{6}"/gi, '')
    expect(svg).toContain(`aria-label="Plether" fill="${style === 'orange' ? PLUM : INK}"`)
    expect(svg).toContain(`<svg width="54" height="54" viewBox="0 0 211 211">${artwork('logomark')}</svg>`)
    expect(svg).toContain(`<svg x="72" width="199" height="54" viewBox="0 0 297 77">${artwork('logotype')}</svg>`)
    expect(svg).toContain(`aria-label="Insights" fill="${style === 'orange' ? PLUM : '#FFAB96'}">${artwork('insights-logotype')}</svg>`)
    expect(svg).not.toMatch(/>Plether<\/text>|<image\b/)
  })
})

function check(data: ShareCardData, preview: ShareCardData | null = data) {
  const svg = buildShareCardSvg(data).replace(/<style>.*?<\/style>/s, '')
  const plum = buildShareCardSvg(data, 'plum').replace(/<style>.*?<\/style>/s, '')
  expect(svg).toBe(buildOgCardSvg(preview))
  expect(plum).toBe(buildOgCardSvg(preview, 'plum'))
  expect(svg).toContain(`<rect width="1200" height="630" fill="${ORANGE}"/>`)
  expect(plum).toContain(`<rect width="1200" height="630" fill="${PLUM}"/>`)
  expect(shareCardFilename(data, 'plum')).toBe(shareCardFilename(data).replace('.png', '-plum.png'))
  expect(svg).toContain('width="1200" height="630"')
  expect(svg).toContain('<title>' + escapeXml(cardText(data)) + '</title>')
  expect(svg).not.toMatch(/NaN|undefined|Infinity|[+−]0\.00%/)
  expect(decodeURIComponent(svgToDataUrl(svg).split(',')[1])).toBe(svg)
  const doc = new DOMParser().parseFromString(svg, 'image/svg+xml')
  expect(doc.querySelector('parsererror')).toBeNull()
  const dark = new DOMParser().parseFromString(plum, 'image/svg+xml')
  expect(dark.documentElement.textContent).toBe(doc.documentElement.textContent)
  const orangeLabels = doc.querySelectorAll('text')
  dark.querySelectorAll('text').forEach((el, index) => {
    const tone = el.getAttribute('fill')
    if (tone && [GREEN, RED, LONG, SHORT, WARNING].includes(tone)) {
      expect(orangeLabels[index]).toHaveAttribute('fill', PLUM)
      expect(orangeLabels[index].previousElementSibling).toHaveAttribute('fill', tone)
    }
  })
  // At least three pieces of information must reach 11px at 360px wide.
  const readable = [...doc.querySelectorAll('text')].filter(node =>
    node.textContent && Number(node.getAttribute('font-size')) >= 37)
  expect(readable.length).toBeGreaterThanOrEqual(3)
  expect(shareCardFilename(data)).toMatch(/^plether-[a-z0-9_-]+\.png$/)
  const url = shareCardUrl(data, origin)
  if (url) {
    const intent = new URL(buildShareTweetUrl(data, url)!)
    expect(intent.origin + intent.pathname).toBe('https://x.com/intent/tweet')
    expect(intent.searchParams.get('text')).toBe(cardText(data))
    expect(intent.searchParams.get('url')).toBe(url)
  }
  return doc
}

function route(data: ShareCardData) {
  const url = new URL(shareCardUrl(data, origin)!)
  const meta = resolveRouteOgMeta(url)
  expect(meta.canonicalUrl).toBe(url.href)
  const image = new URL(meta.imageUrl)
  expect(image.search).toBe(url.search)
  return parseOgImageRoute(image.pathname)
}

function highlight(doc: Document, text: string) {
  const node = [...doc.querySelectorAll('text')].find(el => el.textContent === text)
  expect(node).toHaveAttribute('fill', PLUM)
  expect(node?.previousElementSibling?.localName).toBe('rect')
  return node?.previousElementSibling?.getAttribute('fill')
}

function trade(close: boolean, log: number): ProtocolTradeRecord {
  const detail = examplePosition()
  const step = detail.events[close ? 1 : 0]
  const execution = detail.attribution!.fills[step.id]!.execution!
  execution.receipt.executionNotionalAssets = '50630000000'
  return {
    id: txHash + ':' + String(log), account, txHash, blockNumber: '100', activityType: close ? 'Close' : 'Open',
    side: 'long', price: step.price, occurredAt: step.occurredAt, sizeDelta: step.sizeDelta,
    amountAssets: '500000000', pnlAssets: step.pnlAssets, execution,
  }
}

describe('Wallet and transaction receipts', () => {
  it('uses the same verified notional and directional result at activity 31, the chosen log, and both previews', () => {
    const exit = trade(true, 14)
    const earlier = Array.from({ length: 30 }, (_, i) => trade(false, 20 + i))
    const wallet = { network, account, observedAt, activity: [...earlier, exit] }
    const tx = { network, events: [trade(false, 8), exit] }
    const card = fillCard(exit, account, info)!
    const walletPreview = selectWalletOgCardData({ data: wallet }, { tradeId: exit.id })
    expect(walletPreview).toEqual(card)
    const doc = check(card, selectTxOgCardData(tx, { logIndex: '14' }))
    expect(cardText(card)).toContain('Closed long · PLXY-PERP · Directional P&L +115.00 USDG')
    expect(cardText(card)).toContain('+0.23% on executed notional · Notional 50.63K USDG')
    expect(cardText(card)).toContain('Before fees, VPI and settlement adjustments')
    expect(highlight(doc, 'Closed long · PLXY-PERP')).toBe(LONG)
    expect(highlight(doc, '+115.00 USDG')).toBe(GREEN)
    expect(shareCardUrl(card, origin)).toBe(origin + '/tx/' + txHash + '?log=14')
    expect(route(card)).toEqual({ kind: 'tx', txHash })
    expect(shareCardFilename(card)).not.toBe(shareCardFilename(fillCard(trade(true, 15), account, info)!))
    expect(selectTxOgCardData(tx, { logIndex: '9' })).toBeNull()
    expect(selectWalletOgCardData(wallet, { tradeId: txHash + ':99' })).toBeNull()
    expect(selectWalletOgCardData(wallet, { cardMode: 'position' })).toBeNull()
  })

  it('distinguishes opens, increases and reductions, independent of fees and rebates', () => {
    const open = trade(false, 8)
    const exit = trade(true, 14)
    const tx = { data: { network, events: [open, exit] } }
    const card = fillCard(open, account, info)!
    check(card, selectTxOgCardData(tx, { logIndex: '8' }))
    expect(cardText(card)).toContain('Opened long · PLXY-PERP · Executed notional 50,630.00 USDG')
    expect(shareCardUrl(card, origin)).toContain('?log=8')
    open.execution!.receipt.postPositionSize = String(BigInt(open.sizeDelta!) * 2n)
    expect(fillCard(open, account, info)?.action).toBe('Increased')
    exit.execution!.receipt.postPositionSize = '123'
    exit.execution!.receipt.vpiAssets = '5000000'
    expect(fillCard(exit, account, info)).toMatchObject({ action: 'Reduced', realizedPnlAssets: '115000000' })
  })

  it('never promotes a margin delta to exposure or a partial execution to a verified close', () => {
    const entry = trade(false, 8)
    const exit = trade(true, 14)
    entry.execution = null
    exit.execution!.receipt.carryAssets = 'invalid'
    const open = fillCard(entry, account, info)!
    const close = fillCard(exit, account, info)!
    expect(cardText(open)).toContain('Open fill long · PLXY-PERP · Executed notional Unavailable')
    expect(cardText(close)).toContain('Close fill long')
    expect(cardText(close)).toContain('Notional unavailable')
    expect(cardText(open)).not.toContain('500.00 USDG')
    const missing = [...check(open).querySelectorAll('text')].find(el => el.textContent === 'Unavailable')
    expect(missing).toHaveAttribute('fill', ORANGE_SUBTLE)
    expect(close.kind === 'trade' && returnOnlyCard(close)).toBeNull()
    expect(fillCard({ ...exit, pnlAssets: null }, account, info)).toBeNull()
    expect(shareCardUrl({ ...open, logIndex: null }, origin)).toBeNull()
    expect(shareCardUrl({ ...open, txHash: 'invalid' }, origin)).toBeNull()
  })

  it('shows signed sub-cent losses and reads the open return against posted margin', () => {
    const wallet = { account, network, observedAt, identity: { discordUsername: 'a<&"b' }, ledger: {
      hasPosition: true, position: { side: 'short', marginAssets: '20000000', unrealizedPnlAssets: '-1000', liquidatable: true },
    } }
    const card = selectWalletOgCardData(wallet, { cardMode: 'position' })!
    if (card.kind !== 'position') throw new Error('Expected an open position')
    const doc = check(card)
    expect(doc.querySelector('title')?.textContent).toContain('@a<&"b')
    expect(highlight(doc, 'Open short · PLXY-PERP')).toBe(SHORT)
    expect(highlight(doc, '−0.001 USDG')).toBe(RED)
    expect(highlight(doc, 'Liquidatable')).toBe(WARNING)
    expect(cardText(card)).toContain('−0.01% on posted margin')
    const pinned = { ...card, positionId: 'pos:12' }
    expect(route(pinned)).toEqual({ kind: 'wallet', account })
    expect(shareCardUrl(pinned, origin)).toContain('?card=position&position=pos%3A12')
    expect(amount('1', 'USDG', true)).toBe('+0.000001 USDG')
    expect(percent(-0.000001)).toBe('−<0.001%')
    expect(percent(0)).toBe('0.00%')
  })

  it('keeps identifiers, balances, times and URLs out of a return-only export', () => {
    const fill = fillCard(trade(true, 14), account, info)!
    if (fill.kind !== 'trade') throw new Error('Expected a close')
    const card = returnOnlyCard(fill)!
    expect(card).toEqual({ kind: 'return_only', basis: 'executed notional', returnPct: expect.any(Number), testnet: false })
    expect(check(card).documentElement.textContent).not.toMatch(/0x|@|USDG|UTC|2026|115\.00|50\.63/)
    expect(shareCardFilename(card)).toBe('plether-return.png')
    expect(shareCardUrl(card, origin)).toBeNull()
    expect(buildShareTweetUrl(card, 'https://example.org')).toBeNull()
    expect(returnOnlyCard({ ...fill, notionalAssets: '0' })).toBeNull()
  })

  it('keeps the account total separate from one fill or a missing performance snapshot', () => {
    const wallet = { account, observedAt, network, performance: { totalTrades: 1, realizedPnlAssets: '-12' },
      ledger: { settlementBalanceAssets: '3000000' } }
    const card = selectWalletOgCardData({ data: wallet })!
    check(card)
    expect(cardText(card)).toContain('Realized P&L this release −0.000012 USDG')
    expect(cardText(card)).toContain('Settlement balance 3.00 USDG · 1 fill')
    expect(cardText(card)).toContain('UTC')
    expect(route(card)).toEqual({ kind: 'wallet', account })
    expect(cardText(accountCard({ account, network, observedAt }))).toContain('P&L this release Unavailable')
  })

  it.each(['open', 'closed', 'liquidated'] as const)('uses peak margin and the correct observation for a %s lifecycle', status => {
    const detail = examplePosition()
    detail.position.status = status
    detail.position.positionId = 'pos:12'
    detail.markObservedAt = '2026-12-22T00:01:00Z'
    const card = lifecycleCard(detail)!
    check(card, selectPositionLifecycleOgCardData({ data: detail }))
    expect(cardText(card)).toContain('+23.00% on peak margin')
    expect(cardText(card)).toContain(status === 'liquidated' ? 'Estimated liquidation P&L' :
      status === 'open' ? 'P&L incl. unrealized' : 'Directional P&L')
    expect(card.observedAt).toBe(status === 'open' ? detail.markObservedAt : detail.position.closedAt)
    expect(route(card)).toEqual({ kind: 'position_lifecycle', account, positionId: 'pos:12' })
  })
})


describe('Live ranks and published Divisions badges', () => {
  const publication = publishWeek(input(), null)
  const address = publication.standings[0].address
  const week = weekId(publication.week.startsAt)!
  const live: LiveDivisions = {
    status: 'ready', weekStartsAt: input(1).startsAt,
    standings: [{ address, rank: 4, activeDays: 1, weeklyReturnBps: -445 }],
  }
  const wallet = { network, history: [{ ...publication.standings[0], weekStart: week, weekStartsAt: publication.week.startsAt,
    weekClosesAt: publication.week.closesAt }] }

  it.each(TIERS)('crops the official %s badge at the right edge in both share styles', (tier) => {
    const data = publishedDivision(address, publication, { network }, week)!
    const card = { ...data, tier, movement: 'unchanged' }
    check(card)
    for (const style of ['orange', 'plum'] as const) {
      const svg = buildShareCardSvg(card, style)
      expect(svg).toContain('>' + tier + ' · Rank #1</text>')
      expect(svg).toContain('>Published · ')
      expect(svg).toContain('translate(1200 315) scale(4.69)')
      expect(svg).toContain(getOfficialBadgePaths(tier))
    }
  })

  it('keeps the full width for unawarded and provisional results', () => {
    const data = publishedDivision(address, publication, { network }, week)!
    for (const card of [{ ...data, tier: null }, { ...data, provisional: true }]) {
      const doc = check(card)
      expect(doc.querySelector('path[stroke-opacity]')).toHaveAttribute('d', 'M60 138H1140')
      expect(doc.querySelector('g[transform^="translate(1200"]')).toBeNull()
    }
  })

  it('pins the awarded rank, release asset and week independently of the current standings', () => {
    const award = { ...publication, scoringRelease: { version: 'v1', assetSymbol: 'USDC' as const, router: address } }
    const card = publishedDivision(address, award, { network }, week)!
    const current = liveDivision(address, live, { network })!
    check(card, selectDivisionOgCardData(address, live, { data: { publication: award } }, wallet, { card: 'published', week }))
    check(current, selectDivisionOgCardData(address, live, award, wallet, { card: 'live', week: current.weekStart }))
    expect(cardText(card)).toContain('Published · Rank #1 · Promoted to ')
    expect(buildShareCardSvg(card)).toContain('>Published · Promoted · ')
    expect(cardText(card)).toContain('+10.00% weekly return · +10,000.00 mock USDC')
    expect(cardText(card)).toContain('Qualified')
    expect(cardText(card)).toContain('Arbitrum One')
    expect(cardText(current)).toContain('Provisional · Rank #4')
    expect(cardText(current)).toContain('−4.45% weekly return · 1 active day · Not qualified')
    expect(cardText(current)).not.toMatch(/Qualified|Sepolia/)
    expect(shareCardFilename(card)).not.toEqual(shareCardFilename(current))
    expect(shareCardUrl(card, origin)).toContain('?card=published&week=' + String(week))
    expect(shareCardUrl(current, origin)).toContain('?card=live&week=' + String(current.weekStart))
    expect(route(card)).toEqual({ kind: 'divisions', account: address })
    expect(route(current)).toEqual(route(card))
    expect(selectDivisionOgCardData(address, live, award, wallet, { card: 'live', week })).toBeNull()
    expect(selectDivisionOgCardData(address, live, award, wallet, { card: 'published', week: week + 1 })).toBeNull()
    expect(selectResultsOgCardData({ data: { publication: award } }, week)).toMatchObject({
      value: '1 ranked', caption: '1 qualified · 1 promoted',
    })
    expect(selectResultsOgCardData(award, week + 1)).toBeNull()
  })

  it('uses only matching wallet history and suppresses amounts if the scoring token is unknown', () => {
    const card = selectDivisionOgCardData(address, live, { data: { publication: null } }, wallet, { card: 'published', week })!
    expect(card.weekStart).toBe(week)
    expect(card.weeklyReturnLabel).toBe('+10.00%')
    expect(cardText(card)).not.toMatch(/USD[CG]/)
    expect(selectDivisionOgCardData(address, live, null, wallet, { card: 'published', week: week + 1 })).toBeNull()
    expect(publishedDivision(address, { ...publication, migratedFromSepolia: true })).toBeNull()
  })

  it('needs a matching positive equity bridge to mark a week on track and retains tiny returns', () => {
    const standings = [{ address, rank: 1, activeDays: 2, weeklyReturnBps: 0 }]
    const current = { ...live, standings }
    const weekStart = weekId(live.weekStartsAt)
    const equityBridge = { weeklyPnlAssets: '1', adjustedEquityAssets: '10000000' }
    const context = { network, liveWeek: { weekStart, equityBridge } }
    const selected = selectDivisionOgCardData(address, current, publication, context)!
    expect(selected).toMatchObject({ weeklyReturnLabel: '+<0.001%', qualifying: true })
    expect(cardText(selected)).toContain('On track')
    expect(liveDivision(address, current)?.qualifying).toBeNull()
    expect(selectDivisionOgCardData(address, current, null, { liveWeek: { weekStart: week, equityBridge } })?.qualifying).toBeNull()
    equityBridge.adjustedEquityAssets = '0'
    expect(selectDivisionOgCardData(address, current, null, context)?.qualifying).not.toBe(true)
  })
})

describe('Execution and pool observations', () => {
  const quality = {
    network, observedAt, volume24hAssets: '1000000000',
    orderReliability: [{ windowSeconds: 3600, executedOrders: 2 }, {
      windowSeconds: 86_400, executedOrders: 44, activeAccounts: 3, fillRateBps: 8895,
    }],
  }
  const summary = { volume24hAssets: '900000000', volume7dAssets: '8000000000', currentGrossOiAssets: '400000000',
    fees7dAssets: '2090000', effectiveTakeRate7dBpsX100: 261, turnover24hX100: 46, annualizedFeeYield7dBps: 703,
    turnover7dAvgDailyX100: 35, grossOiToPoolBps: 7000, seniorTvlAssets: '700', juniorTvlAssets: '300' }
  const pool = { network, summary, observedAt, series7d: [] }

  it('defaults to 24h and never fills in seven-day volume or activity from another window', () => {
    const day = selectTradingSummaryOgCardData({ data: quality }, pool)!
    const week = selectTradingSummaryOgCardData(quality, { data: pool }, '7d')!
    expect(cardText(day)).toContain('24h 1.00K USDG · 44 fills · 88.95% fill rate')
    expect(cardText(day)).toContain('Current open interest 400.00 USDG')
    expect(cardText(week)).toContain('7d 8.00K USDG · 2.09 USDG fees · 2.61 bps take rate')
    expect(cardText(week)).not.toMatch(/24h|fills|fill rate|active accounts/)
    expect(selectTradingSummaryOgCardData(quality, null, '7d')).toBeNull()
    expect(selectTradingSummaryOgCardData({ ...quality, volume24hAssets: '0' }, pool)?.headlineMetricAssets).toBe('0')
    expect(selectTradingSummaryOgCardData(quality, { ...pool, network: { chainId: 421614 } })?.currentOiAssets).toBeUndefined()
    expect(shareCardUrl(day, origin)).toBe(origin + '/execution?card=24h')
    expect(shareCardUrl(week, origin)).toBe(origin + '/execution?card=7d')
    for (const data of [day, week]) {
      check(data)
      expect(route(data)?.kind).toBe('execution')
    }
  })

  it('uses measured turnover peaks, omits missing bars and puts the observation time on both variants', () => {
    const empty = selectLiquidityEfficiencyOgCardData(pool)!
    expect(check(empty).querySelector('[data-chart]')).toBeNull()
    expect(cardText(empty)).not.toContain('Peak')
    const start = Date.parse(observedAt) - 36 * 3600_000
    const bucket = (n: number) => new Date(start + n * 6 * 3600_000).toISOString()
    const series7d = [24, null, 46, 26, 34].map((value, i) => ({
      bucketStart: bucket(i), bucketEnd: bucket(i + 1), annualizedTurnoverDailyX100: value,
    }))
    const data = selectLiquidityEfficiencyOgCardData({ ...pool, series7d })!
    const doc = check(data)
    const bars = doc.querySelectorAll('[data-chart="turnover"] rect')
    expect([...bars].every(bar => bar.getAttribute('fill') === PLUM)).toBe(true)
    expect(doc.querySelectorAll('rect')).toHaveLength(1 + bars.length)
    expect(buildOgCardSvg(data, 'plum')).toContain(`fill="${PEACH}"`)
    expect(bars).toHaveLength(4)
    expect(Number(bars[0].getAttribute('width'))).toBeLessThan(1080 / 28)
    const sparse = selectLiquidityEfficiencyOgCardData({ ...pool, series7d: series7d.slice(0, 3) })!
    expect(check(sparse).querySelector('[data-chart]')).toBeNull()
    expect(cardText(sparse)).toContain('Peak daily rate 0.46×')
    const stale = selectLiquidityEfficiencyOgCardData({ ...pool, series7d, observedAt: bucket(100) })!
    expect(cardText(stale)).not.toContain('Peak')
    expect(cardText(data)).toContain('Peak daily rate 0.46×')
    expect(cardText(data)).toContain('7d fee yield, annualized 7.03%')
    expect(cardText(data)).toContain('UTC')
    expect(route(data)?.kind).toBe('liquidity')
  })

  it.each([
    ['0', '0', 'No open interest'],
    ['400', '0', 'Long 100% · Short 0%'],
    ['0', '400', 'Long 0% · Short 100%'],
    ['1', '9999', 'Long <0.1% · Short >99.9%'],
    ['100', '300', 'Long 25% · Short 75%'],
  ])('displays the real split for long %s and short %s', (left, right, expected) => {
    const data = selectLiquidityEfficiencyOgCardData({ ...pool, summary: { ...summary,
      currentLongOiAssets: left, currentShortOiAssets: right, currentGrossOiAssets: String(+left + +right),
    } }, 'utilization')!
    const doc = check(data)
    expect(cardText(data)).toContain(expected)
    expect(cardText(data)).toContain('Senior 70% · Junior 30%')
    expect(cardText(data)).toContain('UTC')
    expect(shareCardUrl(data, origin)).toBe(origin + '/liquidity?card=utilization')
    const bars = doc.querySelectorAll('[data-chart="Senior"] rect')
    expect(Number(bars[0].getAttribute('width'))).toBeLessThan(Number(bars[1].getAttribute('x')))
    if (expected === 'No open interest') expect(doc.querySelector('[data-chart="Long"]')).toBeNull()
  })
})


describe('Oracle, protocol and campaign cards', () => {
  const health = {
    network, observedAt, overallStatus: 'stale', regime: 'Live', summary24h: { admissionRateBps: 9901 },
    live: { latestPublishTime: '2026-10-12T12:00:00Z', basketPrice: '94589000', displayChange24hBps: 42 },
    priceHistory24h: [{ timestamp: '1797956995', basketPrice: '95032000' }, { timestamp: 1797966995, basketPrice: '94589000' }],
  }

  it('keeps stale and frozen status visible on each live view, separate from an update admission decision', () => {
    const feed = selectOracleHealthOgCardData({ data: health })!
    expect(cardText(feed)).toContain('PLXY feed health · Stale · 99.01% admitted · 24h')
    expect(cardText(feed)).toContain('Last publish 12 Oct 2026 · 12:00 UTC')
    expect(highlight(check(feed), 'Stale')).toBe(WARNING)
    const price = selectOracleHealthOgCardData(health, 'price')!
    expect(cardText(price)).toContain('1.05411 · Stale · 24h change +0.42%')
    const doc = check(price)
    // The raw basket is 0.94589. The user-facing mark is 2 − 0.94589.
    for (const style of ['orange', 'plum'] as const) {
      const svg = buildOgCardSvg(price, style)
      expect(svg).toContain('>1.05411</text>')
      expect(svg).toContain('>Mark price</text>')
      expect(svg).not.toContain('Basket price')
    }
    expect(doc.querySelector('polyline')).toHaveAttribute('stroke', PLUM)
    expect(doc.querySelector(`rect[fill="${PLUM}"]`)).toBeNull()
    expect(highlight(doc, '+0.42%')).toBe(GREEN)
    expect(buildOgCardSvg(price, 'plum')).toContain(`stroke="${GREEN}"`)
    expect(shareCardUrl(feed, origin)).not.toBe(shareCardUrl(price, origin))
    expect(route(price)).toEqual({ kind: 'oracle', updateId: null })
    expect(selectOracleHealthOgCardData({ ...health, regime: 'Frozen' })?.regime).toBe('Stale · Frozen')
    expect(selectOracleHealthOgCardData({ ...health, live: {} }, 'price')).toBeNull()
    expect(selectOracleHealthOgCardData({ ...health, summary24h: null })?.admissionRateBps).toBeUndefined()
    const flat = selectOracleHealthOgCardData({ ...health, priceHistory24h: [] }, 'price')!
    expect(check(flat).querySelector('polyline')).toBeNull()
  })

  it('colors the per-update delta and daily move independently and retains an exact update permalink', () => {
    const update = {
      id: '48219', status: 'admitted', maxPublishTime: observedAt, basketPrice: '94589000',
      displayDeltaBps: -1.6, displayChange24hBps: 42,
    }
    const card = selectOracleUpdateOgCardData({ data: { network, update } })!
    const doc = check(card)
    expect(highlight(doc, '−1.6 bps')).toBe(RED)
    expect(highlight(doc, '+0.42%')).toBe(GREEN)
    expect(cardText(card)).toContain('PLXY update #48219 · Admitted')
    expect(route(card)).toEqual({ kind: 'oracle', updateId: update.id })
    expect(selectOracleUpdateOgCardData({ update: { ...update, status: 'warning' } })?.regime).toBe('Spread warning')
    expect(selectOracleUpdateOgCardData({ update: { ...update, status: 'rejected' } })?.regime).toBe('Rejected')
    expect(selectOracleUpdateOgCardData({})).toBeNull()
  })

  it('shares every verifiable drift, including a fifth choice and changes smaller than one display unit', () => {
    const params: ProtocolParameterRecord[] = Array.from({ length: 5 }, (_, i) => ({
      key: 'fee' + String(i), label: 'Fee ' + String(i), unit: 'bps', contract: 'engine', category: 'trader',
      description: '', status: 'drifted', manifestDefault: '4', liveValue: '6',
    }))
    params.push({ ...params[0], key: 'tiny', unit: 'wad', manifestDefault: '1000000000000', liveValue: '2000000000000' })
    params.push({ ...params[0], key: 'usd', unit: 'assets', manifestDefault: '123456789000', liveValue: '123456789001' })
    params.push({ ...params[0], key: 'invalid', liveValue: null }, { ...params[0], key: 'unchanged', liveValue: '4' })
    const payload = { network, observedAt, parameters: params, verifiedAtBlock: '332900000', rpcAvailable: true }
    const cards = protocolCards(payload)
    expect(cards).toHaveLength(7)
    expect(cards[5]).toMatchObject({ oldValue: '0.0001%', newValue: '0.0002%' })
    expect(cards[6]).toMatchObject({ oldValue: '123,456.789 USDG', newValue: '123,456.789001 USDG' })
    expect(protocolCards({ ...payload, rpcAvailable: false })).toHaveLength(0)
    const chosen = cards[4]
    const doc = check(chosen, selectProtocolOgCardData({ data: payload }, 'fee4', payload.verifiedAtBlock))
    expect(doc.documentElement.textContent).toContain('4 bps')
    expect(doc.documentElement.textContent).toContain('6 bps')
    expect(shareCardUrl(chosen, origin)).toBe(origin + '/protocol?param=fee4&block=332900000')
    expect(selectProtocolOgCardData(payload, 'fee4', '1')).toBeNull()
    expect(route(chosen)).toEqual({ kind: 'protocol' })
  })

  it.each(['queued', 'executed'] as const)('uses the same comparison frame for a %s timelock', phase => {
    const card = { ...info, kind: 'protocol_timelock' as const, phase, parameterName: 'Execution fee',
      oldValue: '4 bps', newValue: '6 bps', contractName: 'CfdEngine', effectiveAt: observedAt, txHash }
    check(card)
    expect(cardText(card)).toContain(phase === 'queued' ? 'Proposed value' : 'On-chain value')
    expect(shareCardUrl(card, origin)).toBe(phase === 'queued' ? null : origin + '/tx/' + txHash)
  })

  it('wraps the partnership takeaway, escapes the title, omits secondary claims and validates external links', () => {
    const card = { ...info, kind: 'partnership_lockup' as const, partnerName: 'One & Two',
      headline: 'A single clear message for readers in a small feed', subline: 'Small technical claims',
      shareUrl: 'https://example.org' }
    const doc = check(card)
    expect(doc.documentElement.textContent).not.toContain('Small technical claims')
    expect(doc.querySelector('title')?.textContent).toContain('Plether × One & Two')
    expect(doc.querySelectorAll('svg[viewBox="0 0 297 77"]')).toHaveLength(2)
    expect(doc.querySelector('svg[aria-label="Plether"]')).toHaveAttribute('fill', PLUM)
    expect(Array.from(doc.querySelectorAll('text'), el => el.textContent)).toContain('× One & Two')
    expect(shareCardUrl(card, origin)).toBe('https://example.org')
    expect(shareCardUrl(card, origin, 'plum')).toBe('https://example.org')
    expect(shareCardUrl({ ...card, shareUrl: 'javascript:example' }, origin)).toBeNull()
  })

  it('includes only the opted-in palette in links, metadata and normalized image queries', () => {
    const price = selectOracleHealthOgCardData(health, 'price')!
    expect(shareCardUrl(price, origin)).toBe(origin + '/oracle?card=price')
    const plum = new URL(shareCardUrl(price, origin, 'plum')!)
    expect(plum.href).toBe(origin + '/oracle?card=price&style=plum')
    const meta = resolveRouteOgMeta(plum)
    expect(meta.canonicalUrl).toBe(plum.href)
    expect(meta.imageUrl).toBe(origin + '/og/oracle.png?card=price&style=plum')
    expect(previewQuery('oracle', new URLSearchParams('style=plum&card=price&extra=1'))).toBe(plum.search)
    for (const style of ['orange', 'unknown', '%23ff0000']) {
      const url = new URL(origin + '/oracle?card=price&style=' + style)
      expect(resolveRouteOgMeta(url).imageUrl).toBe(origin + '/og/oracle.png?card=price')
      expect(previewQuery('oracle', url.searchParams)).toBe('?card=price')
    }
    expect(resolveRouteOgMeta(new URL(origin + '/tx/' + txHash + '?style=plum')).title).not.toContain('Log')
    expect(resolveRouteOgMeta(new URL(origin + '/?style=plum')).imageUrl).toBe(origin + '/og/default-plum.png')
  })

  it('ignores arbitrary metrics and refuses invalid selectors before preview caching', () => {
    expect(previewQuery('execution', new URLSearchParams('card=7d&volume=9001'))).toBe('?card=7d')
    for (const [kind, query] of [
      ['wallet', 'card=position&position=../private'], ['tx', 'log=-1'], ['wallet', 'trade=missing'],
      ['protocol', 'param=fee4'], ['divisions', 'week=NaN'], ['results', 'week=0'],
    ] as const) expect(previewQuery(kind, new URLSearchParams(query))).toBeNull()
    expect(resolveRouteOgMeta(new URL(origin + '/wallets/' + account + '?trade=bogus')).imageUrl)
      .toBe(origin + '/og/unavailable.png')
    expect(parseOgImageRoute('/og/position/' + account + '/pos%2F123.png')).toBeNull()
  })

  it.each(['orange', 'plum'] as const)('renders referral badges in %s and preserves share selections', (style) => {
    const division = {
      kind: 'division', traderLabel: '@alpha_trader', account, networkName: 'Arbitrum One', tier: 'Gold',
      rank: 2, weeklyReturnLabel: '+18.40%', activeDays: 5, qualifying: true, weekStart: 1796590800,
      weekLabel: 'Ended 11 Dec 2026', provisional: false,
    } as const
    const mainnetSvg = buildShareCardSvg(division, { style, referralCode: 'K7M3P9Q2' })
    expect(mainnetSvg).toContain('data-referral-badge="true"')
    expect(mainnetSvg).toContain('>REF</text>')
    expect(mainnetSvg).toContain('>plether.com/r/K7M3P9Q2</text>')
    expect(mainnetSvg).toContain('Arbitrum One')
    expect(mainnetSvg).toContain(`<rect width="1200" height="630" fill="${style === 'orange' ? ORANGE : PLUM}"`)

    const position = {
      kind: 'position', traderLabel: '@alpha_trader', account, networkName: 'Arbitrum Sepolia',
      market: 'PLXY-PERP', side: 'long', observedAt, marginAssets: '200000000',
      unrealizedPnlAssets: '50000000', liquidatable: false,
    } as const
    const sepoliaSvg = buildShareCardSvg(position, { style, referralCode: 'alpha-desk' })
    expect(sepoliaSvg).toContain('data-referral-badge="true"')
    expect(sepoliaSvg).toContain('>app.sepolia.plether.com/?ref=alpha-desk</text>')
    expect(buildShareCardSvg(division, { style, referralCode: 'bad code!' })).toBe(buildShareCardSvg(division, style))
    const privateData = returnOnlyCard(position)!
    expect(buildShareCardSvg(privateData, { style, referralCode: 'alpha-desk' })).toBe(buildShareCardSvg(privateData, style))
    const selected = shareCardUrl(division, origin, style)!
    expect(appendReferralToShareUrl(selected, 'alpha-desk')).toBe(selected + '&ref=alpha-desk')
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
