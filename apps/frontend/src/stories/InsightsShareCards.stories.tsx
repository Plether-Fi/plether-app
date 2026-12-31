import type { Meta, StoryObj } from '@storybook/react-vite'
import { expect, fireEvent, within } from 'storybook/test'
import type { ReferralCodeSummary } from '../../../insights/src/api/referrals'
import { ShareCardModal } from '../../../insights/src/components/ShareCardModal'
import { buildOgCardSvg, ogCardText } from '../../../insights/src/og/ogCardSvg.js'
import { CARD_STYLES } from '../../../insights/src/share/style'
import {
  buildShareCardSvg,
  svgToDataUrl,
  type ShareCardData,
} from '../../../insights/src/utils/shareCard'
import './InsightsPositionBreakdown.css'

const SAMPLE_REFERRAL_CODES: ReferralCodeSummary[] = [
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
    createdAt: '2026-11-28T12:00:00Z',
  },
]

const TRADER_A = '0x07f5bdb61891a09d58e0ee2c373c287e9526386b'
const TRADER_B = '0x8b4c92a71d0e5f3a61b8c9d4e2f7a1b3c5d9e0f2'
const TRADER_C = '0x31a9f0c2e4b7d81256a3c9e0b1f4d7a2c8e6b301'
const TX_HASH_A = `0x${'a1b2c3d4'.repeat(8)}`
const TX_HASH_B = `0x${'f9e8d7c6'.repeat(8)}`
const TX_HASH_C = `0x${'11223344'.repeat(8)}`

type Category = 'Divisions' | 'Trading Account' | 'Trade Receipts' | 'Positions & Lifecycles' | 'Liquidity Pool' | 'Oracle'
type GalleryEntry = { id: string; title: string } & (
  | { category: Category; data: ShareCardData }
  | { category: 'Default OG'; data: ShareCardData | null }
)

const OBSERVED_AT = '2026-11-28T18:30:00Z'
const LIVE_WEEK = Date.parse('2026-11-22T21:00:00Z') / 1000
const PUBLISHED_WEEK = Date.parse('2026-11-15T21:00:00Z') / 1000

const DIVISION_LIVE_IRON: ShareCardData = {
  kind: 'division',
  traderLabel: '@godwynmets',
  account: TRADER_A,
  networkName: 'Arbitrum Sepolia',
  tier: 'Iron',
  rank: 7,
  weeklyReturnLabel: '+3.40%',
  activeDays: 0,
  qualifying: false,
  weekStart: LIVE_WEEK,
  weekLabel: 'Week of 22 Nov 2026',
  provisional: true,
}

const DIVISION_PUBLISHED_GOLD: ShareCardData = {
  kind: 'division',
  traderLabel: '@pavilion6018',
  account: TRADER_B,
  networkName: 'Arbitrum Sepolia',
  tier: 'Gold',
  rank: 1,
  weeklyReturnLabel: '+29.67%',
  weeklyPnlAssets: '11688270000',
  activeDays: 4,
  movement: 'promoted',
  qualifying: true,
  weekStart: PUBLISHED_WEEK,
  weekLabel: 'Ended 20 Nov 2026',
  provisional: false,
}

const DIVISION_DIAMOND_5_OF_5: ShareCardData = {
  kind: 'division',
  traderLabel: '@fx_whale',
  account: TRADER_C,
  networkName: 'Arbitrum One',
  tier: 'Diamond',
  rank: 1,
  weeklyReturnLabel: '+42.15%',
  weeklyPnlAssets: '48920500000',
  activeDays: 5,
  movement: 'unchanged',
  qualifying: true,
  weekStart: PUBLISHED_WEEK,
  weekLabel: 'Ended 20 Nov 2026',
  provisional: false,
}

const DIVISION_PENDING_BADGE: ShareCardData = {
  kind: 'division',
  traderLabel: '@new_entrant',
  account: TRADER_B,
  networkName: 'Arbitrum Sepolia',
  tier: null,
  rank: 14,
  weeklyReturnLabel: '+6.82%',
  activeDays: 2,
  qualifying: null,
  weekStart: LIVE_WEEK,
  weekLabel: 'Week of 22 Nov 2026',
  provisional: true,
}

const ACCOUNT_OVERVIEW: ShareCardData = {
  kind: 'account',
  traderLabel: '@mnitarik',
  account: TRADER_B,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  accountBalanceAssets: '146935680000',
  realizedPnlAssets: '71572430000',
  volumeAssets: '731020000000',
  totalTrades: 42,
  activeDays: 11,
  observedAt: OBSERVED_AT,
}

const TRADE_CLOSED_PROFIT: ShareCardData = {
  kind: 'trade',
  action: 'Closed',
  traderLabel: '@alice_fx',
  account: TRADER_A,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  market: 'PLXY-PERP',
  side: 'long',
  realizedPnlAssets: '4205000000',
  price: '94756243',
  logIndex: '1',
  notionalAssets: '50000000000',
  occurredAt: '2026-11-26T12:00:00Z',
  txHash: TX_HASH_A,
}

const TRADE_CLOSED_LOSS: ShareCardData = {
  kind: 'trade',
  action: 'Closed',
  traderLabel: '@short_dxy',
  account: TRADER_C,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  market: 'PLXY-PERP',
  side: 'short',
  realizedPnlAssets: '-1280400000',
  price: '95412000',
  logIndex: '2',
  notionalAssets: '31376400000',
  occurredAt: '2026-11-25T16:45:00Z',
  txHash: TX_HASH_B,
}

const TRADE_OPENED_SHORT: ShareCardData = {
  kind: 'open_trade',
  action: 'Opened',
  traderLabel: '@alice_fx',
  account: TRADER_A,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  market: 'PLXY-PERP',
  side: 'short',
  price: '94589000',
  logIndex: '3',
  notionalAssets: '50000000000',
  occurredAt: '2026-11-23T11:53:00Z',
  txHash: TX_HASH_C,
}

const POSITION_LIVE_HEALTHY: ShareCardData = {
  kind: 'position',
  traderLabel: '@macro_long',
  account: TRADER_B,
  networkName: 'Arbitrum One',
  releaseVersion: 'v2.0.0',
  market: 'PLXY-PERP',
  side: 'long',
  positionId: 'pos-100-1',
  observedAt: OBSERVED_AT,
  marginAssets: '6000000000',
  unrealizedPnlAssets: '1480000000',
  liquidatable: false,
}

const POSITION_LIVE_LIQUIDATABLE: ShareCardData = {
  kind: 'position',
  traderLabel: '@degen_500x',
  account: TRADER_C,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  market: 'PLXY-PERP',
  side: 'short',
  positionId: 'pos-100-2',
  observedAt: OBSERVED_AT,
  marginAssets: '3500000000',
  unrealizedPnlAssets: '-3120000000',
  liquidatable: true,
}

const LIFECYCLE_CLOSED_PROFIT: ShareCardData = {
  kind: 'position_lifecycle',
  traderLabel: '@alice_fx',
  account: TRADER_A,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  positionId: 'pos-0x1111:0',
  market: 'PLXY-PERP',
  side: 'long',
  status: 'closed',
  netPnlAssets: '1250400000',
  roiBps: 1840,
  observedAt: OBSERVED_AT,
  maxLeverageLabel: '7.4x',
  durationLabel: '3h 42m',
}

const LIFECYCLE_LIQUIDATED: ShareCardData = {
  kind: 'position_lifecycle',
  traderLabel: '@degen_500x',
  account: TRADER_C,
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  positionId: 'pos-0x31a9:4',
  market: 'PLXY-PERP',
  side: 'short',
  status: 'liquidated',
  netPnlAssets: '-2450000000',
  roiBps: -8920,
  observedAt: OBSERVED_AT,
  maxLeverageLabel: '40.0x',
  durationLabel: '41m',
}

const SIX_HOURS = 6 * 60 * 60 * 1000
const FIRST_BUCKET = Date.parse('2026-11-21T18:00:00Z')
const LIQUIDITY_EFFICIENCY: ShareCardData = {
  kind: 'liquidity_efficiency',
  view: 'turnover',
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
  turnoverSeries: [
    0.94, 1.18, 1.52, 1.08, 0.72, 0.65, 0.72, 1.18, 1.65, 1.34, 0.98, 2.10, 1.84, 1.52,
    0.88, 1.45, 2.32, 1.94, 1.28, 1.12, 1.67, 2.62, 1.71, 0.71, 0.29, 0.71, 1.09, 0.66,
  ].map((value, i) => ({
    start: FIRST_BUCKET + i * SIX_HOURS,
    end: FIRST_BUCKET + (i + 1) * SIX_HOURS,
    value,
  })),
  observedAt: '2026-11-28T14:21:14Z',
}

const ORACLE_PRICE_LIVE: ShareCardData = {
  kind: 'oracle_price',
  view: 'price',
  networkName: 'Arbitrum Sepolia',
  releaseVersion: 'v2.0.0',
  market: 'PLXY',
  basketPrice: '94589000',
  updateId: '481920',
  regime: 'Live',
  statusTone: 'positive',
  displayDeltaBps: 1.2,
  change24hBps: 42,
  admissionRateBps: 9992,
  observedAt: OBSERVED_AT,
  publishedAt: '2026-11-28T18:29:55Z',
  priceHistory24h: [
    { timestamp: '2026-11-27T18:30:00Z', basketPrice: '95029000' },
    { timestamp: '2026-11-27T21:30:00Z', basketPrice: '95089000' },
    { timestamp: '2026-11-28T00:30:00Z', basketPrice: '94959000' },
    { timestamp: '2026-11-28T03:30:00Z', basketPrice: '94879000' },
    { timestamp: '2026-11-28T06:30:00Z', basketPrice: '94929000' },
    { timestamp: '2026-11-28T09:30:00Z', basketPrice: '94769000' },
    { timestamp: '2026-11-28T12:30:00Z', basketPrice: '94699000' },
    { timestamp: '2026-11-28T15:30:00Z', basketPrice: '94659000' },
    { timestamp: '2026-11-28T18:30:00Z', basketPrice: '94589000' },
  ],
}

const ORACLE_PRICE_DOWN: ShareCardData = {
  ...ORACLE_PRICE_LIVE,
  basketPrice: '95140000',
  updateId: '481921',
  displayDeltaBps: -0.9,
  change24hBps: -38,
  priceHistory24h: [
    { timestamp: '2026-11-27T18:30:00Z', basketPrice: '94740000' },
    { timestamp: '2026-11-27T21:30:00Z', basketPrice: '94790000' },
    { timestamp: '2026-11-28T00:30:00Z', basketPrice: '94760000' },
    { timestamp: '2026-11-28T03:30:00Z', basketPrice: '94880000' },
    { timestamp: '2026-11-28T06:30:00Z', basketPrice: '94950000' },
    { timestamp: '2026-11-28T09:30:00Z', basketPrice: '94910000' },
    { timestamp: '2026-11-28T12:30:00Z', basketPrice: '95040000' },
    { timestamp: '2026-11-28T15:30:00Z', basketPrice: '95080000' },
    { timestamp: '2026-11-28T18:30:00Z', basketPrice: '95140000' },
  ],
}

const ALL_ENTRIES: GalleryEntry[] = [
  { id: 'division-live-iron', category: 'Divisions', title: 'Provisional rank', data: DIVISION_LIVE_IRON },
  { id: 'division-published-gold', category: 'Divisions', title: 'Promoted to Gold', data: DIVISION_PUBLISHED_GOLD },
  { id: 'division-diamond', category: 'Divisions', title: 'Published Diamond badge', data: DIVISION_DIAMOND_5_OF_5 },
  { id: 'division-pending', category: 'Divisions', title: 'Qualification pending', data: DIVISION_PENDING_BADGE },
  { id: 'account-overview', category: 'Trading Account', title: 'Realized P&L this release', data: ACCOUNT_OVERVIEW },
  {
    id: 'return-only', category: 'Trading Account', title: 'Anonymous return',
    data: { kind: 'return_only', basis: 'posted margin', returnPct: 24.67, testnet: false },
  },
  { id: 'trade-closed-profit', category: 'Trade Receipts', title: 'Profitable long', data: TRADE_CLOSED_PROFIT },
  { id: 'trade-closed-loss', category: 'Trade Receipts', title: 'Short closed at a loss', data: TRADE_CLOSED_LOSS },
  { id: 'trade-opened-short', category: 'Trade Receipts', title: 'Opening fill', data: TRADE_OPENED_SHORT },
  { id: 'position-live-healthy', category: 'Positions & Lifecycles', title: 'Open long', data: POSITION_LIVE_HEALTHY },
  { id: 'position-live-liquidatable', category: 'Positions & Lifecycles', title: 'Liquidatable short', data: POSITION_LIVE_LIQUIDATABLE },
  { id: 'lifecycle-closed-profit', category: 'Positions & Lifecycles', title: 'Closed long', data: LIFECYCLE_CLOSED_PROFIT },
  { id: 'lifecycle-liquidated', category: 'Positions & Lifecycles', title: 'Liquidated short', data: LIFECYCLE_LIQUIDATED },
  { id: 'liquidity-efficiency', category: 'Liquidity Pool', title: 'Turnover and yield', data: LIQUIDITY_EFFICIENCY },
  {
    id: 'liquidity-utilization', category: 'Liquidity Pool', title: 'Pool utilization',
    data: { ...LIQUIDITY_EFFICIENCY, view: 'utilization' },
  },
  { id: 'oracle-price-live', category: 'Oracle', title: 'PLXY price increase', data: ORACLE_PRICE_LIVE },
  { id: 'oracle-price-down', category: 'Oracle', title: 'PLXY price decrease', data: ORACLE_PRICE_DOWN },
  { id: 'oracle-health', category: 'Oracle', title: 'Feed health', data: { ...ORACLE_PRICE_LIVE, view: 'health' } },
  {
    id: 'oracle-update', category: 'Oracle', title: 'Admitted update',
    data: { ...ORACLE_PRICE_LIVE, view: 'update', regime: 'Admitted' },
  },
  { id: 'og-liquidity', category: 'Default OG', title: 'Liquidity link preview', data: LIQUIDITY_EFFICIENCY },
  { id: 'og-default', category: 'Default OG', title: 'Fallback link preview', data: null },
]

function ShareCardsGallery({ category }: { category?: GalleryEntry['category'] }) {
  const entries = category ? ALL_ENTRIES.filter(entry => entry.category === category) : ALL_ENTRIES
  return (
    <div className="min-h-screen bg-app-bg p-3 text-content-primary sm:p-8">
      <div className="mx-auto max-w-[1440px] space-y-6">
        <header className="space-y-1.5 border-b border-brand-border/25 pb-5">
          <p className="font-mono text-xs font-semibold uppercase tracking-[0.18em] text-brand-peach">
            Plether Insights
          </p>
          <h1 className="text-2xl font-semibold tracking-tight sm:text-3xl">
            {category ?? 'Share cards'} ({String(entries.length)})
          </h1>
          <p className="text-sm text-content-secondary">
            Compare the default Orange style with Plum. Downloads are 2400 × 1260 and link previews are 1200 × 630.
          </p>
        </header>
        {entries.map(({ id, title, category: section, data }) => {
          const preview = section === 'Default OG'
          const caption = ogCardText(data)
          return (
            <article key={id} aria-labelledby={id} className="space-y-3 border border-brand-border/25 bg-surface-panel p-3 sm:p-4">
              <div className="flex flex-wrap items-center justify-between gap-3">
                <div>
                  <p className="font-mono text-xs font-semibold uppercase tracking-wider text-brand-peach">
                    {section}
                  </p>
                  <h2 id={id} className="text-lg font-semibold">{title}</h2>
                </div>
                {!preview && <ShareCardModal cards={[{ id, label: title, data }]} referralCodes={SAMPLE_REFERRAL_CODES} />}
              </div>
              <div className="grid gap-4 md:grid-cols-2">
                {CARD_STYLES.map(style => {
                  const label = style === 'orange' ? 'Orange' : 'Plum'
                  const svg = preview ? buildOgCardSvg(data, style) : buildShareCardSvg(data, style)
                  return (
                    <figure key={style} className="min-w-0 space-y-2">
                      <figcaption className="text-sm font-semibold text-content-secondary">{label}</figcaption>
                      <img src={svgToDataUrl(svg)} alt={label + ' · ' + caption}
                        width={1200} height={630} className="block h-auto w-full border border-brand-border/20" />
                    </figure>
                  )
                })}
              </div>
            </article>
          )
        })}
      </div>
    </div>
  )
}

const meta: Meta<typeof ShareCardsGallery> = {
  title: 'Insights/Share Cards — Social & OG Gallery',
  component: ShareCardsGallery,
  parameters: { layout: 'fullscreen' },
}

export default meta
type Story = StoryObj<typeof meta>

export const AllCardsGallery: Story = {}
export const DivisionsVariants: Story = { args: { category: 'Divisions' } }
export const TradingAccountCard: Story = { args: { category: 'Trading Account' } }
export const TradeReceipts: Story = { args: { category: 'Trade Receipts' } }
export const PositionsAndLifecycles: Story = { args: { category: 'Positions & Lifecycles' } }
export const LiquidityPool: Story = { args: { category: 'Liquidity Pool' } }
export const OraclePriceCard: Story = {
  args: { category: 'Oracle' },
  play: async ({ canvasElement }) => {
    const example = within(canvasElement).getByRole('article', { name: 'PLXY price increase' })
    const [orange, plum] = within(example).getAllByRole('img')
    await fireEvent.click(within(example).getByRole('button', { name: 'Share card' }))
    // The first click imports the dialog and its shared UI dependencies on demand.
    const dialog = within(await within(canvasElement.ownerDocument.body).findByRole(
      'dialog', { name: 'Share card' }, { timeout: 5000 },
    ))
    const preview = dialog.getByRole('img', { name: /PLXY mark price 1\.05411/ })
    await expect(dialog.getByRole('button', { name: 'Orange' })).toHaveAttribute('aria-pressed', 'true')
    await expect(preview).toHaveAttribute('src', orange.getAttribute('src'))
    await fireEvent.click(dialog.getByRole('button', { name: 'Plum' }))
    await expect(preview).toHaveAttribute('src', plum.getAttribute('src'))
    await fireEvent.click(dialog.getByRole('button', { name: 'Close' }))
  },
}
export const DefaultProtocolOgCard: Story = { args: { category: 'Default OG' } }
