import uncutSans600Url from '@fontsource/uncut-sans/files/uncut-sans-latin-600-normal.woff2?inline'
import uncutSans700Url from '@fontsource/uncut-sans/files/uncut-sans-latin-700-normal.woff2?inline'
import { getOfficialBadgePaths } from '../divisions/badgeArtwork'
import type { Tier } from '../divisions/rules'
import { formatPlxyQuantity } from '../api/wallets'
import { buildAddressAvatarInnerSvg } from './addressAvatar'
import {
  buildMacroMatrixCardSvg,
  buildMacroRecapCardSvg,
  macroCardText,
} from '../macro/macroCardSvg.js'
import type {
  MacroMatrixCardPayload,
  MacroRecapCardPayload,
} from '../macro/viewModel.ts'
import { formatAssets, formatCompactAssets, formatPrice, formatUtc, shortAddress } from './format'

export const SHARE_CARD_WIDTH = 1200
export const SHARE_CARD_HEIGHT = 630
const SHARE_SANS_FONT = "'Uncut Sans', -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif"

export interface TradeShareCardData {
  kind: 'trade'
  traderLabel: string
  account: string
  networkName: string
  releaseVersion?: string | null
  market: string
  side: 'long' | 'short' | null
  realizedPnlAssets: string
  price?: string | null
  sizeDelta?: string | null
  notionalAssets?: string | null
  occurredAt: string
  txHash?: string | null
}

export interface OpenTradeShareCardData {
  kind: 'open_trade'
  traderLabel: string
  account: string
  networkName: string
  releaseVersion?: string | null
  market: string
  side: 'long' | 'short' | null
  price?: string | null
  sizeDelta?: string | null
  notionalAssets?: string | null
  occurredAt: string
  txHash?: string | null
}

export interface PositionShareCardData {
  kind: 'position'
  traderLabel: string
  account: string
  networkName: string
  releaseVersion?: string | null
  market: string
  side: 'long' | 'short' | 'unknown'
  size: string
  entryPrice: string
  marginAssets: string
  unrealizedPnlAssets: string
  liquidatable: boolean
}

export interface DivisionShareCardData {
  kind: 'division'
  traderLabel: string
  account: string
  networkName: string
  tier?: Tier | null
  rank: number | null
  weeklyReturnLabel: string
  weeklyPnlAssets?: string | null
  activeDays: number
  movement?: string | null
  weekLabel: string
  provisional: boolean
}

export interface AccountBalancePoint {
  timestamp: number
  balanceAssets: string
}

export interface AccountShareCardData {
  kind: 'account'
  traderLabel: string
  account: string
  networkName: string
  releaseVersion?: string | null
  netEquityAssets?: string | null
  accountBalanceAssets?: string | null
  realizedPnlAssets?: string | null
  volumeAssets?: string | null
  totalTrades?: number | null
  activeDays?: number | null
  firstActivityAt?: string | null
  tier?: Tier | null
  balancePoints?: AccountBalancePoint[]
  sparklineValues?: number[]
}

export interface PositionLifecycleShareCardData {
  kind: 'position_lifecycle'
  traderLabel: string
  account: string
  networkName: string
  releaseVersion?: string | null
  market: string
  side: 'long' | 'short' | 'unknown'
  status: 'open' | 'closed' | 'liquidated'
  positionId: string
  netPnlAssets: string
  roiBps?: number | null
  entryPrice: string
  exitOrMarkPrice?: string | null
  peakNotionalAssets: string
  maxLeverageLabel: string
  mfePnlAssets: string
  maePnlAssets: string
  liqBufferLabel: string
  durationLabel: string
}

export interface LiquidityEfficiencyShareCardData {
  kind: 'liquidity_efficiency'
  networkName: string
  releaseVersion?: string | null
  poolTvlAssets?: string | null
  seniorTvlAssets?: string | null
  juniorTvlAssets?: string | null
  volume24hAssets: string
  volume7dAssets: string
  turnover24hX100?: number | null
  turnover7dAvgDailyX100?: number | null
  turnover30dAvgDailyX100?: number | null
  effectiveTakeRate7dBpsX100?: number | null
  annualizedFeeYield7dBps?: number | null
  currentLongOiAssets: string
  currentShortOiAssets: string
  currentGrossOiAssets: string
  currentNetSkewAssets: string
  grossOiToPoolBps?: number | null
  netSkewToPoolBps?: number | null
  turnoverSeriesX100?: (number | null)[]
  observedAt?: string | null
}

export interface OracleShareComponent {
  symbol: string
  feedSymbol?: string | null
  price?: string | null
  rawPrice?: string | null
  exponent?: number | null
  weightBps: number | null
  confidenceBps?: number | null
  healthy?: boolean
}

export interface OracleSharePricePoint {
  timestamp: string | number
  basketPrice: string
}

export interface OraclePriceShareCardData {
  kind: 'oracle_price'
  networkName: string
  releaseVersion?: string | null
  market: string
  basketPrice: string
  updateId?: string | null
  regime: string
  statusTone: 'positive' | 'negative' | 'warning' | 'neutral'
  displayDeltaBps?: number | null
  change24hBps?: number | null
  maxConfidenceBps?: number | null
  spreadSeconds?: number | null
  admissionRateBps?: number | null
  vaaCount?: number | null
  observedAt: string
  priceHistory24h?: OracleSharePricePoint[]
  components?: OracleShareComponent[]
}

export interface ProtocolTimelockShareCardData {
  kind: 'protocol_timelock'
  networkName: string
  releaseVersion?: string | null
  phase: 'queued' | 'executed' | 'verified_drift'
  parameterName: string
  oldValue: string
  newValue: string
  contractName: string
  contractId?: string | null
  delayLabel?: string | null
  effectiveAt?: string | null
  blockNumber?: string | null
  txHash?: string | null
  rationale?: string | null
}

export interface TradingSummaryShareCardData {
  kind: 'trading_summary'
  networkName: string
  releaseVersion?: string | null
  badgeLabel?: string | null
  periodLabel: string
  activityWindowLabel?: string | null
  headlineMetricAssets?: string | null
  headlineValueOverride?: string | null
  deltaBps?: number | null
  volume24hAssets?: string | null
  peakOiAssets?: string | null
  longOiAssets?: string | null
  shortOiAssets?: string | null
  executedFills?: number | null
  fillRateBps?: number | null
  medianLatencySeconds?: number | null
  activeTraders?: number | null
  badDebtAssets?: string | null
  dailyActivitySeries?: (number | null)[]
  observedAt?: string | null
}

export interface PartnershipLockupMetric {
  label: string
  value: string
  accent?: string
}

export interface PartnershipLockupShareCardData {
  kind: 'partnership_lockup'
  networkName: string
  releaseVersion?: string | null
  badgeLabel?: string | null
  partnerName: string
  headline: string
  subline?: string | null
  proofPills?: string[]
  metrics?: PartnershipLockupMetric[]
  shareUrl?: string | null
}

export type MacroMatrixShareCardData = MacroMatrixCardPayload
export type MacroRecapShareCardData = MacroRecapCardPayload

export type ShareCardData =
  | TradeShareCardData
  | OpenTradeShareCardData
  | PositionShareCardData
  | PositionLifecycleShareCardData
  | DivisionShareCardData
  | AccountShareCardData
  | LiquidityEfficiencyShareCardData
  | OraclePriceShareCardData
  | ProtocolTimelockShareCardData
  | TradingSummaryShareCardData
  | PartnershipLockupShareCardData
  | MacroMatrixShareCardData
  | MacroRecapShareCardData

export interface ShareCardRenderOptions {
  referralCode?: string | null
}

const REFERRAL_CODE_PATTERN = /^[a-zA-Z0-9][a-zA-Z0-9_-]{2,31}$/

export function normalizeShareCardReferralCode(code: string | null | undefined): string | null {
  if (!code) return null
  const trimmed = code.trim()
  return REFERRAL_CODE_PATTERN.test(trimmed) ? trimmed : null
}

export function formatShareCardReferralDisplayUrl(code: string, networkName: string): string {
  const isSepolia = networkName.toLowerCase().includes('sepolia')
  return isSepolia
    ? `app.sepolia.plether.com/?ref=${code}`
    : `plether.com/r/${code}`
}

export function appendReferralToShareUrl(
  baseUrl: string,
  referralCode: string | null | undefined,
): string {
  const validCode = normalizeShareCardReferralCode(referralCode)
  if (!validCode) return baseUrl
  try {
    const parsed = new URL(baseUrl)
    parsed.searchParams.set('ref', validCode)
    return parsed.toString()
  } catch {
    const sep = baseUrl.includes('?') ? '&' : '?'
    return `${baseUrl}${sep}ref=${encodeURIComponent(validCode)}`
  }
}

const TIER_COLORS: Record<string, { primary: string; secondary: string; glow: string }> = {
  iron: { primary: '#FFAB96', secondary: '#F2CF71', glow: '#FFAB96' },
  bronze: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FFAB96' },
  silver: { primary: '#FFAB96', secondary: '#FF572D', glow: '#FF572D' },
  gold: { primary: '#F2CF71', secondary: '#FF572D', glow: '#F2CF71' },
  platinum: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FF572D' },
  diamond: { primary: '#F2CF71', secondary: '#FF572D', glow: '#FF572D' },
}

const DEFAULT_TIER_PALETTE = { primary: '#FFAB96', secondary: '#FF572D', glow: '#FF572D' }

function resolveTierPalette(tier: string | null | undefined): {
  primary: string
  secondary: string
  glow: string
} {
  if (!tier) return DEFAULT_TIER_PALETTE
  return TIER_COLORS[tier.trim().toLowerCase()] ?? DEFAULT_TIER_PALETTE
}

export function escapeXml(value: string): string {
  return value
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&apos;')
}

function formatSignedUsdg(raw: string): { text: string; tone: 'positive' | 'negative' | 'neutral' } {
  if (!/^-?\d+$/.test(raw)) return { text: 'Unavailable', tone: 'neutral' }
  const val = BigInt(raw)
  const formatted = formatAssets(val < 0n ? (-val).toString() : val.toString())
  if (val > 0n) return { text: `+${formatted}`, tone: 'positive' }
  if (val < 0n) return { text: `−${formatted}`, tone: 'negative' }
  return { text: formatted, tone: 'neutral' }
}

function computeRoePercent(pnlRaw: string, baseRaw: string | null | undefined): string | null {
  if (!baseRaw || !/^-?\d+$/.test(pnlRaw) || !/^\d+$/.test(baseRaw)) return null
  const base = BigInt(baseRaw)
  if (base <= 0n) return null
  const pct = (Number(BigInt(pnlRaw)) / Number(base)) * 100
  if (!Number.isFinite(pct)) return null
  return `${pct >= 0 ? '+' : ''}${pct.toFixed(2)}%`
}

function toneHex(tone: 'positive' | 'negative' | 'neutral'): string {
  if (tone === 'positive') return '#00ff99'
  if (tone === 'negative') return '#ff572d'
  return '#fff5f9'
}

function renderPletherLogo(x: number, y: number, scale: number): string {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M178.41 206.91C194.343 206.91 207.26 193.993 207.26 178.06C207.26 162.127 194.343 149.21 178.41 149.21C162.477 149.21 149.56 162.127 149.56 178.06C149.56 193.993 162.477 206.91 178.41 206.91Z" fill="#FFF5F9"/>
    <path d="M65.13 72.82H0.27V137.64H65.13V72.82Z" fill="#FFF5F9"/>
    <path d="M65.4 145.64H0V210.47H65.4V145.64Z" fill="#FFF5F9"/>
    <path d="M137.99 145.64H73.13V210.47H137.99V145.64Z" fill="#FFF5F9"/>
    <path d="M137.98 0H73.13V64.82H137.98V0Z" fill="#FFF5F9"/>
    <path d="M65.13 0H0.28V64.82H65.13V0Z" fill="#FFF5F9"/>
    <path d="M210.84 0H145.98V64.82H210.84V0Z" fill="#FFF5F9"/>
    <path d="M210.84 72.82H145.98V137.64H210.84V72.82Z" fill="#FFF5F9"/>
    <path d="M73.13 72.82V137.64H137.99V72.82H73.13ZM105.56 134.08C89.63 134.08 76.71 121.17 76.71 105.23C76.71 89.29 89.63 76.39 105.56 76.39C121.49 76.39 134.41 89.3 134.41 105.23C134.41 121.16 121.49 134.08 105.56 134.08Z" fill="#FFF5F9"/>
  </g>`
}

function renderPletherLogotype(x: number, y: number, scale: number): string {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M48.96 36.67C48.96 52.97 39.3 58.7 27.9 58.7C20.28 58.7 14.16 56.24 10.32 51.38V76.09H0V15.29H10.32V21.88C14.16 17.1 20.28 14.56 27.9 14.56C39.3 14.56 48.96 20.36 48.96 36.66V36.67ZM38.7 36.67C38.7 28.19 33.66 24.93 24.48 24.93C15.3 24.93 10.32 28.19 10.32 36.67C10.32 45.15 15.3 48.34 24.48 48.34C33.66 48.34 38.7 45.08 38.7 36.67Z" fill="#FFF5F9"/>
    <path d="M63.42 0V57.97H53.16V0H63.42Z" fill="#FFF5F9"/>
    <path d="M105.18 42.68H115.38C113.04 53.55 104.28 58.69 91.2 58.69C78.12 58.69 67.32 52.31 67.32 36.66C67.32 21.01 77.46 14.56 91.8 14.56C105.24 14.56 115.98 20.14 115.98 39.56H77.82C78.96 46.37 84.36 48.62 91.2 48.62C98.04 48.62 102.6 47.03 105.18 42.68ZM78.19 31.67H105.01C103.27 25.66 98.23 23.99 91.75 23.99C84.73 23.99 79.81 25.66 78.19 31.67Z" fill="#FFF5F9"/>
    <path d="M136.33 25.65V37.97C136.33 46.23 137.65 48.33 143.89 48.33C147.13 48.33 148.93 48.33 153.07 47.61V57.61C149.65 58.33 145.75 58.7 141.01 58.7C131.89 58.7 126.01 54.57 126.01 45.15V25.66H116.71V15.3H123.37C124.83 15.3 126.01 14.12 126.01 12.66V2.91003H136.33V15.3H153.07V25.66H136.33V25.65Z" fill="#FFF5F9"/>
    <path d="M206.47 34.35L206.35 57.97H196.03V39.06C196.03 30 193.51 25.29 185.05 25.29C178.15 25.29 170.71 29.57 167.53 34.06V57.97H157.27V0H167.53V22.75C172.57 17.97 179.53 14.56 188.11 14.56C197.53 14.56 206.35 18.62 206.47 34.34V34.35Z" fill="#FFF5F9"/>
    <path d="M247.88 42.68H258.08C255.74 53.55 246.98 58.69 233.9 58.69C220.82 58.69 210.02 52.31 210.02 36.66C210.02 21.01 220.16 14.56 234.5 14.56C247.94 14.56 258.68 20.14 258.68 39.56H220.52C221.66 46.37 227.06 48.62 233.9 48.62C240.74 48.62 245.3 47.03 247.88 42.68ZM220.88 31.67H247.7C245.96 25.66 240.92 23.99 234.44 23.99C227.42 23.99 222.5 25.66 220.88 31.67Z" fill="#FFF5F9"/>
    <path d="M296.5 17.02V27.38C293.14 26.37 290.44 25.93 287.44 25.93C283.92 25.93 279.08 26.52 272.84 32.39V57.97H262.58V15.29H272.84V22.54C278.12 16.82 282.24 15.57 286.96 15.57C291.16 15.57 294.1 16.29 296.5 17.02Z" fill="#FFF5F9"/>
  </g>`
}

function renderInsightsLogotype(x: number, y: number, scale: number): string {
  return `<g transform="translate(${String(x)}, ${String(y)}) scale(${scale.toFixed(4)})">
    <path d="M0 15.29H5.15V57.97H0V15.29ZM0 0H5.15V5.5H0V0Z" fill="#FFAB96"/>
    <path d="M57.75 33.8V57.97H52.6V34.6C52.6 23.4 47.55 19.6 36.75 19.6C27.35 19.6 20.15 23.6 16.5 29.5V57.97H11.35V15.29H16.5V22.9C21.15 17.5 28.25 14.56 37.55 14.56C49.55 14.56 57.75 19.6 57.75 33.8Z" fill="#FFAB96"/>
    <path d="M62.15 44.6H67.4C68.35 50.6 74.25 53.75 84.55 53.75C94.95 53.75 101.35 51 101.35 45.8C101.35 41.2 97.55 39.6 83.95 38.4C69.15 37.1 63.45 33.7 63.45 26.4C63.45 18.6 71.45 14.56 84.05 14.56C96.35 14.56 104.25 18.4 105.45 26.6H100.2C99.15 21.3 93.45 19.5 84.05 19.5C74.45 19.5 68.7 21.8 68.7 26.1C68.7 30.4 72.65 32 86.05 33.2C100.95 34.5 106.65 37.9 106.65 45.6C106.65 54 98.55 58.7 84.55 58.7C71.15 58.7 63.15 54 62.15 44.6Z" fill="#FFAB96"/>
    <path d="M111.85 15.29H117V57.97H111.85V15.29ZM111.85 0H117V5.5H111.85V0Z" fill="#FFAB96"/>
    <path d="M163.35 15.29H168.5V55.2C168.5 70.6 159.8 76.7 145.4 76.7C132.5 76.7 124.8 72.1 123.4 63.4H128.65C129.9 69.2 135.6 71.8 145.4 71.8C156.8 71.8 163.35 67.6 163.35 55.6V48.8C159.4 55.2 152.4 58.7 143.6 58.7C131.6 58.7 122 52.6 122 36.66C122 20.7 131.6 14.56 143.6 14.56C152.4 14.56 159.4 18 163.35 24.4V15.29ZM127.25 36.66C127.25 48.8 134.1 53.75 144.8 53.75C155.6 53.75 163.35 48.8 163.35 36.66C163.35 24.5 155.6 19.55 144.8 19.55C134.1 19.55 127.25 24.5 127.25 36.66Z" fill="#FFAB96"/>
    <path d="M221.1 33.8V57.97H215.95V34.6C215.95 23.4 210.9 19.6 200.1 19.6C190.7 19.6 183.5 23.6 179.85 29.5V57.97H174.7V0H179.85V22.9C184.5 17.5 191.6 14.56 200.9 14.56C212.9 14.56 221.1 19.6 221.1 33.8Z" fill="#FFAB96"/>
    <path d="M237.75 20.3V42.4C237.75 51.2 240.2 53.75 247.7 53.75C251.1 53.75 253.7 53.6 256.9 52.9V57.8C253.6 58.4 250.4 58.7 246.7 58.7C236.9 58.7 232.6 54.4 232.6 43.4V20.3H223.3V15.29H230.4C231.61 15.29 232.6 14.3 232.6 13.09V2.91H237.75V15.29H256.9V20.3H237.75Z" fill="#FFAB96"/>
    <path d="M259.5 44.6H264.75C265.7 50.6 271.6 53.75 281.9 53.75C292.3 53.75 298.7 51 298.7 45.8C298.7 41.2 294.9 39.6 281.3 38.4C266.5 37.1 260.8 33.7 260.8 26.4C260.8 18.6 268.8 14.56 281.4 14.56C293.7 14.56 301.6 18.4 302.8 26.6H297.55C296.5 21.3 290.8 19.5 281.4 19.5C271.8 19.5 266.05 21.8 266.05 26.1C266.05 30.4 270 32 283.4 33.2C298.3 34.5 304 37.9 304 45.6C304 54 295.9 58.7 281.9 58.7C268.5 58.7 260.5 54 259.5 44.6Z" fill="#FFAB96"/>
  </g>`
}

function renderBrandLockup(): string {
  return `<g>
    ${renderPletherLogo(60, 48, 0.21)}
    ${renderPletherLogotype(120, 56, 0.41)}
    <line x1="258" y1="53" x2="258" y2="88" stroke="#ffab96" stroke-opacity="0.35" stroke-width="1.5" />
    ${renderInsightsLogotype(274, 56, 0.41)}
  </g>`
}

function renderEmbeddedFontStyle(): string {
  const rules: string[] = []
  if (uncutSans600Url.startsWith('data:')) {
    rules.push(`@font-face{font-family:'Uncut Sans';font-style:normal;font-weight:600;src:url('${uncutSans600Url}') format('woff2');}`)
  }
  if (uncutSans700Url.startsWith('data:')) {
    rules.push(`@font-face{font-family:'Uncut Sans';font-style:normal;font-weight:700;src:url('${uncutSans700Url}') format('woff2');}`)
  }
  return rules.length > 0 ? `<style>${rules.join('')}</style>` : ''
}

function pillWidth(label: string): number {
  return Math.round(Math.max(96, label.length * 10.5 + 32))
}

function renderPill(x: number, y: number, label: string, bg: string, border: string, fg: string): string {
  const width = pillWidth(label)
  return `<g>
    <rect x="${String(x)}" y="${String(y)}" width="${String(width)}" height="34" fill="${bg}" stroke="${border}" stroke-width="1.2" />
    <text x="${String(Math.round(x + width / 2))}" y="${String(y + 22)}" text-anchor="middle" fill="${fg}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="14" font-weight="700" letter-spacing="1.2">${escapeXml(label)}</text>
  </g>`
}

function formatShareCardUtc(iso: string | null | undefined): string {
  if (!iso) return '—'
  const date = new Date(iso)
  if (Number.isNaN(date.getTime())) return formatUtc(iso).replace(/\s+UTC$/, '')
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
  const day = String(date.getUTCDate()).padStart(2, '0')
  const mon = months[date.getUTCMonth()]
  const year = String(date.getUTCFullYear())
  const hh = String(date.getUTCHours()).padStart(2, '0')
  const mm = String(date.getUTCMinutes()).padStart(2, '0')
  return `${day} ${mon} ${year}, ${hh}:${mm}`
}

interface RibbonItem {
  label: string
  value: string
  accent?: string
  /** Optional status dot rendered to the left of the value. */
  dotColor?: string
  /** Optional domain-native SVG micro-visual rendered below/beside the value inside the column. */
  renderVisual?: (x: number, y: number, colW: number) => string
}

function fitStatFontSize(value: string, colW: number, maxSize: number): number {
  const usableW = Math.max(80, colW - 48)
  const charCount = Math.max(1, value.length)
  const fitted = Math.floor(usableW / (charCount * 0.64))
  return Math.min(maxSize, Math.max(14, fitted))
}

/**
 * Unified borderless hairline metric ribbon replacing separated boxed KPI cards.
 * Uses a single translucent band with subtle top/bottom hairlines and vertical column dividers.
 */
function renderMetricRibbon(items: RibbonItem[], y: number): string {
  const totalW = 1080
  const height = 96
  const count = items.length
  const colW = totalW / count

  const colsSvg = items
    .map((item, idx) => {
      const x = Math.round(60 + idx * colW)
      const width = Math.round(colW)
      const divider =
        idx > 0
          ? `<line x1="${String(x)}" y1="${String(y + 18)}" x2="${String(x)}" y2="${String(y + height - 18)}" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />`
          : ''
      const labelSvg = `<text x="${String(x + 24)}" y="${String(y + 30)}" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="12" font-weight="600" letter-spacing="1.2">${escapeXml(item.label.toUpperCase())}</text>`

      if (item.renderVisual) {
        return `<g>${divider}${labelSvg}${item.renderVisual(x + 24, y + 44, width - 48)}</g>`
      }

      const fontSize = fitStatFontSize(item.value, width - (item.dotColor ? 24 : 0), 23)
      const valueX = item.dotColor ? x + 44 : x + 24
      const dotSvg = item.dotColor
        ? `<circle cx="${String(x + 29)}" cy="${String(y + 60)}" r="4.5" fill="${item.dotColor}" />`
        : ''
      return `<g>
        ${divider}
        ${labelSvg}
        ${dotSvg}
        <text x="${String(valueX)}" y="${String(y + 68)}" fill="${item.accent ?? '#fff5f9'}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(fontSize)}" font-weight="700">${escapeXml(item.value)}</text>
      </g>`
    })
    .join('')

  return `<g>
    <rect x="60" y="${String(y)}" width="${String(totalW)}" height="${String(height)}" fill="#3b212d" fill-opacity="0.36" />
    <line x1="60" y1="${String(y)}" x2="1140" y2="${String(y)}" stroke="#ffab96" stroke-opacity="0.28" stroke-width="1" />
    <line x1="60" y1="${String(y + height)}" x2="1140" y2="${String(y + height)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
    ${colsSvg}
  </g>`
}

function renderFxSessionPips(activeDays: number, activeColor: string): (x: number, y: number, w: number) => string {
  const clamped = Math.max(0, Math.min(5, Math.round(activeDays)))
  const labels = ['M', 'T', 'W', 'T', 'F']
  return (x, y) => {
    const pipW = 24
    const pipH = 22
    const gap = 6
    const pips = labels
      .map((day, idx) => {
        const px = x + idx * (pipW + gap)
        const active = idx < clamped
        return `<g>
          <rect x="${String(px)}" y="${String(y + 4)}" width="${String(pipW)}" height="${String(pipH)}" fill="${active ? activeColor : '#250917'}" fill-opacity="${active ? '0.2' : '0.6'}" stroke="${active ? activeColor : '#ffab96'}" stroke-opacity="${active ? '0.85' : '0.24'}" stroke-width="1.2" />
          <text x="${String(px + pipW / 2)}" y="${String(y + 19)}" text-anchor="middle" fill="${active ? activeColor : '#aa98a0'}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="11" font-weight="700">${day}</text>
        </g>`
      })
      .join('')
    const textX = x + 5 * (pipW + gap) + 10
    return `${pips}<text x="${String(textX)}" y="${String(y + 21)}" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="20" font-weight="700">${String(clamped)} / 5</text>`
  }
}

function renderExcursionMicroBar(
  mfeRaw: string,
  maeRaw: string,
  mfeText: string,
  maeText: string,
): (x: number, y: number, w: number) => string {
  const mfeMag = /^-?\d+$/.test(mfeRaw) ? Math.abs(Number(BigInt(mfeRaw))) : 0
  const maeMag = /^-?\d+$/.test(maeRaw) ? Math.abs(Number(BigInt(maeRaw))) : 0
  const total = mfeMag + maeMag
  const mfeRatio = total > 0 ? Math.max(0.08, Math.min(0.92, mfeMag / total)) : 0.5
  return (x, y, w) => {
    const barW = Math.max(80, w)
    const greenW = Math.round(barW * mfeRatio)
    const orangeW = Math.max(0, barW - greenW)
    const combined = `${mfeText} / ${maeText}`
    const fontSize = fitStatFontSize(combined, w + 48, 17)
    return `
      <text x="${String(x)}" y="${String(y + 16)}" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(fontSize)}" font-weight="700">${escapeXml(combined)}</text>
      <rect x="${String(x)}" y="${String(y + 27)}" width="${String(barW)}" height="6" fill="#250917" stroke="#ffab96" stroke-opacity="0.22" stroke-width="0.8" />
      <rect x="${String(x)}" y="${String(y + 27)}" width="${String(greenW)}" height="6" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(x + greenW)}" y="${String(y + 27)}" width="${String(orangeW)}" height="6" fill="#ff572d" fill-opacity="0.85" />
    `
  }
}

function renderTierBadge(tier: Tier | null | undefined, cx: number, cy: number): string {
  const officialPaths = getOfficialBadgePaths(tier)
  if (!officialPaths || !tier) return ''

  const palette = resolveTierPalette(tier)
  const size = 188
  const scale = size / 166
  const left = Math.round(cx - size / 2)
  const top = Math.round(cy - size / 2)

  return `<g>
    <circle cx="${String(cx)}" cy="${String(cy)}" r="108" fill="${palette.glow}" fill-opacity="0.14" />
    <circle cx="${String(cx)}" cy="${String(cy)}" r="98" fill="none" stroke="${palette.primary}" stroke-opacity="0.45" stroke-width="1.5" />
    <g transform="translate(${String(left)}, ${String(top)}) scale(${scale.toFixed(4)})">
      ${officialPaths}
    </g>
    <text x="${String(cx)}" y="${String(cy + 130)}" text-anchor="middle" fill="${palette.primary}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="18" font-weight="700" letter-spacing="3.2">${escapeXml(tier.toUpperCase())}</text>
  </g>`
}

function formatCompactUsdValue(dollars: number): string {
  if (!Number.isFinite(dollars)) return '—'
  const abs = Math.abs(dollars)
  const sign = dollars < 0 ? '-' : ''
  if (abs >= 1_000_000_000) return `${sign}${(abs / 1_000_000_000).toFixed(2)}B`
  if (abs >= 1_000_000) return `${sign}${(abs / 1_000_000).toFixed(2)}M`
  if (abs >= 1_000) return `${sign}${(abs / 1_000).toFixed(2)}K`
  return `${sign}${abs.toFixed(2)}`
}

function formatMonthDayYear(isoOrUnix: string | number | null | undefined): string | null {
  if (isoOrUnix == null) return null
  const date = typeof isoOrUnix === 'number' ? new Date(isoOrUnix * 1000) : new Date(isoOrUnix)
  if (Number.isNaN(date.getTime())) return null
  const months = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sep', 'Oct', 'Nov', 'Dec']
  return `${String(date.getUTCDate())} ${months[date.getUTCMonth()]} ${String(date.getUTCFullYear())}`
}

function renderLifetimeBalanceChart(
  balancePoints: AccountBalancePoint[] | undefined,
  fallbackValues: number[] | undefined,
): { svg: string; accent: string; startLabel: string | null } {
  const boxX = 532
  const boxY = 132
  const boxW = 608
  const boxH = 252
  const plotX = boxX + 22
  const plotY = boxY + 52
  const plotW = boxW - 44
  const plotH = 146

  const normalized: { ts: number; val: number }[] =
    balancePoints && balancePoints.length > 0
      ? [...balancePoints]
          .map((pt) => ({ ts: pt.timestamp, val: Number(pt.balanceAssets) / 1_000_000 }))
          .filter((pt) => Number.isFinite(pt.ts) && Number.isFinite(pt.val))
          .sort((a, b) => a.ts - b.ts)
      : (fallbackValues ?? [])
          .filter((v) => Number.isFinite(v))
          .map((val, idx) => ({ ts: idx, val }))

  if (normalized.length < 2) {
    const emptySvg = `<g>
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.52" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="13" font-weight="700" letter-spacing="1.3">LIFE-LONG BALANCE</text>
      <text x="${String(Math.round(boxX + boxW / 2))}" y="${String(Math.round(boxY + boxH / 2 + 10))}" text-anchor="middle" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="15" font-weight="500">Awaiting life-long balance history</text>
    </g>`
    return { svg: emptySvg, accent: '#ffab96', startLabel: null }
  }

  const start = normalized[0]
  const end = normalized[normalized.length - 1]
  const stroke = end.val < start.val ? '#ff572d' : '#00ff99'
  const vals = normalized.map((pt) => pt.val)
  const rawMin = Math.min(...vals)
  const rawMax = Math.max(...vals)
  const span = rawMax - rawMin
  const pad = span === 0 ? Math.max(rawMax * 0.08, 10) : span * 0.14
  const minVal = Math.max(0, rawMin - pad)
  const maxVal = rawMax + pad
  const rangeVal = Math.max(maxVal - minVal, 1)

  const minTs = start.ts
  const maxTs = end.ts
  const tsSpan = Math.max(maxTs - minTs, 1)
  const useTimestamps = balancePoints != null && balancePoints.length >= 2 && maxTs > minTs

  const coords = normalized.map((pt, idx) => {
    const xRatio = useTimestamps ? (pt.ts - minTs) / tsSpan : idx / (normalized.length - 1)
    const x = plotX + xRatio * plotW
    const y = plotY + (1 - (pt.val - minVal) / rangeVal) * plotH
    return { x, y }
  })

  const linePath = coords
    .map((pt, idx) =>
      idx === 0
        ? `M${pt.x.toFixed(1)},${pt.y.toFixed(1)}`
        : `H${pt.x.toFixed(1)} V${pt.y.toFixed(1)}`,
    )
    .join(' ')
  const areaPath = `${linePath} L${coords[coords.length - 1].x.toFixed(1)},${String(plotY + plotH)} L${coords[0].x.toFixed(1)},${String(plotY + plotH)} Z`
  const baselineY = plotY + (1 - (start.val - minVal) / rangeVal) * plotH
  const lastPt = coords[coords.length - 1]
  const pointDots =
    coords.length <= 45
      ? coords
          .slice(0, -1)
          .map(
            (pt) =>
              `<circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="2.6" fill="#ffab96" fill-opacity="0.8" stroke="#250917" stroke-width="1" />`,
          )
          .join('')
      : ''

  const delta = end.val - start.val
  const pctStr =
    start.val > 0
      ? `${delta >= 0 ? '+' : ''}${((delta / start.val) * 100).toFixed(2)}%`
      : null
  const rangeHeader = `${formatCompactUsdValue(start.val)} → ${formatCompactUsdValue(end.val)} USDG`
  const headerRight = pctStr ? `${pctStr} · ${rangeHeader}` : rangeHeader

  const startDate = useTimestamps ? formatMonthDayYear(start.ts) : null
  const endDate = useTimestamps ? formatMonthDayYear(end.ts) : null

  const svg = `<g>
    <defs>
      <linearGradient id="acct-bal-area" x1="0" y1="0" x2="0" y2="1">
        <stop offset="0%" stop-color="${stroke}" stop-opacity="0.28" />
        <stop offset="100%" stop-color="${stroke}" stop-opacity="0.02" />
      </linearGradient>
    </defs>
    <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.52" stroke="#ffab96" stroke-opacity="0.26" stroke-width="1" />
    <text x="${String(plotX)}" y="${String(boxY + 30)}" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="13" font-weight="700" letter-spacing="1.3">LIFE-LONG BALANCE</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + 30)}" text-anchor="end" fill="${stroke}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="13" font-weight="700">${escapeXml(headerRight)}</text>
    <line x1="${String(plotX)}" y1="${String(plotY)}" x2="${String(plotX + plotW)}" y2="${String(plotY)}" stroke="#ffab96" stroke-opacity="0.1" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${String(Math.round(plotY + plotH / 2))}" x2="${String(plotX + plotW)}" y2="${String(Math.round(plotY + plotH / 2))}" stroke="#ffab96" stroke-opacity="0.1" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${String(plotY + plotH)}" x2="${String(plotX + plotW)}" y2="${String(plotY + plotH)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
    <line x1="${String(plotX)}" y1="${baselineY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${baselineY.toFixed(1)}" stroke="#aa98a0" stroke-opacity="0.38" stroke-width="1" stroke-dasharray="4 4" />
    <path d="${areaPath}" fill="url(#acct-bal-area)" />
    <path d="${linePath}" fill="none" stroke="${stroke}" stroke-width="2.6" stroke-linejoin="round" stroke-linecap="round" />
    ${pointDots}
    <circle cx="${lastPt.x.toFixed(1)}" cy="${lastPt.y.toFixed(1)}" r="9" fill="${stroke}" fill-opacity="0.22" />
    <circle cx="${lastPt.x.toFixed(1)}" cy="${lastPt.y.toFixed(1)}" r="4.5" fill="${stroke}" />
    <text x="${String(plotX)}" y="${String(plotY + 14)}" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="11">High ${escapeXml(formatCompactUsdValue(rawMax))}</text>
    <text x="${String(plotX)}" y="${String(plotY + plotH - 6)}" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="11">Low ${escapeXml(formatCompactUsdValue(rawMin))}</text>
    <text x="${String(plotX)}" y="${String(boxY + boxH - 18)}" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12">${escapeXml(startDate ?? 'Start')}</text>
    <text x="${String(plotX + plotW)}" y="${String(boxY + boxH - 18)}" text-anchor="end" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12">${escapeXml(endDate ? `${endDate} · Live` : 'Live')}</text>
  </g>`

  return { svg, accent: stroke, startLabel: startDate }
}

const PLXY_DISPLAY_CAP = 200_000_000n

function parseOracleDisplayPrice(raw: string | null | undefined): number | null {
  if (!raw) return null
  const trimmed = raw.trim()
  if (/^\d+$/.test(trimmed)) {
    const units = BigInt(trimmed)
    if (units > 0n && units < PLXY_DISPLAY_CAP) {
      return Number(PLXY_DISPLAY_CAP - units) / 1e8
    }
    return null
  }
  const parsed = Number(trimmed)
  if (Number.isFinite(parsed) && parsed > 0 && parsed < 2) {
    return parsed
  }
  return null
}

function parseOracleTimestampSec(value: string | number | null | undefined): number | null {
  if (value == null) return null
  if (typeof value === 'number') {
    if (!Number.isFinite(value) || value <= 0) return null
    return value > 1e11 ? Math.floor(value / 1000) : Math.floor(value)
  }
  const trimmed = value.trim()
  if (!trimmed) return null
  if (/^\d+$/.test(trimmed)) {
    const num = Number(trimmed)
    if (!Number.isFinite(num) || num <= 0) return null
    return num > 1e11 ? Math.floor(num / 1000) : Math.floor(num)
  }
  const ms = Date.parse(trimmed)
  if (Number.isNaN(ms) || ms <= 0) return null
  return Math.floor(ms / 1000)
}

function downsampleSeries<T>(points: T[], maxPoints: number): T[] {
  if (points.length <= maxPoints || maxPoints < 2) return points
  const out: T[] = []
  const lastIdx = points.length - 1
  for (let i = 0; i < maxPoints; i += 1) {
    const idx = i === maxPoints - 1 ? lastIdx : Math.round((i * lastIdx) / (maxPoints - 1))
    out.push(points[idx])
  }
  return out
}

function buildSmoothCurvePath(coords: { x: number; y: number }[]): string {
  if (coords.length === 0) return ''
  if (coords.length === 1) return `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`
  if (coords.length === 2) {
    return `M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)} L${coords[1].x.toFixed(1)},${coords[1].y.toFixed(1)}`
  }

  const n = coords.length
  const slopes: number[] = []
  for (let i = 0; i < n - 1; i += 1) {
    const dx = coords[i + 1].x - coords[i].x
    slopes.push(dx > 0 ? (coords[i + 1].y - coords[i].y) / dx : 0)
  }

  const tangents: number[] = new Array<number>(n).fill(0)
  tangents[0] = slopes[0]
  tangents[n - 1] = slopes[n - 2]
  for (let i = 1; i < n - 1; i += 1) {
    const prev = slopes[i - 1]
    const next = slopes[i]
    if (prev * next <= 0) {
      tangents[i] = 0
    } else {
      const avg = (prev + next) / 2
      const limit = 3 * Math.min(Math.abs(prev), Math.abs(next))
      tangents[i] = Math.sign(avg) * Math.min(Math.abs(avg), limit)
    }
  }

  const parts = [`M${coords[0].x.toFixed(1)},${coords[0].y.toFixed(1)}`]
  for (let i = 0; i < n - 1; i += 1) {
    const p0 = coords[i]
    const p1 = coords[i + 1]
    const dx = p1.x - p0.x
    const cp1x = p0.x + dx / 3
    const cp1y = p0.y + (tangents[i] * dx) / 3
    const cp2x = p1.x - dx / 3
    const cp2y = p1.y - (tangents[i + 1] * dx) / 3
    parts.push(
      `C${cp1x.toFixed(1)},${cp1y.toFixed(1)} ${cp2x.toFixed(1)},${cp2y.toFixed(1)} ${p1.x.toFixed(1)},${p1.y.toFixed(1)}`,
    )
  }
  return parts.join(' ')
}

function renderOracle24hChart(
  priceHistory24h: OracleSharePricePoint[] | undefined,
  currentBasketPrice: string,
  observedAt: string,
  accentOverride?: string | null,
): string {
  const plotX = 600
  const plotY = 180
  const plotW = 540
  const plotH = 172

  const byTimestamp = new Map<number, number>()
  for (const pt of priceHistory24h ?? []) {
    const ts = parseOracleTimestampSec(pt.timestamp)
    const val = parseOracleDisplayPrice(pt.basketPrice)
    if (ts != null && val != null) {
      byTimestamp.set(ts, val)
    }
  }

  const currentTs = parseOracleTimestampSec(observedAt)
  const currentVal = parseOracleDisplayPrice(currentBasketPrice)
  const sorted = [...byTimestamp.entries()]
    .sort((a, b) => a[0] - b[0])
    .map(([ts, val]) => ({ ts, val }))

  if (sorted.length > 0 && currentTs != null && currentVal != null) {
    const last = sorted[sorted.length - 1]
    if (currentTs > last.ts) {
      sorted.push({ ts: currentTs, val: currentVal })
    } else if (currentTs === last.ts) {
      sorted[sorted.length - 1] = { ts: currentTs, val: currentVal }
    }
  }

  const points = downsampleSeries(sorted, 120)
  if (points.length < 2) return ''

  const start = points[0]
  const end = points[points.length - 1]
  const stroke = accentOverride ?? (end.val < start.val ? '#ff572d' : '#00ff99')

  let minIdx = 0
  let maxIdx = 0
  for (let i = 1; i < points.length; i += 1) {
    if (points[i].val < points[minIdx].val) minIdx = i
    if (points[i].val > points[maxIdx].val) maxIdx = i
  }
  const rawMin = points[minIdx].val
  const rawMax = points[maxIdx].val
  const span = rawMax - rawMin
  const pad = span === 0 ? Math.max(rawMax * 0.002, 0.001) : span * 0.14
  const minVal = rawMin - pad
  const maxVal = rawMax + pad
  const rangeVal = Math.max(maxVal - minVal, 1e-6)

  const minTs = start.ts
  const maxTs = end.ts
  const tsSpan = maxTs - minTs

  const coords = points.map((pt, idx) => {
    const xRatio = tsSpan > 0 ? (pt.ts - minTs) / tsSpan : idx / (points.length - 1)
    const x = plotX + xRatio * plotW
    const y = plotY + (1 - (pt.val - minVal) / rangeVal) * plotH
    return { x, y }
  })

  const linePath = buildSmoothCurvePath(coords)
  const areaPath = `${linePath} L${coords[coords.length - 1].x.toFixed(1)},${String(plotY + plotH)} L${coords[0].x.toFixed(1)},${String(plotY + plotH)} Z`
  const baselineY = plotY + (1 - (start.val - minVal) / rangeVal) * plotH
  const lastIdx = coords.length - 1
  const highPt = coords[maxIdx]
  const lowPt = coords[minIdx]

  const resolveAnchor = (px: number): { x: number; anchor: 'start' | 'middle' | 'end' } => {
    if (px <= plotX + 40) return { x: plotX, anchor: 'start' }
    if (px >= plotX + plotW - 40) return { x: plotX + plotW, anchor: 'end' }
    return { x: px, anchor: 'middle' }
  }

  const highText = rawMax.toFixed(4)
  const lowText = rawMin.toFixed(4)
  const highPos = resolveAnchor(highPt.x)
  const lowPos = resolveAnchor(lowPt.x)
  const highLabelY = Math.max(166, highPt.y - 20)
  const lowLabelY = Math.min(386, lowPt.y + 31)

  const dotIndices = new Set<number>([lastIdx])
  if (highText !== lowText) {
    dotIndices.add(maxIdx)
    dotIndices.add(minIdx)
  }
  const dotsSvg = [...dotIndices]
    .map((idx) => {
      const pt = coords[idx]
      return `<circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="11" fill="${stroke}" fill-opacity="0.18" />
    <circle cx="${pt.x.toFixed(1)}" cy="${pt.y.toFixed(1)}" r="4.5" fill="${stroke}" />`
    })
    .join('\n    ')

  const calloutsSvg =
    highText !== lowText
      ? `<text x="${highPos.x.toFixed(1)}" y="${highLabelY.toFixed(1)}" text-anchor="${highPos.anchor}" fill="${stroke}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="18" font-weight="700">${escapeXml(highText)}</text>
    <text x="${lowPos.x.toFixed(1)}" y="${lowLabelY.toFixed(1)}" text-anchor="${lowPos.anchor}" fill="${stroke}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="18" font-weight="700">${escapeXml(lowText)}</text>`
      : `<text x="${String(Math.round(plotX + plotW / 2))}" y="${(highPt.y - 16).toFixed(1)}" text-anchor="middle" fill="${stroke}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="18" font-weight="700">${escapeXml(highText)}</text>`

  const peakOnRight = highPt.x >= plotX + plotW / 2
  const tagX = peakOnRight ? plotX : plotX + plotW
  const tagAnchor = peakOnRight ? 'start' : 'end'

  return `<g data-chart="oracle-24h">
    <defs>
      <linearGradient id="oracle-24h-area" x1="0" y1="0" x2="0" y2="1">
        <stop offset="0%" stop-color="${stroke}" stop-opacity="0.22" />
        <stop offset="72%" stop-color="${stroke}" stop-opacity="0.05" />
        <stop offset="100%" stop-color="${stroke}" stop-opacity="0" />
      </linearGradient>
    </defs>
    <text x="${String(tagX)}" y="156" text-anchor="${tagAnchor}" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="14" font-weight="700" letter-spacing="1.4">24H</text>
    <line x1="${String(plotX)}" y1="${baselineY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${baselineY.toFixed(1)}" stroke="#aa98a0" stroke-opacity="0.22" stroke-width="1" stroke-dasharray="3 5" />
    <path d="${areaPath}" fill="url(#oracle-24h-area)" />
    <path d="${linePath}" fill="none" stroke="${stroke}" stroke-width="3.2" stroke-linejoin="round" stroke-linecap="round" />
    ${dotsSvg}
    ${calloutsSvg}
  </g>`
}

function wrapCardLines(text: string, maxChars: number, maxLines: number): string[] {
  const words = text.trim().split(/\s+/).filter(Boolean)
  if (words.length === 0 || maxLines <= 0) return []
  const lines: string[] = []
  let current = ''
  let truncated = false

  for (const word of words) {
    const candidate = current ? `${current} ${word}` : word
    if (candidate.length <= maxChars) {
      current = candidate
    } else if (!current) {
      if (lines.length === maxLines - 1) {
        current = `${word.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`
        truncated = true
        break
      }
      lines.push(`${word.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`)
      current = ''
    } else if (lines.length === maxLines - 1) {
      truncated = true
      break
    } else {
      lines.push(current)
      current = word
    }
  }

  if (current) {
    if (truncated) {
      const trimmed =
        current.length >= maxChars
          ? current.slice(0, Math.max(1, maxChars - 1)).trimEnd()
          : current.trimEnd()
      lines.push(trimmed.endsWith('…') ? trimmed : `${trimmed}…`)
    } else if (current.length > maxChars) {
      lines.push(`${current.slice(0, Math.max(1, maxChars - 1)).trimEnd()}…`)
    } else {
      lines.push(current)
    }
  }

  return lines.slice(0, maxLines)
}

function renderSummaryRightVisual(
  series: (number | null)[] | undefined,
  longOiRaw: string | null | undefined,
  shortOiRaw: string | null | undefined,
  accent: string,
  badDebtVerifiedZero = false,
): string {
  const boxX = 630
  const boxW = 510
  const validVals = (series ?? []).map((v) => (v != null && Number.isFinite(v) && v >= 0 ? v : 0))
  const hasBars = validVals.length >= 2 && validVals.some((v) => v > 0)

  let barsSvg = ''
  if (hasBars) {
    const bars = validVals.slice(-14)
    const maxVal = Math.max(...bars, 1)
    const chartY = 198
    const chartH = 104
    const gap = 8
    const barW = Math.max(10, Math.floor((boxW - gap * (bars.length - 1)) / bars.length))
    const totalBarsW = bars.length * barW + (bars.length - 1) * gap
    const startX = boxX + (boxW - totalBarsW)
    const rects = bars
      .map((v, idx) => {
        const h = Math.max(4, Math.round((v / maxVal) * chartH))
        const x = startX + idx * (barW + gap)
        const y = chartY + chartH - h
        const isLast = idx === bars.length - 1
        return `<rect x="${String(x)}" y="${String(y)}" width="${String(barW)}" height="${String(h)}" fill="${accent}" fill-opacity="${isLast ? '0.95' : '0.45'}" />`
      })
      .join('')
    barsSvg = `
      <text x="${String(boxX)}" y="182" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700" letter-spacing="1.2">RECENT ACTIVITY CADENCE</text>
      <line x1="${String(boxX)}" y1="${String(chartY + chartH)}" x2="${String(boxX + boxW)}" y2="${String(chartY + chartH)}" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1" />
      ${rects}
    `
  }

  const longMag = longOiRaw && /^\d+$/.test(longOiRaw) ? Number(BigInt(longOiRaw)) : 0
  const shortMag = shortOiRaw && /^\d+$/.test(shortOiRaw) ? Number(BigInt(shortOiRaw)) : 0
  const oiTotal = longMag + shortMag
  const oiBarY = hasBars ? 344 : 254
  let oiSvg = ''
  if (oiTotal > 0) {
    const longPct = (longMag / oiTotal) * 100
    const shortPct = 100 - longPct
    const longW = Math.max(8, Math.min(boxW - 8, Math.round((boxW * longPct) / 100)))
    const shortW = Math.max(0, boxW - longW)
    oiSvg = `
      <text x="${String(boxX)}" y="${String(oiBarY - 12)}" fill="#00ff99" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="13" font-weight="700">LONG ${longPct.toFixed(0)}%</text>
      <text x="${String(boxX + boxW)}" y="${String(oiBarY - 12)}" text-anchor="end" fill="#ff572d" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="13" font-weight="700">SHORT ${shortPct.toFixed(0)}%</text>
      <rect x="${String(boxX)}" y="${String(oiBarY)}" width="${String(boxW)}" height="12" fill="#1b0711" stroke="#ffab96" stroke-opacity="0.25" stroke-width="1" />
      <rect x="${String(boxX)}" y="${String(oiBarY)}" width="${String(longW)}" height="12" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(boxX + longW)}" y="${String(oiBarY)}" width="${String(shortW)}" height="12" fill="#ff572d" fill-opacity="0.85" />
    `
  } else if (!hasBars) {
    const headline = badDebtVerifiedZero ? '0 BAD DEBT · 0 ADL' : 'O(1) SOLVENCY GATE'
    oiSvg = `
      <rect x="${String(boxX)}" y="196" width="${String(boxW)}" height="156" fill="#3b212d" fill-opacity="0.32" stroke="${accent}" stroke-opacity="0.3" stroke-width="1.2" />
      <text x="${String(boxX + 26)}" y="240" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="13" font-weight="700" letter-spacing="1.2">SOLVENCY INVARIANT</text>
      <text x="${String(boxX + 26)}" y="286" fill="#00ff99" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="30" font-weight="800">${headline}</text>
      <text x="${String(boxX + 26)}" y="324" fill="#d8cbd0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="500">Every position bounded at entry by O(1) pool reserve gate</text>
    `
  }

  return `<g data-chart="trading-summary">${barsSvg}${oiSvg}</g>`
}

function renderReferralFooterCallout(
  referralCode: string,
  networkName: string,
  footerRight: string,
): string {
  const displayUrl = formatShareCardReferralDisplayUrl(referralCode, networkName)
  const fontSize = displayUrl.length > 42 ? 12 : displayUrl.length > 32 ? 13 : 14
  const tagW = 46
  const urlW = Math.round(displayUrl.length * fontSize * 0.65 + 28)
  const totalW = Math.min(600, tagW + urlW)
  const boxX = 1140 - totalW
  return `<g data-referral-badge="true">
      <text x="1140" y="534" text-anchor="end" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="600">${escapeXml(footerRight)}</text>
      <rect x="${String(boxX)}" y="546" width="${String(totalW)}" height="34" fill="#3b212d" fill-opacity="0.9" stroke="#ffab96" stroke-opacity="0.72" stroke-width="1.2" />
      <rect x="${String(boxX)}" y="546" width="${String(tagW)}" height="34" fill="#ff572d" />
      <text x="${String(boxX + Math.round(tagW / 2))}" y="567" text-anchor="middle" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="11" font-weight="700" letter-spacing="1.2">REF</text>
      <text x="1126" y="568" text-anchor="end" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(fontSize)}" font-weight="700">${escapeXml(displayUrl)}</text>
    </g>`
}

function renderFrame(
  accentGlow: string,
  eyebrow: string,
  networkName: string,
  releaseVersion: string | null | undefined,
  traderLabel: string,
  account: string | null,
  footerPrefix: string | null,
  bodySvg: string,
  footerSubLabel?: string,
  frameOptions?: { topAccentBar?: string; referralCode?: string | null },
): string {
  const topAccentBar = frameOptions?.topAccentBar
  const referralCode = frameOptions?.referralCode ?? null
  const networkTag = releaseVersion ? `${networkName} · ${releaseVersion}` : networkName
  const footerRight = footerPrefix ? `${footerPrefix} · ${networkTag}` : networkTag
  const validReferralCode = normalizeShareCardReferralCode(referralCode)
  const footerRightSvg = validReferralCode
    ? renderReferralFooterCallout(validReferralCode, networkName, footerRight)
    : `<text x="1140" y="570" text-anchor="end" fill="#ffab96" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="15" font-weight="600">${escapeXml(footerRight)}</text>`
  const footerLeftSvg = account
    ? `<g transform="translate(60, 552)">${buildAddressAvatarInnerSvg(account)}</g>
  <text x="96" y="570" fill="#fff5f9" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="700">${escapeXml(traderLabel)}</text>
  <text x="${String(96 + Math.min(400, traderLabel.length * 11 + 24))}" y="570" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="15">${escapeXml(shortAddress(account))}</text>`
    : `<circle cx="66" cy="564" r="5" fill="${accentGlow}" />
  <text x="82" y="570" fill="#fff5f9" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="700">${escapeXml(traderLabel)}</text>
  ${footerSubLabel ? `<text x="${String(82 + Math.min(360, traderLabel.length * 10.5 + 22))}" y="570" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="15">${escapeXml(footerSubLabel)}</text>` : ''}`
  return `<svg xmlns="http://www.w3.org/2000/svg" width="${String(SHARE_CARD_WIDTH)}" height="${String(SHARE_CARD_HEIGHT)}" viewBox="0 0 ${String(SHARE_CARD_WIDTH)} ${String(SHARE_CARD_HEIGHT)}">
  <defs>
    ${renderEmbeddedFontStyle()}
    <linearGradient id="bg-grad" x1="0" y1="0" x2="1" y2="1">
      <stop offset="0%" stop-color="#19040f" />
      <stop offset="55%" stop-color="#250917" />
      <stop offset="100%" stop-color="#2f0d1e" />
    </linearGradient>
    <radialGradient id="ambient-glow" cx="80%" cy="18%" r="55%">
      <stop offset="0%" stop-color="${accentGlow}" stop-opacity="0.26" />
      <stop offset="100%" stop-color="${accentGlow}" stop-opacity="0" />
    </radialGradient>
    <pattern id="grid-lines" width="48" height="48" patternUnits="userSpaceOnUse">
      <path d="M 48 0 L 0 0 0 48" fill="none" stroke="#ffab96" stroke-opacity="0.06" stroke-width="1" />
    </pattern>
  </defs>
  <rect width="${String(SHARE_CARD_WIDTH)}" height="${String(SHARE_CARD_HEIGHT)}" fill="url(#bg-grad)" />
  <rect width="${String(SHARE_CARD_WIDTH)}" height="${String(SHARE_CARD_HEIGHT)}" fill="url(#grid-lines)" />
  <rect width="${String(SHARE_CARD_WIDTH)}" height="${String(SHARE_CARD_HEIGHT)}" fill="url(#ambient-glow)" />
  ${topAccentBar ? `<rect x="0" y="0" width="${String(SHARE_CARD_WIDTH)}" height="6" fill="${topAccentBar}" />` : ''}

  <g transform="translate(600, 315) scale(1.0345) translate(-600, -315)">
    ${renderBrandLockup()}
    ${eyebrow ? `<text x="1140" y="76" text-anchor="end" fill="#ffab96" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="14" font-weight="700" letter-spacing="1.6">${escapeXml(eyebrow.toUpperCase())}</text>` : ''}

    ${bodySvg}

    ${footerLeftSvg}
    ${footerRightSvg}
  </g>
</svg>`
}

export function buildShareCardSvg(data: ShareCardData, options?: ShareCardRenderOptions): string {
  const referralCode = options?.referralCode ?? null
  if (data.kind === 'macro_matrix') {
    return buildMacroMatrixCardSvg(data, renderEmbeddedFontStyle())
  }
  if (data.kind === 'macro_recap') {
    return buildMacroRecapCardSvg(data, renderEmbeddedFontStyle())
  }
  if (data.kind === 'trade') {
    const pnl = formatSignedUsdg(data.realizedPnlAssets)
    const color = toneHex(pnl.tone)
    const roi = computeRoePercent(data.realizedPnlAssets, data.notionalAssets)
    const sideText = data.side ? data.side.toUpperCase() : 'PERP'
    const sideBg = data.side === 'short' ? '#ff572d26' : '#00ff9922'
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99'
    const stats: RibbonItem[] = [
      { label: 'Close price', value: data.price ? formatPrice(data.price) : '—' },
      { label: 'Quantity closed', value: data.sizeDelta ? formatPlxyQuantity(data.sizeDelta) : '—' },
      { label: 'Notional', value: data.notionalAssets ? formatCompactAssets(data.notionalAssets) : '—' },
      { label: 'Executed (UTC)', value: formatShareCardUtc(data.occurredAt) },
    ]
    const body = `
      ${renderPill(60, 134, data.market, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `CLOSED ${sideText}`, sideBg, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">REALIZED PNL</text>
      <text x="60" y="308" fill="${color}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="76" font-weight="800">${escapeXml(pnl.text)}</text>
      ${roi ? `<text x="60" y="358" fill="${color}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="24" font-weight="700">${escapeXml(roi)} on notional</text>` : ''}
      ${renderMetricRibbon(stats, 412)}
    `
    const footerPrefix = data.txHash ? `tx ${shortAddress(data.txHash)}` : null
    return renderFrame(color, 'Closed Position Receipt', data.networkName, data.releaseVersion, data.traderLabel, data.account, footerPrefix, body, undefined, { referralCode })
  }

  if (data.kind === 'open_trade') {
    const sideText = data.side ? data.side.toUpperCase() : 'PERP'
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99'
    const sideBg = data.side === 'short' ? '#ff572d26' : '#00ff9922'
    const heroText = data.notionalAssets
      ? formatAssets(data.notionalAssets)
      : data.sizeDelta
        ? formatPlxyQuantity(data.sizeDelta)
        : 'Position Opened'
    const heroFontSize = heroText.length <= 15 ? 72 : heroText.length <= 20 ? 58 : 48
    const stats: RibbonItem[] = [
      { label: 'Entry price', value: data.price ? formatPrice(data.price) : '—' },
      { label: 'Quantity opened', value: data.sizeDelta ? formatPlxyQuantity(data.sizeDelta) : '—' },
      { label: 'Executed (UTC)', value: formatShareCardUtc(data.occurredAt) },
    ]
    const body = `
      ${renderPill(60, 134, data.market, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `OPENED ${sideText}`, sideBg, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">${data.notionalAssets ? 'NOTIONAL EXPOSURE' : 'OPENED POSITION'}</text>
      <text x="60" y="308" fill="${sideFg}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(heroFontSize)}" font-weight="800">${escapeXml(heroText)}</text>
      <text x="60" y="358" fill="#d8cbd0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="20" font-weight="600">Verified on-chain perpetual fill</text>
      ${renderMetricRibbon(stats, 412)}
    `
    const footerPrefix = data.txHash ? `tx ${shortAddress(data.txHash)}` : null
    return renderFrame(sideFg, 'Opened Position Receipt', data.networkName, data.releaseVersion, data.traderLabel, data.account, footerPrefix, body, undefined, { referralCode })
  }

  if (data.kind === 'position') {
    const upnl = formatSignedUsdg(data.unrealizedPnlAssets)
    const color = data.liquidatable ? '#ff572d' : toneHex(upnl.tone)
    const roe = computeRoePercent(data.unrealizedPnlAssets, data.marginAssets)
    const sideUpper = data.side.toUpperCase()
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99'
    const healthColor = data.liquidatable ? '#ff572d' : '#00ff99'
    const stats: RibbonItem[] = [
      { label: 'Position size', value: formatPlxyQuantity(data.size) },
      { label: 'Entry price', value: formatPrice(data.entryPrice) },
      { label: 'Margin posted', value: formatCompactAssets(data.marginAssets) },
      {
        label: 'Health',
        value: data.liquidatable ? 'Liquidatable' : 'Healthy',
        accent: healthColor,
        dotColor: healthColor,
      },
    ]
    const body = `
      ${renderPill(60, 134, data.market, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, `OPEN ${sideUpper}`, `${sideFg}22`, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">UNREALIZED PNL</text>
      <text x="60" y="308" fill="${color}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="76" font-weight="800">${escapeXml(upnl.text)}</text>
      ${roe ? `<text x="60" y="358" fill="${color}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="26" font-weight="700">${escapeXml(roe)} ROE</text>` : ''}
      ${renderMetricRibbon(stats, 412)}
    `
    return renderFrame(color, 'Live Perpetual Position', data.networkName, data.releaseVersion, data.traderLabel, data.account, 'CfdEngineAccountLens', body, undefined, { referralCode })
  }

  if (data.kind === 'position_lifecycle') {
    const netPnl = formatSignedUsdg(data.netPnlAssets)
    const color = data.status === 'liquidated' ? '#ff572d' : toneHex(netPnl.tone)
    const sideUpper = data.side.toUpperCase()
    const statusUpper = data.status.toUpperCase()
    const sideFg = data.side === 'short' ? '#ff572d' : '#00ff99'
    const roiText =
      data.roiBps != null && Number.isFinite(data.roiBps)
        ? `${data.roiBps > 0 ? '+' : ''}${(data.roiBps / 100).toFixed(2)}% ROI before costs`
        : null
    const subParts: string[] = [
      `${formatPrice(data.entryPrice)} → ${data.exitOrMarkPrice ? formatPrice(data.exitOrMarkPrice) : 'Open'}`,
      `Held ${data.durationLabel}`,
    ]
    if (roiText) subParts.unshift(roiText)
    const mfeCompact = `+${formatCompactAssets(data.mfePnlAssets).replace(' USDG', '')}`
    const maeCompact = formatCompactAssets(data.maePnlAssets)
    const stats: RibbonItem[] = [
      { label: 'Peak notional', value: formatCompactAssets(data.peakNotionalAssets) },
      { label: 'Max leverage', value: data.maxLeverageLabel, accent: '#ffab96' },
      {
        label: 'Excursion (MFE / MAE)',
        value: `${mfeCompact} / ${maeCompact}`,
        renderVisual: renderExcursionMicroBar(data.mfePnlAssets, data.maePnlAssets, mfeCompact, maeCompact),
      },
      {
        label: data.status === 'open' ? 'Liq buffer' : 'Closest liq',
        value: data.liqBufferLabel,
        accent: data.status === 'liquidated' ? '#ff572d' : undefined,
      },
    ]
    const pnlFontSize = netPnl.text.length <= 14 ? 72 : netPnl.text.length <= 18 ? 58 : 48
    const sidePillText = `${statusUpper} ${sideUpper}`
    const body = `
      ${renderPill(60, 134, data.market, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(218, 134, sidePillText, `${sideFg}22`, `${sideFg}88`, sideFg)}
      <text x="60" y="220" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">${data.status === 'open' ? 'DIRECTIONAL PNL (INCL. UNREALIZED)' : data.status === 'liquidated' ? 'ESTIMATED LIQUIDATION PNL' : 'DIRECTIONAL REALIZED PNL'}</text>
      <text x="60" y="304" fill="${color}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(pnlFontSize)}" font-weight="800">${escapeXml(netPnl.text)}</text>
      <text x="60" y="356" fill="#d8cbd0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="22" font-weight="600">${escapeXml(subParts.join(' · '))}</text>
      ${renderMetricRibbon(stats, 412)}
    `
    return renderFrame(
      color,
      'Position Lifecycle Audit',
      data.networkName,
      data.releaseVersion,
      data.traderLabel,
      data.account,
      data.positionId,
      body,
      undefined,
      { referralCode },
    )
  }

  if (data.kind === 'division') {
    const tierPalette = resolveTierPalette(data.tier)
    const rankHeadline = data.rank !== null ? `RANK #${String(data.rank)}` : 'ACTIVE TRADER'
    const returnColor = data.weeklyReturnLabel.startsWith('-') || data.weeklyReturnLabel.startsWith('−')
      ? '#ff572d'
      : '#00ff99'
    const pnlText = data.weeklyPnlAssets ? formatSignedUsdg(data.weeklyPnlAssets).text : null
    const qualified = data.activeDays >= 1
    const thirdCol: RibbonItem = data.tier
      ? !data.provisional
        ? {
            label: 'Result audit',
            value: data.rank !== null ? 'Verified & ranked' : 'Audited',
            accent: '#00ff99',
            dotColor: '#00ff99',
          }
        : {
            label: 'Qualification',
            value: qualified ? 'Qualified' : 'In progress',
            accent: qualified ? '#00ff99' : '#ffab96',
            dotColor: qualified ? '#00ff99' : '#ffab96',
          }
      : {
          label: 'Division badge',
          value: 'Pending Monday',
          accent: tierPalette.primary,
        }
    const stats: RibbonItem[] = [
      {
        label: 'Active FX sessions',
        value: `${String(data.activeDays)} / 5`,
        renderVisual: renderFxSessionPips(data.activeDays, qualified ? '#00ff99' : '#ffab96'),
      },
      pnlText
        ? { label: 'Weekly PnL', value: pnlText, accent: returnColor }
        : { label: 'Scoring cutoff', value: 'Fri 21:00 UTC' },
      thirdCol,
    ]
    const badgeTag = data.movement && data.movement !== 'unchanged'
      ? data.movement.toUpperCase()
      : data.provisional
        ? 'LIVE WEEK'
        : 'PUBLISHED'
    const body = `
      ${renderPill(60, 134, data.weekLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(60 + pillWidth(data.weekLabel) + 14, 134, badgeTag, `${tierPalette.primary}22`, `${tierPalette.primary}88`, tierPalette.primary)}
      <text x="60" y="226" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">PLETHER DIVISIONS</text>
      <text x="60" y="308" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="74" font-weight="800">${escapeXml(rankHeadline)}</text>
      <text x="60" y="358" fill="${returnColor}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="28" font-weight="700">${escapeXml(data.weeklyReturnLabel)} weekly return</text>
      ${renderTierBadge(data.tier, 990, 200)}
      ${renderMetricRibbon(stats, 412)}
    `
    const eyebrow = data.tier ? '' : 'Plether Divisions Live Standing'
    return renderFrame(tierPalette.glow, eyebrow, data.networkName, undefined, data.traderLabel, data.account, null, body, undefined, { referralCode })
  }

  if (data.kind === 'liquidity_efficiency') {
    const parseAmt = (raw: string | null | undefined): number => {
      if (!raw || !/^-?\d+$/.test(raw)) return 0
      const n = Number(raw) / 1_000_000
      return Number.isFinite(n) ? n : 0
    }
    const formatTurnover = (x100: number | null | undefined): string => {
      if (x100 == null || !Number.isFinite(x100)) return '—'
      const x = x100 / 100
      if (x >= 100) return `${x.toFixed(0)}×`
      if (x >= 10) return `${x.toFixed(1)}×`
      return `${x.toFixed(2)}×`
    }
    const formatBpsPct = (bps: number | null | undefined): string =>
      bps != null && Number.isFinite(bps) ? `${(bps / 100).toFixed(2)}%` : '—'

    const primaryIs24h = data.turnover24hX100 != null
    const heroRatio = formatTurnover(primaryIs24h ? data.turnover24hX100 : data.turnover7dAvgDailyX100)
    const heroLabel = primaryIs24h ? '24H VOLUME / POOL' : '7D AVG DAILY VOL / POOL'
    const avg7dText = data.turnover7dAvgDailyX100 != null ? `${formatTurnover(data.turnover7dAvgDailyX100)} / d` : '—'
    const takeRateText =
      data.effectiveTakeRate7dBpsX100 != null
        ? `${(data.effectiveTakeRate7dBpsX100 / 100).toFixed(2)} bps`
        : '—'
    const yieldText =
      data.annualizedFeeYield7dBps != null
        ? `${(data.annualizedFeeYield7dBps / 100).toFixed(2)}% APR`
        : '—'

    const grossOiPct = data.grossOiToPoolBps != null ? data.grossOiToPoolBps / 100 : null
    const oiBadgeTone =
      grossOiPct == null
        ? { bg: '#3b212d', border: '#ffab9666', fg: '#d8cbd0' }
        : grossOiPct > 150
          ? { bg: '#ff572d22', border: '#ff572d99', fg: '#ff572d' }
          : grossOiPct > 100
            ? { bg: '#f2cf7122', border: '#f2cf7199', fg: '#f2cf71' }
            : { bg: '#00ff991f', border: '#00ff9988', fg: '#00ff99' }
    const oiBadgeLabel =
      grossOiPct != null ? `OI ${grossOiPct.toFixed(1)}% OF POOL` : 'OI LIVE'

    const longNum = parseAmt(data.currentLongOiAssets)
    const shortNum = parseAmt(data.currentShortOiAssets)
    const grossNum = Math.max(0, longNum + shortNum)
    const longShare = grossNum > 0 ? Math.max(0.04, Math.min(0.96, longNum / grossNum)) : 0.5
    const netSkewNum = parseAmt(data.currentNetSkewAssets)
    const skewDir = netSkewNum > 0 ? 'Long' : netSkewNum < 0 ? 'Short' : 'Balanced'
    const skewLabel =
      data.netSkewToPoolBps != null
        ? `${netSkewNum >= 0 ? '+' : '−'}${(data.netSkewToPoolBps / 100).toFixed(2)}% ${skewDir}`
        : skewDir

    const senNum = parseAmt(data.seniorTvlAssets)
    const junNum = parseAmt(data.juniorTvlAssets)
    const tvlSum = senNum + junNum
    const senShare = tvlSum > 0 ? Math.max(0.06, Math.min(0.94, senNum / tvlSum)) : 0.5
    const poolTvlText = data.poolTvlAssets ? formatCompactAssets(data.poolTvlAssets) : '—'

    // Right visual panel: 7d turnover bars + Open Interest Long/Short split
    const boxX = 540
    const boxY = 126
    const boxW = 600
    const boxH = 256
    const plotX = boxX + 24
    const plotY = boxY + 46
    const plotW = boxW - 48
    const plotH = 104

    const rawSeries = (data.turnoverSeriesX100 ?? []).map((v) => (v != null && Number.isFinite(v) && v >= 0 ? v / 100 : 0))
    const bars = rawSeries.length > 0 ? rawSeries.slice(-28) : [0.4, 0.8, 1.1, 0.9, 1.4, 1.2, 0.7]
    const peakTurn = Math.max(1, ...bars)
    const refOneY = plotY + plotH - (1 / (peakTurn * 1.12)) * plotH
    const stepX = plotW / bars.length
    const barW = Math.max(4, Math.min(18, stepX * 0.62))
    const barsSvg = bars
      .map((val, idx) => {
        const h = Math.max(2, (val / (peakTurn * 1.12)) * plotH)
        const bx = plotX + idx * stepX + (stepX - barW) / 2
        const by = plotY + plotH - h
        const isLast = idx === bars.length - 1
        return `<rect x="${bx.toFixed(1)}" y="${by.toFixed(1)}" width="${barW.toFixed(1)}" height="${h.toFixed(1)}" fill="${isLast ? '#ff572d' : '#ffab96'}" fill-opacity="${isLast ? '0.95' : '0.62'}" />`
      })
      .join('')

    const oiBarY = boxY + 206
    const oiLongW = Math.round(plotW * longShare)
    const oiShortW = Math.max(0, plotW - oiLongW)
    const oiHeaderRight = `${formatCompactAssets(data.currentGrossOiAssets)} · ${skewLabel}`

    const visualPanelSvg = `<g>
      <rect x="${String(boxX)}" y="${String(boxY)}" width="${String(boxW)}" height="${String(boxH)}" fill="#3b212d" fill-opacity="0.46" stroke="#ffab96" stroke-opacity="0.24" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 28)}" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="12" font-weight="700" letter-spacing="1.3">DAILY TURNOVER VELOCITY (VOL / POOL)</text>
      <text x="${String(plotX + plotW)}" y="${String(boxY + 28)}" text-anchor="end" fill="#ffab96" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700">Peak ${escapeXml(peakTurn.toFixed(2))}×</text>
      <line x1="${String(plotX)}" y1="${refOneY.toFixed(1)}" x2="${String(plotX + plotW)}" y2="${refOneY.toFixed(1)}" stroke="#f2cf71" stroke-opacity="0.45" stroke-width="1" stroke-dasharray="4 4" />
      <text x="${String(plotX + plotW)}" y="${(refOneY - 4).toFixed(1)}" text-anchor="end" fill="#f2cf71" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="10" font-weight="700">1.0×/d</text>
      <line x1="${String(plotX)}" y1="${String(plotY + plotH)}" x2="${String(plotX + plotW)}" y2="${String(plotY + plotH)}" stroke="#ffab96" stroke-opacity="0.2" stroke-width="1" />
      ${barsSvg}
      <line x1="${String(plotX)}" y1="${String(boxY + 170)}" x2="${String(plotX + plotW)}" y2="${String(boxY + 170)}" stroke="#ffab96" stroke-opacity="0.16" stroke-width="1" />
      <text x="${String(plotX)}" y="${String(boxY + 194)}" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="12" font-weight="700" letter-spacing="1.2">OPEN INTEREST SPLIT</text>
      <text x="${String(plotX + plotW)}" y="${String(boxY + 194)}" text-anchor="end" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700">${escapeXml(oiHeaderRight)}</text>
      <rect x="${String(plotX)}" y="${String(oiBarY)}" width="${String(plotW)}" height="12" fill="#250917" stroke="#ffab96" stroke-opacity="0.22" stroke-width="0.8" />
      <rect x="${String(plotX)}" y="${String(oiBarY)}" width="${String(oiLongW)}" height="12" fill="#00ff99" fill-opacity="0.85" />
      <rect x="${String(plotX + oiLongW)}" y="${String(oiBarY)}" width="${String(oiShortW)}" height="12" fill="#ff572d" fill-opacity="0.85" />
      <text x="${String(plotX)}" y="${String(oiBarY + 30)}" fill="#00ff99" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700">Long ${escapeXml(formatCompactAssets(data.currentLongOiAssets))} (${String(Math.round(longShare * 100))}%)</text>
      <text x="${String(plotX + plotW)}" y="${String(oiBarY + 30)}" text-anchor="end" fill="#ff572d" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700">Short ${escapeXml(formatCompactAssets(data.currentShortOiAssets))} (${String(100 - Math.round(longShare * 100))}%)</text>
    </g>`

    const renderPoolTvlVisual = (x: number, y: number, w: number): string => {
      const barW = Math.max(80, w)
      const senW = Math.round(barW * senShare)
      const junW = Math.max(0, barW - senW)
      const fontSize = fitStatFontSize(poolTvlText, w + 48, 20)
      return `
        <text x="${String(x)}" y="${String(y + 16)}" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(fontSize)}" font-weight="700">${escapeXml(poolTvlText)}</text>
        <rect x="${String(x)}" y="${String(y + 27)}" width="${String(barW)}" height="5" fill="#250917" />
        <rect x="${String(x)}" y="${String(y + 27)}" width="${String(senW)}" height="5" fill="#f2cf71" fill-opacity="0.85" />
        <rect x="${String(x + senW)}" y="${String(y + 27)}" width="${String(junW)}" height="5" fill="#ffab96" fill-opacity="0.85" />
      `
    }

    const stats: RibbonItem[] = [
      { label: 'Pool TVL (Sr / Jr)', value: poolTvlText, renderVisual: renderPoolTvlVisual },
      { label: '7d avg Vol / Pool', value: avg7dText, accent: '#ffab96' },
      { label: '7d fee yield', value: yieldText, accent: '#00ff99' },
      { label: '7d take rate', value: takeRateText },
    ]

    const subline = `24h Vol ${formatCompactAssets(data.volume24hAssets)} · 7d Vol ${formatCompactAssets(data.volume7dAssets)}`
    const body = `
      ${renderPill(60, 132, 'HOUSE POOL', '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(60 + pillWidth('HOUSE POOL') + 12, 132, oiBadgeLabel, oiBadgeTone.bg, oiBadgeTone.border, oiBadgeTone.fg)}
      <text x="60" y="218" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="15" font-weight="600" letter-spacing="1.4">${heroLabel}</text>
      <text x="60" y="302" fill="#fff5f9" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="78" font-weight="800">${escapeXml(heroRatio)}</text>
      <text x="60" y="346" fill="#d8cbd0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="500">${escapeXml(subline)}</text>
      <text x="60" y="372" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="13">OI / Pool ${escapeXml(formatBpsPct(data.grossOiToPoolBps))} · Net skew ${escapeXml(skewLabel)}</text>
      ${visualPanelSvg}
      ${renderMetricRibbon(stats, 412)}
    `
    return renderFrame(
      '#ff572d',
      'LP Pool Capital Efficiency',
      data.networkName,
      data.releaseVersion,
      'Plether LP House Pool',
      null,
      null,
      body,
      'Senior & Junior Vaults',
      { referralCode },
    )
  }

  if (data.kind === 'oracle_price') {
    const statusAccent =
      data.statusTone === 'positive'
        ? '#00ff99'
        : data.statusTone === 'negative'
          ? '#ff572d'
          : data.statusTone === 'warning'
            ? '#f2cf71'
            : '#ffab96'
    const change24hBps =
      data.change24hBps != null && Number.isFinite(data.change24hBps)
        ? data.change24hBps
        : null
    const has24hChange = change24hBps != null
    const isDown24h = change24hBps != null && change24hBps < 0
    // Card glow & primary hero accent follow 24h direction: green when up/flat, Plether orange when down
    const accent = has24hChange ? (isDown24h ? '#ff572d' : '#00ff99') : statusAccent
    const statusPillLabel = data.regime.toUpperCase()
    const marketPillW = pillWidth(data.market)
    const statusPillX = 60 + marketPillW + 12
    const statusPillW = pillWidth(statusPillLabel)
    const payloadPillSvg = data.updateId
      ? renderPill(statusPillX + statusPillW + 12, 134, `UPDATE #${data.updateId}`, '#3b212d', '#ffab9644', '#d8cbd0')
      : ''

    const formattedPrice = formatPrice(data.basketPrice)
    const change24hAbsPctLabel =
      change24hBps != null ? `${(Math.abs(change24hBps) / 100).toFixed(2)}%` : null
    const change24hPillLabel =
      change24hBps != null && change24hAbsPctLabel
        ? `${change24hBps > 0 ? '▲ ' : change24hBps < 0 ? '▼ ' : ''}${change24hAbsPctLabel}`
        : null
    const change24hPillX = Math.min(480, 60 + Math.round(formattedPrice.length * 50) + 18)
    const change24hPillSvg = change24hPillLabel
      ? `<g><title>24h change</title>${renderPill(change24hPillX, 270, change24hPillLabel, `${accent}22`, `${accent}88`, accent)}</g>`
      : ''

    const deltaLabel =
      data.displayDeltaBps != null && Number.isFinite(data.displayDeltaBps)
        ? `${data.displayDeltaBps > 0 ? '+' : ''}${data.displayDeltaBps.toFixed(1)} bps vs prev`
        : null
    const deltaColor = has24hChange
      ? accent
      : data.displayDeltaBps != null && data.displayDeltaBps > 0
        ? '#00ff99'
        : data.displayDeltaBps != null && data.displayDeltaBps < 0
          ? '#ff572d'
          : '#d8cbd0'
    const subLine = deltaLabel
      ? `${deltaLabel} · 6-currency Pyth Hermes basket`
      : 'Atomic 6-currency Pyth Hermes FX basket'

    const stats: RibbonItem[] = [
      {
        label: 'Oracle regime',
        value: data.regime,
        accent: statusAccent,
        dotColor: statusAccent,
      },
      {
        label: 'Max confidence',
        value: data.maxConfidenceBps != null ? `±${data.maxConfidenceBps.toFixed(1)} bps` : '—',
      },
      data.admissionRateBps != null
        ? {
            label: '24h admission',
            value: `${(data.admissionRateBps / 100).toFixed(2)}%`,
            accent: data.admissionRateBps >= 9900 ? '#00ff99' : '#f2cf71',
          }
        : {
            label: 'Publish spread',
            value:
              data.spreadSeconds != null
                ? `${String(data.spreadSeconds)}s${data.vaaCount != null ? ` · ${String(data.vaaCount)} VAA` : ''}`
                : '—',
          },
      {
        label: 'Published (UTC)',
        value: formatShareCardUtc(data.observedAt),
      },
    ]

    const body = `
      ${renderPill(60, 134, data.market, '#3b212d', '#ffab9666', '#fff5f9')}
      ${renderPill(statusPillX, 134, statusPillLabel, `${statusAccent}22`, `${statusAccent}88`, statusAccent)}
      ${payloadPillSvg}
      <text x="60" y="222" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">${escapeXml(data.market.toUpperCase())} DISPLAY MARK</text>
      <text x="60" y="314" fill="${accent}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="82" font-weight="800">${escapeXml(formattedPrice)}</text>
      ${change24hPillSvg}
      <text x="60" y="362" fill="${deltaColor}" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="600">${escapeXml(subLine)}</text>
      ${renderOracle24hChart(data.priceHistory24h, data.basketPrice, data.observedAt, has24hChange ? accent : null)}
      ${renderMetricRibbon(stats, 412)}
    `

    const eyebrow = data.updateId
      ? `Oracle Price Snapshot · #${data.updateId}`
      : 'Pyth FX Basket Oracle Price'
    return renderFrame(
      accent,
      eyebrow,
      data.networkName,
      data.releaseVersion,
      'PletherOracle',
      null,
      null,
      body,
      'Pyth Hermes FX Basket',
      { referralCode },
    )
  }

  if (data.kind === 'protocol_timelock') {
    const categoryColor = '#8B5CF6'
    const isExecuted = data.phase === 'executed'
    const isVerifiedDrift = data.phase === 'verified_drift'
    const statusColor = isExecuted || isVerifiedDrift ? '#00ff99' : '#f2cf71'
    const statusLabel = isExecuted
      ? 'TIMELOCK EXECUTED'
      : isVerifiedDrift
        ? 'LIVE OVERRIDE'
        : 'TIMELOCK QUEUED'
    const catPillW = pillWidth('PROTOCOL PARAM')
    const statusPillX = 60 + catPillW + 12
    const statusPillW = pillWidth(statusLabel)
    const delayPillSvg = data.delayLabel
      ? renderPill(
          statusPillX + statusPillW + 12,
          134,
          data.delayLabel.toUpperCase(),
          '#3b212d',
          '#8B5CF666',
          '#e9d5ff',
        )
      : ''

    const oldFont = fitStatFontSize(data.oldValue, 430, 44)
    const newFont = fitStatFontSize(data.newValue, 470, 48)
    const rationaleText = data.rationale
      ? (wrapCardLines(data.rationale, 96, 1)[0] ?? '')
      : isExecuted
        ? 'Verified live on-chain parameter update after public timelock delay.'
        : isVerifiedDrift
          ? 'Live on-chain parameter differs from the pinned release manifest default.'
          : 'Queued behind public timelock — verify calldata and bounds on Insights.'

    const stats: RibbonItem[] = [
      { label: 'Contract', value: data.contractName },
      {
        label: isVerifiedDrift ? 'Status' : 'Phase',
        value: isExecuted ? 'Live on-chain' : isVerifiedDrift ? 'Verified on-chain' : 'Queued',
        accent: statusColor,
        dotColor: statusColor,
      },
      {
        label: isExecuted ? 'Executed (UTC)' : isVerifiedDrift ? 'Verified (UTC)' : 'Earliest ETA (UTC)',
        value: formatShareCardUtc(data.effectiveAt),
      },
      {
        label: data.blockNumber ? (isVerifiedDrift ? 'Verified block' : 'Block') : 'Transaction',
        value: data.blockNumber
          ? `#${Number(data.blockNumber).toLocaleString('en-US')}`
          : data.txHash
            ? shortAddress(data.txHash)
            : 'On-chain',
      },
    ]

    const leftBoxLabel = isExecuted ? 'PREVIOUS VALUE' : isVerifiedDrift ? 'RELEASE DEFAULT' : 'CURRENT VALUE'
    const rightBoxLabel = isExecuted ? 'LIVE VALUE' : isVerifiedDrift ? 'LIVE ON-CHAIN' : 'PROPOSED VALUE'
    const eyebrow = isExecuted
      ? 'Protocol Update Executed'
      : isVerifiedDrift
        ? 'Verified Parameter Override'
        : 'Protocol Timelock Queued'

    const body = `
      ${renderPill(60, 134, 'PROTOCOL PARAM', '#8B5CF628', '#8B5CF6AA', '#e9d5ff')}
      ${renderPill(statusPillX, 134, statusLabel, `${statusColor}22`, `${statusColor}88`, statusColor)}
      ${delayPillSvg}
      <text x="60" y="214" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">${escapeXml(data.parameterName.toUpperCase())}</text>
      <rect x="60" y="232" width="460" height="106" fill="#3b212d" fill-opacity="0.34" stroke="#ffab96" stroke-opacity="0.22" stroke-width="1.2" />
      <text x="84" y="262" fill="#aa98a0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700" letter-spacing="1.2">${leftBoxLabel}</text>
      <text x="84" y="314" fill="#d8cbd0" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(oldFont)}" font-weight="700">${escapeXml(data.oldValue)}</text>
      <path d="M548 285 H612 M598 271 L612 285 L598 299" fill="none" stroke="${categoryColor}" stroke-width="4" stroke-linecap="round" stroke-linejoin="round" />
      <rect x="640" y="232" width="500" height="106" fill="${statusColor}" fill-opacity="0.1" stroke="${statusColor}" stroke-opacity="0.65" stroke-width="1.5" />
      <text x="664" y="262" fill="${statusColor}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="12" font-weight="700" letter-spacing="1.2">${rightBoxLabel}</text>
      <text x="664" y="314" fill="${statusColor}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(newFont)}" font-weight="800">${escapeXml(data.newValue)}</text>
      <text x="60" y="378" fill="#d8cbd0" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="500">${escapeXml(rationaleText)}</text>
      ${renderMetricRibbon(stats, 412)}
    `

    const footerPrefix = data.txHash ? `tx ${shortAddress(data.txHash)}` : null
    return renderFrame(
      categoryColor,
      eyebrow,
      data.networkName,
      data.releaseVersion,
      'Protocol Governance',
      null,
      footerPrefix,
      body,
      data.contractName,
      { topAccentBar: categoryColor, referralCode },
    )
  }

  if (data.kind === 'trading_summary') {
    const categoryColor = '#F2CF71'
    const badgeLabel = (data.badgeLabel?.trim() ? data.badgeLabel : 'WEEKLY TAPE').toUpperCase()
    const hasBadDebt = data.badDebtAssets != null && data.badDebtAssets.trim() !== ''
    const badDebtZero = hasBadDebt && data.badDebtAssets === '0'
    const windowTag = data.activityWindowLabel?.trim() ?? ''
    const windowSuffix = windowTag ? ` (${windowTag})` : ''
    const catPillW = pillWidth('TRADING SUMMARY')
    const badgePillX = 60 + catPillW + 12
    const badgePillW = pillWidth(badgeLabel)
    const zeroAdlPillSvg = badDebtZero
      ? renderPill(badgePillX + badgePillW + 12, 134, '0 BAD DEBT · 0 ADL', '#00ff9920', '#00ff9988', '#00ff99')
      : ''

    const heroText =
      data.headlineValueOverride ??
      (data.headlineMetricAssets ? formatCompactAssets(data.headlineMetricAssets) : 'Unavailable')
    const heroFontSize = heroText.length <= 12 ? 68 : heroText.length <= 16 ? 56 : 44

    const deltaBps =
      data.deltaBps != null && Number.isFinite(data.deltaBps) ? data.deltaBps : null
    const deltaColor = deltaBps != null && deltaBps < 0 ? '#ff572d' : '#00ff99'
    const hasDeltaArrow = deltaBps != null && deltaBps !== 0
    const deltaArrowSvg =
      deltaBps != null && deltaBps > 0
        ? `<polygon points="60,352 65,342 70,352" fill="${deltaColor}" />`
        : deltaBps != null && deltaBps < 0
          ? `<polygon points="60,342 70,342 65,352" fill="${deltaColor}" />`
          : ''
    const deltaText =
      deltaBps != null ? `${(Math.abs(deltaBps) / 100).toFixed(1)}% vs prior` : null
    const subParts = [
      deltaText,
      data.activeTraders != null
        ? `${data.activeTraders.toLocaleString('en-US')} active traders${windowSuffix}`
        : null,
    ].filter((part): part is string => Boolean(part))
    const subLine =
      wrapCardLines(
        subParts.length > 0 ? subParts.join(' · ') : 'Verified Arbitrum One perps telemetry',
        46,
        1,
      )[0] ?? ''
    const footerSub = data.observedAt
      ? `Observed ${formatShareCardUtc(data.observedAt)} UTC`
      : 'Execution & OI Forensics'

    const latencyText =
      data.medianLatencySeconds != null && Number.isFinite(data.medianLatencySeconds)
        ? `${data.medianLatencySeconds < 10 ? data.medianLatencySeconds.toFixed(1) : Math.round(data.medianLatencySeconds).toString()}s p50`
        : '—'
    const fillRateBps =
      data.fillRateBps != null && Number.isFinite(data.fillRateBps) ? data.fillRateBps : null
    const fourthStat: RibbonItem = hasBadDebt
      ? {
          label: 'Bad debt / ADL',
          value: badDebtZero ? '0 USDG · 0 ADL' : formatCompactAssets(data.badDebtAssets ?? '0'),
          accent: badDebtZero ? '#00ff99' : '#ff572d',
          dotColor: badDebtZero ? '#00ff99' : '#ff572d',
        }
      : fillRateBps != null
        ? {
            label: `Fill rate${windowSuffix}`,
            value: `${(fillRateBps / 100).toFixed(2)}%`,
            accent: fillRateBps >= 9800 ? '#00ff99' : fillRateBps >= 9500 ? '#f2cf71' : '#ff572d',
            dotColor: fillRateBps >= 9800 ? '#00ff99' : fillRateBps >= 9500 ? '#f2cf71' : '#ff572d',
          }
        : {
            label: 'Risk engine',
            value: 'Zero ADL',
            accent: '#00ff99',
            dotColor: '#00ff99',
          }
    const stats: RibbonItem[] = [
      {
        label: data.peakOiAssets ? 'Peak / Gross OI' : '24h Volume',
        value: data.peakOiAssets
          ? formatCompactAssets(data.peakOiAssets)
          : data.volume24hAssets
            ? formatCompactAssets(data.volume24hAssets)
            : '—',
      },
      {
        label: `Executed fills${windowSuffix}`,
        value: data.executedFills != null ? data.executedFills.toLocaleString('en-US') : '—',
      },
      {
        label: `Median latency${windowSuffix}`,
        value: latencyText,
      },
      fourthStat,
    ]

    const body = `
      ${renderPill(60, 134, 'TRADING SUMMARY', '#F2CF7128', '#F2CF71AA', '#F2CF71')}
      ${renderPill(badgePillX, 134, badgeLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      ${zeroAdlPillSvg}
      <text x="60" y="218" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="16" font-weight="600" letter-spacing="1.4">${escapeXml(data.periodLabel.toUpperCase())}</text>
      <text x="60" y="302" fill="${categoryColor}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(heroFontSize)}" font-weight="800">${escapeXml(heroText)}</text>
      ${deltaArrowSvg}
      <text x="${hasDeltaArrow ? '78' : '60'}" y="354" fill="${deltaBps != null ? deltaColor : '#d8cbd0'}" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="600">${escapeXml(subLine)}</text>
      ${renderSummaryRightVisual(data.dailyActivitySeries, data.longOiAssets, data.shortOiAssets, categoryColor, badDebtZero)}
      ${renderMetricRibbon(stats, 412)}
    `

    return renderFrame(
      categoryColor,
      'Protocol Trading Summary',
      data.networkName,
      data.releaseVersion,
      'PLXY-PERP Tape',
      null,
      null,
      body,
      footerSub,
      { topAccentBar: categoryColor, referralCode },
    )
  }

  if (data.kind === 'partnership_lockup') {
    const categoryColor = '#3B82F6'
    const badgeLabel = (data.badgeLabel?.trim() ? data.badgeLabel : 'ECOSYSTEM').toUpperCase()
    const catPillW = pillWidth('PARTNERSHIP')
    const badgePillX = 60 + catPillW + 12

    const lockupPartner = data.partnerName.trim().toUpperCase()
    const lockupText = `PLETHER × ${lockupPartner}`
    const lockupFont = lockupText.length <= 22 ? 56 : lockupText.length <= 30 ? 46 : 38
    const headlineLines = wrapCardLines(data.headline, 62, 2)
    const headlineSvg = headlineLines
      .map(
        (line, idx) =>
          `<text x="60" y="${String(312 + idx * 36)}" fill="#fff5f9" font-family="${SHARE_SANS_FONT}" font-size="27" font-weight="700">${escapeXml(line)}</text>`,
      )
      .join('')
    const sublineY = headlineLines.length > 1 ? 386 : 356
    const sublineSvg = data.subline
      ? `<text x="60" y="${String(sublineY)}" fill="#d8cbd0" font-family="${SHARE_SANS_FONT}" font-size="18" font-weight="500">${escapeXml(wrapCardLines(data.subline, 96, 1)[0] ?? '')}</text>`
      : ''

    const defaultMetrics: RibbonItem[] = [
      { label: 'Network', value: data.networkName },
      { label: 'Partner', value: data.partnerName, accent: '#93c5fd' },
      { label: 'Settlement', value: 'USDG' },
      { label: 'Security', value: 'Cantina Audited', accent: '#00ff99' },
    ]
    const metricsFromPills: RibbonItem[] =
      data.proofPills && data.proofPills.length > 0
        ? data.proofPills.slice(0, 4).map((pill, idx) => ({
            label: idx === 0 ? 'Stack' : idx === 1 ? 'Verification' : idx === 2 ? 'Settlement' : 'Status',
            value: pill,
            accent: idx === 0 ? '#93c5fd' : undefined,
          }))
        : defaultMetrics
    const stats: RibbonItem[] =
      data.metrics && data.metrics.length > 0
        ? data.metrics.slice(0, 4).map((m) => ({ label: m.label, value: m.value, accent: m.accent }))
        : metricsFromPills

    const body = `
      ${renderPill(60, 134, 'PARTNERSHIP', '#3B82F628', '#3B82F6AA', '#93c5fd')}
      ${renderPill(badgePillX, 134, badgeLabel, '#3b212d', '#ffab9666', '#fff5f9')}
      <text x="60" y="252" fill="#fff5f9" font-family="${SHARE_SANS_FONT}" font-size="${String(lockupFont)}" font-weight="800" letter-spacing="-0.8">PLETHER <tspan fill="${categoryColor}">×</tspan> ${escapeXml(lockupPartner)}</text>
      ${headlineSvg}
      ${sublineSvg}
      ${renderMetricRibbon(stats, 412)}
    `

    return renderFrame(
      categoryColor,
      'Ecosystem & Partnership',
      data.networkName,
      data.releaseVersion,
      `Plether × ${data.partnerName}`,
      null,
      null,
      body,
      'Onchain Macro',
      { topAccentBar: categoryColor, referralCode },
    )
  }

  // Account overview card (distinct from Divisions card — centers life-long balance curve)
  const pnl = data.realizedPnlAssets ? formatSignedUsdg(data.realizedPnlAssets) : { text: 'Unavailable', tone: 'neutral' as const }
  const pnlColor = toneHex(pnl.tone)
  const chart = renderLifetimeBalanceChart(data.balancePoints, data.sparklineValues)
  const glowAccent = pnl.tone !== 'neutral' ? pnlColor : chart.accent
  const effectiveBalance =
    data.accountBalanceAssets ??
    (data.netEquityAssets && data.netEquityAssets !== '0' ? data.netEquityAssets : null) ??
    data.balancePoints?.[data.balancePoints.length - 1]?.balanceAssets ??
    data.netEquityAssets ??
    null
  const stats: RibbonItem[] = [
    { label: 'Balance', value: effectiveBalance ? formatCompactAssets(effectiveBalance) : 'Unavailable' },
    { label: 'Volume', value: data.volumeAssets ? formatCompactAssets(data.volumeAssets) : 'Unavailable' },
    { label: 'Executed fills', value: data.totalTrades != null ? data.totalTrades.toLocaleString('en-US') : 'Unavailable' },
    { label: 'Active days', value: data.activeDays != null ? String(data.activeDays) : 'Unavailable' },
  ]
  const accountTierPalette = resolveTierPalette(data.tier)
  const pnlFontSize = pnl.text.length <= 13 ? 48 : pnl.text.length <= 16 ? 42 : 36
  const sinceText = formatMonthDayYear(data.firstActivityAt) ?? chart.startLabel
  const body = `
    ${renderPill(60, 132, 'TRADING ACCOUNT', '#3b212d', '#ffab9666', '#fff5f9')}
    ${data.tier ? renderPill(264, 132, `${data.tier.toUpperCase()} TIER`, `${accountTierPalette.primary}22`, `${accountTierPalette.primary}88`, accountTierPalette.primary) : ''}
    <text x="60" y="216" fill="#aa98a0" font-family="${SHARE_SANS_FONT}" font-size="15" font-weight="600" letter-spacing="1.4">ALL-TIME REALIZED PNL</text>
    <text x="60" y="282" fill="${pnlColor}" font-family="ui-monospace, SFMono-Regular, Menlo, monospace" font-size="${String(pnlFontSize)}" font-weight="800">${escapeXml(pnl.text)}</text>
    <text x="60" y="330" fill="#d8cbd0" font-family="${SHARE_SANS_FONT}" font-size="17" font-weight="500">${escapeXml(sinceText ? `Life-long history since ${sinceText}` : 'Life-long on-chain perps performance')}</text>
    ${chart.svg}
    ${renderMetricRibbon(stats, 412)}
  `
  return renderFrame(glowAccent, 'Trading Account Summary', data.networkName, data.releaseVersion, data.traderLabel, data.account, null, body, undefined, { referralCode })
}

export function svgToDataUrl(svg: string): string {
  return `data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}`
}

export function shareCardFilename(data: ShareCardData): string {
  if ((data.kind === 'macro_matrix' || data.kind === 'macro_recap') && data.story) {
    const safeSlug = data.slug.replace(/[^a-z0-9_-]/gi, '').toLowerCase()
    const horizon = data.story.type === 'move' && data.kind === 'macro_recap' ? '-' + data.horizon : ''
    return `plether-macro-${safeSlug}-r${String(data.contentRevision)}-${data.story.type}${horizon}.png`
  }
  if (data.kind === 'macro_matrix') {
    const safeSlug = data.slug.replace(/[^a-z0-9_-]/gi, '').toLowerCase()
    return `plether-macro-matrix-${safeSlug}-r${String(data.contentRevision)}.png`
  }
  if (data.kind === 'macro_recap') {
    const safeSlug = data.slug.replace(/[^a-z0-9_-]/gi, '').toLowerCase()
    return `plether-macro-recap-${safeSlug}-r${String(data.contentRevision)}-${data.horizon}.png`
  }
  if (data.kind === 'liquidity_efficiency') {
    return 'plether-liquidity-efficiency.png'
  }
  if (data.kind === 'oracle_price') {
    const suffix = data.updateId ? `update-${data.updateId.replace(/[^a-zA-Z0-9_-]/g, '')}` : 'live'
    return `plether-oracle-${suffix}.png`
  }
  if (data.kind === 'protocol_timelock') {
    const safeParam = data.parameterName.replace(/[^a-zA-Z0-9_-]+/g, '-').replace(/^-|-$/g, '').toLowerCase() || 'param'
    return `plether-protocol_timelock-${data.phase}-${safeParam}.png`
  }
  if (data.kind === 'trading_summary') {
    return 'plether-trading_summary.png'
  }
  if (data.kind === 'partnership_lockup') {
    const safePartner = data.partnerName.replace(/[^a-zA-Z0-9_-]+/g, '-').replace(/^-|-$/g, '').toLowerCase() || 'partner'
    return `plether-partnership-${safePartner}.png`
  }
  const safeTrader = data.traderLabel.replace(/[^a-zA-Z0-9_-]/g, '').toLowerCase() || shortAddress(data.account)
  return `plether-${data.kind}-${safeTrader}.png`
}

export function buildShareTweetUrl(data: ShareCardData, pageUrl: string): string {
  let headline: string
  if (data.kind === 'macro_matrix' || data.kind === 'macro_recap') {
    headline = macroCardText(data)
  } else if (data.kind === 'liquidity_efficiency') {
    const turn24 = data.turnover24hX100 != null ? `${(data.turnover24hX100 / 100).toFixed(2)}x` : null
    const turn7 = data.turnover7dAvgDailyX100 != null ? `${(data.turnover7dAvgDailyX100 / 100).toFixed(2)}x/d` : null
    const oiPct = data.grossOiToPoolBps != null ? `${(data.grossOiToPoolBps / 100).toFixed(1)}%` : null
    const apr = data.annualizedFeeYield7dBps != null ? `${(data.annualizedFeeYield7dBps / 100).toFixed(1)}% APR` : null
    const parts = [
      turn24 ? `${turn24} 24h Vol/Pool` : null,
      turn7 ? `${turn7} 7d avg` : null,
      oiPct ? `${oiPct} OI/Pool` : null,
      apr ? `${apr} 7d fee yield` : null,
    ].filter((p): p is string => Boolean(p))
    headline =
      parts.length > 0
        ? `Plether LP Pool Capital Efficiency: ${parts.join(' · ')} on Plether Insights.`
        : 'Live LP Pool Capital Efficiency & Open Interest on Plether Insights.'
  } else if (data.kind === 'trade') {
    const pnl = formatSignedUsdg(data.realizedPnlAssets).text
    headline = `Closed ${data.side ? data.side.toUpperCase() + ' ' : ''}${data.market} on Plether: ${pnl} realized PnL.`
  } else if (data.kind === 'open_trade') {
    const notionalPart = data.notionalAssets ? ` (${formatCompactAssets(data.notionalAssets)})` : ''
    const pricePart = data.price ? ` @ ${formatPrice(data.price)}` : ''
    headline = `Opened ${data.side ? data.side.toUpperCase() + ' ' : ''}${data.market}${notionalPart}${pricePart} on Plether.`
  } else if (data.kind === 'position') {
    const upnl = formatSignedUsdg(data.unrealizedPnlAssets).text
    headline = `Live ${data.side.toUpperCase()} ${data.market} position on Plether: ${upnl} unrealized PnL.`
  } else if (data.kind === 'position_lifecycle') {
    const netPnl = formatSignedUsdg(data.netPnlAssets).text
    const stateLabel =
      data.status === 'open' ? 'Live' : data.status === 'liquidated' ? 'Liquidated' : 'Closed'
    headline = `${stateLabel} ${data.side.toUpperCase()} ${data.market} lifecycle on Plether with ${netPnl} ${data.status === 'liquidated' ? 'estimated liquidation' : 'directional'} PnL before costs (${data.maxLeverageLabel} max lev, held ${data.durationLabel}).`
  } else if (data.kind === 'division') {
    const tierPart = data.tier ? `${data.tier} Division` : 'Plether Divisions'
    const rankPart = data.rank !== null ? `Rank #${String(data.rank)} ` : ''
    headline = `${rankPart}in ${tierPart} (${data.weeklyReturnLabel} weekly return) on Plether Insights.`
  } else if (data.kind === 'oracle_price') {
    const change24hPart =
      data.change24hBps != null && Number.isFinite(data.change24hBps)
        ? `, ${data.change24hBps > 0 ? '+' : ''}${(data.change24hBps / 100).toFixed(2)}% 24h`
        : ''
    const deltaPart =
      !change24hPart && data.displayDeltaBps != null && Number.isFinite(data.displayDeltaBps)
        ? `, ${data.displayDeltaBps > 0 ? '+' : ''}${data.displayDeltaBps.toFixed(1)} bps vs prev`
        : ''
    const updatePart = data.updateId ? ` (Update #${data.updateId})` : ''
    headline = `${data.market} Oracle Mark on Plether: ${formatPrice(data.basketPrice)} (${data.regime}${change24hPart}${deltaPart})${updatePart} — verified 6-currency Pyth FX basket.`
  } else if (data.kind === 'protocol_timelock') {
    const delayPart = data.delayLabel ? ` (${data.delayLabel})` : ''
    headline =
      data.phase === 'executed'
        ? `Protocol update live on ${data.networkName}: ${data.parameterName} is now ${data.newValue} (was ${data.oldValue}) on ${data.contractName}.`
        : data.phase === 'verified_drift'
          ? `Live parameter on ${data.networkName}: ${data.parameterName} is ${data.newValue} (release default ${data.oldValue}) on ${data.contractName}.`
          : `Protocol update queued${delayPart}: ${data.parameterName} ${data.oldValue} → ${data.newValue} on ${data.contractName}. Verify onchain.`
  } else if (data.kind === 'trading_summary') {
    const metric =
      data.headlineValueOverride ??
      (data.headlineMetricAssets ? formatCompactAssets(data.headlineMetricAssets) : null)
    const windowTag = data.activityWindowLabel?.trim() ?? ''
    const windowSuffix = windowTag ? ` (${windowTag})` : ''
    const parts = [
      metric ? `${metric} ${data.periodLabel}` : null,
      data.executedFills != null
        ? `${data.executedFills.toLocaleString('en-US')} fills${windowSuffix}`
        : null,
      data.badDebtAssets === '0'
        ? '0 bad debt / 0 ADL'
        : data.fillRateBps != null && Number.isFinite(data.fillRateBps)
          ? `${(data.fillRateBps / 100).toFixed(2)}% fill rate${windowSuffix}`
          : null,
    ].filter((p): p is string => Boolean(p))
    headline =
      parts.length > 0
        ? `Plether PLXY-PERP tape: ${parts.join(' · ')} on ${data.networkName}.`
        : `Live PLXY-PERP execution & volume summary on ${data.networkName}.`
  } else if (data.kind === 'partnership_lockup') {
    headline = `Plether × ${data.partnerName}: ${data.headline}`
  } else {
    const pnl = data.realizedPnlAssets ? formatSignedUsdg(data.realizedPnlAssets).text : null
    headline = pnl
      ? `Verified on-chain Plether Perps performance: ${pnl} realized PnL.`
      : 'Verified on-chain Plether Trading Account on Plether Insights.'
  }
  const params = new URLSearchParams({
    text: headline,
    url: pageUrl,
  })
  return `https://x.com/intent/tweet?${params.toString()}`
}

export async function renderShareCardPng(svg: string, scale = 2): Promise<Blob> {
  const width = SHARE_CARD_WIDTH * scale
  const height = SHARE_CARD_HEIGHT * scale
  const dataUrl = svgToDataUrl(svg)

  return new Promise<Blob>((resolve, reject) => {
    const img = new Image()
    img.onload = () => {
      const canvas = document.createElement('canvas')
      canvas.width = width
      canvas.height = height
      const ctx = canvas.getContext('2d')
      if (!ctx) {
        reject(new Error('Canvas 2D context unavailable'))
        return
      }
      ctx.drawImage(img, 0, 0, width, height)
      canvas.toBlob(
        (blob) => {
          if (blob) resolve(blob)
          else reject(new Error('Failed to encode PNG image'))
        },
        'image/png',
        1,
      )
    }
    img.onerror = () => {
      reject(new Error('Failed to load share card graphic'))
    }
    img.src = dataUrl
  })
}
