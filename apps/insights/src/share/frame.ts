import type { Messages } from '../i18n/sharing'
import { INSIGHTS_LOGOTYPE, LOGOMARK, LOGOTYPE } from './brandArtwork.ts'
import { DEFAULT_CARD_STYLE, type ShareCardStyle } from './style.ts'

const SANS_FONT = 'Uncut Sans, -apple-system, BlinkMacSystemFont, sans-serif'
const MONO_FONT = 'JetBrains Mono, ui-monospace, SFMono-Regular, Menlo, monospace'

export function escapeXml(value: string | number | null | undefined) {
  return String(value ?? '')
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')
    .replaceAll("'", '&apos;')
}

// Match the official media kit lockup. Both SVGs retain their viewBox aspect
// ratio, vertically centered in a 54px row with an 18px gap and a 199px wordmark.
const SECTION_X = 372
function renderBrandLockup(section: string, highlights: boolean) {
  const subtitle = section === 'Insights'
    ? `<svg x="${String(SECTION_X)}" width="156" height="54" viewBox="0 0 304 77" aria-label="Insights" fill="${highlights ? PLUM : '#FFAB96'}">${INSIGHTS_LOGOTYPE}</svg>`
    : `<text x="${String(SECTION_X)}" y="38" fill="${highlights ? PLUM : PEACH}" font-family="${SANS_FONT}" font-size="38" font-weight="700">${escapeXml(section)}</text>`
  return `<g transform="translate(60 0)" aria-label="Plether" fill="${highlights ? PLUM : INK}">
    <svg width="54" height="54" viewBox="0 0 211 211">${LOGOMARK}</svg>
    <svg x="72" width="199" height="54" viewBox="0 0 297 77">${LOGOTYPE}</svg>
  </g>
  <line x1="351" y1="6" x2="351" y2="48" stroke="${highlights ? PLUM : '#ffab96'}" stroke-opacity="0.38" stroke-width="2"/>
  ${subtitle}`
}

export const PEACH = '#ffb79b'
export const ORANGE = '#ff572d'
export const ORANGE_SUBTLE = '#3b1222'
export const GREEN = '#77e7b5'
export const RED = '#ff97ad'
export const INK = '#fff5f9'
export const SUBTLE = '#c9b5c8'

export function utc(iso?: string | null, fmt?: Pick<Messages['fmt'], 'date'>) {
  if (!iso) return null
  const d = new Date(iso)
  if (!Number.isFinite(d.getTime())) return null
  const month = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sept', 'Oct', 'Nov', 'Dec'][d.getUTCMonth()]
  const date = fmt ? fmt.date(d, { day: 'numeric', month: 'short', year: 'numeric' })
    : `${String(d.getUTCDate())} ${month} ${String(d.getUTCFullYear())}`
  return { date, time: d.toISOString().slice(11, 16) }
}

// Han, kana and Hangul use full-width fallback faces in the embedded SVG.
const wide = /[\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}\p{Script=Hangul}\u3000-\u303f\uff01-\uff60]/u

function characterWidth(c: string) {
  if (wide.test(c)) return 1
  if (/\p{M}/u.test(c)) return 0
  if (/[\u00a0\u202f]/.test(c)) return .29
  return /[iljI .,:·]/.test(c) ? .29 : /[mwMW%]/.test(c) ? .87 : /[A-Z0-9+−–<>]/.test(c) ? .68 : .56
}

// Estimate text width in ems for the worker and CLI, which have no browser
// text metrics. Keep equal-sized figures on both sides of each comparison.
export function textWidth(value: string) {
  let ems = 0
  for (const c of value) ems += characterWidth(c)
  return ems
}

export function fit(value: string, size: number, width = 1080) {
  return Math.min(size, Math.floor(width / textWidth(value)))
}

export function label(value: string, x: number, y: number, size: number, color = INK, anchor = 'start', weight = 700) {
  return `<text x="${String(x)}" y="${String(y)}" text-anchor="${anchor}" font-weight="${String(weight)}" font-size="${String(size)}" letter-spacing="${String(-size * .025)}" fill="${color}">${escapeXml(value)}</text>`
}

export function signedColor(value: number) {
  return value > 0 ? GREEN : value < 0 ? RED : INK
}

export function arrow(x: number, y: number, stroke = PEACH) {
  return `<path transform="translate(${String(x)} ${String(y)})" d="M-39 0H39M11 -28L39 0L11 28" stroke="${stroke}" stroke-width="7" stroke-linecap="round" stroke-linejoin="round" fill="none"/>`
}

export const LONG = '#83caff'
export const SHORT = '#cfadff'
export const WARNING = '#ffda65'
export const PLUM = '#200b18'

// Use the header's whitespace for referrals so the chart and metric area never shrink.
function referralBadge(url: string, highlights: boolean, right: number, tag: string) {
  const width = Math.max(72, Math.ceil(textWidth(tag) * 26) + 18)
  const size = Math.min(34, Math.floor((right - 88 - width) / (url.length * .61)))
  return `<g data-referral-badge="true" font-family="${MONO_FONT}" font-weight="700">
    <rect x="60" y="90" width="${String(width)}" height="36" fill="${highlights ? PLUM : PEACH}"/>
    <text x="${String(60 + width / 2)}" y="117" text-anchor="middle" fill="${highlights ? ORANGE : PLUM}" font-size="26">${escapeXml(tag)}</text>
    <text x="${String(76 + width)}" y="119" fill="${highlights ? PLUM : INK}" font-size="${String(size)}">${escapeXml(url)}</text>
  </g>`
}

// Every output uses the same canvas, typefaces, header and crop-safe margins.
interface FrameOptions {
  embeddedStyle?: string
  style?: ShareCardStyle
  headerRight?: number
  locale?: string
  referralUrl?: string | null
  referralTag?: string
  referralLabel?: string
}

export function frame(
  section: string, stamp: string, alt: string, body: string,
  { embeddedStyle = '', style = DEFAULT_CARD_STYLE, headerRight = 1140, locale, referralUrl,
    referralTag = 'REF', referralLabel = 'Referral' }: FrameOptions = {},
) {
  const highlights = style === 'orange'
  const subtle = highlights ? ORANGE_SUBTLE : SUBTLE
  const stampWidth = headerRight - SECTION_X - 28 - (section === 'Insights' ? 156 : textWidth(section) * 38)
  const units = Array.from(stamp).reduce((sum, char) => sum + (wide.test(char) ? 1 : .61), 0)
  const size = Math.max(1, Math.min(37, Math.floor(stampWidth / Math.max(1, units))))
  const lang = locale ? ` lang="${escapeXml(locale)}"` : ''
  return `<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="630" viewBox="0 0 1200 630" role="img"${lang}>
    <title>${escapeXml(referralUrl ? alt + ' · ' + referralLabel + ' ' + referralUrl : alt)}</title>
    <defs>${embeddedStyle}</defs>
    <rect width="1200" height="630" fill="${highlights ? ORANGE : PLUM}"/>
    <g transform="translate(0 ${referralUrl ? '24' : '48'})">${renderBrandLockup(section, highlights)}</g>
    <text x="${String(headerRight)}" y="${referralUrl ? '62' : '86'}" text-anchor="end" fill="${subtle}" font-family="${MONO_FONT}" font-size="${String(size)}" font-weight="700">${escapeXml(stamp)}</text>${referralUrl ? referralBadge(referralUrl, highlights, headerRight, referralTag) : ''}
    <path d="M60 138H${String(headerRight)}" stroke="${subtle}" stroke-opacity=".28" stroke-width="2"/>
    <g font-family="${SANS_FONT}">${body}</g>
  </svg>`
}
