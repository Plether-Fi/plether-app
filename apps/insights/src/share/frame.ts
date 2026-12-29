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

function renderBrandLockup(section: string, highlights: boolean) {
  const mark = highlights ? PLUM : '#FFF5F9'
  return `<g>
    <g transform="translate(56, 45) scale(0.19)">
      <path d="M178.41 206.91C194.343 206.91 207.26 193.993 207.26 178.06C207.26 162.127 194.343 149.21 178.41 149.21C162.477 149.21 149.56 162.127 149.56 178.06C149.56 193.993 162.477 206.91 178.41 206.91Z" fill="${mark}"/>
      <path d="M65.13 72.82H0.27V137.64H65.13V72.82Z" fill="${mark}"/>
      <path d="M65.4 145.64H0V210.47H65.4V145.64Z" fill="${mark}"/>
      <path d="M137.99 145.64H73.13V210.47H137.99V145.64Z" fill="${mark}"/>
      <path d="M137.98 0H73.13V64.82H137.98V0Z" fill="${mark}"/>
      <path d="M65.13 0H0.28V64.82H65.13V0Z" fill="${mark}"/>
      <path d="M210.84 0H145.98V64.82H210.84V0Z" fill="${mark}"/>
      <path d="M210.84 72.82H145.98V137.64H210.84V72.82Z" fill="${mark}"/>
      <path d="M73.13 72.82V137.64H137.99V72.82H73.13ZM105.56 134.08C89.63 134.08 76.71 121.17 76.71 105.23C76.71 89.29 89.63 76.39 105.56 76.39C121.49 76.39 134.41 89.3 134.41 105.23C134.41 121.16 121.49 134.08 105.56 134.08Z" fill="${mark}"/>
    </g>
    <text x="110" y="73" fill="${highlights ? PLUM : INK}" font-family="${SANS_FONT}" font-size="27" font-weight="700" letter-spacing="-0.4">Plether</text>
    <line x1="216" y1="50" x2="216" y2="80" stroke="${highlights ? PLUM : '#ffab96'}" stroke-opacity="0.38" stroke-width="1.4" />
    <text x="232" y="73" fill="${highlights ? PLUM : PEACH}" font-family="${SANS_FONT}" font-size="27" font-weight="700">${escapeXml(section)}</text>
  </g>`
}

export const PEACH = '#ffb79b'
export const ORANGE = '#ff572d'
export const ORANGE_SUBTLE = '#3b1222'
export const GREEN = '#77e7b5'
export const RED = '#ff97ad'
export const INK = '#fff5f9'
export const SUBTLE = '#c9b5c8'

export function utc(iso?: string | null) {
  if (!iso) return null
  const d = new Date(iso)
  if (!Number.isFinite(d.getTime())) return null
  const month = ['Jan', 'Feb', 'Mar', 'Apr', 'May', 'Jun', 'Jul', 'Aug', 'Sept', 'Oct', 'Nov', 'Dec'][d.getUTCMonth()]
  return { date: `${String(d.getUTCDate())} ${month} ${String(d.getUTCFullYear())}`, time: d.toISOString().slice(11, 16) }
}

// Estimate text width in ems for the worker and CLI, which have no browser
// text metrics. Keep equal-sized figures on both sides of each comparison.
export function textWidth(value: string) {
  let ems = 0
  for (const c of value) {
    ems += /[iljI .,:·]/.test(c) ? .29 : /[mwMW%]/.test(c) ? .87 : /[A-Z0-9+−–<>]/.test(c) ? .68 : .56
  }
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
function referralBadge(url: string, highlights: boolean, right: number) {
  const size = Math.min(34, Math.floor((right - 160) / (url.length * .61)))
  return `<g data-referral-badge="true" font-family="${MONO_FONT}" font-weight="700">
    <rect x="60" y="90" width="72" height="36" fill="${highlights ? PLUM : PEACH}"/>
    <text x="96" y="117" text-anchor="middle" fill="${highlights ? ORANGE : PLUM}" font-size="26">REF</text>
    <text x="148" y="119" fill="${highlights ? PLUM : INK}" font-size="${String(size)}">${escapeXml(url)}</text>
  </g>`
}

// Every output uses the same canvas, typefaces, header and crop-safe margins.
export function frame(
  section: string, stamp: string, alt: string, body: string, embeddedStyle = '', style: ShareCardStyle = DEFAULT_CARD_STYLE,
  referralUrl?: string | null, headerRight = 1140,
) {
  const highlights = style === 'orange'
  const subtle = highlights ? ORANGE_SUBTLE : SUBTLE
  const stampWidth = headerRight - (334 + textWidth(section) * 38)
  const size = Math.min(37, Math.floor(stampWidth / Math.max(1, stamp.length * .61)))
  return `<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="630" viewBox="0 0 1200 630" role="img">
    <title>${escapeXml(referralUrl ? alt + ' · Referral ' + referralUrl : alt)}</title>
    <defs>${embeddedStyle}</defs>
    <rect width="1200" height="630" fill="${highlights ? ORANGE : PLUM}"/>
    <g transform="translate(-18 ${referralUrl ? '-40' : '-16'}) scale(1.4)">${renderBrandLockup(section, highlights)}</g>
    <text x="${String(headerRight)}" y="${referralUrl ? '62' : '86'}" text-anchor="end" fill="${subtle}" font-family="${MONO_FONT}" font-size="${String(size)}" font-weight="700">${escapeXml(stamp)}</text>${referralUrl ? referralBadge(referralUrl, highlights, headerRight) : ''}
    <path d="M60 138H${String(headerRight)}" stroke="${subtle}" stroke-opacity=".28" stroke-width="2"/>
    <g font-family="${SANS_FONT}">${body}</g>
  </svg>`
}
