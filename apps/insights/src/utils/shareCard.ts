import uncutSans500Url from '@fontsource/uncut-sans/files/uncut-sans-latin-500-normal.woff2?inline'
import uncutSans700Url from '@fontsource/uncut-sans/files/uncut-sans-latin-700-normal.woff2?inline'
import mono700Url from '@fontsource/jetbrains-mono/files/jetbrains-mono-latin-700-normal.woff2?inline'
import { DEFAULT_CARD_STYLE, withCardStyle, type ShareCardStyle } from '../share/style'
import { tradingWindow } from '../share/format'
import { isValidTradeIdParam } from './transactionPath'
import { cardCopy, cardSvg, cardText, type CardLanguage } from '../share/render'
import type { ShareCardData } from '../share/types'

export type * from '../share/types'
export { escapeXml } from '../share/frame'
export { cardText } from '../share/render'

export const SHARE_CARD_WIDTH = 1200
export const SHARE_CARD_HEIGHT = 630

const faces = [
  ['Uncut Sans', '500', uncutSans500Url],
  ['Uncut Sans', '700', uncutSans700Url],
  ['JetBrains Mono', '700', mono700Url],
].filter(([, , src]) => src.startsWith('data:')).map(([name, weight, src]) =>
  `@font-face{font-family:'${name}';font-style:normal;font-weight:${weight};src:url('${src}') format('woff2');}`,
).join('')

export interface ShareCardRenderOptions {
  style?: ShareCardStyle
  i18n?: CardLanguage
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

export function buildShareCardSvg(data: ShareCardData, options: ShareCardStyle | ShareCardRenderOptions = DEFAULT_CARD_STYLE) {
  const { style = DEFAULT_CARD_STYLE, referralCode, i18n } = typeof options === 'string' ? { style: options } : options
  const code = normalizeShareCardReferralCode(referralCode)
  // Anonymous returns and Macro events never carry a wallet-linked identifier.
  const referralUrl = code && 'networkName' in data ? formatShareCardReferralDisplayUrl(code, data.networkName) : null
  return cardSvg(data, faces ? `<style>${faces}</style>` : '', style, referralUrl, i18n)
}

export function svgToDataUrl(svg: string): string {
  return `data:image/svg+xml;charset=utf-8,${encodeURIComponent(svg)}`
}

export function shareCardFilename(data: ShareCardData, style: ShareCardStyle = DEFAULT_CARD_STYLE) {
  const name = cardFilename(data)
  return style === 'plum' ? name.replace(/\.png$/, '-plum.png') : name
}

function cardFilename(data: ShareCardData): string {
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
  const safe = (value: string) => value.replace(/[^a-zA-Z0-9_-]+/g, '-').replace(/^-|-$/g, '').toLowerCase()
  switch (data.kind) {
    case 'return_only': return 'plether-return.png'
    case 'liquidity_efficiency': return `plether-liquidity-${data.view}.png`
    case 'oracle_price': return `plether-oracle-${data.view === 'update' ? 'update-' + safe(data.updateId ?? '') : data.view}.png`
    case 'protocol_timelock': {
      const block = data.blockNumber ? '-' + safe(data.blockNumber) : ''
      return `plether-protocol-${data.phase}-${safe(data.parameterKey ?? data.parameterName)}${block}.png`
    }
    case 'trading_summary': return `plether-trading-${tradingWindow(data)}.png`
    case 'partnership_lockup': return `plether-partnership-${safe(data.partnerName)}.png`
    case 'division': return `plether-division-${safe(data.traderLabel)}-${data.provisional ? 'live' : 'published'}-${String(data.weekStart)}.png`
    case 'open_trade':
    case 'trade': return `plether-${data.kind}-${safe(data.txHash?.slice(0, 12) ?? data.traderLabel)}-${data.logIndex ?? 'fill'}.png`
    case 'position_lifecycle': return `plether-position-${safe(data.positionId)}.png`
    default: return `plether-${data.kind}-${safe(data.traderLabel)}.png`
  }
}

export function shareCardUrl(data: ShareCardData, origin: string, style: ShareCardStyle = DEFAULT_CARD_STYLE) {
  const url = cardUrl(data, origin)
  return url && data.kind !== 'partnership_lockup' ? withCardStyle(url, style) : url
}

function cardUrl(data: ShareCardData, origin: string): string | null {
  switch (data.kind) {
    case 'return_only': return null
    case 'macro_matrix':
    case 'macro_recap': return data.canonicalUrl || `${origin}/macro/${data.slug}`
    case 'liquidity_efficiency': return `${origin}/liquidity?card=${data.view}`
    case 'oracle_price': return data.view === 'update'
      ? data.updateId ? `${origin}/oracle/updates/${encodeURIComponent(data.updateId)}` : null
      : `${origin}/oracle?card=${data.view}`
    case 'protocol_timelock':
      if (data.phase === 'verified_drift') {
        return data.parameterKey && data.blockNumber
          ? `${origin}/protocol?param=${encodeURIComponent(data.parameterKey)}&block=${encodeURIComponent(data.blockNumber)}` : null
      }
      return data.phase === 'executed' && data.txHash ? `${origin}/tx/${data.txHash.toLowerCase()}` : null
    case 'trading_summary': return `${origin}/execution?card=${tradingWindow(data)}`
    case 'partnership_lockup': return data.shareUrl && /^https?:\/\//i.test(data.shareUrl) ? data.shareUrl : null
    case 'open_trade':
    case 'trade': return data.txHash && data.logIndex != null && isValidTradeIdParam(data.txHash + ':' + data.logIndex)
      ? `${origin}/tx/${data.txHash.toLowerCase()}?log=${encodeURIComponent(data.logIndex)}` : null
    case 'position_lifecycle': return `${origin}/wallets/${data.account.toLowerCase()}/positions/${encodeURIComponent(data.positionId)}`
    case 'position': return `${origin}/wallets/${data.account.toLowerCase()}?card=position` +
      (data.positionId ? `&position=${encodeURIComponent(data.positionId)}` : '')
    case 'division': return `${origin}/divisions/wallets/${data.account.toLowerCase()}?card=${data.provisional ? 'live' : 'published'}&week=${String(data.weekStart)}`
    case 'account': return `${origin}/wallets/${data.account.toLowerCase()}`
  }
}

// Reserve one space and one shortened URL. Use X's weighted ranges for
// generated text. Counting emoji sequences separately is conservative.
// https://docs.x.com/fundamentals/counting-characters
function fitsPost(text: string) {
  let length = 1 + 23
  for (const char of text.normalize('NFC')) {
    const single = char < '\u1100' || /[\u2000-\u200d\u2010-\u201f\u2032-\u2037]/u.test(char)
    length += single ? 1 : 2
    if (length > 280) return false
  }
  return true
}

export function shareCardCopy(data: ShareCardData, i18n?: CardLanguage) {
  const { text, compactText } = cardCopy(data, i18n)
  return { description: text, caption: compactText && !fitsPost(text) ? compactText : text }
}

export function buildShareTweetUrl(data: ShareCardData, pageUrl: string, text = cardText(data)) {
  if (data.kind === 'return_only') return null
  const params = new URLSearchParams({ text, url: pageUrl })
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
