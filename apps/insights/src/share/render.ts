import type { Messages as MacroMessages } from '../i18n/macro'
import type { Messages } from '../i18n/sharing'
import { protocolComparison } from '../utils/protocolParam.ts'
import { buildMacroMatrixCardSvg, buildMacroRecapCardSvg, macroCardText } from '../macro/macroCardSvg.js'
import { LOGOTYPE } from './brandArtwork.ts'
import { fit, frame, INK, PEACH, PLUM, SUBTLE, textWidth } from './frame.ts'
import { createCardLayout, join, splitLines, type Artwork, type CardLayout } from './layout.ts'
import { DEFAULT_CARD_STYLE, type ShareCardStyle } from './style.ts'
import { oracleArtwork } from './oracleArtwork.ts'
import { poolArtwork, tradingArtwork } from './poolArtwork.ts'
import { accountArtwork, divisionArtwork, privateArtwork, receiptArtwork } from './traderArtwork.ts'
import type { PartnershipLockupShareCardData, ProtocolTimelockShareCardData, ShareCardData, SummaryCard } from './types'

function protocolArtwork(data: ProtocolTimelockShareCardData, layout: CardLayout): Artwork {
  const { heading, pair, label, arrow, line, copy, i18n } = layout
  const drift = data.phase === 'verified_drift'
  const queued = data.phase === 'queued'
  const state = drift ? i18n?.t('analytics.verified') ?? 'Verified'
    : queued ? copy('sharing.card.queued') : i18n?.t('analytics.executed') ?? 'Executed'
  const oldLabel = copy(drift ? 'sharing.card.releaseDefault' : 'sharing.card.previousValue')
  const newLabel = copy(queued ? 'sharing.card.proposedValue' : 'sharing.card.live')
  const block = data.blockNumber && /^\d+$/.test(data.blockNumber)
    ? i18n?.t('sharing.block', { block: i18n.fmt.block(data.blockNumber) }) ?? 'Block ' + BigInt(data.blockNumber).toLocaleString('en-US') : ''
  const { stamp, source } = layout.stamp(data, data.effectiveAt)
  const detail = join(data.contractName, block || data.delayLabel)
  // Keep the full comparison in the caption. In the image, show just the
  // basis points rather than presenting the same change in two units.
  const comparison = data.comparison
  const values = comparison && i18n ? protocolComparison(comparison.previous, comparison.current, comparison.unit, i18n) : data
  const bps = (raw: string) => i18n?.t('analytics.unit.bps', { value: i18n.fmt.number(BigInt(raw)) })
    ?? BigInt(raw).toLocaleString('en-US') + ' bps'
  const oldValue = comparison?.unit === 'bps' ? bps(comparison.previous) : values.oldValue
  const newValue = comparison?.unit === 'bps' ? bps(comparison.current) : values.newValue
  const left = textWidth(oldValue)
  const right = textWidth(newValue)
  const size = Math.min(132, Math.floor(910 / (left + right)))
  const y = 410 + Math.round(.35 * size)
  return {
    section: copy('sharing.card.protocol'), stamp,
    body: heading(data.parameterName, { tag: state }) + pair(oldLabel, newLabel, 315, 47, SUBTLE, SUBTLE) +
      label(oldValue, 60, y, size, SUBTLE) + arrow(600 + (left - right) * size / 2, 410) +
      label(newValue, 1140, y, size, INK, 'end') + line(detail, 563, 45),
    text: join(data.parameterName, state,
      drift && i18n ? i18n.t('sharing.releaseDefault', { value: values.oldValue }) : oldLabel + ' ' + values.oldValue,
      !queued && i18n ? i18n.t('sharing.live', { value: values.newValue }) : newLabel + ' ' + values.newValue, detail, source),
  }
}

function partnershipArtwork(data: PartnershipLockupShareCardData, { label, copy, highlights }: CardLayout): Artwork {
  const partner = '× ' + data.partnerName
  // Align the original wordmark's baseline (y=58 in the artwork) to the partner name.
  const logoRatio = 297 / 77
  const typeSize = Math.min(94, Math.floor(1080 / (logoRatio + .25 + textWidth(partner))))
  const width = typeSize * logoRatio
  const logo = `<svg x="60" y="${String(250 - typeSize * 58 / 77)}" width="${String(width)}" height="${String(typeSize)}" viewBox="0 0 297 77" aria-label="Plether" fill="${highlights ? PLUM : INK}">${LOGOTYPE}</svg>`
  const headline = splitLines(data.headline, 3, 74)
  const size = Math.min(...headline.map(row => fit(row, 74)))
  return {
    section: copy('sharing.card.partners'), stamp: data.networkName,
    body: logo + label(partner, 60 + width + typeSize * .25, 250, typeSize, INK) + headline.map((row, i) =>
      label(row, 60, 365 + i * 90, size, INK, 'start', 500)).join(''),
    text: join('Plether ' + partner, data.headline, data.networkName),
  }
}

type Card = ShareCardData | SummaryCard

// Only Macro routes supply the desk catalog and its observation formatters.
// Nothing in the serialized card or public URL depends on this binding.
export type CardLanguage = Messages & { macro?: MacroMessages }

function artwork(data: Exclude<Card, { kind: 'macro_matrix' | 'macro_recap' }>, layout: CardLayout): Artwork {
  switch (data.kind) {
    case 'account': return accountArtwork(data, layout)
    case 'return_only': return privateArtwork(data, layout)
    case 'trade':
    case 'open_trade':
    case 'position':
    case 'position_lifecycle': return receiptArtwork(data, layout)
    case 'division': return divisionArtwork(data, layout)
    case 'trading_summary': return tradingArtwork(data, layout)
    case 'liquidity_efficiency': return poolArtwork(data, layout)
    case 'oracle_price': return oracleArtwork(data, layout)
    case 'protocol_timelock': return protocolArtwork(data, layout)
    case 'partnership_lockup': return partnershipArtwork(data, layout)
    case 'summary': return {
      section: data.section, stamp: data.stamp ?? '',
      body: layout.heading(data.title) + layout.figure(data.value, PEACH) + layout.line(data.caption, 540, 50),
      text: join(data.title, data.value, data.caption, data.stamp),
    }
  }
}

export function cardCopy(data: Card, i18n?: CardLanguage): Pick<Artwork, 'text' | 'compactText'> {
  if (data.kind === 'macro_matrix' || data.kind === 'macro_recap') return { text: macroCardText(data, i18n?.macro) }
  const { text, compactText } = artwork(data, createCardLayout(DEFAULT_CARD_STYLE, i18n))
  return { text, compactText }
}

export function cardText(data: Card, i18n?: CardLanguage) {
  return cardCopy(data, i18n).text
}

export function cardSvg(
  data: Card, embeddedStyle = '', style: ShareCardStyle = DEFAULT_CARD_STYLE, referralUrl?: string | null, i18n?: CardLanguage,
) {
  if (data.kind === 'macro_matrix') return buildMacroMatrixCardSvg(data, embeddedStyle, style, i18n?.macro)
  if (data.kind === 'macro_recap') return buildMacroRecapCardSvg(data, embeddedStyle, style, i18n?.macro)
  const { section, stamp, body, text, headerRight } = artwork(data, createCardLayout(style, i18n))
  return frame(section, stamp, text, body, {
    embeddedStyle, style, headerRight, locale: i18n?.locale,
    referralUrl: data.kind === 'return_only' ? null : referralUrl,
    referralTag: i18n?.t('sharing.card.ref'), referralLabel: i18n?.t('sharing.card.referralLink'),
  })
}
