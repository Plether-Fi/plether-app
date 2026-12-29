import { buildMacroMatrixCardSvg, buildMacroRecapCardSvg, macroCardText } from '../macro/macroCardSvg.js'
import { fit, frame, INK, PEACH, SUBTLE, textWidth } from './frame.ts'
import { createCardLayout, join, splitLines, timestamp, type Artwork, type CardLayout } from './layout.ts'
import { DEFAULT_CARD_STYLE, type ShareCardStyle } from './style.ts'
import { oracleArtwork } from './oracleArtwork.ts'
import { poolArtwork, tradingArtwork } from './poolArtwork.ts'
import { accountArtwork, divisionArtwork, privateArtwork, receiptArtwork } from './traderArtwork.ts'
import type { PartnershipLockupShareCardData, ProtocolTimelockShareCardData, ShareCardData, SummaryCard } from './types'

function protocolArtwork(data: ProtocolTimelockShareCardData, { heading, pair, label, arrow, line }: CardLayout): Artwork {
  const drift = data.phase === 'verified_drift'
  const queued = data.phase === 'queued'
  const state = drift ? 'Verified' : queued ? 'Queued' : 'Executed'
  const oldLabel = drift ? 'Release default' : 'Previous value'
  const newLabel = queued ? 'Proposed value' : 'On-chain value'
  const block = data.blockNumber && /^\d+$/.test(data.blockNumber)
    ? 'Block ' + BigInt(data.blockNumber).toLocaleString('en-US') : ''
  const stamp = timestamp(data, data.effectiveAt)
  const detail = join(data.contractName, block || data.delayLabel)
  // Bps and percentages are two ways of expressing a single parameter.
  const simplify = (value: string) => /^[\d.]+% \(([\d,]+ bps)\)$/.exec(value)?.[1] ?? value
  const oldValue = simplify(data.oldValue)
  const newValue = simplify(data.newValue)
  const left = textWidth(oldValue)
  const right = textWidth(newValue)
  const size = Math.min(132, Math.floor(910 / (left + right)))
  const y = 410 + Math.round(.35 * size)
  return {
    section: 'Protocol', stamp,
    body: heading(data.parameterName, { tag: state }) + pair(oldLabel, newLabel, 315, 47, SUBTLE, SUBTLE) +
      label(oldValue, 60, y, size, SUBTLE) + arrow(600 + (left - right) * size / 2, 410) +
      label(newValue, 1140, y, size, INK, 'end') + line(detail, 563, 45),
    text: join(data.parameterName, state, oldLabel + ' ' + data.oldValue, newLabel + ' ' + data.newValue, detail, stamp),
  }
}

function partnershipArtwork(data: PartnershipLockupShareCardData, { label }: CardLayout): Artwork {
  const title = 'Plether × ' + data.partnerName
  const headline = splitLines(data.headline, 3, 74)
  const size = Math.min(...headline.map(row => fit(row, 74)))
  return {
    section: 'Partners', stamp: data.networkName,
    body: label(title, 60, 250, fit(title, 94), PEACH) + headline.map((row, i) =>
      label(row, 60, 365 + i * 90, size, INK, 'start', 500)).join(''),
    text: join(title, data.headline, data.networkName),
  }
}

type Card = ShareCardData | SummaryCard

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

export function cardText(data: Card) {
  if (data.kind === 'macro_matrix' || data.kind === 'macro_recap') return macroCardText(data)
  return artwork(data, createCardLayout()).text
}

export function cardSvg(
  data: Card, embeddedStyle = '', style: ShareCardStyle = DEFAULT_CARD_STYLE, referralUrl?: string | null,
) {
  if (data.kind === 'macro_matrix') return buildMacroMatrixCardSvg(data, embeddedStyle, style)
  if (data.kind === 'macro_recap') return buildMacroRecapCardSvg(data, embeddedStyle, style)
  const { section, stamp, body, text, headerRight } = artwork(data, createCardLayout(style))
  return frame(section, stamp, text, body, embeddedStyle, style, data.kind === 'return_only' ? null : referralUrl, headerRight)
}
