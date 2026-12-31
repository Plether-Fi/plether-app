import { arrow as drawArrow, fit, INK, label as plainLabel, LONG, PEACH, PLUM, SHORT, SUBTLE, textWidth, utc } from './frame.ts'
import { highlightLabel } from './highlights.ts'
import { DEFAULT_CARD_STYLE, type ShareCardStyle } from './style.ts'
import type { Messages } from '../i18n/sharing'
import source from '../i18n/sharing/en.json' with { type: 'json' }
import { cardNumbers } from './format.ts'
import type { Network } from './types'

export interface Artwork {
  section: string
  stamp: string
  headerRight?: number
  body: string
  text: string
  compactText?: string
}

export function join(...parts: (string | false | null | undefined)[]) {
  return parts.filter(Boolean).join(' · ')
}

function timestamp(data: Network, when?: string | null, i18n?: Messages) {
  const at = utc(when, i18n?.fmt)
  if (!at) return { stamp: data.networkName, source: data.networkName, dateTime: '' }
  const testnet = /testnet|sepolia/i.test(data.networkName)
  const date = i18n && when && at.date.length > 14
    ? i18n.fmt.date(new Date(when), { day: '2-digit', month: '2-digit', year: 'numeric' }) : at.date
  const dateTime = `${date} ${at.time} UTC`
  const stamp = testnet ? 'Sepolia ' + dateTime : join(date, at.time + ' UTC')
  // The caption has space for the full chain name even on a narrow card.
  const source = i18n ? join(data.networkName, dateTime) : stamp
  return { stamp, source, dateTime }
}

interface HeadingOptions {
  tag?: string
  right?: number
  tagColor?: string
  titleColor?: string
  y?: number
}

export type CardLayout = ReturnType<typeof createCardLayout>

export function createCardLayout(style: ShareCardStyle = DEFAULT_CARD_STYLE, i18n?: Messages) {
  const highlights = style === 'orange'
  const numbers = cardNumbers(i18n)
  const copy = (key: keyof typeof source) => i18n?.t(key) ?? source[key]
  const stamp = (data: Network, when?: string | null) => timestamp(data, when, i18n)
  const label = highlights ? highlightLabel : plainLabel
  const accent = highlights ? INK : PEACH
  const arrow = (x: number, y: number) => drawArrow(x, y, highlights ? PLUM : PEACH)

  function line(text: string, y: number, size = 48, color = SUBTLE, width = 1080) {
    return label(text, 60, y, fit(text, size, width), color, 'start', 500)
  }

  function heading(title: string, { tag, right = 1140, tagColor = accent, titleColor = INK, y = 229 }: HeadingOptions = {}) {
    const handle = tag?.startsWith('@') && textWidth(tag) > 10 ? Array.from(tag) : null
    const name = handle && handle.length > 12 ? handle.slice(0, 12).join('') + '…' : tag
    const available = right - 60
    const tagSize = name ? fit(name, 44, Math.min(395, available * .37)) : 0
    const width = name ? available - 40 - textWidth(name) * tagSize : available
    return label(title, 60, y, fit(title, 65, width), titleColor) +
      (name ? label(name, right, y - 2, tagSize, tagColor, 'end', 500) : '')
  }

  // Keep the vertical center stable as large balances or currency units change.
  function figure(value: string, color = INK, y = 357, size = 144, width = 1080) {
    const actual = fit(value, size, width)
    return label(value, 60, y + Math.round(.35 * actual), actual, value === numbers.na ? SUBTLE : color)
  }

  function pair(left: string, right: string, y: number, size = 46, leftColor = INK, rightColor = INK) {
    const font = Math.min(size, Math.floor(1020 / (textWidth(left) + textWidth(right))))
    const row = left + right
    return label(left, 60, y, font, leftColor, 'start', 500, row) + label(right, 1140, y, font, rightColor, 'end', 500, row)
  }

  return { highlights, label, accent, arrow, heading, figure, line, pair, numbers, copy, i18n, stamp }
}

export function sideColor(side?: string | null) {
  return side === 'long' ? LONG : side === 'short' ? SHORT : INK
}

export function splitLines(text: string, maxLines: number, size: number) {
  const words = text.trim().split(/\s+/)
  const lines: string[] = []
  let current = ''
  for (const word of words) {
    const next = current ? current + ' ' + word : word
    if (current && textWidth(next) * size > 1080) {
      lines.push(current)
      current = word
    } else current = next
  }
  if (current) lines.push(current)
  if (lines.length > maxLines) lines[maxLines - 1] += '…'
  return lines.slice(0, maxLines)
}
