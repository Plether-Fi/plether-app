import { arrow as drawArrow, fit, INK, label as plainLabel, LONG, PEACH, PLUM, SHORT, SUBTLE, textWidth, utc } from './frame.ts'
import { highlightLabel } from './highlights.ts'
import { DEFAULT_CARD_STYLE, type ShareCardStyle } from './style.ts'
import { NA } from './format.ts'
import type { Network } from './types'

export interface Artwork {
  section: string
  stamp: string
  headerRight?: number
  body: string
  text: string
}

export function join(...parts: (string | false | null | undefined)[]) {
  return parts.filter(Boolean).join(' · ')
}

export function timestamp(data: Network, when?: string | null) {
  const at = utc(when)
  const testnet = /testnet|sepolia/i.test(data.networkName)
  if (testnet && at) return `Sepolia ${at.date} ${at.time} UTC`
  return join(at?.date, at && at.time + ' UTC') || data.networkName
}

interface HeadingOptions {
  tag?: string
  right?: number
  tagColor?: string
  titleColor?: string
  y?: number
}

export type CardLayout = ReturnType<typeof createCardLayout>

export function createCardLayout(style: ShareCardStyle = DEFAULT_CARD_STYLE) {
  const highlights = style === 'orange'
  const label = highlights ? highlightLabel : plainLabel
  const accent = highlights ? INK : PEACH
  const arrow = (x: number, y: number) => drawArrow(x, y, highlights ? PLUM : PEACH)

  function line(text: string, y: number, size = 48, color = SUBTLE, width = 1080) {
    return label(text, 60, y, fit(text, size, width), color, 'start', 500)
  }

  function heading(title: string, { tag, right = 1140, tagColor = accent, titleColor = INK, y = 229 }: HeadingOptions = {}) {
    const name = tag && textWidth(tag) > 10 ? Array.from(tag).slice(0, 12).join('') + '…' : tag
    const available = right - 60
    const tagSize = name ? fit(name, 44, Math.min(395, available * .37)) : 0
    const width = name ? available - 40 - textWidth(name) * tagSize : available
    return label(title, 60, y, fit(title, 65, width), titleColor) +
      (name ? label(name, right, y - 2, tagSize, tagColor, 'end', 500) : '')
  }

  // Keep the vertical center stable as large balances or currency units change.
  function figure(value: string, color = INK, y = 357, size = 144, width = 1080) {
    const actual = fit(value, size, width)
    return label(value, 60, y + Math.round(.35 * actual), actual, value === NA ? SUBTLE : color)
  }

  function pair(left: string, right: string, y: number, size = 46, leftColor = INK, rightColor = INK) {
    const font = Math.min(size, Math.floor(1020 / (textWidth(left) + textWidth(right))))
    const row = left + right
    return label(left, 60, y, font, leftColor, 'start', 500, row) + label(right, 1140, y, font, rightColor, 'end', 500, row)
  }

  return { highlights, label, accent, arrow, heading, figure, line, pair }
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
