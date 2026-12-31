import { INK, label, ORANGE_SUBTLE, PLUM, SUBTLE } from './frame.ts'

// Uncut Sans advances in thousandths of an em, measured from the bundled
// fonts. SVG in the Worker and CLI has no DOM to measure a text background.
const glyphs = " !\"#$%&'()*+,-./0123456789:;<=>?@ABCDEFGHIJKLMNOPQRSTUVWXYZ[\\]^_`abcdefghijklmnopqrstuvwxyz{|}~−×·…—–"
const medium = [
  233, 339, 447, 736, 604, 785, 684, 280, 352, 352, 520, 606, 257, 492, 247, 504,
  683, 565, 618, 631, 722, 614, 649, 563, 635, 649, 252, 257, 606, 606, 606, 547,
  856, 653, 609, 753, 676, 561, 546, 798, 679, 261, 568, 625, 521, 861, 726, 777,
  589, 798, 625, 604, 631, 668, 627, 879, 619, 571, 590, 381, 504, 381, 606, 338,
  447, 539, 594, 557, 594, 546, 386, 594, 561, 259, 267, 538, 238, 869, 561, 571,
  594, 594, 386, 521, 391, 556, 513, 770, 503, 529, 474, 466, 290, 466, 606, 606,
  606, 253, 680, 872, 672,
]
const bold = [
  200, 389, 530, 785, 631, 794, 726, 315, 386, 386, 520, 619, 290, 485, 280, 528,
  716, 598, 651, 666, 749, 647, 685, 590, 668, 685, 285, 290, 619, 619, 619, 580,
  843, 689, 636, 774, 703, 588, 573, 825, 706, 288, 595, 662, 548, 888, 746, 804,
  616, 811, 652, 631, 658, 695, 664, 925, 662, 608, 610, 396, 528, 396, 619, 345,
  474, 566, 621, 578, 621, 566, 413, 621, 588, 290, 293, 581, 265, 896, 588, 591,
  621, 621, 413, 547, 418, 583, 559, 783, 546, 575, 487, 512, 323, 512, 619, 619,
  619, 280, 820, 865, 665,
]

// Numeric kerning is particularly visible around decimal points and groups
// of thousands. Rows and columns follow 0–9 then the shared dot/comma.
const numbers = '0123456789.'
const numberKerning = [
  [-15, -10, -20, -20, -5, 0, -15, -40, 0, -15, -60],
  [-30, -15, 0, -15, -60, -15, -30, -60, 0, -15, 10],
  [-15, -20, -5, -15, -45, -10, -15, -30, -5, -10, -5],
  [-15, -15, -10, -15, -5, -5, -15, -30, -10, -5, -40],
  [-25, -30, -10, -25, 10, -10, -25, -30, -5, -15, -40],
  [-25, -30, -15, -30, -5, 0, -25, -30, -5, -15, -30],
  [-15, -20, -20, -15, -5, -10, -15, -15, -10, -20, -40],
  [-20, -35, -15, -30, -60, -10, -20, 20, -15, -15, -150],
  [0, -10, -5, -15, 0, 0, 0, -20, 10, -5, -10],
  [-15, -10, -20, -20, -5, 0, -15, -40, 0, -15, -60],
  [-50, -20, -5, -20, -30, -25, -50, -80, -10, -20, -20],
]

function advance(text: string, size: number, weight: number) {
  const widths = weight === 500 ? medium : bold
  let units = 0
  let previous = -1
  for (const char of text) {
    // Accented Latin letters advance like their base character. Count
    // non-breaking group separators as spaces, not full-width glyphs.
    const base = /[\u00a0\u202f]/.test(char) ? ' ' : char.normalize('NFD')[0]
    units += (widths[glyphs.indexOf(base)] ?? 1000) - 25 // -0.025em tracking
    const index = numbers.indexOf(char === ',' ? '.' : char)
    if (weight === 700 && previous >= 0 && index >= 0) units += numberKerning[previous][index]
    previous = index
  }
  return Math.round(units * size / 1000)
}

// A tone encodes the same information as the colored type on Plum. Keep
// neutral text on the canvas and use the tone as a highlighter behind ink.
export function highlightLabel(
  value: string, x: number, y: number, size: number, tone = INK, anchor = 'start', weight = 700, row = value,
) {
  const text = label(value, x, y, size, tone === SUBTLE ? ORANGE_SUBTLE : PLUM, anchor, weight)
  if (!value || tone === INK || tone === SUBTLE) return text
  const width = advance(value, size, weight)
  const start = x - (anchor === 'end' ? width : anchor === 'middle' ? width / 2 : 0)
  const left = Math.max(42, start - 18)
  const right = Math.min(1158, start + width + 18)
  const padding = size >= 90 ? 13 : 8
  const extended = /[^\x20-\x7e−×·…—–\u00a0\u202f]/u.test(row)
  const descent = /[gjpqy]/.test(row) || extended ? .22 : row.includes(',') ? .16 : .02
  const top = y - Math.round(size * (extended ? .89 : .72)) - padding
  const bottom = y + Math.round(size * descent) + padding
  return `<rect x="${String(left)}" y="${String(top)}" width="${String(right - left)}" height="${String(bottom - top)}" fill="${tone}"/>` + text
}
