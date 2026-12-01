import { promises as fs } from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { brandPalette } from './generate-diagrams.mjs'
import { insightsBanners } from './insights-banner-catalog.mjs'

const root = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const out = path.join(root, '.gitbook/assets/banners')
const check = process.argv.includes('--check')

const W = 640
const PAD_X = 28
const BODY_MAX_WIDTH = 580
const FONT_BODY = 22
const LINE_BODY = 30
const BTN_W = 158
const BTN_H = 42

const P = brandPalette

// Unified Plether Insights brand accent across all banners:
// #FF512F orange left stripe (graphics only) + high-contrast #FFAB96 peach eyebrow/CTA.
const BANNER_ACCENT = Object.freeze({
  label: P.peach,
  stripe: P.orange,
})

const esc = s =>
  String(s)
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;')
    .replaceAll('"', '&quot;')

function width(text, size) {
  return (
    [...text].reduce(
      (sum, c) =>
        sum +
        (/[MW@%]/.test(c)
          ? 0.92
          : /[ilI.,:;'!| ]/.test(c)
            ? 0.32
            : /[A-Z0-9]/.test(c)
              ? 0.7
              : 0.58),
      0,
    ) * size
  )
}

function wrap(text, maxWidth, size) {
  return String(text)
    .split('\n')
    .flatMap(paragraph => {
      const lines = []
      let current = ''
      for (const word of paragraph.split(/\s+/).filter(Boolean)) {
        const candidate = current ? `${current} ${word}` : word
        if (current && width(candidate, size) > maxWidth) {
          lines.push(current)
          current = word
        } else {
          current = candidate
        }
      }
      if (current) lines.push(current)
      return lines
    })
}

// Self-contained Plether geometric mark (derived from darklogo.svg).
function pletherMark(x, y, size, color, opacity = 1) {
  const s = (size / 211).toFixed(4)
  return [
    `<g transform="translate(${x} ${y}) scale(${s})" opacity="${opacity}">`,
    `<path d="M178.41 206.91C194.343 206.91 207.26 193.993 207.26 178.06C207.26 162.127 194.343 149.21 178.41 149.21C162.477 149.21 149.56 162.127 149.56 178.06C149.56 193.993 162.477 206.91 178.41 206.91Z" fill="${color}"/>`,
    `<path d="M65.13 72.82H0.27V137.64H65.13V72.82Z" fill="${color}"/>`,
    `<path d="M65.4 145.64H0V210.47H65.4V145.64Z" fill="${color}"/>`,
    `<path d="M137.99 145.64H73.13V210.47H137.99V145.64Z" fill="${color}"/>`,
    `<path d="M137.98 0H73.13V64.82H137.98V0Z" fill="${color}"/>`,
    `<path d="M65.13 0H0.28V64.82H65.13V0Z" fill="${color}"/>`,
    `<path d="M210.84 0H145.98V64.82H210.84V0Z" fill="${color}"/>`,
    `<path d="M210.84 72.82H145.98V137.64H210.84V72.82Z" fill="${color}"/>`,
    `<path d="M73.13 72.82V137.64H137.99V72.82H73.13ZM105.56 134.08C89.63 134.08 76.71 121.17 76.71 105.23C76.71 89.29 89.63 76.39 105.56 76.39C121.49 76.39 134.41 89.3 134.41 105.23C134.41 121.16 121.49 134.08 105.56 134.08Z" fill="${color}"/>`,
    '</g>',
  ].join('\n')
}

// Consistent sharp-cornered "Insights" + Material open_in_new glyph (0px border-radius).
function insightsButton(x, y) {
  const ix = x + 118
  const iy = y + 11
  return [
    `<rect x="${x}" y="${y}" width="${BTN_W}" height="${BTN_H}" fill="${P.peach}"/>`,
    `<text x="${x + 22}" y="${y + 29}" font-size="22" font-weight="700" fill="${P.plum}" data-max-width="96">Insights</text>`,
    `<g transform="translate(${ix} ${iy}) scale(0.8333)" fill="${P.plum}">`,
    '<path d="M3 3H11V5H5V19H19V13H21V21H3V3Z"/>',
    '<path d="M14 3H21V10H19V6.41L9.71 15.71L8.29 14.29L17.59 5H14V3Z"/>',
    '</g>',
  ].join('\n')
}

export function renderInsightsBanner(spec) {
  const headlineLines = wrap(spec.headline, BODY_MAX_WIDTH, 28)
  const bodyLines = wrap(spec.body, BODY_MAX_WIDTH, FONT_BODY)

  const eyebrowY = 44
  const headlineTop = 62
  const headlineLeading = 34
  const headlineHeight = headlineLines.length * headlineLeading
  const bodyTop = headlineTop + headlineHeight + 4
  const bodyHeight = bodyLines.length * LINE_BODY
  const dividerY = bodyTop + bodyHeight + 12
  const btnY = dividerY + 12
  const H = btnY + BTN_H + 14

  const parts = [
    `<rect width="${W}" height="${H}" fill="${P.plum}" stroke="${P.panel}" stroke-width="2"/>`,
    `<rect x="0" y="0" width="7" height="${H}" fill="${BANNER_ACCENT.stripe}"/>`,
    // Green live status dot
    `<circle cx="34" cy="36" r="10" fill="${P.green}" opacity="0.22"/>`,
    `<circle cx="34" cy="36" r="5.5" fill="${P.green}"/>`,
    `<text x="52" y="${eyebrowY}" font-size="22" font-weight="700" fill="${BANNER_ACCENT.label}" data-max-width="556">LIVE · ${esc(spec.pillar)}</text>`,
  ]

  headlineLines.forEach((line, i) => {
    parts.push(
      `<text x="${PAD_X}" y="${headlineTop + 26 + i * headlineLeading}" font-size="28" font-weight="700" fill="${P.cream}" data-max-width="${BODY_MAX_WIDTH}">${esc(line)}</text>`,
    )
  })

  bodyLines.forEach((line, i) => {
    parts.push(
      `<text x="${PAD_X}" y="${bodyTop + 20 + i * LINE_BODY}" font-size="${FONT_BODY}" font-weight="400" fill="${P.mutedInk}" data-max-width="${BODY_MAX_WIDTH}">${esc(line)}</text>`,
    )
  })

  const btnX = W - PAD_X - BTN_W
  parts.push(
    `<path d="M${PAD_X} ${dividerY} L${W - PAD_X} ${dividerY}" stroke="${P.panel}" stroke-width="1.5" fill="none"/>`,
    pletherMark(PAD_X, btnY + 10, 22, P.peach, 0.9),
    `<text x="${PAD_X + 32}" y="${btnY + 29}" font-size="22" font-weight="400" fill="${P.mutedInk}" data-max-width="${btnX - (PAD_X + 32) - 16}">${esc(spec.routeLabel)}</text>`,
    insightsButton(btnX, btnY),
  )

  return [
    `<svg xmlns="http://www.w3.org/2000/svg" width="${W}" height="${H}" viewBox="0 0 ${W} ${H}" role="img" aria-labelledby="${spec.id}-title ${spec.id}-desc" focusable="false">`,
    `<title id="${spec.id}-title">${esc(spec.headline)}</title>`,
    `<desc id="${spec.id}-desc">${esc(spec.alt)}</desc>`,
    `<style>text{font-family:'Uncut Sans',-apple-system,BlinkMacSystemFont,'Segoe UI',Arial,Helvetica,sans-serif}</style>`,
    ...parts,
    '</svg>\n',
  ].join('\n')
}

async function main() {
  if (!check) await fs.mkdir(out, { recursive: true })
  const expectedNames = new Set(insightsBanners.map(b => `${b.id}.svg`))
  const stale = []

  if (check) {
    const existing = await fs.readdir(out).catch(() => [])
    for (const file of existing.filter(f => f.endsWith('.svg'))) {
      if (!expectedNames.has(file)) stale.push(`Unexpected banner SVG: ${file}`)
    }
  } else {
    const existing = await fs.readdir(out).catch(() => [])
    for (const file of existing.filter(f => f.endsWith('.svg') && !expectedNames.has(f))) {
      await fs.unlink(path.join(out, file))
    }
  }

  for (const banner of insightsBanners) {
    const file = path.join(out, `${banner.id}.svg`)
    const svg = renderInsightsBanner(banner)
    if (check) {
      const current = await fs.readFile(file, 'utf8').catch(() => '')
      if (current !== svg) stale.push(`Out of sync: ${banner.id}.svg`)
    } else {
      await fs.writeFile(file, svg, 'utf8')
    }
  }

  if (stale.length) throw new Error(stale.join('\n'))
  console.log(`${check ? 'Verified' : 'Generated'} ${insightsBanners.length} Insights banner SVGs.`)
}

if (path.resolve(process.argv[1] ?? '') === fileURLToPath(import.meta.url)) {
  main().catch(err => {
    console.error(err)
    process.exit(1)
  })
}
