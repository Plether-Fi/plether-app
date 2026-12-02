import test from 'node:test'
import assert from 'node:assert/strict'
import { readFileSync, readdirSync } from 'node:fs'
import path from 'node:path'
import { fileURLToPath } from 'node:url'
import { brandPalette } from './generate-diagrams.mjs'
import { INSIGHTS_BASE_URL, insightsBanners } from './insights-banner-catalog.mjs'
import { renderInsightsBanner } from './generate-insights-banners.mjs'

const gitbookRoot = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '..')
const bannerAssetDir = path.join(gitbookRoot, '.gitbook/assets/banners')
const insightsAppPath = path.resolve(gitbookRoot, '../insights/src/App.tsx')

function listMarkdownFiles(dir) {
  const out = []
  for (const entry of readdirSync(dir, { withFileTypes: true })) {
    if (entry.name.startsWith('.') || entry.name === 'scripts') continue
    const full = path.join(dir, entry.name)
    if (entry.isDirectory()) out.push(...listMarkdownFiles(full))
    else if (entry.name.endsWith('.md')) out.push(full)
  }
  return out
}

test('catalog enforces unique IDs, max one banner per page, and valid Insights routes', () => {
  assert.ok(insightsBanners.length > 0)
  assert.equal(new Set(insightsBanners.map(b => b.id)).size, insightsBanners.length)
  assert.equal(new Set(insightsBanners.map(b => b.source)).size, insightsBanners.length)

  const appSource = readFileSync(insightsAppPath, 'utf8')
  const validRoutes = new Set([...appSource.matchAll(/<Route\s+path="([^"]+)"/g)].map(m => m[1]))

  for (const b of insightsBanners) {
    assert.match(b.id, /^insights-[a-z0-9-]+$/)
    assert.match(b.source, /\.md$/)
    assert.ok(b.href.startsWith(INSIGHTS_BASE_URL), `Invalid href: ${b.href}`)
    const url = new URL(b.href)
    assert.ok(validRoutes.has(url.pathname), `Unknown Insights route ${url.pathname} for ${b.id}`)
    assert.ok(b.alt.length > 40, `Alt text too short for ${b.id}`)
  }
})

test('generated SVG assets are synchronized, portable, sharp-cornered (0px radius), and accessible', () => {
  const svgFiles = readdirSync(bannerAssetDir).filter(f => f.endsWith('.svg'))
  assert.equal(svgFiles.length, insightsBanners.length)

  const allowedColors = new Set(Object.values(brandPalette).map(c => c.toUpperCase()))

  for (const b of insightsBanners) {
    const svg = readFileSync(path.join(bannerAssetDir, `${b.id}.svg`), 'utf8')
    assert.equal(svg, renderInsightsBanner(b), `Banner out of sync: ${b.id}`)
    assert.doesNotMatch(svg, /<(?:script|foreignObject|image)\b/)
    assert.doesNotMatch(svg, /\br[xy]=["']/, `Border radius not allowed in ${b.id}`)
    assert.match(svg, /<title[^>]*>[^<]+<\/title>/)
    assert.match(svg, /<desc[^>]*>[^<]+<\/desc>/)
    assert.match(svg, />Insights<\/text>/, `Consistent 'Insights' CTA required in ${b.id}`)

    for (const match of svg.matchAll(/font-size="(\d+)"/g)) {
      assert.ok(Number(match[1]) >= 22, `Font size below 22px in ${b.id}: ${match[1]}`)
    }
    for (const match of svg.matchAll(/(?:fill|stroke)="(#[0-9A-Fa-f]{6})"/g)) {
      assert.ok(allowedColors.has(match[1].toUpperCase()), `Off-palette color ${match[1]} in ${b.id}`)
    }
    for (const match of svg.matchAll(/<text\b[^>]*fill="(#[0-9A-Fa-f]{6})"/g)) {
      assert.notEqual(match[1].toUpperCase(), brandPalette.orange.toUpperCase(), `Low-contrast orange text in ${b.id}`)
    }
  }
})

test('every cataloged banner appears once in its article and no GitBook page has more than one banner', () => {
  for (const b of insightsBanners) {
    const article = readFileSync(path.join(gitbookRoot, b.source), 'utf8')
    const relPrefix = b.source.includes('/') ? '../' : ''
    const expected = `[![${b.alt}](${relPrefix}.gitbook/assets/banners/${b.id}.svg)](${b.href})`
    assert.equal(article.split(expected).length - 1, 1, `Missing or duplicate banner markdown in ${b.source}`)
  }

  for (const mdFile of listMarkdownFiles(gitbookRoot)) {
    const content = readFileSync(mdFile, 'utf8')
    const matches = content.match(/\.gitbook\/assets\/banners\/insights-[a-z0-9-]+\.svg/g) ?? []
    assert.ok(matches.length <= 1, `More than one Insights banner in ${mdFile}`)
  }
})
