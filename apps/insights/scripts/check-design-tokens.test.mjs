import assert from 'node:assert/strict'
import { readFileSync } from 'node:fs'
import test from 'node:test'
import postcss from 'postcss'
import { checkSource } from './check-design-tokens.mjs'

test('reports literal sizes, unsupported variants and spacing in JSX and class helpers', () => {
  const issues = checkSource('Panel.tsx', [
    "const style = active ? 'gap-3.5' : 'sm:hover:!p-[15px]'",
    'const panel = <div className={`text-[11px] ${style} min-[715px]:grid md:hidden rounded-md`}',
    '  style={{ marginInline: 9, borderRadius: "0.5rem", fontSize: 13 }} />',
  ].join('\n'))
  assert.deepEqual(issues.map(issue => issue.split(' ')[0]), [
    'Panel.tsx:1', 'Panel.tsx:1',
    'Panel.tsx:2', 'Panel.tsx:2', 'Panel.tsx:2', 'Panel.tsx:2',
    'Panel.tsx:3', 'Panel.tsx:3', 'Panel.tsx:3',
  ])
})

test('checks CSS including shorthand, tracks, @apply and viewport rules', () => {
  const issues = checkSource('Panel.css', `
    @media (width < 44rem) {
      .tile { font: 400 14px/1.5 sans-serif; grid-template-columns: minmax(0, 170px) 1fr; }
      .row { @apply space-y-3.5; padding: 0 2rem; }
    }
  `)
  assert.equal(issues.length, 5)
})

test('accepts design roles, data geometry, safe areas and fluid layouts', () => {
  assert.deepEqual(checkSource('Chart.tsx', `
    <div className="xs:gap-1.5 sm:p-4 text-xs lg:grid-cols-[minmax(0,1fr)_auto] rounded-full"
      style={{ width: \`\${share}%\`, minWidth: 'var(--size-touch)', padding: 0 }}>
      <svg width="200" height="100"><text fontSize={12} /></svg>
    </div>
  `), [])
  assert.deepEqual(checkSource('Chart.css', `
    @media (width >= 85.375rem) {
      .row { padding: calc(var(--space-12) + env(safe-area-inset-bottom)); width: 100%; height: 1px; }
    }
  `), [])
})

test('component sizes follow the shared ramp and larger measures', () => {
  const issues = checkSource('Filters.tsx', `
    <div className="w-44 h-9 sm:w-37 text-xs md:lg:p-4 max-sm:size-3.5 rounded-[0.3em]" />
  `)
  assert.equal(issues.length, 4)
})

// Both palettes use six-digit sRGB tokens. Exercise role pairs as well as
// the status pill on top of the extra tint in DataFreshnessBanner.
const sheet = postcss.parse(readFileSync(new URL('../src/tokens.css', import.meta.url), 'utf8'))
function luminance(rgb) {
  const [r, g, b] = rgb.map(channel => {
    const v = channel / 255
    return v <= 0.04045 ? v / 12.92 : ((v + 0.055) / 1.055) ** 2.4
  })
  return 0.2126 * r + 0.7152 * g + 0.0722 * b
}

for (const name of ['plum', 'ivory']) {
  test(name + ' text, actions, status labels and volume bars retain contrast', () => {
    const rules = sheet.nodes.find(node => name === 'plum'
      ? node.type === 'atrule' && node.name === 'theme'
      : node.selector === ":root[data-insights-theme='ivory']")
    const color = role => {
      const value = rules.nodes.find(d => d.prop === '--color-' + role)?.value
      const alias = value?.match(/^var\(--color-([\w-]+)\)$/)
      if (alias) return color(alias[1])
      assert.match(value, /^#[0-9a-f]{6}$/i, role)
      return [...Buffer.from(value.slice(1), 'hex')]
    }
    const check = (role, background, opacity = 1, minimum = 4.5) => {
      const foreground = color(role).map((value, i) => Math.round(value * opacity + background[i] * (1 - opacity)))
      const a = luminance(foreground) + 0.05
      const b = luminance(background) + 0.05
      const ratio = Math.max(a, b) / Math.min(a, b)
      assert.ok(ratio >= minimum, role + ' at opacity ' + opacity + ' had contrast ' + ratio.toFixed(2) + ' on ' + background)
    }
    for (const surface of ['app-bg', 'surface-panel', 'surface-canvas', 'surface-raised']) {
      for (const role of ['content-primary', 'content-secondary', 'content-tertiary', 'interactive',
        'brand-detail', 'positive', 'negative', 'warning', 'neutral-info', 'chart-blue', 'chart-violet',
        'chart-gold', 'chart-accent', 'chart-cyan', 'chart-lime']) check(role, color(surface))
    }
    check('on-accent', color('interactive'))
    // Macro direction buttons use the same tones as the exposure charts.
    const control = color(name === 'plum' ? 'app-bg' : 'surface-panel')
    for (const side of ['chart-blue', 'chart-violet']) {
      const ink = color(side)
      const selected = control.map((v, i) => Math.round(v * 0.9 + ink[i] * 0.1))
      check(side, selected)
      check(side, control, 0.75, 3)
    }
    // LiquidityOpsPage.test.tsx verifies the rendered bar and legend use this fill.
    check('chart-accent', color('surface-panel'), 0.8, 3)
    for (const role of ['warning', 'negative']) {
      const ink = color(role)
      const tint = (bg, alpha) => bg.map((channel, i) => Math.round(channel * (1 - alpha) + ink[i] * alpha))
      check(role, tint(tint(color('app-bg'), 0.05), 0.1))
    }
  })
}
