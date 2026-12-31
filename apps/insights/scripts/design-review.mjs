import { mkdir, readFile, writeFile } from 'node:fs/promises'
import { parseArgs } from 'node:util'
import { chromium } from 'playwright'
import { createServer } from 'vite'
import translations from '../src/i18n/translations.json' with { type: 'json' }

const { values, positionals } = parseArgs({
  allowPositionals: true,
  options: {
    widths: { type: 'string', default: '320,390,768,1024,1440' },
    themes: { type: 'string', default: 'plum,ivory' },
    locale: { type: 'string', default: 'en' },
    'local-api': { type: 'boolean' },
    'error-state': { type: 'boolean' },
  },
})
const widths = values.widths.split(',').map(Number)
const themes = values.themes.split(',')
const locale = values.locale
if (!['en', ...Object.keys(translations), 'en-XA', 'ar-XB'].includes(locale)) throw new Error('Invalid review locale')
if (locale !== 'en') process.env.VITE_INSIGHTS_I18N_PILOT = 'true'
const routes = positionals.length ? positionals : [
  '/', '/divisions', '/results', '/methodology', '/sandbox', '/archive/september-2026/methodology', '/register', '/keepers', '/oracle',
]
if (widths.some(n => !Number.isInteger(n) || n < 320 || n > 4096) ||
    themes.some(t => !['plum', 'ivory'].includes(t)) ||
    routes.some(path => !/^\/(?!\/)/.test(path) || path.includes('\\')) ||
    (values['local-api'] && values['error-state'])) throw new Error('Invalid review options. See the Insights frontend skill.')
const mode = values['local-api'] ? 'api' : values['error-state'] ? 'error' : 'fixtures'
const output = 'test-results/design/' + mode + (locale === 'en' ? '' : '-' + locale)
const digest = Object.hasOwn(translations, locale) && mode === 'fixtures'
  ? (await import('./i18n.mjs')).readMessages(locale).digest : undefined
await mkdir(output, { recursive: true })

// This runs in the rendered document. Overflow inside a table or tab scroller
// is intentional. Check the surrounding frame and visible text independently.
function inspect({ dashboard, requireKeeperRows }) {
  const issues = []
  const main = document.querySelector('main')
  const bounds = node => node.getBoundingClientRect()
  if (document.documentElement.scrollWidth > innerWidth || main.scrollWidth > main.clientWidth + 1)
    issues.push('Page overflows horizontally')
  for (const other of document.querySelectorAll('.insights-header > .insights-shell, footer > .insights-shell')) {
    if (Math.abs(bounds(main).left - bounds(other).left) > 1 || Math.abs(bounds(main).right - bounds(other).right) > 1 ||
        getComputedStyle(main).paddingInline !== getComputedStyle(other).paddingInline)
      issues.push('Shell edges differ at ' + other.parentElement.tagName)
  }
  if (!main.innerText.trim() || main.querySelector('[aria-busy="true"]')) issues.push('Empty or loading page')
  if (main.querySelectorAll('h1').length !== 1) issues.push('Expected one main heading')
  if (main.querySelector('[data-insights-not-found]')) issues.push('Unknown route')
  const visible = el => el.getClientRects().length && !el.closest('.sr-only, [aria-hidden=true]')
  for (const node of document.querySelectorAll('main :is(h1,h2,h3,p,dd,dt,button), .insights-header a')) {
    if (!visible(node) || node.closest('.truncate, .overflow-x-auto, .overflow-auto')) continue
    const box = bounds(node)
    if (box.left < -1 || box.right > innerWidth + 1 || node.scrollWidth > node.clientWidth + 2 && node.clientWidth)
      issues.push('Check clipped text — ' + node.innerText.trim().slice(0, 60))
  }
  // A grid can fit the viewport even when a translated label spills across
  // its cell into an adjacent number. Check each label against its own box.
  for (const label of main.querySelectorAll('.grid > * > span.block')) {
    if (!visible(label) || label.children.length || label.closest('.truncate, .overflow-x-auto, .overflow-auto')) continue
    if (label.clientWidth && label.scrollWidth > label.clientWidth + 2)
      issues.push('Grid label overflows its column — ' + label.innerText)
  }
  for (const axis of main.querySelectorAll('[data-timing-axis]')) {
    const box = bounds(axis)
    const labels = [...axis.querySelectorAll('span')].map(bounds)
    if (labels.some((a, i) => a.left < box.left - 1 || a.right > box.right + 1 ||
      labels.slice(i + 1).some(b => a.left < b.right && a.right > b.left && a.top < b.bottom && a.bottom > b.top)))
      issues.push('4. Overlapping or clipped timeline labels')
  }
  // Check real computed margins too. Tailwind can silently resolve a spacing
  // utility against a different namespace when new theme keys are added.
  const root = getComputedStyle(document.documentElement)
  const unit = parseFloat(root.fontSize) * parseFloat(root.getPropertyValue('--spacing'))
  if (!unit) issues.push('Missing spacing token')
  const below = key => matchMedia('(width < ' + root.getPropertyValue('--breakpoint-' + key) + ')').matches
  for (const table of main.querySelectorAll('.report-table, .fed-table:not(.fed-log)')) {
    for (const header of table.querySelectorAll('thead th:not(:first-child)')) {
      if (!visible(header)) continue
      // A briefing date can span two rows. Numeric columns still align from the right.
      const position = header.parentElement.cells.length - header.cellIndex
      const cells = table.querySelectorAll('tbody tr > :is(td, th[scope="row"]):not([colspan]):nth-last-child(' + position + ')')
      if (!cells.length || [header, ...cells].some(cell => !['right', 'end'].includes(getComputedStyle(cell).textAlign) ||
          Math.abs(bounds(cell).right - bounds(header).right) > 1 || cell.scrollWidth > cell.clientWidth + 1))
        issues.push('10. Report column alignment or clipping — ' + header.innerText)
    }
    for (const number of table.querySelectorAll('.report-number > span:last-child')) {
      if (number.scrollWidth > number.clientWidth + 1 && number.clientWidth)
        issues.push('10. Report number overflows — ' + number.innerText)
    }
  }
  for (const plot of main.querySelectorAll('.fed-plot svg, .ecb-plot svg, .boj-plot svg, .md-active-plot svg')) {
    const box = bounds(plot)
    const labels = [...plot.querySelectorAll('text')].map(bounds)
    const empty = (plot.closest('.ecb-plot') && !plot.querySelector('rect[data-value]')) ||
      (plot.closest('.boj-plot') && !plot.querySelector('circle[data-median]')) ||
      (plot.closest('.fed-plot') && !plot.querySelector('circle'))
    for (const mark of plot.querySelectorAll('circle[data-median], rect[data-actual]')) {
      const rect = bounds(mark)
      if (rect.left < box.left || rect.top < box.top || rect.right > box.right || rect.bottom > box.bottom || rect.width < 2)
        issues.push('8. BoJ median or actual outside the forecast chart')
    }
    if (empty || labels.some((label, i) =>
      label.left < box.left - 1 || label.right > box.right + 1 ||
      label.top < box.top - 1 || label.bottom > box.bottom + 1 ||
      labels.slice(i + 1).some(b => label.left < b.right && label.right > b.left && label.top < b.bottom && label.bottom > b.top)))
      issues.push('8. Empty projection chart or clipped or overlapping chart labels')
  }
  if (dashboard) {
    const title = main.querySelector('h1')
    const label = title?.previousElementSibling
    const description = title?.nextElementSibling
    const rtl = document.dir === 'rtl'
    const edge = rtl ? 'right' : 'left'
    const inset = parseFloat(getComputedStyle(main).paddingInlineStart)
    const start = bounds(main)[edge] + (rtl ? -inset : inset)
    if (!label || !description || [label, title, description].some(node => Math.abs(bounds(node)[edge] - start) > 1))
      issues.push('9. Dashboard heading must start at the shell inset')
    if (!title || parseFloat(getComputedStyle(title).fontSize) !== (below('sm') ? 28 : 32))
      issues.push('9. Unexpected dashboard title size')
    if (label && description && [bounds(title).top - bounds(label).bottom, bounds(description).top - bounds(title).bottom]
      .some(gap => Math.abs(gap - unit * 3) > 1))
      issues.push('9. Dashboard heading gaps must be three spacing units')
  }
  if (location.pathname.startsWith('/keepers')) {
    const tables = main.querySelectorAll('table')
    if (requireKeeperRows && (tables.length !== 2 || [...tables].some(table => !table.querySelector('tbody td'))))
      issues.push('10. Missing keeper fixture rows')
    // List and detail each have a summary table followed by recent activity.
    // The column order is stable across locales, the headings are translated.
    const firstNumeric = location.pathname === '/keepers' ? [2, 4] : [1, 3]
    for (const [index, table] of tables.entries()) {
      for (const heading of table.querySelectorAll('th[scope=col]')) {
        const numeric = heading.cellIndex >= firstNumeric[index]
        const column = table.querySelectorAll('tbody td:nth-child(' + (heading.cellIndex + 1) + ')')
        const aligned = numeric ? ['right', 'end'] : ['left', 'start']
        if ([heading, ...column].some(cell => !aligned.includes(getComputedStyle(cell).textAlign)))
          issues.push('10. Keeper column alignment — ' + heading.innerText)
      }
    }
  }
  // These tables reflow on phones. A local scroll region would otherwise
  // conceal the primary figures while the page itself still fits.
  for (const table of main.querySelectorAll('.overview-activity, .wallet-activity, .standings')) {
    if (!below(table.matches('.standings') ? 'lg' : 'sm')) continue
    const region = table.parentElement
    if (region.scrollWidth > region.clientWidth + 1)
      issues.push('Mobile table requires horizontal scrolling — ' + table.caption?.innerText)
  }
  for (const stack of main.querySelectorAll('[class*="space-y-"]')) {
    if (stack.children.length < 2 || !visible(stack)) continue
    let step
    let activeWidth = -1
    for (const name of stack.classList) {
      const match = name.match(/^(?:(\w+):)?space-y-([\d.]+)$/)
      if (!match) continue
      const minWidth = match[1] ? root.getPropertyValue('--breakpoint-' + match[1]) : '0rem'
      if (parseFloat(minWidth) > activeWidth && matchMedia('(min-width: ' + minWidth + ')').matches) {
        activeWidth = parseFloat(minWidth)
        step = Number(match[2])
      }
    }
    if (step === undefined) continue
    const child = [...stack.children].find(el => visible(el) && el.nextElementSibling)
    if (child && Math.abs(parseFloat(getComputedStyle(child).marginBlockEnd) - unit * step) > 1)
      issues.push('Unexpected vertical gap in ' + stack.className)
  }
  for (const target of document.querySelectorAll('main :is(.primary-action, .action-target, button, [role=button], [role=slider], input[type=search]), .insights-header :is(input,button,a,select), nav.insights-shell a')) {
    if (!visible(target)) continue
    const box = bounds(target)
    if (below('lg') && (box.width < 44 || box.height < 44))
      issues.push('Small mobile target — ' + (target.getAttribute('aria-label') || target.innerText))
  }
  // A clipped catalyst still has a full hit box, even when the group hides it.
  for (const nav of main.querySelectorAll('.series-nav nav')) {
    const group = bounds(nav)
    const minimum = below('lg') ? 44 : 36
    for (const link of nav.querySelectorAll('a')) {
      const box = bounds(link)
      if (box.width < minimum || box.height < minimum || box.left < group.left || box.right > group.right ||
          box.top < group.top || box.bottom > group.bottom)
        issues.push('4. Undersized or clipped catalyst link — ' + link.innerText)
    }
  }
  const controls = [...document.querySelectorAll('.insights-header :is(input,button,select)')].filter(visible)
  // The language retry banner occupies a second row. Check every pair
  // sharing vertical space, including nonadjacent controls and RTL order.
  const boxes = controls.map(bounds)
  for (const [i, box] of boxes.entries()) {
    if (boxes.slice(0, i).some(previous => box.top < previous.bottom && box.bottom > previous.top &&
      (document.dir === 'rtl' ? box.right > previous.left : box.left < previous.right)))
      issues.push('Overlapping header controls')
  }
  return [...new Set(issues)]
}

// Exercise the real phone hit areas in addition to the unit tests for every index.
async function checkTimeline(page, width, updateId) {
  const slider = page.getByRole('slider', { name: locale === 'en' ? 'Oracle health 24h slices' : /.+/ })
  const inspectLink = locale === 'en' ? page.getByRole('link', { name: /Inspect latest update/ })
    : page.locator('main header a[href^="/oracle/updates/"]')
  if (await slider.count() !== 1 || await inspectLink.count() !== 1)
    return ['4. Missing Oracle timeline or inspect action']
  const issues = []
  if (!await inspectLink.isVisible() || await inspectLink.getAttribute('href') !== '/oracle/updates/' + updateId)
    issues.push('4. Inspect action must link to the current Oracle update')
  const selected = () => slider.getAttribute('aria-valuenow')
  await slider.press('Home')
  if (await selected() !== '1') issues.push('4. Cannot reach first interval')
  if (width < 1024) {
    await slider.locator('..').getByRole('button', { name: locale === 'en' ? /Next interval/ : /.+/ }).last().tap({ timeout: 3000 })
    if (await selected() !== '2') issues.push('4. Next interval tap failed')
    await slider.locator('..').getByRole('button', { name: locale === 'en' ? /Previous interval/ : /.+/ }).first().tap({ timeout: 3000 })
    if (await selected() !== '1') issues.push('4. Previous interval tap failed')
  }
  await slider.press('End')
  if (await selected() !== '48') issues.push('4. Cannot reach last interval')
  await slider.blur()
  await page.evaluate(() => window.scrollTo(0, 0))
  return issues
}

// Render the original assets independently of the card renderer. Compare the
// full lockup at both preview and download resolutions, including the gap.
async function matchesBrandArtwork(preview, color) {
  const mark = await readFile('public/logomark.svg', 'utf8')
  const type = await readFile('public/logotype.svg', 'utf8')
  const reference = `<svg xmlns="http://www.w3.org/2000/svg" width="1200" height="630">
    <rect width="1200" height="630" fill="${color}"/>
    ${mark.replace('width="211" height="211"', 'x="60" y="48" width="54" height="54"')}
    ${type.replace('width="297" height="77"', 'x="132" y="48" width="199" height="54"')}
  </svg>`
  return preview.evaluate(async (image, svg) => {
    const original = new Image()
    original.src = 'data:image/svg+xml;charset=utf-8,' + encodeURIComponent(svg)
    await Promise.all([image.decode(), original.decode()])
    const canvas = document.createElement('canvas')
    const context = canvas.getContext('2d', { willReadFrequently: true })
    return [1, 2].every(scale => {
      canvas.width = 1200 * scale
      canvas.height = 630 * scale
      function pixels(source) {
        context.drawImage(source, 0, 0, canvas.width, canvas.height)
        return context.getImageData(60 * scale, 48 * scale, 271 * scale, 54 * scale).data
      }
      const expected = pixels(original)
      return pixels(image).every((value, i) => value === expected[i])
    })
  }, color === '#ff572d' ? reference.replaceAll('#FFF5F9', '#200b18') : reference)
}

// Oracle has two views in the standard fixtures and exercises the shared dialog.
async function checkShareDialog(page, file, requestedStyle) {
  const issues = []
  const trigger = locale === 'en' ? page.getByRole('button', { name: 'Share card', exact: true })
    : page.locator('main header button[aria-haspopup="dialog"]')
  await trigger.tap({ timeout: 5000 })
  const modal = page.getByRole('dialog')
  await modal.getByRole('tab', { name: locale === 'en' ? 'Price movement' : /.+/ }).last().tap({ timeout: 5000 })
  const preview = modal.getByRole('img')
  const styles = modal.locator('.share-card-styles')
  const choices = await styles.getByRole('button').allTextContents()
  if (choices.length !== 2 || (locale === 'en' && choices.join(',') !== 'Orange,Plum')) issues.push('4. Expected Orange first and Plum second')
  // The controls always list Orange first. A shared link can open in Plum.
  const palettes = [['Orange', '#ff572d'], ['Plum', '#200b18']]
  if (requestedStyle === 'plum') palettes.reverse()
  const language = Object.hasOwn(translations, locale) ? locale : 'en'
  for (const [index, [style, color]] of palettes.entries()) {
    const control = styles.getByRole('button', { name: /.+/ }).nth(style === 'Orange' ? 0 : 1)
    if (index > 0) await control.tap({ timeout: 5000 })
    if (await control.getAttribute('aria-pressed') !== 'true') issues.push('4. Wrong selected style for ' + style)
    if (await preview.getAttribute('lang') !== language) issues.push('4. Wrong share image language for ' + style)
    const source = decodeURIComponent(await preview.getAttribute('src'))
    if (!source.includes(`<rect width="1200" height="630" fill="${color}"`)) issues.push('4. Wrong background for ' + style)
    await modal.locator('.overflow-y-auto').first().evaluate(panel => { panel.scrollTop = 0 })
    if (!await matchesBrandArtwork(preview, color)) issues.push('Share card differs from the original Plether artwork in ' + style)
    for (const [width, height] of [[320, 568], [375, 320], [568, 320], [880, 481]]) {
      const size = style.toLowerCase() + '-' + width + 'x' + height
      await page.setViewportSize({ width, height })
      await page.screenshot({ path: file.replace(/\.png$/, '-share-' + size + '.png'), animations: 'disabled' })
      const visible = await preview.evaluate(image => new Promise(resolve => {
        const observer = new IntersectionObserver(([entry]) => {
          observer.disconnect()
          resolve(entry.intersectionRatio >= 0.995)
        })
        observer.observe(image)
      }))
      if (!visible) issues.push('4. Share preview cut off at ' + size)
      const clipped = await modal.locator('button, a').evaluateAll(elements => elements.filter(el =>
        el.offsetWidth < 44 || el.offsetHeight < 44 || el.scrollWidth > el.clientWidth + 1,
      ).map(el => el.innerText))
      if (clipped.length) issues.push('4. Share controls too small at ' + size + ' — ' + clipped.join(', '))
    }
  }
  await page.keyboard.press('Escape')
  await modal.waitFor({ state: 'hidden', timeout: 3000 })
  if (!await trigger.evaluate(el => el === document.activeElement)) issues.push('4. Share dialog lost focus on close')
  return issues
}

const server = await createServer({ server: { host: '127.0.0.1', port: 0, ws: false }, logLevel: 'error' })
const results = []
let browser
try {
  await server.listen()
  const origin = new URL(server.resolvedUrls.local[0]).origin
  const { fixtureDate, fixtureData } = await server.ssrLoadModule('/scripts/design-fixtures.mjs')
  const { NAV_PILLARS } = await server.ssrLoadModule('/src/navigation/routes.ts')
  const dashboards = NAV_PILLARS.filter(pillar => ['markets', 'liquidity', 'system'].includes(pillar.id))
    .flatMap(pillar => pillar.tabs.map(tab => tab.to))
  browser = await chromium.launch()
  for (const [index, path] of routes.entries()) {
    const url = new URL(path, origin)
    if (url.origin !== origin) throw new Error('Use an Insights route')
    const name = url.pathname.slice(1).replace(/[^a-z0-9-]+/gi, '-') || 'overview'
    for (const theme of themes) {
      const oracleFixture = mode === 'fixtures' && url.pathname === '/oracle'
      const page = await browser.newPage({ reducedMotion: 'reduce', timezoneId: 'UTC', locale: 'en-US', hasTouch: oracleFixture })
      const failures = new Set()
      page.on('pageerror', error => failures.add(error.message))
      await page.addInitScript(({ theme, locale }) => {
        localStorage.setItem('plether.insights.theme.v1', theme)
        localStorage.setItem('plether.insights.locale.v1', locale)
      }, { theme, locale })
      if (mode === 'fixtures' && url.pathname !== '/sandbox') await page.clock.setFixedTime(new Date(fixtureDate))
      await page.route('**/*', route => {
        const request = route.request()
        const target = new URL(request.url())
        if (target.origin !== origin || !['GET', 'HEAD'].includes(request.method())) return route.abort()
        if (!target.pathname.startsWith('/api/insights/v1/') || mode === 'api') return route.continue()
        const data = mode === 'fixtures' ? fixtureData(target.pathname, url.pathname) : undefined
        if (data !== undefined) return route.fulfill({ json: { data } })
        if (mode !== 'error') failures.add('Missing fixture for ' + target.pathname)
        return route.fulfill({ status: 404, json: { error: { message: 'Data unavailable' } } })
      })
      page.on('response', response => {
        if (mode === 'api' && !response.ok() && response.url().includes('/api/insights/'))
          failures.add('API responded with ' + response.status())
      })
      for (const width of widths) {
        const file = `${output}/${index + 1}-${name}-${theme}-${width}.png`
        await page.setViewportSize({ width, height: width < 640 ? 844 : 960 })
        if (width === widths[0]) {
          await page.goto(url.href, { waitUntil: 'networkidle' })
          await page.locator('main').waitFor({ timeout: 10000 })
          await page.locator('main [aria-busy=true]').first().waitFor({ state: 'hidden', timeout: 10000 })
        }
        await page.evaluate(async () => {
          await document.fonts.ready
          await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)))
        })
        await page.screenshot({ path: file, fullPage: true, animations: 'disabled' })
        const issues = await page.evaluate(inspect, {
          dashboard: dashboards.includes(url.pathname),
          requireKeeperRows: mode === 'fixtures' && url.pathname === '/keepers',
        })
        if (oracleFixture) {
          try {
            const { live } = fixtureData('/oracle/health', url.pathname)
            issues.push(...await checkTimeline(page, width, live.latestUpdateId ?? 'latest'))
            if (width === widths.at(-1)) issues.push(...await checkShareDialog(page, file, url.searchParams.get('style')))
          } catch (error) {
            issues.push('4. Oracle interaction failed — ' + error.message)
          }
        }
        issues.push(...failures)
        if (new URL(page.url()).pathname !== url.pathname) issues.push('Unexpected redirect to ' + new URL(page.url()).pathname)
        if (await page.locator('html').getAttribute('data-insights-theme') !== theme) issues.push('Incorrect theme')
        if (issues.length) console.error(file, issues)
        if (await page.locator('html').getAttribute('lang') !== locale) issues.push('Incorrect language')
        results.push({ path, theme, locale, width, file, issues, digest })
      }
      await page.close()
    }
  }
  await writeFile(output + '/report.json', JSON.stringify(results, null, 2) + '\n')
  const flagged = results.filter(result => result.issues.length)
  console.log(`${results.length} renders in ${output}, ${flagged.length} flagged. Open the screenshots and inspect them before signing off.`)
  if (flagged.length) process.exitCode = 1
} finally {
  await browser?.close()
  await server.close()
}
