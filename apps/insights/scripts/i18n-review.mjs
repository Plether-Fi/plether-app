import { checkShareCard } from './i18n-share-review.mjs'
import assert from 'node:assert/strict'
import { mkdir, writeFile } from 'node:fs/promises'
import { readMessages } from './i18n.mjs'
import { chromium } from 'playwright'
import { createServer } from 'vite'
import { reviewMacro } from './i18n-macro-review.mjs'
import { reviewSandbox } from './i18n-sandbox-review.mjs'
import { parseArgs } from 'node:util'

// Exercise the real chooser and HTTP catalog loader without enabling the pilot
// in the normal build or contacting any live services.
process.env.VITE_INSIGHTS_I18N_PILOT = 'true'
const { values: { locale } } = parseArgs({ options: { locale: { type: 'string', default: 'de-DE' } } })
const { digest, translation: copy } = readMessages(locale)
const output = 'test-results/design/' + (locale === 'de-DE' ? 'pilot' : 'pilot-' + locale)
const decimal = new Intl.NumberFormat(locale, { minimumFractionDigits: 2, maximumFractionDigits: 2 })
const percent = new Intl.NumberFormat(locale, {
  style: 'percent', signDisplay: 'always', minimumFractionDigits: 2, maximumFractionDigits: 2,
})
const signed = (amount, digits = 2) => new Intl.NumberFormat(locale, {
  signDisplay: 'always', minimumFractionDigits: digits, maximumFractionDigits: digits,
}).format(amount) + ' USDG'
const weekly = value => copy['sharing.division.return'].replace('{value}', percent.format(value))
const captures = []
await mkdir(output, { recursive: true })
const server = await createServer({ server: { host: '127.0.0.1', port: 0, ws: false }, logLevel: 'error' })
let browser
try {
  await server.listen()
  const origin = new URL(server.resolvedUrls.local[0]).origin
  const { fixtureDate, fixtureData, analytics, identity } = await server.ssrLoadModule('/scripts/design-fixtures.mjs')
  const { input } = await server.ssrLoadModule('/src/test/divisions.ts')
  const { publishWeek } = await server.ssrLoadModule('/src/divisions/engine.ts')
  const history = fixtureData('/divisions/history')
  const week = String(Date.parse(history.publication.week.startsAt) / 1000)
  const empty = publishWeek(input(0, []), null)
  const older = String(Date.parse(empty.week.startsAt) / 1000)
  const url = `${origin}/results?week=${week}#results-week-title`
  browser = await chromium.launch()

  for (const theme of ['plum', 'ivory']) {
    for (const width of [1440, 390]) {
      const mobile = width === 390
      const page = await browser.newPage({
        viewport: { width, height: mobile ? 844 : 960 }, hasTouch: mobile,
        reducedMotion: 'reduce', locale: 'en-US', timezoneId: 'Asia/Tokyo',
      })
      const errors = []
      const requests = []
      const catalogs = []
      let blockCatalog = true
      let failRefresh = false
      let checkAnalytics = false
      const offline = new Set([
        '/market/fad-risk', '/protocol/manifest', '/liquidity/efficiency',
        analytics.wallet + '/exposure', analytics.wallet + '/referrals', analytics.receipt + '/trace',
      ])
      page.setDefaultTimeout(10_000)
      page.on('pageerror', error => errors.push(error.message))
      await page.clock.install({ time: new Date(fixtureDate) })
      await page.addInitScript(value => localStorage.setItem('plether.insights.theme.v1', value), theme)
      await page.route('**/*', route => {
        const request = route.request()
        const target = new URL(request.url())
        if (target.origin !== origin || !['GET', 'HEAD'].includes(request.method())) return route.abort()
        if (request.resourceType() === 'fetch' && target.pathname.includes(locale)) {
          catalogs.push(target.pathname)
          if (blockCatalog) return route.fulfill({ status: 503 })
        }
        if (!target.pathname.startsWith('/api/insights/v1/')) return route.continue()
        const endpoint = target.pathname.slice('/api/insights/v1'.length)
        // The reports must render the fill even if optional context is offline.
        if (checkAnalytics && offline.has(endpoint)) {
          return route.fulfill({ status: 404, json: { error: { code: 'NOT_FOUND' } } })
        }
        const data = (checkAnalytics ? analytics.data[endpoint] : undefined) ?? fixtureData(target.pathname)
        if (target.pathname.endsWith('/divisions/history')) {
          const cursor = target.searchParams.get('week')
          requests.push(cursor)
          if (failRefresh) return route.fulfill({ status: 503, json: { error: { code: 'offline' } } })
          const selected = cursor === older
            ? { publication: empty, olderCursor: null, newerCursor: week }
            : { ...history, olderCursor: older }
          return route.fulfill({ json: { data: selected } })
        }
        if (data === undefined) errors.push('Missing fixture ' + target.pathname)
        return route.fulfill({ json: { data } })
      })

      async function capture(state, fullPage = true) {
        await page.evaluate(async () => {
          window.scrollTo({ top: 0, behavior: 'instant' })
          await document.fonts.ready
          await new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve)))
        })
        assert.equal(await page.locator('html').getAttribute('data-insights-theme'), theme)
        assert.equal(await page.evaluate(() => document.documentElement.scrollWidth), width)
        const file = `${output}/${state}-${theme}-${width}.png`
        await page.screenshot({ path: file, fullPage, animations: 'disabled' })
        captures.push({ state, path: new URL(page.url()).pathname, locale: await page.locator('html').getAttribute('lang'),
          file, theme, width, digest })
      }

      await page.goto(url)
      const search = page.locator('#results-search')
      const row = page.locator('.standings tbody tr')
      await search.fill('@COBALT')
      await row.nth(1).waitFor({ state: 'detached' })
      const link = await row.locator('[data-field=wallet] a').getAttribute('href')
      const loaded = requests.length
      assert.match(await page.title(), /^Weekly Results/)
      assert.deepEqual(catalogs, [], 'English should not fetch pilot catalogs')
      assert.match(await row.locator('[data-field=pnl]').textContent(), /13,000\.00 USDG/)
      const panelId = mobile ? 'mobile-nav-drawer' : 'header-settings'
      const triggerMenu = page.locator(`button[aria-controls="${panelId}"]`)
      const panel = page.locator('#' + panelId)
      const themeAction = panel.locator('.insights-theme:visible')
      const chooser = panel.locator('select[data-insights-locale]:visible')
      async function openPreferences() {
        assert.equal(await page.locator('header .insights-theme, header select[data-insights-locale]').count(), 0)
        if (mobile) await triggerMenu.tap()
        else {
          await triggerMenu.press('Enter')
          await page.keyboard.press('Tab')
          assert.ok(await chooser.evaluate(el => el === document.activeElement))
        }
      }
      async function closePreferences() {
        await page.keyboard.press('Escape')
        await panel.waitFor({ state: 'hidden' })
        assert.ok(await triggerMenu.evaluate(el => el === document.activeElement))
      }
      await openPreferences()
      await chooser.selectOption(locale)
      const alert = page.locator('header [role=alert]:visible')
      await alert.waitFor()
      assert.equal(await page.locator('html').getAttribute('lang'), 'en')
      assert.equal(await search.inputValue(), '@COBALT')
      await capture('catalog-error', !mobile)

      blockCatalog = false
      await alert.getByRole('button').click()
      await page.getByRole('heading', { name: copy['results.pastTitle'] }).waitFor()
      const settings = page.getByRole('button', { name: copy['shell.nav.settings'], exact: true })
      if (mobile) {
        assert.equal(await settings.count(), 0)
      } else {
        assert.equal(await settings.getAttribute('aria-expanded'), 'true')
        assert.equal(await chooser.inputValue(), locale)
        await chooser.press('Tab')
        await capture('settings', false)
        assert.ok(await themeAction.evaluate(el => el === document.activeElement))
      }
      const alternate = theme === 'plum' ? 'ivory' : 'plum'
      assert.equal(await themeAction.innerText(), copy[theme === 'plum' ? 'shell.theme.ivory' : 'shell.theme.plum'])
      if (mobile) await themeAction.tap()
      else await page.keyboard.press('Space')
      assert.equal(await page.locator('html').getAttribute('data-insights-theme'), alternate)
      if (mobile) await themeAction.tap()
      else await page.keyboard.press('Enter')
      assert.equal(await page.locator('html').getAttribute('data-insights-theme'), theme)
      if (mobile) {
        await capture('drawer', false)
        const current = page.locator('#mobile-nav-drawer a[aria-current=page]')
        assert.equal(await current.getAttribute('href'), '/results')
        await current.scrollIntoViewIfNeeded()
        await capture('drawer-active', false)
      }
      await closePreferences()
      assert.equal(await themeAction.count(), 0)
      assert.equal(await page.locator('html').getAttribute('lang'), locale)
      assert.ok((await page.title()).startsWith(copy['shell.tab.results']))
      assert.ok(!catalogs.some(path => path.includes('/overview/')), 'Results fetched the Overview catalog')
      assert.equal(page.url(), url)
      assert.equal(requests.length, loaded, 'Changing language issued a new history request')
      assert.equal(await page.getByRole('searchbox', { name: copy['results.searchLabel'] }).inputValue(), '@COBALT')
      assert.equal(await row.locator('[data-field=wallet] a').getAttribute('href'), link)
      const title = await page.locator('#results-week-title').textContent()
      const close = new Intl.DateTimeFormat(locale, {
        day: 'numeric', month: 'short', year: 'numeric', timeZone: 'UTC', timeZoneName: 'short',
        hour: '2-digit', minute: '2-digit', hourCycle: 'h23',
      }).format(new Date(history.publication.week.closesAt))
      assert.equal(title, copy['results.weekEnding'].replace('{date}', close))
      assert.ok((await row.locator('[data-field=pnl]').textContent()).includes(decimal.format(13000) + ' USDG'))
      if (mobile) {
        for (const field of ['rank', 'days', 'return', 'pnl']) {
          const label = await row.locator(`[data-field=${field}]`).evaluate(el => getComputedStyle(el, '::before').content)
          assert.ok(label.includes(copy['results.' + field]), `Wrong mobile label for ${field}: ${label}`)
        }
      }
      const tierName = row.locator('[data-field=badge] span[title] > span')
      assert.equal(await tierName.evaluate(el => {
        const name = document.createRange()
        name.selectNodeContents(el)
        return name.getClientRects().length
      }), 1, 'Keep the translated tier name on one line')
      await capture('filtered')

      // Advance the query's one-minute refresh timer. A failed refresh must
      // retain the previous week, search and selected language.
      failRefresh = true
      await page.clock.fastForward(61_000)
      await page.getByText(copy['results.refreshFailed'], { exact: false }).waitFor()
      assert.equal(await search.inputValue(), '@COBALT')
      assert.equal(await row.count(), 1)
      await capture('stale')

      failRefresh = false
      await page.getByRole('button', { name: copy['results.retry'] }).click()
      await page.getByText(copy['results.refreshFailed']).waitFor({ state: 'hidden' })
      assert.equal(await search.inputValue(), '@COBALT')
      await page.reload()
      const previous = page.getByRole('link', { name: copy['results.older'] })
      await previous.waitFor()
      assert.equal(page.url(), url)
      assert.ok(requests.every(cursor => cursor === week))
      await previous.click()
      await page.getByText(copy['results.emptyWeek'], { exact: true }).waitFor()
      assert.equal(new URL(page.url()).searchParams.get('week'), older)
      await capture('empty')
      await page.goto(origin + '/unknown-pilot-route')
      await page.getByRole('heading', { name: copy['shared.notFound.heading'] }).waitFor()
      await capture('404')
      await page.locator('main a[href="/"]').click()
      await page.getByRole('heading', { name: copy['overview.title'] }).waitFor()
      await page.locator('.overview-trades tbody tr').first().waitFor()
      assert.ok(catalogs.some(path => path.includes('/overview/')))
      assert.equal(page.url(), origin + '/')
      assert.equal(await page.locator('html').getAttribute('lang'), locale)
      await capture('overview')

      // Follow the same close from the trade tables to the receipt and replay.
      // Compare gross P&L, the signed rebate, receipt balance change and net
      // lifetime return independently. These figures are deliberately distinct.
      checkAnalytics = true
      for (const [name, path] of [
        ['execution', '/execution'],
        ['wallet', analytics.wallet + '?tab=trades'],
        ['receipt', analytics.receipt + '?log=2'],
        ['position', analytics.positionPath + '#currency-pnl'],
      ]) {
        await page.goto(origin + path)
        const main = page.getByRole('main')
        await main.getByText(signed(115), { exact: true }).first().waitFor()
        await main.getByText(copy['analytics.activity.close'], { exact: true }).first().waitFor()
        if (name === 'execution' || name === 'wallet') {
          await main.getByText(copy['analytics.rebate'] + signed(1), { exact: true }).first().waitFor()
          assert.ok(await main.locator(`a[href^="${analytics.receipt}"]`).count() > 0)
        } else if (name === 'receipt') {
          await main.getByText(signed(110.5, 6), { exact: true }).waitFor()
          await main.getByText(copy['analytics.tradeShort.rebate'], { exact: true }).waitFor()
        } else {
          await main.getByText(signed(101), { exact: true }).first().waitFor()
          await main.getByText(copy['analytics.activity.open'], { exact: true }).first().waitFor()
          const roi = copy['position.roiOnPeakMargin']
            .replace('{positionReturn}', percent.format(0.23))
            .replace('{peakMarginAssets}', decimal.format(500) + ' USDG')
          await main.getByText(roi, { exact: true }).waitFor()
          await main.locator('button[aria-haspopup=dialog]').first().click()
          const dialog = page.getByRole('dialog')
          await dialog.getByText(copy['sharing.card.linkPreview']).waitFor()
          await dialog.getByRole('button', { name: copy['analytics.close'], exact: true }).first().waitFor()
          await checkShareCard(dialog, locale, [signed(115), copy['sharing.card.directional'], copy['sharing.beforeCosts']])
          await capture('share', false)
          await page.keyboard.press('Escape')
          await dialog.waitFor({ state: 'hidden' })
        }
        assert.equal(await page.locator('html').getAttribute('lang'), locale)
        assert.equal(page.url(), origin + path)
        await capture(name)
      }

      // These views share the same wallet, but keep separate public URLs and
      // return units. Exercise the redirects via the real router.
      checkAnalytics = false
      await page.goto(origin + '/divisions?q=%40COBALT')
      const filter = page.locator('[data-insights-filter=tier]')
      await filter.selectOption('Diamond')
      await page.getByRole('button', { name: copy['divisions.filter.qualifying'] }).click()
      const trader = page.locator('main tbody tr')
      assert.equal(await trader.count(), 1)
      assert.equal(await page.locator('#trader-search').inputValue(), '@COBALT')
      assert.equal(await trader.locator('[data-field=wallet] a').getAttribute('href'), identity.divisionWallet)
      assert.ok((await trader.innerText()).includes(percent.format(0.145)))
      await capture('divisions-filtered')

      const badge = `${origin}${identity.divisionWallet}?card=published&week=${week}`
      await page.goto(badge)
      await page.getByRole('heading', { name: copy['sharing.division.badge'] }).waitFor()
      await page.getByRole('heading', { name: copy['divisionWallet.history.title'] }).waitFor()
      assert.equal(page.url(), badge)
      assert.ok((await page.locator('main').innerText()).includes(weekly(0.13)))
      await capture('division-badge')
      const trigger = page.getByRole('button', { name: copy['divisionWallet.share.badge'] })
      await trigger.click()
      const shared = page.getByRole('dialog')
      await shared.getByText(copy['sharing.card.linkPreview']).waitFor()
      const { caption: published } = await checkShareCard(shared, locale, [percent.format(0.13)])
      assert.ok(published.includes(copy['sharing.division.published']) && published.includes(weekly(0.13)))
      await capture('division-share', false)
      await shared.getByRole('tab', { name: copy['sharing.division.live'] }).click()
      const { caption: live } = await checkShareCard(shared, locale, [percent.format(0.145)])
      assert.ok(live.includes(copy['sharing.division.provisional']) && live.includes(weekly(0.145)))
      await capture('division-live', false)
      await page.keyboard.press('Escape')
      await shared.waitFor({ state: 'hidden' })
      assert.ok(await trigger.evaluate(el => el === document.activeElement))
      assert.equal(page.url(), badge)

      await page.goto(origin + '/referrals')
      const scrollPanel = page.getByRole('tabpanel').locator('.overflow-x-auto')
      await scrollPanel.locator('tbody a').first().waitFor()
      if (mobile) {
        await scrollPanel.evaluate(el => { el.scrollLeft = el.scrollWidth })
        await capture('referrals-end')
        await scrollPanel.evaluate(el => { el.scrollLeft = 0 })
      }
      await page.getByRole('searchbox', { name: copy['referrals.search'] }).fill('COBALT')
      await page.getByRole('tab', { name: copy['referrals.top'] }).press('End')
      const recent = page.getByRole('tabpanel', { name: copy['referrals.recent'] })
      await recent.getByText('@kai_fx').waitFor()
      await capture('referrals-recent')
      await page.keyboard.press('Home')
      assert.equal(await page.locator('#referrer-search').inputValue(), 'COBALT')

      await page.goto(origin + '/competitions/testnet-trading-2026/register')
      await page.waitForURL(origin + '/archive/september-2026')
      await page.locator(`main a[href="${identity.archiveWallet}"]:visible`).first().waitFor()
      await page.getByRole('searchbox', { name: copy['archive.search.label'] }).fill(identity.trader)
      await page.locator('#trader-search').press('Enter')
      await page.waitForURL(origin + identity.archiveWallet)
      await page.getByRole('heading', { name: copy['archive.pnl.title'] }).waitFor()
      await page.goto(origin + '/archive/wallets/' + identity.trader)
      await page.waitForURL(origin + identity.archiveWallet)
      await page.getByRole('heading', { name: copy['archive.pnl.title'] }).waitFor()
      const archive = await page.locator('main').innerText()
      assert.ok(archive.includes('+' + decimal.format(14500) + ' mock USDC'))
      assert.ok(archive.includes(decimal.format(600) + ' USDC'))
      await capture('archive-wallet')

      async function language(tag) {
        await openPreferences()
        await chooser.selectOption(tag)
        await page.locator(`html[lang="${tag}"]`).waitFor()
        await closePreferences()
      }
      await reviewSandbox(page, origin, capture, language, locale, copy)
      await reviewMacro(page, origin, capture, language, locale, copy)
      assert.deepEqual(errors, [])
      await page.close()
      console.log(`Passed ${theme} ${width}px`)
    }
  }
  await writeFile(output + '/report.json', JSON.stringify(captures, null, 2) + '\n')
  console.log(`Inspect the pilot screenshots in ${output}`)
} finally {
  await browser?.close()
  await server.close()
}
