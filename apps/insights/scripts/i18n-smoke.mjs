// Check the actual static application, including the public allowlist. No login,
// write requests or third-party calls, even when checking a deployed domain.
import assert from 'node:assert/strict'
import { mkdirSync, readFileSync, readdirSync, writeFileSync } from 'node:fs'
import { parseArgs } from 'node:util'
import { gzipSync } from 'node:zlib'
import { chromium } from 'playwright'
import { build, createServer, preview } from 'vite'
import translations from '../src/i18n/translations.json' with { type: 'json' }
import { readTranslations, releaseIssues, translatedLocales } from './i18n.mjs'
import release from '../src/i18n/release.json' with { type: 'json' }

const { values: { origin: deployed, rehearse } } = parseArgs({
  options: { origin: { type: 'string' }, rehearse: { type: 'boolean' } },
})
if (deployed !== undefined && (rehearse || !['https://insights.plether.com', 'https://insights.sepolia.plether.com'].includes(deployed))) {
  throw new Error('Use --origin with a deployed Insights HTTPS origin and the corresponding dist build.')
}

const { messages, digests } = readTranslations()
const { en: english } = messages
assert.deepEqual(releaseIssues(release, digests), [])
const preference = 'plether.insights.locale.v1'
const chooser = 'select[data-insights-locale]'
const home = { path: '/', heading: 'overview.title', domains: ['overview', 'results'] }
const results = {
  path: '/results?week=1797195600#results-week-title', heading: 'results.pastTitle',
  title: 'shell.tab.results', domains: ['results'],
}
const rules = {
  path: '/macro/methodology#review', heading: 'macroRules.howPlxyMacroReactionsAreMeasured',
  title: 'shell.title.macroMethodology', domains: ['macroRules'],
}

function assets(outDir, enabled) {
  const html = readFileSync(outDir + '/index.html', 'utf8')
  const entry = html.match(/<script [^>]*src="(\/assets\/[^"]+\.js)"/)?.[1]
  assert.ok(entry, 'No built entry script')
  const catalogs = new Map()
  const sizes = new Map()
  for (const file of readdirSync(outDir + '/assets')) {
    if (!/\.(js|css|json)$/.test(file)) continue
    const path = '/assets/' + file
    const bytes = readFileSync(outDir + path)
    sizes.set(path, gzipSync(bytes).length)
    if (!file.endsWith('.json')) continue
    const locale = translatedLocales.find(tag => file.startsWith(tag + '-'))
    assert.ok(enabled.includes(locale), 'Unexpected catalog ' + path)
    const contents = JSON.parse(bytes)
    const domain = Object.keys(contents)[0].split('.')[0]
    assert.deepEqual(contents, Object.fromEntries(Object.entries(messages[locale]).filter(([id]) => id.startsWith(domain + '.'))))
    catalogs.set(path, locale + '/' + domain)
  }
  const domains = [...new Set(Object.keys(english).map(id => id.split('.')[0]))]
  const expected = enabled.flatMap(tag => domains.map(domain => tag + '/' + domain))
  assert.deepEqual([...catalogs.values()].sort(), expected.sort(), 'Unexpected catalog assets in ' + outDir)
  return { entry, catalogs, sizes }
}

async function presentation(page, route, locale) {
  const copy = messages[locale]
  const title = route.title ? copy['shell.title.page'].replace('{page}', copy[route.title]) : copy['shell.title.overview']
  await page.locator(`html[lang="${locale}"][dir="ltr"]`).waitFor()
  await page.getByRole('heading', { level: 1, name: copy[route.heading], exact: true }).waitFor({ state: 'attached' })
  await page.waitForFunction(expected => document.title === expected, title)
  assert.equal(page.url(), new URL(route.path, page.url()).href)
}

// Ask Chromium which font actually rendered each glyph. A loaded font alone
// doesn't rule out silent fallback for a subset of the alphabet.
async function checkGlyphs(page, locale) {
  const text = Object.values(messages[locale]).join('')
  // The bundled Latin face omits Portuguese ordinal signs and some
  // Vietnamese vowels. Check those and East Asian glyphs in the local fonts.
  const localGlyph = /[ºªƠơƯư\u1ea0-\u1ef9\p{Script=Han}\p{Script=Hiragana}\p{Script=Katakana}\p{Script=Hangul}]/u
  const accented = [...text].filter(char => /(?=\p{Script=Latin})[^\x00-\x7F]/u.test(char) && !localGlyph.test(char))
  await page.evaluate(async glyphs => {
    const sample = document.createElement('span')
    sample.id = 'locale-glyphs'
    sample.textContent = glyphs
    document.body.append(sample)
    await document.fonts.ready
  }, [...new Set(accented)].join('') + '€')
  const client = await page.context().newCDPSession(page)
  await client.send('DOM.enable')
  await client.send('CSS.enable')
  const { root } = await client.send('DOM.getDocument')
  const { nodeId } = await client.send('DOM.querySelector', { nodeId: root.nodeId, selector: '#locale-glyphs' })
  const { fonts } = await client.send('CSS.getPlatformFontsForNode', { nodeId })
  assert.ok(fonts.length === 1 && fonts[0].isCustomFont && /Uncut Sans/.test(fonts[0].familyName), JSON.stringify(fonts))
  const native = [...new Set([...text].filter(char => localGlyph.test(char)))]
  if (native.length) {
    await page.locator('#locale-glyphs').evaluate(async (el, sample) => {
      el.textContent = sample
      await document.fonts.ready
    }, native.join(''))
    const result = await client.send('CSS.getPlatformFontsForNode', { nodeId })
    assert.ok(result.fonts.every(font =>
      font.glyphCount > 0 && font.familyName && !/last\s*resort|\.notdef|tofu/i.test(font.familyName),
    ), JSON.stringify(result.fonts))
    assert.equal(result.fonts.reduce((sum, font) => sum + font.glyphCount, 0), native.length, locale)
  }
  await page.locator('#locale-glyphs').evaluate(el => el.remove())
  await client.detach()
}

async function verify(browser, fixtures, outDir, enabled) {
  const { entry, catalogs, sizes } = assets(outDir, enabled)
  const server = deployed ? null : await preview({
    build: { outDir }, preview: { host: '127.0.0.1', port: 0 }, logLevel: 'error',
  })
  const origin = deployed ?? new URL(server.resolvedUrls.local[0]).origin
  const measurements = []
  async function visit(route, locale, saved, expected, action) {
    const mobile = action === 'switch'
    const page = await browser.newPage({
      storageState: { cookies: [], origins: saved ? [{ origin, localStorage: [{ name: preference, value: saved }] }] : [] },
      locale, serviceWorkers: 'block', hasTouch: mobile,
      viewport: mobile ? { width: 320, height: 844 } : { width: 1440, height: 960 },
    })
    page.setDefaultTimeout(15000)
    const requests = []
    const errors = []
    let navigations = 0
    let block = action === 'retry'
    try {
      page.on('pageerror', error => errors.push(error.message))
      if (fixtures) await page.clock.setFixedTime(new Date(fixtures.fixtureDate))
      await page.route('**/*', intercepted => {
        const request = intercepted.request()
        const { origin: host, pathname } = new URL(request.url())
        if (host !== origin || !['GET', 'HEAD'].includes(request.method())) return intercepted.abort()
        // The router also updates history in place. Count real document loads only.
        if (request.isNavigationRequest() && request.frame() === page.mainFrame()) navigations++
        if (pathname.startsWith('/assets/')) requests.push(pathname)
        if (block && catalogs.get(pathname) === locale + '/results') return intercepted.fulfill({ status: 503 })
        if (fixtures && pathname.startsWith('/api/')) {
          const data = fixtures.fixtureData(pathname, new URL(route.path, origin).pathname)
          return intercepted.fulfill({ status: data === undefined ? 404 : 200, json: { data } })
        }
        return intercepted.continue()
      })
      const response = await page.goto(origin + route.path, { waitUntil: 'domcontentloaded' })
      assert.ok(response.ok(), route.path + ' returned ' + response.status())
      assert.ok(requests.includes(entry), 'Expected this build’s entry script ' + entry + ' on ' + route.path)
      const alert = page.locator('.insights-header [role="alert"]')
      if (block) await alert.getByText(english['shared.retry'], { exact: true }).waitFor()
      await presentation(page, route, expected)
      assert.equal(await alert.count(), block ? 1 : 0)
      const requested = requests.filter(url => url.endsWith('.json')).map(url => catalogs.get(url) ?? url)
      const domains = ['shell', 'formats', 'shared', ...route.domains]
      const filesFor = tag => tag === 'en' ? [] : domains.map(domain => tag + '/' + domain)
      assert.deepEqual(requested.sort(), filesFor(block ? locale : expected).sort(), 'Unexpected catalog requests for ' + route.path)
      // Compare the same cold JS, CSS and catalog files independent of the CDN's
      // content encoding. A simulated 503 did not transfer a catalog.
      const transferred = requests.filter(url => !block || catalogs.get(url) !== locale + '/results')
      const sum = paths => paths.reduce((total, path) => total + (sizes.get(path) ?? 0), 0)
      measurements.push({
        path: route.path, browser: locale, saved: saved ?? 'auto', language: expected,
        catalogs: requested.length, catalogGzip: sum(transferred.filter(url => catalogs.has(url))),
        coldGzip: sum(transferred), action: action ?? 'load',
      })
      const panelId = mobile ? 'mobile-nav-drawer' : 'header-settings'
      const panel = page.locator('#' + panelId)
      async function openPreferences() {
        assert.equal(await page.locator(chooser).count(), 0, 'Language must be inside a menu')
        const trigger = page.locator(`button[aria-controls="${panelId}"]`)
        if (mobile) await trigger.tap()
        else await trigger.click()
        await panel.locator('.insights-theme').waitFor()
      }
      await openPreferences()
      if (enabled.length) {
        const menu = panel.locator(chooser + ':visible')
        assert.deepEqual(await menu.locator('option').evaluateAll(options => options.map(o => o.value)), ['auto', 'en', ...enabled])
        assert.equal(await menu.getAttribute('aria-label'), messages[expected]['shared.language'])
        for (const tag of enabled) {
          const option = menu.locator(`option[value="${tag}"]`)
          assert.equal(await option.getAttribute('lang'), tag)
          assert.equal(await option.textContent(), translations[tag].name)
        }
        assert.equal(await menu.locator('[value="auto"]').textContent(), messages[expected]['shared.automatic'])
        if (block) {
          block = false
          await alert.getByRole('button', { name: english['shared.retry'] }).click()
          await presentation(page, route, locale)
          assert.equal(await alert.count(), 0)
          assert.equal(requests.filter(url => catalogs.get(url) === locale + '/results').length, 2)
          assert.equal(navigations, 1, 'Catalog recovery must not reload the app')
        } else if (expected !== 'en' && (mobile || route === home)) {
          if (!mobile) await checkGlyphs(page, expected)
          const next = enabled[(enabled.indexOf(expected) + 1) % enabled.length]
          if (next !== expected) {
            // Switching back reuses this language's cached domains, never another language's.
            const offset = requests.length
            await menu.selectOption(next)
            await presentation(page, route, next)
            await menu.selectOption(expected)
            await presentation(page, route, expected)
            const loaded = requests.slice(offset).filter(url => catalogs.has(url)).map(url => catalogs.get(url))
            assert.deepEqual(loaded.sort(), filesFor(next).sort())
            assert.equal(navigations, 1)
          }
          await menu.selectOption('en')
          await presentation(page, route, 'en')
          await page.keyboard.press('Escape')
          await page.reload()
          await presentation(page, route, 'en')
          await openPreferences()
          assert.equal(await menu.inputValue(), 'en')
          await menu.selectOption('auto')
          await presentation(page, route, expected)
          assert.equal(await page.evaluate(key => localStorage.getItem(key), preference), null)
        }
      } else {
        assert.equal(await page.locator(chooser).count(), 0)
      }
      assert.deepEqual(errors, [])
    } catch (error) {
      throw new Error(`${outDir} ${route.path} (browser ${locale}, saved ${saved ?? 'auto'})`, { cause: error })
    } finally {
      await page.close()
    }
  }
  try {
    for (const tag of translatedLocales) {
      const expected = enabled.includes(tag) ? tag : 'en'
      await visit(home, tag, null, expected)
      await visit(home, tag, 'en', 'en')
      await visit(results, 'en-US', tag, expected)
      await visit(rules, translations[tag].alias, 'ar-XB', expected, 'switch')
      if (expected === tag) await visit(results, tag, null, 'en', 'retry')
    }
    await visit(results, 'nl-NL', 'en-XA', 'en')
    for (const unsupported of ['de-CH', 'es-MX', 'fr-CA', 'pt-PT', 'ja-US', 'ko-KP', 'zh-TW', 'zh-Hant', 'tr-CY', 'vi-US', 'id-SG', 'it-CH']) await visit(rules, unsupported, null, 'en')
    console.log(`${deployed ?? outDir} · ${sizes.get(entry)} entry bytes (gzip) · ${catalogs.size} translation assets`)
    console.table(measurements)
    return { entry, entryGzip: sizes.get(entry), measurements }
  } finally {
    await server?.close()
  }
}

async function loadFixtures() {
  const server = await createServer({ server: { middlewareMode: true, hmr: false, watch: null }, logLevel: 'error' })
  try {
    return await server.ssrLoadModule('/scripts/design-fixtures.mjs')
  } finally {
    await server.close()
  }
}

// Build before creating a dev server, which otherwise sets NODE_ENV to development.
const modes = ['i18n-rollback', 'i18n-candidate']
if (rehearse) {
  // A forgotten development flag must not add pseudolocales to either build.
  process.env.VITE_INSIGHTS_I18N_PILOT = 'true'
  for (const mode of modes) await build({ mode, logLevel: 'error' })
}
const fixtures = deployed ? null : await loadFixtures()
const browser = await chromium.launch()
try {
  if (rehearse) {
    const report = { digests }
    for (const mode of modes) {
      report[mode] = await verify(browser, fixtures, 'test-results/' + mode, mode === 'i18n-candidate' ? translatedLocales : [])
    }
    mkdirSync('test-results/design', { recursive: true })
    writeFileSync('test-results/design/i18n-release.json', JSON.stringify(report, null, 2) + '\n')
  } else {
    await verify(browser, fixtures, 'dist', translatedLocales.filter(tag => release[tag].enabled))
  }
} finally {
  await browser.close()
}
