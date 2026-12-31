import { checkShareCard } from './i18n-share-review.mjs'
import assert from 'node:assert/strict'

// Use the same checked-in publication as the Macro tests. The browser's
// timezone is Asia/Tokyo, independently of the selected display locale.
export async function reviewMacro(page, origin, capture, language, locale, copy) {
  const button = name => page.getByRole('button', { name, exact: true })
  const field = name => page.getByLabel(name, { exact: true })
  const goto = path => page.goto(origin + '/macro' + path)
  const scanner = '/risk-scanner?series=nfp&side=short&start=1&end=15&limit=0.15'
  await goto(scanner)
  const threshold = field(copy['macro.adverseMoveThreshold'])
  assert.equal(await threshold.inputValue(), '0.15')
  await threshold.selectOption('0.25')
  const bar = page.locator('.md-bar[href*="limit=0.25"][href*="replay=nfp-2026-12-04"]')
  const replay = await bar.getAttribute('href')
  assert.match(replay, /limit=0\.25&scan=1&replay=nfp-2026-12-04&from=1&until=15&replayBase=start/)
  await capture('macro-scanner')
  await bar.click()
  await page.waitForURL(origin + replay)
  await page.getByRole('link', { name: copy['macro.fullReplay'] }).waitFor()
  await language('en')
  assert.equal(page.url(), origin + replay)
  assert.equal(await page.getByRole('link', { name: /Full replay/ }).getAttribute('href'), '/macro/nfp-2026-12-04')
  await language(locale)
  await capture('macro-replay')

  const history = '/fomc?meeting=sep&breakdown=dots&history=all#decision'
  await goto(history)
  const timeline = page.getByRole('slider', { name: copy['macro.releaseTimeline'] })
  await timeline.press('ArrowLeft')
  const selected = await timeline.getAttribute('aria-valuenow')
  const release = page.locator('a.series-replay')
  const href = await release.getAttribute('href')
  const readout = await timeline.getAttribute('aria-valuetext')
  assert.ok(readout.includes(copy['macro.actual']))
  const separator = new Intl.NumberFormat(locale).formatToParts(3.5).find(part => part.type === 'decimal').value
  assert.match(readout, new RegExp(`[34][${separator}]\\d{2}`))
  assert.equal(await button(copy['macro.option.dotplot']).getAttribute('aria-pressed'), 'true')
  await language('en')
  assert.equal(await page.getByRole('slider', { name: 'Release timeline' }).getAttribute('aria-valuenow'), selected)
  assert.equal(await release.getAttribute('href'), href)
  await language(locale)
  assert.equal(page.url(), origin + '/macro' + history)
  await capture('macro-projections')

  const comparison = '/ecb?a=ecb-2026-09-10&b=ecb-2026-12-17&breakdown=statement'
  await goto(comparison)
  const summary = page.locator('.report-brief [lang="en"]')
  const original = await summary.textContent()
  assert.match(original, /projected growth/i)
  await button(copy['macro.swapDates']).click()
  await page
    .getByLabel(copy['macro.firstRelease'], { exact: true })
    .locator('option[value="ecb-2026-12-17"]:checked')
    .waitFor({ state: 'attached' })
  assert.equal(await summary.textContent(), original)
  assert.ok((await page.locator('.report-brief').innerText()).includes(copy['macro.units.bp'].replace('{value}', '−25')))
  await capture('macro-comparison')

  await goto('/boj-2026-12-18?window=tokyo')
  assert.equal(await button(copy['macro.tokyoSession']).getAttribute('aria-pressed'), 'true')
  const conference = copy['macro.pressConference'].replace('{value}', '')
  await button(conference).click()
  await page.waitForURL(origin + '/macro/boj-2026-12-18?window=press_conference')
  await page.getByRole('button', { name: conference, pressed: true }).waitFor()
  await language('en')
  await page.getByRole('button', { name: 'Press conference', pressed: true }).waitFor()
  assert.equal(page.url(), origin + '/macro/boj-2026-12-18?window=press_conference')
  await language(locale)
  await capture('macro-conference')

  await goto('/boj-2027-01-22')
  const clock = timeZone => new Intl.DateTimeFormat(locale, {
    timeZone, hour: '2-digit', minute: '2-digit', hourCycle: 'h23',
  })
  const tokyo = clock('Asia/Tokyo')
  const utc = clock('UTC')
  const start = new Date('2027-01-22T02:30:00Z')
  const end = new Date('2027-01-22T04:30:00Z')
  const session = copy['macro.tokyoSessionTime'].replace('{start}', tokyo.format(start)).replace('{end}', tokyo.format(end))
  await page.getByText(session, { exact: true }).waitFor()
  assert.ok((await page.locator('.md-release-head').innerText()).includes(utc.format(start) + '–' + utc.format(end) + ' UTC'))
  await capture('macro-day-only')

  await goto('')
  await page.locator('.md-calendar-link:visible').click()
  const calendar = page.getByRole('dialog', { name: copy['macro.releaseCalendarUtc'] })
  await calendar.getByRole('button', { name: copy['macro.sortByMedian15mMove'] }).click()
  await calendar.getByRole('button', { name: copy['macro.sortByDate'], pressed: true }).waitFor()
  await calendar
    .getByRole('link', { name: copy['macro.short.nfp'] })
    .first()
    .waitFor()
  assert.equal(await calendar.evaluate(el => el.scrollWidth <= el.clientWidth), true)
  await capture('macro-calendar', false)
  await page.keyboard.press('Escape')

  const cardPath = '/cpi-2026-12-10?card=print'
  await goto(cardPath)
  const cardPreview = async (tag, trigger, tab, plum, labels) => {
    await button(trigger).click()
    const dialog = page.getByRole('dialog')
    await dialog.getByRole('tab', { name: tab, selected: true }).waitFor()
    const original = await checkShareCard(dialog, tag, labels)
    await dialog.getByRole('button', { name: plum, exact: true }).click()
    await dialog.getByRole('button', { name: plum, pressed: true }).waitFor()
    const otherStyle = await checkShareCard(dialog, tag, labels)
    assert.deepEqual(original.labels, otherStyle.labels)
    assert.equal(otherStyle.caption, original.caption)
    assert.equal(otherStyle.url, original.url + '&style=plum')
    return original
  }
  const localized = await cardPreview(locale, copy['sharing.shareCard'], copy['sharing.macro.print'], copy['sharing.plum'],
    [copy['macro.card.cpi'], copy['macro.forecast'], copy['macro.firstPrint']])
  await capture('macro-share', false)
  await page.keyboard.press('Escape')
  await language('en')
  const english = await cardPreview('en', 'Share card', 'Forecast vs actual', 'Plum',
    ['US CPI · monthly', 'Forecast', 'First print'])
  assert.notDeepEqual(english.labels, localized.labels)
  assert.notEqual(english.caption, localized.caption)
  assert.equal(english.url, localized.url)
  assert.equal(page.url(), origin + '/macro' + cardPath)
  await page.keyboard.press('Escape')
  await language(locale)

  await goto('/gdp?a=gdp-2026-11-25&b=gdp-2026-12-23&breakdown=revisions')
  const companion = page.locator('.bea-companion a')
  assert.equal(await companion.getAttribute('href'), '/macro/pce-2026-12-23')
  await page.evaluate(() => document.fonts.ready)
  assert.equal(await page.locator('main').evaluate(el => el.scrollWidth <= el.clientWidth + 1), true)
  await capture('macro-gdp-revisions')
  const estimate = field(copy['macro.gdpEstimate'])
  await estimate.selectOption('advance')
  await page.waitForURL(url => url.searchParams.get('estimate') === 'advance')
  // The router updates the address before React commits the filtered series.
  await estimate.locator('option[value="advance"]:checked').waitFor({ state: 'attached' })
  const filtered = page.url()
  await language('en')
  assert.equal(await field('GDP estimate').inputValue(), 'advance')
  await language(locale)
  assert.equal(page.url(), filtered)
  await capture('macro-gdp-advance')

  await goto('/pce-2026-12-23?card=joint')
  const joint = await cardPreview(locale, copy['sharing.shareCard'], copy['sharing.macro.joint'], copy['sharing.plum'],
    [copy['macro.bea.jointAvailable']])
  assert.equal(new URL(joint.url).searchParams.get('card'), 'joint')
  await capture('macro-joint-share', false)
  await page.keyboard.press('Escape')
}
