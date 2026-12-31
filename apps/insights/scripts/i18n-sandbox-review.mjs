import assert from 'node:assert/strict'

// Use the same page throughout. The locale switch must leave unfinished
// numeric input, selected windows, the URL and the underlying CSV intact.
export async function reviewSandbox(page, origin, capture, language, locale, copy) {
  const button = name => page.getByRole('button', { name, exact: typeof name === 'string' })
  const field = name => page.getByLabel(name, { exact: true })
  const download = async name => {
    const [file] = await Promise.all([page.waitForEvent('download'), button(name).click()])
    const bytes = []
    for await (const chunk of await file.createReadStream()) bytes.push(chunk)
    return { name: file.suggestedFilename(), bytes: Buffer.concat(bytes) }
  }
  await page.goto(origin + '/hedge?goal=expenses&source=test#results')
  const url = origin + '/sandbox?goal=expenses&source=test#results'
  await page.waitForURL(url)
  await page.getByRole('button', { name: copy['sandbox.aWeakerDollar'] }).click()
  await button(/^EUR /).click()
  await page.getByRole('button', { name: copy['sandbox.tryACurrencyMove'] }).click()
  await button(copy['sandbox.useMyNumbers']).click()
  const balance = field(copy['sandbox.usdBalance'])
  const amount = new Intl.NumberFormat(locale, { minimumFractionDigits: 2 }).format(78123.5)
  const draft = amount.slice(0, -2)
  await balance.fill(draft)
  await language('en')
  assert.equal(await field('USD balance').inputValue(), draft)
  assert.equal(await field('USD balance').getAttribute('aria-invalid'), 'true')
  await field('USD balance').fill(amount)
  await field('USD balance').blur()
  assert.equal(await field('USD balance').inputValue(), '78,123.50')
  await language(locale)
  assert.equal(await balance.inputValue(), amount)
  await capture('sandbox-guided')
  await button(copy['sandbox.applyNumbers']).click()
  await button(copy['sandbox.advancedMode']).click()
  await button(copy['sandbox.history']).click()
  const chart = page.getByRole('slider', { name: copy['sandbox.inspectHistoricalComparison'] })
  await chart.press('ArrowLeft')
  const cursor = await chart.getAttribute('aria-valuenow')
  await capture('sandbox-history')
  const history = await download(copy['sandbox.exportCsv'])
  await language('en')
  assert.equal(page.url(), url)
  assert.equal(
    await page.getByRole('slider', { name: 'Inspect historical comparison' }).getAttribute('aria-valuenow'),
    cursor,
  )
  assert.deepEqual(await download('Export CSV'), history)

  await button(/Protect revenue/).click()
  await field('EUR/USD at renewal').fill('1.003125')
  await field('EUR/USD at renewal').blur()
  const stress = await download('Export CSV')
  const revenueUrl = page.url()
  await language(locale)
  assert.equal(page.url(), revenueUrl)
  assert.equal(new URL(revenueUrl).searchParams.get('goal'), 'revenue')
  const rate = new Intl.NumberFormat(locale, { maximumFractionDigits: 6 }).format(1.003125)
  assert.equal(await field(copy['sandbox.eurUsdAtRenewal']).inputValue(), rate)
  assert.deepEqual(await download(copy['sandbox.exportCsv']), stress)
  await capture('sandbox-revenue')
  await button(copy['sandbox.history']).click()
  await button(copy['sandbox.largestGap']).click()
  await capture('sandbox-renewals')
  const selected = await field(copy['sandbox.renewalWindow']).inputValue()
  await language('en')
  assert.equal(await field('Renewal window').inputValue(), selected)
  await language(locale)
}
