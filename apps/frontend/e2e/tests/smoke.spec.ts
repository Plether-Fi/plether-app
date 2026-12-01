import { test, expect } from '../fixtures/wallet'
import { readFileSync } from 'node:fs'

const release = JSON.parse(readFileSync(new URL('../../../../config/perps/arbitrum-sepolia-v2.1.0.json', import.meta.url), 'utf8'))

const perpsHeading = release.release.phase === 'prepared'
  ? `${release.settlementToken.symbol} perps are being prepared`
  : 'plDXY Perp'

const perpsHeadingLevel = release.release.phase === 'prepared' ? 1 : 2

test.describe('Application smoke', () => {
  test('homepage renders the configured perps release state', async ({ page }) => {
    await page.goto('/')
    await expect(page.getByRole('main')).toBeVisible()
    await expect(page).toHaveTitle(/plether/i)
    await expect(page.getByRole('heading', {
      level: perpsHeadingLevel,
      name: perpsHeading, exact: true,
    })).toBeVisible()
  })

  test('displays the real primary navigation links', async ({ page }) => {
    await page.goto('/')
    await expect(page.getByRole('main')).toBeVisible()
    const banner = page.getByRole('banner')
    await expect(banner.getByRole('link', { name: 'Plether', exact: true })).toBeVisible()
    await expect(banner.getByRole('link', { name: 'Perps', exact: true })).toHaveAttribute('href', '/')
    await expect(banner.getByRole('link', { name: 'Vaults', exact: true })).toHaveAttribute('href', '/vaults')
    await expect(banner.getByRole('link', { name: 'Leaderboard', exact: true })).toHaveAttribute('href', 'https://insights.plether.com')
  })

  test('redirects hidden legacy spot, leverage, lending, mint, and stake routes to perps', async ({ page }) => {
    for (const legacyPath of ['/spot', '/leverage', '/lending', '/mint', '/stake']) {
      await page.goto(legacyPath)
      await expect(page).toHaveURL(/\/$/)
      await expect(page.getByRole('heading', {
        level: perpsHeadingLevel,
        name: perpsHeading, exact: true,
      })).toBeVisible()
    }
  })

  test('shows wallet connection prompts when disconnected', async ({ page }) => {
    await page.goto('/')
    await expect(page.getByRole('main')).toBeVisible()
    await expect(page.getByRole('banner').getByRole('button', { name: 'Connect Wallet', exact: true })).toBeVisible()
    await expect(page.getByRole('button', { name: /Open wallet account/ })).toHaveCount(0)
  })

  test('offers the required perps network switch for a connected mainnet wallet', async ({ page, mockConnectedWallet }) => {
    await page.goto('/')
    await mockConnectedWallet()
    await expect(page).toHaveURL(/\/$/)
    await expect(page.getByRole('button', { name: 'Switch wallet network to Arbitrum Sepolia', exact: true })).toBeEnabled()
  })
})

test('primary navigation switches between Perps and Vaults routes', async ({ page }) => {
  await page.goto('/')
  const banner = page.getByRole('banner')
  await banner.getByRole('link', { name: 'Vaults', exact: true }).click()
  await expect(page).toHaveURL(/\/vaults$/)
  await expect(page.getByRole('heading', { level: 1, name: 'Provide liquidity that keeps the market running.', exact: true })).toBeVisible()

  await banner.getByRole('link', { name: 'Perps', exact: true }).click()
  await expect(page).toHaveURL(/\/$/)
  await expect(page.getByRole('heading', { level: perpsHeadingLevel, name: perpsHeading, exact: true })).toBeVisible()
})
