import { test, expect, waitForPageLoad } from '../fixtures/wallet'
import { readFileSync } from 'node:fs'

const release = JSON.parse(readFileSync(new URL('../../../../config/perps/arbitrum-sepolia-v2.2.0.json', import.meta.url), 'utf8'))

const perpsHeading = release.release.phase === 'prepared'
  ? `${release.settlementToken.symbol} perps are being prepared`
  : 'plDXY Perp'

test.describe('Application smoke', () => {
  test('homepage renders the configured perps release state', async ({ page }) => {
    await page.goto('/')
    await expect(page.getByRole('main')).toBeVisible()
    await expect(page).toHaveTitle(/plether/i)
    await expect(page.getByRole('heading', {
      level: release.release.phase === 'prepared' ? 1 : 2,
      name: perpsHeading, exact: true,
    })).toBeVisible()
  })

  test('displays the real primary navigation links', async ({ page }) => {
    await page.goto('/')
    await waitForPageLoad(page)
    const banner = page.getByRole('banner')
    await expect(banner.getByRole('link', { name: 'Plether', exact: true })).toBeVisible()
    await expect(banner.getByRole('link', { name: 'Perps', exact: true })).toHaveAttribute('href', '/')
    await expect(banner.getByRole('link', { name: 'Vaults', exact: true })).toHaveAttribute('href', '/vaults')
    await expect(banner.getByRole('link', { name: 'Leaderboard', exact: true })).toHaveAttribute('href', 'https://insights.plether.com/divisions')
  })

  test('shows wallet connection controls when disconnected', async ({ page }) => {
    await page.goto('/')
    await waitForPageLoad(page)
    await expect(page.getByRole('banner').getByRole('button', { name: 'Connect Wallet', exact: true })).toBeVisible()
  })

  test('offers the required perps network switch for a connected mainnet wallet', async ({ page, mockConnectedWallet }) => {
    await page.goto('/')
    await mockConnectedWallet()
    await expect(page.getByRole('button', { name: 'Switch wallet network to Arbitrum Sepolia', exact: true })).toBeEnabled()
  })
})
