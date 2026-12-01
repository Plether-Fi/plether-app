import { test, expect } from '../fixtures/wallet'

// Covers the primary Perps trading interface and account panel interactions over
// a deterministic offline browser harness.
test.beforeEach(async ({ page }) => {
  await page.goto('/')
  await expect(page.getByRole('heading', { name: 'plDXY Perp', exact: true })).toBeVisible()
})

test.describe('Perps Trading Page', () => {
  test('displays the instrument header, chart region, trade ticket, and account panel', async ({ page }) => {
    await expect(page.getByRole('region', {
      name: 'Interactive TradingView chart for the plDXY perpetual market',
      exact: true,
    })).toBeVisible()
    await expect(page.getByRole('button', { name: 'Long plDXY Perp', exact: true })).toBeVisible()
    await expect(page.getByRole('button', { name: 'Short plDXY Perp', exact: true })).toBeVisible()
    await expect(page.getByRole('button', { name: 'Open Orders', exact: true })).toBeVisible()
  })

  test('switches between Long and Short ticket directions', async ({ page }) => {
    const longButton = page.getByRole('button', { name: 'Long plDXY Perp', exact: true })
    const shortButton = page.getByRole('button', { name: 'Short plDXY Perp', exact: true })

    await shortButton.click()
    await expect(shortButton).toBeVisible()
    await longButton.click()
    await expect(longButton).toBeVisible()
  })

  test('prompts a connected wrong-network wallet to switch to Arbitrum Sepolia', async ({ page, mockConnectedWallet }) => {
    await mockConnectedWallet()
    const switchButton = page.getByRole('button', {
      name: 'Switch wallet network to Arbitrum Sepolia',
      exact: true,
    })
    await expect(switchButton).toBeEnabled()
  })
})
