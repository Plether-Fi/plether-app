import { describe, expect, it } from 'vitest'
import {
  INSIGHTS_BASE_URL,
  getInsightsPositionUrl,
  getInsightsProtocolContractUrl,
  getInsightsSponsoredOperationUrl,
  getInsightsTradingAccountUrl,
  getInsightsTxUrl,
  getInsightsWalletUrl,
} from './insights'

describe('Plether Insights URL builders', () => {
  const sampleAddress = '0xAbCdEf0123456789012345678901234567890123'
  const sampleTxHash = `0x${'ab'.repeat(32)}`
  const sampleUserOpHash = `0x${'cd'.repeat(32)}`

  it('builds transaction links targeting /tx/:txHash', () => {
    expect(getInsightsTxUrl(sampleTxHash)).toBe(
      `${INSIGHTS_BASE_URL}/tx/${sampleTxHash}`,
    )
  })

  it('builds lowercase wallet links with optional tab parameter', () => {
    expect(getInsightsWalletUrl(sampleAddress)).toBe(
      `${INSIGHTS_BASE_URL}/wallets/${sampleAddress.toLowerCase()}`,
    )
    expect(getInsightsWalletUrl(sampleAddress, 'overview')).toBe(
      `${INSIGHTS_BASE_URL}/wallets/${sampleAddress.toLowerCase()}`,
    )
    expect(getInsightsWalletUrl(sampleAddress, 'lp')).toBe(
      `${INSIGHTS_BASE_URL}/wallets/${sampleAddress.toLowerCase()}?tab=lp`,
    )
  })

  it('builds trading account, position lifecycle, protocol contract, and sponsored UserOp links', () => {
    expect(getInsightsTradingAccountUrl(sampleAddress)).toBe(
      `${INSIGHTS_BASE_URL}/trading-accounts/${sampleAddress.toLowerCase()}`,
    )
    expect(getInsightsPositionUrl(sampleAddress, '13')).toBe(
      `${INSIGHTS_BASE_URL}/wallets/${sampleAddress.toLowerCase()}/positions/13`,
    )
    expect(getInsightsPositionUrl(sampleAddress, 'pos-100:1')).toBe(
      `${INSIGHTS_BASE_URL}/wallets/${sampleAddress.toLowerCase()}/positions/pos-100%3A1`,
    )
    expect(getInsightsProtocolContractUrl(sampleAddress)).toBe(
      `${INSIGHTS_BASE_URL}/protocol?contract=${sampleAddress.toLowerCase()}#contracts`,
    )
    expect(getInsightsSponsoredOperationUrl(sampleUserOpHash)).toBe(
      `${INSIGHTS_BASE_URL}/sponsored?op=${sampleUserOpHash}`,
    )
  })
})
