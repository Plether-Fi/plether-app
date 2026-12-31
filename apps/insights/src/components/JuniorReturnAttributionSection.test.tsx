import { fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it, vi } from 'vitest'
import type { LiquidityAttributionResponse } from '../api/liquidity'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { JuniorReturnAttributionSection } from './JuniorReturnAttributionSection'

function buildMockAttribution(): LiquidityAttributionResponse {
  const startTs = 1795200000
  const points = Array.from({ length: 169 }, (_, i) => ({
    timestamp: startTs + i * 3600,
    blockNumber: String(325000000 + i * 1000),
    markFresh: true,
    sharePrice: i === 0 ? '1000000000000000000' : '1003000000000000000',
    totalAssets: '350000000000',
    totalSupply: '350000000000000000000000',
  }))
  const endTs = points[points.length - 1].timestamp

  return {
    range: '7d',
    intervalSeconds: 3600,
    deployment: {
      chainId: 421614,
      housePool: '0xeb5604c393843b2f3c347ec24fa9ddad6ab2131e',
      seniorVault: '0x1111111111111111111111111111111111111111',
      juniorVault: '0x2222222222222222222222222222222222222222',
    },
    coverage: {
      start: startTs,
      end: endTs,
      complete: true,
    },
    senior: { apy7d: 8.0, return7d: 0.15, points: [] },
    junior: {
      apy7d: 16.92,
      return7d: 0.3,
      points,
      returnAttribution: {
        method: 'diluted-share-price-v1',
        startTimestamp: startTs,
        endTimestamp: endTs,
        startDilutedSharePrice: '1000000000000000000',
        endDilutedSharePrice: '1003000000000000000',
        netReturnUsdg: '1050000000',
        components: {
          netVpi: { contributionPp: 0.12, amountUsdg: '420000000' },
          liquidationFees: { contributionPp: 0.04, amountUsdg: '140000000' },
          realizedCarry: { contributionPp: 0.03, amountUsdg: '105000000' },
          oracleSpread: { contributionPp: 0.02, amountUsdg: '70000000' },
          settledTraderPnl: { contributionPp: 0.15, amountUsdg: '525000000' },
          openPositionValuation: { contributionPp: 0.05, amountUsdg: '175000000' },
          seniorCoupon: { contributionPp: -0.09, amountUsdg: '-315000000' },
          maintenanceDilution: { contributionPp: -0.02, amountUsdg: '-70000000' },
        },
        notes: ['Reconciled across 169 hourly fresh-mark observations.'],
      },
    },
  }
}

describe('JuniorReturnAttributionSection', () => {
  it('renders waterfall, range selector, provenance strip, and component accounting ledger', () => {
    const onRangeChange = vi.fn()
    render(
      <JuniorReturnAttributionSection
        data={buildMockAttribution()}
        range="7d"
        onRangeChange={onRangeChange}
        isLoading={false}
        isError={false}
      />,
    )

    expect(screen.getByText('Junior Vault Return Breakdown')).toBeInTheDocument()
    expect(screen.getByText('7d +0.300%')).toBeInTheDocument()
    expect(screen.getByText('Component Accounting Ledger')).toBeInTheDocument()
    expect(screen.getByText(/Schema v4 · Residual/)).toBeInTheDocument()
    expect(screen.getByText(/1\.000000/)).toBeInTheDocument()
    expect(screen.getByText(/1\.003000/)).toBeInTheDocument()

    const vpiBar = screen.getByRole('button', { name: /Net VPI/i })
    fireEvent.click(vpiBar)
    expect(screen.getAllByText(/\+420\.00 USDG/i).length).toBeGreaterThanOrEqual(1)

    fireEvent.click(screen.getByRole('button', { name: '30d' }))
    expect(onRangeChange).toHaveBeenCalledWith('30d')
  })

  it.each([
    ['de-DE', '7 T. +0,300 %', '+16,91 % APY', '30 T.'],
    ['tr-TR', '7 gün +%0,300', 'APY +%16,91', '30g'],
  ] as const)('localizes the window and signed rates in %s while retaining the API range key', async (locale, rate, apy, month) => {
    const onRangeChange = vi.fn()
    render(
      <MemoryRouter initialEntries={['/liquidity']}>
        <LocaleProvider initial={locale}>
          <JuniorReturnAttributionSection
            data={buildMockAttribution()}
            onRangeChange={onRangeChange}
            isLoading={false}
            isError={false}
          />
        </LocaleProvider>
      </MemoryRouter>,
    )
    expect(await screen.findByText(rate)).toBeVisible()
    expect(screen.getByText(apy)).toBeVisible()
    if (locale === 'tr-TR') expect(screen.getByText('-%0,090')).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: month }))
    expect(onRangeChange).toHaveBeenCalledWith('30d')
  })

  it.each([
    ['es-ES', 'P&L liquidado de los traders', 'Cobros por tenencia', 'Rentabilidad neta Junior'],
    ['fr-FR', 'P&L réglé des traders', 'Portage perçu', 'Rendement net Junior'],
    ['pt-BR', 'P&L liquidado dos traders', 'Receita de carregamento', 'Retorno líquido Junior'],
    ['ja-JP', 'トレーダーの決済済み損益', '回収済みの保有コスト', 'Juniorの純収益率'],
    ['ko-KR', '트레이더 정산 손익', '징수한 보유 비용', 'Junior 순수익률'],
    ['zh-CN', '已结算的交易者盈亏', '已收取的持仓费', 'Junior 净收益率'],
    ['tr-TR', 'Uzlaşma sonrası yatırımcı K/Z', 'Tahsil edilen taşıma maliyeti', 'Net Junior getirisi'],
    ['vi-VN', 'Lãi/lỗ đã quyết toán của nhà giao dịch', 'Chi phí nắm giữ đã thu', 'Lợi suất ròng Junior'],
    ['id-ID', 'Laba/rugi trader yang diselesaikan', 'Biaya simpan yang diterima', 'Imbal hasil neto Junior'],
    ['it-IT', 'P&L regolato dei trader', 'Costo di mantenimento incassato', 'Rendimento netto Junior'],
  ] as const)('reads both lines of the %s return labels in chart order', async (locale, settled, carry, total) => {
    render(
      <MemoryRouter initialEntries={['/liquidity']}>
        <LocaleProvider initial={locale}>
          <JuniorReturnAttributionSection data={buildMockAttribution()} isLoading={false} isError={false} />
        </LocaleProvider>
      </MemoryRouter>,
    )
    const chart = within(await screen.findByRole('group', { name: /cascada|cascade|cascata|ウォーターフォール|폭포형|瀑布图|şelale|thác nước|air terjun/ }))
    expect(chart.getByRole('button', { name: new RegExp('^' + settled) })).toBeVisible()
    const carryLabel = locale === 'es-ES' ? 'Coste de tenencia cobrado' : carry
    expect(chart.getByRole('button', { name: new RegExp('^' + carryLabel) })).toBeVisible()
    expect(chart.getByRole('button', { name: new RegExp('^' + total) })).toBeVisible()
    const separator = locale === 'ja-JP' || locale === 'zh-CN' ? '' : ' '
    const labels = chart.getAllByRole('button')
      .map(bar => Array.from(bar.querySelectorAll('tspan'), line => line.textContent).join(separator))
    expect(labels).toEqual(expect.arrayContaining([settled, carry, locale === 'zh-CN' ? 'Junior净收益率' : total]))
  })

  it('reserves room for the full forced liquidation label in a narrow Portuguese waterfall', async () => {
    render(
      <MemoryRouter initialEntries={['/liquidity']}>
        <LocaleProvider initial="pt-BR">
          <JuniorReturnAttributionSection data={buildMockAttribution()} isLoading={false} isError={false} />
        </LocaleProvider>
      </MemoryRouter>,
    )
    const chart = within(await screen.findByRole('group', { name: /cascata/ }))
    const labels = chart.getAllByRole('button')
      .map(bar => Array.from(bar.querySelectorAll('tspan'), line => line.textContent).join(' '))
    expect(labels).toEqual(expect.arrayContaining(['Taxas de liquidação forçada', 'Spread do oráculo', 'Cupom Senior']))
    const liquidation = chart.getByText('liquidação forçada')
    const carry = chart.getByText('Receita de')
    // At 11px the second line of the liquidation label occupies about 94px.
    expect(Number(carry.getAttribute('x')) - Number(liquidation.getAttribute('x'))).toBeGreaterThan(94)
  })

  it('shows unavailable notice and coverage progress bar when 90d history is still accumulating', () => {
    const partial90d: LiquidityAttributionResponse = {
      ...buildMockAttribution(),
      range: '90d',
      coverage: { start: 1791000000, end: 1795800000, complete: false },
      window: {
        expectedHours: 2161,
        observedHours: 1009,
        freshHours: 1004,
        startBlockNumber: '324960000',
        endBlockNumber: '325968000',
      },
      junior: { apy7d: null, return7d: null, points: [], returnAttribution: null },
    }

    render(
      <JuniorReturnAttributionSection
        data={partial90d}
        range="90d"
        onRangeChange={vi.fn()}
        isLoading={false}
        isError={false}
      />,
    )

    expect(screen.getByText(/Complete 90d diluted share-price history/i)).toBeInTheDocument()
    expect(screen.getByText(/42\.0 \/ 90 days indexed/i)).toBeInTheDocument()
  })

  it('preserves full six-decimal precision for nonzero sub-cent USDG residuals', () => {
    const withSubCentResidual = buildMockAttribution()
    withSubCentResidual.junior.returnAttribution!.netReturnUsdg = '1050000557'
    render(
      <JuniorReturnAttributionSection
        data={withSubCentResidual}
        range="7d"
        onRangeChange={vi.fn()}
        isLoading={false}
        isError={false}
      />,
    )
    expect(screen.getAllByText(/\+0\.000557 USDG/).length).toBeGreaterThanOrEqual(1)
  })
})
