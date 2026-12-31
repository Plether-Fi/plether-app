import { render, renderHook, screen, waitFor } from '@testing-library/react'
import type { ReactNode } from 'react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it } from 'vitest'
import { InsightsApiError, retryAfterSeconds } from '../api/client'
import { ChartTimeAxis } from '../components/ChartTimeAxis'
import { DataFreshnessBanner } from '../components/DataFreshnessBanner'
import { MaskCard } from '../components/MaskCard'
import { RevertReasonSummary } from '../components/RevertReasonSummary'
import { TimingGauge } from '../components/TimingGauge'
import { ExactUsdgAmount } from '../components/TradeBreakdown'
import { VpiImpact } from '../components/VpiImpact'
import { encodeMethodCalldata, humanHintForSolidityValue, inspectContractAbi } from '../contracts/abiUtils'
import { lifecycleCard } from '../share/receipts'
import { cardSvg, cardText } from '../share/render'
import { CARD_STYLES } from '../share/style'
import { examplePosition } from '../test/positionAttribution'
import { protocolComparison } from '../utils/protocolParam'
import type { Translation } from './locales'
import { LocaleProvider } from './LocaleProvider'
import { loadCatalog, routeCatalog } from './catalog'
import { useMessages as useContracts } from './contracts'
import { useMessages as useInfra } from './infra'
import { serviceName } from './infra/presentation'
import { useMessages as useLiquidity } from './liquidity'
import { maskLabels } from './liquidity/masks'
import { useMessages as useSharing } from './sharing'
import { englishMessages, useMessages } from './transaction'

function report(locale: Translation, path: string) {
  return function Wrapper({ children }: { children: ReactNode }) {
    return (
      <MemoryRouter initialEntries={[path]}>
        <LocaleProvider initial={locale}>{children}</LocaleProvider>
      </MemoryRouter>
    )
  }
}

describe('read-only report catalogs', () => {
  it.each([
    ['pt-BR', 'Sem falhas'],
    ['ja-JP', '異常なし'],
    ['ko-KR', '이상 없음'],
    ['zh-CN', '无异常'],
    ['tr-TR', 'Sorun yok'],
    ['vi-VN', 'Không có lỗi'],
    ['id-ID', 'Tanpa gangguan'],
    ['it-IT', 'Nessuna anomalia'],
  ] as const)('reports an empty settlement mask as a status in %s', async (locale, clean) => {
    render(
      <MaskCard kind="warning" title="Warnings" description="" severity="warning" mask={{ raw: '0', activeBits: [] }} />,
      { wrapper: report(locale, '/liquidity') },
    )
    expect(await screen.findByText(clean)).toBeVisible()
  })

  it.each([
    ['ja-JP', '0秒', '上限 15秒', '9月24日'],
    ['ko-KR', '0초', '한도 15초', '9월 24일'],
  ] as const)('reserves room for full-width time units at both ends of %s charts', async (locale, zero, cap, first) => {
    const start = Date.parse('2026-09-24T13:00:00Z') / 1000
    const { container } = render(
      <>
        <TimingGauge callout={zero} pin={0} pinColor="" ticks={[{ key: 'cap', pos: 100, label: cap }]}>
          {null}
        </TimingGauge>
        <svg>
          <ChartTimeAxis start={start} end={start + 7 * 86400} left={0} right={150} top={0} bottom={200} />
        </svg>
      </>, { wrapper: report(locale, '/tx/0xabc') },
    )
    const axis = container.querySelector('[data-timing-axis]')!
    await waitFor(() => expect(axis).toHaveTextContent(zero))
    const [left, right] = axis.querySelectorAll('span')
    // At 10px, digit + unit needs at least 16px. The cap needs 48px.
    expect(parseFloat(left.style.left)).toBeGreaterThanOrEqual(8)
    expect(640 - parseFloat(right.style.left)).toBeGreaterThanOrEqual(24)
    const dates = container.querySelectorAll('text[aria-label]')
    expect(dates).toHaveLength(2)
    expect(dates[0]).toHaveTextContent(first)
    expect(dates[1]).toHaveAttribute('x', '150')
  })

  it('uses the service key for localized worker names and keeps unknown diagnostics intact', async () => {
    const { result } = renderHook(() => useInfra(), { wrapper: report('de-DE', '/infra') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const svc = { key: 'keeper', name: 'Renamed heartbeat' }
    expect(serviceName(svc, result.current)).toBe('Keeper für Orderausführung')
    expect(serviceName(svc, result.current, true)).toBe('Ausführung')
    expect(serviceName({ ...svc, key: 'new' }, result.current)).toBe(svc.name)
    expect(result.current.code('running')).toBe('Läuft')
  })

  it('selects plural forms from raw counts and groups the displayed count only once', async () => {
    const { result } = renderHook(() => useInfra(), { wrapper: report('de-DE', '/infra') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const delay = (blocksBehind: number) => result.current.t('infra.blksBehind', { blocksBehind })
    expect(delay(0)).toBe('0 Blöcke zurück')
    expect(delay(1)).toBe('1 Block zurück')
    expect(delay(12345)).toBe('12.345 Blöcke zurück')
  })

  it.each([
    ['/execution', 'execution'],
    ['/oracle', 'oracle'],
    ['/oracle/updates/10', 'oracle'],
    ['/oracle/feeds/0xabc', 'oracle'],
    ['/wallets/0xdead', 'wallet'],
    ['/wallets/0xdead/positions/11', 'position'],
    ['/tx/0xaaa', 'transaction'],
    ['/liquidity', 'liquidity'],
    ['/liquidity/epochs/159', 'liquidity'],
    ['/treasury', 'treasury'],
    ['/protocol', 'protocol'],
    ['/protocol/contracts/cfdEngine', 'contracts'],
    ['/keepers', 'keepers'],
    ['/keepers/0xbeef', 'keepers'],
    ['/trading-accounts', 'accounts'],
    ['/trading-accounts/0xdead', 'accounts'],
    ['/sponsored', 'sponsored'],
    ['/infra', 'infra'],
  ])('loads shared and page messages for %s without unrelated features', async (path, feature) => {
    const group = routeCatalog(path)
    expect(group).toBe(feature)
    const messages = await loadCatalog('de-DE', group)
    const domains = new Set(Object.keys(messages).map(key => key.split('.')[0]))
    expect(domains).toContain(feature)
    expect(domains).toContain('analytics')
    expect(domains).not.toContain('overview')
    if (group !== 'transaction') expect(domains).not.toContain('liquidation')
    if (['position', 'transaction', 'execution', 'oracle', 'liquidity', 'wallet', 'protocol'].includes(group)) {
      expect(domains).toContain('sharing')
    }
  })
})

describe('financial presentation and diagnostics', () => {
  it('localizes contract hints and validation while keeping ABI arguments and calldata canonical', async () => {
    const { result } = renderHook(() => useContracts(), { wrapper: report('de-DE', '/protocol/contracts/cfdEngine') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { readFunctions: [method] } = inspectContractAbi([{
      type: 'function', name: 'quote', stateMutability: 'view',
      inputs: [{ name: 'account', type: 'address' }, { name: 'assets', type: 'uint256' }],
      outputs: [{ type: 'uint256' }],
    }])
    const raw = ['0x000000000000000000000000000000000000dEaD', '9007199254740993123456']
    const localized = encodeMethodCalldata(method, raw, result.current)
    expect(localized).toEqual(encodeMethodCalldata(method, raw))
    expect(localized).toMatchObject({ ok: true, args: [raw[0], 9007199254740993123456n] })
    expect(humanHintForSolidityValue('assets', 'uint256', 125000000n, result.current)).toBe('125,00 USDG')
    expect(encodeMethodCalldata(method, ['0x1234', '125,00'], result.current)).toMatchObject({
      ok: false, fieldErrors: { 0: expect.stringContaining('Gültige 20-Byte-Adresse'), 1: expect.any(String) },
    })
  })

  it('keeps integer precision and the displayed price, charge, rebate and rate scales', async () => {
    const { result } = renderHook(() => useMessages(), { wrapper: report('de-DE', '/tx/0xabc') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { fmt, code, window: period } = result.current
    expect(fmt.formatPrice('94743619')).toBe('1,05256')
    expect(fmt.formatRateBps(100, true)).toBe('+1,00 %')
    expect(fmt.formatTakeRateBpsX100(100)).toBe('1,00 Bp.')
    expect(fmt.formatSignedAssets('-1')).toBe('-0,000001 USDG')
    expect(fmt.formatSignedAssets('0')).toBe('0,00 USDG')
    expect(fmt.formatSignedAssets(null)).toBe('—')
    expect(fmt.formatTradeAssets(1n, true)).toBe('+<0,01 USDG')
    expect(fmt.formatTradeAssets(-9007199254740993123456n, true, true)).toBe('−9.007.199.254.740.993,123456 USDG')
    expect(fmt.formatVaultShares('9007199254740993123456789')).toContain('9.007.199.254.740.993,12')
    expect(fmt.formatSponsoredEthWei('1', 6)).toBe('< 0,000001 ETH')
    expect(fmt.positionReturn(-0.0001)).toBe('−<0,001 %')
    expect(fmt.formatDurationCompact(93600)).toBe('1 T. 2 Std.')
    expect(fmt.classifyLiquidationBuffer(50)).toMatchObject({ label: 'Kritisch', tone: 'negative' })
    expect(fmt.classifyLiquidationBuffer(51)).toMatchObject({ label: 'Knapp', tone: 'warning' })
    expect(fmt.classifyLiquidationBuffer(201)).toMatchObject({ label: 'Unkritisch', tone: 'positive' })
    expect(code('reverted')).toBe('Ausführung zurückgesetzt')
    expect(code('new_wire_status')).toBe('new_wire_status')
    expect(period('24h')).toBe('24 Std.')
    expect(protocolComparison('1000001', '1000002', 'assets', result.current)).toEqual({
      oldValue: '1,000001 USDG', newValue: '1,000002 USDG',
    })
    expect(englishMessages.fmt.formatTradeAssets(-1n, true, true)).toBe('−0.000001 USDG')
  })

  it.each([
    ['es-ES', 'LARGO', 'CORTO', 'Cierre', 'Abono de VPI', 'Crítico', '1,05256', '+1,00 %', '-0,000001 USDG'],
    ['fr-FR', 'LONGUE', 'COURTE', 'Clôture', 'Crédit de VPI', 'Critique', '1,05256', '+1,00 %', '-0,000001 USDG'],
    ['pt-BR', 'COMPRADA', 'VENDIDA', 'Fechamento', 'Crédito de VPI', 'Crítico', '1,05256', '+1,00%', '-0,000001 USDG'],
    ['ja-JP', 'ロング', 'ショート', '決済', 'VPI還付額', '重大', '1.05256', '+1.00%', '-0.000001 USDG'],
    ['ko-KR', '롱', '숏', '종료', 'VPI 환급액', '심각', '1.05256', '+1.00%', '-0.000001 USDG'],
    ['zh-CN', '多头', '空头', '平仓', 'VPI 返还', '危急', '1.05256', '+1.00%', '-0.000001 USDG'],
    ['tr-TR', 'UZUN', 'KISA', 'Pozisyon kapatma', 'VPI iadesi', 'Kritik', '1,05256', '+%1,00', '-0,000001 USDG'],
    ['vi-VN', 'MUA', 'BÁN', 'Đóng vị thế', 'Hoàn trả VPI', 'Nghiêm trọng', '1,05256', '+1,00%', '-0,000001 USDG'],
    ['id-ID', 'LONG', 'SHORT', 'Tutup posisi', 'Rebat VPI', 'Kritis', '1,05256', '+1,00%', '-0,000001 USDG'],
    ['it-IT', 'LONG', 'SHORT', 'Chiusura posizione', 'Rimborso VPI', 'Critico', '1,05256', '+1,00%', '-0,000001 USDG'],
  ] as const)('presents direction, risk and settlement values in %s', async (locale, long, short, close, rebate, critical, mark, rate, debit) => {
    const { result } = renderHook(() => useMessages(), { wrapper: report(locale, '/tx/0xabc') })
    await waitFor(() => expect(result.current.locale).toBe(locale))
    const { code, t, fmt, activity } = result.current
    expect(['long', 'Long', 'LONG'].map(code)).toEqual([long, long, long])
    expect(['short', 'Short', 'SHORT'].map(code)).toEqual([short, short, short])
    expect(code('future_side')).toBe('future_side')
    expect(englishMessages.code('Long')).toBe('Long')
    expect(activity('Close')).toBe(close)
    if (locale === 'ja-JP' || locale === 'ko-KR' || locale === 'zh-CN') {
      // Trade history filters select events, not counts of those events.
      expect(t('analytics.opens')).toBe(activity('Open'))
      expect(t('analytics.closes')).toBe(activity('Close'))
    }
    expect(t('analytics.tradeShort.rebate')).toBe(rebate)
    expect(fmt.formatPrice('94743619')).toBe(mark)
    expect(fmt.formatRateBps(100, true)).toBe(rate)
    expect(fmt.formatSignedAssets('-1')).toBe(debit)
    expect(fmt.classifyLiquidationBuffer(50)).toMatchObject({ label: critical, tone: 'negative' })
  })

  it.each([
    ['es-ES', 'Precio de liquidación forzosa', 'Precio de liquidación de la orden', 'Cargo bruto de VPI', 'Abono bruto de VPI'],
    ['fr-FR', 'Prix de liquidation', 'Prix de règlement', 'Prélèvement brut de VPI', 'Crédit brut de VPI'],
    ['pt-BR', 'Preço de liquidação forçada', 'Preço de liquidação da ordem', 'Cobrança bruta de VPI', 'Crédito bruto de VPI'],
    ['ja-JP', '強制清算価格', '決済価格', 'VPI総請求額', 'VPI総還付額'],
    ['ko-KR', '강제 청산 가격', '정산 가격', 'VPI 총부과액', 'VPI 총환급액'],
    ['zh-CN', '强平价', '结算价格', 'VPI 扣费总额', 'VPI 返还总额'],
    ['tr-TR', 'Tasfiye fiyatı', 'Uzlaşma fiyatı', 'Brüt VPI ücreti', 'Brüt VPI iadesi'],
    ['vi-VN', 'Giá thanh lý', 'Giá quyết toán', 'Khoản thu VPI gộp', 'Khoản hoàn VPI gộp'],
    ['id-ID', 'Harga likuidasi', 'Harga penyelesaian', 'Beban VPI bruto', 'Rebat VPI bruto'],
    ['it-IT', 'Prezzo di liquidazione', 'Prezzo di regolamento', 'Addebito VPI lordo', 'Rimborso VPI lordo'],
  ] as const)('separates liquidation, settlement and costs on %s trade receipts', async (locale, liquidation, settlement, charge, rebate) => {
    const { result } = renderHook(() => useMessages(), { wrapper: report(locale, '/tx/0xabc') })
    await waitFor(() => expect(result.current.locale).toBe(locale))
    const { t, code } = result.current
    expect(t('analytics.liquidationPrice')).toBe(liquidation)
    expect(t('transaction.settlementPrice')).toBe(settlement)
    expect(code('liquidated')).not.toBe(code('settled'))
    expect(t('analytics.trade.charge')).toBe(charge)
    expect(t('analytics.trade.rebate')).toBe(rebate)
    expect(t('analytics.trade.feeWaived')).not.toBe(t('analytics.trade.chargesWaived'))
    expect(t('analytics.tradeShort.feeWaived')).not.toBe(t('analytics.tradeShort.chargesWaived'))
  })

  it.each([
    {
      locale: 'pt-BR', mark: 'Preço de marcação', directional: 'P&L direcional realizado',
      costs: /variação de preço.*exclui taxas, VPI e ajustes/,
      change: /saldo em mock USDC.*trader tem a receber.*não representa lucro adicional/,
    },
    {
      locale: 'ja-JP', mark: 'マーク価格', directional: '値動きによる実現損益',
      costs: /値動きによる実現損益.*手数料、VPI、調整額が含まれません/,
      change: /mock USDC残高.*トレーダーの未収金.*追加の利益ではありません/,
    },
    {
      locale: 'ko-KR', mark: '마크 가격', directional: '가격 변동에 따른 실현 손익',
      costs: /가격 변동에 따른 실현 손익.*수수료, VPI, 조정액이 포함되지 않습니다/,
      change: /mock USDC 잔액.*트레이더가 받을 금액.*추가 이익이 아닙니다/,
    },
    {
      locale: 'zh-CN', mark: '标记价格', directional: '价格变动产生的已实现盈亏',
      costs: /价格变动.*不含费用、VPI 和调整项/,
      change: /mock USDC 余额.*交易者应收款.*不是额外利润/,
    },
    {
      locale: 'tr-TR', mark: 'İşaret fiyatı', directional: 'Fiyat hareketinden gerçekleşen K/Z',
      costs: /Fiyat hareketinden.*ücretleri, VPI’ı ve düzeltmeleri içermez/,
      change: /mock USDC bakiyesindeki.*yatırımcı alacaklarındaki.*ek kâr değildir/,
    },
    {
      locale: 'vi-VN', mark: 'Giá đánh dấu', directional: 'Lãi/lỗ đã thực hiện do biến động giá',
      costs: /biến động giá.*không bao gồm phí, VPI và điều chỉnh/,
      change: /số dư mock USDC.*nhà giao dịch còn được nhận.*không phải lợi nhuận thêm/,
    },
    {
      locale: 'id-ID', mark: 'Harga mark', directional: 'Laba/rugi terealisasi dari pergerakan harga',
      costs: /pergerakan harga.*tidak termasuk biaya, VPI dan penyesuaian/,
      change: /saldo mock USDC.*piutang trader.*bukan laba tambahan/,
    },
    {
      locale: 'it-IT', mark: 'Mark price', directional: 'P&L realizzato sul movimento di prezzo',
      costs: /movimento di prezzo.*esclude commissioni, VPI e rettifiche/,
      change: /saldo in mock USDC.*crediti del trader.*non un profitto aggiuntivo/,
    },
  ] as const)('explains price P&L, claims and released collateral separately in $locale', async copy => {
    const { result } = renderHook(() => useMessages(), { wrapper: report(copy.locale, '/tx/0xabc') })
    await waitFor(() => expect(result.current.locale).toBe(copy.locale))
    const { t } = result.current
    expect(t('analytics.mark').trim()).toBe(copy.mark)
    expect(t('analytics.directionalRealizedPnl')).toBe(copy.directional)
    expect(t('analytics.trade.directional')).toBe(copy.directional)
    expect(t('analytics.directionalRealizedPnlExcludesFeesVpi')).toMatch(copy.costs)
    expect(t('analytics.actualAccountChangeIncludesBalanceAnd', { unitName: 'mock USDC', state: '' })).toMatch(copy.change)
  })

  it('distinguishes trade events from an open position and the Close button', async () => {
    const { result } = renderHook(() => useMessages(), { wrapper: report('de-DE', '/tx/0xabc') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { t, activity, code } = result.current
    expect(activity('Open')).toBe('Eröffnung')
    expect(code('Open')).toBe('Offen')
    expect(activity('Close')).toBe('Schließung')
    expect(t('analytics.close')).toBe('Schließen')
    expect(activity('Scale-in')).toBe('Aufstockung')
    expect(activity('Partial close')).toBe('Teilschließung')
    expect(activity('Add margin')).toBe('Marginerhöhung')
    expect(activity('Carried')).toBe('Fortgeschriebener Stand')
    expect(activity('Latest mark')).toBe('Letzter Markpreis')
    expect(activity('Market snapshot')).toBe('Marktstand')
    expect(activity('FutureFill')).toBe('FutureFill')
    expect(englishMessages.activity('Open')).toBe('Open')
    expect(englishMessages.activity('Close')).toBe('Close')
  })

  it('separates receipt precision from the economic direction of spread and VPI', async () => {
    const { container } = render(
      <>
        <ExactUsdgAmount signed value={-1n} />
        <VpiImpact vpiAssets="-1000000" frozenCloseSpreadAssets="1234567" />
        <VpiImpact vpiAssets="1" />
      </>, { wrapper: report('de-DE', '/tx/0xaaa') },
    )
    expect(await screen.findByText('Erstattung +1,00 USDG')).toHaveClass('text-positive')
    expect(screen.getByText('Spread −1,23 USDG')).toHaveAttribute('title', '−1,234567 USDG')
    expect(screen.getByText('Belastung −<0,01 USDG')).toHaveAttribute('title', '−0,000001 USDG')
    expect(container.firstElementChild).toHaveTextContent('−0,000001 USDG')
  })

  it('distinguishes loading from degraded observations, including UTC and large block numbers', async () => {
    const props = {
      tone: 'degraded' as const, statusLabel: 'Eingeschränkt', networkName: 'Arbitrum One',
      releaseVersion: 'v2.3.0', blockNumber: '9007199254740993', observedAt: '2026-03-29T00:01:00Z',
    }
    const { rerender } = render(<DataFreshnessBanner {...props} loading />, { wrapper: report('de-DE', '/oracle') })
    expect(screen.getByRole('status')).toHaveTextContent('Eingeschränkt')
    expect(document.body).not.toHaveTextContent('Arbitrum One')
    rerender(<DataFreshnessBanner {...props} />)
    expect(await screen.findByText('Block 9.007.199.254.740.993')).toBeVisible()
    expect(document.body).toHaveTextContent('29. März 2026, 00:01 UTC')
    expect(document.body).toHaveTextContent('Eingeschränkt')
  })

  it.each([
    ['de-DE', '≥50 % des Spielraums bei Schließung', 'weniger als 50 % des Spielraums'],
    ['zh-CN', '平仓会消耗 ≥50% 的余量', '消耗的余量均低于 50%'],
    ['tr-TR', 'kapanışta kalan kapasitenin ≥%50’si', 'kalan kapasitenin %50’sinden azını'],
    ['vi-VN', 'đóng vị thế dùng ≥50% dư địa', 'dùng dưới 50% dư địa'],
    ['id-ID', 'penutupan memakai ≥50% ruang tersisa', 'memakai kurang dari 50% ruang tersisa'],
    ['it-IT', 'consumo ≥50% del margine disponibile alla chiusura', 'meno del 50% del margine disponibile'],
  ] as const)('states how much headroom a close consumes in both %s risk summaries', async (locale, near, below) => {
    const { result } = renderHook(() => useLiquidity(), { wrapper: report(locale, '/liquidity') })
    await waitFor(() => expect(result.current.locale).toBe(locale))
    const { t } = result.current
    for (const count of [1, 2]) {
      for (const id of ['liquidity.nearTriggerCount', 'liquidity.additionalNearTriggers'] as const) {
        expect(t(id, { nearTriggerCount: count })).toContain(near)
      }
      expect(t('liquidity.noPositionsAtRisk', { totalOpenPositions: count })).toContain(below)
    }
  })

  it('uses the bit number in the correct mask and preserves unrecognized diagnostics', async () => {
    const { result } = renderHook(() => useLiquidity(), { wrapper: report('de-DE', '/liquidity/epochs/123') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const mask = { raw: '1', activeBits: [0, 98, 99], labels: ['backend English', 'FutureLens'] }
    expect(maskLabels(result.current, 'operationalBlocker', mask)).toEqual([
      'Auszahlungen noch nicht aktiv', 'FutureLens', '#99',
    ])
    expect(maskLabels(result.current, 'warning', mask)[0]).toBe('Keine fälligen Vorgänge')
  })

  it('translates structured failures without surfacing opaque provider text', async () => {
    const { result } = renderHook(() => useMessages(), { wrapper: report('de-DE', '/tx/0xaaa') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { error } = result.current
    const delay = retryAfterSeconds(new Response('', { headers: { 'Retry-After': '27' } }))
    expect(error(new InsightsApiError('private', 429, 'RATE_LIMITED', delay))).toContain('in 27 Sekunden')
    expect(error(new InsightsApiError('private', 429, undefined, 1))).toContain('in 1 Sekunde')
    expect(error(new InsightsApiError('private', 403))).toContain('Konto')
    expect(error(new Error('private'))).not.toContain('private')
    expect(retryAfterSeconds(new Response('', { headers: { 'Retry-After': '1.5' } }))).toBeNull()

    const contractError = 'CfdOrderPolicyEvaluator__SlippageToleranceTooTight'
    const { rerender } = render(
      <RevertReasonSummary contractError={contractError} revertMessage="private" revertSelector="0x12345678" />,
      { wrapper: report('de-DE', '/tx/0xaaa') },
    )
    expect(await screen.findByText(/Die maximale Slippage/)).toBeVisible()
    expect(screen.getByText(contractError)).toBeVisible()
    expect(screen.getByText('0x12345678')).toBeVisible()
    rerender(<RevertReasonSummary contractError="FutureError" revertMessage="private" />)
    expect(screen.getByText(/Prüfe den Vertragsfehler/)).toBeVisible()
    expect(document.body).not.toHaveTextContent('private')
  })

  it('uses the frozen position in both translated styles and keeps the English publisher profile', async () => {
    const detail = examplePosition()
    const data = lifecycleCard(detail)!
    const original = structuredClone(data)
    const exports = CARD_STYLES.map(style => cardSvg(data, '', style))
    const { result } = renderHook(() => useSharing(), { wrapper: report('de-DE', '/wallets/address/positions/12') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const description = cardText(data, result.current)
    expect(description).toContain('Richtungs-GuV +115,00 USDG')
    expect(description).toContain('+23,00 % auf die maximale Margin')
    expect(description).toContain('Vor Gebühren, VPI und Abrechnungsanpassungen')
    expect(description).toContain('@macro_fox')
    for (const style of CARD_STYLES) {
      const svg = cardSvg(data, '', style, null, result.current)
      expect(svg).toContain('>+115,00 USDG</text>')
      expect(svg).toContain('>Richtungs-GuV</text>')
      expect(svg).toContain('>+23,00 % auf die maximale Margin</text>')
      expect(svg).toContain('>Vor Gebühren, VPI und Abrechnungsanpassungen</text>')
    }
    expect(data).toEqual(original)
    expect(cardText(data)).toContain('+115.00 USDG')
    expect(CARD_STYLES.map(style => cardSvg(data, '', style))).toEqual(exports)
  })
})
