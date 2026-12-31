import { fireEvent, render, screen } from '@testing-library/react'
import { afterEach, describe, expect, it, vi } from 'vitest'
import archive from '../../public/hedge-data/ecb.json'
import { referenceMarket } from '../hedge/basket'
import { sandboxFormatters } from '../hedge/format'
import { formatInput, parseAmount, parseInput } from '../hedge/input'
import { preferencesKey } from '../hedge/preferences'
import { customerCount, quote } from '../hedge/revenueForm'
import { FxSandbox, FxSandboxExperience } from '../pages/FxSandboxPage'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { createPresentation } from '.'

const markets = archive.map(referenceMarket)
const button = (name: string) => screen.getByRole('button', { name })
const change = (field: HTMLElement, value: string) => fireEvent.change(field, { target: { value } })

afterEach(() => {
  vi.restoreAllMocks()
})

function recordDownloads() {
  const create = vi.spyOn(URL, 'createObjectURL').mockReturnValue('blob:local-export')
  const names: string[] = []
  vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(function (this: HTMLAnchorElement) {
    names.push(this.download)
  })
  return async (label: string) => {
    fireEvent.click(button(label))
    const blob = create.mock.calls[names.length - 1][0] as Blob
    return { name: names.at(-1), bytes: new Uint8Array(await blob.arrayBuffer()) }
  }
}

describe('FX Sandbox numeric input', () => {
  it('accepts localized groups and digits, preserves cents and keeps the model in ASCII', () => {
    expect(parseAmount('1,234.50')).toBe(1_234_500_000n)
    expect(parseAmount('1.234,50', 'de-DE')).toBe(1_234_500_000n)
    expect(parseAmount('١٬٢٣٤٫٥٠', 'ar-EG')).toBe(1_234_500_000n)
    expect(parseAmount('999.999.999.999,99', 'de-DE')).toBe(999_999_999_999_990_000n)
    expect(parseInput('1.234,50', 'amount', 'de-DE')).toBe('1234.50')
    expect(formatInput('1234.50', 'de-DE')).toBe('1.234,50')
    expect(formatInput('1234.50', 'ar-EG')).toBe('١٬٢٣٤٫٥٠')
    const fmt = sandboxFormatters(createPresentation('de-DE', {}))
    expect(fmt.usd(999_999_999_999_990_000n)).toBe('999.999.999.999,99\u00a0$')
    expect(fmt.euro(1n)).toBe('<0,01\u00a0€')
  })

  it('round-trips localized inputs without changing precision or accepting misplaced separators', () => {
    for (const [locale, amount] of [
      ['es-ES', '1.234,50'], ['fr-FR', '1\u202f234,50'], ['pt-BR', '1.234,50'],
      ['tr-TR', '1.234,50'], ['vi-VN', '1.234,50'], ['id-ID', '1.234,50'], ['it-IT', '1.234,50'],
    ]) {
      expect(formatInput('1234.50', locale)).toBe(amount)
      expect(parseAmount(amount, locale)).toBe(1_234_500_000n)
      expect(parseInput('−1,25', 'percent', locale)).toBe('-1.25')
      expect(quote('1,135000', locale)).toBe(quote('1.135'))
      expect(parseAmount('1,234.50', locale)).toBeNull()
      expect(parseAmount('12 34,50', locale)).toBeNull()
    }
    for (const locale of ['ja-JP', 'ko-KR', 'zh-CN']) {
      expect(formatInput('1234.50', locale)).toBe('1,234.50')
      expect(parseAmount('1,234.50', locale)).toBe(1_234_500_000n)
      expect(parseInput('−1.25', 'percent', locale)).toBe('-1.25')
      expect(quote('1.135000', locale)).toBe(quote('1.135'))
      expect(parseAmount('1.234,50', locale)).toBeNull()
      expect(parseAmount('12,34.50', locale)).toBeNull()
    }
    expect(parseAmount('1 234,50', 'fr-FR')).toBe(1_234_500_000n)
    expect(parseAmount('1\u00a0234,50', 'fr-FR')).toBe(1_234_500_000n)
    expect(parseAmount('1.234,50', 'fr-FR')).toBeNull()
    expect(parseAmount('1 234,50', 'es-ES')).toBeNull()
  })

  it('keeps negative and positive signs ahead of the Turkish percent symbol and suppresses signed zero', () => {
    const fmt = sandboxFormatters(createPresentation('tr-TR', {}))
    expect(fmt.percent(1.25, 2, true)).toBe('+%1,25')
    expect(fmt.percent(-1.25, 2, true)).toBe('−%1,25')
    expect(fmt.percent(-1.25, 2)).toBe('-%1,25')
    expect(fmt.percent(-0.001, 2, true)).toBe('%0,00')
    expect(fmt.fundedPercent(0.00001)).toBe('<%0,1')
  })

  it('rejects mixed conventions, ambiguous shortcuts and excess precision before simulation', () => {
    for (const invalid of ['1,234.50', '1.23', '01.2.34', '1.234,567', '2,', '0.003', '1 234,50', '1e5']) {
      expect(parseAmount(invalid, 'de-DE')).toBeNull()
    }
    expect(customerCount('1.234', 'de-DE')).toBe(1234n)
    for (const invalid of ['1.23', '1,5', '0', '1.000.000.000']) expect(customerCount(invalid, 'de-DE')).toBeNull()
    expect(quote('1,135000', 'de-DE')).toBe(quote('1.135'))
    expect(quote('1,135')).toBeNull()
    for (const invalid of ['0,099', '1.456', '1,0000011', '10']) expect(quote(invalid, 'de-DE')).toBeNull()
    expect(parseInput('−1,25', 'percent', 'de-DE')).toBe('-1.25')
    expect(parseInput('+1,002', 'percent', 'de-DE')).toBeNull()
  })
})

describe('FX Sandbox language changes', () => {
  it('preserves an unfinished edit across blur, reformats completed pastes and keeps chart inspection and CSV bytes', async () => {
    const download = recordDownloads()
    render(
      <LocaleHarness path="/sandbox">
        <FxSandbox markets={markets} snapshot />
      </LocaleHarness>,
    )
    const field = screen.getByLabelText('USD holdings')
    fireEvent.focus(field)
    change(field, '12,345.')
    fireEvent.blur(field)
    await chooseLanguage('de-DE')
    expect(screen.getByLabelText('USD-Guthaben')).toBe(field)
    expect(field).toHaveValue('12,345.')
    expect(field).toHaveAttribute('aria-invalid', 'true')
    expect(button('CSV exportieren')).toBeDisabled()
    fireEvent.focus(field)
    change(field, '12,345.50')
    fireEvent.blur(field)
    expect(field).toHaveValue('12.345,50')
    fireEvent.focus(field)
    change(field, '123.456,70')
    fireEvent.blur(field)
    fireEvent.click(button('3 M'))
    const chart = screen.getByRole('slider', { name: 'Historischen Vergleich untersuchen' })
    fireEvent.keyDown(chart, { key: 'ArrowLeft' })
    const cursor = chart.getAttribute('aria-valuenow')
    expect(chart.getAttribute('aria-valuetext')).toContain('Monate')
    const german = await download('CSV exportieren')
    for (const [locale, label, amount, period, downloadLabel] of [
      ['es-ES', 'Fondos en USD', '123.456,70', '3 meses', 'Exportar CSV'],
      ['fr-FR', 'Avoirs en USD', '123 456,70', '3 mois', 'Exporter en CSV'],
      ['pt-BR', 'Recursos em USD', '123.456,70', '3 meses', 'Exportar CSV'],
      ['ja-JP', '米ドル保有額', '123,456.70', '3か月', 'CSV をエクスポート'],
      ['ko-KR', 'USD 보유액', '123,456.70', '3개월', 'CSV 내보내기'],
      ['zh-CN', '持有的美元', '123,456.70', '3个月', '导出 CSV'],
      ['tr-TR', 'USD varlıkları', '123.456,70', '3 ay', 'CSV dışa aktar'],
      ['vi-VN', 'Số USD nắm giữ', '123.456,70', '3 tháng', 'Xuất CSV'],
      ['id-ID', 'Kepemilikan USD', '123.456,70', '3 bulan', 'Ekspor CSV'],
      ['it-IT', 'Disponibilità in USD', '123.456,70', '3 mesi', 'Esporta CSV'],
    ] as const) {
      await chooseLanguage(locale)
      expect(screen.getByLabelText(label)).toBe(field)
      expect(field).toHaveValue(amount)
      expect(button(period)).toHaveAttribute('aria-pressed', 'true')
      expect(chart).toHaveAttribute('aria-valuenow', cursor)
      expect(await download(downloadLabel)).toEqual(german)
    }
    await chooseLanguage('en')
    expect(field).toHaveValue('123,456.70')
    expect(screen.getByRole('slider', { name: 'Inspect historical comparison' })).toHaveAttribute(
      'aria-valuenow',
      cursor,
    )
    expect(button('3M')).toHaveAttribute('aria-pressed', 'true')
    expect(await download('Export CSV')).toEqual(german)
  })

  it('starts fresh in the selected locale after a cleared amount or percentage', async () => {
    render(
      <LocaleHarness path="/sandbox?goal=revenue">
        <FxSandbox goal="revenue" markets={markets} snapshot />
      </LocaleHarness>,
    )
    const price = screen.getByLabelText('EUR/USD at entry')
    change(price, '')
    await chooseLanguage('de-DE')
    change(price, '1,135')
    expect(price).toHaveAttribute('aria-invalid', 'false')
    await chooseLanguage('en')
    expect(price).toHaveValue('1.135')

    const loss = screen.getByLabelText('Lost renewal rate in percent')
    change(loss, '')
    await chooseLanguage('de-DE')
    change(loss, '11,25')
    fireEvent.blur(loss)
    expect(loss).toHaveAttribute('aria-invalid', 'false')
    await chooseLanguage('en')
    expect(loss).toHaveValue('11.25')
  })

  it('keeps canonical quotes, customers, percentages, renewal selection and both revenue exports', async () => {
    const download = recordDownloads()
    render(
      <LocaleHarness path="/sandbox?goal=revenue">
        <FxSandbox goal="revenue" markets={markets} snapshot />
      </LocaleHarness>,
    )
    change(screen.getByLabelText('EUR/USD at entry'), '1.135')
    const percentage = screen.getByLabelText('Lost renewal rate in percent')
    fireEvent.focus(percentage)
    change(percentage, '11.')
    fireEvent.blur(percentage)
    await chooseLanguage('de-DE')
    expect(screen.getByLabelText('EUR/USD beim Einstieg')).toHaveValue('1,135')
    expect(percentage).toHaveValue('11.')
    expect(percentage).toHaveAttribute('aria-invalid', 'true')
    change(percentage, '')
    change(percentage, '100,01')
    expect(percentage).toHaveAttribute('aria-invalid', 'true')
    change(percentage, '11,4')
    fireEvent.blur(percentage)
    change(screen.getByLabelText('Kunden vor Verlängerung'), '1.234')
    change(screen.getByLabelText('EUR/USD bei Verlängerung'), '1,000001')
    const stress = await download('CSV exportieren')
    for (const [locale, customerLabel, count, priceLabel, price, loss, downloadLabel] of [
      ['es-ES', 'Clientes que deben renovar', '1.234', 'EUR/USD en la renovación', '1,000001', '11,4', 'Exportar CSV'],
      ['fr-FR', 'Clients devant renouveler', '1 234', 'EUR/USD au renouvellement', '1,000001', '11,4', 'Exporter en CSV'],
      ['pt-BR', 'Clientes em período de renovação', '1.234', 'EUR/USD na renovação', '1,000001', '11,4', 'Exportar CSV'],
      ['ja-JP', '更新対象の顧客数', '1,234', '更新時の EUR/USD', '1.000001', '11.4', 'CSV をエクスポート'],
      ['ko-KR', '갱신 대상 고객', '1,234', '갱신 시 EUR/USD', '1.000001', '11.4', 'CSV 내보내기'],
      ['zh-CN', '即将续约的客户数', '1,234', '续约时 EUR/USD', '1.000001', '11.4', '导出 CSV'],
      ['tr-TR', 'Yenileme zamanı gelen müşteriler', '1.234', 'Yenilemede EUR/USD', '1,000001', '11,4', 'CSV dışa aktar'],
      ['vi-VN', 'Số khách hàng đến kỳ gia hạn', '1.234', 'EUR/USD khi gia hạn', '1,000001', '11,4', 'Xuất CSV'],
      ['id-ID', 'Pelanggan yang akan memperpanjang', '1.234', 'EUR/USD saat perpanjangan', '1,000001', '11,4', 'Ekspor CSV'],
      ['it-IT', 'Clienti in fase di rinnovo', '1.234', 'EUR/USD al rinnovo', '1,000001', '11,4', 'Esporta CSV'],
    ] as const) {
      await chooseLanguage(locale)
      expect(screen.getByLabelText(customerLabel)).toHaveValue(count)
      expect(screen.getByLabelText(priceLabel)).toHaveValue(price)
      expect(percentage).toHaveValue(loss)
      expect(await download(downloadLabel)).toEqual(stress)
    }
    await chooseLanguage('en')
    expect(screen.getByLabelText('Customers up for renewal')).toHaveValue('1,234')
    expect(screen.getByLabelText('EUR/USD at renewal')).toHaveValue('1.000001')
    expect(percentage).toHaveValue('11.4')
    expect(await download('Export CSV')).toEqual(stress)
    fireEvent.click(button('History'))
    fireEvent.click(button('Largest gap'))
    const window = screen.getByLabelText<HTMLSelectElement>('Renewal window').value
    const history = await download('Export CSV')
    for (const [locale, windowLabel, gap, downloadLabel] of [
      ['de-DE', 'Verlängerungszeitraum', 'Größte Lücke', 'CSV exportieren'],
      ['es-ES', 'Periodo de renovación', 'Mayor diferencia', 'Exportar CSV'],
      ['fr-FR', 'Période de renouvellement', 'Écart maximal', 'Exporter en CSV'],
      ['pt-BR', 'Janela de renovação', 'Maior falta de recursos', 'Exportar CSV'],
      ['ja-JP', '更新区間', '最大不足額', 'CSV をエクスポート'],
      ['ko-KR', '갱신 구간', '최대 부족액', 'CSV 내보내기'],
      ['zh-CN', '续约窗口', '最大资金缺口', '导出 CSV'],
      ['tr-TR', 'Yenileme dönemi', 'En büyük finansman açığı', 'CSV dışa aktar'],
      ['vi-VN', 'Khoảng gia hạn', 'Thiếu hụt lớn nhất', 'Xuất CSV'],
      ['id-ID', 'Periode perpanjangan', 'Kekurangan dana terbesar', 'Ekspor CSV'],
      ['it-IT', 'Intervallo di rinnovo', 'Disavanzo massimo', 'Esporta CSV'],
    ] as const) {
      await chooseLanguage(locale)
      expect(screen.getByLabelText(windowLabel)).toHaveValue(window)
      expect(button(gap)).toHaveAttribute('aria-pressed', 'true')
      expect(await download(downloadLabel)).toEqual(history)
    }
  })

  it('distinguishes contribution from its percentage and shows the keeper payment as a cost', async () => {
    render(
      <LocaleHarness path="/sandbox?goal=revenue">
        <FxSandbox goal="revenue" markets={markets} snapshot />
      </LocaleHarness>,
    )
    for (const [locale, amount, ratio, payment] of [
      ['pt-BR', 'Margem de contribuição', 'Margem (%)', 'Recompensa ao keeper na abertura'],
      ['ja-JP', '限界利益', '限界利益率', '新規建て時のキーパー報酬'],
      ['ko-KR', '공헌이익', '공헌이익률', '진입 시 키퍼 보상'],
      ['zh-CN', '边际贡献', '边际贡献率', '开仓时支付给 keeper 的奖励'],
      ['tr-TR', 'Katkı payı', 'Katkı oranı', 'Keeper’a açılışta ödenen ödül'],
      ['vi-VN', 'Số dư đảm phí', 'Tỷ lệ số dư đảm phí', 'Thưởng cho keeper khi mở vị thế'],
      ['id-ID', 'Margin kontribusi', 'Rasio kontribusi', 'Imbalan keeper saat pembukaan'],
      ['it-IT', 'Margine di contribuzione', 'Margine di contribuzione (%)', 'Ricompensa al keeper per l’apertura'],
    ] as const) {
      await chooseLanguage(locale)
      const heading = screen.getByRole('columnheader', { name: amount })
      expect(heading.nextElementSibling).toHaveTextContent(ratio)
      expect(screen.getByText(payment).nextElementSibling).toHaveTextContent(/[-−]/)
    }
  })

  it('compares rising and falling euro bills and distinguishes margin from the opening reward in German', async () => {
    const answers = { goal: 'revenue', focus: 'prices', example: 'stress' } as const
    const { container } = render(
      <LocaleHarness path="/sandbox?goal=revenue">
        <FxSandboxExperience initial={{ view: 'guided', answers }} data={{ markets, snapshot: true }} />
      </LocaleHarness>,
    )
    await chooseLanguage('de-DE')
    expect(container).toHaveTextContent('ändert sich in 30 Tagen von 100,00 € auf 103,77 €')
    fireEvent.click(button(/Schwächerer USD/))
    expect(container).toHaveTextContent('ändert sich in 30 Tagen von 100,00 € auf 96,49 €')
    expect(container).toHaveTextContent(/als Margin und zahlst bei der Eröffnung zusätzlich .* als Ausführungsprämie/)
    change(screen.getByLabelText('Wert von 1 € nach 30 Tagen'), '120')
    expect(screen.getByRole('status', { name: 'Ergebnis der Absicherung' }))
      .toHaveTextContent(/Margin nachschießen.*Auszahlung ist unbekannt/)
  })

  it('keeps bill changes neutral in either direction and separates the opening reward from margin in Vietnamese', async () => {
    const answers = { goal: 'revenue', focus: 'prices', example: 'stress' } as const
    const { container } = render(
      <LocaleHarness path="/sandbox?goal=revenue">
        <FxSandboxExperience initial={{ view: 'guided', answers }} data={{ markets, snapshot: true }} />
      </LocaleHarness>,
    )
    await chooseLanguage('vi-VN')
    expect(container).toHaveTextContent('thay đổi từ 100,00 € thành 103,77 €')
    fireEvent.click(button(/USD yếu đi/))
    expect(container).toHaveTextContent('thay đổi từ 100,00 € thành 96,49 €')
    expect(container).toHaveTextContent(/tiền ký quỹ và trả riêng .* tiền thưởng cho keeper khi mở vị thế/)
    change(screen.getByLabelText('Giá trị của 1 € sau 30 ngày'), '120')
    expect(screen.getByRole('status', { name: 'Kết quả phòng hộ' }))
      .toHaveTextContent(/bổ sung ký quỹ.*Chưa rõ số tiền chi trả cuối cùng/)
  })

  it('retains the guided exercise, slider and saved answers while translating the result', async () => {
    const answers = { goal: 'expenses', focus: 'EUR', example: 'stress' } as const
    render(
      <LocaleHarness path="/sandbox">
        <FxSandboxExperience initial={{ view: 'guided', answers }} data={{ markets, snapshot: true }} />
      </LocaleHarness>,
    )
    change(screen.getByLabelText('Dollar cost of EUR'), '700')
    const saved = localStorage.getItem(preferencesKey)
    await chooseLanguage('de-DE')
    expect(screen.getByLabelText('Dollarkosten für EUR')).toHaveValue('700')
    expect(screen.getByRole('status', { name: 'Ergebnis der Absicherung' })).toBeVisible()
    expect(localStorage.getItem(preferencesKey)).toBe(saved)
  })
})
