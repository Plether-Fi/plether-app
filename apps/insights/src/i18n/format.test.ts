import { createIntl } from 'react-intl'
import { describe, expect, it } from 'vitest'
import * as legacy from '../utils/format'
import { formatReturn } from '../divisions/engine'
import { createFormatters } from './format'
import enMessages from './formats/en.json'
import deMessages from './formats/de-DE.json'
import esMessages from './formats/es-ES.json'
import frMessages from './formats/fr-FR.json'
import ptMessages from './formats/pt-BR.json'
import jaMessages from './formats/ja-JP.json'
import koMessages from './formats/ko-KR.json'
import zhMessages from './formats/zh-CN.json'
import trMessages from './formats/tr-TR.json'
import viMessages from './formats/vi-VN.json'
import idMessages from './formats/id-ID.json'
import itMessages from './formats/it-IT.json'

const messages = {
  en: enMessages, 'de-DE': deMessages, 'es-ES': esMessages, 'fr-FR': frMessages,
  'pt-BR': ptMessages, 'ja-JP': jaMessages, 'ko-KR': koMessages,
  'zh-CN': zhMessages, 'tr-TR': trMessages, 'vi-VN': viMessages, 'id-ID': idMessages, 'it-IT': itMessages,
}
function formatters(locale: keyof typeof messages) {
  const intl = createIntl({ locale, messages: messages[locale] })
  return createFormatters(locale, (id, values) => intl.formatMessage({ id }, values))
}

const en = formatters('en')
const de = formatters('de-DE')

describe('locale-bound financial display', () => {
  it('preserves the published English formats, including rounding just below compact thresholds', () => {
    for (const raw of [null, 'bad', '0', '-1', '5000', '-9999', '999999999', '1000000000', '-3500000000', '1200000000000']) {
      expect(en.formatAssets(raw)).toBe(legacy.formatAssets(raw))
      expect(en.formatSignedAssets(raw)).toBe(legacy.formatSignedAssets(raw))
      expect(en.formatCompactAssets(raw)).toBe(legacy.formatCompactAssets(raw))
      expect(en.formatSignedCompactAssets(raw)).toBe(legacy.formatSignedCompactAssets(raw))
    }
  })

  it('keeps six-decimal units exact even when the whole exceeds safe integer precision', () => {
    const raw = '9007199254740993015000'
    expect(en.formatAssets(raw)).toBe('9,007,199,254,740,993.02 USDG')
    expect(de.formatSignedAssets(raw, 'mock USDC')).toBe('+9.007.199.254.740.993,02 mock USDC')
    expect(de.formatSignedAssets('-1')).toBe('-0,000001 USDG')
    expect(de.formatSignedCompactAssets('50')).toBe('+0,00005 USDG')
    expect(de.formatSignedAssets('0')).toBe('0,00 USDG')
    expect(de.formatSignedAssets(undefined)).toBe('—')
    expect(de.formatSignedAssets('0,5')).toBe('—')
    expect(de.formatCompactAssets('999999999')).toBe('1.000,00 USDG')
    expect(de.formatSignedCompactAssets('1250000000')).toBe('+1,25 Tsd. USDG')
    expect(de.formatCompactAssets('-1200000000000')).toBe('-1,20 Mio. USDG')
    expect(de.formatCompactAssets('3450000000000000')).toBe('3,45 Mrd. USDG')
  })

  it.each([
    ['es-ES', '+9.007.199.254.740.993,02 USDG', '3,45 mil M USDG', '-0,000001 USDG', '-0,25 %'],
    ['fr-FR', '+9 007 199 254 740 993,02 USDG', '3,45 Md USDG', '-0,000001 USDG', '-0,25 %'],
    ['pt-BR', '+9.007.199.254.740.993,02 USDG', '3,45 bi USDG', '-0,000001 USDG', '-0,25%'],
    ['ja-JP', '+9,007,199,254,740,993.02 USDG', '3.45B USDG', '-0.000001 USDG', '-0.25%'],
    ['ko-KR', '+9,007,199,254,740,993.02 USDG', '3.45B USDG', '-0.000001 USDG', '-0.25%'],
    ['zh-CN', '+9,007,199,254,740,993.02 USDG', '3.45B USDG', '-0.000001 USDG', '-0.25%'],
    ['tr-TR', '+9.007.199.254.740.993,02 USDG', '3,45 mr USDG', '-0,000001 USDG', '-%0,25'],
    ['vi-VN', '+9.007.199.254.740.993,02 USDG', '3,45 tỷ USDG', '-0,000001 USDG', '-0,25%'],
    ['id-ID', '+9.007.199.254.740.993,02 USDG', '3,45 miliar USDG', '-0,000001 USDG', '-0,25%'],
    ['it-IT', '+9.007.199.254.740.993,02 USDG', '3,45 mld USDG', '-0,000001 USDG', '-0,25%'],
  ] as const)('retains exact amounts, compact billion units and signs in %s', (locale, amount, billions, tiny, roi) => {
    const fmt = formatters(locale)
    expect(fmt.formatSignedAssets('9007199254740993015000')).toBe(amount)
    expect(fmt.formatCompactAssets('3450000000000000')).toBe(billions)
    expect(fmt.formatSignedAssets('-1')).toBe(tiny)
    expect(fmt.formatRoi(-25)).toBe(roi)
    expect(fmt.formatReturn('1', '0')).toBe('—')
  })

  it('formats the inverse raw mark and keeps already normalized prices intact', () => {
    expect(en.formatPrice('94743619')).toBe('1.05256')
    expect(de.formatPrice('94743619')).toBe('1,05256')
    expect(de.formatPrice('100000000')).toBe('1,0000')
    expect(de.formatPrice('1.05256')).toBe('1,05256')
    expect(de.formatPrice(null)).toBe('—')
  })

  it('distinguishes percent points, basis points and unrounded weekly P&L ratios', () => {
    expect(en.formatRoi(100)).toBe('+1.00%')
    expect(de.formatRoi(100)).toBe('+1,00 %')
    expect(de.formatRoi(-25)).toBe('-0,25 %')
    expect(de.formatRoi(null)).toBe('—')
    expect(de.percent(50, 1)).toBe('50,0 %')
    expect(de.percent(50, 0, true)).toBe('+50 %')
    expect(de.percent(0, 1, true)).toBe('0,0 %')
    expect(en.formatReturn('1', '6')).toBe(formatReturn('1', '6'))
    expect(de.formatReturn('900719925474099301', '10000')).toBe('+9007199254740993,01 %')
    expect(de.formatReturn('-1', '20000')).toBe('-0,01 %')
    expect(de.formatReturn('1', '0')).toBe('—')
  })
})

describe('observations and freshness', () => {
  const iso = '2026-03-29T01:15:00+02:00'
  const timestamp = Date.parse(iso)

  it('keeps UTC by default even when the observation is from a different day', () => {
    expect(en.formatUtc(iso)).toBe(legacy.formatUtc(iso))
    expect(de.formatUtc(iso)).toMatch(/28\. März 2026.*23:15 UTC/)
    expect(de.date(new Date(timestamp), { day: 'numeric' })).toBe('28')
    expect(de.date(new Date(timestamp), { day: 'numeric', timeZone: 'Asia/Tokyo' })).toBe('29')
    expect(de.formatUtc(null)).toBe('Nicht verfügbar')
    expect(de.formatUtc('bad')).toBe('Nicht verfügbar')
  })

  it.each([
    ['pt-BR', '28 de mar. de 2026', 'há 2 dias'],
    ['ja-JP', '2026年3月28日', '2日前'],
    ['ko-KR', '2026년 3월 28일', '2일 전'],
    ['zh-CN', '2026年3月28日', '2天前'],
    ['tr-TR', '28 Mar 2026', '2 gün önce'],
    ['vi-VN', '28 thg 3, 2026', '2 ngày trước'],
    ['id-ID', '28 Mar 2026', '2 hari lalu'],
    ['it-IT', '28 mar 2026', '2 giorni fa'],
  ] as const)('uses the UTC date and a 24-hour clock in %s', (locale, date, relative) => {
    const fmt = formatters(locale)
    expect(fmt.formatUtc(iso)).toContain(date)
    const separator = locale === 'id-ID' ? '.' : ':'
    const time = '23' + separator + '15'
    // CLDR can place UTC before the clock, or spell out Korean units with seconds.
    expect(fmt.formatUtc(iso)).toContain(locale === 'zh-CN' ? 'UTC ' + time : time + ' UTC')
    const withSeconds = fmt.formatUtcWithSeconds(iso)
    expect(withSeconds).toContain('UTC')
    if (locale === 'ko-KR') expect(withSeconds).toMatch(/23(?::15:00|시 15분 0초) UTC$/)
    else expect(withSeconds).toContain(time + separator + '00')
    expect(fmt.formatTimeSecondsUtc('2026-03-29T00:01:02Z')).toBe(['00', '01', '02'].join(separator))
    expect(fmt.formatTimeAgo(iso, timestamp + 172_800_000)).toBe(relative)
  })

  it('keeps calendar-only release dates stable at a change of daylight saving time', () => {
    expect(en.calendarDay('2026-03-29')).toBe('2026-03-29')
    expect(de.calendarDay('2026-03-29')).toBe('29. März 2026')
    expect(de.calendarDay('2026-02-29')).toBe('2026-02-29')
  })

  it('keeps thresholds stable and localizes the complete relative time', () => {
    for (const seconds of [-1, 4, 5, 59, 60, 3599, 3600, 86400, 2592000]) {
      const now = timestamp + seconds * 1000
      expect(en.formatTimeAgo(iso, now)).toBe(legacy.formatTimeAgo(iso, now))
    }
    expect(de.formatTimeAgo(iso, timestamp + 86_400_000)).toBe('vor 1 Tag')
    expect(de.formatTimeAgo(iso, timestamp + 172_800_000)).toBe('vor 2 Tagen')
    expect(de.formatTimeAgo('bad')).toBe('—')
  })
})
