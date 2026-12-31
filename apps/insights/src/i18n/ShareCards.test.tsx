import { readFileSync } from 'node:fs'
import { join } from 'node:path'
import { fireEvent, render, renderHook, screen, within } from '@testing-library/react'
import type { ReactNode } from 'react'
import { describe, expect, it } from 'vitest'
import { ShareCardModal } from '../components/ShareCardModal'
import { macroShareOptions } from '../macro/shareStories'
import type { MacroEventSnapshot, MacroManifest } from '../macro/types'
import { buildMacroEventViewModel } from '../macro/viewModel'
import { returnOnlyCard } from '../share/receipts'
import type { CardLanguage } from '../share/render'
import { CARD_STYLES } from '../share/style'
import type { PositionShareCardData, ShareCardData, TradeShareCardData } from '../share/types'
import { buildShareCardSvg, cardText, shareCardCopy, shareCardFilename, shareCardUrl } from '../utils/shareCard'
import { createPresentation, LocaleContext } from '.'
import { loadCatalog } from './catalog'
import type { Translation } from './locales'
import { useMessages as useMacro } from './macro'
import { useMessages } from './sharing'
import translations from './translations.json'

const networkName = 'Arbitrum Sepolia'
const observedAt = '2026-09-30T23:59:49Z'
const account = '0x' + 'a'.repeat(40)
const position: PositionShareCardData = {
  kind: 'position', account, traderLabel: '@alice_fx', positionId: 'pos:12', networkName, observedAt,
  side: 'short', marginAssets: '500000000', unrealizedPnlAssets: '-1', liquidatable: true, market: 'PLXY-PERP',
}
const origin = 'https://insights.example'

async function context(locale: Translation) {
  const presentation = createPresentation(locale, await loadCatalog(locale, 'macro'))
  return function Wrapper({ children }: { children: ReactNode }) {
    return <LocaleContext.Provider value={{ ...presentation, preference: locale, failed: null, selectLocale: () => Promise.resolve() }}>
      {children}
    </LocaleContext.Provider>
  }
}

const manifest = JSON.parse(readFileSync('public/macro/current.json', 'utf8')) as MacroManifest
function release(slug: string, id: string) {
  const { assetPath } = manifest.events.find(event => event.slug === slug)!
  const snapshot = JSON.parse(readFileSync(join('public', assetPath), 'utf8')) as MacroEventSnapshot
  const vm = buildMacroEventViewModel({ snapshot, nowMs: Date.parse(snapshot.asOf) })
  return macroShareOptions(vm, snapshot, networkName, origin).find(card => card.id === id)!.data
}

const joint = release('pce-2026-12-23', 'joint')
const noReaction = release('gdp-2026-02-20', 'joint')
const pceMove = release('pce-2026-12-23', '15m')
const gdpMove = release('gdp-2026-12-23', '60m')
const print = release('nfp-2026-12-04', 'print')
const history = release('ppi-2027-01-14', 'history')
const reversal = release('cpi-2026-08-12', 'reversal')
const policy = release('fomc-2026-12-09', 'reversal')
const move = release('ppi-2026-10-15', 'move')
const schedule = release('boj-2027-01-22', 'schedule')
const breadth = release('nfp-2026-12-04', 'breadth')
const session = release('boj-2026-12-18', 'session')
const recap = release('boj-2026-12-18', '15m')

describe('Share cards', () => {
  it.each(Object.keys(translations) as Translation[])('renders the same values and units in both %s styles', async locale => {
    const { result } = renderHook(() => ({ ...useMessages(), macro: useMacro() }), { wrapper: await context(locale) })
    const i18n = result.current
    const { fmt, t, macro } = i18n
    function check(data: ShareCardData, ...expected: string[]) {
      const original = structuredClone(data)
      const text = cardText(data, i18n)
      const images = CARD_STYLES.map(style => {
        const svg = buildShareCardSvg(data, { style, i18n }).replace(/<style>.*?<\/style>/s, '')
        expect(svg).toContain(`lang="${locale}"`)
        expect(svg).not.toMatch(/NaN|undefined|Infinity|\{\w+\}/)
        const doc = new DOMParser().parseFromString(svg, 'image/svg+xml')
        expect(doc.querySelector('title')?.textContent).toBe(text)
        expect(doc.querySelector('parsererror')).toBeNull()
        return Array.from(doc.querySelectorAll('text'), el => el.textContent)
      })
      expect(images[0]).toEqual(images[1])
      for (const value of expected) expect(images[0]).toContain(value)
      expect(data).toEqual(original)
      return images[0]
    }

    check(position, '−' + fmt.decimal(.000001, 6) + ' USDG', t('sharing.liquidatable'), t('sharing.beforeCosts'))
    const fill: TradeShareCardData = {
      kind: 'trade', account, traderLabel: '@alice_fx', networkName, assetSymbol: 'mock USDC', occurredAt: observedAt,
      action: 'Closed', side: 'long', market: 'PLXY-PERP', notionalAssets: '50000000000', realizedPnlAssets: '115000000',
    }
    const amount = fmt.formatCompactAssets(fill.notionalAssets, fill.assetSymbol)
    const returnValue = fmt.positionReturn(.23)
    check(fill, fmt.formatSignedAssets('115000000', 'mock USDC'), t('sharing.returnExecuted', { returnValue }),
      t('sharing.executedNotional', { amount }))
    const fillText = cardText(fill, i18n)
    expect(fillText).toContain(t('sharing.card.returnOnExecuted', { returnValue, amount }))
    expect(fillText).toContain(networkName)
    expect(fillText).not.toContain('USDG')
    check({ ...fill, notionalAssets: null }, t('sharing.card.notionalUnavailable'))
    const anonymous = returnOnlyCard(position)!
    const privateLabels = check(anonymous, '−<' + fmt.percent(.001, 3), 'Sepolia', t('sharing.card.onMargin'))
    expect(privateLabels.join(' ')).not.toMatch(/UTC|alice|USDG|0x|plether\.com/)
    expect(shareCardUrl(anonymous, origin)).toBeNull()
    const frozen: ShareCardData = {
      kind: 'oracle_price', view: 'health', networkName, market: 'PLXY', basketPrice: null, observedAt,
      statusCode: 'stale', frozen: true, statusTone: 'negative', regime: 'Stale · Frozen',
    }
    check(frozen, t('sharing.staleFrozen'), t('sharing.card.admissionUnavailable'), t('sharing.card.publishUnavailable'))
    const observed = cardText(frozen, i18n)
    expect(observed).toContain(networkName)
    expect(observed).not.toContain(t('sharing.card.observed', { time: 'Sepolia' }))
    expect(cardText({ ...frozen, observedAt: '' }, i18n)).toMatch(/Arbitrum Sepolia$/)
    check({
      kind: 'liquidity_efficiency', view: 'utilization', networkName, observedAt,
      currentLongOiAssets: '1', currentShortOiAssets: '99999', poolTvlAssets: '0',
    }, i18n.code('Long') + ' <' + fmt.percent(.1, 1), i18n.code('Short') + ' >' + fmt.percent(99.9, 1), t('sharing.card.noDeposits'))
    check({
      kind: 'trading_summary', networkName, window: '7d', periodLabel: '7d notional volume',
      headlineMetricAssets: '1357890000000', observedAt,
    }, t('sharing.card.volume', { window: i18n.window('7d') }), fmt.formatCompactAssets('1357890000000'))

    const pce = macro.scaled(1, 'pce')!
    const gdp = macro.scaled(43, 'gdp')!
    const pceLabel = macro.t('macro.bea.pceLabel', { date: macro.period('2026-11', 'short') })
    const gdpLabel = macro.t('macro.bea.gdpLabel', { date: macro.period('2026-Q3') })
    check(joint, pce, gdp, pceLabel, gdpLabel, macro.t('macro.bea.jointAvailable'))
    check(noReaction, macro.t('macro.bea.jointUnavailable'))
    check(pceMove, pce, pceLabel, macro.t('macro.bea.sharedTitle'))
    check(gdpMove, gdp, gdpLabel, macro.t('macro.bea.sharedTitle'))
    for (const card of [joint, pceMove, gdpMove]) {
      const summary = cardText(card, i18n)
      expect(summary).toContain(pceLabel + ' ' + pce)
      expect(summary).toContain(gdpLabel + ' ' + gdp)
      expect(summary).not.toContain(macro.t('macro.forecast'))
    }
    check(print, macro.t('macro.forecast'), macro.t('macro.firstPrint'), macro.scaled(90, 'nfp')!, macro.scaled(-6, 'nfp')!)
    check(move, macro.scaled(8, 'ppi', { asDelta: true, signed: false })!, macro.t('macro.scenario.positive'))
    for (const pattern of ['inflation', 'payrolls', 'inline', 'sessions'] as const) {
      expect(macro.t(`macro.card.history.${pattern}`)).toMatch(/^[^\n]+\n[^\n]+$/)
    }
    check(history, macro.t('macro.card.count', { matched: 4, total: 8 }), macro.t('macro.card.overlaps', { count: 1 }),
      ...macro.t('macro.card.history.inflation').split('\n'))
    expect(cardText(history, i18n)).not.toContain('\n')
    check(reversal, macro.t('macro.card.currencies'), macro.t('macro.card.count', { matched: 0, total: 6 }))
    check(policy, fmt.positionReturn(.42), fmt.positionReturn(-.07))
    check(schedule, macro.t('macro.card.tokyo'), '02:30–04:30', '06:30')
    check(breadth, macro.t('macro.card.fell', { count: 6 }), 'EUR', 'GBP', 'JPY')
    check(session, macro.t('macro.card.plxyTokyo'), macro.t('macro.card.presser'))
    check(recap, macro.t('macro.card.return', { minutes: 15 }), fmt.positionReturn(.01116))
  })

  it('keeps the full accessible description and shortens long posts at whole fields', async () => {
    const wrapper = await context('vi-VN')
    const { result } = renderHook(() => useMessages('mock USDC'), { wrapper })
    const i18n = result.current
    const { t, fmt } = i18n
    const data: ShareCardData = {
      kind: 'position_lifecycle', account, traderLabel: '@user_1234_567891234_abcde_567891', market: 'PLXY-PERP',
      networkName, observedAt, assetSymbol: 'mock USDC', positionId: 'pos:12', status: 'open', side: 'long',
      liquidatable: true, netPnlAssets: '-143892213', roiBps: -2878, maxLeverageLabel: '20×',
      durationSeconds: 1446000, durationLabel: '16d 17h',
    }
    const { description, caption } = shareCardCopy(data, i18n)
    expect(description).toBe(cardText(data, i18n))
    expect(description).toContain(data.traderLabel)
    expect(caption).not.toContain(data.traderLabel)
    expect(caption.length + 24).toBeLessThan(280)
    expect(caption).toContain(t('sharing.liquidatable'))
    expect(caption).toContain(t('sharing.beforeCosts'))
    expect(caption).toContain(t('sharing.returnPeak', { returnValue: fmt.positionReturn(-28.78) }))
    expect(caption).toContain('−143,89 mock USDC')
    expect(caption).toContain('Sepolia')
    expect(caption).toContain('23:59 UTC')
  })

  it('updates the visible artwork, alt and X text together without changing the observation or URL', async () => {
    const cards = [
      { data: position, label: 'Open position', id: 'position' },
      { data: returnOnlyCard(position)!, label: 'Return only', id: 'private' },
    ]
    const wrapper = await context('de-DE')
    const { result } = renderHook(() => useMessages(), { wrapper })
    const i18n: CardLanguage = result.current
    const { t } = i18n
    render(<ShareCardModal cards={cards} shareOrigin={origin} defaultOpen />, { wrapper })
    const dialog = within(await screen.findByRole('dialog'))
    fireEvent.click(dialog.getByRole('button', { name: t('sharing.plum') }))
    const image = dialog.getByRole('img')
    const text = cardText(position, i18n)
    expect(image).toHaveAttribute('lang', 'de-DE')
    expect(image).toHaveAttribute('alt', text)
    expect(decodeURIComponent(image.getAttribute('src')!)).toContain(buildShareCardSvg(position, { style: 'plum', i18n }))
    const post = new URL(dialog.getByRole('link', { name: t('sharing.postLinkOnX') }).getAttribute('href')!)
    expect(post.searchParams.get('text')).toBe(text)
    expect(post.searchParams.get('url')).toBe(shareCardUrl(position, origin, 'plum'))
    expect(shareCardFilename(position, 'plum')).toMatch(/-plum\.png$/)
    expect(dialog.getByText(t('sharing.card.linkPreview'))).toBeVisible()
    fireEvent.click(dialog.getByRole('tab', { name: t('sharing.private') }))
    expect(dialog.queryByRole('link')).toBeNull()
    expect(dialog.queryByText(t('sharing.card.linkPreview'))).toBeNull()
    expect(image.getAttribute('alt')).not.toContain('alice')
  })
})
