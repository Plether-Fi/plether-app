import { renderHook, waitFor } from '@testing-library/react'
import type { ReactNode } from 'react'
import { MemoryRouter } from 'react-router-dom'
import { describe, expect, it } from 'vitest'
import { publishWeek } from '../divisions/engine'
import { manualFeeShareApprovals } from '../feeShareApprovals'
import { liveDivision, publishedDivision } from '../share/divisions'
import { cardSvg, cardText } from '../share/render'
import { CARD_STYLES } from '../share/style'
import { account, input } from '../test/divisions'
import { eligibilityPresentation, eligibilityReason } from '../utils/eligibility'
import { shareCardUrl } from '../utils/shareCard'
import { enabledLocales, isTranslation, type Translation } from './locales'
import methodology from './methodology/en.json'
import { LocaleProvider } from './LocaleProvider'
import { useMessages as useArchive } from './archive'
import { loadCatalog, routeCatalog } from './catalog'
import { useMessages as useSharing } from './sharing'
import { cardLabel } from './sharing/presentation'

function localized(path: string, locale: Translation = 'de-DE') {
  return function Wrapper({ children }: { children: ReactNode }) {
    return (
      <MemoryRouter initialEntries={[path]}>
        <LocaleProvider initial={locale}>{children}</LocaleProvider>
      </MemoryRouter>
    )
  }
}

describe('Divisions and identity catalogs', () => {
  it.each([
    ['/divisions', ['divisions', 'results']],
    ['/divisions/wallets/0xabc', ['divisionWallet', 'results', 'sharing', 'analytics']],
    ['/methodology', ['methodology', 'results']],
    ['/register', ['registration']],
    ['/referrals', ['referrals', 'results', 'analytics']],
    ['/archive/september-2026', ['archive', 'analytics']],
    ['/archive/september-2026/methodology', ['archiveRules']],
    ['/competitions/testnet-trading-2026-09/wallets/0xabc', ['archive', 'analytics']],
  ] as const)('loads only the domains needed at %s', async (path, domains) => {
    const messages = await loadCatalog('de-DE', routeCatalog(path))
    expect(new Set(Object.keys(messages).map(key => key.split('.')[0]))).toEqual(
      new Set(['shared', 'shell', 'formats', ...domains]),
    )
  })

  it.each(['en', ...enabledLocales.filter(isTranslation)] as const)(
    'describes mainnet-only trading and keeps prior Sepolia results historical in %s',
    async locale => {
      const copy = locale === 'en' ? methodology : await loadCatalog(locale, routeCatalog('/methodology'))
      expect(copy['methodology.intro']).toContain('Arbitrum One')
      expect(copy['methodology.returns.basis']).toContain('USDG')
      expect(copy['methodology.returns.included']).toContain('USDG')
      expect(copy['methodology.schedule.launch']).toContain('Sepolia')
      expect(copy['methodology.schedule.launch']).toMatch(/13.*2026|2026.*13/)
      expect([copy['methodology.returns.basis'], copy['methodology.returns.included']].join(' ')).not.toMatch(/mock[- ]USDG|100[., ]?000 USDG|\{balance,/i)
    },
  )

  it('keeps actual VPI rebates separate from the archive score in German', async () => {
    const { result } = renderHook(() => useArchive(), { wrapper: localized('/archive/september-2026') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { t } = result.current
    expect(t('archive.netExplain', { rank: t('archive.netRank'), zero: '0,00 mock USDC' }))
      .toContain('Eine VPI-Nettoerstattung erhöht die Wertung nicht. Eine VPI-Nettobelastung senkt sie.')
    expect(t('archive.pnl.explain', { net: t('archive.pnl.net') }))
      .toContain('Eine VPI-Nettoerstattung wird herausgerechnet, eine VPI-Nettobelastung bleibt berücksichtigt.')
  })

  it.each([
    {
      locale: 'es-ES',
      score: /abono neto de VPI no aumenta la puntuación.*cargo neto de VPI la reduce/,
      manual: /Reparto de comisiones aprobado tras revisión manual/,
      scope: /solo se aplica al reparto de comisiones.*premios en efectivo.*reglas/,
      prize: 'Puede optar a premio',
    },
    {
      locale: 'fr-FR',
      score: /crédit net de VPI n’augmente pas le score.*prélèvement net de VPI le réduit/,
      manual: /Partage des frais approuvé après vérification manuelle/,
      scope: /uniquement le partage des frais.*prix en espèces.*règlement/,
      prize: 'Admissible aux prix',
    },
    {
      locale: 'pt-BR',
      score: /Créditos líquidos de VPI não aumentam a pontuação.*cobranças líquidas de VPI a reduzem/,
      manual: /Participação nas taxas aprovada após verificação manual/,
      scope: /apenas para a participação nas taxas.*prêmios em dinheiro.*regras/,
      prize: 'Elegível para prêmio',
    },
    {
      locale: 'ja-JP',
      score: /純還付額は加点されず.*純請求額は減点/,
      manual: /手動確認により手数料分配を承認/,
      scope: /手数料分配にのみ適用.*賞金の受給資格.*大会規則/,
      prize: '賞金対象',
    },
    {
      locale: 'ko-KR',
      score: /순환급액으로 점수가 오르지는 않지만.*순부과액만큼 점수가 낮아집니다/,
      manual: /수동 확인 후 수수료 배분 승인/,
      scope: /수수료 배분에만 적용.*상금 지급 자격.*대회 규정/,
      prize: '상금 지급 대상',
    },
    {
      locale: 'zh-CN',
      score: /净返还不增加得分.*VPI 净扣费则会降低得分/,
      manual: /手续费分成已通过人工核实/,
      scope: /仅适用于手续费分成.*现金奖励资格.*竞赛规则/,
      prize: '符合获奖资格',
    },
    {
      locale: 'tr-TR',
      score: /Net iadeler puanı artırmaz.*net VPI ücretleri ise düşürür/,
      manual: /Ücret payı manuel doğrulama ile onaylandı/,
      scope: /yalnızca ücret payı.*Nakit ödül uygunluğu.*kurallarına/,
      prize: 'Ödüle uygun',
    },
    {
      locale: 'vi-VN',
      score: /Khoản hoàn ròng không làm tăng điểm.*khoản thu VPI ròng làm giảm điểm/,
      manual: /Chia sẻ phí đã được phê duyệt sau khi xác minh thủ công/,
      scope: /chỉ áp dụng cho việc chia sẻ phí.*giải tiền mặt.*quy tắc/,
      prize: 'Đủ điều kiện nhận giải',
    },
    {
      locale: 'id-ID',
      score: /Rebat neto tidak menambah skor.*beban VPI neto menguranginya/,
      manual: /Bagi hasil biaya disetujui setelah verifikasi manual/,
      scope: /hanya berlaku untuk bagi hasil biaya.*hadiah tunai.*aturan/,
      prize: 'Memenuhi syarat hadiah',
    },
    {
      locale: 'it-IT',
      score: /rimborsi netti non aumentano il punteggio.*addebiti VPI netti lo riducono/,
      manual: /Quota delle commissioni approvata dopo la verifica manuale/,
      scope: /solo per la quota delle commissioni.*premi in denaro.*regolamento/,
      prize: 'Idoneo ai premi',
    },
  ] as const)('separates the VPI scoring cap, fee share and prize eligibility in $locale', async copy => {
    const { result } = renderHook(() => useArchive(), { wrapper: localized('/archive/september-2026', copy.locale) })
    await waitFor(() => expect(result.current.locale).toBe(copy.locale))
    const { t } = result.current
    expect(t('archive.netExplain', { rank: t('archive.netRank'), zero: '0,00 mock USDC' })).toMatch(copy.score)
    const { address, competitionSlug } = manualFeeShareApprovals[0]
    const row = { address, eligible: false, eligibilityStatus: 'ineligible' } as const
    expect(eligibilityPresentation(row, 'final', competitionSlug, t).label).toMatch(copy.manual)
    expect(t('archive.fees.notice')).toMatch(copy.scope)
    expect(eligibilityPresentation({ ...row, eligible: true }, 'final', 'another-competition', t).label).toBe(copy.prize)
  })

  it('distinguishes manual fee approval, prize eligibility and original organizer notes', async () => {
    const { result } = renderHook(() => useArchive(), { wrapper: localized('/archive/september-2026') })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    const { t } = result.current
    const { address, competitionSlug } = manualFeeShareApprovals[0]
    const row = { address, eligible: false, eligibilityStatus: 'ineligible' } as const
    const manual = eligibilityPresentation(row, 'final', competitionSlug, t)
    expect(manual.label).toBe('Nach manueller Prüfung berechtigt')
    expect(manual.explanation).toContain('Gebührenanteil')
    expect(eligibilityPresentation(row, 'final', 'testnet-trading-2026', t).label).toBe('Nicht berechtigt')
    expect(eligibilityReason({ code: 'active_days', activeDays: 2, minimumDays: 5 }, t)).toBe('2 von 5 aktiven Tagen')
    expect(eligibilityReason({ code: 'under_review' }, t)).toBe('Integritätsprüfung läuft')
    expect(eligibilityReason('Organizer note: group A', t)).toBe('Organizer note: group A')
  })

  it('translates the live rank from the raw score and keeps a missing score distinct from zero', async () => {
    const { address } = account()
    const { result } = renderHook(() => useSharing(), { wrapper: localized('/divisions/wallets/' + address) })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    for (const [weeklyReturnBps, value] of [[-101, '−1,01'], [0, '0,00'], [null, '—']] as const) {
      const data = liveDivision(address, {
        status: 'ready', weekStartsAt: '2026-10-11T21:00:00Z',
        standings: [{ address, discordUsername: 'JET_01', activeDays: 1, rank: 1200, weeklyReturnBps }],
      })!
      const option = { data, id: 'live', label: 'Live rank' }
      expect(cardLabel(result.current, option)).toBe('Live-Rang')
      const text = cardText(data, result.current)
      expect(text).toContain('@JET_01')
      expect(text).toContain('Vorläufig · Rang #1.200')
      expect(text).toContain(value)
      expect(text).toContain('1 aktiver Tag')
      expect(text).toContain('Woche ab 11. Okt. 2026')
    }
  })

  it('preserves a tiny published return in both translated styles without changing the public link or publisher output', async () => {
    const trader = account(1, { displayName: 'mellboi', closingEquityAssets: '100000000001' })
    const publication = publishWeek(input(0, [trader]), null)
    const data = publishedDivision(trader.address, {
      ...publication, scoringRelease: { router: '0x1', version: 'v1', assetSymbol: 'USDC' },
    })!
    const option = { data, id: 'badge', label: 'Published badge' }
    const original = structuredClone(data)
    const exports = CARD_STYLES.map(style => cardSvg(data, '', style))
    const text = cardText(data)
    const origin = 'https://insights.plether.com'
    const url = shareCardUrl(data, origin)
    expect(url).toContain('/divisions/wallets/' + trader.address + '?card=published&week=' + String(data.weekStart))
    expect(data.weeklyReturnLabel).toBe('+<0.001%')
    expect(text).toContain('+<0.001%')
    const { result } = renderHook(() => useSharing(), { wrapper: localized('/divisions/wallets/' + trader.address) })
    await waitFor(() => expect(result.current.locale).toBe('de-DE'))
    expect(cardLabel(result.current, option)).toBe('Veröffentlichtes Abzeichen')
    const description = cardText(data, result.current)
    expect(description).toContain('+<0,001 % Wochenrendite')
    expect(description).toContain('mock USDC')
    expect(description).toContain('Beendet am 16. Okt. 2026')
    for (const style of CARD_STYLES) {
      const svg = cardSvg(data, '', style, null, result.current)
      expect(svg).toContain('>+&lt;0,001 %</text>')
      expect(svg).toContain('>Wochenrendite · ')
      expect(svg).not.toContain('Ended ')
    }
    expect(data).toEqual(original)
    expect(cardText(data)).toEqual(text)
    expect(shareCardUrl(data, origin)).toEqual(url)
    expect(CARD_STYLES.map(style => cardSvg(data, '', style))).toEqual(exports)
  })
})
