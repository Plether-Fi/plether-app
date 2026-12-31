import { act, fireEvent, render, screen, within } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { analyticsAvailable, getConsent, setConsent } from '../analytics/consent'
import { LocaleProvider } from '../i18n/LocaleProvider'
import { AnalyticsConsentBanner, AnalyticsSettings } from './AnalyticsConsent'

vi.mock('../analytics/consent', () => {
  const listeners = new Set<() => void>()
  return {
    analyticsAvailable: vi.fn(),
    getConsent: vi.fn(),
    setConsent: vi.fn((choice: 'granted' | 'denied') => {
      vi.mocked(getConsent).mockReturnValue(choice)
      listeners.forEach(listener => { listener() })
    }),
    subscribeConsent(listener: () => void) {
      listeners.add(listener)
      return () => listeners.delete(listener)
    },
  }
})

function renderControls() {
  return render(<><AnalyticsConsentBanner /><AnalyticsSettings /></>)
}

describe('Insights analytics consent', () => {
  beforeEach(() => {
    vi.clearAllMocks()
    vi.mocked(analyticsAvailable).mockReturnValue(true)
    vi.mocked(getConsent).mockReturnValue('unset')
  })

  it.each([
    {
      locale: 'de-DE', name: 'Optionale Nutzungsanalyse', privacy: 'Datenschutzerklärung',
      scope: /Mit deiner Einwilligung.*Seitenaufrufe und Aktionen.*diesem Browser bis zu 90 Tage.*anonyme Kennung/,
      exclusions: /Wallet-Adressen.*Transaktions-Hashes.*Suchanfragen.*nicht/,
      decline: 'Ablehnen', allow: 'Zulassen', settings: 'Analyseeinstellungen',
      enabled: 'aktiviert', disable: 'Deaktivieren',
    },
    {
      locale: 'es-ES', name: 'Medición de uso opcional', privacy: 'Política de privacidad',
      scope: /Con tu permiso.*páginas.*acciones.*identificador anónimo en este navegador.*máximo de 90 días/,
      exclusions: /excluyen las direcciones de monederos.*hashes de transacciones.*texto de las búsquedas/,
      decline: 'Rechazar', allow: 'Permitir', settings: 'Ajustes de medición de uso',
      enabled: 'está activada', disable: 'Desactivar',
    },
    {
      locale: 'fr-FR', name: 'Mesure d’audience facultative', privacy: 'Politique de confidentialité',
      scope: /Avec votre accord.*pages consultées.*actions.*identifiant anonyme dans ce navigateur.*90 jours au maximum/,
      exclusions: /excluent les adresses de portefeuille.*hashs de transaction.*texte des recherches/,
      decline: 'Refuser', allow: 'Autoriser', settings: 'Paramètres de mesure d’audience',
      enabled: 'est activée', disable: 'Désactiver',
    },
    {
      locale: 'pt-BR', name: 'Análise de uso opcional', privacy: 'Política de privacidade',
      scope: /Com sua permissão.*PostHog.*páginas.*ações.*visitas recorrentes.*identificador anônimo neste navegador por até 90 dias/,
      exclusions: /medições não incluem endereços de carteiras.*hashes de transações.*texto das buscas/,
      decline: 'Recusar', allow: 'Permitir', settings: 'Configurações de análise',
      enabled: 'está ativada', disable: 'Desativar',
    },
    {
      locale: 'ja-JP', name: '任意の利用状況分析', privacy: 'プライバシーポリシー',
      scope: /同意いただいた場合にのみ.*PostHog.*閲覧と操作.*再訪問.*このブラウザに匿名IDを最長90日間保存/,
      exclusions: /ウォレットアドレス、トランザクションハッシュ、検索内容は計測対象外/,
      decline: '許可しない', allow: '許可する', settings: '分析設定',
      enabled: '有効です', disable: '無効にする',
    },
    {
      locale: 'ko-KR', name: '이용 통계 분석(선택)', privacy: '개인정보 처리방침',
      scope: /동의하신 경우에만.*PostHog.*페이지 조회.*사이트 내 활동.*재방문.*이 브라우저에 익명 ID를 최대 90일 동안 저장/,
      exclusions: /지갑 주소, 트랜잭션 해시, 검색어는 측정 대상에서 제외/,
      decline: '거부', allow: '허용', settings: '이용 통계 설정',
      enabled: '켜져 있습니다', disable: '끄기',
    },
    {
      locale: 'zh-CN', name: '使用情况分析（可选）', privacy: '隐私政策',
      scope: /经您允许.*PostHog.*页面浏览和操作.*此浏览器.*匿名 ID.*统计回访次数.*最长保留 90 天/,
      exclusions: /不含钱包地址、交易哈希和搜索内容/,
      decline: '拒绝', allow: '允许', settings: '分析设置', enabled: '已启用', disable: '停用',
    },
    {
      locale: 'tr-TR', name: 'İsteğe bağlı analiz', privacy: 'Gizlilik politikası',
      scope: /İzin verirseniz.*PostHog.*sayfa görüntülemelerini ve eylemleri.*bu tarayıcıda en fazla 90 gün.*anonim/,
      exclusions: /Cüzdan adreslerini, işlem hash’lerini ve arama metnini analize dahil etmeyiz/,
      decline: 'Reddet', allow: 'İzin ver', settings: 'Analiz ayarları', enabled: 'açık', disable: 'Kapat',
    },
    {
      locale: 'vi-VN', name: 'Phân tích tùy chọn', privacy: 'Chính sách quyền riêng tư',
      scope: /Nếu bạn cho phép.*PostHog.*lượt xem trang và các thao tác.*ẩn danh.*trình duyệt này tối đa 90 ngày/,
      exclusions: /không bao gồm địa chỉ ví, mã băm giao dịch hay nội dung tìm kiếm/,
      decline: 'Từ chối', allow: 'Cho phép', settings: 'Cài đặt phân tích', enabled: 'đang bật', disable: 'Tắt',
    },
    {
      locale: 'id-ID', name: 'Analitik opsional', privacy: 'Kebijakan privasi',
      scope: /Dengan izin Anda.*PostHog.*tayangan halaman dan tindakan.*ID anonim di peramban ini hingga 90 hari/,
      exclusions: /Alamat dompet, hash transaksi, dan teks pencarian tidak termasuk/,
      decline: 'Tolak', allow: 'Izinkan', settings: 'Pengaturan analitik', enabled: 'aktif di', disable: 'Nonaktifkan',
    },
    {
      locale: 'it-IT', name: 'Analisi facoltativa', privacy: 'Informativa sulla privacy',
      scope: /Con il tuo consenso.*PostHog.*visualizzazioni delle pagine e le azioni.*ID anonimo in questo browser.*massimo di 90 giorni/,
      exclusions: /Escludiamo indirizzi dei wallet, hash delle transazioni e testo delle ricerche/,
      decline: 'Rifiuta', allow: 'Consenti', settings: 'Impostazioni di analisi', enabled: 'è attiva', disable: 'Disattiva',
    },
  ] as const)('explains optional measurement and lets visitors withdraw consent in $locale', async copy => {
    render(
      <MemoryRouter>
        <LocaleProvider initial={copy.locale}>
          <AnalyticsConsentBanner />
          <AnalyticsSettings />
        </LocaleProvider>
      </MemoryRouter>,
    )
    const region = await screen.findByRole('region', { name: copy.name })
    expect(region).toHaveTextContent(copy.scope)
    expect(region).toHaveTextContent(copy.exclusions)
    expect(within(region).getByRole('link', { name: copy.privacy })).toHaveAttribute('href', expect.stringMatching(/\/privacy$/))
    expect(within(region).getByRole('button', { name: copy.decline })).toBeEnabled()
    expect(setConsent).not.toHaveBeenCalled()
    fireEvent.click(within(region).getByRole('button', { name: copy.allow }))
    expect(setConsent).toHaveBeenCalledExactlyOnceWith('granted')
    fireEvent.click(screen.getByRole('button', { name: copy.settings }))
    const dialog = screen.getByRole('dialog', { name: copy.settings })
    expect(dialog).toHaveTextContent(copy.enabled)
    expect(dialog).toHaveTextContent(copy.scope)
    expect(dialog).toHaveTextContent(copy.exclusions)
    fireEvent.click(within(dialog).getByRole('button', { name: copy.disable }))
    expect(setConsent).toHaveBeenLastCalledWith('denied')
  })

  it('omits both controls when analytics is unavailable', () => {
    vi.mocked(analyticsAvailable).mockReturnValue(false)
    expect(renderControls().container).toBeEmptyDOMElement()
  })

  it.each([['Allow', 'granted'], ['Decline', 'denied']])('offers %s without blocking navigation', (button, choice) => {
    renderControls()
    const banner = screen.getByRole('region', { name: 'Optional analytics' })
    expect(banner).toHaveTextContent('anonymous ID in this browser')
    expect(banner).toHaveTextContent('wallet addresses, transaction hashes and search text')
    expect(within(banner).getByRole('link', { name: 'Privacy policy' })).toHaveAttribute('href', expect.stringMatching(/\/privacy$/))
    expect(screen.queryByRole('dialog')).toBeNull()
    expect(setConsent).not.toHaveBeenCalled()
    fireEvent.click(within(banner).getByRole('button', { name: button }))
    expect(setConsent).toHaveBeenCalledExactlyOnceWith(choice)
    expect(banner).not.toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Analytics settings' })).toBeVisible()
  })

  it('lets visitors withdraw consent, enable it again or cancel without changing it', () => {
    vi.mocked(getConsent).mockReturnValue('granted')
    renderControls()
    expect(screen.queryByRole('region')).toBeNull()
    const trigger = screen.getByRole('button', { name: 'Analytics settings' })
    trigger.focus()
    fireEvent.click(trigger)
    const dialog = screen.getByRole('dialog', { name: 'Analytics settings' })
    expect(dialog).toHaveTextContent('on in this browser')
    fireEvent.click(within(dialog).getByRole('button', { name: 'Cancel' }))
    expect(trigger).toHaveFocus()
    expect(setConsent).not.toHaveBeenCalled()
    fireEvent.click(trigger)
    fireEvent.click(screen.getByRole('button', { name: 'Turn off' }))
    expect(setConsent).toHaveBeenLastCalledWith('denied')
    expect(trigger).toHaveFocus()
    fireEvent.click(trigger)
    expect(screen.getByRole('dialog')).toHaveTextContent('off in this browser')
    fireEvent.click(screen.getByRole('button', { name: 'Turn on' }))
    expect(setConsent).toHaveBeenLastCalledWith('granted')
    expect(screen.queryByRole('dialog')).toBeNull()
  })

  it('reacts to consent changes while the settings dialog is open', () => {
    renderControls()
    fireEvent.click(screen.getByRole('button', { name: 'Analytics settings' }))
    act(() => { setConsent('granted') })
    expect(screen.getByRole('button', { name: 'Turn off' })).toBeVisible()
    fireEvent.keyDown(document, { key: 'Escape' })
    expect(screen.queryByRole('region')).toBeNull()
    expect(setConsent).toHaveBeenCalledTimes(1)
  })
})
