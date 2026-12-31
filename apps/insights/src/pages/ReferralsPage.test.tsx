import { QueryClient, QueryClientProvider } from '@tanstack/react-query'
import { act, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { enabledLocales, isTranslation, type Translation } from '../i18n/locales'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { InsightsApiError } from '../api/client'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { resolvePerpsChain } from '../utils/chain'
import { ReferralsPage } from './ReferralsPage'

const protocolContext = vi.hoisted(() => vi.fn())
const overviewQuery = vi.hoisted(() => vi.fn())
const leaderboardQuery = vi.hoisted(() => vi.fn())
const recentQuery = vi.hoisted(() => vi.fn())
const eligibilityQuery = vi.hoisted(() => vi.fn())
const generateCodeMock = vi.hoisted(() => vi.fn())
const mockSignMessage = vi.hoisted(() => vi.fn())
const mockWallet = vi.hoisted(() => ({
  configured: true,
  ready: true,
  isSelecting: false,
  connect: vi.fn(),
  selectWallet: vi.fn(),
  wallets: [] as { address: string; label: string }[],
  error: null as string | null,
  connectedAddress: undefined as string | undefined,
  isConnected: false,
  signMessage: mockSignMessage,
}))

vi.mock('../hooks/useProtocolContext', () => ({ useProtocolContext: protocolContext }))
vi.mock('../wallet/useRegistrationWallet', () => ({
  useRegistrationWallet: () => mockWallet,
}))
vi.mock('../api/referrals', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../api/referrals')>()),
  useReferralsOverview: overviewQuery,
  useReferralsLeaderboard: leaderboardQuery,
  useRecentReferrals: recentQuery,
  useReferralEligibility: eligibilityQuery,
  generateReferralCode: generateCodeMock,
}))

const OWNER_ADDR = `0x${'1'.repeat(40)}` as `0x${string}`
const TRADING_ADDR = `0x${'2'.repeat(40)}`
const REFEREE_ADDR = `0x${'3'.repeat(40)}`

function connectEligibleOwner() {
  mockWallet.connectedAddress = OWNER_ADDR
  mockWallet.isConnected = true
  eligibilityQuery.mockReturnValue({
    data: {
      ownerAddress: OWNER_ADDR,
      tradingAccount: TRADING_ADDR,
      currentTier: 'Silver',
      eligible: true,
      requiredTier: 'Silver',
      divisionsDiscontinued: false,
      codes: [],
    },
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
}

function renderPage() {
  const qc = new QueryClient({ defaultOptions: { queries: { retry: false } } })
  return render(
    <QueryClientProvider client={qc}>
      <LocaleHarness path="/referrals">
        <ReferralsPage />
      </LocaleHarness>
    </QueryClientProvider>,
  )
}

beforeEach(() => {
  mockWallet.ready = true
  mockWallet.isSelecting = false
  mockWallet.connectedAddress = undefined
  mockWallet.isConnected = false
  mockSignMessage.mockReset().mockResolvedValue(`0x${'a'.repeat(130)}`)
  generateCodeMock.mockReset().mockResolvedValue({
    code: 'k7m4p9x2',
    source: 'self_service',
    tradingAccount: TRADING_ADDR,
    eligibleTier: 'Silver',
    eligibleWeekStart: 1796590800,
    createdAt: '2026-12-15T00:00:00Z',
    codes: [],
  })
  protocolContext.mockReturnValue({
    chainId: 42161,
    chain: resolvePerpsChain(42161),
    releaseVersion: 'v2.3.0',
    blockNumber: '123456',
    observedAt: '2026-12-15T08:00:00Z',
  })
  overviewQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      totalReferrers: 4,
      totalReferredWallets: 19,
      activeReferredTraders: 11,
      rankedReferredTraders: 5,
      silverEligibleWallets: 27,
    },
    isLoading: false,
    isError: false,
  })
  leaderboardQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      rankingMetric: 'activeReferredCount',
      items: [
        {
          rank: 1,
          tradingAccount: TRADING_ADDR,
          discordUsername: 'alice_fx',
          partnerLabel: null,
          currentTier: 'Silver',
          codes: ['k7m4p9x2'],
          hasPartnerCode: false,
          referredCount: 5,
          activeReferredCount: 4,
          rankedReferredCount: 2,
          latestReferralAt: '2026-12-15T07:00:00Z',
        },
      ],
      total: 1,
      limit: 25,
      offset: 0,
    },
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
  recentQuery.mockReturnValue({
    data: {
      divisionsDiscontinued: false,
      items: [
        {
          refereeTradingAccount: REFEREE_ADDR,
          refereeDiscordUsername: 'new_trader',
          refereeTier: null,
          refereeHasTraded: true,
          referrerTradingAccount: TRADING_ADDR,
          referrerDiscordUsername: 'alice_fx',
          referrerPartnerLabel: null,
          referrerTier: 'Silver',
          code: 'k7m4p9x2',
          assignedAt: '2026-12-15T07:00:00Z',
        },
      ],
      total: 1,
      limit: 25,
      offset: 0,
    },
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
  eligibilityQuery.mockReturnValue({
    data: undefined,
    isLoading: false,
    isError: false,
    refetch: vi.fn(),
  })
})

describe('ReferralsPage', () => {
  it('renders KPIs, active-trader leaderboard, recent connections tab, and connect CTA', () => {
    renderPage()
    expect(screen.getByText('Silver+ Affiliates & Verified Referrals')).toBeInTheDocument()
    expect(screen.getByText('Active Traders')).toBeInTheDocument()
    expect(screen.getByText('@alice_fx')).toBeInTheDocument()
    expect(screen.getByRole('button', { name: 'Connect wallet' })).toBeInTheDocument()

    fireEvent.click(screen.getByRole('tab', { name: 'Recent Connections' }))
    expect(screen.getByText('@new_trader')).toBeInTheDocument()
    expect(screen.getByText('Active Trader')).toBeInTheDocument()
  })

  it('keeps independent page offsets and formats the counts after a language change', async () => {
    const leaderboard = leaderboardQuery()
    const recent = recentQuery()
    leaderboardQuery.mockReturnValue({ ...leaderboard, data: { ...leaderboard.data, total: 1025 } })
    recentQuery.mockReturnValue({ ...recent, data: { ...recent.data, total: 26 } })
    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Next' }))
    expect(screen.getByText('Showing 26–50 of 1,025')).toBeVisible()
    await chooseLanguage('de-DE')
    expect(screen.getByText('26–50 von 1.025')).toBeVisible()
    expect(leaderboardQuery).toHaveBeenLastCalledWith({ limit: 25, offset: 25, q: '' })
    fireEvent.click(screen.getByRole('tab', { name: 'Neue Zuordnungen' }))
    expect(screen.getByText('1–25 von 26')).toBeVisible()
    fireEvent.click(screen.getByRole('button', { name: 'Weiter' }))
    expect(screen.getByText('26 von 26')).toBeVisible()
    expect(screen.getByRole('button', { name: 'Weiter' })).toBeDisabled()
    expect(recentQuery).toHaveBeenLastCalledWith({ limit: 25, offset: 25 })
    fireEvent.click(screen.getByRole('tab', { name: 'Beste Werbende' }))
    fireEvent.change(screen.getByRole('searchbox', { name: 'Werbende suchen' }), { target: { value: 'kaI' } })
    expect(leaderboardQuery).toHaveBeenLastCalledWith({ limit: 25, offset: 0, q: 'kaI' })
    expect(recentQuery).toHaveBeenLastCalledWith({ limit: 25, offset: 25 })
  })

  const prompts = {
    'de-DE': {
      action: 'Empfehlungslink erstellen',
      signature: /dauerhaften Codes.*Inhaber-Wallet.*einmalig eine Nachricht/,
      costs: /außerhalb der Blockchain.*keine Transaktion.*keine Gasgebühren/,
      validity: 'auch bei einem Divisionswechsel aktiv',
    },
    'es-ES': {
      action: 'Firmar y generar enlace de afiliado',
      signature: /código permanente.*una sola vez.*EIP-191 en inglés.*monedero titular/,
      costs: /gratuita.*fuera de la cadena.*ninguna transacción ni consume gas/,
      validity: 'activo para siempre aunque cambies de nivel',
    },
    'fr-FR': {
      action: 'Signer et créer le lien d’affiliation',
      signature: /code permanent.*une seule fois.*EIP-191 en anglais.*portefeuille propriétaire/,
      costs: /gratuite.*hors chaîne.*aucune transaction et ne consomme pas de gas/,
      validity: 'actif indéfiniment, même si vous changez de niveau',
    },
    'pt-BR': {
      action: 'Assinar e gerar link de afiliado',
      signature: /código permanente.*única vez.*EIP-191 em inglês.*carteira do titular/,
      costs: /gratuita.*fora da blockchain.*Nenhuma transação é enviada e não há cobrança de taxa de gas/,
      validity: 'ativo para sempre, mesmo que seu nível mude',
    },
    'ja-JP': {
      action: '署名してアフィリエイトリンクを作成',
      signature: /オーナーウォレット.*英語のEIP-191メッセージに1回だけ署名/,
      costs: /無料.*オフチェーン.*トランザクションは送信されず、ガス代もかかりません/,
      validity: 'ランクが変わっても無期限で有効',
    },
    'ko-KR': {
      action: '서명하고 제휴 링크 생성',
      signature: /소유자 지갑.*영어로 된 EIP-191 메시지에 한 번만 서명/,
      costs: /오프체인 서명은 무료.*트랜잭션을 전송하지 않습니다.*가스비도 들지 않습니다/,
      validity: '등급이 바뀌어도 영구적으로 유효',
    },
    'zh-CN': {
      action: '签名并生成推广链接',
      signature: /所有者钱包签署一次英文 EIP-191 消息/,
      costs: /链下签名免费.*不会发送交易.*不产生 Gas 费/,
      validity: '即使段位改变，邀请码也会永久有效',
    },
    'tr-TR': {
      action: 'İmzala ve ortaklık bağlantısı oluştur',
      signature: /işlem hesabınızı yöneten cüzdanla İngilizce EIP-191 mesajını bir kez imzalayın/,
      costs: /Zincir dışı imza ücretsizdir.*İşlem gönderilmez ve gas ücreti alınmaz/,
      validity: 'Kademeniz değişse bile kod süresiz etkin kalır',
    },
    'vi-VN': {
      action: 'Ký và tạo liên kết đối tác',
      signature: /ví chủ sở hữu ký thông điệp EIP-191 bằng tiếng Anh một lần/,
      costs: /ngoài chuỗi miễn phí.*không gửi giao dịch và không tốn phí gas/,
      validity: 'có hiệu lực vĩnh viễn dù sau này bạn đổi hạng',
    },
    'id-ID': {
      action: 'Tanda tangani dan buat tautan afiliasi',
      signature: /pesan EIP-191 berbahasa Inggris satu kali dengan dompet pemilik/,
      costs: /di luar blockchain ini gratis.*tidak mengirim transaksi dan tidak dikenai biaya gas/,
      validity: 'aktif selamanya meskipun tingkat Anda berubah',
    },
    'it-IT': {
      action: 'Firma e genera il link di affiliazione',
      signature: /firma una sola volta il messaggio EIP-191 in inglese con il wallet proprietario/,
      costs: /fuori dalla blockchain è gratuita.*non invia transazioni e non comporta costi di gas/,
      validity: 'attivo per sempre anche se cambi livello',
    },
  } satisfies Record<Translation, { action: string; signature: RegExp; costs: RegExp; validity: string }>

  it.each(enabledLocales)('signs the same canonical bytes in %s, even if the language changes before submission', async locale => {
    connectEligibleOwner()
    let sign!: (signature: string) => void
    mockSignMessage.mockReturnValueOnce(new Promise(resolve => { sign = resolve }))
    renderPage()
    const generate = screen.getByRole('button', { name: 'Generate affiliate link' })
    await chooseLanguage(locale)
    if (isTranslation(locale)) {
      const expectedCopy = prompts[locale]
      const prompt = screen.getByText(/EIP-191/)
      expect(generate).toHaveAccessibleName(expectedCopy.action)
      expect(prompt).toHaveTextContent(expectedCopy.signature)
      expect(prompt).toHaveTextContent(expectedCopy.costs)
      expect(prompt).toHaveTextContent(expectedCopy.validity)
    }
    const clock = vi.spyOn(Date, 'now').mockReturnValue(Date.parse('2026-12-15T08:01:02.999Z'))
    try {
      fireEvent.click(generate)
    } finally {
      clock.mockRestore()
    }
    const expected = [
      'Plether Referral Program Code Generation', '',
      `Wallet: ${OWNER_ADDR}`, 'Chain ID: 42161',
      'Action: Generate permanent affiliate referral code',
      'Signed At: 2026-12-15T08:01:02Z', '',
      'This signature is offchain and does not trigger a blockchain transaction or cost gas.',
    ].join('\n')
    expect(mockSignMessage).toHaveBeenCalledExactlyOnceWith(expected)
    await chooseLanguage(locale === 'en' ? 'de-DE' : 'en')
    expect(generate).toBeDisabled()
    const signature = `0x${'a'.repeat(130)}`
    sign(signature)
    await waitFor(() => expect(generateCodeMock).toHaveBeenCalledExactlyOnceWith({
      ownerAddress: OWNER_ADDR,
      chainId: 42161,
      signedAt: Date.parse('2026-12-15T08:01:02Z') / 1000,
      signature,
    }))
    expect(mockSignMessage).toHaveBeenCalledOnce()
  })

  it('discards an old owner signature and leaves the new owner able to generate a link', async () => {
    connectEligibleOwner()
    let sign!: (signature: string) => void
    mockSignMessage.mockReturnValueOnce(new Promise(resolve => { sign = resolve }))
    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Generate affiliate link' }))
    mockWallet.connectedAddress = REFEREE_ADDR
    await chooseLanguage('de-DE')
    await act(async () => { sign('0xold') })
    expect(generateCodeMock).not.toHaveBeenCalled()
    const generate = screen.getByRole('button', { name: 'Empfehlungslink erstellen' })
    expect(generate).toBeEnabled()
    fireEvent.click(generate)
    await waitFor(() => expect(generateCodeMock).toHaveBeenCalledExactlyOnceWith(
      expect.objectContaining({ ownerAddress: REFEREE_ADDR }),
    ))
  })

  it('drops a signature returned during wallet selection even before the provider reports a new address', async () => {
    connectEligibleOwner()
    let sign!: (signature: string) => void
    mockSignMessage.mockReturnValueOnce(new Promise(resolve => { sign = resolve }))
    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Generate affiliate link' }))
    mockWallet.isSelecting = true
    await chooseLanguage('de-DE')
    await act(async () => { sign('0xstale') })
    expect(generateCodeMock).not.toHaveBeenCalled()
    expect(screen.getByRole('alert')).toHaveTextContent('Die Wallet-Verbindung hat sich geändert.')
    mockWallet.isSelecting = false
    await chooseLanguage('en')
    expect(screen.getByRole('alert')).toHaveTextContent('The wallet connection changed.')
    expect(screen.getByRole('button', { name: 'Generate affiliate link' })).toBeEnabled()
    expect(mockSignMessage).toHaveBeenCalledOnce()
  })

  it('keeps rate limits safe and localized without requesting a second signature', async () => {
    connectEligibleOwner()
    generateCodeMock.mockRejectedValueOnce(new InsightsApiError('private diagnostics', 429, 'RATE_LIMITED', 12))
    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Generate affiliate link' }))
    const alert = await screen.findByRole('alert')
    expect(alert).toHaveTextContent('12 seconds')
    await chooseLanguage('de-DE')
    expect(alert).toHaveTextContent('12 Sekunden')
    expect(alert).not.toHaveTextContent('private diagnostics')
    expect(mockSignMessage).toHaveBeenCalledOnce()
    expect(generateCodeMock).toHaveBeenCalledOnce()
  })

  it('preserves the referral target, tab, and raw query across language switches', async () => {
    connectEligibleOwner()
    eligibilityQuery.mockReturnValue({
      data: {
        ownerAddress: OWNER_ADDR, tradingAccount: TRADING_ADDR, currentTier: 'Silver', eligible: true,
        codes: [
          { code: 'MiXeD-01', source: 'self_service', active: true, eligibleTier: 'Silver' },
          { code: 'paused', source: 'partner', active: false, partnerLabel: 'Partner A' },
        ],
      },
    })
    renderPage()
    fireEvent.click(screen.getByRole('button', { name: 'Short Link' }))
    fireEvent.change(screen.getByRole('searchbox'), { target: { value: 'MiXeD-01' } })
    fireEvent.keyDown(screen.getByRole('tab', { selected: true }), { key: 'End' })
    expect(screen.getByRole('tab', { name: 'Recent Connections' })).toHaveFocus()
    await chooseLanguage('de-DE')
    expect(screen.getByRole('tabpanel', { name: 'Neue Zuordnungen' })).toHaveTextContent('@new_trader')
    expect(screen.getByRole('button', { name: 'Kurzlink', pressed: true })).toBeInTheDocument()
    expect(screen.getByText('https://plether.com/r/MiXeD-01')).toBeInTheDocument()
    expect(screen.getByText('Pausiert')).toBeInTheDocument()
    fireEvent.keyDown(screen.getByRole('tab', { selected: true }), { key: 'ArrowLeft' })
    expect(screen.getByRole('tab', { name: 'Beste Werbende', selected: true })).toHaveFocus()
    expect(screen.getByRole('searchbox', { name: 'Werbende suchen' })).toHaveValue('MiXeD-01')
    expect(leaderboardQuery).toHaveBeenLastCalledWith({ limit: 25, offset: 0, q: 'MiXeD-01' })
  })

  it('displays partner custom codes even when connected wallet is below Silver and shows Sepolia archive notice', () => {
    mockWallet.connectedAddress = OWNER_ADDR
    mockWallet.isConnected = true
    protocolContext.mockReturnValue({
      chainId: 421614,
      chain: resolvePerpsChain(421614),
      releaseVersion: 'v2.2.0',
      blockNumber: '999',
      observedAt: '2026-12-15T08:00:00Z',
    })
    overviewQuery.mockReturnValue({
      data: {
        divisionsDiscontinued: true,
        totalReferrers: 1,
        totalReferredWallets: 2,
        activeReferredTraders: 1,
        rankedReferredTraders: 0,
        silverEligibleWallets: 5,
      },
      isLoading: false,
      isError: false,
    })
    eligibilityQuery.mockReturnValue({
      data: {
        ownerAddress: OWNER_ADDR,
        tradingAccount: TRADING_ADDR,
        currentTier: 'Bronze',
        eligible: false,
        requiredTier: 'Silver',
        divisionsDiscontinued: true,
        codes: [
          {
            code: 'partner-vip',
            source: 'partner',
            active: true,
            partnerLabel: 'VIP Desk',
            eligibleTier: null,
            eligibleWeekStart: null,
            createdAt: '2026-12-15T00:00:00Z',
          },
        ],
      },
      isLoading: false,
      isError: false,
      refetch: vi.fn(),
    })

    renderPage()
    expect(screen.getByText(/Arbitrum Sepolia Divisions has been archived/i)).toBeInTheDocument()
    expect(screen.getByText('partner-vip')).toBeInTheDocument()
    expect(screen.getByText('Partner · VIP Desk')).toBeInTheDocument()
    expect(screen.getByText('https://app.sepolia.plether.com/?ref=partner-vip')).toBeInTheDocument()
  })
})
