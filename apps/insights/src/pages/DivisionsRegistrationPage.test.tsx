import { act, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { MemoryRouter } from 'react-router-dom'
import { beforeEach, describe, expect, it, vi } from 'vitest'
import { chooseLanguage, LocaleHarness } from '../test/locales'
import { InsightsApiError } from '../api'
import { DivisionsRegistrationPage } from './DivisionsRegistrationPage'
import type { DivisionsRegistrationSession } from '../divisions/registration'

const api = vi.hoisted(() => ({ getDivisionsRegistrationSession: vi.fn(), completeDivisionsRegistration: vi.fn(), createDivisionsWalletChallenge: vi.fn(), verifyDivisionsWallet: vi.fn() }))
const walletMocks = vi.hoisted(() => ({
  address: `0x${'1'.repeat(40)}`, ready: true, isSelecting: false,
  connect: vi.fn(), signMessage: vi.fn(), switchChain: vi.fn(),
}))
vi.mock('../divisions/registration', () => api)
vi.mock('../wallet/useRegistrationWallet', () => ({ useRegistrationWallet: () => ({ configured: true, ready: walletMocks.ready, isSelecting: walletMocks.isSelecting, connect: walletMocks.connect }) }))
vi.mock('wagmi', () => ({
  useConnection: () => ({ address: walletMocks.address, chainId: 421614, isConnected: true }),
  useSignMessage: () => ({ mutateAsync: walletMocks.signMessage }),
  useSwitchChain: () => ({ mutateAsync: walletMocks.switchChain }),
}))
vi.mock('../components/TurnstileWidget', () => ({ TurnstileWidget: () => <div>Spam protection widget</div> }))

const session: DivisionsRegistrationSession = {
  status: 'in_progress', csrfToken: 'csrf', expiresAt: '2026-10-26T21:00:00Z',
  steps: { discord: 'verified', wallet: 'verified', completed: false },
  identity: { username: 'trader' },
  wallet: { ownerAddress: `0x${'1'.repeat(40)}`, tradingAccount: `0x${'2'.repeat(40)}` },
  requiredConsents: { rulesVersion: 'v1', privacyVersion: 'v1' },
}

beforeEach(() => {
  vi.resetAllMocks()
  walletMocks.address = `0x${'1'.repeat(40)}`
  walletMocks.ready = true
  walletMocks.isSelecting = false
  api.createDivisionsWalletChallenge.mockResolvedValue({ message: 'Verify wallet ownership' })
  walletMocks.signMessage.mockResolvedValue('0xsigned')
  api.verifyDivisionsWallet.mockResolvedValue(session)
  api.getDivisionsRegistrationSession.mockResolvedValue(session)
  api.completeDivisionsRegistration.mockResolvedValue({ ...session, status: 'completed' })
})

describe('Discord registration', () => {
  it('explains public display and completes registration without a visibility choice', async () => {
    render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    await screen.findByRole('heading', { name: 'Review your link' })
    expect(screen.getAllByRole('checkbox')).toHaveLength(2)
    expect(screen.queryByRole('checkbox', { name: /Show my Discord handle publicly/ })).not.toBeInTheDocument()
    expect(screen.getByText(/Registering makes my Discord handle public beside my Trading Account/)).toBeInTheDocument()
    fireEvent.click(screen.getByRole('checkbox', { name: /I accept the/ }))
    fireEvent.click(screen.getByRole('checkbox', { name: /I understand Plether stores/ }))
    fireEvent.click(screen.getByRole('button', { name: 'Complete registration' }))
    await waitFor(() => expect(api.completeDivisionsRegistration).toHaveBeenCalledWith(session))
    expect(await screen.findByRole('heading', { name: 'Discord and wallet linked' })).toBeInTheDocument()
  })

  it('shows completed traders their handle is displayed without requiring another registration', async () => {
    api.getDivisionsRegistrationSession.mockResolvedValue({ ...session, status: 'completed' })
    render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    await screen.findByRole('heading', { name: 'Discord and wallet linked' })
    expect(screen.getByText(/Your Discord handle appears beside your Trading Account/)).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Update leaderboard visibility' })).not.toBeInTheDocument()
    expect(api.completeDivisionsRegistration).not.toHaveBeenCalled()
  })
  it('signs the Discord challenge with the selected Privy owner and lowercases the signature', async () => {
    walletMocks.signMessage.mockResolvedValueOnce('0xAbCdEfSigned')
    api.getDivisionsRegistrationSession.mockResolvedValue({ ...session, steps: { ...session.steps, wallet: 'pending' } })
    render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    fireEvent.click(await screen.findByRole('button', { name: 'Sign and verify wallet' }))
    await waitFor(() => expect(api.verifyDivisionsWallet).toHaveBeenCalledWith('csrf', walletMocks.address, '0xabcdefsigned'))
    expect(walletMocks.signMessage).toHaveBeenCalledWith({ account: walletMocks.address, message: 'Verify wallet ownership' })
  })

  it('does not sign a challenge if the owner changes while it loads', async () => {
    api.getDivisionsRegistrationSession.mockResolvedValue({ ...session, steps: { ...session.steps, wallet: 'pending' } })
    let resolveChallenge!: (value: { message: string }) => void
    api.createDivisionsWalletChallenge.mockReturnValue(new Promise(resolve => { resolveChallenge = resolve }))
    const view = render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    fireEvent.click(await screen.findByRole('button', { name: 'Sign and verify wallet' }))
    walletMocks.address = `0x${'3'.repeat(40)}`
    view.rerender(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    resolveChallenge({ message: 'Old owner challenge' })
    expect(await screen.findByRole('alert')).toHaveTextContent('The connected wallet or network changed')
    expect(walletMocks.signMessage).not.toHaveBeenCalled()
    expect(api.verifyDivisionsWallet).not.toHaveBeenCalled()
  })

  it('discards a signature if the owner switches away and back or the step is closed', async () => {
    api.getDivisionsRegistrationSession.mockResolvedValue({ ...session, steps: { ...session.steps, wallet: 'pending' } })
    let sign!: (signature: string) => void
    walletMocks.signMessage.mockImplementation(() => new Promise(resolve => { sign = resolve }))
    const page = () => <MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>
    const view = render(page())
    const button = await screen.findByRole('button', { name: 'Sign and verify wallet' })
    fireEvent.click(button)
    await waitFor(() => expect(walletMocks.signMessage).toHaveBeenCalledOnce())
    const original = walletMocks.address
    walletMocks.address = `0x${'4'.repeat(40)}`
    view.rerender(page())
    walletMocks.address = original
    view.rerender(page())
    sign('0xstale')
    expect(await screen.findByRole('alert')).toHaveTextContent('The connected wallet or network changed')
    fireEvent.click(button)
    await waitFor(() => expect(walletMocks.signMessage).toHaveBeenCalledTimes(2))
    view.unmount()
    await act(async () => { sign('0xabandoned') })
    expect(api.verifyDivisionsWallet).not.toHaveBeenCalled()
  })

  it('keeps verification disabled while the selected wallet reconnects', async () => {
    walletMocks.isSelecting = true
    api.getDivisionsRegistrationSession.mockResolvedValue({ ...session, steps: { ...session.steps, wallet: 'pending' } })
    render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    expect(await screen.findByRole('button', { name: 'Sign and verify wallet' })).toBeDisabled()
  })

  it.each([
    {
      locale: 'de-DE', signLabel: 'Nachricht signieren und Wallet bestätigen',
      explanation: /einmalige Nachricht.*keine Transaktion aus und überträgt kein Guthaben/,
      rules: /Ich akzeptiere.*pro Wallet höchstens ein Discord-Konto/,
      links: ['Divisions-Regeln', 'Nutzungsbedingungen', 'Datenschutzerklärung'],
      disclosure: /Discord-ID.*Inhaber-Wallet.*nicht automatisch eine Rolle/,
      handle: /Discord-Benutzername neben meinem Handelskonto.*öffentlich angezeigt/,
      submit: 'Registrierung abschließen', success: 'Discord und Wallet verknüpft',
    },
    {
      locale: 'es-ES', signLabel: 'Firmar el mensaje y verificar el monedero',
      explanation: /monedero titular.*demostrar que lo controlas.*mensaje de un solo uso.*No se envía ninguna transacción ni se utilizan fondos/,
      rules: /Acepto.*una sola cuenta de Discord por monedero/,
      links: ['Reglas de Divisions', 'Condiciones del servicio', 'Política de privacidad'],
      disclosure: /guarda mi ID y mi nombre de usuario de Discord.*direcciones de mi monedero titular y de mi cuenta de trading.*no asigna automáticamente un rol/,
      handle: /nombre de usuario de Discord se mostrará públicamente junto a mi cuenta de trading/,
      submit: 'Completar inscripción', success: 'Discord y monedero vinculados',
    },
    {
      locale: 'fr-FR', signLabel: 'Signer le message et vérifier le portefeuille',
      explanation: /prouver que vous en êtes titulaire.*message à usage unique.*Aucune transaction ne sera envoyée et aucun fonds ne sera utilisé/,
      rules: /J’accepte.*un seul compte Discord par portefeuille/,
      links: ['Règlement de Divisions', 'Conditions d’utilisation', 'Politique de confidentialité'],
      disclosure: /enregistre mon identifiant et mon nom d’utilisateur Discord.*adresses de mon portefeuille propriétaire et de mon compte de trading.*attribue pas automatiquement de rôle/,
      handle: /nom d’utilisateur Discord sera affiché publiquement à côté de mon compte de trading/,
      submit: 'Finaliser l’inscription', success: 'Discord et portefeuille associés',
    },
    {
      locale: 'pt-BR', signLabel: 'Assinar a mensagem e verificar a carteira',
      explanation: /carteira do titular.*assine nela a mensagem de uso único em inglês.*não envia nenhuma transação nem movimenta seu saldo/,
      rules: /Aceito.*apenas uma conta do Discord por carteira/,
      links: ['Regras do Divisions', 'Termos de Serviço', 'Política de Privacidade'],
      disclosure: /armazena meu ID e meu nome de usuário do Discord.*endereços da carteira do titular e da minha conta de negociação.*não atribui um cargo automaticamente/,
      handle: /nome de usuário do Discord ficará público ao lado da minha conta de negociação/,
      submit: 'Concluir inscrição', success: 'Discord e carteira vinculados',
    },
    {
      locale: 'ja-JP', signLabel: 'メッセージに署名してウォレットを認証',
      explanation: /オーナーウォレット.*そのウォレットで1回限りの英語のメッセージに署名.*トランザクションが送信されることはなく、資金も使われません/,
      rules: /ウォレット1つにつきDiscordアカウントを1つだけ連携.*同意します/,
      links: ['Divisionsのルール', '利用規約', 'プライバシーポリシー'],
      disclosure: /Discord IDとユーザー名.*オーナーウォレットのアドレスおよび取引口座のアドレス.*保存.*ロールは自動で付与されません/,
      handle: /取引口座の横にDiscordユーザー名が公開されます/,
      submit: '登録を完了', success: 'Discordとウォレットを連携しました',
    },
    {
      locale: 'ko-KR', signLabel: '메시지 서명 및 지갑 인증',
      explanation: /소유자 지갑.*해당 지갑에서 일회용 영문 메시지에 서명.*트랜잭션을 전송하지 않으며 자금도 사용하지 않습니다/,
      rules: /지갑 하나당 Discord 계정 하나만 연결.*동의합니다/,
      links: ['Divisions 규정', '서비스 이용약관', '개인정보 처리방침'],
      disclosure: /Discord ID와 사용자 이름.*소유자 지갑 주소 및 거래 계정 주소.*저장.*역할이 자동으로 부여되지는 않습니다/,
      handle: /거래 계정 옆에 Discord 사용자 이름이 공개됩니다/,
      submit: '등록 완료', success: 'Discord와 지갑이 연결되었습니다',
    },
    {
      locale: 'zh-CN', signLabel: '签署消息并验证钱包',
      explanation: /所有者钱包.*一次性英文消息.*不会发送交易或动用资金/,
      rules: /每个钱包只能关联一个 Discord 账户/,
      links: ['《Divisions 规则》', '《服务条款》', '《隐私政策》'],
      disclosure: /Discord ID 和用户名.*所有者钱包地址及交易账户地址.*保存.*不会自动授予身份组/,
      handle: /Discord 用户名将在排行榜上公开显示在我的交易账户旁/,
      submit: '完成注册', success: '已关联 Discord 和钱包',
    },
    {
      locale: 'tr-TR', signLabel: 'Mesajı imzala ve cüzdanı doğrula',
      explanation: /işlem hesabınızı yöneten cüzdanı.*tek kullanımlık İngilizce mesajı.*işlem gönderilmez ve para harcanmaz/,
      rules: /her cüzdana yalnızca bir Discord hesabı.*kabul ediyorum/,
      links: ['Divisions kuralları', 'Hizmet Koşulları', 'Gizlilik Politikası'],
      disclosure: /Discord kimliğimi ve kullanıcı adımı.*işlem hesabımın ve bu hesabı yöneten cüzdanımın adresleriyle.*sakladığını.*otomatik olarak rol atanmaz/,
      handle: /Discord kullanıcı adım.*işlem hesabımın yanında herkese açık/,
      submit: 'Kaydı tamamla', success: 'Discord ve cüzdan bağlandı',
    },
    {
      locale: 'vi-VN', signLabel: 'Ký thông điệp và xác minh ví',
      explanation: /ví chủ sở hữu.*thông điệp tiếng Anh dùng một lần.*không gửi giao dịch và không sử dụng tiền/,
      rules: /mỗi ví chỉ liên kết với một tài khoản Discord/,
      links: ['Quy tắc Divisions', 'Điều khoản dịch vụ', 'Chính sách quyền riêng tư'],
      disclosure: /lưu ID và tên người dùng Discord.*địa chỉ ví chủ sở hữu và địa chỉ tài khoản giao dịch.*không tự động cấp vai trò/,
      handle: /tên người dùng Discord.*hiển thị công khai bên cạnh tài khoản giao dịch/,
      submit: 'Hoàn tất đăng ký', success: 'Đã liên kết Discord và ví',
    },
    {
      locale: 'id-ID', signLabel: 'Tanda tangani pesan dan verifikasi dompet',
      explanation: /dompet pemilik.*pesan sekali pakai berbahasa Inggris.*tidak mengirim transaksi atau membelanjakan dana/,
      rules: /satu akun Discord per dompet/,
      links: ['Aturan Divisions', 'Ketentuan Layanan', 'Kebijakan Privasi'],
      disclosure: /menyimpan ID dan nama pengguna Discord.*alamat dompet pemilik dan alamat akun trading.*tidak otomatis memberikan peran/,
      handle: /nama pengguna Discord.*secara publik di samping akun trading/,
      submit: 'Selesaikan pendaftaran', success: 'Discord dan dompet tertaut',
    },
    {
      locale: 'it-IT', signLabel: 'Firma il messaggio e verifica il wallet',
      explanation: /wallet proprietario.*messaggio monouso in inglese.*non invii transazioni e non spendi fondi/,
      rules: /un solo account Discord per wallet/,
      links: ['Regolamento di Divisions', 'Condizioni di servizio', 'Informativa sulla privacy'],
      disclosure: /conserva il mio ID e il mio nome utente Discord.*indirizzi del wallet proprietario e del conto di trading.*non assegna automaticamente un ruolo/,
      handle: /nome utente Discord sarà visibile pubblicamente in classifica accanto al mio conto di trading/,
      submit: 'Completa registrazione', success: 'Discord e wallet collegati',
    },
  ] as const)('keeps the original challenge and both consent versions while switching languages ($locale)', async copy => {
    const message = 'Verify my wallet\r\nOwner: ' + walletMocks.address + '\r\nDiscord: @Jörg\nNonce: 00123\n'
    let sign!: (signature: string) => void
    walletMocks.signMessage.mockReturnValueOnce(new Promise(resolve => { sign = resolve }))
    api.createDivisionsWalletChallenge.mockResolvedValueOnce({ message })
    api.getDivisionsRegistrationSession.mockResolvedValueOnce({ ...session, steps: { ...session.steps, wallet: 'pending' } })
    render(<LocaleHarness path="/register"><DivisionsRegistrationPage /></LocaleHarness>)
    await chooseLanguage(copy.locale)
    const verify = await screen.findByRole('button', { name: copy.signLabel })
    expect(screen.getByText(copy.explanation)).toBeVisible()
    fireEvent.click(verify)
    await waitFor(() => expect(walletMocks.signMessage).toHaveBeenCalledWith({ message, account: walletMocks.address }))
    await chooseLanguage('en')
    expect(screen.getByRole('button', { name: 'Checking wallet…' })).toBeDisabled()
    sign('0xABcDEF')
    const rules = await screen.findByRole('checkbox', { name: /I accept the/ })
    fireEvent.click(rules)
    await chooseLanguage(copy.locale)
    expect(screen.getByRole('checkbox', { name: copy.rules })).toBeChecked()
    expect(screen.getByRole('link', { name: copy.links[0] })).toHaveAttribute('href', '/methodology')
    expect(screen.getByRole('link', { name: copy.links[1] })).toHaveAttribute('href', 'https://app.plether.com/terms')
    expect(screen.getByRole('link', { name: copy.links[2] })).toHaveAttribute('href', 'https://app.plether.com/privacy')
    const confirm = screen.getByRole('button', { name: copy.submit })
    expect(confirm).toBeDisabled()
    const disclosure = screen.getByRole('checkbox', { name: copy.disclosure })
    expect(disclosure).not.toBeChecked()
    expect(disclosure).toHaveAccessibleName(copy.handle)
    fireEvent.click(disclosure)
    fireEvent.click(confirm)
    expect(await screen.findByRole('heading', { name: copy.success })).toBeInTheDocument()
    expect(api.getDivisionsRegistrationSession).toHaveBeenCalledOnce()
    expect(api.createDivisionsWalletChallenge).toHaveBeenCalledExactlyOnceWith('csrf', walletMocks.address)
    expect(walletMocks.signMessage).toHaveBeenCalledOnce()
    expect(api.verifyDivisionsWallet).toHaveBeenCalledExactlyOnceWith('csrf', walletMocks.address, '0xabcdef')
    expect(api.completeDivisionsRegistration).toHaveBeenCalledExactlyOnceWith(session)
  })

  it('recovers a completed session after an ambiguous response without repeating the submission', async () => {
    api.getDivisionsRegistrationSession.mockResolvedValueOnce(session).mockResolvedValueOnce({ ...session, status: 'completed' })
    api.completeDivisionsRegistration.mockRejectedValueOnce(new InsightsApiError('private', 0, 'REGISTRATION_TIMEOUT'))
    render(<LocaleHarness path="/register"><DivisionsRegistrationPage /></LocaleHarness>)
    for (const box of await screen.findAllByRole('checkbox')) fireEvent.click(box)
    await chooseLanguage('de-DE')
    fireEvent.click(screen.getByRole('button', { name: 'Registrierung abschließen' }))
    await screen.findByRole('heading', { name: 'Discord und Wallet verknüpft' })
    expect(screen.queryByRole('alert')).not.toBeInTheDocument()
    await chooseLanguage('en')
    expect(screen.getByRole('heading', { name: 'Discord and wallet linked' })).toBeInTheDocument()
    expect(api.completeDivisionsRegistration).toHaveBeenCalledOnce()
    expect(api.getDivisionsRegistrationSession).toHaveBeenCalledTimes(2)
  })

  it('retranslates a rate limit without showing server text or retrying', async () => {
    api.completeDivisionsRegistration.mockRejectedValueOnce(new InsightsApiError('private', 429, 'RATE_LIMITED', 1))
    render(<LocaleHarness path="/register"><DivisionsRegistrationPage /></LocaleHarness>)
    for (const box of await screen.findAllByRole('checkbox')) fireEvent.click(box)
    fireEvent.click(screen.getByRole('button', { name: 'Complete registration' }))
    const alert = await screen.findByRole('alert')
    expect(alert).toHaveTextContent(/^Too many attempts\. Try again in 1 second\.$/)
    await chooseLanguage('de-DE')
    expect(alert).toHaveTextContent(/^Zu viele Versuche\. Versuche es in 1 Sekunde erneut\.$/)
    expect(alert).not.toHaveTextContent('private')
    expect(screen.getByRole('button', { name: 'Registrierung abschließen' })).toBeEnabled()
    expect(api.completeDivisionsRegistration).toHaveBeenCalledOnce()
    expect(api.getDivisionsRegistrationSession).toHaveBeenCalledOnce()
  })

  it('shows a mainnet migration banner when Sepolia registration returns 404', async () => {
    api.getDivisionsRegistrationSession.mockRejectedValue(new InsightsApiError('Not found', 404))
    render(<MemoryRouter><DivisionsRegistrationPage /></MemoryRouter>)
    expect(await screen.findByRole('heading', { name: 'Discord linking has moved to Arbitrum One mainnet' })).toBeInTheDocument()
    expect(screen.queryByLabelText('Registration progress')).not.toBeInTheDocument()
    expect(screen.getByRole('link', { name: /Link on Mainnet/ })).toHaveAttribute('href', 'https://insights.plether.com/register')
  })

})
