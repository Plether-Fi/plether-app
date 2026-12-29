import { fireEvent, render, screen, waitFor } from '@testing-library/react'
import { Link, MemoryRouter } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { CURRENT_TERMS_VERSION } from '../../legal/termsAcceptance'
import { useLegalTermsGateStore } from '../../stores/legalTermsGateStore'
import { useSettingsStore } from '../../stores/settingsStore'
import { clearReferralCookie, writeReferralCookie } from '../../utils/referralCookie'
import { WalletTermsAcceptanceModal } from '../WalletTermsAcceptanceModal'

const WALLET_A = '0x7E5F4552091A69125D5DFCB7B8C2659029395BDF' as const
const WALLET_B = '0x2B5AD5C4795C026514F8317C7A215E218DCCD6CF' as const
const VALID_SIG =
  '0x8eb8533c3848049938f45c1e470c9ab860ed95be4719fc2bcd16aa555c5c87206da0c4982e49714effa764457f44fa2c91700a10273e2633973942dd125835131b' as const

const mockAccount = { address: undefined as `0x${string}` | undefined, isConnected: false }
const mockDisconnectAsync = vi.fn<() => Promise<void>>()
const mockSignMessageAsync = vi.fn<(args: { account?: `0x${string}`; message: string }) => Promise<`0x${string}`>>()
const mockWalletActions = {
  configured: true,
  signerReady: true,
  disconnect: vi.fn<() => Promise<void>>(),
}

vi.mock('wagmi', () => ({
  useAccount: () => mockAccount,
  useDisconnect: () => ({ disconnectAsync: mockDisconnectAsync }),
  useSignMessage: () => ({ signMessageAsync: mockSignMessageAsync }),
}))

vi.mock('../../wallet/useWalletActions', () => ({
  useWalletActions: () => mockWalletActions,
}))

describe('WalletTermsAcceptanceModal', () => {
  const fetchMock = vi.fn<typeof fetch>()

  beforeEach(() => {
    mockAccount.address = undefined
    mockAccount.isConnected = false
    mockDisconnectAsync.mockReset().mockResolvedValue(undefined)
    mockSignMessageAsync.mockReset().mockResolvedValue(VALID_SIG)
    mockWalletActions.configured = true
    mockWalletActions.signerReady = true
    mockWalletActions.disconnect.mockReset().mockResolvedValue(undefined)
    fetchMock.mockReset()
    vi.stubGlobal('fetch', fetchMock)
    useLegalTermsGateStore.setState({ status: 'idle', activeWallet: null, verifiedByWallet: {} })
    useSettingsStore.setState({ riskAccepted: false, legalAcceptedVersion: null, legalAcceptedAt: null })
    clearReferralCookie()
  })

  afterEach(() => {
    clearReferralCookie()
    vi.unstubAllGlobals()
  })

  it('stays closed when no wallet is connected', () => {
    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )
    expect(screen.queryByText('Terms of Service, Privacy Policy, and Risk Disclosure')).not.toBeInTheDocument()
    expect(fetchMock).not.toHaveBeenCalled()
  })

  it('stays closed when the backend confirms the connected wallet already accepted the current version', async () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: WALLET_A.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: true,
        signedAt: '2026-12-02T12:20:00Z',
        acceptedAt: '2026-12-02T12:20:00Z',
      }),
    )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await waitFor(() => {
      expect(useLegalTermsGateStore.getState().status).toBe('accepted')
    })
    expect(screen.queryByText('Terms of Service, Privacy Policy, and Risk Disclosure')).not.toBeInTheDocument()
  })

  it('opens after connecting an unaccepted wallet, requires both checkboxes, signs, stores on backend, and closes', async () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    fetchMock
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: false,
        }),
      )
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: true,
          signedAt: '2026-12-02T12:20:00Z',
          acceptedAt: '2026-12-02T12:20:00Z',
        }),
      )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
    const acceptButton = screen.getByRole('button', { name: 'Accept' })
    expect(acceptButton).toBeDisabled()

    const checkboxes = screen.getAllByRole('checkbox')
    expect(checkboxes).toHaveLength(2)
    fireEvent.click(checkboxes[0])
    expect(acceptButton).toBeDisabled()
    fireEvent.click(checkboxes[1])
    expect(acceptButton).toBeEnabled()

    fireEvent.click(acceptButton)

    await waitFor(() => {
      expect(mockSignMessageAsync).toHaveBeenCalledTimes(1)
    })
    expect(mockSignMessageAsync.mock.calls[0][0].account).toBe(WALLET_A)
    expect(mockSignMessageAsync.mock.calls[0][0].message).toContain(`Terms Version: ${CURRENT_TERMS_VERSION}`)

    await waitFor(() => {
      expect(screen.queryByText('Terms of Service, Privacy Policy, and Risk Disclosure')).not.toBeInTheDocument()
    })
    expect(fetchMock).toHaveBeenCalledTimes(2)
    expect(useLegalTermsGateStore.getState().status).toBe('accepted')
  })

  it('disconnects the wallet when the user clicks Decline', async () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: WALLET_A.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: false,
      }),
    )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
    fireEvent.click(screen.getByRole('button', { name: 'Decline' }))

    await waitFor(() => {
      expect(mockWalletActions.disconnect).toHaveBeenCalledTimes(1)
    })
    expect(mockDisconnectAsync).toHaveBeenCalledTimes(1)
  })

  it('keeps the modal open with an error if the wallet signature is rejected so the user can retry or decline', async () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: WALLET_A.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: false,
      }),
    )
    mockSignMessageAsync.mockRejectedValueOnce(Object.assign(new Error('User rejected request'), { code: 4001 }))

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
    const checkboxes = screen.getAllByRole('checkbox')
    fireEvent.click(checkboxes[0])
    fireEvent.click(checkboxes[1])
    fireEvent.click(screen.getByRole('button', { name: 'Accept' }))

    await screen.findByRole('alert')
    expect(screen.getByRole('alert')).toHaveTextContent('Signature was rejected in your wallet')
    expect(mockWalletActions.disconnect).not.toHaveBeenCalled()
  })

  it('re-prompts when switching to a different unaccepted wallet and does not block /terms', async () => {
    mockAccount.address = WALLET_B
    mockAccount.isConnected = true
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: WALLET_B.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: false,
      }),
    )

    render(
      <MemoryRouter initialEntries={['/terms']}>
        <Link to="/">Back to app</Link>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await waitFor(() => {
      expect(useLegalTermsGateStore.getState().status).toBe('required')
    })
    expect(screen.queryByText('Terms of Service, Privacy Policy, and Risk Disclosure')).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('link', { name: 'Back to app' }))
    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
  })

  it('shows a reconnect prompt if an unapproved WalletConnect chainId RPC error escapes signing', async () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    fetchMock.mockResolvedValueOnce(
      Response.json({
        walletAddress: WALLET_A.toLowerCase(),
        termsVersion: CURRENT_TERMS_VERSION,
        currentTermsVersion: CURRENT_TERMS_VERSION,
        accepted: false,
      }),
    )
    mockSignMessageAsync.mockRejectedValueOnce(
      new Error(
        'An unknown RPC error occurred. Details: Missing or invalid. request() chainId: eip155:421614 Version: viem@2.58.14',
      ),
    )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
    const checkboxes = screen.getAllByRole('checkbox')
    fireEvent.click(checkboxes[0])
    fireEvent.click(checkboxes[1])
    fireEvent.click(screen.getByRole('button', { name: 'Accept' }))

    await screen.findByRole('alert')
    expect(screen.getByRole('alert')).toHaveTextContent('Your wallet session does not support signing on the active network')
    expect(screen.getByRole('alert')).not.toHaveTextContent('viem@2.58.14')
  })

  it('displays referral disclosure, holds Accept while preview loads, signs chain-bound referral message, and clears cookie', async () => {
    writeReferralCookie('k7m4p9x2')
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true

    let resolvePreview!: (value: Response) => void
    const previewPromise = new Promise<Response>((resolve) => {
      resolvePreview = resolve
    })

    fetchMock
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: false,
        }),
      )
      .mockImplementationOnce(() => previewPromise)
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: true,
          signedAt: '2026-12-02T12:20:00Z',
          acceptedAt: '2026-12-02T12:20:01Z',
          referral: { status: 'assigned', code: 'k7m4p9x2' },
        }),
      )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('Terms of Service, Privacy Policy, and Risk Disclosure')
    const checkboxes = screen.getAllByRole('checkbox')
    fireEvent.click(checkboxes[0])
    fireEvent.click(checkboxes[1])

    // While preview is still loading, Accept is held so users never silently drop a valid referral.
    const checkingBtn = await screen.findByRole('button', { name: 'Checking referral…' })
    expect(checkingBtn).toBeDisabled()

    resolvePreview(
      Response.json({
        data: {
          code: 'k7m4p9x2',
          source: 'self_service',
          partnerLabel: null,
          referrerTradingAccount: '0x1111111111111111111111111111111111111111',
          referrerDiscordUsername: 'alice',
          referrerTier: 'Silver',
        },
      }),
    )

    await screen.findByText('@alice')
    expect(screen.getByText(/publicly display your Trading Account/i)).toBeInTheDocument()

    const acceptBtn = screen.getByRole('button', { name: 'Accept' })
    expect(acceptBtn).toBeEnabled()
    fireEvent.click(acceptBtn)

    await waitFor(() => {
      expect(mockSignMessageAsync).toHaveBeenCalledTimes(1)
    })
    const signedMsg = mockSignMessageAsync.mock.calls[0][0].message
    expect(signedMsg).toContain('Chain ID:')
    expect(signedMsg).toContain('Referral Code: k7m4p9x2')
    expect(signedMsg).toContain('Referral Disclosure:')

    await waitFor(() => {
      expect(useLegalTermsGateStore.getState().status).toBe('accepted')
    })
    expect(document.cookie).not.toContain('plether_ref=k7m4p9x2')
  })

  it('allows removing referral attribution before signing and omits referral from signed message', async () => {
    writeReferralCookie('k7m4p9x2')
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true

    fetchMock
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: false,
        }),
      )
      .mockResolvedValueOnce(
        Response.json({
          data: {
            code: 'k7m4p9x2',
            source: 'partner',
            partnerLabel: 'VIP Desk',
            referrerTradingAccount: '0x1111111111111111111111111111111111111111',
            referrerDiscordUsername: null,
            referrerTier: null,
          },
        }),
      )
      .mockResolvedValueOnce(
        Response.json({
          walletAddress: WALLET_A.toLowerCase(),
          termsVersion: CURRENT_TERMS_VERSION,
          currentTermsVersion: CURRENT_TERMS_VERSION,
          accepted: true,
        }),
      )

    render(
      <MemoryRouter initialEntries={['/']}>
        <WalletTermsAcceptanceModal />
      </MemoryRouter>,
    )

    await screen.findByText('VIP Desk')
    fireEvent.click(screen.getByRole('button', { name: 'Remove referral' }))
    expect(screen.queryByText('VIP Desk')).not.toBeInTheDocument()

    const checkboxes = screen.getAllByRole('checkbox')
    fireEvent.click(checkboxes[0])
    fireEvent.click(checkboxes[1])
    fireEvent.click(screen.getByRole('button', { name: 'Accept' }))

    await waitFor(() => {
      expect(mockSignMessageAsync).toHaveBeenCalledTimes(1)
    })
    const signedMsg = mockSignMessageAsync.mock.calls[0][0].message
    expect(signedMsg).not.toContain('Referral Code:')
    expect(signedMsg).not.toContain('Chain ID:')
  })
})
