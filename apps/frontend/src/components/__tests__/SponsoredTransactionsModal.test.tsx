import { act, fireEvent, render, screen, waitFor } from '@testing-library/react'
import { Link, MemoryRouter } from 'react-router-dom'
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest'
import { useDepositOnConnect } from '../../hooks/useDepositOnConnect'
import { CURRENT_TERMS_VERSION } from '../../legal/termsAcceptance'
import {
  isGasPaymentPreferenceChosen,
  readGasPaymentPreference,
  writeGasPaymentPreference,
  type GasPaymentPreferenceScope,
} from '../../perps-aa/gasPaymentPreference'
import { useLegalTermsGateStore } from '../../stores/legalTermsGateStore'
import {
  useSponsoredTransactionsChoicePending,
  useSponsoredTransactionsPromptStore,
} from '../../stores/sponsoredTransactionsPromptStore'
import {
  SponsoredTransactionsModal,
  SponsoredTransactionsModalView,
} from '../SponsoredTransactionsModal'

const WALLET_A = '0x7E5F4552091A69125D5DFCB7B8C2659029395BDF' as const
const WALLET_B = '0x2B5AD5C4795C026514F8317C7A215E218DCCD6CF' as const
const TRADING_ACCOUNT_A = '0x2222222222222222222222222222222222222222' as const

const mockAccount = {
  address: undefined as `0x${string}` | undefined,
  isConnected: false,
}

const mockPerpsIdentity = {
  kernelGasPreferenceScope: undefined as GasPaymentPreferenceScope | undefined,
}

vi.mock('wagmi', () => ({
  useAccount: () => mockAccount,
}))

vi.mock('../../perps-aa', () => ({
  usePerpsIdentity: () => mockPerpsIdentity,
}))

function scopeFor(ownerAddress: `0x${string}`, sender?: `0x${string}`): GasPaymentPreferenceScope {
  return {
    chainId: 421614,
    deployment: 'kernel-sepolia-direct-v1',
    ownerAddress,
    ...(sender ? { sender } : {}),
  }
}

describe('SponsoredTransactionsModalView', () => {
  it('renders both options with icons and descriptions, without a Continue button, and confirms on click', () => {
    const onConfirm = vi.fn()
    render(<SponsoredTransactionsModalView isOpen onConfirm={onConfirm} />)

    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
    expect(screen.queryByRole('button', { name: 'Continue' })).not.toBeInTheDocument()

    const enableOption = screen.getByRole('button', { name: /Enable\s*Recommended/i })
    const disableOption = screen.getByRole('button', { name: /Disable/i })

    expect(enableOption).toHaveTextContent(/Plether covers network gas/)
    expect(disableOption).toHaveTextContent(/Pay network gas yourself in ETH/)
    expect(enableOption.querySelector('svg')).not.toBeNull()
    expect(disableOption.querySelector('svg')).not.toBeNull()

    fireEvent.click(enableOption)
    expect(onConfirm).toHaveBeenLastCalledWith('sponsored')

    fireEvent.click(disableOption)
    expect(onConfirm).toHaveBeenLastCalledWith('eth')
    expect(onConfirm).toHaveBeenCalledTimes(2)
  })
})

describe('SponsoredTransactionsModal onboarding flow', () => {
  beforeEach(() => {
    window.localStorage.clear()
    mockAccount.address = undefined
    mockAccount.isConnected = false
    mockPerpsIdentity.kernelGasPreferenceScope = undefined
    useLegalTermsGateStore.setState({ status: 'idle', activeWallet: null, verifiedByWallet: {} })
    useSponsoredTransactionsPromptStore.getState().reset()
  })

  afterEach(() => {
    vi.restoreAllMocks()
  })

  it('stays closed while disconnected or until Terms of Service are accepted', () => {
    const scope = scopeFor(WALLET_A)
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scope
    useLegalTermsGateStore.setState({
      status: 'required',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: {},
    })

    render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()

    act(() => {
      useLegalTermsGateStore.getState().markWalletVerified(WALLET_A, CURRENT_TERMS_VERSION)
    })

    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
    expect(useSponsoredTransactionsPromptStore.getState().isOpen).toBe(true)
  })

  it('opens after Terms acceptance, blocks auto-deposit until an option is clicked, and then triggers deposit', async () => {
    const scope = scopeFor(WALLET_A, TRADING_ACCOUNT_A)
    const onOpenDeposit = vi.fn()
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scope
    useLegalTermsGateStore.setState({
      status: 'required',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: {},
    })

    function OnboardingHarness() {
      const legalStatus = useLegalTermsGateStore((s) => s.status)
      const sponsoredChoicePending = useSponsoredTransactionsChoicePending(scope)
      useDepositOnConnect({
        connected: true,
        identityKey: `421614:${WALLET_A.toLowerCase()}:${TRADING_ACCOUNT_A.toLowerCase()}`,
        enabled: legalStatus === 'accepted' && !sponsoredChoicePending,
        balance: 0n,
        depositOpen: false,
        canOpen: true,
        onOpen: onOpenDeposit,
      })
      return <SponsoredTransactionsModal />
    }

    render(
      <MemoryRouter initialEntries={['/']}>
        <OnboardingHarness />
      </MemoryRouter>,
    )

    expect(onOpenDeposit).not.toHaveBeenCalled()
    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()

    // User accepts Terms of Service
    act(() => {
      useLegalTermsGateStore.getState().markWalletVerified(WALLET_A, CURRENT_TERMS_VERSION)
    })

    // Sponsored transactions modal opens; deposit modal still waits
    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
    expect(onOpenDeposit).not.toHaveBeenCalled()

    // Clicking Disable immediately confirms and proceeds to deposit
    fireEvent.click(screen.getByRole('button', { name: /Disable/i }))

    await waitFor(() => {
      expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
    })

    const savedPreference = readGasPaymentPreference(scope)
    expect(savedPreference.mode).toBe('eth')
    expect(isGasPaymentPreferenceChosen(savedPreference)).toBe(true)
    expect(onOpenDeposit).toHaveBeenCalledOnce()
  })

  it('persists Enable choice immediately on click so the modal does not reopen on reload', async () => {
    const scope = scopeFor(WALLET_A)
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scope
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })

    const view = render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: /Enable\s*Recommended/i }))

    await waitFor(() => {
      expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
    })

    const savedPreference = readGasPaymentPreference(scope)
    expect(savedPreference.mode).toBe('sponsored')
    expect(isGasPaymentPreferenceChosen(savedPreference)).toBe(true)

    view.unmount()

    render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )
    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
  })

  it('does not open when a legacy sender-keyed gas preference already exists', () => {
    const legacyScope: GasPaymentPreferenceScope = {
      chainId: 421614,
      deployment: 'kernel-sepolia-direct-v1',
      sender: TRADING_ACCOUNT_A,
    }
    writeGasPaymentPreference(legacyScope, 'eth')

    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scopeFor(WALLET_A, TRADING_ACCOUNT_A)
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })

    render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
  })

  it('stays hidden on legal routes and opens upon returning to the app', () => {
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scopeFor(WALLET_A)
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })

    render(
      <MemoryRouter initialEntries={['/terms']}>
        <Link to="/">Back to app</Link>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()

    fireEvent.click(screen.getByRole('link', { name: 'Back to app' }))
    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
  })

  it('does not flash when switching to another wallet whose Terms are not yet accepted', () => {
    mockAccount.address = WALLET_B
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scopeFor(WALLET_B)
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })

    render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
  })

  it('closes cleanly in-session even if localStorage persistence throws', async () => {
    const scope = scopeFor(WALLET_A)
    mockAccount.address = WALLET_A
    mockAccount.isConnected = true
    mockPerpsIdentity.kernelGasPreferenceScope = scope
    useLegalTermsGateStore.setState({
      status: 'accepted',
      activeWallet: WALLET_A.toLowerCase(),
      verifiedByWallet: { [WALLET_A.toLowerCase()]: CURRENT_TERMS_VERSION },
    })

    vi.spyOn(Storage.prototype, 'setItem').mockImplementation(() => {
      throw new Error('QuotaExceededError')
    })

    render(
      <MemoryRouter initialEntries={['/']}>
        <SponsoredTransactionsModal />
      </MemoryRouter>,
    )

    expect(screen.getByText('Would you like to enable sponsored transactions?')).toBeInTheDocument()
    fireEvent.click(screen.getByRole('button', { name: /Enable\s*Recommended/i }))

    await waitFor(() => {
      expect(screen.queryByText('Would you like to enable sponsored transactions?')).not.toBeInTheDocument()
    })
  })
})
