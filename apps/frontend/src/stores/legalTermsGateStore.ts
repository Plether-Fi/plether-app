import { create } from 'zustand'
import { CURRENT_TERMS_VERSION, normalizeTermsWalletAddress } from '../legal/termsAcceptance'

export type LegalTermsGateStatus = 'idle' | 'checking' | 'required' | 'accepted' | 'error'

interface LegalTermsGateState {
  status: LegalTermsGateStatus
  activeWallet: string | null
  verifiedByWallet: Record<string, string>
  setGateState: (status: LegalTermsGateStatus, activeWallet: string | null) => void
  markWalletVerified: (walletAddress: string, termsVersion?: string) => void
  resetGate: () => void
}

export function isLegalTermsGateBlocking(state: Pick<LegalTermsGateState, 'status'>): boolean {
  return state.status === 'checking' || state.status === 'required' || state.status === 'error'
}

export function hasSessionVerifiedTerms(
  state: Pick<LegalTermsGateState, 'verifiedByWallet'>,
  walletAddress: string | undefined,
  termsVersion: string = CURRENT_TERMS_VERSION,
): boolean {
  if (!walletAddress) return false
  return state.verifiedByWallet[normalizeTermsWalletAddress(walletAddress)] === termsVersion
}

export const useLegalTermsGateStore = create<LegalTermsGateState>((set) => ({
  status: 'idle',
  activeWallet: null,
  verifiedByWallet: {},

  setGateState: (status, activeWallet) => {
    set({
      status,
      activeWallet: activeWallet ? normalizeTermsWalletAddress(activeWallet) : null,
    })
  },

  markWalletVerified: (walletAddress, termsVersion = CURRENT_TERMS_VERSION) => {
    const normalized = normalizeTermsWalletAddress(walletAddress)
    set((state) => ({
      status: state.activeWallet === normalized ? 'accepted' : state.status,
      verifiedByWallet: {
        ...state.verifiedByWallet,
        [normalized]: termsVersion,
      },
    }))
  },

  resetGate: () => {
    set({
      status: 'idle',
      activeWallet: null,
    })
  },
}))
