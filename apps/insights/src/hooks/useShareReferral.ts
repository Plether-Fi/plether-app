import { useState } from 'react'
import type { ReferralCodeSummary, ReferralEligibilityPayload } from '../api/referrals'
import { normalizeShareCardReferralCode } from '../utils/shareCard'
import { useRegistrationWallet } from '../wallet/useRegistrationWallet'

export interface ShareReferralOptions {
  referralCodes?: ReferralCodeSummary[]
  defaultIncludeReferral?: boolean
  eligibility?: ReferralEligibilityPayload
}

export function useShareReferral({ referralCodes = [], defaultIncludeReferral, eligibility }: ShareReferralOptions) {
  const wallet = useRegistrationWallet()
  const owner = wallet.isConnected ? wallet.connectedAddress?.toLowerCase() : undefined
  const [choice, setChoice] = useState<{ owner?: string; enabled: boolean; input: string }>()
  const connected = eligibility?.codes.filter(item => item.active) ?? []
  const provided = referralCodes.filter(item => item.active)
  const active = new Map<string, string>()
  for (const { code } of [...connected, ...provided]) {
    const key = code.toLowerCase()
    if (!active.has(key)) active.set(key, code)
  }
  // A viewed wallet's code is a suggestion. Only the connected owner's code is selected automatically.
  const initial = (defaultIncludeReferral ? provided.at(0)?.code : undefined) ?? connected.at(0)?.code
  const current = choice?.owner === owner ? choice : undefined
  const enabled = current?.enabled ?? Boolean(initial)
  const input = current?.input ?? initial ?? ''
  return {
    codes: [...active.values()], enabled, input, wallet, eligible: eligibility?.eligible,
    code: enabled ? normalizeShareCardReferralCode(input) : null,
    change: (enabled: boolean, input: string) => { setChoice({ owner, enabled, input }) },
    reset: () => { setChoice(undefined) },
  }
}
