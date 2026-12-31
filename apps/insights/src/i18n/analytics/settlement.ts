import { createContext } from 'react'

// Scope the release's unit to its report. An archived transaction can differ
// from the live protocol and from the competition in the same wallet.
export const SettlementSymbol = createContext('USDG')
