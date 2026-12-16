import { createContext } from 'react'

// Pages can place an action in the sticky header while owning its state.
export const HeaderActions = createContext<HTMLElement | null>(null)
