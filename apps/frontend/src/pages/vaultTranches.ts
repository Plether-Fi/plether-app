import type { Address } from 'viem'
import { PERPS_ARBITRUM_SEPOLIA, PERPS_SETTLEMENT_TOKEN_LABEL } from '../contracts/perpsAddresses'

export type TrancheId = 'senior' | 'junior'

export interface TrancheDefinition {
  id: TrancheId
  name: string
  token: string
  eyebrow: string
  shortDescription: string
  description: string
  returnModel: string
  withdrawalPriority: string
  targetReturn: string
  featureItems: {
    label: string
    text: string
  }[]
  address: Address
  insightsContractKey: 'seniorVault' | 'juniorVault'
}

export const VAULT_TRANCHES: Record<TrancheId, TrancheDefinition> = {
  senior: {
    id: 'senior',
    name: 'Senior Vault',
    token: 'psLP',
    eyebrow: 'More protected option',
    shortDescription: 'A targeted return with first priority when withdrawal funds are allocated.',
    description:
      'Senior gives up some upside for greater protection. It receives a targeted return funded by Junior, recovers prior losses before Junior receives new earnings, and takes losses only after Junior is exhausted.',
    returnModel: 'Targeted return funded by Junior',
    withdrawalPriority: 'Senior withdrawals are funded before Junior',
    targetReturn: 'Target return',
    featureItems: [
      {
        label: 'Loss order',
        text: 'Junior absorbs realized losses before Senior',
      },
      {
        label: 'Return',
        text: 'Receives its targeted return when funds are available; prior losses are recovered before Junior receives new earnings',
      },
      {
        label: 'Withdrawals',
        text: `Senior withdrawals are funded before Junior whenever ${PERPS_SETTLEMENT_TOKEN_LABEL} is available`,
      },
    ],
    address: PERPS_ARBITRUM_SEPOLIA.seniorVault,
    insightsContractKey: 'seniorVault',
  },
  junior: {
    id: 'junior',
    name: 'Junior Vault',
    token: 'pjLP',
    eyebrow: 'Higher-risk option',
    shortDescription: 'Takes losses first in exchange for more variable return potential.',
    description:
      'Junior funds the Senior targeted return and absorbs losses from the shared trading pool first. In exchange, it receives the trading earnings left after Senior is paid, including a share of fees from forced position closures.',
    returnModel: 'Variable return from trading activity',
    withdrawalPriority: 'Available after Senior withdrawals and the required safety buffer',
    targetReturn: 'Variable return',
    featureItems: [
      {
        label: 'Loss order',
        text: 'Absorbs realized losses first, protecting Senior',
      },
      {
        label: 'Return',
        text: 'Receives remaining trading revenue and the vault share of liquidation charges after Senior obligations',
      },
      {
        label: 'Withdrawals',
        text: 'Junior withdrawals use the cash remaining after Senior withdrawals and the required safety buffer; they may take longer',
      },
    ],
    address: PERPS_ARBITRUM_SEPOLIA.juniorVault,
    insightsContractKey: 'juniorVault',
  },
}
