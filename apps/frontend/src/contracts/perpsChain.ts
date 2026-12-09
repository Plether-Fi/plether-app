import { arbitrum, arbitrumSepolia } from 'viem/chains'
import release from '../../../../config/perps/arbitrum-sepolia-v2.2.0.json'

export const PERPS_ACTIVE_CHAIN_ID: 421614 | 42161 = release.network.chainId === 42161 ? 42161 : 421614
export const PERPS_CHAIN = PERPS_ACTIVE_CHAIN_ID === 42161 ? arbitrum : arbitrumSepolia
export const PERPS_NETWORK_NAME = PERPS_ACTIVE_CHAIN_ID === 42161 ? 'Arbitrum One' : 'Arbitrum Sepolia'
