import { useState } from 'react'
import { useChainId, useSwitchChain } from 'wagmi'
import { arbitrumSepolia, mainnet, sepolia } from 'wagmi/chains'
import { anvil } from '../../config/wagmi'
import { Alert, Modal } from '../ui'

interface NetworkSwitcherProps {
  isOpen: boolean
  onClose: () => void
}

export function NetworkSwitcher({ isOpen, onClose }: NetworkSwitcherProps) {
  const chainId = useChainId()
  const { switchChainAsync } = useSwitchChain()
  const [isPending, setIsPending] = useState(false)
  const [error, setError] = useState<string | null>(null)

  type SupportedChainId = typeof mainnet.id | typeof sepolia.id | typeof arbitrumSepolia.id | typeof anvil.id

  const networks = [
    { chain: mainnet, name: 'Ethereum Mainnet', icon: 'diamond' },
    { chain: sepolia, name: 'Sepolia Testnet', icon: 'science' },
    { chain: arbitrumSepolia, name: 'Arbitrum Sepolia', icon: 'hub' },
    { chain: anvil, name: 'Anvil (Local)', icon: 'terminal' },
  ] as const

  const handleSwitch = async (targetChainId: SupportedChainId) => {
    setIsPending(true)
    setError(null)
    try {
      await switchChainAsync({ chainId: targetChainId })
      onClose()
    } catch {
      setError('Could not switch networks. Confirm the request in your wallet or select the network there.')
    } finally {
      setIsPending(false)
    }
  }

  return (
    <Modal isOpen={isOpen} onClose={onClose} title="Select network" size="sm" busy={isPending}>
      <div className="space-y-2.5">
        {error ? <Alert variant="error" hideIcon>{error}</Alert> : null}
        {networks.map(({ chain, name, icon }) => {
          const isActive = chainId === chain.id
          return (
            <button
              key={chain.id}
              type="button"
              onClick={() => { void handleSwitch(chain.id) }}
              disabled={isPending}
              className={`
                flex w-full items-center gap-3 border px-4 py-3 transition-colors hover:underline hover:underline-offset-4
                ${isActive
                  ? 'border-positive/50 bg-positive/15'
                  : 'border-brand-border/25 bg-app-bg hover:border-brand-peach/60 hover:bg-surface-panel'
                }
                disabled:cursor-not-allowed disabled:opacity-50
              `}
            >
              <div className={`flex h-10 w-10 items-center justify-center ${isActive ? 'bg-positive/20' : 'bg-surface-panel'}`}>
                <span className={`material-symbols-outlined text-xl ${isActive ? 'text-positive' : 'text-content-secondary'}`}>
                  {icon}
                </span>
              </div>
              <div className="flex-1 text-left">
                <p className={`font-medium ${isActive ? 'text-positive' : 'text-content-primary'}`}>{name}</p>
                <p className="text-sm text-content-secondary">Chain ID: {chain.id}</p>
              </div>
              {isActive && (
                <span className="material-symbols-outlined text-positive">check_circle</span>
              )}
            </button>
          )
        })}
      </div>
    </Modal>
  )
}
