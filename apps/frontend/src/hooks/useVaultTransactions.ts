import { useCallback } from 'react'
import { type Address } from 'viem'
import { getAccount } from '@wagmi/core'
import { useConfig, usePublicClient, useWriteContract } from 'wagmi'
import { trackVaultsEvent } from '../analytics/perps'
import { ERC20_ABI, TRANCHE_VAULT_READ_ABI } from '../contracts/abis'
import {
  PERPS_SETTLEMENT_TOKEN_LABEL,
  PERPS_RELEASE_IS_DEPLOYED,
  PERPS_ARBITRUM_SEPOLIA,
  PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
} from '../contracts/perpsAddresses'
import { PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import { useTransactionSequence, type TransactionStep } from './useTransactionSequence'

interface UseVaultTransactionsOptions {
  vaultAddress: Address
  allowance?: bigint
  onSuccess?: () => void
  showTransactionModal?: boolean
}

export function useVaultTransactions({
  vaultAddress,
  allowance,
  onSuccess,
  showTransactionModal = true,
}: UseVaultTransactionsOptions) {
  const config = useConfig()
  const publicClient = usePublicClient({ chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID })
  const { writeContractAsync } = useWriteContract()
  const sequence = useTransactionSequence()

  const requireTransactionContext = useCallback((expectedAddress: Address | undefined) => {
    if (!PERPS_RELEASE_IS_DEPLOYED) throw new Error('The perps vault release is prepared and has not been deployed.')
    const currentAccount = getAccount(config)
    if (!currentAccount.address) {
      throw new Error('Connect a wallet before submitting a vault transaction.')
    }
    if (expectedAddress?.toLowerCase() !== currentAccount.address.toLowerCase()) {
      throw new Error('The connected wallet account changed. Restart the vault action.')
    }
    if (currentAccount.chainId !== PERPS_ARBITRUM_SEPOLIA_CHAIN_ID) {
      throw new Error(`Switch to ${PERPS_NETWORK_NAME} before submitting a vault transaction.`)
    }
    return { address: currentAccount.address, publicClient }
  }, [config, publicClient])

  const requestDeposit = useCallback((amount: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: `Queueing ${PERPS_SETTLEMENT_TOKEN_LABEL} for Plether Vault`,
      type: 'supply',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => {
        const steps: TransactionStep[] = []

        if (allowance === undefined || allowance < amount) {
          steps.push({
            label: `Approve ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
            action: async () => {
              const context = requireTransactionContext(expectedAddress)
              await context.publicClient.simulateContract({
                account: context.address,
                address: PERPS_ARBITRUM_SEPOLIA.settlementToken,
                abi: ERC20_ABI,
                functionName: 'approve',
                args: [vaultAddress, amount],
              })
              return writeContractAsync({
                account: context.address,
                chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
                address: PERPS_ARBITRUM_SEPOLIA.settlementToken,
                abi: ERC20_ABI,
                functionName: 'approve',
                args: [vaultAddress, amount],
              })
            },
          })
        }

        steps.push({
          label: 'Queue deposit',
          action: async () => {
            const context = requireTransactionContext(expectedAddress)
            const request = {
              account: context.address,
              address: vaultAddress,
              abi: TRANCHE_VAULT_READ_ABI,
              functionName: 'requestDeposit',
              args: [amount, context.address],
            } as const
            await context.publicClient.simulateContract(request)
            // Estimate inside the deposit step, after approval has confirmed,
            // and repeat on retry. Wallet estimates have exhausted their gas
            // limits on these calls; allow 50% headroom, rounded up, for changes
            // between estimation and execution instead of fixing a gas ceiling.
            const estimatedGas = await context.publicClient.estimateContractGas(request)
            const gas = estimatedGas + (estimatedGas + 1n) / 2n
            requireTransactionContext(expectedAddress)
            return writeContractAsync({
              ...request,
              chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
              gas,
            })
          },
        })

        return steps
      },
      onSuccess: () => {
        // The request is confirmed. Share allocation happens in a later epoch.
        trackVaultsEvent('deposit queued')
        onSuccess?.()
      },
    })
  }, [allowance, config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const requestRedeem = useCallback((shares: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Queueing a Plether Vault withdrawal',
      type: 'withdraw',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: 'Queue withdrawal',
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'requestRedeem',
            args: [shares, context.address, context.address],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'requestRedeem',
            args: [shares, context.address, context.address],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const requestRedeemFromClaimableDeposit = useCallback((depositRequestId: bigint, shares: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Queueing claimable Plether Vault shares for withdrawal',
      type: 'withdraw',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: 'Queue withdrawal',
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'requestRedeemFromClaimableDeposit',
            args: [depositRequestId, shares, context.address],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'requestRedeemFromClaimableDeposit',
            args: [depositRequestId, shares, context.address],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const cancelPendingDeposit = useCallback((requestId: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Cancelling queued vault deposit',
      type: 'withdraw',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: `Recover ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'cancelPendingDeposit',
            args: [requestId],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'cancelPendingDeposit',
            args: [requestId],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const cancelRedeemRequest = useCallback((requestId: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Cancelling queued vault withdrawal',
      type: 'supply',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: 'Cancel withdrawal',
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'cancelRedeemRequest',
            args: [requestId, context.address, context.address],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'cancelRedeemRequest',
            args: [requestId, context.address, context.address],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const claimDepositShares = useCallback((requestId: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Claiming Plether Vault shares',
      type: 'supply',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: 'Claim shares',
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimDepositShares',
            args: [requestId],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimDepositShares',
            args: [requestId],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const claimRedeem = useCallback((requestId: bigint, shares: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Claiming funded vault withdrawal',
      type: 'withdraw',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: `Claim ${PERPS_SETTLEMENT_TOKEN_LABEL}`,
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimRedeem',
            args: [requestId, shares, context.address, context.address],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimRedeem',
            args: [requestId, shares, context.address, context.address],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  const claimRedeemRefund = useCallback((requestId: bigint) => {
    const expectedAddress = getAccount(config).address
    void sequence.execute({
      title: 'Reclaiming unfunded vault shares',
      type: 'supply',
      showModal: showTransactionModal,
      buildSteps: (): TransactionStep[] => [{
        label: 'Reclaim shares',
        action: async () => {
          const context = requireTransactionContext(expectedAddress)
          await context.publicClient.simulateContract({
            account: context.address,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimRedeemRefund',
            args: [requestId, context.address, context.address],
          })
          return writeContractAsync({
            account: context.address,
            chainId: PERPS_ARBITRUM_SEPOLIA_CHAIN_ID,
            address: vaultAddress,
            abi: TRANCHE_VAULT_READ_ABI,
            functionName: 'claimRedeemRefund',
            args: [requestId, context.address, context.address],
          })
        },
      }],
      onSuccess,
    })
  }, [config, onSuccess, requireTransactionContext, sequence, showTransactionModal, vaultAddress, writeContractAsync])

  return {
    requestDeposit,
    requestRedeem,
    requestRedeemFromClaimableDeposit,
    cancelPendingDeposit,
    cancelRedeemRequest,
    claimDepositShares,
    claimRedeem,
    claimRedeemRefund,
    isRunning: sequence.isRunning,
    isSuccess: sequence.isSuccess,
    isError: sequence.isError,
    status: sequence.status,
    phase: sequence.phase,
    steps: sequence.steps,
    currentStepIndex: sequence.currentStepIndex,
    hash: sequence.hash,
    error: sequence.error,
    reset: sequence.reset,
  }
}
