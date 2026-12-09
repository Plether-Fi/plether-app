import type { PerpsActionPlan } from '@plether-fi/perps-aa-client'
import { bytesToHex, isAddressEqual, keccak256, type Address, type Hex, type PublicClient, type WalletClient } from 'viem'
import { PERPS_CHAIN, PERPS_NETWORK_NAME } from '../contracts/perpsChain'
import { trackPerpsKernelOutcome } from '../analytics/perps'
import { deadlineNow, observeOnchainBlockClock, refreshDeadlineClock } from './deadlineClock'
import { BundlerRequestError, isExplicitSignatureRejection, SponsorRequestError } from './errors'
import type { ExecuteSponsoredPerpsActionInput, ExecuteSponsoredPerpsActionResult } from './execution'
import { readGasPaymentPreference, type GasPaymentMode } from './gasPaymentPreference'
import { createKernelTradingAccount, encodeKernelCalls, verifyKernelAccountAndStateAtBlock, verifyKernelTradingAccountAtBlock, type VerifiedKernelTradingAccount } from './kernelAccount'
import { kernelMainnetPaymaster, kernelSepoliaCanaryPaymaster } from './kernelDeploymentPins'
import {
  getActiveKernelAttempt, getKernelAttempt, recordKernelWalletResponse, refreshKernelAttempt, saveKernelSignedAttempt, submitKernelAttempt, withKernelOperationLane,
  type KernelAttemptScope, type KernelObservationReorgCheck, type KernelOperationAttempt,
} from './kernelOperationJournal'
import { fetchKernelManifest, isKernelGasModeReady, isKernelGatewayUnavailableError, KernelRpcError, prepareKernelCancellation, prepareKernelOperation, type KernelActionPreparation, type KernelPreparedCancellation, type KernelPreparedOperation } from './kernelRpc'
import { assertKernelActionPreparation, estimateSignedKernelWalletPayment, quoteKernelWalletPayment, readKernelWalletOutcome, type KernelWalletOutcomeReader } from './kernelWalletPayment'
import type { KernelPerpsAaDeploymentManifest } from './manifest'
import { currentReadiness, readinessBlocker, readinessMessage, refreshReadiness } from './readiness'
import { readReviewedActionState } from './reviewedActionState'
import type { KernelPerpsAaSmartAccountRuntime } from './runtimeContext'
import { hasKernelOrderSubmissionTime } from './kernelOrderDeadline'
import { readKernelBundledInclusion, type KernelBundledInclusionReader } from './kernelBundledInclusion'
import { hasPendingKernelOwnerDeposit } from './kernelMarginFunding'
import { extractOuterTxRevert, extractUserOpRevert } from './userOpRevert'
import { getPerpsContractErrorCode } from '../utils/perpsErrors'
import { isTransactionFeeCapRejected } from '../utils/transactionFailure'

export interface KernelActionQuote {
  readonly mode: GasPaymentMode
  readonly payer?: 'wallet'
  readonly maxNetworkGasWei: bigint
  readonly expiresAt: number
}

export interface KernelReviewContext {
  readonly deployed: boolean
  readonly factory?: { factory: Address; factoryData: Hex }
  readonly expectedNonce: bigint
  readonly reviewedState: string
  readonly blockNumber: bigint
  readonly blockTimestamp?: bigint
  readonly maxExecutionWindowSeconds?: bigint
}

export interface KernelRuntime {
  scope: KernelAttemptScope
  verifyAccount: () => Promise<VerifiedKernelTradingAccount & { blockHash: Hex }>
  readReviewContext?: (input: {
    action: PerpsActionPlan['kind']
    clientOrderId?: Hex
    block?: { number: bigint; hash: Hex; timestamp: bigint }
    includeExecutionWindow?: boolean
  }) => Promise<KernelReviewContext>
  quoteAction(
    action: PerpsActionPlan,
    signal?: AbortSignal,
    clientOrderId?: Hex,
    prefetchedContext?: KernelReviewContext,
  ): Promise<KernelActionQuote>
  execute(input: ExecuteSponsoredPerpsActionInput): Promise<ExecuteSponsoredPerpsActionResult>
  isObservationReorged?: KernelObservationReorgCheck
  readWalletOutcome?: KernelWalletOutcomeReader
  readBundledInclusion?: KernelBundledInclusionReader
  quoteCancellation: (original: KernelPreparedOperation, originalSignature: Hex) => Promise<KernelPreparedCancellation>
  signPrepared: (prepared: KernelPreparedOperation) => Promise<Hex>
}

interface ReviewedKernelPreparation {
  accountKey: string
  preferenceRevision: string
  action: PerpsActionPlan['kind']
  clientOrderId?: Hex
  reviewedState: string
  prepared: KernelActionPreparation
}

interface KernelVerificationHeader {
  number: bigint
  hash: Hex
  timestamp?: bigint
}

const reviewedPreparations = new WeakMap<KernelActionQuote, ReviewedKernelPreparation>()
const reviewedCancellations = new WeakMap<KernelPreparedOperation, { accountKey: string; hash: Hex }>()
const newPreparationId = () => bytesToHex(globalThis.crypto.getRandomValues(new Uint8Array(32)))

function requireFresh(prepared: KernelActionPreparation, now = deadlineNow()) {
  if (prepared.expiresAt * 1_000 <= now) throw new Error('The gas quote expired. Review a fresh quote to continue.')
}

async function waitForAttemptOutcome(attempt: KernelOperationAttempt, isObservationReorged: KernelObservationReorgCheck, readWalletOutcome: KernelWalletOutcomeReader, readBundledInclusion: KernelBundledInclusionReader) {
  const startedAt = performance.now()
  const timeout = startedAt + 75_000
  while (performance.now() < timeout) {
    let resolved: KernelOperationAttempt | undefined
    let observationVerified = false
    try {
      const saved = await getKernelAttempt(attempt.scope, attempt.prepared.userOperationHash, attempt.prepared.preparationId)
      if (saved) {
        if (saved.observedReceipt && !await isObservationReorged(saved.observedReceipt)) {
          resolved = saved
          observationVerified = true
        } else {
          resolved = await refreshKernelAttempt(saved, isObservationReorged, readWalletOutcome, readBundledInclusion)
        }
      }
    } catch {
      // Loss of status connectivity leaves the signed operation unresolved.
    }
    if (resolved) {
      if (!['sending', 'submitted'].includes(resolved.phase)) return resolved
      if (resolved.observedReceipt && (observationVerified || !await isObservationReorged(resolved.observedReceipt).catch(() => true))) {
        return resolved
      }
    }
    const elapsed = performance.now() - startedAt
    const pollDelayMs = elapsed < 6_000 ? 500 : elapsed < 20_000 ? 1_000 : 2_000
    await new Promise<void>(resolve => globalThis.setTimeout(resolve, pollDelayMs))
  }
  throw new BundlerRequestError({
    message: 'Confirm the pending Trading Account operation in Activity before submitting another action.',
    terminalStatus: 'receipt-timeout', retryable: false,
  })
}

export async function createKernelRuntime({ manifest, ownerAddress, walletClient, publicClient, payEthFromWallet = false }: {
  manifest: KernelPerpsAaDeploymentManifest
  ownerAddress: Address
  walletClient: WalletClient
  publicClient: PublicClient
  payEthFromWallet?: boolean
}): Promise<KernelPerpsAaSmartAccountRuntime> {
  const { profile, readiness } = manifest.kernel
  if (publicClient.chain?.id !== profile.chainId || walletClient.chain?.id !== profile.chainId ||
      !walletClient.account || !isAddressEqual(walletClient.account.address, ownerAddress)) {
    throw new Error('The connected wallet does not match this Kernel deployment')
  }
  const requireRecentTimestamp = (timestamp: bigint) => {
    if (typeof timestamp !== 'bigint' || timestamp <= 0n) {
      throw new Error(`The latest ${PERPS_NETWORK_NAME} block is unavailable. Check the Trading Account again.`)
    }
    if (manifest.kernel.gatewayUnavailable === true) {
      if (typeof observeOnchainBlockClock === 'function') {
        observeOnchainBlockClock(timestamp)
      }
      return
    }
    const now = BigInt(Math.floor(deadlineNow() / 1_000))
    if (timestamp < now - 30n || timestamp > now + 60n) {
      throw new Error(`The latest ${PERPS_NETWORK_NAME} block is unavailable. Check the Trading Account again.`)
    }
  }
  const checkBlock = async ({ number, hash, timestamp }: KernelVerificationHeader) => {
    const block = await publicClient.getBlock({ blockNumber: number })
    if (block.number !== number || block.hash.toLowerCase() !== hash.toLowerCase() ||
        (timestamp !== undefined && block.timestamp !== timestamp)) {
      throw new Error('The Kernel verification block changed. Check the Trading Account again.')
    }
    if (timestamp !== undefined) requireRecentTimestamp(timestamp)
  }
  const latestBlock = async () => {
    const block = await publicClient.getBlock({ blockTag: 'latest' })
    if (typeof block.number !== 'bigint' || block.number < 1n || !/^0x[0-9a-fA-F]{64}$/.test(block.hash)) {
      throw new Error(`The latest ${PERPS_NETWORK_NAME} block is unavailable. Check the Trading Account again.`)
    }
    requireRecentTimestamp(block.timestamp)
    return block
  }
  const verifyAt = async (block: KernelVerificationHeader, expectedAddress: Address) => {
    const verified = await verifyKernelTradingAccountAtBlock(publicClient, profile, ownerAddress, block.number, expectedAddress)
    await checkBlock(block)
    return { ...verified, blockHash: block.hash }
  }
  const initialBlock = await latestBlock()
  const account = await createKernelTradingAccount(publicClient, profile, {
    address: ownerAddress,
    signMessage: ({ message }) => walletClient.signMessage({ account: ownerAddress, message }),
  }, initialBlock.number)
  await verifyAt(initialBlock, account.address)
  const scope = { deployment: profile.deployment, chainId: profile.chainId, entryPoint: profile.entryPoint, sender: account.address }
  const preferenceScope = { deployment: scope.deployment, chainId: scope.chainId, ownerAddress, sender: scope.sender }
  const accountKey = JSON.stringify([profile, manifest.kernel.paymaster, ownerAddress.toLowerCase(), account.address.toLowerCase(), payEthFromWallet])

  const verifyAccount = async () => verifyAt(await latestBlock(), scope.sender)
  const readReviewContext: NonNullable<KernelRuntime['readReviewContext']> = async ({
    action: actionKind,
    clientOrderId,
    block: pinnedBlock,
    includeExecutionWindow,
  }) => {
    const block = pinnedBlock ?? await latestBlock()
    if (pinnedBlock) requireRecentTimestamp(block.timestamp)
    const verified = await verifyKernelAccountAndStateAtBlock(
      publicClient,
      profile,
      manifest,
      ownerAddress,
      scope.sender,
      block.number,
      { action: actionKind, clientOrderId, includeExecutionWindow },
    )
    return {
      deployed: verified.deployed,
      factory: verified.deployed ? undefined : account.factoryArgs,
      expectedNonce: verified.expectedNonce,
      reviewedState: verified.reviewedState,
      blockNumber: block.number,
      blockTimestamp: block.timestamp,
      maxExecutionWindowSeconds: verified.maxExecutionWindowSeconds,
    }
  }
  const assertConnectedOwner = async () => {
    const [addresses, chainId] = await Promise.all([walletClient.getAddresses(), walletClient.getChainId()])
    const selected = addresses.at(0)
    if (chainId !== scope.chainId || !selected || !isAddressEqual(selected, ownerAddress)) {
      throw new Error(`Reconnect the Trading Account owner on ${PERPS_NETWORK_NAME} before approving`)
    }
  }
  const requireNonce = async (expectedNonce: bigint) => {
    const block = await latestBlock()
    const nonce = await account.getNonce({ blockNumber: block.number })
    await checkBlock(block)
    if (nonce !== expectedNonce) throw new Error('The Trading Account nonce changed. Review a fresh quote to continue.')
  }
  const isObservationReorged: KernelObservationReorgCheck = async ({ receipt }) => {
    const block = await publicClient.getBlock({ blockNumber: receipt.blockNumber })
    return block.number === receipt.blockNumber && /^0x[0-9a-fA-F]{64}$/.test(block.hash) &&
      block.hash.toLowerCase() !== receipt.blockHash.toLowerCase()
  }
  const sign = async (
    prepared: KernelActionPreparation,
    beforePrompt?: () => void,
    options?: { skipPreSignVerification?: boolean },
  ) => {
    assertKernelActionPreparation(prepared)
    if (!options?.skipPreSignVerification) {
      await Promise.all([assertConnectedOwner(), requireNonce(prepared.operation.nonce)])
    }
    requireFresh(prepared)
    beforePrompt?.()
    return account.signUserOperation(prepared.operation)
  }
  const readWalletOutcome = (attempt: KernelOperationAttempt) => readKernelWalletOutcome(publicClient, attempt)
  const readBundledInclusion = (attempt: KernelOperationAttempt) => readKernelBundledInclusion(publicClient, attempt)

  const kernel: KernelRuntime = {
    scope,
    verifyAccount,
    readReviewContext,
    isObservationReorged,
    readWalletOutcome,
    readBundledInclusion,
    quoteAction: async (action, signal, clientOrderId, prefetchedContext) => {
      if (!isAddressEqual(action.account, scope.sender)) throw new Error('The action belongs to a different Trading Account')
      const { mode, revision } = readGasPaymentPreference(preferenceScope)
      if (!isKernelGasModeReady(readiness, mode, payEthFromWallet)) {
        const error = new KernelRpcError('PAYMENT_MODE_UNAVAILABLE', mode === 'sponsored'
          ? 'Plether gas sponsorship is unavailable. Open Trading Account activity to change the gas setting.'
          : 'Paying with ETH is unavailable for this Trading Account.', true)
        trackPerpsKernelOutcome({ mode, outcome: 'quote_failed', error })
        throw error
      }
      const callData = encodeKernelCalls(action.calls)
      const { factory, expectedNonce, reviewedState } = prefetchedContext ?? await readReviewContext({
        action: action.kind,
        clientOrderId,
      })
      if (await getActiveKernelAttempt(scope, { mode, nonce: expectedNonce })) {
        throw new Error('Resolve the pending operation in Trading Account activity before getting a new gas quote')
      }
      signal?.throwIfAborted()
      let prepared: KernelActionPreparation
      try {
        const intent = { mode, sender: scope.sender, callData, preparationId: newPreparationId(), expectedNonce, ...factory }
        prepared = mode === 'eth' && payEthFromWallet
          ? await quoteKernelWalletPayment(publicClient, ownerAddress, intent,
            action.kind === 'place-order' || action.kind === 'place-protected-order' || action.kind === 'cancel-protection-and-close')
          : await prepareKernelOperation(manifest.kernel, intent, signal)
      } catch (error) {
        if (!signal?.aborted) trackPerpsKernelOutcome({ mode, outcome: 'quote_failed', error })
        throw error
      }
      signal?.throwIfAborted()
      const current = readGasPaymentPreference(preferenceScope)
      if (mode !== current.mode || revision !== current.revision) throw new Error('The gas setting changed. Review a fresh quote to continue.')
      const quote = Object.freeze({ mode, ...(prepared.transport === 'wallet' ? { payer: 'wallet' as const } : {}),
        maxNetworkGasWei: prepared.maxNetworkGasWei, expiresAt: prepared.expiresAt })
      reviewedPreparations.set(quote, { accountKey, preferenceRevision: revision, action: action.kind, clientOrderId, reviewedState, prepared })
      trackPerpsKernelOutcome({ mode, outcome: 'quote_ready' })
      return quote
    },
    execute: async input => {
      const { action, kernelQuote, onStatus } = input
      const review = kernelQuote && reviewedPreparations.get(kernelQuote)
      if (!isAddressEqual(input.ownerAddress, ownerAddress) || !isAddressEqual(action.account, scope.sender) ||
          review?.accountKey !== accountKey || review.action !== action.kind ||
          review.clientOrderId !== input.orderRequestV3?.clientOrderId ||
          review.prepared.operation.callData.toLowerCase() !== encodeKernelCalls(action.calls)) {
        throw new Error('Review the gas fee for this Trading Account action before approving')
      }
      const { prepared } = review
      const requirePreference = () => {
        const current = readGasPaymentPreference(preferenceScope)
        if (current.mode !== prepared.mode || current.revision !== review.preferenceRevision) {
          throw new Error('The gas setting changed. Review a fresh quote to continue.')
        }
      }
      const requireReviewedState = async () => {
        const current = await readReviewedActionState(publicClient, manifest, scope.sender, { action: action.kind, clientOrderId: review.clientOrderId })
        if (current !== review.reviewedState) throw new Error('The reviewed position or protection changed. Review a new transaction.')
      }
      const requireOrderSubmissionTime = (now: number) => {
        if (!hasKernelOrderSubmissionTime(input.orderRequestV3?.submitBy, now)) {
          throw Object.assign(
            new Error('The order deadline is too close. Review a fresh order before approving.'),
            { reason: 'DEADLINE_TOO_CLOSE' }
          )
        }
      }
      const attempt = await withKernelOperationLane(scope, async () => {
        requirePreference()
        const isWalletTransport = prepared.transport === 'wallet'
        const readinessAction = input.orderRequestV3 ? (input.orderRequestV3.isClose ? 'close' : 'open') : input.protectionIntent ? 'protection' : 'deposit'
        const activePaymaster = profile.chainId === 421614 ? kernelSepoliaCanaryPaymaster : kernelMainnetPaymaster
        const pinnedSponsoredPaymaster =
          prepared.mode === 'sponsored' &&
          activePaymaster &&
          prepared.operation.paymaster &&
          isAddressEqual(prepared.operation.paymaster, activePaymaster.address)
            ? activePaymaster
            : undefined
        // Run independent pre-sign checks concurrently and pin both nonce and
        // paymaster bytecode verification to a single checked latest block.
        const [readinessRes, reviewedStateRes, manifestRes, ownerRes, chainStateRes] = await Promise.allSettled([
          refreshReadiness(),
          requireReviewedState(),
          isWalletTransport ? fetchKernelManifest(undefined, 4_000) : fetchKernelManifest(),
          assertConnectedOwner(),
          (async () => {
            const block = await latestBlock()
            const [nonce, paymasterCode] = await Promise.all([
              account.getNonce({ blockNumber: block.number }),
              pinnedSponsoredPaymaster
                ? publicClient.getBytecode({ address: pinnedSponsoredPaymaster.address, blockNumber: block.number })
                : Promise.resolve(undefined),
            ])
            await checkBlock(block)
            return { nonce, paymasterCode }
          })(),
        ])
        if (readinessRes.status === 'rejected') throw readinessRes.reason
        const blocker = readinessBlocker(currentReadiness(), readinessAction, undefined, true)
        if (blocker) throw new SponsorRequestError({ reason: blocker.reason, message: readinessMessage(blocker.reason), retryable: true })
        if (reviewedStateRes.status === 'rejected') throw reviewedStateRes.reason
        requirePreference()
        if (manifestRes.status === 'rejected') {
          // For direct Pay-from-wallet operations, tolerate unplanned gateway
          // outages while still failing closed on explicit invalid responses.
          if (!isWalletTransport || !isKernelGatewayUnavailableError(manifestRes.reason)) {
            throw manifestRes.reason
          }
        } else {
          const currentManifest = manifestRes.value
          if (currentManifest.profile.deployment !== scope.deployment ||
              !isKernelGasModeReady(currentManifest.readiness, prepared.mode, isWalletTransport)) {
            throw new KernelRpcError('PAYMENT_MODE_UNAVAILABLE', 'The reviewed gas payment mode is unavailable. Review the gas fee again.', true)
          }
          if (prepared.mode === 'sponsored') {
            const { paymaster } = currentManifest
            if (!paymaster || !pinnedSponsoredPaymaster || !isAddressEqual(paymaster, pinnedSponsoredPaymaster.address)) {
              throw new Error('The sponsorship contract changed. Review a fresh quote to continue.')
            }
          }
        }
        if (chainStateRes.status === 'rejected') throw chainStateRes.reason
        if (prepared.mode === 'sponsored') {
          const { paymasterCode } = chainStateRes.value
          if (!paymasterCode || keccak256(paymasterCode) !== pinnedSponsoredPaymaster?.codeHash) {
            throw new Error('The sponsorship contract does not match this Kernel deployment.')
          }
        }
        if (ownerRes.status === 'rejected') throw ownerRes.reason
        if (chainStateRes.value.nonce !== prepared.operation.nonce) {
          throw new Error('The Trading Account nonce changed. Review a fresh quote to continue.')
        }
        const signature = await sign(prepared, () => {
          requirePreference()
          requireOrderSubmissionTime(deadlineNow())
          onStatus?.('awaiting-signature')
        }, { skipPreSignVerification: true })
        const refreshClockForExecution = async () => {
          try {
            return await refreshDeadlineClock()
          } catch (error) {
            if (!isWalletTransport) throw error
            const block = await publicClient.getBlock({ blockTag: 'latest' })
            if (typeof block.timestamp !== 'bigint' || block.timestamp <= 0n) throw error
            return typeof observeOnchainBlockClock === 'function'
              ? observeOnchainBlockClock(block.timestamp)
              : { now: () => Number(block.timestamp) * 1_000 }
          }
        }
        const [clock] = await Promise.all([
          refreshClockForExecution(),
          requireReviewedState(),
          requireNonce(prepared.operation.nonce),
        ])
        const now = clock.now()
        requirePreference()
        requireFresh(prepared, now)
        requireOrderSubmissionTime(now)
        const walletTransaction = isWalletTransport
          ? await estimateSignedKernelWalletPayment(publicClient, ownerAddress, prepared, signature)
          : undefined
        let walletSubmission
        if (walletTransaction) {
          if (await hasPendingKernelOwnerDeposit(scope, ownerAddress)) {
            throw new Error('Verify your pending Owner Wallet USDG deposit before sending another wallet transaction.')
          }
          const [block, nonce] = await Promise.all([latestBlock(), publicClient.getTransactionCount({ address: ownerAddress, blockTag: 'pending' })])
          await Promise.all([assertConnectedOwner(), requireNonce(prepared.operation.nonce), requireReviewedState()])
          requirePreference()
          requireFresh(prepared)
          requireOrderSubmissionTime(deadlineNow())
          walletSubmission = { fromBlock: block.number, nonce }
        }
        onStatus?.('journaling')
        const stored = await saveKernelSignedAttempt({ scope, ownerAddress, action: action.kind, prepared, signature,
          walletSubmission,
          orderRequestV3: input.orderRequestV3, protectionIntent: input.protectionIntent,
          authorizationToken: input.authorizationTokenToClearOnConfirmation,
          authorizationNonce: input.authorizationNonceToClearOnConfirmation,
        })
        onStatus?.('submitting')
        try {
          if (walletTransaction && walletSubmission) {
            let transactionHash
            try {
              transactionHash = await walletClient.sendTransaction({ ...walletTransaction, nonce: walletSubmission.nonce, chain: PERPS_CHAIN })
            } catch (error) {
              if (isExplicitSignatureRejection(error) || isTransactionFeeCapRejected(error)) {
                await recordKernelWalletResponse(stored)
                return { ...stored, phase: 'discarded' as const, discardCause: error }
              }
              throw error
            }
            await recordKernelWalletResponse(stored, transactionHash)
          } else {
            await submitKernelAttempt(stored)
          }
        } catch (error) {
          trackPerpsKernelOutcome({ mode: prepared.mode, outcome: 'submission_unknown', error })
          throw new BundlerRequestError({ message: 'Check Trading Account activity for the signed operation before trying again.',
            terminalStatus: 'submission-unknown', retryable: false, cause: error })
        }
        return { ...stored, phase: 'submitted' as const, discardCause: undefined }
      }, { mode: prepared.mode, nonce: prepared.operation.nonce })
      if (attempt.phase === 'discarded') {
        if (attempt.discardCause && isTransactionFeeCapRejected(attempt.discardCause)) {
          throw attempt.discardCause instanceof Error
            ? attempt.discardCause
            : new Error('The wallet transaction gas fee cap was too low. Retry with updated gas settings.')
        }
        throw Object.assign(
          new Error('The wallet transaction was declined.', { cause: attempt.discardCause }),
          { reason: 'WALLET_DECLINED' }
        )
      }
      onStatus?.('confirming')
      const settled = await waitForAttemptOutcome(attempt, isObservationReorged, readWalletOutcome, readBundledInclusion)
      const deploymentReceipt = settled.phase === 'included' ? settled.receipt
        : settled.observedReceipt?.success ? settled.observedReceipt : undefined
      if (deploymentReceipt && prepared.operation.factory !== undefined) {
        const { blockNumber, blockHash } = deploymentReceipt.receipt
        try {
          const verified = await verifyAt({ number: blockNumber, hash: blockHash }, scope.sender)
          if (!verified.deployed) throw new Error('The expected Kernel account was not deployed')
        } catch (error) {
          throw new BundlerRequestError({ reason: 'ACCOUNT_NOT_TRUSTED', retryable: false, cause: error,
            message: 'The operation was included. Plether could not verify the Trading Account deployment. Check Activity before another action.' })
        }
      }
      const receipt = settled.phase === 'included' ? settled.receipt : settled.observedReceipt
      if (!receipt?.success || receipt.receipt.status !== 'success') {
        const reverted = settled.phase === 'included' || settled.phase === 'wallet_failed' || settled.observedReceipt !== undefined
        const transactionHash = receipt?.receipt.transactionHash ?? settled.outerReceipt?.transactionHash
        let extracted = receipt && reverted
          ? extractUserOpRevert(receipt, { callGasLimit: prepared.operation.callGasLimit })
          : undefined
        if (!extracted && settled.phase === 'wallet_failed' && settled.outerReceipt) {
          extracted = await extractOuterTxRevert(publicClient, settled.outerReceipt)
        }
        const contractError = extracted?.revertData ? getPerpsContractErrorCode(extracted.revertData) : undefined
        throw new BundlerRequestError({
          message: reverted
            ? extracted?.isOutOfGasLikely
              ? 'The Trading Account operation ran out of gas onchain. Check Activity for its gas charge and review a fresh action.'
              : 'The Trading Account operation reverted onchain. See its gas charge in Activity.'
            : 'The Trading Account operation closed without executing this action. Check Activity for the outcome.',
          terminalStatus: reverted ? 'execution-reverted' : settled.phase === 'sponsorship_expired' ? 'expired' : 'replaced',
          retryable: false,
          ...(reverted ? {
            onchainIncluded: true,
            transactionHash,
            userOperationHash: prepared.userOperationHash,
            revertData: extracted?.revertData,
            revertSelector: extracted?.revertSelector,
            revertSource: extracted?.source,
            contractError,
            isOutOfGasLikely: extracted?.isOutOfGasLikely,
            failedOpReason: extracted?.failedOpReason,
          } : {
            onchainIncluded: false,
            userOperationHash: prepared.userOperationHash,
          }),
        })
      }
      const result = { userOperationHash: prepared.userOperationHash, receipt, transactionHash: receipt.receipt.transactionHash }
      try {
        input.onIncluded?.(result)
      } catch {
        // The verified receipt is already saved even if an optional UI consumer fails.
      }
      onStatus?.('confirmed')
      return result
    },
    quoteCancellation: async (original, originalSignature) => {
      if (!isAddressEqual(original.operation.sender, scope.sender)) throw new Error('The pending operation belongs to a different Trading Account')
      const { factory, expectedNonce } = await readReviewContext({ action: 'settle-claim' })
      if (expectedNonce !== original.operation.nonce) throw new Error('The original operation nonce has changed. Check Activity before requesting cancellation.')
      const response = await prepareKernelCancellation(manifest.kernel, original, { preparationId: newPreparationId(), originalSignature, ...factory })
      const quote = Object.freeze({ ...response, operation: Object.freeze(response.operation) })
      reviewedCancellations.set(quote, { accountKey, hash: quote.userOperationHash })
      return quote
    },
    signPrepared: async prepared => {
      const review = reviewedCancellations.get(prepared)
      if (review?.accountKey !== accountKey || review.hash !== prepared.userOperationHash) {
        throw new Error('Review the cancellation fee before approving')
      }
      const signature = await sign(prepared)
      await requireNonce(prepared.operation.nonce)
      return signature
    },
  }
  return {
    chainId: scope.chainId, ownerAddress, factoryAddress: profile.factory,
    accountVersion: profile.accountVersion, accountIndex: '0', manifestVersion: manifest.version,
    smartAccount: { accountAddress: scope.sender, entryPoint: scope.entryPoint },
    gasPayment: {
      scope: preferenceScope,
      readiness,
      ...(payEthFromWallet ? { paysEthFromWallet: true } : {}),
      ...(manifest.kernel.gatewayUnavailable ? { gatewayUnavailable: true } : {}),
    }, kernel,
    readReviewedActionState: input => readReviewedActionState(publicClient, manifest, scope.sender, input),
  }
}
