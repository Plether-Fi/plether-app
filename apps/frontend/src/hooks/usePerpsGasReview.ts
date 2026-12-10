import { useCallback, useLayoutEffect, useMemo, useRef, useState } from 'react'
import { readGasPaymentPreference, useGasPaymentPreference } from '../perps-aa/gasPaymentPreference'
import { deadlineNow } from '../perps-aa/deadlineClock'
import { isKernelGasModeReady } from '../perps-aa/kernelRpc'
import type { KernelActionQuote } from '../perps-aa/kernelRuntime'
import { usePerpsAaRuntime } from '../perps-aa/runtimeContext'
import { usePerpsUiStore } from '../stores/perpsUiStore'

export function usePerpsGasReview() {
  const runtime = usePerpsAaRuntime()
  const payment = runtime?.gasPayment
  const preference = useGasPaymentPreference(payment?.scope)
  const ownerAddress = runtime?.ownerAddress
  const kernelScope = runtime?.kernel.scope
  const available = payment
    ? isKernelGasModeReady(payment.readiness, preference.mode, payment.paysEthFromWallet)
    : undefined
  const paysEthFromWallet = payment?.paysEthFromWallet
  const gatewayUnavailable = payment?.gatewayUnavailable === true
  const paymentScope = payment?.scope
  const openActivity = useCallback(() => {
    if (!paymentScope || !ownerAddress) return
    const { chainId, sender } = paymentScope
    usePerpsUiStore.getState().requestActivity({ chainId, accountAddress: sender, ownerAddress })
  }, [paymentScope, ownerAddress])
  return useMemo(() => (paymentScope && kernelScope && available !== undefined ? {
    preference,
    paymentScope,
    openActivity,
    available,
    paysEthFromWallet,
    gatewayUnavailable,
    kernelScope,
    chainId: paymentScope.chainId,
    deployment: paymentScope.deployment,
    sender: paymentScope.sender,
  } : undefined), [available, gatewayUnavailable, kernelScope, openActivity, paymentScope, paysEthFromWallet, preference])
}

export type PerpsGasReviewView = ReturnType<typeof usePerpsGasReview>

export function kernelQuoteIsFresh(quote: KernelActionQuote): boolean {
  try {
    return quote.expiresAt * 1_000 > deadlineNow()
  } catch {
    return false
  }
}

export class KernelGasReviewCancelled extends Error {
  constructor() {
    super('Network gas review cancelled.')
    this.name = 'KernelGasReviewCancelled'
  }
}

interface PendingApproval {
  quote: KernelActionQuote
  scope: string
  resolve: () => void
  reject: (cause: Error) => void
}

function approvalMatches(gas: PerpsGasReviewView, quote: KernelActionQuote): boolean {
  if (!gas?.available || gas.preference.mode !== quote.mode) return false
  const current = readGasPaymentPreference(gas.paymentScope)
  return current.mode === quote.mode && current.revision === gas.preference.revision
}

export function useKernelGasApproval(gas: PerpsGasReviewView, options?: { autoConfirm?: boolean; blocked?: boolean }) {
  const scope = gas && [gas.chainId, gas.deployment, gas.sender, gas.preference.revision].join(':')
  const autoConfirm = options?.autoConfirm === true
  const blocked = options?.blocked === true
  const paysFromWallet = gas?.preference.mode === 'eth' && gas.paysEthFromWallet === true
  const [pending, setPending] = useState<PendingApproval>()
  const active = useRef<PendingApproval>(undefined)
  const mounted = useRef(false)
  const current = useRef({ gas, scope, blocked })
  const cancel = useCallback(() => {
    const approval = active.current
    if (!approval) return
    active.current = undefined
    approval.reject(new KernelGasReviewCancelled())
    setPending(undefined)
  }, [])
  useLayoutEffect(() => {
    mounted.current = true
    return () => {
      mounted.current = false
      active.current?.reject(new KernelGasReviewCancelled())
      active.current = undefined
    }
  }, [])
  useLayoutEffect(() => {
    current.current = { gas, scope, blocked }
    const approval = active.current
    if (approval && (approval.scope !== scope || !approvalMatches(gas, approval.quote))) {
      queueMicrotask(() => {
        if (active.current === approval) cancel()
      })
    }
  }, [blocked, cancel, gas, scope])
  const review = useCallback(async (quote: KernelActionQuote) => {
    const { gas, scope: currentScope, blocked: currentBlocked } = current.current
    if (!mounted.current || currentBlocked || scope === undefined || scope !== currentScope || active.current ||
        !approvalMatches(gas, quote) || paysFromWallet !== (quote.payer === 'wallet') ||
        (quote.mode === 'eth' && paysFromWallet !== (gas?.paysEthFromWallet === true))) {
      throw new KernelGasReviewCancelled()
    }
    if (!kernelQuoteIsFresh(quote)) {
      throw new Error('The network gas quote expired. Try again for a fresh quote.')
    }
    if (autoConfirm || paysFromWallet) return
    return new Promise<void>((resolve, reject) => {
      const approval = { quote, scope, resolve, reject }
      active.current = approval
      setPending(approval)
    })
  }, [autoConfirm, paysFromWallet, scope])
  const confirm = useCallback(() => {
    const approval = active.current
    if (!approval) return
    const { gas: currentGas, scope: currentScope } = current.current
    if (approval.scope !== currentScope || !approvalMatches(currentGas, approval.quote)) {
      cancel()
      return
    }
    if (!kernelQuoteIsFresh(approval.quote)) {
      active.current = undefined
      approval.reject(new Error('The network gas quote expired or changed. Review again to continue.'))
      setPending(undefined)
      return
    }
    active.current = undefined
    approval.resolve()
    setPending(undefined)
  }, [cancel])
  const quote = pending && pending.scope === scope ? pending.quote : undefined
  const canConfirm = quote !== undefined && gas?.available === true && gas.preference.mode === quote.mode
  const requiresConfirmation = gas !== undefined && !autoConfirm && !paysFromWallet
  return useMemo(
    () => ({ quote, canConfirm, requiresConfirmation, review, confirm, cancel }),
    [quote, canConfirm, requiresConfirmation, review, confirm, cancel]
  )
}
