import { englishMessages } from '.'
import type { StatusTone } from '../../components/StatusPill'
import type { SponsoredStatusResponse } from '../../api/sponsored'
export function deriveSponsoredBanner(data: SponsoredStatusResponse, i18n = englishMessages): {
  tone: StatusTone
  label: string
  note: string
} {
  if (!data.configured) {
    return {
      tone: 'unknown',
      label: i18n.t('sponsored.sponsorshipNotConfigured'),
      note: i18n.t('sponsored.noKernelV4PaymasterSponsorshipBackend'),
    }
  }

  const stackLabel = i18n.t('sponsored.kernelAaEntrypointV', { entryPointVersion: data.entryPointVersion ?? '0.9' })

  if (data.gate.status === 'disabled') {
    return {
      tone: 'unknown',
      label: i18n.t('sponsored.sponsorshipDisabled'),
      note: i18n.t('sponsored.paymasterIssuanceFlagIsTurnedOff', { stackLabel }),
    }
  }

  if (data.gate.status === 'paused') {
    const detail = data.gate.paymasterOnchainPaused
      ? i18n.t('sponsored.paymasterContractPausedOnChain')
      : data.gate.pausedReason ?? i18n.t('sponsored.issuanceKillSwitchEngaged')
    return {
      tone: 'blocked',
      label: i18n.t('sponsored.sponsorshipPaused'),
      note: `${stackLabel} · ${detail}`,
    }
  }

  if (data.paymaster.depositHealthy === false) {
    return {
      tone: 'blocked',
      label: i18n.t('sponsored.lowPaymasterDeposit'),
      note: i18n.t('sponsored.entrypointBalanceIsBelowSafetyFloor', { stackLabel }),
    }
  }

  if (data.gate.status === 'degraded' || !data.reconciler.fresh || !data.bundler.reachable) {
    const reasons: string[] = []
    if (!data.reconciler.fresh) reasons.push(i18n.t('sponsored.aaReconcilerLag'))
    if (!data.bundler.reachable) reasons.push(i18n.t('sponsored.altoBundlerUnreachable'))
    else if (!data.bundler.entryPointSupported) reasons.push(i18n.t('sponsored.entrypointUnsupportedOnBundler'))
    return {
      tone: 'degraded',
      label: i18n.t('sponsored.sponsorshipDegraded'),
      note: `${stackLabel} · ${reasons.length > 0 ? reasons.join(' · ') : i18n.t('sponsored.verificationTelemetryIncomplete')}`,
    }
  }

  if (data.paymaster.altoFundingState === 'blocked') {
    return {
      tone: 'blocked',
      label: i18n.t('sponsored.altoExecutorLowEth'),
      note: i18n.t('sponsored.bundlerExecutorReports', {
        stackLabel,
        altoFundingReason: data.paymaster.altoFundingReason,
      }),
    }
  }

  if (data.paymaster.altoFundingReason === 'FUNDING_LOW') {
    return {
      tone: 'degraded',
      label: i18n.t('sponsored.issuingAltoEthLow'),
      note: i18n.t('sponsored.rollout', { stackLabel, rolloutMode: i18n.code(data.gate.rolloutMode) }),
    }
  }

  return {
    tone: 'live',
    label: data.gate.rolloutMode === 'canary' ? i18n.t('sponsored.issuingCanary') : i18n.t('sponsored.issuingLive'),
    note: i18n.t('sponsored.reconcilerFreshAltoBundlerReady', { stackLabel }),
  }
}

export function altoFundingPill(
  state: string,
  reason: string, i18n = englishMessages
): { tone: StatusTone; label: string } {
  if (state === 'blocked' || reason === 'WORKER_INSUFFICIENT_FUNDS') {
    return { tone: 'blocked', label: i18n.t('sponsored.insufficientEth') }
  }
  if (reason === 'FUNDING_LOW') {
    return { tone: 'degraded', label: i18n.t('sponsored.fundingLow') }
  }
  if (state === 'ready' && reason === 'READY') {
    return { tone: 'live', label: i18n.t('analytics.ready') }
  }
  return { tone: 'unknown', label: i18n.t('analytics.unverified') }
}
