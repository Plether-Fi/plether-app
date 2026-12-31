import { englishMessages } from '.'
import type { StatusTone } from '../../components/StatusPill'
import type { ProtocolManifestResponse, ProtocolSafetyStatus, ProtocolParameterRecord, ProtocolParameterUnit, ParameterRangeVisual } from '../../api/protocol'
import { formatProtocolParamValue } from '../../utils/protocolParam'

export function parameterImpactHint(param: ProtocolParameterRecord, i18n = englishMessages): string | null {
  const value = param.liveValue ?? param.manifestDefault
  if (!value || !/^\d+$/.test(value)) return null
  const num = Number(value)
  if (!Number.isSafeInteger(num) || num <= 0) return null

  if (param.key === 'initialMarginBps') {
    const maxLev = Math.floor(10_000 / num)
    return maxLev > 0 ? i18n.t('protocol.upToNominalLeverage', { maxLev: i18n.fmt.number(maxLev) }) : null
  }
  if (param.key === 'fadMarginBps') {
    const maxLev = Math.floor(10_000 / num)
    return maxLev > 0 ? i18n.t('protocol.capsWeekendLeverageAt', { maxLev: i18n.fmt.number(maxLev) }) : null
  }
  return null
}

const DEFAULT_PARAM_BOUNDS: Partial<Record<string, { min: string; max: string }>> = {
  initialMarginBps: { min: '0', max: '100' },
  maintenanceMarginBps: { min: '0', max: '50' },
  fadMarginBps: { min: '0', max: '1000' },
  executionFeeBps: { min: '0', max: '25' },
  vpiFactorWad: { min: '0', max: '50000000000000000' },
  maxSkewRatioWad: { min: '0', max: '1000000000000000000' },
  baseCarryBps: { min: '0', max: '2000' },
  frozenCloseSpreadBps: { min: '0', max: '200' },
  minimumOpenNotionalAssets: { min: '0', max: '5000000000' },
  maxPendingOrders: { min: '0', max: '20' },
  liquidationChargeBps: { min: '0', max: '100' },
  minimumLiquidationChargeAssets: { min: '0', max: '10000000' },
  keeperShareBps: { min: '0', max: '10000' },
  protocolShareBps: { min: '0', max: '10000' },
  positionProtectionTriggerBountyAssets: { min: '0', max: '1000000' },
  maxSeniorExposureAssets: { min: '0', max: '100000000000000' },
  maxSeniorShareBps: { min: '0', max: '10000' },
  settlementBufferBps: { min: '0', max: '200' },
  lpEpochDurationSeconds: { min: '0', max: '14400' },
  timelockDelaySeconds: { min: '0', max: '259200' },
  basketMaxConfidenceRatioBps: { min: '0', max: '50' },
  adverseConfidenceMultiplierBps: { min: '0', max: '10000' },
  orderExecutionStalenessLimitSeconds: { min: '0', max: '60' },
  liquidationStalenessLimitSeconds: { min: '0', max: '120' },
  maxExecutionWindowSeconds: { min: '0', max: '120' },
}

export function formatCompactParamBound(
  raw: string,
  unit: ProtocolParameterUnit,
  i18n = englishMessages,
): string {
  if (!/^\d+$/.test(raw)) return '—'
  switch (unit) {
    case 'bps': {
      const bps = Number(raw)
      if (!Number.isSafeInteger(bps)) return '—'
      const pct = bps / 100
      return i18n.fmt.percent(pct, Number.isInteger(pct) ? 0 : 2)
    }
    case 'wad':
      return formatProtocolParamValue(raw, 'wad', i18n)
    case 'assets': {
      const units = BigInt(raw)
      if (units === 0n) return i18n.t('protocol.period0Usdg', { assetSymbol: i18n.assetSymbol })
      return units >= 1_000_000_000n ? i18n.fmt.formatCompactAssets(raw) : i18n.fmt.formatAssets(raw)
    }
    case 'seconds':
      return formatProtocolParamValue(raw, 'seconds', i18n)
    case 'count':
      return i18n.fmt.number(BigInt(raw))
  }
}

function parseNonNegBigInt(raw: string | null | undefined): bigint | null {
  if (raw == null) return null
  const trimmed = raw.trim()
  if (!/^\d+$/.test(trimmed)) return null
  return BigInt(trimmed)
}

function ratioPercent(value: bigint, minVal: bigint, maxVal: bigint): number {
  if (maxVal <= minVal) return 0
  const clamped = value < minVal ? minVal : value > maxVal ? maxVal : value
  const scaled = ((clamped - minVal) * 1000n) / (maxVal - minVal)
  return Number(scaled) / 10
}

export function resolveParameterRange(
  param: ProtocolParameterRecord, i18n = englishMessages
): ParameterRangeVisual {
  const configured = DEFAULT_PARAM_BOUNDS[param.key]
  const liveBig = parseNonNegBigInt(param.liveValue)
  const defaultBig = parseNonNegBigInt(param.manifestDefault)

  let minBig = parseNonNegBigInt(param.minBound) ?? (configured ? BigInt(configured.min) : 0n)
  let maxBig =
    parseNonNegBigInt(param.maxBound)
    ?? (configured
      ? BigInt(configured.max)
      : (() => {
          const ref = liveBig ?? defaultBig ?? 100n
          return ref > 0n ? ref * 2n : 100n
        })())

  if (liveBig != null && liveBig < minBig) minBig = liveBig
  if (defaultBig != null && defaultBig < minBig) minBig = defaultBig
  if (liveBig != null && liveBig > maxBig) maxBig = liveBig
  if (defaultBig != null && defaultBig > maxBig) maxBig = defaultBig
  if (maxBig <= minBig) maxBig = minBig + 1n

  const minRaw = minBig.toString()
  const maxRaw = maxBig.toString()

  return {
    minRaw,
    maxRaw,
    minLabel: formatCompactParamBound(minRaw, param.unit, i18n),
    maxLabel: formatCompactParamBound(maxRaw, param.unit, i18n),
    livePercent: liveBig != null ? ratioPercent(liveBig, minBig, maxBig) : null,
    defaultPercent: defaultBig != null ? ratioPercent(defaultBig, minBig, maxBig) : null,
  }
}

export function deriveProtocolHealthBanner(data: ProtocolManifestResponse, i18n = englishMessages): {
  tone: StatusTone
  label: string
  note: string
} {
  const { verification, safety, network, rpcAvailable } = data
  const pauseActive =
    safety.oracleFrozen === true
    || safety.housePoolPaused === true
    || safety.lpEpochSettlementPaused === true
    || safety.tradingActive === false
    || safety.phase === 'paused'

  if (!rpcAvailable) {
    return {
      tone: 'stale',
      label: i18n.t('protocol.rpcVerificationUnavailable'),
      note: i18n.t('protocol.liveOnChainBytecodeAndParameter'),
    }
  }

  if (verification.mismatchCount > 0) {
    return {
      tone: 'blocked',
      label: i18n.t('protocol.bytecodeMismatchDetected'),
      note: i18n.t('protocol.ofPinnedContractsDifferOnChain', {
        mismatchCount: i18n.fmt.number(verification.mismatchCount),
        totalContracts: i18n.fmt.number(verification.totalContracts),
      }),
    }
  }

  if (pauseActive) {
    return {
      tone: 'blocked',
      label: i18n.t('protocol.safetyPauseActive'),
      note: i18n.t('protocol.oneOrMoreEmergencyPauseOr'),
    }
  }

  if (safety.degradedMode === true) {
    return {
      tone: 'degraded',
      label: i18n.t('protocol.degradedModeActive'),
      note: i18n.t('protocol.cfdengineDegradedModeIsEngagedOn'),
    }
  }

  if (verification.driftedParameters > 0) {
    return {
      tone: 'degraded',
      label: i18n.t('protocol.parameterDriftDetected'),
      note: i18n.t('protocol.parameterDrift', {
        driftedParameters: verification.driftedParameters,
        releaseVersion: network.releaseVersion,
      }),
    }
  }

  if (verification.uncheckedCount > 0 || verification.unavailableParameters > 0) {
    return {
      tone: 'stale',
      label: i18n.t('protocol.partiallyVerified'),
      note: i18n.t('protocol.contractsVerifiedParameterReadsUnavailable', {
        verifiedCount: i18n.fmt.number(verification.verifiedCount),
        totalContracts: verification.totalContracts,
        unavailableParameters: verification.unavailableParameters,
      }),
    }
  }

  return {
    tone: 'live',
    label: i18n.t('protocol.verifiedBytecodeMatch', {
      verifiedCount: i18n.fmt.number(verification.verifiedCount),
      totalContracts: i18n.fmt.number(verification.totalContracts),
    }),
    note: i18n.t('protocol.parametersAlignedWithCore', {
      matchedParameters: i18n.fmt.number(verification.matchedParameters),
      releaseVersion: network.releaseVersion,
    }),
  }
}

export function deriveProtocolStateSummary(safety: ProtocolSafetyStatus, i18n = englishMessages): {
  label: string
  tone: 'positive' | 'negative' | 'warning' | 'neutral'
  detail: string
} {
  if (!safety.available) {
    return {
      label: i18n.t('analytics.unit.unavailable'),
      tone: 'neutral',
      detail: i18n.t('protocol.perpspubliclensStatusUnreachable'),
    }
  }
  if (safety.oracleFrozen) {
    return {
      label: i18n.t('analytics.oracleFrozen'),
      tone: 'negative',
      detail: i18n.t('protocol.pythPlxyBasketFeedFrozenOn'),
    }
  }
  if (safety.phase === 'paused' || safety.tradingActive === false || safety.housePoolPaused) {
    return {
      label: i18n.t('analytics.paused'),
      tone: 'negative',
      detail: i18n.t('protocol.emergencyPauseControlEngaged'),
    }
  }
  if (safety.degradedMode) {
    return {
      label: i18n.t('analytics.degraded'),
      tone: 'warning',
      detail: i18n.t('protocol.cfdengineRunningInDegradedMode'),
    }
  }
  if (safety.lpEpochSettlementPaused) {
    return {
      label: i18n.t('protocol.lpPaused'),
      tone: 'warning',
      detail: i18n.t('protocol.lpEpochSettlementPausedTradingActive'),
    }
  }
  if (safety.fadWindow) {
    return {
      label: i18n.t('protocol.fadWindow'),
      tone: 'warning',
      detail: i18n.t('protocol.weekendFxClosureMarginActive'),
    }
  }
  const phaseTitle = safety.phase
    ? safety.phase.charAt(0).toUpperCase() + safety.phase.slice(1)
    : i18n.t('analytics.active')
  return {
    label: i18n.code(phaseTitle),
    tone: safety.phase === 'active' ? 'positive' : 'neutral',
    detail: i18n.t('protocol.tradingWithdrawalsLpEpochsLive'),
  }
}
