import { englishMessages, type Messages } from '.'
import type { StatusTone } from '../../components/StatusPill'
import type { AwsEcsStatus, InfraServiceStatus, InfraStatusResponse } from '../../api/infra'
import { InsightsApiError } from '../../api/client'

// Keys belong to the heartbeat registry, independent of the worker's display name.
const serviceLabels = {
  keeper: ['infra.service.keeper', 'infra.short.keeper'],
  liquidation_worker: ['infra.service.liquidation_worker', 'infra.short.liquidation_worker'],
  protection_worker: ['infra.service.protection_worker', 'infra.short.protection_worker'],
  basket_worker: ['infra.service.basket_worker', 'infra.short.basket_worker'],
  lp_settlement: ['infra.service.lp_settlement', 'infra.short.lp_settlement'],
  aa_reconciler: ['infra.service.aa_reconciler', 'infra.short.aa_reconciler'],
  perps_indexer: ['infra.service.perps_indexer', 'infra.short.perps_indexer'],
  vault_indexers: ['infra.service.vault_indexers', 'infra.short.vault_indexers'],
  insights_worker: ['infra.service.insights_worker', 'infra.short.insights_worker'],
} as const

export function serviceName(service: Pick<InfraServiceStatus, 'key' | 'name'>, i18n: Messages, short = false) {
  if (!Object.hasOwn(serviceLabels, service.key)) return service.name
  if (i18n.locale === 'en' && !short) return service.name
  const labels = serviceLabels[service.key as keyof typeof serviceLabels]
  return i18n.t(labels[short ? 1 : 0])
}

export function formatInfraReason(code: string | null | undefined, i18n = englishMessages): string {
  if (!code) return i18n.t('analytics.unverified')
  switch (code) {
    case 'READY':
      return i18n.t('infra.allChecksHealthy')
    case 'DB_UNAVAILABLE':
      return i18n.t('infra.databaseProbeUnreachable')
    case 'RPC_NODE_LAG':
      return i18n.t('infra.arbitrumNitroRpcLaggingOrSyncing')
    case 'BUNDLER_UNAVAILABLE':
      return i18n.t('infra.altoBundlerUnreachableOrEntrypointMismatch')
    case 'KEEPER_STALE':
      return i18n.t('infra.orderKeeperHeartbeatStaleOrDown')
    case 'PROTECTION_WORKER_LAG':
      return i18n.t('infra.protectionWorkerCheckpointStale')
    case 'ORACLE_UNAVAILABLE':
      return i18n.t('infra.pythOracleFeedsStaleOrUnavailable')
    case 'OPEN_EXECUTION_UNAVAILABLE':
      return i18n.t('infra.openExecutionBlockedByOracleOr')
    case 'PROTECTION_TRIGGER_UNAVAILABLE':
      return i18n.t('infra.oracleFrozenForArmedProtectionTriggers')
    case 'FUNDING_UNVERIFIED':
      return i18n.t('infra.fundingUnverified')
    case 'FUNDING_LOW':
      return i18n.t('analytics.lowEthRunway')
    case 'FUNDING_EMPTY':
      return i18n.t('infra.ethDepleted')
    default:
      return code
        .toLowerCase()
        .replaceAll('_', ' ')
        .replace(/^\w/, (ch) => ch.toUpperCase())
  }
}

export function infraHealthLabel(status: string | null | undefined, i18n = englishMessages): string {
  switch (status) {
    case 'healthy':
      return i18n.t('analytics.healthy')
    case 'ready':
      return i18n.t('analytics.ready')
    case 'degraded':
      return i18n.t('analytics.degraded')
    case 'down':
      return i18n.t('infra.down2')
    case 'blocked':
      return i18n.t('infra.blocked')
    case 'paused':
      return i18n.t('analytics.paused')
    case 'critical':
      return i18n.t('analytics.risk.critical')
    case 'scaled_zero':
      return i18n.t('infra.scaledTo0')
    default:
      return i18n.t('analytics.unknown')
  }
}

export function ecsTaskSummary(ecs: AwsEcsStatus | null | undefined, i18n = englishMessages): {
  label: string
  tone: StatusTone
} {
  if (!ecs) {
    return { label: i18n.t('infra.ecsUnverified'), tone: 'unknown' }
  }
  const base = i18n.t('infra.tasks', {
    runningCount: i18n.fmt.number(ecs.runningCount),
    desiredCount: i18n.fmt.number(ecs.desiredCount),
  })
  if (ecs.desiredCount === 0) {
    return { label: i18n.t('infra.period00Scaled'), tone: 'stale' }
  }
  if (ecs.runningCount === 0) {
    return { label: i18n.t('infra.baseDown', { base }), tone: 'blocked' }
  }
  if (ecs.runningCount < ecs.desiredCount || ecs.pendingCount > 0) {
    return {
      label: ecs.pendingCount > 0 ? i18n.t('infra.pending', { base, pendingCount: i18n.fmt.number(ecs.pendingCount) }) : base,
      tone: 'stale',
    }
  }
  return { label: base, tone: 'live' }
}

export function deriveInfraBanner(
  data: InfraStatusResponse | undefined,
  isLoading: boolean,
  error: unknown, i18n = englishMessages
): { tone: StatusTone; statusLabel: string; note: string } {
  if (error instanceof InsightsApiError && error.status === 404) {
    return {
      tone: 'unknown',
      statusLabel: i18n.t('infra.awaitingStage6BackendDeploy'),
      note: i18n.t('infra.endpointApiInsightsV1InfraStatus'),
    }
  }
  if (error) {
    return {
      tone: 'blocked',
      statusLabel: i18n.t('infra.infraTelemetryUnavailable'),
      note: i18n.t('infra.unableToLoadAwsRuntimeHealth'),
    }
  }
  if (isLoading || !data) {
    return {
      tone: 'unknown',
      statusLabel: i18n.t('infra.checkingAwsInfrastructureRuntimeProbes'),
      note: i18n.t('infra.queryingEcsRdsEc2AltoBundler'),
    }
  }

  const { healthyServices, totalServices } = data.aws.summary
  const ratio = `${String(healthyServices)}/${String(totalServices)}`
  const cpNote = data.aws.controlPlaneAvailable
    ? i18n.t('infra.awsEcsRdsEc2ControlPlane')
    : i18n.t('infra.liveRuntimeProbesActiveAwsControl')

  if (data.overallStatus === 'down') {
    return {
      tone: 'blocked',
      statusLabel: i18n.t('infra.coreInfrastructureDegradedWorkersHealthy', { ratio }),
      note: cpNote,
    }
  }
  if (data.overallStatus === 'degraded') {
    return {
      tone: 'stale',
      statusLabel: i18n.t('infra.degradedWorkersHealthy', { ratio }),
      note: cpNote,
    }
  }
  return {
    tone: 'live',
    statusLabel: i18n.t('infra.allAwsProtocolServicesHealthyWorkers', { ratio }),
    note: cpNote,
  }
}
