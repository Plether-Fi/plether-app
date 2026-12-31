import { maskLabels } from '../i18n/liquidity/masks'
import { type Messages, useMessages } from '../i18n/liquidity'
import { useState } from 'react'
import { InsightsApiError } from '../api/client'
import { type LiquiditySolvencyResponse } from '../api/liquidity'
import { ContractLink } from './ContractLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'

export interface PoolSolvencySectionProps {
  data: LiquiditySolvencyResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

function parseAssetsNum(raw: string | null | undefined): number {
  if (!raw || !/^-?\d+$/.test(raw)) return 0
  const n = Number(raw)
  return Number.isFinite(n) ? n : 0
}

function formatCoverageMultiple(i18n: Messages, bps: number | null | undefined): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  const mult = bps / 10_000
  if (mult >= 100) return `${i18n.fmt.decimal(mult, 0)}×`
  return `${i18n.fmt.decimal(mult, 2)}×`
}

function formatBpsRate(i18n: Messages, bps: number | null | undefined, digits = 2): string {
  if (bps == null || !Number.isFinite(bps)) return '—'
  return i18n.fmt.percent(bps / 100, digits)
}

function formatSharesCompact(i18n: Messages, raw: string | null | undefined): string {
  if (!raw || !/^\d+$/.test(raw)) return '—'
  const val = Number(raw) / 1e9
  if (!Number.isFinite(val)) return '—'
  if (val === 0) return '0'
  if (val >= 1_000_000) return i18n.t('liquidity.valM', { val: i18n.fmt.decimal(val / 1_000_000, 2) })
  if (val >= 1_000) return i18n.t('liquidity.valK', { val: i18n.fmt.decimal(val / 1_000, 2) })
  return i18n.fmt.decimal(val, 2)
}

function ParityAuditRow({
  title,
  passed,
  primary,
  secondary,
}: {
  title: string
  passed: boolean | null | undefined
  primary: string
  secondary: string
}) {
  const i18n = useMessages()
  const tone: StatusTone = passed === true ? 'live' : passed === false ? 'blocked' : 'unknown'
  const label =
    passed === true
      ? i18n.t('analytics.verified')
      : passed === false
        ? i18n.t('analytics.mismatch')
        : i18n.t('analytics.unit.unavailable')
  const glyph = passed === true ? '✓' : passed === false ? '✕' : '○'
  const glyphClass =
    passed === true
      ? 'border-positive/40 bg-positive/10 text-positive'
      : passed === false
        ? 'border-brand-orange/45 bg-brand-orange/15 text-brand-orange'
        : 'border-brand-border/30 bg-app-bg text-content-tertiary'

  return (
    <li
      className={`flex flex-col justify-between gap-3 px-5 py-3 sm:flex-row sm:flex-wrap sm:items-center ${
        passed === false ? 'bg-brand-orange/[0.05]' : ''
      }`}
    >
      <div className="flex min-w-0 items-start gap-3">
        <span
          className={`mt-0.5 inline-flex h-5 w-5 shrink-0 items-center justify-center border font-mono text-xs font-bold ${glyphClass}`}
          aria-hidden="true"
        >
          {glyph}
        </span>
        <div className="min-w-0">
          <p className="text-sm font-semibold text-content-primary">{title}</p>
          <p className="mt-0.5 font-mono text-xs tabular-nums text-content-secondary">{primary}</p>
        </div>
      </div>
      <div className="flex min-w-0 flex-wrap items-center gap-3">
        <span className="font-mono text-xs tabular-nums text-content-tertiary">
          {secondary}
        </span>
        <StatusPill tone={tone} label={label} />
      </div>
    </li>
  )
}

function parseBigIntSafe(raw: string | null | undefined): bigint | null {
  if (!raw || !/^-?\d+$/.test(raw.trim())) return null
  try {
    return BigInt(raw.trim())
  } catch {
    return null
  }
}

// CfdEngine tracks entry notional as size(1e18) * price(1e8) = 1e26, whereas
// TerminalNavBookV2 entry cost is stored in 6-decimal settlement asset atoms (1e6).
const ENGINE_NOTIONAL_TO_ASSET_ATOMS_DIVISOR = 100_000_000_000_000_000_000n

function engineNotionalToAssetAtoms(raw: bigint | null): bigint | null {
  if (raw == null) return null
  return raw / ENGINE_NOTIONAL_TO_ASSET_ATOMS_DIVISOR
}

function formatPlxySizeCompact(i18n: Messages, raw18: bigint | null): string {
  if (raw18 == null) return '—'
  const val = Number(raw18) / 1e18
  if (!Number.isFinite(val)) return '—'
  if (val === 0) return i18n.t('liquidity.period0Plxy')
  if (val >= 1_000_000) return i18n.t('liquidity.mPlxy', { val: i18n.fmt.decimal(val / 1_000_000, 2) })
  if (val >= 1_000) return i18n.t('liquidity.kPlxy', { val: i18n.fmt.decimal(val / 1_000, 1) })
  return `${i18n.fmt.decimal(val, 2)} PLXY`
}

function formatLotsCompact(i18n: Messages, raw: bigint | null): string {
  if (raw == null) return '—'
  const val = Number(raw)
  if (!Number.isFinite(val)) return '—'
  return i18n.t('liquidity.lots', { val: i18n.fmt.number(val) })
}

export function PoolSolvencySection({ data, isLoading, isError, error, onRetry }: PoolSolvencySectionProps) {
  const i18n = useMessages()
  const [navLedgerOpen, setNavLedgerOpen] = useState(false)
  const awaitingDeploy = error instanceof InsightsApiError && error.status === 404

  if (awaitingDeploy || (!isLoading && !isError && !data)) {
    return null
  }

  const solv = data?.solvency
  const wf = data?.waterfall
  const policy = data?.policy
  const audit = data?.custodyAudit

  const terminalDeficit = parseAssetsNum(solv?.terminalDeficitAssets)
  const isDegraded = solv?.degradedMode === true
  const isSeniorImpaired = solv?.seniorImpaired === true
  const hasCriticalFaults = (audit?.criticalFaults.activeBits.length ?? 0) > 0
  const hasCustodyIssue =
    audit?.custodyBalanced === false ||
    audit?.seniorEscrowBalanced === false ||
    audit?.juniorEscrowBalanced === false ||
    audit?.navBookCapMatchesEngine === false

  const overallTone: StatusTone =
    isDegraded || terminalDeficit > 0 || hasCriticalFaults || hasCustodyIssue
      ? 'blocked'
      : isSeniorImpaired || solv?.canIncreaseRisk === false
        ? 'degraded'
        : solv
          ? 'live'
          : 'unknown'

  const overallLabel = isDegraded
    ? i18n.t('analytics.degradedMode')
    : terminalDeficit > 0
      ? i18n.t('liquidity.terminalDeficit')
      : hasCriticalFaults || hasCustodyIssue
        ? i18n.t('liquidity.custodyAlert')
        : isSeniorImpaired
          ? i18n.t('liquidity.seniorImpaired')
          : solv
            ? i18n.t('liquidity.solvencyHealthy')
            : i18n.t('liquidity.loading')

  const poolTotalNum = Math.max(0, parseAssetsNum(solv?.poolTotalAssets))
  const maxLiabNum = Math.max(0, parseAssetsNum(solv?.maxDirectionalLiabilityAssets))
  const claimsNum = Math.max(0, parseAssetsNum(solv?.totalTraderClaimsAssets))
  const freeNum = Math.max(0, parseAssetsNum(solv?.freeSettlementAssets))
  const reserveNum = Math.max(0, parseAssetsNum(solv?.withdrawalReserveAssets))

  const liabPct = poolTotalNum > 0 ? Math.min(100, (maxLiabNum / poolTotalNum) * 100) : 0
  const claimsPct =
    poolTotalNum > 0 ? Math.min(100 - liabPct, (claimsNum / poolTotalNum) * 100) : 0
  const headroomPct = Math.max(0, 100 - liabPct - claimsPct)

  const freePct = poolTotalNum > 0 ? Math.min(100, (freeNum / poolTotalNum) * 100) : 0
  const reservePct =
    poolTotalNum > 0 ? Math.min(100 - freePct, (reserveNum / poolTotalNum) * 100) : 0

  const terminalDeltaNum = parseAssetsNum(solv?.terminalLpPriceDeltaAssets)
  const netVpiNum = parseAssetsNum(wf?.netVpiAccruedAssets)

  return (
    <section id="solvency" aria-labelledby="pool-solvency-title" className="space-y-4">
      <div className="flex flex-wrap items-baseline justify-between gap-3">
        <div>
          <h2 id="pool-solvency-title" className="text-xl font-semibold">
            {i18n.t('liquidity.protocolSolvencyLpWaterfallCustodyParity')}
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.t('liquidity.atomicOnChainSnapshotFrom')}
            <ContractLink contractId="cfdEngine" className="text-brand-peach hover:underline">
              {'CfdEngine'}
            </ContractLink>
            ,{' '}
            <ContractLink contractId="housePool" className="text-brand-peach hover:underline">
              {'HousePool'}
            </ContractLink>
            ,{' '}
            <ContractLink contractId="seniorVault" className="text-brand-peach hover:underline">
              {'SeniorVault'}
            </ContractLink>
            /
            <ContractLink contractId="juniorVault" className="text-brand-peach hover:underline">
              {'JuniorVault'}
            </ContractLink>{' '}
            &amp;{' '}
            <ContractLink contractId="settlementMonitorLens" className="text-brand-peach hover:underline">
              {'SettlementMonitorLens'}
            </ContractLink>
            {data?.observedBlock
              ? i18n.t('liquidity.atBlock', { observedBlock: i18n.fmt.number(BigInt(data.observedBlock)) })
              : ''}
          </p>
        </div>
        {solv ? (
          <div className="flex flex-wrap items-center gap-2">
            <StatusPill tone={overallTone} label={overallLabel} />
            <StatusPill
              tone={terminalDeficit > 0 ? 'blocked' : 'live'}
              label={
                terminalDeficit > 0
                  ? i18n.t('liquidity.deficit', {
                      terminalDeficitAssets: i18n.fmt.formatCompactAssets(solv.terminalDeficitAssets),
                    })
                  : i18n.t('liquidity.terminalDeficit0')
              }
            />
            <StatusPill
              tone={isSeniorImpaired ? 'degraded' : 'live'}
              label={isSeniorImpaired ? i18n.t('liquidity.seniorImpaired') : i18n.t('liquidity.seniorUnimpaired')}
            />
            <StatusPill
              tone={solv.canIncreaseRisk === false ? 'degraded' : 'live'}
              label={
                solv.canIncreaseRisk === false
                  ? i18n.t('liquidity.riskIncreaseBlocked')
                  : i18n.t('liquidity.riskIncreaseAllowed')
              }
            />
            {policy?.pendingPoolConfigTimelockActive ? (
              <StatusPill
                tone="degraded"
                label={i18n.t('liquidity.configTimelock', {
                  secondsUntilPoolConfigActivation: i18n.fmt.formatDurationCompact(
                    policy.secondsUntilPoolConfigActivation,
                  ),
                })}
              />
            ) : null}
          </div>
        ) : null}
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError || !data || !solv || !wf || !policy ? (
        <ErrorState
          title={i18n.t('liquidity.protocolSolvencyTelemetryUnavailable')}
          message={i18n.error(error, i18n.t('liquidity.liveSolvencyMulticall3SnapshotCouldNot'))}
          onRetry={onRetry}
        />
      ) : (
        <div className="space-y-4">
          {/* 1. Asymmetric 12-Col Solvency & Worst-Case Liability Envelope */}
          <Panel className="p-5 sm:p-6">
            <div className="grid gap-6 lg:grid-cols-12 lg:items-center">
              {/* Left Focal Hero: Solvency Coverage & Physical Pool Backing */}
              <div className="space-y-3 lg:col-span-5 lg:border-r lg:border-brand-border/20 lg:pr-6">
                <div className="flex flex-wrap items-center justify-between gap-2">
                  <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                    {i18n.t('analytics.solvencyCoverage')}
                  </p>
                  <span className="font-mono text-xs text-content-tertiary">
                    {i18n.t('liquidity.bookV', {
                      state: solv.bookVersion != null ? String(solv.bookVersion) : '—',
                      state2: solv.hasOpenPositions ? i18n.t('liquidity.openOi') : i18n.t('analytics.flat'),
                    })}
                  </span>
                </div>
                <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1">
                  <span
                    className={`font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                      solv.solvencyCoverageBps != null && solv.solvencyCoverageBps < 12_000
                        ? 'text-brand-orange'
                        : 'text-positive'
                    }`}
                  >
                    {maxLiabNum === 0 ? '∞' : formatCoverageMultiple(i18n, solv.solvencyCoverageBps)}
                  </span>
                  <span className="font-mono text-xs tabular-nums text-content-secondary">
                    {maxLiabNum === 0
                      ? i18n.t('liquidity.noOpenDirectionalLiability')
                      : i18n.t('liquidity.ofWorstCaseLiability', {
                          solvencyCoverageBps: i18n.fmt.formatPoolBpsPercent(solv.solvencyCoverageBps, 0),
                        })}
                  </span>
                </div>
                <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs tabular-nums text-content-tertiary">
                  <span>
                    {i18n.t('liquidity.pool2')}
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(solv.poolTotalAssets)}
                    </strong>
                  </span>
                  <span>
                    {i18n.t('liquidity.excess')}
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(solv.excessAssets)}
                    </strong>
                  </span>
                  <span>
                    {i18n.t('liquidity.effSolvency')}
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(solv.effectiveSolvencyAssets)}
                    </strong>
                  </span>
                </div>
              </div>

              {/* Right Column: Dual Stacked Proportional Envelopes */}
              <div className="space-y-4 lg:col-span-7">
                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-secondary">
                      {i18n.t('liquidity.worstCaseLiabilityVsPoolBacking')}
                    </span>
                    <span className="tabular-nums text-content-tertiary">
                      {i18n.rich('liquidity.maxLiabClaimsHeadroom', {
                        strong: (
                          <strong className="text-brand-peach">
                            {i18n.fmt.formatCompactAssets(solv.maxDirectionalLiabilityAssets)}
                          </strong>
                        ),
                        strong2: (
                          <strong className="text-content-primary">
                            {i18n.fmt.formatCompactAssets(solv.totalTraderClaimsAssets)}
                          </strong>
                        ),
                        headroomPct: i18n.fmt.percent(headroomPct, 1),
                      })}
                    </span>
                  </div>
                  <div
                    className="flex h-2.5 w-full overflow-hidden border border-brand-border/25 bg-app-bg"
                    role="img"
                    aria-label={i18n.t('liquidity.housepoolWorstCaseLiabilityEnvelopeBreakdown')}
                  >
                    {liabPct > 0 ? (
                      <div
                        className="h-full bg-brand-peach"
                        style={{ width: `${liabPct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.maxDirectionalLiability', {
                          maxDirectionalLiabilityAssets: i18n.fmt.formatCompactAssets(
                            solv.maxDirectionalLiabilityAssets,
                          ),
                        })}
                      />
                    ) : null}
                    {claimsPct > 0 ? (
                      <div
                        className="h-full bg-chart-violet"
                        style={{ width: `${claimsPct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.seniorTraderClaims', {
                          totalTraderClaimsAssets: i18n.fmt.formatCompactAssets(solv.totalTraderClaimsAssets),
                        })}
                      />
                    ) : null}
                    {headroomPct > 0 ? (
                      <div
                        className="h-full bg-positive/60"
                        style={{ width: `${headroomPct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.unencumberedSolvencyHeadroom', {
                          headroomPct: i18n.fmt.percent(headroomPct, 1),
                        })}
                      />
                    ) : null}
                  </div>
                </div>

                <div className="space-y-1.5">
                  <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                    <span className="text-content-secondary">{i18n.t('liquidity.settlementCashAvailability')}</span>
                    <span className="tabular-nums text-content-tertiary">
                      {i18n.rich('liquidity.freeReserved', {
                        strong: (
                          <strong className="text-positive">
                            {i18n.fmt.formatCompactAssets(solv.freeSettlementAssets)}
                          </strong>
                        ),
                        freeLiquidityShareBps: i18n.fmt.formatPoolBpsPercent(solv.freeLiquidityShareBps, 1),
                      })}
                      <strong className="text-content-primary">
                        {i18n.fmt.formatCompactAssets(solv.withdrawalReserveAssets)}
                      </strong>
                    </span>
                  </div>
                  <div
                    className="flex h-2.5 w-full overflow-hidden border border-brand-border/25 bg-app-bg"
                    role="img"
                    aria-label={i18n.t('liquidity.housepoolFreeSettlementCashVersusReserve')}
                  >
                    {freePct > 0 ? (
                      <div
                        className="h-full bg-positive/75"
                        style={{ width: `${freePct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.freeSettlementCash', {
                          freeSettlementAssets: i18n.fmt.formatCompactAssets(solv.freeSettlementAssets),
                        })}
                      />
                    ) : null}
                    {reservePct > 0 ? (
                      <div
                        className="h-full bg-brand-yellow/65"
                        style={{ width: `${reservePct.toFixed(2)}%` }}
                        title={i18n.t('liquidity.engineWithdrawalReserves', {
                          withdrawalReserveAssets: i18n.fmt.formatCompactAssets(solv.withdrawalReserveAssets),
                        })}
                      />
                    ) : null}
                  </div>
                </div>
              </div>
            </div>
          </Panel>

          {/* 2. Two-Column Hairline-Divided Waterfall & Policy Ledger (Zero Nested Boxes) */}
          <Panel className="overflow-hidden">
            <div className="flex flex-wrap items-baseline justify-between gap-2 border-b border-brand-border/20 px-5 py-3">
              <div>
                <h3 className="text-sm font-semibold text-content-primary">
                  {i18n.t('liquidity.lpWaterfallWithdrawalHeadroomFeePolicy')}
                </h3>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('liquidity.liveTranchePrincipalsInstantWithdrawalHeadroom')}
                </p>
              </div>
              <div className="flex flex-wrap items-center gap-2 font-mono text-xs text-content-tertiary">
                <span>
                  {i18n.t('liquidity.ordinaryDeposits')}
                  <strong className={solv.canAcceptOrdinaryDeposits ? 'text-positive' : 'text-brand-yellow'}>
                    {solv.canAcceptOrdinaryDeposits === true
                      ? i18n.t('analytics.status.available')
                      : solv.canAcceptOrdinaryDeposits === false
                        ? i18n.t('liquidity.restricted')
                        : '—'}
                  </strong>
                </span>
                <span>·</span>
                <span>
                  {i18n.t('liquidity.seniorReservations')}
                  <strong className={solv.seniorReservationsWithinLimits ? 'text-positive' : 'text-brand-orange'}>
                    {solv.seniorReservationsWithinLimits === true
                      ? i18n.t('liquidity.withinLimits')
                      : solv.seniorReservationsWithinLimits === false
                        ? i18n.t('liquidity.exceeded')
                        : '—'}
                  </strong>
                </span>
              </div>
            </div>

            <div className="grid lg:grid-cols-2 lg:divide-x lg:divide-brand-border/20">
              <dl className="divide-y divide-brand-border/15 px-5 py-2 font-mono text-xs">
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.seniorPrincipalVsHwm')}</dt>
                  <dd className="text-right tabular-nums">
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(wf.seniorPrincipalAssets)}
                    </strong>{' '}
                    <span
                      className={
                        wf.seniorHwmCoverageBps != null && wf.seniorHwmCoverageBps < 10_000
                          ? 'text-brand-orange'
                          : 'text-positive'
                      }
                    >
                      {i18n.t('liquidity.seniorhwmcoveragebpsOfSeniorhighwatermarkassets', {
                        seniorHwmCoverageBps: i18n.fmt.formatPoolBpsPercent(wf.seniorHwmCoverageBps, 2),
                        seniorHighWaterMarkAssets: i18n.fmt.formatCompactAssets(wf.seniorHighWaterMarkAssets),
                      })}
                    </span>
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.maxSeniorWithdraw')}</dt>
                  <dd className="font-semibold tabular-nums text-content-primary">
                    {i18n.fmt.formatCompactAssets(wf.maxSeniorWithdrawAssets)}
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.juniorPrincipalFirstLoss')}</dt>
                  <dd className="font-semibold tabular-nums text-content-primary">
                    {i18n.fmt.formatCompactAssets(wf.juniorPrincipalAssets)}
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.maxJuniorWithdraw')}</dt>
                  <dd className="font-semibold tabular-nums text-content-primary">
                    {i18n.fmt.formatCompactAssets(wf.maxJuniorWithdrawAssets)}
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.seniorDepositCapacity')}</dt>
                  <dd className="text-right tabular-nums">
                    <strong className="text-brand-peach">
                      {i18n.fmt.formatCompactAssets(wf.seniorDepositCapacityAssets)}
                    </strong>{' '}
                    <span className="text-content-tertiary">
                      {i18n.t('liquidity.resReservedseniordepositassets', {
                        reservedSeniorDepositAssets: i18n.fmt.formatCompactAssets(wf.reservedSeniorDepositAssets),
                      })}
                    </span>
                  </dd>
                </div>
              </dl>

              <dl className="divide-y divide-brand-border/15 border-t border-brand-border/20 px-5 py-2 font-mono text-xs lg:border-t-0">
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.terminalLpPriceDelta')}</dt>
                  <dd
                    className={`font-semibold tabular-nums ${
                      terminalDeltaNum > 0
                        ? 'text-positive'
                        : terminalDeltaNum < 0
                          ? 'text-brand-orange'
                          : 'text-content-primary'
                    }`}
                  >
                    {solv.terminalLpPriceDeltaAssets != null
                      ? i18n.fmt.formatSignedAssets(solv.terminalLpPriceDeltaAssets)
                      : '—'}
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.netVpiPoolBalance')}</dt>
                  <dd className="text-right tabular-nums">
                    <strong className={netVpiNum >= 0 ? 'text-positive' : 'text-brand-yellow'}>
                      {wf.netVpiAccruedAssets != null ? i18n.fmt.formatSignedAssets(wf.netVpiAccruedAssets) : '—'}
                    </strong>{' '}
                    <span className="text-content-tertiary">
                      (+{i18n.fmt.formatCompactAssets(wf.positiveVpiAssets)} / −
                      {i18n.fmt.formatCompactAssets(wf.negativeVpiAssets)})
                    </span>
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.pendingTradingRevenue')}</dt>
                  <dd className="text-right tabular-nums">
                    <strong className="text-content-primary">
                      {i18n.fmt.formatCompactAssets(wf.pendingTradingRevenueAssets)}
                    </strong>{' '}
                    <span className="text-content-tertiary">
                      {i18n.t('liquidity.recapUnassigned', {
                        pendingRecapitalizationAssets: i18n.fmt.formatCompactAssets(
                          wf.pendingRecapitalizationAssets,
                        ),
                        unassignedAssets: i18n.fmt.formatCompactAssets(wf.unassignedAssets),
                      })}
                    </span>
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('liquidity.seniorCouponFrozenLpFees')}</dt>
                  <dd className="text-right tabular-nums">
                    <strong className="text-content-primary">
                      {i18n.t('liquidity.seniorApr', { seniorRateBps: formatBpsRate(i18n, policy.seniorRateBps) })}
                    </strong>{' '}
                    <span className="text-content-tertiary">
                      {i18n.t('liquidity.senJun', {
                        seniorFrozenLpFeeBps: formatBpsRate(i18n, policy.seniorFrozenLpFeeBps),
                        juniorFrozenLpFeeBps: formatBpsRate(i18n, policy.juniorFrozenLpFeeBps),
                      })}
                    </span>
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2.5">
                  <dt className="text-content-tertiary">{i18n.t('analytics.poolConfigTimelock')}</dt>
                  <dd
                    className={`font-semibold tabular-nums ${
                      policy.pendingPoolConfigTimelockActive ? 'text-brand-yellow' : 'text-content-secondary'
                    }`}
                  >
                    {policy.pendingPoolConfigTimelockActive
                      ? i18n.t('liquidity.pendingChangeIn', {
                          secondsUntilPoolConfigActivation: i18n.fmt.formatDurationCompact(
                            policy.secondsUntilPoolConfigActivation,
                          ),
                        })
                      : i18n.t('analytics.noPendingChange')}
                  </dd>
                </div>
              </dl>
            </div>
          </Panel>

          {/* 3. Live Custody & Invariant Parity Checklist (Matches Oracle Admission Guard Checklist) */}
          <Panel className="overflow-hidden">
            <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-3">
              <div className="min-w-0 wrap-anywhere">
                <h3 className="text-sm font-semibold text-content-primary">
                  {i18n.t('liquidity.liveCustodyInvariantParityAudit')}
                </h3>
                <p className="mt-0.5 text-xs text-content-tertiary">
                  {i18n.t('liquidity.directVerificationFrom')}
                  <ContractLink
                    contractId="settlementMonitorLens"
                    tab="read"
                    className="font-mono text-xs text-brand-peach hover:underline"
                  >
                    {'SettlementMonitorLens.getSettlementHealth()'}
                  </ContractLink>
                  {i18n.t('liquidity.comparingErc20CustodyTrancheEscrows')}
                  <ContractLink
                    contractId="terminalNavBookV2"
                    className="font-mono text-xs text-brand-peach hover:underline"
                  >
                    {'TerminalNavBookV2'}
                  </ContractLink>{' '}
                  ↔{' '}
                  <ContractLink
                    contractId="cfdEngine"
                    className="font-mono text-xs text-brand-peach hover:underline"
                  >
                    {'CfdEngine'}
                  </ContractLink>
                </p>
              </div>
              {audit ? (
                <StatusPill
                  tone={
                    audit.healthState === 'healthy'
                      ? 'live'
                      : audit.healthState === 'faulted'
                        ? 'blocked'
                        : 'degraded'
                  }
                  label={i18n.t('liquidity.health', { healthState: i18n.code(audit.healthState) })}
                />
              ) : null}
            </div>

            {audit ? (
              <>
                <ul
                  className="divide-y divide-brand-border/15"
                  aria-label={i18n.t('liquidity.liveCustodyAndInvariantParityChecks')}
                >
                  <ParityAuditRow
                    title={i18n.t('liquidity.poolErc20CustodyParity')}
                    passed={audit.custodyBalanced}
                    primary={i18n.t('liquidity.rawVsAccounted', {
                      rawAssets: i18n.fmt.formatCompactAssets(audit.pool.rawAssets),
                      accountedAssets: i18n.fmt.formatCompactAssets(audit.pool.accountedAssets),
                    })}
                    secondary={i18n.t('liquidity.deficitSurplus', {
                      custodyDeficitAssets: i18n.fmt.formatCompactAssets(audit.pool.custodyDeficitAssets),
                      custodySurplusAssets: i18n.fmt.formatCompactAssets(audit.pool.custodySurplusAssets),
                    })}
                  />
                  <ParityAuditRow
                    title={i18n.t('liquidity.seniorVaultEscrows')}
                    passed={audit.seniorEscrowBalanced}
                    primary={i18n.t('liquidity.assets', {
                      actualAssetEscrow: i18n.fmt.formatCompactAssets(audit.escrowAudit.senior.actualAssetEscrow),
                      requiredAssetEscrow: i18n.fmt.formatCompactAssets(
                        audit.escrowAudit.senior.requiredAssetEscrow,
                      ),
                    })}
                    secondary={i18n.t('liquidity.pendingDepClaimSh', {
                      pendingDepositAssets: i18n.fmt.formatCompactAssets(
                        data.vaultEscrows.senior.pendingDepositAssets,
                      ),
                      depositClaimShares: formatSharesCompact(i18n, data.vaultEscrows.senior.depositClaimShares),
                    })}
                  />
                  <ParityAuditRow
                    title={i18n.t('liquidity.juniorVaultEscrows')}
                    passed={audit.juniorEscrowBalanced}
                    primary={i18n.t('liquidity.assets', {
                      actualAssetEscrow: i18n.fmt.formatCompactAssets(audit.escrowAudit.junior.actualAssetEscrow),
                      requiredAssetEscrow: i18n.fmt.formatCompactAssets(
                        audit.escrowAudit.junior.requiredAssetEscrow,
                      ),
                    })}
                    secondary={i18n.t('liquidity.pendingDepClaimSh', {
                      pendingDepositAssets: i18n.fmt.formatCompactAssets(
                        data.vaultEscrows.junior.pendingDepositAssets,
                      ),
                      depositClaimShares: formatSharesCompact(i18n, data.vaultEscrows.junior.depositClaimShares),
                    })}
                  />
                  <li className={audit.navBookCapMatchesEngine === false ? 'bg-brand-orange/[0.05]' : ''}>
                    <div className="flex flex-col justify-between gap-3 px-5 py-3 lg:flex-row lg:items-center">
                      <div className="flex min-w-0 items-start gap-3">
                        <span
                          className={`mt-0.5 inline-flex h-5 w-5 shrink-0 items-center justify-center border font-mono text-xs font-bold ${
                            audit.navBookCapMatchesEngine === true
                              ? 'border-positive/40 bg-positive/10 text-positive'
                              : audit.navBookCapMatchesEngine === false
                                ? 'border-brand-orange/45 bg-brand-orange/15 text-brand-orange'
                                : 'border-brand-border/30 bg-app-bg text-content-tertiary'
                          }`}
                          aria-hidden="true"
                        >
                          {audit.navBookCapMatchesEngine === true
                            ? '✓'
                            : audit.navBookCapMatchesEngine === false
                              ? '✕'
                              : '○'}
                        </span>
                        <div className="min-w-0">
                          <p className="text-sm font-semibold text-content-primary">
                            {i18n.t('liquidity.terminalnavbookv2CfdengineParity')}
                          </p>
                          <p className="mt-0.5 font-mono text-xs tabular-nums text-content-secondary">
                            {i18n.t('liquidity.activeCurvesCap', {
                              bookActiveCurveCount: audit.navBookParity.bookActiveCurveCount,
                              bookCapPrice: i18n.fmt.decimal(Number(audit.navBookParity.bookCapPrice) / 1e8, 2),
                            })}
                          </p>
                        </div>
                      </div>
                      <div className="flex shrink-0 flex-wrap items-center gap-3 lg:justify-end">
                        <span className="font-mono text-xs tabular-nums text-content-tertiary">
                          {i18n.t('liquidity.criticalFaultsDepErrors', {
                            count: i18n.fmt.number(audit.criticalFaults.activeBits.length),
                            count2: i18n.fmt.number(audit.dependencyFailures.activeBits.length),
                          })}
                        </span>
                        <button
                          type="button"
                          onClick={() => {
                            setNavLedgerOpen((prev) => !prev)
                          }}
                          aria-expanded={navLedgerOpen}
                          aria-controls="nav-book-invariant-ledger"
                          className="min-h-touch border border-brand-border/35 bg-app-bg px-2.5 py-1 font-mono text-xs font-medium text-interactive transition-colors hover:border-interactive/50 hover:bg-interactive/10 lg:min-h-control"
                        >
                          {navLedgerOpen
                            ? i18n.t('liquidity.hideBookLedger')
                            : i18n.t('liquidity.inspectBookLedger')}
                        </button>
                        <StatusPill
                          tone={
                            audit.navBookCapMatchesEngine === true
                              ? 'live'
                              : audit.navBookCapMatchesEngine === false
                                ? 'blocked'
                                : 'unknown'
                          }
                          label={
                            audit.navBookCapMatchesEngine === true
                              ? i18n.t('analytics.verified')
                              : audit.navBookCapMatchesEngine === false
                                ? i18n.t('analytics.mismatch')
                                : i18n.t('analytics.unit.unavailable')
                          }
                        />
                      </div>
                    </div>

                    {navLedgerOpen
                      ? (() => {
                          const p = audit.navBookParity
                          const bookLots = parseBigIntSafe(p.bookTotalLots)
                          const quantum = parseBigIntSafe(p.sizeQuantum)
                          const bookSizeFromLots =
                            bookLots != null && quantum != null ? bookLots * quantum : null
                          const engLongOi = parseBigIntSafe(p.engineLongOpenInterest)
                          const engShortOi = parseBigIntSafe(p.engineShortOpenInterest)
                          const engGrossOi =
                            engLongOi != null && engShortOi != null
                              ? engLongOi + engShortOi
                              : null
                          const lotsMatch =
                            bookSizeFromLots != null && engGrossOi != null
                              ? bookSizeFromLots === engGrossOi
                              : null

                          const bookEntryCost = parseBigIntSafe(p.bookTotalEntryCostAssetAtoms)
                          const engLongNotional = engineNotionalToAssetAtoms(
                            parseBigIntSafe(p.engineLongEntryNotional),
                          )
                          const engShortNotional = engineNotionalToAssetAtoms(
                            parseBigIntSafe(p.engineShortEntryNotional),
                          )
                          const engTotalNotional =
                            engLongNotional != null && engShortNotional != null
                              ? engLongNotional + engShortNotional
                              : null
                          const entryMatch =
                            bookEntryCost != null && engTotalNotional != null
                              ? bookEntryCost === engTotalNotional
                              : null

                          return (
                            <div
                              id="nav-book-invariant-ledger"
                              className="border-t border-brand-border/20 bg-app-bg/55 px-5 py-4"
                            >
                              <div className="mb-3 flex flex-wrap items-center justify-between gap-2">
                                <p className="font-mono text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                                  {i18n.t('liquidity.bookEngineInvariantLedger')}
                                </p>
                                <span className="font-mono text-xs text-content-tertiary tabular-nums">
                                  {i18n.t('liquidity.bookVQuantumLot', {
                                    state: solv.bookVersion != null ? String(solv.bookVersion) : '—',
                                    quantum: formatPlxySizeCompact(i18n, quantum),
                                  })}
                                </span>
                              </div>

                              <div className="overflow-x-auto">
                                <table className="w-full text-left font-mono text-xs tabular-nums">
                                  <thead>
                                    <tr className="border-b border-brand-border/20 text-2xs uppercase tracking-wider text-content-tertiary">
                                      <th className="pb-2 pr-4 font-medium">{i18n.t('liquidity.invariant')}</th>
                                      <th className="pb-2 pr-4 font-medium">{'TerminalNavBookV2'}</th>
                                      <th className="pb-2 pr-4 font-medium">{'CfdEngine'}</th>
                                      <th className="pb-2 text-right font-medium">{i18n.t('liquidity.parity')}</th>
                                    </tr>
                                  </thead>
                                  <tbody className="divide-y divide-brand-border/15">
                                    <tr>
                                      <td className="py-2 pr-4 text-content-secondary">
                                        {i18n.t('liquidity.displayCapPrice')}
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {i18n.fmt.decimal(Number(p.bookCapPrice) / 1e8, 2)} PLXY
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {i18n.fmt.decimal(Number(p.engineCapPrice) / 1e8, 2)} PLXY
                                      </td>
                                      <td className="py-2 text-right">
                                        <span
                                          className={
                                            audit.navBookCapMatchesEngine === true
                                              ? 'font-semibold text-positive'
                                              : audit.navBookCapMatchesEngine === false
                                                ? 'font-semibold text-brand-orange'
                                                : 'text-content-tertiary'
                                          }
                                        >
                                          {audit.navBookCapMatchesEngine === true
                                            ? i18n.t('liquidity.match')
                                            : audit.navBookCapMatchesEngine === false
                                              ? i18n.t('liquidity.mismatch')
                                              : '—'}
                                        </span>
                                      </td>
                                    </tr>
                                    <tr>
                                      <td className="py-2 pr-4 text-content-secondary">
                                        {i18n.t('liquidity.openLotsVsGrossOi')}
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {formatLotsCompact(i18n, bookLots)}{' '}
                                        <span className="text-content-tertiary">
                                          ({formatPlxySizeCompact(i18n, bookSizeFromLots)})
                                        </span>
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {formatPlxySizeCompact(i18n, engGrossOi)}{' '}
                                        <span className="text-content-tertiary">
                                          {i18n.t('liquidity.lS', {
                                            engLongOi: formatPlxySizeCompact(i18n, engLongOi),
                                            engShortOi: formatPlxySizeCompact(i18n, engShortOi),
                                          })}
                                        </span>
                                      </td>
                                      <td className="py-2 text-right">
                                        <span
                                          className={
                                            lotsMatch === true
                                              ? 'font-semibold text-positive'
                                              : lotsMatch === false
                                                ? 'font-semibold text-brand-orange'
                                                : 'text-content-tertiary'
                                          }
                                        >
                                          {lotsMatch === true
                                            ? i18n.t('liquidity.match')
                                            : lotsMatch === false
                                              ? i18n.t('liquidity.mismatch')
                                              : '—'}
                                        </span>
                                      </td>
                                    </tr>
                                    <tr>
                                      <td className="py-2 pr-4 text-content-secondary">
                                        {i18n.t('liquidity.entryCostBasis')}
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {i18n.fmt.formatCompactAssets(p.bookTotalEntryCostAssetAtoms)}
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {engTotalNotional != null
                                          ? i18n.fmt.formatCompactAssets(engTotalNotional.toString())
                                          : '—'}{' '}
                                        <span className="text-content-tertiary">
                                          {i18n.t('liquidity.stateLState2S', {
                                            state:
                                              engLongNotional != null
                                                ? i18n.fmt.formatCompactAssets(engLongNotional.toString())
                                                : '—',
                                            state2:
                                              engShortNotional != null
                                                ? i18n.fmt.formatCompactAssets(engShortNotional.toString())
                                                : '—',
                                          })}
                                        </span>
                                      </td>
                                      <td className="py-2 text-right">
                                        <span
                                          className={
                                            entryMatch === true
                                              ? 'font-semibold text-positive'
                                              : entryMatch === false
                                                ? 'font-semibold text-brand-orange'
                                                : 'text-content-tertiary'
                                          }
                                        >
                                          {entryMatch === true
                                            ? i18n.t('liquidity.match')
                                            : entryMatch === false
                                              ? i18n.t('liquidity.mismatch')
                                              : '—'}
                                        </span>
                                      </td>
                                    </tr>
                                    <tr>
                                      <td className="py-2 pr-4 text-content-secondary">
                                        {i18n.t('liquidity.effectiveCapCurves')}
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {i18n.fmt.formatCompactAssets(p.bookTotalEffectiveCapAssetAtoms)}{' '}
                                        <span className="text-content-tertiary">
                                          {i18n.t('liquidity.activeCurves', {
                                            bookActiveCurveCount: p.bookActiveCurveCount,
                                          })}
                                        </span>
                                      </td>
                                      <td className="py-2 pr-4 text-content-primary">
                                        {i18n.t('liquidity.maxLiab', {
                                          maxDirectionalLiabilityAssets: i18n.fmt.formatCompactAssets(
                                            solv.maxDirectionalLiabilityAssets,
                                          ),
                                        })}
                                      </td>
                                      <td className="py-2 text-right text-content-secondary">
                                        {i18n.t('liquidity.bounded')}
                                      </td>
                                    </tr>
                                  </tbody>
                                </table>
                              </div>
                            </div>
                          )
                        })()
                      : null}
                  </li>
                </ul>

                {hasCriticalFaults || audit.dependencyFailures.activeBits.length > 0 ? (
                  <div className="flex flex-wrap items-center gap-2 border-t border-brand-border/20 bg-brand-orange/[0.04] px-5 py-3">
                    <span className="font-mono text-xs font-semibold uppercase tracking-wider text-brand-orange">
                      {i18n.t('liquidity.activeMonitorFlags')}
                    </span>
                    {maskLabels(i18n, 'criticalFault', audit.criticalFaults).map((label) => (
                      <span
                        key={`crit-${label}`}
                        className="border border-brand-orange/45 bg-brand-orange/15 px-2 py-0.5 font-mono text-xs font-semibold text-brand-orange"
                      >
                        {label}
                      </span>
                    ))}
                    {maskLabels(i18n, 'dependencyFailure', audit.dependencyFailures).map((label) => (
                      <span
                        key={`dep-${label}`}
                        className="border border-brand-yellow/45 bg-brand-yellow/15 px-2 py-0.5 font-mono text-xs font-semibold text-brand-yellow"
                      >
                        {i18n.rich('liquidity.depLabel', { label })}
                      </span>
                    ))}
                  </div>
                ) : null}
              </>
            ) : (
              <div className="p-5">
                <EmptyState
                  title={i18n.t('liquidity.settlementmonitorlensHealthAuditUnavailable')}
                  message={i18n.t('liquidity.getsettlementhealthDidNotReturnASnapshot')}
                />
              </div>
            )}
          </Panel>
        </div>
      )}
    </section>
  )
}
