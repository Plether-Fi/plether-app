import { type Messages, useMessages } from '../i18n/analytics'
import { useState } from 'react'
import type {
  AccountProtectionSnapshot,
  LinkedPositionProtection,
  OrderProtectionCheck,
  OrderProtectionsPayload,
  ProtectionCheckStatus,
} from '../api'
import {
  formatCheckValue,
  protectionCopy,
  isActivePositionProtectionStatus,
  normalizeAccountProtection,
  protectionLifecycleTone,
} from '../utils/orderProtections'
import { OraclePriceLink } from './OraclePriceLink'
import { StatusPill, type StatusTone } from './StatusPill'
import { Panel } from './ui'

function CheckMark({ status }: { status: ProtectionCheckStatus | 'active' | 'triggered' }) {
  if (status === 'passed' || status === 'active') {
    return (
      <span
        aria-hidden="true"
        className="inline-flex h-4 w-4 shrink-0 items-center justify-center border border-positive/55 bg-positive/15 font-mono text-2xs font-bold text-positive"
      >
        ✓
      </span>
    )
  }
  if (status === 'triggered') {
    return (
      <span
        aria-hidden="true"
        className="inline-flex h-4 w-4 shrink-0 items-center justify-center border border-brand-peach/55 bg-brand-peach/15 font-mono text-2xs font-bold text-brand-peach"
      >
        ✓
      </span>
    )
  }
  if (status === 'failed') {
    return (
      <span
        aria-hidden="true"
        className="inline-flex h-4 w-4 shrink-0 items-center justify-center border border-brand-orange/60 bg-brand-orange/15 font-mono text-2xs font-bold text-brand-orange"
      >
        ✕
      </span>
    )
  }
  return (
    <span
      aria-hidden="true"
      className="inline-flex h-4 w-4 shrink-0 items-center justify-center border border-dashed border-brand-border/40 font-mono text-2xs text-content-tertiary"
    >
      ○
    </span>
  )
}

function limitComparator(check: OrderProtectionCheck, side?: string | null): string {
  if (check.key === 'min_post_balance' || check.key === 'min_post_equity') return '≥ '
  if (check.key === 'price_limit') {
    if (side === 'long') return '≤ '
    if (side === 'short') return '≥ '
    return ''
  }
  if (
    check.key === 'execution_window' ||
    check.key.startsWith('max_')
  ) {
    return '≤ '
  }
  return ''
}

function CheckRow({ check, side }: { check: OrderProtectionCheck; side?: string | null }) {
  const i18n = useMessages()
  const copy = protectionCopy(check, i18n)
  const limitLabel =
    check.status === 'not_set'
      ? i18n.t('analytics.unbounded')
      : check.limitValue != null
        ? `${limitComparator(check, side)}${formatCheckValue(check.limitValue, check.unit, i18n)}`
        : '—'
  const actualLabel = check.actualValue != null ? formatCheckValue(check.actualValue, check.unit, i18n) : null

  return (
    <li className="flex flex-wrap items-start justify-between gap-x-3 gap-y-1 wrap-anywhere border-b border-brand-border/15 py-2.5 last:border-0">
      <div className="flex min-w-0 items-start gap-2.5">
        <div className="mt-0.5">
          <CheckMark status={check.status} />
        </div>
        <div className="min-w-0">
          <p
            className={`text-xs font-semibold ${
              check.status === 'failed'
                ? 'text-brand-orange'
                : check.status === 'not_set'
                  ? 'text-content-tertiary'
                  : 'text-content-primary'
            }`}
          >
            {copy.label}
          </p>
          <p className="mt-0.5 text-xs leading-4 text-content-tertiary">{copy.detail}</p>
        </div>
      </div>
      <div className="ms-auto max-w-full text-right font-mono text-xs tabular-nums">
        {actualLabel && check.unit !== 'hash' ? <div className="text-content-primary">{actualLabel}</div> : null}
        <div
          className={
            check.status === 'failed'
              ? 'text-brand-orange'
              : check.status === 'passed'
                ? 'text-positive'
                : 'text-content-tertiary'
          }
        >
          {limitLabel}
        </div>
      </div>
    </li>
  )
}

function legStatusForChecklist(
  i18n: Messages,
  hasPrice: boolean,
  protection: LinkedPositionProtection | null,
  legName: 'TakeProfit' | 'StopLoss',
): { mark: ProtectionCheckStatus | 'active' | 'triggered'; badge: string; tone: StatusTone } {
  if (!hasPrice || !protection) {
    return { mark: 'not_set', badge: i18n.t('analytics.notSet'), tone: 'unknown' }
  }
  const lower = protection.status.toLowerCase()
  const wasTriggeredLeg = protection.triggeredLeg === legName
  if (wasTriggeredLeg && (lower === 'executed' || lower === 'triggered')) {
    return {
      mark: 'triggered',
      badge: lower === 'executed' ? i18n.t('analytics.executed') : i18n.t('analytics.triggered'),
      tone: 'ready',
    }
  }
  if (lower === 'armed' || lower === 'pendingopen') {
    return { mark: 'active', badge: i18n.code(protection.status), tone: 'live' }
  }
  if (lower === 'latched') {
    return { mark: 'triggered', badge: i18n.t('analytics.latched'), tone: 'degraded' }
  }
  if (lower === 'failed' || lower === 'liquidated') {
    return { mark: 'failed', badge: i18n.code(protection.status), tone: 'blocked' }
  }
  return { mark: 'not_set', badge: i18n.code(protection.status), tone: 'unknown' }
}

/**
 * Compact checklist badges rendered directly on each Open row in /wallets/:address and /execution.
 */
export function OrderProtectionsInlineChecklist({ protections }: { protections?: OrderProtectionsPayload | null }) {
  const i18n = useMessages()
  if (!protections) {
    return <span className="font-mono text-xs text-content-tertiary">—</span>
  }

  const { summary, executionChecks, positionProtection } = protections
  const v3Failed = summary.v3FailedCount > 0
  const v3Passed = summary.v3PassedCount
  const v3Enforced = summary.v3EnforcedCount

  const tpPrice = positionProtection?.takeProfitTriggerPrice ?? null
  const slPrice = positionProtection?.stopLossTriggerPrice ?? null
  const posStatus = positionProtection?.status ?? null
  const posActiveOrExecuted =
    posStatus != null &&
    ['armed', 'pendingopen', 'triggered', 'executed', 'latched'].includes(posStatus.toLowerCase())

  const tooltip = [
    ...executionChecks
      .filter((c) => c.status === 'passed' || c.status === 'failed')
      .map((check) => {
        const { label, detail } = protectionCopy(check, i18n)
        return `${check.status === 'passed' ? '✓' : '✕'} ${label}: ${detail}`
      }),
    tpPrice
      ? `✓ TP ${i18n.fmt.formatPrice(tpPrice)} (${posStatus ? i18n.code(posStatus) : i18n.t('analytics.attached')})`
      : i18n.t('analytics.takeProfitUnset'),
    slPrice
      ? `✓ SL ${i18n.fmt.formatPrice(slPrice)} (${posStatus ? i18n.code(posStatus) : i18n.t('analytics.attached')})`
      : i18n.t('analytics.stopLossUnset'),
  ].join('\n')

  return (
    <div
      className="flex flex-wrap items-center gap-1"
      title={tooltip}
      aria-label={i18n.t('analytics.openOrderProtectionsChecklist')}
    >
      {v3Enforced > 0 ? (
        <span
          className={`inline-flex items-center gap-1 border px-1.5 py-0.5 font-mono text-2xs font-semibold leading-none ${
            v3Failed
              ? 'border-brand-orange/50 bg-brand-orange/15 text-brand-orange'
              : 'border-positive/40 bg-positive/10 text-positive'
          }`}
        >
          <span aria-hidden="true">{v3Failed ? '✕' : '✓'}</span>
          <span>{i18n.t('analytics.v3passedV3enforcedV3', { v3Passed, v3Enforced })}</span>
        </span>
      ) : null}

      <span
        className={`inline-flex items-center gap-1 border px-1.5 py-0.5 font-mono text-2xs leading-none ${
          tpPrice
            ? posActiveOrExecuted
              ? 'border-positive/40 bg-positive/10 text-positive'
              : 'border-brand-border/35 bg-surface-panel text-content-secondary'
            : 'border-dashed border-brand-border/25 text-content-tertiary'
        }`}
      >
        <span aria-hidden="true">{tpPrice ? '✓' : '○'}</span>
        <span>{i18n.t('analytics.tpState', { state: tpPrice ? ` ${i18n.fmt.formatPrice(tpPrice)}` : '' })}</span>
      </span>

      <span
        className={`inline-flex items-center gap-1 border px-1.5 py-0.5 font-mono text-2xs leading-none ${
          slPrice
            ? posActiveOrExecuted
              ? 'border-brand-peach/45 bg-brand-peach/10 text-brand-peach'
              : 'border-brand-border/35 bg-surface-panel text-content-secondary'
            : 'border-dashed border-brand-border/25 text-content-tertiary'
        }`}
      >
        <span aria-hidden="true">{slPrice ? '✓' : '○'}</span>
        <span>{i18n.t('analytics.slState', { state: slPrice ? ` ${i18n.fmt.formatPrice(slPrice)}` : '' })}</span>
      </span>
    </div>
  )
}

/**
 * Full protocol-level order & position protections checklist shown on /tx/:txHash for Open orders.
 */
export function OrderProtectionsChecklistPanel({
  protections,
  side,
}: {
  protections: OrderProtectionsPayload
  side?: string | null
}) {
  const i18n = useMessages()
  const coreChecks = protections.executionChecks.filter((c) => c.category === 'core')
  const accountingChecks = protections.executionChecks.filter((c) => c.category !== 'core')
  const hasEnforcedAccounting = accountingChecks.some(
    (c) => c.status === 'passed' || c.status === 'failed',
  )
  const [showAllAccounting, setShowAllAccounting] = useState(hasEnforcedAccounting)

  const { summary, positionProtection } = protections
  const tpState = legStatusForChecklist(i18n, summary.hasTakeProfit, positionProtection, 'TakeProfit')
  const slState = legStatusForChecklist(i18n, summary.hasStopLoss, positionProtection, 'StopLoss')

  const v3BadgeTone: StatusTone =
    summary.v3FailedCount > 0 ? 'blocked' : summary.v3PassedCount > 0 ? 'live' : 'unknown'
  const v3BadgeLabel =
    summary.v3FailedCount > 0
      ? i18n.t('analytics.v3GuardFailed', { v3FailedCount: i18n.fmt.number(summary.v3FailedCount) })
      : i18n.t('analytics.v3GuardsPassed', {
          v3PassedCount: i18n.fmt.number(summary.v3PassedCount),
          v3EnforcedCount: i18n.fmt.number(summary.v3EnforcedCount),
        })

  const posBadgeLabel = positionProtection
    ? `${summary.hasTakeProfit && summary.hasStopLoss ? i18n.t('analytics.tpSl') : summary.hasTakeProfit ? i18n.t('analytics.tp') : summary.hasStopLoss ? i18n.t('analytics.sl') : i18n.t('analytics.protection2')} · ${i18n.code(positionProtection.status)}`
    : i18n.t('analytics.noTpSlAttached')

  const sourceLabel =
    protections.boundsSource === 'commit_receipt'
      ? i18n.t('analytics.verifiedFromCommitTxReceipt')
      : protections.boundsSource === 'indexed_event'
        ? i18n.t('analytics.indexedV3Intentregistered')
        : i18n.t('analytics.orderOutcomeRecord')

  return (
    <Panel className="p-5 sm:p-6">
      <div className="flex flex-wrap items-start justify-between gap-3 border-b border-brand-border/20 pb-4">
        <div>
          <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
            {i18n.t('analytics.orderPositionProtectionsChecklist')}
          </p>
          <p className="mt-1 text-xs text-content-secondary">
            {i18n.t('analytics.onChainV3ExecutionGuardrailsCommitted', { orderId: protections.orderId })}
          </p>
        </div>
        <div className="flex flex-wrap items-center gap-2">
          <StatusPill tone={v3BadgeTone} label={v3BadgeLabel} />
          <StatusPill
            tone={positionProtection ? protectionLifecycleTone(positionProtection.status) : 'unknown'}
            label={posBadgeLabel}
          />
          <span className="border border-brand-border/25 bg-app-bg/60 px-2 py-0.5 font-mono text-2xs text-content-tertiary">
            {sourceLabel}
          </span>
        </div>
      </div>

      <div className="mt-5 grid gap-6 lg:grid-cols-12">
        <div className="lg:col-span-7">
          <div className="mb-2 flex items-center justify-between gap-2">
            <h3 className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
              {i18n.t('analytics.v3ExecutionGuardrails')}
            </h3>
            {summary.v3UnboundedCount > 0 ? (
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('analytics.enforcedUnbounded', {
                  v3EnforcedCount: summary.v3EnforcedCount,
                  v3UnboundedCount: summary.v3UnboundedCount,
                })}
              </span>
            ) : null}
          </div>

          {coreChecks.length > 0 ? (
            <ul
              className="border border-brand-border/20 bg-app-bg/45 px-4"
              aria-label={i18n.t('analytics.coreV3ExecutionProtections')}
            >
              {coreChecks.map((check) => (
                <CheckRow key={check.key} check={check} side={side} />
              ))}
            </ul>
          ) : (
            <p className="border border-brand-border/20 bg-app-bg/45 px-4 py-3 text-xs text-content-tertiary">
              {i18n.t('analytics.noV3IntentBoundsWereIndexed')}
            </p>
          )}

          {accountingChecks.length > 0 ? (
            <div className="mt-3">
              <button
                type="button"
                aria-expanded={showAllAccounting}
                onClick={() => {
                  setShowAllAccounting((prev) => !prev)
                }}
                className="flex min-h-touch w-full cursor-pointer lg:min-h-control items-center justify-between border border-brand-border/20 bg-surface-panel/60 px-4 py-2 text-left text-xs font-semibold text-content-secondary transition-colors hover:border-brand-peach/40 hover:text-content-primary"
              >
                <span>
                  {i18n.t('analytics.strictAccountingBounds', {
                    count: accountingChecks.length,
                    state: hasEnforcedAccounting
                      ? i18n.t('analytics.checked')
                      : i18n.t('analytics.unboundedOnWebTicket'),
                  })}
                </span>
                <span className="font-mono text-xs text-brand-peach">
                  {showAllAccounting ? i18n.t('analytics.hide') : i18n.t('analytics.inspect2')}
                </span>
              </button>
              {showAllAccounting ? (
                <ul
                  className="border-x border-b border-brand-border/20 bg-app-bg/35 px-4"
                  aria-label={i18n.t('analytics.strictV3AccountingBounds')}
                >
                  {accountingChecks.map((check) => (
                    <CheckRow key={check.key} check={check} side={side} />
                  ))}
                </ul>
              ) : null}
            </div>
          ) : null}
        </div>

        <div className="lg:col-span-5">
          <div className="mb-2 flex items-center justify-between gap-2">
            <h3 className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
              {i18n.t('analytics.tpSlPositionProtections')}
            </h3>
            {positionProtection ? (
              <span className="font-mono text-xs text-content-tertiary">
                {i18n.t('analytics.protection', { protectionId: positionProtection.protectionId })}
              </span>
            ) : null}
          </div>

          <div className="border border-brand-border/20 bg-app-bg/45 px-4">
            <ul aria-label={i18n.t('analytics.takeProfitAndStopLossChecklist')}>
              <li className="flex flex-wrap items-start justify-between gap-x-3 gap-y-1 wrap-anywhere border-b border-brand-border/15 py-3">
                <div className="flex items-start gap-2.5">
                  <div className="mt-0.5">
                    <CheckMark status={tpState.mark} />
                  </div>
                  <div>
                    <p
                      className={`text-xs font-semibold ${
                        summary.hasTakeProfit ? 'text-content-primary' : 'text-content-tertiary'
                      }`}
                    >
                      {i18n.t('analytics.takeProfitTp')}
                    </p>
                    <p className="mt-0.5 text-xs text-content-tertiary">
                      {positionProtection?.takeProfitTriggerPrice
                        ? i18n.t('analytics.triggersCloseAtPlxy', {
                            takeProfitTriggerPrice: i18n.fmt.formatPrice(positionProtection.takeProfitTriggerPrice),
                          })
                        : i18n.t('analytics.noTakeProfitTriggerAttachedTo')}
                    </p>
                  </div>
                </div>
                <div className="ms-auto max-w-full text-right">
                  <div className="font-mono text-xs font-semibold text-content-primary tabular-nums">
                    {positionProtection?.takeProfitTriggerPrice
                      ? i18n.fmt.formatPrice(positionProtection.takeProfitTriggerPrice)
                      : '—'}
                  </div>
                  <div className="mt-1">
                    <StatusPill tone={tpState.tone} label={tpState.badge} />
                  </div>
                </div>
              </li>

              <li className="flex flex-wrap items-start justify-between gap-x-3 gap-y-1 wrap-anywhere py-3">
                <div className="flex items-start gap-2.5">
                  <div className="mt-0.5">
                    <CheckMark status={slState.mark} />
                  </div>
                  <div>
                    <p
                      className={`text-xs font-semibold ${
                        summary.hasStopLoss ? 'text-content-primary' : 'text-content-tertiary'
                      }`}
                    >
                      {i18n.t('analytics.stopLossSl')}
                    </p>
                    <p className="mt-0.5 text-xs text-content-tertiary">
                      {positionProtection?.stopLossTriggerPrice
                        ? i18n.t('analytics.triggersCloseAtStoplosstriggerpricePlxy', {
                            stopLossTriggerPrice: i18n.fmt.formatPrice(positionProtection.stopLossTriggerPrice),
                          })
                        : i18n.t('analytics.noStopLossTriggerAttachedTo')}
                    </p>
                  </div>
                </div>
                <div className="ms-auto max-w-full text-right">
                  <div className="font-mono text-xs font-semibold text-content-primary tabular-nums">
                    {positionProtection?.stopLossTriggerPrice
                      ? i18n.fmt.formatPrice(positionProtection.stopLossTriggerPrice)
                      : '—'}
                  </div>
                  <div className="mt-1">
                    <StatusPill tone={slState.tone} label={slState.badge} />
                  </div>
                </div>
              </li>
            </ul>

            {positionProtection ? (
              <dl className="grid grid-cols-2 gap-x-4 gap-y-2 border-t border-brand-border/20 py-3 text-xs">
                <div>
                  <dt className="text-content-tertiary">{i18n.t('analytics.triggeredLeg')}</dt>
                  <dd className="mt-0.5 font-mono text-content-primary">
                    {positionProtection.triggeredLeg
                      ? i18n.code(positionProtection.triggeredLeg)
                      : i18n.t('analytics.notTriggered')}
                  </dd>
                </div>
                <div>
                  <dt className="text-content-tertiary">{i18n.t('analytics.triggerBounty')}</dt>
                  <dd className="mt-0.5 font-mono text-content-primary tabular-nums">
                    {positionProtection.triggerBountyAssets
                      ? i18n.fmt.formatAssets(positionProtection.triggerBountyAssets)
                      : '—'}
                  </dd>
                </div>
                {positionProtection.triggerMarkPrice ? (
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('analytics.triggerMarkPrice')}</dt>
                    <dd className="mt-0.5 font-mono text-content-primary tabular-nums">
                      <OraclePriceLink updateId={positionProtection.triggerOracleUpdateId}>
                        {i18n.fmt.formatPrice(positionProtection.triggerMarkPrice)}
                      </OraclePriceLink>
                    </dd>
                  </div>
                ) : null}
                {positionProtection.linkedOrderId ? (
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('analytics.linkedCloseOrder')}</dt>
                    <dd className="mt-0.5 font-mono text-content-primary">#{positionProtection.linkedOrderId}</dd>
                  </div>
                ) : null}
                {positionProtection.armedBlock ? (
                  <div>
                    <dt className="text-content-tertiary">{i18n.t('analytics.armedBlock')}</dt>
                    <dd className="mt-0.5 font-mono text-content-primary tabular-nums">
                      {i18n.fmt.number(BigInt(positionProtection.armedBlock))}
                    </dd>
                  </div>
                ) : null}
              </dl>
            ) : null}
          </div>
        </div>
      </div>
    </Panel>
  )
}

/**
 * Compact active TP/SL checklist strip shown inside the Open Perpetual Position card on /wallets/:address.
 */
export function ActivePositionProtectionStrip({ protections }: { protections: AccountProtectionSnapshot[] }) {
  const i18n = useMessages()
  const normalized = protections.map((item, idx) => normalizeAccountProtection(item, String(idx + 1)))
  const active = normalized.find((p) => isActivePositionProtectionStatus(p.status)) ?? null

  return (
    <div
      className="border-t border-brand-border/15 bg-app-bg/40 px-5 py-3"
      aria-label={i18n.t('analytics.activePositionTpSlProtections')}
    >
      <div className="flex flex-wrap items-center justify-between gap-2">
        <span className="text-xs font-semibold uppercase tracking-wider text-content-tertiary">
          {i18n.t('analytics.positionTpSlChecklist')}
        </span>
        {active ? (
          <StatusPill
            tone={protectionLifecycleTone(active.status)}
            label={`#${active.protectionId} · ${i18n.code(active.status)}`}
          />
        ) : (
          <span className="font-mono text-xs text-content-tertiary">{i18n.t('analytics.noActiveTpSlArmed')}</span>
        )}
      </div>
      <div className="mt-2 flex flex-wrap gap-3 text-xs">
        <div className="inline-flex items-center gap-1.5">
          <CheckMark status={active?.takeProfitTriggerPrice ? 'active' : 'not_set'} />
          <span className="text-content-secondary">{i18n.t('analytics.takeProfit')}</span>
          <span className="font-mono font-semibold text-content-primary tabular-nums">
            {active?.takeProfitTriggerPrice
              ? i18n.fmt.formatPrice(active.takeProfitTriggerPrice)
              : i18n.t('analytics.notSet')}
          </span>
        </div>
        <div className="inline-flex items-center gap-1.5">
          <CheckMark status={active?.stopLossTriggerPrice ? 'active' : 'not_set'} />
          <span className="text-content-secondary">{i18n.t('analytics.stopLoss')}</span>
          <span className="font-mono font-semibold text-content-primary tabular-nums">
            {active?.stopLossTriggerPrice
              ? i18n.fmt.formatPrice(active.stopLossTriggerPrice)
              : i18n.t('analytics.notSet')}
          </span>
        </div>
      </div>
    </div>
  )
}
