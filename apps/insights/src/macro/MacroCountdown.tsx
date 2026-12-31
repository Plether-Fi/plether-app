import { useEffect, useRef } from 'react'
import { useUtcNow } from '../hooks/useUtcNow'
import { useI18n } from '../i18n'
import type { MacroSchedulingStatus, MacroTimingPrecision } from './types.ts'

export interface MacroCountdownProps {
  effectiveAt: string | null
  schedulingStatus: MacroSchedulingStatus
  timingPrecision?: MacroTimingPrecision
  sessionWindowLabel?: string | null
  windowPostMinutes?: 60 | 90
  serverClockOffsetMs?: number
  compact?: boolean
  onPhaseBoundary?: (nowMs: number) => void
}

function classifyBoundaryBucket(
  effectiveMs: number,
  nowMs: number,
  windowPostMinutes: 60 | 90,
): string {
  const diffSec = (nowMs - effectiveMs) / 1000
  const postSec = windowPostMinutes * 60
  if (diffSec < -900) return 'upcoming'
  if (diffSec < 0) return 'live_waiting'
  if (diffSec < 900) return 'live_0_15'
  if (windowPostMinutes === 90 && diffSec < 1800) return 'live_15_30'
  if (diffSec < postSec) return 'live_post'
  return 'recap'
}

/**
 * Isolated second-by-second countdown timer. Keeping `useUtcNow` scoped to this leaf
 * prevents the chart and page shell from re-rendering every second.
 * Announces coarse phase transitions politely without reading every tick to screen readers.
 */
export function MacroCountdown({
  effectiveAt,
  schedulingStatus,
  timingPrecision = 'confirmed_minute',
  sessionWindowLabel = null,
  windowPostMinutes = 60,
  serverClockOffsetMs = 0,
  compact = false,
  onPhaseBoundary,
}: MacroCountdownProps) {
  const { t, fmt } = useI18n()
  const rawNow = useUtcNow(1_000)
  const correctedNow = rawNow + serverClockOffsetMs
  const effectiveMs = effectiveAt ? Date.parse(effectiveAt) : Number.NaN
  const validTime = Number.isFinite(effectiveMs)

  const currentBucket =
    validTime && schedulingStatus !== 'delayed' && schedulingStatus !== 'cancelled'
      ? classifyBoundaryBucket(effectiveMs, correctedNow, windowPostMinutes)
      : schedulingStatus

  const prevBucketRef = useRef<string>(currentBucket)
  useEffect(() => {
    if (prevBucketRef.current !== currentBucket) {
      prevBucketRef.current = currentBucket
      onPhaseBoundary?.(correctedNow)
    }
  }, [correctedNow, currentBucket, onPhaseBoundary])

  if (schedulingStatus === 'cancelled') {
    return (
      <span className="font-mono text-xs font-semibold text-negative">
        {t('shared.timer.cancelled')}
      </span>
    )
  }
  if (schedulingStatus === 'delayed') {
    return (
      <span className="font-mono text-xs font-semibold text-warning">
        {t('shared.timer.suspended')}
      </span>
    )
  }
  if (!effectiveAt || !validTime) {
    if (timingPrecision === 'day_only') {
      return (
        <span className="font-mono text-xs font-semibold text-warning">
          {sessionWindowLabel ?? t('shared.timer.session')}
        </span>
      )
    }
    if (timingPrecision === 'tentative') {
      return (
        <span className="font-mono text-xs font-semibold text-warning">
          {t('shared.timer.tentative')}
        </span>
      )
    }
    return (
      <span className="font-mono text-xs font-semibold text-warning">
        {t('shared.timer.suspended')}
      </span>
    )
  }

  const remainingMs = effectiveMs - correctedNow
  const elapsedMs = correctedNow - effectiveMs
  const postWindowMs = windowPostMinutes * 60_000

  let statusAnnouncement = ''
  if (currentBucket === 'live_waiting') {
    statusAnnouncement = t('shared.timer.open')
  } else if (currentBucket === 'live_0_15') {
    statusAnnouncement = t('shared.timer.tracking')
  } else if (currentBucket === 'live_15_30') {
    statusAnnouncement = t('shared.timer.checkpoint')
  } else if (currentBucket === 'live_post') {
    statusAnnouncement =
      windowPostMinutes === 90
        ? t('shared.timer.conference')
        : t('shared.timer.checkpoint')
  } else if (currentBucket === 'recap') {
    statusAnnouncement = t('shared.timer.recap', { minutes: windowPostMinutes })
  }

  if (remainingMs > 0) {
    const seconds = Math.floor(remainingMs / 1000)
    const padded = (n: number) => fmt.number(n, { minimumIntegerDigits: 2 })
    const countdown = t('shared.timer.countdown', {
      days: fmt.number(Math.floor(seconds / 86400), { useGrouping: false }),
      hours: padded(Math.floor(seconds / 3600) % 24),
      minutes: padded(Math.floor(seconds / 60) % 60),
      seconds: padded(seconds % 60),
    })
    return (
      <>
        <span
          className={
            compact
              ? 'font-mono text-xs font-semibold tabular-nums text-interactive'
              : 'font-mono text-base font-bold tabular-nums text-interactive sm:text-xl'
          }
          aria-label={t('shared.timer.until', { time: countdown })}
        >
          {'T−' + countdown}
        </span>
        {statusAnnouncement ? (
          <span className="sr-only" aria-live="polite">
            {statusAnnouncement}
          </span>
        ) : null}
      </>
    )
  }

  if (elapsedMs < postWindowMs) {
    const mins = Math.floor(elapsedMs / 60_000)
    const secs = Math.floor((elapsedMs % 60_000) / 1000)
    return (
      <>
        <span
          className={
            compact
              ? 'font-mono text-xs font-semibold tabular-nums text-positive'
              : 'font-mono text-base font-bold tabular-nums text-positive sm:text-xl'
          }
        >
          {t('shared.timer.live', { minutes: fmt.number(mins), seconds: fmt.number(secs, { minimumIntegerDigits: 2 }) })}
        </span>
        <span className="sr-only" aria-live="polite">
          {statusAnnouncement}
        </span>
      </>
    )
  }

  return (
    <>
      <span className="font-mono text-xs font-semibold text-content-secondary">
        {t('shared.timer.complete')}
      </span>
      <span className="sr-only" aria-live="polite">
        {statusAnnouncement}
      </span>
    </>
  )
}
