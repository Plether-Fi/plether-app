import { useEffect, useRef } from 'react'
import { useUtcNow } from '../hooks/useUtcNow'
import { formatCountdown } from '../utils/format'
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
      <span className="font-mono text-xs font-semibold text-brand-orange">
        Release cancelled
      </span>
    )
  }
  if (schedulingStatus === 'delayed') {
    return (
      <span className="font-mono text-xs font-semibold text-brand-yellow">
        Timer suspended · awaiting verified time
      </span>
    )
  }
  if (!effectiveAt || !validTime) {
    if (timingPrecision === 'day_only') {
      return (
        <span className="font-mono text-xs font-semibold text-brand-yellow">
          {sessionWindowLabel ?? 'Tokyo session window'}
        </span>
      )
    }
    if (timingPrecision === 'tentative') {
      return (
        <span className="font-mono text-xs font-semibold text-brand-yellow">
          Tentative · time unconfirmed
        </span>
      )
    }
    return (
      <span className="font-mono text-xs font-semibold text-brand-yellow">
        Timer suspended · awaiting verified time
      </span>
    )
  }

  const remainingMs = effectiveMs - correctedNow
  const elapsedMs = correctedNow - effectiveMs
  const postWindowMs = windowPostMinutes * 60_000

  let statusAnnouncement = ''
  if (currentBucket === 'live_waiting') {
    statusAnnouncement = 'Live pre-release window open.'
  } else if (currentBucket === 'live_0_15') {
    statusAnnouncement = 'Release window live; tracking PLXY reaction.'
  } else if (currentBucket === 'live_15_30') {
    statusAnnouncement = '15-minute release checkpoint reached.'
  } else if (currentBucket === 'live_post') {
    statusAnnouncement =
      windowPostMinutes === 90
        ? 'Press conference window live.'
        : '15-minute release checkpoint reached.'
  } else if (currentBucket === 'recap') {
    statusAnnouncement = `${String(windowPostMinutes)}-minute release window complete.`
  }

  if (remainingMs > 0) {
    const countdown = formatCountdown(effectiveAt, correctedNow)
    return (
      <>
        <span
          className={
            compact
              ? 'font-mono text-xs font-semibold tabular-nums text-brand-peach'
              : 'font-mono text-lg font-bold tabular-nums text-brand-peach sm:text-xl'
          }
          aria-label={`Time until release: ${countdown}`}
        >
          T−{countdown}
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
              : 'font-mono text-lg font-bold tabular-nums text-positive sm:text-xl'
          }
        >
          LIVE · T+{String(mins)}m {String(secs).padStart(2, '0')}s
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
        Window complete
      </span>
      <span className="sr-only" aria-live="polite">
        {statusAnnouncement}
      </span>
    </>
  )
}
