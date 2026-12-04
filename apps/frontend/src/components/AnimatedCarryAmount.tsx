import { type CSSProperties, useEffect, useRef, useState } from 'react'
import { formatPerpsNumber, formatPerpsSummaryAssets } from '../utils/perps'
import {
  advanceLiveCarryState,
  calculateCarryRatePerSecondUsdg,
  formatLiveCarrySummary,
  syncLiveCarrySnapshot,
  type LiveCarryDisplayValue,
  type LiveCarryTrackerState,
  type PerpsCarryAccrual,
} from '../utils/perpsCarry'

interface AnimatedCarryAmountProps {
  pendingCarryAssets?: bigint
  carryAccrual?: PerpsCarryAccrual
}

interface SlotTransition {
  char: string
  prevChar?: string
  rollKey: number
}

interface LiveCarryRenderState {
  checkpointKey: string
  display: LiveCarryDisplayValue
  slotsByRightIndex: Partial<Record<number, SlotTransition>>
  nextRollKey: number
}

const MIN_ROLL_DURATION_MS = 85
const MAX_ROLL_DURATION_MS = 220

function isDigitChar(char: string): boolean {
  return char >= '0' && char <= '9'
}

function buildInitialRenderState(
  checkpointKey: string,
  display: LiveCarryDisplayValue,
): LiveCarryRenderState {
  const slotsByRightIndex: Partial<Record<number, SlotTransition>> = {}
  const text = display.text
  for (let i = 0; i < text.length; i += 1) {
    const rightIndex = text.length - 1 - i
    slotsByRightIndex[rightIndex] = { char: text[i], rollKey: 0 }
  }
  return {
    checkpointKey,
    display,
    slotsByRightIndex,
    nextRollKey: 1,
  }
}

function updateRenderState(
  prev: LiveCarryRenderState,
  checkpointKey: string,
  nextDisplay: LiveCarryDisplayValue,
): LiveCarryRenderState {
  if (prev.checkpointKey === checkpointKey && prev.display.text === nextDisplay.text) {
    return prev
  }

  // Hard reset without rolling when checkpoint changes, precision mode switches, or carry drops.
  if (
    prev.checkpointKey !== checkpointKey ||
    prev.display.decimals !== nextDisplay.decimals ||
    nextDisplay.quantizedUnits < prev.display.quantizedUnits
  ) {
    return buildInitialRenderState(checkpointKey, nextDisplay)
  }

  const text = nextDisplay.text
  const nextSlots: Partial<Record<number, SlotTransition>> = {}
  let nextRollKey = prev.nextRollKey

  for (let i = 0; i < text.length; i += 1) {
    const rightIndex = text.length - 1 - i
    const char = text[i]
    const prevSlot = prev.slotsByRightIndex[rightIndex]

    if (prevSlot?.char === char) {
      // Preserve in-flight roll key so slower higher-order digits finish smoothly.
      nextSlots[rightIndex] = prevSlot
    } else if (prevSlot && isDigitChar(char) && isDigitChar(prevSlot.char)) {
      nextSlots[rightIndex] = {
        char,
        prevChar: prevSlot.char,
        rollKey: nextRollKey,
      }
      nextRollKey += 1
    } else {
      nextSlots[rightIndex] = { char, rollKey: 0 }
    }
  }

  return {
    checkpointKey,
    display: nextDisplay,
    slotsByRightIndex: nextSlots,
    nextRollKey,
  }
}

function formatCarryRateTitle(ratePerSecondUsdg: number, baseCarryBps: bigint): string {
  const aprPercent = formatPerpsNumber(Number(baseCarryBps) / 100, 2, 2)
  const perDay = ratePerSecondUsdg * 86_400
  if (perDay >= 1) {
    return `Live estimate · ~${formatPerpsNumber(perDay, 2)} USDG/day (${aprPercent}% APR)`
  }
  if (perDay >= 0.01) {
    return `Live estimate · ~${formatPerpsNumber(perDay, 4)} USDG/day (${aprPercent}% APR)`
  }
  return `Live estimate · ${aprPercent}% APR flat carry`
}

function CarryDigitSlot({
  char,
  prevChar,
  rollKey,
  rollDurationMs,
}: {
  char: string
  prevChar?: string
  rollKey: number
  rollDurationMs: number
}) {
  if (!isDigitChar(char)) {
    return <span className={char === ' ' ? 'whitespace-pre' : undefined}>{char}</span>
  }

  const shouldRoll = prevChar !== undefined && prevChar !== char && isDigitChar(prevChar)

  return (
    <span className="carry-digit-viewport">
      <span
        key={shouldRoll ? rollKey : 'rest'}
        className={shouldRoll ? 'carry-digit-roll' : 'carry-digit-rest'}
        data-prev={shouldRoll ? prevChar : undefined}
        style={
          shouldRoll
            ? ({ '--carry-roll-duration': `${rollDurationMs.toString()}ms` } as CSSProperties)
            : undefined
        }
      >
        {char}
      </span>
    </span>
  )
}

function LiveAnimatedCarryAmount({
  carryAccrual,
  ratePerSecondUsdg,
}: {
  carryAccrual: PerpsCarryAccrual
  ratePerSecondUsdg: number
}) {
  const {
    basePendingCarryAssets,
    maxProfitAssets,
    baseCarryBps,
    lastCarryIndex,
    unsettledCarryAssets,
    anchorTimeMs,
  } = carryAccrual

  const trackerRef = useRef<LiveCarryTrackerState | undefined>(undefined)
  const lastRenderedRef = useRef<{ checkpointKey: string; text: string } | undefined>(undefined)

  const [renderState, setRenderState] = useState<LiveCarryRenderState>(() => {
    const initialTracker = syncLiveCarrySnapshot(
      undefined,
      carryAccrual,
      performance.now(),
      Date.now(),
    )
    return buildInitialRenderState(
      initialTracker.checkpointKey,
      formatLiveCarrySummary(initialTracker.displayedAtoms),
    )
  })

  useEffect(() => {
    const snapshot: PerpsCarryAccrual = {
      basePendingCarryAssets,
      maxProfitAssets,
      baseCarryBps,
      lastCarryIndex,
      unsettledCarryAssets,
      anchorTimeMs,
    }
    trackerRef.current = syncLiveCarrySnapshot(
      trackerRef.current,
      snapshot,
      performance.now(),
      Date.now(),
    )

    let timeoutId: number | undefined
    let cancelled = false

    const scheduleNext = (delayMs: number) => {
      if (cancelled) return
      timeoutId = window.setTimeout(tick, delayMs)
    }

    const computeNextDelayMs = (decimals: number) => {
      if (typeof document !== 'undefined' && document.visibilityState === 'hidden') {
        return 2_000
      }
      const stepPeriodMs = ((10 ** -decimals) / ratePerSecondUsdg) * 1_000
      if (!Number.isFinite(stepPeriodMs) || stepPeriodMs <= 0) return 500
      return Math.max(50, Math.min(2_000, Math.floor(stepPeriodMs / 4)))
    }

    const tick = () => {
      if (cancelled) return
      const currentTracker = trackerRef.current
      if (!currentTracker) return

      const nextTracker = advanceLiveCarryState(currentTracker, performance.now())
      trackerRef.current = nextTracker
      const nextDisplay = formatLiveCarrySummary(nextTracker.displayedAtoms)

      const lastRendered = lastRenderedRef.current
      if (
        lastRendered?.checkpointKey !== nextTracker.checkpointKey ||
        lastRendered.text !== nextDisplay.text
      ) {
        lastRenderedRef.current = {
          checkpointKey: nextTracker.checkpointKey,
          text: nextDisplay.text,
        }
        setRenderState((prev) => updateRenderState(prev, nextTracker.checkpointKey, nextDisplay))
      }

      scheduleNext(computeNextDelayMs(nextDisplay.decimals))
    }

    const handleVisibilityChange = () => {
      if (document.visibilityState === 'visible') {
        if (timeoutId !== undefined) window.clearTimeout(timeoutId)
        tick()
      }
    }

    scheduleNext(16)
    document.addEventListener('visibilitychange', handleVisibilityChange)
    return () => {
      cancelled = true
      if (timeoutId !== undefined) window.clearTimeout(timeoutId)
      document.removeEventListener('visibilitychange', handleVisibilityChange)
    }
  }, [
    basePendingCarryAssets,
    maxProfitAssets,
    baseCarryBps,
    lastCarryIndex,
    unsettledCarryAssets,
    anchorTimeMs,
    ratePerSecondUsdg,
  ])

  const { display, slotsByRightIndex } = renderState
  const lastDigitPeriodMs = ((10 ** -display.decimals) / ratePerSecondUsdg) * 1_000
  const rollDurationMs = Math.round(
    Math.max(MIN_ROLL_DURATION_MS, Math.min(MAX_ROLL_DURATION_MS, lastDigitPeriodMs * 0.65)),
  )
  const textLength = display.text.length

  return (
    <span
      className="inline-flex items-baseline tabular-nums"
      title={formatCarryRateTitle(ratePerSecondUsdg, baseCarryBps)}
      data-live-carry="true"
    >
      {Array.from(display.text, (char, index) => {
        const rightIndex = textLength - 1 - index
        const slot = slotsByRightIndex[rightIndex]
        return (
          <CarryDigitSlot
            key={`slot-${rightIndex.toString()}`}
            char={char}
            prevChar={slot?.prevChar}
            rollKey={slot?.rollKey ?? 0}
            rollDurationMs={rollDurationMs}
          />
        )
      })}
    </span>
  )
}

export function AnimatedCarryAmount({
  pendingCarryAssets,
  carryAccrual,
}: AnimatedCarryAmountProps) {
  if (!carryAccrual) {
    return <>{formatPerpsSummaryAssets(pendingCarryAssets)}</>
  }

  const ratePerSecondUsdg = calculateCarryRatePerSecondUsdg(
    carryAccrual.maxProfitAssets,
    carryAccrual.baseCarryBps,
  )

  if (ratePerSecondUsdg <= 0) {
    return <>{formatPerpsSummaryAssets(pendingCarryAssets)}</>
  }

  return (
    <LiveAnimatedCarryAmount
      carryAccrual={carryAccrual}
      ratePerSecondUsdg={ratePerSecondUsdg}
    />
  )
}
