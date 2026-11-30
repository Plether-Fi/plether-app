import { useEffect, useMemo, useSyncExternalStore } from 'react'
import type { PreparedPerpsOrderV3 } from '../contracts/perpsOrderV3'
import { reportTransactionFailure } from '../analytics/transactionErrors'
import { captureAnalyticsEvent } from '../analytics/client'
import { getPreparationFailureProperties, preparationFailure } from '../utils/perpsPreparationDiagnostics'
import { isPerpsOracleSyncError } from '../utils/perpsErrors'

export const PREPARATION_IDLE_MS = 500
export const PREPARATION_REUSE_MS = 10_000
export const PREPARATION_TIMEOUT_MS = 30_000
export const ORACLE_RECOVERY_RETRY_MS = 2_000
export const ORACLE_RECOVERY_UNAVAILABLE = 'Market prices are temporarily unavailable. Your order details are saved.'

/** Value keys preserve bigint and Infinity; never send these keys to analytics. */
export function orderPreparationKey(value: unknown): string {
  return JSON.stringify(value, (_, item: unknown) => {
    if (typeof item === 'bigint') return { bigint: item.toString() }
    if (typeof item === 'number' && !Number.isFinite(item)) return { number: String(item) }
    if (item !== null && typeof item === 'object' && !Array.isArray(item)) {
      return Object.fromEntries(Object.entries(item).sort(([a], [b]) => a.localeCompare(b)))
    }
    return item
  })
}

type Mode = 'inactive' | 'background' | 'review'
type Source = 'background' | 'cold' | 'refresh'
interface Candidate<T> { key: string; input: T }
interface Options<T> {
  candidate?: Candidate<T>
  identityKey: string
  /** User-entered trade intent, excluding live market/account values. When
   * supplied, warm once per intent; context polling only invalidates reuse. */
  backgroundKey?: string
  contextKey?: string
  /** Matches read-only work across the transition to a review that also needs a quote. */
  readOnlyKey?: string
  reviewValid?: boolean
  mode: Mode
  prepare: (input: T, signal?: AbortSignal) => Promise<PreparedPerpsOrderV3>
  prepareReview?: (input: T, signal: AbortSignal, existingPrepared?: PreparedPerpsOrderV3) => Promise<PreparedPerpsOrderV3>
}
interface PreparationState {
  key?: string
  identityKey?: string
  contextKey?: string
  status: 'idle' | 'pending' | 'ready' | 'error'
  result?: PreparedPerpsOrderV3
  previous?: PreparedPerpsOrderV3
  error?: unknown
  supportReference?: string
  startedAt: number
  visible: boolean
  slow: boolean
  refreshing: boolean
  recoveringOracle: boolean
}
const initialState: PreparationState = {
  key: undefined, identityKey: undefined, contextKey: undefined, result: undefined, previous: undefined, error: undefined, supportReference: undefined,
  status: 'idle', startedAt: 0, visible: true, slow: false, refreshing: false, recoveringOracle: false,
}

// A small external store lets an already prepared result be used on the first
// modal render, while effects schedule RPC work and never run it during render.
class PreparationController<T> {
  state = { ...initialState, visible: typeof document === 'undefined' || document.visibilityState !== 'hidden' }
  listeners = new Set<() => void>()
  options?: Options<T>
  abortController?: AbortController
  generation = 0
  timer?: ReturnType<typeof setTimeout>
  slowTimer?: ReturnType<typeof setTimeout>
  jobs = new Set<ReturnType<typeof setTimeout>>()
  oracleRecovery?: { startedAt: number; deadline: number; error: unknown }
  resumeAttempt?: () => void
  backgroundGeneration?: number
  lastBackground?: { identityKey: string; key: string }
  disposed = false
  openedAt?: number
  admission?: 'completed_reuse' | 'pending_reuse' | 'cold' | 'refresh'
  subscribe = (listener: () => void) => { this.listeners.add(listener); return () => { this.listeners.delete(listener) } }
  snapshot = () => this.state
  publish(update: Partial<PreparationState>) {
    this.state = { ...this.state, ...update }
    this.listeners.forEach(listener => { listener(); })
  }
  clearTimers() {
    clearTimeout(this.timer); clearTimeout(this.slowTimer)
  }
  invalidate() { this.oracleRecovery = undefined; this.resumeAttempt = undefined; this.generation++; this.abortController?.abort(); this.clearTimers() }
  reusable() {
    return performance.now() - this.state.startedAt < PREPARATION_REUSE_MS &&
      (this.state.status === 'pending' || this.state.status === 'ready')
  }
  configure(options: Options<T>) {
    this.disposed = false
    const old = this.options
    this.options = options
    const changed = old?.candidate?.key !== options.candidate?.key || old?.identityKey !== options.identityKey ||
      (old.mode === 'review' && options.mode !== 'review')
    const contextChanged = old?.contextKey !== options.contextKey
    if (!changed && old.mode === options.mode && !contextChanged) {
      if (this.state.status === 'ready') this.trackReady()
      return
    }
    if (!changed && contextChanged && old.mode === 'review' && options.mode === 'review') {
      // A review is a quote snapshot. Polling must not replace terms the user
      // is reading or restart preparation/recovery already in progress.
      return
    }
    if (options.mode === 'inactive' || !options.candidate) {
      this.invalidate()
      this.openedAt = undefined
      this.publish({ ...initialState, visible: this.state.visible })
      return
    }
    const opening = options.mode === 'review' && old?.mode !== 'review'
    if (opening) {
      this.openedAt = performance.now()
      this.admission = 'cold'
    }
    if (opening && this.state.visible && old?.mode === 'background' && options.prepareReview &&
      options.readOnlyKey !== undefined && options.readOnlyKey === old.readOnlyKey &&
      this.state.key === old.candidate?.key && this.state.identityKey === options.identityKey &&
      this.state.contextKey === options.contextKey && this.reusable()) {
      if (this.state.status === 'ready') {
        this.admission = 'completed_reuse'
        this.start('cold', this.state.result)
      } else {
        this.admission = 'pending_reuse'
        this.publish({ key: options.candidate.key })
      }
      return
    }
    if (changed || contextChanged) {
      this.invalidate()
      this.publish({ ...initialState, visible: this.state.visible, key: options.candidate.key, identityKey: options.identityKey, contextKey: options.contextKey })
    }
    if (options.mode === 'review') {
      if (!this.state.visible) return
      if (changed || contextChanged || opening) {
        if (!changed && !contextChanged && this.reusable()) {
          this.admission = this.state.status === 'ready' ? 'completed_reuse' : 'pending_reuse'
          if (this.state.status === 'ready') this.trackReady()
        } else {
          this.admission = 'cold'
          this.start('cold')
        }
      }
    } else {
      this.openedAt = undefined
      if (changed || contextChanged || old.mode !== 'background') this.scheduleBackground()
    }
  }
  scheduleBackground() {
    clearTimeout(this.timer)
    if (!this.state.visible || this.backgroundGeneration !== undefined || this.backgroundAlreadyStarted()) return
    this.timer = setTimeout(() => { this.start('background'); }, PREPARATION_IDLE_MS)
  }
  backgroundAlreadyStarted() {
    return this.options?.backgroundKey !== undefined && this.lastBackground?.key === this.options.backgroundKey &&
      this.lastBackground.identityKey === this.options.identityKey
  }
  trackReady() {
    if (!this.state.visible || this.options?.mode !== 'review' || this.options.reviewValid === false || this.openedAt === undefined) return
    captureAnalyticsEvent('perps review ready', {
      surface: 'perps', duration_ms: performance.now() - this.openedAt, reason_code: this.admission ?? 'cold',
    })
    this.openedAt = undefined
  }
  start(source: Source, existingPrepared?: PreparedPerpsOrderV3) {
    const options = this.options
    if (!options?.candidate || options.mode === 'inactive' || !this.state.visible || this.disposed) return
    if (source === 'background' && (options.mode !== 'background' || this.backgroundGeneration !== undefined || this.backgroundAlreadyStarted())) return
    const continuingRecovery = source === 'refresh' && this.state.recoveringOracle &&
      this.state.key === options.candidate.key && this.state.identityKey === options.identityKey
      ? this.oracleRecovery : undefined
    this.invalidate()
    this.oracleRecovery = continuingRecovery
    const abortController = new AbortController()
    this.abortController = abortController
    const candidate = options.candidate
    const generation = this.generation
    const startedAt = continuingRecovery ? continuingRecovery.deadline - PREPARATION_TIMEOUT_MS : performance.now()
    const previous = source === 'refresh' ? this.state.result : undefined
    if (source === 'background') {
      this.backgroundGeneration = generation
      this.lastBackground = options.backgroundKey === undefined ? undefined : { identityKey: options.identityKey, key: options.backgroundKey }
    }
    if (source === 'refresh') { this.openedAt = startedAt; this.admission = 'refresh' }
    this.publish({ key: options.candidate.key, identityKey: options.identityKey, contextKey: options.contextKey, status: 'pending', startedAt,
      result: previous, previous, error: undefined, supportReference: undefined, slow: false, recoveringOracle: continuingRecovery !== undefined, refreshing: source === 'refresh' })
    const current = () => !this.disposed && generation === this.generation
    let finished = false
    let recoveryStartedAt = continuingRecovery?.startedAt
    let lastRecoveryError = continuingRecovery?.error
    let inFlight = false
    let retryAt = 0
    let reusablePrepared = existingPrepared
    const trackRecovery = (reason: 'started' | 'succeeded' | 'exhausted' | 'failed') => {
      captureAnalyticsEvent('perps oracle recovery', {
        surface: 'perps', reason_code: reason, duration_ms: performance.now() - (recoveryStartedAt ?? performance.now()),
      })
    }
    const finish = (result?: PreparedPerpsOrderV3, error?: unknown) => {
      if (finished) return
      finished = true
      releaseBackground()
      clearTimeout(jobTimeout)
      this.jobs.delete(jobTimeout)
      const failure = current() && error ? reportTransactionFailure(error, undefined, {
        surface: 'perps', action: 'order_review', stage: getPreparationFailureProperties(error).stage,
      }) : undefined
      if (!this.disposed) captureAnalyticsEvent('perps order preparation finished', {
        surface: 'perps', duration_ms: performance.now() - startedAt, reason_code: source,
        error_category: !current() ? 'cancelled' : error ? 'preparation_failed' : 'none',
        ...(current() && error ? getPreparationFailureProperties(error) : {}),
        ...(failure ? { support_reference: failure.supportReference } : {}),
      })
      if (current()) {
        this.clearTimers()
        this.resumeAttempt = undefined
        this.oracleRecovery = undefined
        if (recoveryStartedAt !== undefined) trackRecovery(error
          ? error instanceof Error && error.message === ORACLE_RECOVERY_UNAVAILABLE ? 'exhausted' : 'failed'
          : 'succeeded')
        this.publish({ status: error ? 'error' : 'ready', result: result ?? previous, error, supportReference: failure?.supportReference, slow: false, recoveringOracle: false })
        if (!error) this.trackReady()
      }
    }
    const releaseBackground = () => {
      if (source !== 'background' || this.backgroundGeneration !== generation) return
      this.backgroundGeneration = undefined
      if (!this.disposed && this.options?.mode === 'background' && this.state.status === 'idle') this.scheduleBackground()
    }
    this.slowTimer = setTimeout(() => { if (current()) this.publish({ slow: true }) }, 3000)
    const jobTimeout = setTimeout(() => {
      abortController.abort()
      finish(undefined, recoveryStartedAt === undefined
        ? preparationFailure(new Error('Order checks took too long. Retry review.'), 'preparation_timeout')
        : new Error(ORACLE_RECOVERY_UNAVAILABLE, { cause: lastRecoveryError }))
    }, Math.max(0, startedAt + PREPARATION_TIMEOUT_MS - performance.now()))
    this.jobs.add(jobTimeout)
    const scheduleRecovery = () => {
      if (!current() || finished || inFlight || !this.state.visible || this.options?.mode !== 'review') return
      clearTimeout(this.timer)
      this.timer = setTimeout(() => { runAttempt() }, Math.max(0, retryAt - performance.now()))
    }
    const runAttempt = () => {
      if (!current() || finished || inFlight || !this.state.visible) return
      this.resumeAttempt = undefined
      inFlight = true
      const failed = (error: unknown) => {
        inFlight = false
        if (current() && !finished && this.options?.mode === 'review' && isPerpsOracleSyncError(error)) {
          lastRecoveryError = error
          if (recoveryStartedAt === undefined) { recoveryStartedAt = performance.now(); trackRecovery('started') }
          this.oracleRecovery = { startedAt: recoveryStartedAt, deadline: startedAt + PREPARATION_TIMEOUT_MS, error }
          this.publish({ recoveringOracle: true })
          retryAt = performance.now() + ORACLE_RECOVERY_RETRY_MS
          this.resumeAttempt = scheduleRecovery
          scheduleRecovery()
        } else finish(undefined, error)
      }
      try {
        const review = this.options?.mode === 'review' ? this.options.prepareReview : undefined
        const reused = reusablePrepared
        reusablePrepared = undefined
        const request = review
          ? review(candidate.input, abortController.signal, reused)
          : options.prepare(candidate.input, abortController.signal)
        void request.then(result => {
          inFlight = false
          if (!review && source === 'background' && current() && !finished &&
            this.options?.mode === 'review' && this.options.prepareReview) {
            // Keep the joined request's timeout and acquire gas only for the active review.
            releaseBackground()
            reusablePrepared = result
            this.resumeAttempt = runAttempt
            runAttempt()
          } else finish(result)
        }, failed)
      } catch (error) { failed(error) }
    }
    runAttempt()
  }

  retry = () => { this.admission = 'cold'; this.openedAt = performance.now(); this.start(this.state.result ? 'refresh' : 'cold') }
  setVisible = (visible: boolean) => {
    if (visible === this.state.visible) return
    this.publish({ visible })
    clearTimeout(this.timer)
    if (!visible) return
    if (this.options?.mode === 'review') {
      if (this.resumeAttempt) { this.resumeAttempt(); return }
      if (this.state.recoveringOracle) return
      // The reuse window governs admission. An admitted quote keeps its original timeout.
      const joinedReview = this.admission === 'pending_reuse' && this.options.prepareReview
      if (this.state.status === 'pending' && !joinedReview && !this.reusable()) this.start(this.state.result ? 'refresh' : 'cold')
      else if (this.state.status === 'idle') this.start('cold')
    } else if (this.options?.mode === 'background' && this.state.status === 'idle') this.scheduleBackground()
  }
  dispose = () => { this.disposed = true; this.invalidate(); this.jobs.forEach(clearTimeout); this.jobs.clear(); this.options = undefined; this.state = initialState; this.backgroundGeneration = undefined; this.lastBackground = undefined }
}

export function usePerpsOrderPreparation<T>(options: Options<T>) {
  const controller = useMemo(() => new PreparationController<T>(), [])
  const state = useSyncExternalStore(controller.subscribe, controller.snapshot, controller.snapshot)
  useEffect(() => { controller.configure(options) }, [controller, options])
  useEffect(() => {
    const onVisibility = () => { controller.setVisible(document.visibilityState !== 'hidden'); }
    onVisibility()
    document.addEventListener('visibilitychange', onVisibility)
    return () => { document.removeEventListener('visibilitychange', onVisibility); controller.dispose() }
  }, [controller])
  const matches = options.candidate?.key === state.key && options.identityKey === state.identityKey &&
    (options.mode === 'review' && controller.options?.mode === 'review' || options.contextKey === state.contextKey)
  const ready = options.mode !== 'inactive' && options.reviewValid !== false && matches && state.status === 'ready' && state.visible &&
    document.visibilityState !== 'hidden' &&
    (options.mode === 'review' && controller.options?.mode === 'review' || controller.reusable())
  return { ...state, ready, matches, retry: controller.retry }
}
