import type { PositionBasketSnapshot, PositionDetailResponse, PositionStepEvent } from '../api/positions'
import { deriveTradeBreakdown } from './tradeBreakdown'

export const currencies = ['EUR', 'JPY', 'GBP', 'CAD', 'SEK', 'CHF'] as const
const divisor = 10n ** 20n // 18 size decimals + 8 price decimals → 6 USDG decimals
const unsigned = (s?: string | null): s is string => typeof s === 'string' && /^\d+$/.test(s)
const signed = (s?: string | null): s is string => typeof s === 'string' && /^-?\d+$/.test(s)

function readBasket(oracle?: PositionBasketSnapshot | null) {
  if (!oracle || !Number.isSafeInteger(oracle.timestamp) || oracle.timestamp <= 0 ||
      !unsigned(oracle.basketPrice) || BigInt(oracle.basketPrice) >= 200_000_000n ||
      Object.keys(oracle.contributions).length !== currencies.length) return null
  const amounts: bigint[] = []
  for (const code of currencies) {
    const raw = oracle.contributions[code + '/USD']
    if (!unsigned(raw) || BigInt(raw) === 0n) return null
    amounts.push(BigInt(raw))
  }
  return amounts.reduce((sum, amount) => sum + amount, 0n) === BigInt(oracle.basketPrice) ? amounts : null
}

export interface AttributionFrame {
  timestamp: number
  action: string
  oracle: PositionBasketSnapshot
  amounts: bigint[]
  fx: bigint
  fillImpact: bigint
  costs: { label: string; value: bigint }[] | null
  settlementPending: boolean
  net: bigint | null
}

export interface PositionAttribution {
  frames: AttributionFrame[]
  warning: string | null
}

export function positionAttribution(data: PositionDetailResponse): PositionAttribution {
  const { attribution, position } = data
  const frames: AttributionFrame[] = []
  const stop = (warning: string) => ({ frames, warning })
  const events = data.events.filter(e => e.activityType !== 'Add margin')
  if (!attribution || position.side === 'unknown' || events[0]?.action !== 'Open' ||
      data.network.settlementAssetSymbol !== 'USDG') {
    return stop('A complete opening fill and six currency prices are required for this breakdown.')
  }

  // PLXY = cap − raw basket. A falling raw contribution benefits a long.
  const direction = position.side === 'long' ? -1n : 1n
  const numerators = currencies.map(() => 0n)
  let previous: bigint[] | null = null
  let size = 0n
  let impact = 0n
  let entryCost = 0n
  let realized = 0n
  let settled = 0n
  let fees = 0n
  let vpi = 0n
  let carry = 0n
  let rewards = 0n
  let spread = 0n
  let waivers = 0n
  let receiptsComplete = true
  let settlementPending = false

  function accountForFill(event: PositionStepEvent) {
    const execution = attribution?.fills[event.id]?.execution
    const receipt = execution?.receipt
    const breakdown = deriveTradeBreakdown(execution, event.activityType)
    if (!breakdown || !receipt || execution.orderId !== event.orderId ||
        receipt.postPositionSize !== event.resultingSize || !unsigned(receipt.commitmentCarryAssets) ||
        !unsigned(event.resultingEntryCostAssets) || BigInt(receipt.commitmentCarryAssets) > BigInt(receipt.carryAssets)) {
      receiptsComplete = false
      return
    }
    // Supplemental logs explain waivers. The finalized order receipt itself
    // already proves the balance change, even while those logs are pending.
    settlementPending ||= breakdown.evidencePending
    entryCost = BigInt(event.resultingEntryCostAssets)
    realized += BigInt(receipt.realizedPnlAssets)
    // The pre-settlement snapshot already reflects commitment carry. The
    // assessment includes it, so restore that debit only on the balance side.
    settled += breakdown.actual - BigInt(receipt.commitmentCarryAssets)
    fees -= breakdown.fee
    vpi -= breakdown.vpi
    carry -= BigInt(receipt.carryAssets)
    rewards -= BigInt(receipt.executionBountyAssets)
    spread -= BigInt(receipt.frozenSpreadAssets)
    waivers += breakdown.adjustment - breakdown.unexplained
  }

  function record(oracle: PositionBasketSnapshot, event?: PositionStepEvent, current = false) {
    const next = readBasket(oracle)
    if (!next) return false
    const raw = BigInt(oracle.basketPrice)
    // Use the exposure *before* each change. Retain all precision across
    // samples so the final result does not depend on sampling frequency.
    if (previous) {
      for (let i = 0; i < next.length; i++) {
        numerators[i] += direction * size * (next[i] - previous[i])
      }
    }
    previous = next
    if (event) {
      if (!unsigned(event.price) || BigInt(event.price) === 0n) return false
      const delta = BigInt(event.sizeDelta)
      impact += direction * delta * (raw - BigInt(event.price))
      size += delta
      accountForFill(event)
    }
    const amounts = numerators.map(value => value / divisor)
    const fx = amounts.reduce((sum, value) => sum + value, 0n)
    const fillImpact = impact / divisor
    const unrealized = current
      ? BigInt(position.unrealizedPnlAssets)
      : direction * (size * raw / divisor - entryCost)
    const settlementDifference = settled - realized - fees - vpi - carry - rewards - spread - waivers
    const costs = [
      { label: 'Price difference / rounding', value: realized + unrealized - fx - fillImpact },
      { label: 'Execution fees', value: fees },
      { label: vpi > 0n ? 'VPI rebate' : 'VPI charge', value: vpi },
      { label: 'Carry', value: carry },
      { label: 'Execution rewards', value: rewards },
      { label: 'Frozen spread', value: spread },
      { label: 'Settlement waivers', value: waivers },
      { label: 'Unexplained settlement change', value: settlementDifference },
    ]
    frames.push({
      timestamp: event?.timestamp ?? oracle.timestamp,
      action: event?.action ?? (current ? 'Latest mark' : 'Market snapshot'),
      oracle, amounts, fx, fillImpact,
      costs: receiptsComplete ? costs.filter(line => line.value !== 0n) : null,
      settlementPending: settlementPending && settlementDifference !== 0n,
      net: receiptsComplete ? settled + unrealized : null,
    })
    return true
  }

  const { samples } = attribution
  let sampleIndex = 0
  const orders = new Set<string>()
  for (let i = 0; i < events.length; i++) {
    const event = events[i]
    const oracle = attribution.fills[event.id]?.oracle
    if (event.activityType === 'Liquidated') {
      return stop('Replay ends before liquidation. The liquidation has no verified six-currency fill.')
    }
    if (!oracle || !event.orderId || orders.has(event.orderId) || !signed(event.sizeDelta) ||
        !unsigned(event.resultingSize) || size + BigInt(event.sizeDelta) !== BigInt(event.resultingSize) ||
        !(event.activityType === 'Open' ? BigInt(event.sizeDelta) > 0n : event.activityType === 'Close' && BigInt(event.sizeDelta) < 0n) ||
        !record(oracle, event)) {
      return stop('A fill is missing a verified order or basket. Attribution stops before that fill.')
    }
    orders.add(event.orderId)
    const next = events.at(i + 1)
    const end = next?.timestamp ?? (size > 0n ? attribution.mark?.timestamp ?? Number.POSITIVE_INFINITY : event.timestamp)
    const nextOracleTime = next && attribution.fills[next.id]?.oracle.timestamp
    while (sampleIndex < samples.length && samples[sampleIndex].timestamp < end) {
      const sample = samples[sampleIndex++]
      if (sample.timestamp > event.timestamp && sample.timestamp > oracle.timestamp &&
          (!nextOracleTime || sample.timestamp < nextOracleTime)) record(sample)
    }
  }
  if (size.toString() !== position.currentSize || (position.status === 'open') !== (size > 0n) ||
      position.fillCount !== events.length) return stop('Indexed fills do not match the position size. Replay covers indexed fills only.')
  if (position.status === 'open') {
    const mark = attribution.mark
    if (!mark || mark.timestamp < events[events.length - 1].timestamp ||
        mark.basketPrice !== data.currentMarkPrice || mark.timestamp * 1000 !== Date.parse(data.markObservedAt ?? '') ||
        !signed(position.unrealizedPnlAssets) || !record(mark, undefined, true)) {
      return stop('No matching six-currency snapshot for the current mark. Replay ends at the last verified point.')
    }
  }
  if (frames.at(-1)?.net != null && realized.toString() !== position.realizedPnlAssets) {
    return stop('Realized price P&L differs from the indexed position. This breakdown uses the order receipts.')
  }
  return { frames, warning: null }
}
