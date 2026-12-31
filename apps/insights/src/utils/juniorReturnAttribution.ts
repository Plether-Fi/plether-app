import { englishMessages, type Messages } from '../i18n/liquidity'
import type {
  JuniorReturnAttribution,
  JuniorReturnComponent,
  LiquidityAttributionResponse,
} from '../api/liquidity'
import { chartTextColumns } from './chartText'

export type JuniorReturnCategory = 'income' | 'trading' | 'deductions'

// Keep the full translation's word order. For compounds without a space,
// use the localized parts so we never break a word at an arbitrary glyph.
function chartLabel(label: string, compound: [string, string]) {
  let lines = compound
  let bestWidth = Infinity
  for (const { index } of label.matchAll(/ /g)) {
    const first = label.slice(0, index)
    const second = label.slice(index + 1)
    const width = Math.max(chartTextColumns(first), chartTextColumns(second))
    if (width < bestWidth) {
      lines = [first, second]
      bestWidth = width
    }
  }
  return { label, lines }
}

function getJuniorReturnComponents(i18n: Messages) {
  return [
  {
    id: 'netVpi',
    label: i18n.t('analytics.netVpi'),
    category: 'income',
    lines: [i18n.t('analytics.netVpi')],
    color: 'var(--color-chart-blue)',
    description: i18n.t('liquidity.vpiChargesCollectedMinusRebatesPaid'),
  },
  {
    id: 'liquidationFees',
    ...chartLabel(i18n.t('liquidity.liquidationFees'), [i18n.t('analytics.liquidation'), i18n.t('liquidity.fees')]),
    category: 'income',
    color: 'var(--color-positive)',
    description: i18n.t('liquidity.theJuniorPoolSPortionOf'),
  },
  {
    id: 'realizedCarry',
    label: i18n.t('liquidity.realizedCarry'),
    category: 'income',
    lines: [i18n.t('liquidity.realized'), i18n.t('liquidity.carry')],
    color: 'var(--color-chart-violet)',
    description: i18n.t('liquidity.carryActuallyCollectedByThePool'),
  },
  {
    id: 'oracleSpread',
    ...chartLabel(i18n.t('liquidity.oracleSpread'), [i18n.t('analytics.oracle'), i18n.t('liquidity.spread')]),
    category: 'income',
    color: 'var(--color-chart-gold)',
    description:
      i18n.t('liquidity.realizedOracleSpreadIncludingConfidenceAdjustments'),
  },
  {
    id: 'settledTraderPnl',
    label: i18n.t('liquidity.settledTraderPnl'),
    category: 'trading',
    lines: [i18n.t('liquidity.settledTrader'), i18n.t('liquidity.pnl')],
    color: 'var(--color-chart-accent)',
    description:
      i18n.t('liquidity.settledPnlFromThePoolS'),
  },
  {
    id: 'openPositionValuation',
    label: i18n.t('liquidity.openPositionValuation'),
    category: 'trading',
    lines: [i18n.t('liquidity.openPosition'), i18n.t('liquidity.valuation')],
    color: 'var(--color-chart-slate)',
    description:
      i18n.t('liquidity.effectOfChangesInOutstandingPositions'),
  },
  {
    id: 'seniorCoupon',
    ...chartLabel(i18n.t('liquidity.seniorCoupon'), [i18n.t('analytics.senior'), i18n.t('liquidity.coupon')]),
    category: 'deductions',
    color: 'var(--color-content-secondary)',
    description: i18n.t('liquidity.couponAllocatedToTheSeniorTranche'),
  },
  {
    id: 'maintenanceDilution',
    label: i18n.t('liquidity.maintenanceDilution'),
    category: 'deductions',
    lines: [i18n.t('liquidity.maintenance'), i18n.t('liquidity.dilution')],
    color: 'var(--color-brand-orange)',
    description:
      i18n.t('liquidity.reductionInExistingLpOwnershipFrom', { assetSymbol: i18n.assetSymbol }),
  },
] as const satisfies readonly {
  id: JuniorReturnComponent
  label: string
  category: JuniorReturnCategory
  lines: readonly string[]
  color: string
  description: string
}[]
}

export interface JuniorReturnPeriod {
  startTimestamp: number
  endTimestamp: number
  startDilutedSharePrice: string
  endDilutedSharePrice: string
}

export interface ReturnBar {
  id: string
  label: string
  category?: JuniorReturnCategory
  lines: readonly string[]
  color: string
  description: string
  contributionPp: number
  amountUsdg: string | null
  start: number
  end: number
}

export interface JuniorReturnBreakdownResult {
  startTimestamp: number
  endTimestamp: number
  startDilutedSharePrice: string
  endDilutedSharePrice: string
  returnPp: number
  elapsedSeconds: number
  apyPercent: number | null
  grossPreDeductionPp: number | null
  grossPreDeductionUsdg: string | null
  totalDeductionsPp: number | null
  totalDeductionsUsdg: string | null
  netReturnUsdg: string | null
  sourceCommit: string | null
  sourceBlockCount: number | null
  bars: ReturnBar[] | null
  residualPp: number | null
  notes: string[]
  reason: string | null
}

const unsignedInteger = (value: unknown): value is string =>
  typeof value === 'string' && /^\d{1,78}$/.test(value)
const signedInteger = (value: unknown): value is string =>
  typeof value === 'string' && /^-?\d{1,78}$/.test(value)
const isRecord = (value: unknown): value is Record<string, unknown> =>
  typeof value === 'object' && value !== null && !Array.isArray(value)

function validAttribution(
  expected: ReturnType<typeof getJuniorReturnComponents>,
  value: unknown,
): value is JuniorReturnAttribution {
  if (
    !isRecord(value) ||
    value.method !== 'diluted-share-price-v1' ||
    !signedInteger(value.netReturnUsdg) ||
    !unsignedInteger(value.startDilutedSharePrice) ||
    !unsignedInteger(value.endDilutedSharePrice) ||
    !Number.isSafeInteger(value.startTimestamp) ||
    !Number.isSafeInteger(value.endTimestamp) ||
    !isRecord(value.components) ||
    (value.notes !== undefined &&
      (!Array.isArray(value.notes) ||
        value.notes.length > 16 ||
        value.notes.some((note: unknown) => typeof note !== 'string' || note.length > 2000)))
  ) {
    return false
  }
  const components = value.components
  return (
    Object.keys(components).length === expected.length &&
    expected.every(({ id }) => {
      const item = components[id]
      return (
        isRecord(item) &&
        typeof item.contributionPp === 'number' &&
        Number.isFinite(item.contributionPp) &&
        signedInteger(item.amountUsdg) &&
        ((id !== 'seniorCoupon' && id !== 'maintenanceDilution') ||
          (item.contributionPp <= 0 && BigInt(item.amountUsdg) <= 0n))
      )
    })
  )
}

const RECONCILIATION_TOLERANCE_PP = 1e-10

export function juniorReturnPeriod(
  history?: LiquidityAttributionResponse,
): JuniorReturnPeriod | undefined {
  if (!history?.coverage.complete) return undefined
  const points = history.junior.points
  const first = points.at(0)
  const last = points.at(-1)
  if (
    !first ||
    !last ||
    points.length < 2 ||
    first.timestamp !== history.coverage.start ||
    last.timestamp !== history.coverage.end ||
    !first.markFresh ||
    !last.markFresh ||
    points.some(
      (point, index) =>
        !Number.isSafeInteger(point.timestamp) ||
        typeof point.markFresh !== 'boolean' ||
        !unsignedInteger(point.totalSupply) ||
        BigInt(point.totalSupply) <= 0n ||
        !unsignedInteger(point.sharePrice) ||
        (index > 0 &&
          (point.timestamp <= points[index - 1].timestamp ||
            point.timestamp - points[index - 1].timestamp > 5400)),
    )
  ) {
    return undefined
  }
  return {
    startTimestamp: first.timestamp,
    endTimestamp: last.timestamp,
    startDilutedSharePrice: first.sharePrice,
    endDilutedSharePrice: last.sharePrice,
  }
}

export function buildJuniorReturnBreakdown(
  period?: JuniorReturnPeriod,
  attribution?: unknown, i18n = englishMessages
): JuniorReturnBreakdownResult | null {
  if (
    !period ||
    !unsignedInteger(period.startDilutedSharePrice) ||
    !unsignedInteger(period.endDilutedSharePrice) ||
    !Number.isSafeInteger(period.startTimestamp) ||
    period.startTimestamp < 0 ||
    !Number.isSafeInteger(period.endTimestamp) ||
    period.endTimestamp <= period.startTimestamp
  ) {
    return null
  }
  const startPrice = BigInt(period.startDilutedSharePrice)
  const endPrice = BigInt(period.endDilutedSharePrice)
  if (startPrice <= 0n) return null

  const periodReturn = Number(endPrice - startPrice) / Number(startPrice)
  const returnPp = periodReturn * 100
  const elapsedSeconds = period.endTimestamp - period.startTimestamp
  const annualized =
    endPrice === 0n
      ? -100
      : Math.expm1(Math.log1p(periodReturn) * ((365 * 86400) / elapsedSeconds)) * 100
  const summary = {
    ...period,
    returnPp,
    elapsedSeconds,
    apyPercent: Number.isFinite(annualized) ? annualized : null,
  }
  const unavailable = (reason: string): JuniorReturnBreakdownResult => ({
    ...summary,
    grossPreDeductionPp: null,
    grossPreDeductionUsdg: null,
    totalDeductionsPp: null,
    totalDeductionsUsdg: null,
    netReturnUsdg: null,
    sourceCommit: null,
    sourceBlockCount: null,
    bars: null,
    residualPp: null,
    notes: [],
    reason,
  })
  if (!attribution) {
    return unavailable(
      i18n.t('liquidity.componentAttributionIsNotAvailableFor'),
    )
  }
  const components = getJuniorReturnComponents(i18n)
  if (!validAttribution(components, attribution)) {
    return unavailable(
      i18n.t('liquidity.attributionIsIncompleteOrInvalidNo'),
    )
  }
  if (
    attribution.startTimestamp !== period.startTimestamp ||
    attribution.endTimestamp !== period.endTimestamp ||
    attribution.startDilutedSharePrice !== period.startDilutedSharePrice ||
    attribution.endDilutedSharePrice !== period.endDilutedSharePrice
  ) {
    return unavailable(
      i18n.t('liquidity.attributionDoesNotMatchTheSelected'),
    )
  }

  let running = 0
  const bars: ReturnBar[] = components.map((component) => {
    const item = attribution.components[component.id]
    const start = running
    running += item.contributionPp
    return { ...component, ...item, start, end: running }
  })
  if (!Number.isFinite(running)) {
    return unavailable(i18n.t('liquidity.attributionIsOutsideTheSupportedNumeric'))
  }

  const residualPp = returnPp - running
  const residualUsdg =
    BigInt(attribution.netReturnUsdg) -
    components.reduce(
      (sum, { id }) => sum + BigInt(attribution.components[id].amountUsdg),
      0n,
    )
  const hasResidual = Math.abs(residualPp) > RECONCILIATION_TOLERANCE_PP || residualUsdg !== 0n
  if (hasResidual) {
    bars.push({
      id: 'unexplained',
      label: i18n.t('liquidity.unexplainedDifference'),
      lines: [i18n.t('liquidity.unexplained'), i18n.t('liquidity.difference')],
      color: 'var(--color-chart-gold)',
      description:
        i18n.t('liquidity.unexplainedDifferenceBetweenTheSuppliedAttribution'),
      contributionPp: residualPp,
      amountUsdg: residualUsdg.toString(),
      start: running,
      end: returnPp,
    })
  }
  bars.push({
    id: 'total',
    label: i18n.t('liquidity.netJuniorReturn'),
    lines: [i18n.t('liquidity.netJunior'), i18n.t('liquidity.return')],
    color: 'var(--color-content-primary)',
    description:
      i18n.t('liquidity.endingDilutedSharePriceDividedBy'),
    contributionPp: returnPp,
    amountUsdg: attribution.netReturnUsdg,
    start: 0,
    end: returnPp,
  })
  let grossPreDeductionPp = 0
  let grossPreDeductionUsdg = 0n
  let totalDeductionsPp = 0
  let totalDeductionsUsdg = 0n
  for (const component of components) {
    const item = attribution.components[component.id]
    if (component.category === 'deductions') {
      totalDeductionsPp += item.contributionPp
      totalDeductionsUsdg += BigInt(item.amountUsdg)
    } else {
      grossPreDeductionPp += item.contributionPp
      grossPreDeductionUsdg += BigInt(item.amountUsdg)
    }
  }

  return {
    ...summary,
    grossPreDeductionPp,
    grossPreDeductionUsdg: grossPreDeductionUsdg.toString(),
    totalDeductionsPp,
    totalDeductionsUsdg: totalDeductionsUsdg.toString(),
    netReturnUsdg: attribution.netReturnUsdg,
    sourceCommit: typeof attribution.sourceCommit === 'string' ? attribution.sourceCommit : null,
    sourceBlockCount:
      typeof attribution.sourceBlockCount === 'number' &&
      Number.isFinite(attribution.sourceBlockCount)
        ? attribution.sourceBlockCount
        : null,
    bars,
    residualPp: hasResidual ? residualPp : null,
    notes: attribution.notes ?? [],
    reason: null,
  }
}
