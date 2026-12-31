import { type Messages, useMessages } from '../i18n/execution'
import { useMemo, useState } from 'react'
import { Link } from 'react-router-dom'
import { InsightsApiError } from '../api/client'
import { type FadDangerStatus, type FadPositionRiskRecord, type MarketFadRiskResponse } from '../api/positions'
import { StatusPill, type StatusTone } from './StatusPill'
import { TraderIdentity } from './TraderIdentity'
import { EmptyState, ErrorState, LoadingState, Panel } from './ui'
import { SlidingGroup } from './SlidingGroup'

type DangerFilter = 'endangered' | 'would_liquidate' | 'critical' | 'at_risk' | 'all'

export interface FadLiquidationWatchlistSectionProps {
  data: MarketFadRiskResponse | undefined
  isLoading: boolean
  isError: boolean
  error?: Error | null
  onRetry?: () => void
}

function dangerPillMeta(i18n: Messages, status: FadDangerStatus): { tone: StatusTone; label: string } {
  switch (status) {
    case 'liquidatable_now':
      return { tone: 'blocked', label: i18n.t('analytics.liquidatableNow') }
    case 'would_liquidate_at_fad':
      return { tone: 'blocked', label: i18n.t('execution.wouldLiquidate') }
    case 'critical':
      return { tone: 'degraded', label: i18n.t('execution.critical05') }
    case 'at_risk':
      return { tone: 'degraded', label: i18n.t('execution.atRisk15') }
    case 'safe':
      return { tone: 'live', label: i18n.t('analytics.risk.safe') }
  }
}

function parseAssetsNum(raw: string | null | undefined): number {
  if (!raw || !/^-?\d+$/.test(raw)) return 0
  const n = Number(raw)
  return Number.isFinite(n) ? n : 0
}

function formatBpsPct(i18n: Messages, bps: number): string {
  return i18n.fmt.percent(bps / 100, 2)
}

function matchesFilter(pos: FadPositionRiskRecord, filter: DangerFilter): boolean {
  switch (filter) {
    case 'endangered':
      return pos.dangerStatus !== 'safe'
    case 'would_liquidate':
      return (
        pos.dangerStatus === 'liquidatable_now' || pos.dangerStatus === 'would_liquidate_at_fad'
      )
    case 'critical':
      return pos.dangerStatus === 'critical'
    case 'at_risk':
      return pos.dangerStatus === 'at_risk'
    case 'all':
      return true
  }
}

export function FadLiquidationWatchlistSection({
  data,
  isLoading,
  isError,
  error,
  onRetry,
}: FadLiquidationWatchlistSectionProps) {
  const i18n = useMessages()
  const [filter, setFilter] = useState<DangerFilter>('endangered')
  const [search, setSearch] = useState('')

  const awaitingDeploy = error instanceof InsightsApiError && error.status === 404

  const filteredPositions = useMemo(() => {
    const positions = data?.positions ?? []
    const needle = search.trim().toLowerCase()
    return positions.filter((pos) => {
      if (!matchesFilter(pos, filter)) return false
      if (!needle) return true
      return (
        pos.account.toLowerCase().includes(needle) ||
        (pos.discordUsername?.toLowerCase().includes(needle) ?? false)
      )
    })
  }, [data?.positions, filter, search])

  if (awaitingDeploy || (!isLoading && !isError && !data)) {
    return null
  }

  const cal = data?.calendar
  const thresholds = data?.thresholds
  const summary = data?.summary

  const immediateCount =
    (summary?.liquidatableNowCount ?? 0) + (summary?.wouldLiquidateCount ?? 0)
  const immediateLongNum = parseAssetsNum(summary?.immediateLiquidationLongNotionalAssets)
  const immediateShortNum = parseAssetsNum(summary?.immediateLiquidationShortNotionalAssets)
  const immediateTotalNum = immediateLongNum + immediateShortNum

  const endangeredLongNum = parseAssetsNum(summary?.endangeredLongNotionalAssets)
  const endangeredShortNum = parseAssetsNum(summary?.endangeredShortNotionalAssets)
  const skewLongNum = immediateTotalNum > 0 ? immediateLongNum : endangeredLongNum
  const skewShortNum = immediateTotalNum > 0 ? immediateShortNum : endangeredShortNum
  const skewTotalNum = skewLongNum + skewShortNum
  const skewLongPct = skewTotalNum > 0 ? (skewLongNum / skewTotalNum) * 100 : 50
  const skewShortPct = skewTotalNum > 0 ? (skewShortNum / skewTotalNum) * 100 : 50

  const countdownLabel = cal
    ? cal.fadWindow
      ? cal.currentFadEndsAtUtc
        ? i18n.t('execution.fadActiveEnds', {
            currentFadEndsAtUtc: i18n.fmt.formatUtc(cal.currentFadEndsAtUtc),
          })
        : i18n.t('execution.fadWindowActive')
      : cal.secondsUntilNextFad != null
        ? i18n.t('analytics.nextFadIn', {
            secondsUntilNextFad: i18n.fmt.formatDurationCompact(cal.secondsUntilNextFad),
          })
        : i18n.t('execution.schedulePending')
    : i18n.t('execution.loadingSchedule')

  const filterTabs: { id: DangerFilter; label: string; count: number }[] = [
    { id: 'endangered', label: i18n.t('execution.endangered'), count: summary?.endangeredCount ?? 0 },
    { id: 'would_liquidate', label: i18n.t('execution.wouldLiquidate'), count: immediateCount },
    { id: 'critical', label: i18n.t('execution.critical05'), count: summary?.criticalCount ?? 0 },
    { id: 'at_risk', label: i18n.t('execution.atRisk15'), count: summary?.atRiskCount ?? 0 },
    { id: 'all', label: i18n.t('execution.allOpen'), count: summary?.totalOpenPositions ?? 0 },
  ]

  return (
    <section id="fad-watchlist" aria-labelledby="fad-watchlist-title" className="space-y-4">
      <div className="flex flex-wrap items-baseline justify-between gap-3">
        <div>
          <h2 id="fad-watchlist-title" className="text-xl font-semibold">
            {i18n.t('execution.nextFadLiquidationDangerWatchlist')}
          </h2>
          <p className="mt-1 text-xs text-content-tertiary">
            {i18n.t('execution.liveOnChainPositionStressTest', {
              state: thresholds
                ? i18n.t('execution.maxEffLev', {
                    maintenanceMarginBps: formatBpsPct(i18n, thresholds.maintenanceMarginBps),
                    fadMarginBps: formatBpsPct(i18n, thresholds.fadMarginBps),
                    maxFadLeverageX100: i18n.fmt.formatLeverageX100(thresholds.maxFadLeverageX100),
                  })
                : '',
            })}
          </p>
        </div>
        {cal ? (
          <div className="flex flex-wrap items-center gap-2">
            <StatusPill
              tone={cal.oracleFrozen ? 'blocked' : cal.fadWindow ? 'degraded' : 'live'}
              label={countdownLabel}
            />
            {thresholds ? (
              <span className="border border-brand-peach/35 bg-brand-peach/10 px-2.5 py-0.5 font-mono text-xs font-semibold text-brand-peach">
                {i18n.t('execution.maxLev', {
                  maintenanceMarginBps: formatBpsPct(i18n, thresholds.maintenanceMarginBps),
                  fadMarginBps: formatBpsPct(i18n, thresholds.fadMarginBps),
                  maxFadLeverageX100: i18n.fmt.formatLeverageX100(thresholds.maxFadLeverageX100),
                })}
              </span>
            ) : null}
            <Link
              to="/oracle#fx-calendar"
              className="font-mono text-xs font-semibold text-brand-peach hover:underline"
            >
              {i18n.t('execution.fxFreezeCalendar')}
            </Link>
          </div>
        ) : null}
      </div>

      {isLoading ? (
        <Panel>
          <LoadingState rows={4} />
        </Panel>
      ) : isError || !data || !cal || !thresholds || !summary ? (
        <ErrorState
          title={i18n.t('execution.fadLiquidationWatchlistUnavailable')}
          message={i18n.error(error, i18n.t('execution.couldNotEvaluateOpenPositionsAgainst'))}
          onRetry={onRetry}
        />
      ) : data.positions.length === 0 ? (
        <Panel className="space-y-2 p-5">
          <h3 className="text-base font-semibold">{i18n.t('execution.noPositionsAssessedForFad')}</h3>
          <p className="text-sm text-content-secondary">{i18n.t('execution.theLatestFadScanReturnedNo')}</p>
          <div className="flex flex-wrap gap-x-4 gap-y-1 font-mono text-xs tabular-nums text-content-tertiary">
            <span>
              {i18n.t('execution.accountsScanned', { accountsScanned: i18n.fmt.number(data.accountsScanned) })}
            </span>
            {cal.nextFadStartsAtUtc ? (
              <span>
                {i18n.t('execution.nextFad', {
                  nextFadStartsAtUtc: i18n.fmt.formatUtc(cal.nextFadStartsAtUtc),
                })}
              </span>
            ) : null}
            {cal.nextFreezeStartsAtUtc ? (
              <span>
                {i18n.t('execution.freeze', {
                  nextFreezeStartsAtUtc: i18n.fmt.formatUtc(cal.nextFreezeStartsAtUtc),
                })}
              </span>
            ) : null}
          </div>
        </Panel>
      ) : (
        <Panel className="overflow-hidden">
          {/* Asymmetric 12-Col Risk Strip (No Nested Card Boxes) */}
          <div className="grid gap-5 border-b border-brand-border/20 p-5 lg:grid-cols-12 lg:items-center">
            {/* Left Hero: Immediate FAD Liquidation Exposure */}
            <div className="space-y-3 lg:col-span-6 lg:border-r lg:border-brand-border/20 lg:pr-6">
              <div className="flex flex-wrap items-center justify-between gap-2">
                <p className="text-xs font-semibold uppercase tracking-kicker text-brand-detail">
                  {i18n.t('analytics.wouldLiquidateAtFad')}
                </p>
                <span className="font-mono text-xs tabular-nums text-content-tertiary">
                  {i18n.t('execution.markCarryApr', {
                    markPrice: i18n.fmt.formatPrice(data.markPrice),
                    baseCarryBps: formatBpsPct(i18n, thresholds.baseCarryBps),
                  })}
                </span>
              </div>
              <div className="flex flex-wrap items-baseline gap-x-3 gap-y-1">
                <span
                  className={`font-mono text-3xl font-bold tracking-tight tabular-nums sm:text-4xl ${
                    immediateCount > 0 ? 'text-brand-orange' : 'text-positive'
                  }`}
                >
                  {i18n.t('execution.immediateRiskCount', { immediateCount })}
                </span>
                <span className="font-mono text-sm font-semibold tabular-nums text-content-secondary">
                  {i18n.t('execution.immediateliquidationnotionalassetsNotionalState', {
                    immediateLiquidationNotionalAssets: i18n.fmt.formatCompactAssets(
                      summary.immediateLiquidationNotionalAssets,
                    ),
                    state:
                      summary.liquidatableNowCount > 0
                        ? i18n.t('execution.liquidatablenowcountNow', {
                            liquidatableNowCount: i18n.fmt.number(summary.liquidatableNowCount),
                          })
                        : '',
                  })}
                </span>
              </div>
              <div className="flex flex-wrap items-center gap-x-4 gap-y-1 border-t border-brand-border/15 pt-2.5 font-mono text-xs tabular-nums text-content-tertiary">
                <span>
                  <strong className={summary.endangeredCount > 0 ? 'text-brand-yellow' : 'text-positive'}>
                    {i18n.fmt.number(summary.endangeredCount)} / {i18n.fmt.number(summary.totalOpenPositions)}
                  </strong>
                  {i18n.t('execution.openEndangered15Buf')}
                </span>
                <span>
                  <strong className="text-content-primary">
                    {i18n.fmt.formatCompactAssets(summary.totalEndangeredNotionalAssets)}
                  </strong>
                  {i18n.t('execution.totalEndangeredOi')}
                </span>
              </div>
            </div>

            {/* Right Column: Cascade Skew Bar + Hairline-Divided Key Figures */}
            <div className="space-y-4 lg:col-span-6">
              <div className="space-y-1.5">
                <div className="flex flex-wrap items-baseline justify-between gap-2 font-mono text-xs">
                  <span className="text-content-tertiary">
                    {i18n.t('execution.cascadeSkew', {
                      state:
                        immediateTotalNum > 0
                          ? i18n.t('execution.immediateLiqs')
                          : i18n.t('execution.endangeredOi'),
                    })}
                  </span>
                  {skewTotalNum > 0 ? (
                    <span className="tabular-nums">
                      <strong className="text-positive">
                        {i18n.t('execution.lSkewlongnum', {
                          skewLongNum: i18n.fmt.formatCompactAssets(String(Math.round(skewLongNum))),
                        })}
                      </strong>
                      <span className="mx-1.5 text-content-tertiary">·</span>
                      <strong className="text-brand-orange">
                        {i18n.t('execution.sSkewshortnum', {
                          skewShortNum: i18n.fmt.formatCompactAssets(String(Math.round(skewShortNum))),
                        })}
                      </strong>
                    </span>
                  ) : (
                    <span className="text-positive">{i18n.t('execution.zeroCascadeExposure')}</span>
                  )}
                </div>
                <div className="flex h-2 w-full overflow-hidden border border-brand-border/20 bg-app-bg">
                  {skewTotalNum > 0 ? (
                    <>
                      {skewLongPct > 0 ? (
                        <div
                          className="h-full bg-positive/80"
                          style={{ width: `${skewLongPct.toFixed(1)}%` }}
                        />
                      ) : null}
                      {skewShortPct > 0 ? (
                        <div
                          className="h-full bg-brand-orange/80"
                          style={{ width: `${skewShortPct.toFixed(1)}%` }}
                        />
                      ) : null}
                    </>
                  ) : (
                    <div className="h-full w-full bg-positive/25" />
                  )}
                </div>
              </div>

              <dl className="divide-y divide-brand-border/15 border-t border-brand-border/15 font-mono text-xs">
                <div className="flex flex-wrap items-baseline justify-between gap-2 py-2">
                  <dt className="text-content-tertiary">{i18n.t('execution.totalMarginTopUpNeeded')}</dt>
                  <dd className="font-semibold tabular-nums text-brand-peach">
                    {i18n.fmt.formatCompactAssets(summary.totalMarginTopUpNeededAssets)}
                  </dd>
                </div>
                <div className="flex flex-wrap items-baseline justify-between gap-2 pt-2">
                  <dt className="text-content-tertiary">{i18n.t('execution.nextFadStartFreeze')}</dt>
                  <dd className="tabular-nums text-content-primary">
                    {cal.nextFadStartsAtUtc ? i18n.fmt.formatUtc(cal.nextFadStartsAtUtc) : '—'}
                    {cal.nextFreezeStartsAtUtc
                      ? i18n.t('execution.freezeNextfreezestartsatutc', {
                          nextFreezeStartsAtUtc: i18n.fmt.formatUtc(cal.nextFreezeStartsAtUtc),
                        })
                      : ''}
                  </dd>
                </div>
              </dl>
            </div>
          </div>

          {/* Filter Tabs & Search Bar */}
          <div className="flex flex-wrap items-center justify-between gap-3 border-b border-brand-border/20 bg-app-bg/40 px-5 py-3">
            <SlidingGroup
              indicatorClassName="border border-brand-peach/60 bg-brand-peach/15"
              className="flex flex-wrap items-center gap-1.5"
              role="tablist"
              aria-label={i18n.t('execution.filterFadWatchlist')}
            >
              {filterTabs.map((tab) => {
                const active = filter === tab.id
                return (
                  <button
                    key={tab.id}
                    type="button"
                    role="tab"
                    aria-selected={active}
                    onClick={() => {
                      setFilter(tab.id)
                    }}
                    className={`border px-2.5 py-1 font-mono text-xs transition-colors ${
                      active
                        ? 'border-transparent font-semibold text-brand-peach'
                        : 'border-brand-border/25 text-content-secondary hover:border-brand-border/50 hover:text-content-primary'
                    }`}
                  >
                    {tab.label} ({i18n.fmt.number(tab.count)})
                  </button>
                )
              })}
            </SlidingGroup>

            <div className="flex items-center gap-2">
              <input
                type="search"
                value={search}
                onChange={(e) => {
                  setSearch(e.target.value)
                }}
                placeholder={i18n.t('analytics.filterWalletOrHandle')}
                aria-label={i18n.t('execution.filterFadWatchlistByWalletOr')}
                className="w-56 border border-brand-border/30 bg-app-bg px-2.5 py-1 font-mono text-xs text-content-primary placeholder:text-content-tertiary focus:border-brand-peach focus:outline-none max-lg:min-h-touch"
              />
            </div>
          </div>

          {/* Watchlist Table */}
          {filteredPositions.length === 0 ? (
            <div className="p-6">
              <EmptyState
                title={
                  filter === 'endangered' && !search.trim()
                    ? i18n.t('execution.allOpenPositionsClearTheFad')
                    : i18n.t('analytics.noMatchingPositionsForCurrentFilter')
                }
                message={
                  filter === 'endangered' && !search.trim()
                    ? i18n.t('execution.allPositionsAtRisk', {
                        totalOpenPositions: summary.totalOpenPositions,
                        fadMarginBps: formatBpsPct(i18n, thresholds.fadMarginBps),
                      })
                    : i18n.t('execution.trySwitchingToAllOpenOr')
                }
              />
            </div>
          ) : (
            <div className="overflow-x-auto">
              <table className="w-full min-w-4xl text-left text-sm">
                <caption className="sr-only">{i18n.t('execution.openPerpetualPositionsRankedByFad')}</caption>
                <thead className="border-b border-brand-border/25 bg-app-bg/50 text-xs font-medium text-content-secondary">
                  <tr>
                    <th scope="col" className="whitespace-nowrap py-3 pl-5 pr-3">
                      {i18n.t('analytics.trader')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-3 py-3">
                      {i18n.t('execution.sideNotional')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                      {i18n.t('execution.effLev')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                      {i18n.t('execution.equityAtFadReq')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                      {i18n.t('execution.fadLiqBuffer')}
                    </th>
                    <th scope="col" className="whitespace-nowrap px-3 py-3 text-right">
                      {i18n.t('execution.requiredAction')}
                    </th>
                    <th scope="col" className="whitespace-nowrap py-3 pl-3 pr-5 text-right">
                      {i18n.t('execution.dangerTier')}
                    </th>
                  </tr>
                </thead>
                <tbody>
                  {filteredPositions.map((pos) => {
                    const pill = dangerPillMeta(i18n, pos.dangerStatus)
                    const overMaxFadLev = pos.effectiveLeverageX100 > thresholds.maxFadLeverageX100
                    const needsTopUp = parseAssetsNum(pos.marginNeededToSurviveAssets) > 0
                    const carryNum = parseAssetsNum(pos.projectedCarryToFadAssets)

                    return (
                      <tr
                        key={pos.account}
                        className={`border-b border-brand-border/15 transition-colors last:border-0 hover:bg-app-bg/35 ${
                          pos.dangerStatus === 'liquidatable_now' ||
                          pos.dangerStatus === 'would_liquidate_at_fad'
                            ? 'bg-brand-orange/[0.04]'
                            : ''
                        }`}
                      >
                        <td className="whitespace-nowrap py-3 pl-5 pr-3">
                          <TraderIdentity
                            address={pos.account}
                            discordUsername={pos.discordUsername}
                          />
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 font-mono text-xs tabular-nums">
                          <span
                            className={`mr-2 inline-block border px-1.5 py-0.5 text-2xs font-semibold uppercase ${
                              pos.side === 'long'
                                ? 'border-chart-blue/40 bg-chart-blue/10 text-chart-blue'
                                : 'border-chart-violet/40 bg-chart-violet/10 text-chart-violet'
                            }`}
                          >
                            {i18n.code(pos.side)}
                          </span>
                          <span className="font-semibold text-content-primary">
                            {i18n.fmt.formatCompactAssets(pos.notionalAssets)}
                          </span>
                        </td>
                        <td
                          className={`whitespace-nowrap px-3 py-3 text-right font-mono text-xs font-semibold tabular-nums ${
                            overMaxFadLev ? 'text-brand-orange' : 'text-content-primary'
                          }`}
                        >
                          {i18n.fmt.formatLeverageX100(pos.effectiveLeverageX100)}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          <div className="font-semibold text-content-primary">
                            {i18n.fmt.formatCompactAssets(pos.projectedEquityAtFadAssets)}{' '}
                            <span className="font-normal text-content-tertiary">
                              / {i18n.fmt.formatCompactAssets(pos.fadRequiredMarginAssets)}
                            </span>
                          </div>
                          {carryNum > 0 ? (
                            <div className="text-2xs text-content-tertiary">
                              {i18n.t('execution.inclCarry', {
                                projectedCarryToFadAssets: i18n.fmt.formatCompactAssets(
                                  pos.projectedCarryToFadAssets,
                                ),
                              })}
                            </div>
                          ) : null}
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          <div className="font-semibold text-content-primary">
                            {pos.fadLiquidationPrice ? i18n.fmt.formatPrice(pos.fadLiquidationPrice) : '—'}
                          </div>
                          <div
                            className={`text-xs ${
                              pos.distanceToFadLiquidationBps != null &&
                              pos.distanceToFadLiquidationBps <= 50
                                ? 'text-brand-orange'
                                : pos.distanceToFadLiquidationBps != null &&
                                    pos.distanceToFadLiquidationBps <= 150
                                  ? 'text-brand-yellow'
                                  : 'text-positive'
                            }`}
                          >
                            {pos.distanceToFadLiquidationBps != null
                              ? i18n.t('execution.away', {
                                  distanceToFadLiquidationBps: i18n.fmt.formatPositionBpsPercent(
                                    pos.distanceToFadLiquidationBps,
                                  ),
                                })
                              : i18n.t('execution.noLiqPrice')}
                          </div>
                        </td>
                        <td className="whitespace-nowrap px-3 py-3 text-right font-mono text-xs tabular-nums">
                          {needsTopUp ? (
                            <span className="font-semibold text-brand-orange">
                              {i18n.t('execution.addMarginneededtosurviveassets', {
                                marginNeededToSurviveAssets: i18n.fmt.formatCompactAssets(
                                  pos.marginNeededToSurviveAssets,
                                ),
                              })}
                            </span>
                          ) : (
                            <span className="text-positive">
                              {i18n.t('execution.fadmarginbufferassetsBuf', {
                                fadMarginBufferAssets: i18n.fmt.formatSignedAssets(pos.fadMarginBufferAssets),
                              })}
                            </span>
                          )}
                        </td>
                        <td className="whitespace-nowrap py-3 pl-3 pr-5 text-right">
                          <StatusPill tone={pill.tone} label={pill.label} />
                        </td>
                      </tr>
                    )
                  })}
                </tbody>
              </table>
            </div>
          )}
        </Panel>
      )}
    </section>
  )
}
