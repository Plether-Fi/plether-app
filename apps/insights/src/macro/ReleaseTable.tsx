import { Link } from 'react-router-dom'
import { StatusPill, type StatusTone } from '../components/StatusPill'
import { Panel } from '../components/ui'
import {
  describeRangeBasis,
  formatReferencePeriod,
  formatSignedPct,
  formatStatementPresserOutcomeLabel,
  formatUnsignedPct,
} from './math.ts'
import type {
  MacroPolicyAction,
  MacroRangeBasis,
  MacroSeriesReleaseRow,
  MacroStatementPresserOutcome,
} from './types.ts'

export interface ReleaseTableProps {
  releases: readonly MacroSeriesReleaseRow[]
  rangeBasis: MacroRangeBasis
  selectedSlug: string | null
  onSelectSlug: (slug: string | null) => void
  secondaryHorizon?: '60m' | '90m'
  showPolicyAction?: boolean
  showReversalColumn?: boolean
  caption?: string
}

function qualityTone(quality: MacroSeriesReleaseRow['quality']): StatusTone {
  if (quality === 'observed') return 'live'
  if (quality === 'legacy_sampled' || quality === 'mixed') return 'degraded'
  return 'unknown'
}

function compactEvidenceLabel(row: MacroSeriesReleaseRow): string {
  if (row.evidenceLabel.startsWith('Observed')) return 'Observed'
  if (row.evidenceLabel.startsWith('Reconstructed')) return 'Reconstructed'
  if (row.evidenceLabel.startsWith('Sampled')) return 'Sampled'
  return 'Unavailable'
}

function returnToneClass(val: number | null): string {
  if (val == null) return 'text-content-tertiary'
  if (val > 0) return 'text-positive'
  if (val < 0) return 'text-brand-orange'
  return 'text-content-primary'
}

function policyActionBadgeClass(action: MacroPolicyAction): string {
  if (action === 'hike') return 'border-positive/40 bg-positive/10 text-positive'
  if (action === 'cut') return 'border-brand-orange/40 bg-brand-orange/10 text-brand-orange'
  return 'border-brand-border/30 bg-app-bg text-content-secondary'
}

function reversalBadgeClass(outcome: MacroStatementPresserOutcome): string {
  if (outcome === 'full_reversal') return 'border-brand-orange/50 bg-brand-orange/15 text-brand-peach'
  if (outcome === 'fade') return 'border-brand-yellow/45 bg-brand-yellow/10 text-brand-yellow'
  if (outcome === 'continuation') return 'border-positive/40 bg-positive/10 text-positive'
  if (outcome === 'pre_presser_reversal') return 'border-brand-border/40 bg-surface-raised text-content-secondary'
  return 'border-brand-border/25 bg-app-bg text-content-tertiary'
}

export function ReleaseTable({
  releases,
  rangeBasis,
  selectedSlug,
  onSelectSlug,
  secondaryHorizon = '60m',
  showPolicyAction = false,
  showReversalColumn = false,
  caption = 'Historical and scheduled Macro releases',
}: ReleaseTableProps) {
  const basisLabel = describeRangeBasis(rangeBasis)
  const use90m = secondaryHorizon === '90m'

  return (
    <Panel className="overflow-hidden">
      <div className="flex flex-wrap items-center justify-between gap-2 border-b border-brand-border/20 px-5 py-4">
        <div>
          <h2 className="text-base font-semibold text-content-primary">Release History</h2>
          <p className="mt-0.5 text-xs text-content-tertiary">
            Newest first. First-5m range basis: <span className="font-mono text-content-secondary">{basisLabel}</span>.
          </p>
        </div>
        {selectedSlug ? (
          <button
            type="button"
            onClick={() => {
              onSelectSlug(null)
            }}
            className="border border-brand-peach/50 bg-app-bg px-2.5 py-1 font-mono text-xs font-semibold text-brand-peach hover:bg-brand-peach hover:text-app-bg"
          >
            Reset chart selection
          </button>
        ) : null}
      </div>

      {/* Desktop table */}
      <div className="hidden overflow-x-auto sm:block">
        <table className="w-full text-left text-xs">
          <caption className="sr-only">{caption}</caption>
          <thead className="border-b border-brand-border/20 bg-app-bg/50 font-mono text-[11px] uppercase tracking-[0.08em] text-content-tertiary">
            <tr>
              <th scope="col" className="px-4 py-3">Date (UTC)</th>
              <th scope="col" className="px-3 py-3">Period</th>
              <th scope="col" className="px-3 py-3 text-right">Prev</th>
              <th scope="col" className="px-3 py-3 text-right">Est</th>
              <th scope="col" className="px-3 py-3 text-right">Actual</th>
              {showPolicyAction ? (
                <th scope="col" className="px-3 py-3">Action</th>
              ) : null}
              <th scope="col" className="px-3 py-3">Surprise</th>
              <th scope="col" className="px-3 py-3 text-right">+15m</th>
              <th scope="col" className="px-3 py-3 text-right">{use90m ? '+90m' : '+60m'}</th>
              {showReversalColumn ? (
                <th scope="col" className="px-3 py-3">Presser</th>
              ) : null}
              <th scope="col" className="px-3 py-3 text-right">1st 5m Range</th>
              <th scope="col" className="px-3 py-3">Quality</th>
              <th scope="col" className="px-3 py-3 text-right">Chart</th>
            </tr>
          </thead>
          <tbody className="divide-y divide-brand-border/15">
            {releases.map((row) => {
              const isSelected = selectedSlug === row.slug
              const hasPath = row.overlayPoints.filter((pt) => pt.returnPct !== null).length >= 2
              const secReturn = use90m ? (row.return90mPct ?? null) : row.return60mPct
              const secHasGap = use90m ? (row.return90mHasGap ?? false) : row.return60mHasGap
              const reversal = row.statementPresserReversal ?? null
              return (
                <tr
                  key={row.slug}
                  className={isSelected ? 'bg-brand-orange/15' : 'hover:bg-app-bg/35'}
                >
                  <td className="whitespace-nowrap px-4 py-3 font-mono font-semibold">
                    <div className="flex items-center gap-1.5">
                      <Link
                        to={`/macro/${row.slug}`}
                        className="text-brand-peach hover:underline"
                      >
                        {row.effectiveAt ? row.effectiveAt.slice(0, 10) : row.originalScheduledAt.slice(0, 10)}
                      </Link>
                      {row.overlappingReleases.length > 0 ? (
                        <span
                          title={`Overlaps: ${row.overlappingReleases.join(', ')}`}
                          className="border border-brand-yellow/40 bg-brand-yellow/10 px-1 py-0.5 font-mono text-[9px] font-semibold uppercase tracking-[0.06em] text-brand-yellow"
                        >
                          Overlap
                        </span>
                      ) : null}
                    </div>
                  </td>
                  <td className="whitespace-nowrap px-3 py-3 text-content-secondary">
                    {formatReferencePeriod(row.referencePeriod)}
                  </td>
                  <td className="whitespace-nowrap px-3 py-3 text-right font-mono tabular-nums text-content-secondary">
                    {row.previousText ?? '—'}
                  </td>
                  <td className="whitespace-nowrap px-3 py-3 text-right font-mono tabular-nums text-content-secondary">
                    {row.consensusText ?? '—'}
                  </td>
                  <td className="whitespace-nowrap px-3 py-3 text-right font-mono font-semibold tabular-nums text-content-primary">
                    {row.firstActualText ?? '—'}
                  </td>
                  {showPolicyAction ? (
                    <td className="whitespace-nowrap px-3 py-3">
                      {row.policyAction ? (
                        <span
                          className={`inline-block border px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase tracking-[0.06em] ${policyActionBadgeClass(row.policyAction)}`}
                        >
                          {row.policyAction}
                        </span>
                      ) : (
                        <span className="font-mono text-content-tertiary">—</span>
                      )}
                    </td>
                  ) : null}
                  <td className="whitespace-nowrap px-3 py-3 text-content-secondary">
                    {row.surprise.direction === 'unclassified' ? (
                      <span className="text-content-tertiary">
                        {row.schedulingStatus === 'scheduled' || row.schedulingStatus === 'rescheduled'
                          ? row.consensusText
                            ? 'Upcoming'
                            : 'Awaiting consensus'
                          : 'Unclassified'}
                      </span>
                    ) : (
                      <span className="font-semibold text-content-primary">
                        {row.surprise.label}
                      </span>
                    )}
                  </td>
                  <td className={`whitespace-nowrap px-3 py-3 text-right font-mono font-semibold tabular-nums ${returnToneClass(row.return15mPct)}`}>
                    {formatSignedPct(row.return15mPct)}
                    {row.return15mHasGap ? ' *' : ''}
                  </td>
                  <td className={`whitespace-nowrap px-3 py-3 text-right font-mono font-semibold tabular-nums ${returnToneClass(secReturn)}`}>
                    {formatSignedPct(secReturn)}
                    {secHasGap ? ' *' : ''}
                  </td>
                  {showReversalColumn ? (
                    <td className="whitespace-nowrap px-3 py-3">
                      {reversal && reversal.outcome !== 'insufficient_data' ? (
                        <span
                          className={`inline-block border px-1.5 py-0.5 font-mono text-[10px] font-semibold ${reversalBadgeClass(reversal.outcome)}`}
                        >
                          {formatStatementPresserOutcomeLabel(reversal.outcome)}
                        </span>
                      ) : (
                        <span className="font-mono text-content-tertiary">—</span>
                      )}
                    </td>
                  ) : null}
                  <td className="whitespace-nowrap px-3 py-3 text-right font-mono tabular-nums text-content-primary">
                    {formatUnsignedPct(row.first5mRangePct)}
                  </td>
                  <td className="whitespace-nowrap px-3 py-3">
                    <span title={row.evidenceLabel}>
                      <StatusPill tone={qualityTone(row.quality)} label={compactEvidenceLabel(row)} />
                    </span>
                  </td>
                  <td className="whitespace-nowrap px-3 py-3 text-right">
                    {hasPath ? (
                      <button
                        type="button"
                        aria-pressed={isSelected}
                        onClick={() => {
                          onSelectSlug(isSelected ? null : row.slug)
                        }}
                        className={`border px-2 py-0.5 font-mono text-[11px] font-semibold transition-colors ${
                          isSelected
                            ? 'border-brand-peach bg-brand-peach text-app-bg'
                            : 'border-brand-border/35 bg-app-bg text-content-secondary hover:border-brand-peach hover:text-brand-peach'
                        }`}
                      >
                        {isSelected ? 'Isolated' : 'Isolate'}
                      </button>
                    ) : (
                      <span className="font-mono text-[11px] text-content-tertiary">—</span>
                    )}
                  </td>
                </tr>
              )
            })}
          </tbody>
        </table>
      </div>

      {/* Compact 360px mobile release list */}
      <div className="divide-y divide-brand-border/15 sm:hidden">
        {releases.map((row) => {
          const isSelected = selectedSlug === row.slug
          const hasPath = row.overlayPoints.filter((pt) => pt.returnPct !== null).length >= 2
          const secReturn = use90m ? (row.return90mPct ?? null) : row.return60mPct
          const reversal = row.statementPresserReversal ?? null
          return (
            <div
              key={row.slug}
              className={`space-y-2 p-4 ${isSelected ? 'bg-brand-orange/15' : ''}`}
            >
              <div className="flex items-center justify-between gap-2">
                <div className="flex flex-wrap items-center gap-1.5">
                  <Link
                    to={`/macro/${row.slug}`}
                    className="font-mono text-sm font-semibold text-brand-peach hover:underline"
                  >
                    {row.effectiveAt ? row.effectiveAt.slice(0, 10) : row.originalScheduledAt.slice(0, 10)} · {formatReferencePeriod(row.referencePeriod)}
                  </Link>
                  {row.overlappingReleases.length > 0 ? (
                    <span className="border border-brand-yellow/40 bg-brand-yellow/10 px-1 py-0.5 font-mono text-[9px] font-semibold uppercase text-brand-yellow">
                      Overlap
                    </span>
                  ) : null}
                </div>
                {hasPath ? (
                  <button
                    type="button"
                    aria-pressed={isSelected}
                    onClick={() => {
                      onSelectSlug(isSelected ? null : row.slug)
                    }}
                    className="border border-brand-border/35 bg-app-bg px-2 py-0.5 font-mono text-[11px] font-semibold text-brand-peach"
                  >
                    {isSelected ? 'Reset' : 'Isolate'}
                  </button>
                ) : null}
              </div>
              <div className="grid grid-cols-3 gap-2 font-mono text-xs">
                <div>
                  <span className="block text-[10px] text-content-tertiary">Actual / Est</span>
                  <span className="font-semibold text-content-primary">
                    {row.firstActualText ?? '—'} / {row.consensusText ?? '—'}
                  </span>
                </div>
                <div>
                  <span className="block text-[10px] text-content-tertiary">
                    +15m / {use90m ? '+90m' : '+60m'}
                  </span>
                  <span className={`font-semibold ${returnToneClass(row.return15mPct)}`}>
                    {formatSignedPct(row.return15mPct)}
                  </span>{' '}
                  <span className="text-content-tertiary">/</span>{' '}
                  <span className={returnToneClass(secReturn)}>
                    {formatSignedPct(secReturn)}
                  </span>
                </div>
                <div>
                  <span className="block text-[10px] text-content-tertiary">1st 5m</span>
                  <span className="text-content-primary">{formatUnsignedPct(row.first5mRangePct)}</span>
                </div>
              </div>
              <div className="flex flex-wrap items-center justify-between gap-2 text-[11px]">
                <div className="flex flex-wrap items-center gap-1.5">
                  <span className="text-content-secondary">
                    {row.surprise.direction === 'unclassified'
                      ? row.schedulingStatus === 'scheduled' || row.schedulingStatus === 'rescheduled'
                        ? row.consensusText
                          ? 'Upcoming'
                          : 'Awaiting consensus'
                        : 'Unclassified'
                      : row.surprise.label}
                  </span>
                  {showPolicyAction && row.policyAction ? (
                    <span
                      className={`border px-1.5 py-0.5 font-mono text-[10px] font-semibold uppercase ${policyActionBadgeClass(row.policyAction)}`}
                    >
                      {row.policyAction}
                    </span>
                  ) : null}
                  {showReversalColumn && reversal && reversal.outcome !== 'insufficient_data' ? (
                    <span
                      className={`border px-1.5 py-0.5 font-mono text-[10px] font-semibold ${reversalBadgeClass(reversal.outcome)}`}
                    >
                      {formatStatementPresserOutcomeLabel(reversal.outcome)}
                    </span>
                  ) : null}
                </div>
                <StatusPill tone={qualityTone(row.quality)} label={row.evidenceLabel} />
              </div>
            </div>
          )
        })}
      </div>
    </Panel>
  )
}
