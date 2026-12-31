import { useMessages } from '../i18n/sandbox'
import type { ReactNode } from 'react'
import { SlidingGroup } from '../components/SlidingGroup'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { useUtcNow } from '../hooks/useUtcNow'
import { dayMs, ecbPage } from './reference'
import { version } from './position'
import type { Example, Goal, Persistence } from './preferences'

export interface GuideAction {
  label: string
  run: () => void
  scope: Persistence
}

const modes = ['history', 'stress'] as const

export function SimulationTabs({ mode, change }: { mode: Example; change: (next: Example) => void }) {
  const i18n = useMessages()
  return (
    <SlidingGroup className="lab-tabs" indicatorClassName="border-b-2 border-brand-peach"
      role="group" aria-label={i18n.t('sandbox.simulationMode')}>
      {modes.map(option => (
        <button type="button" key={option} aria-pressed={mode === option} onClick={() => { change(option); }}>
          {option === 'history' ? i18n.t('sandbox.history') : i18n.t('sandbox.stressTest')}
        </button>
      ))}
    </SlidingGroup>
  )
}

export function SimulationResults({ mode, children }: { mode: Example; children: ReactNode }) {
  const panel = usePanelSlide(modes.indexOf(mode), { resize: true })
  return <div ref={panel}>{children}</div>
}

export function AnalysisDetails({ title, hint, className = '', children }: {
  title: string
  hint: string
  className?: string
  children: ReactNode
}) {
  return (
    <details className={'lab-analysis min-w-0 border border-brand-border/30 bg-surface-panel ' + className}>
      <summary className="lab-summary">
        <span>{title}<small>{hint}</small></span>
      </summary>
      <div className="lab-inset">{children}</div>
    </details>
  )
}

interface HeaderProps {
  latest: string
  goal: Goal
  changeGoal: (goal: Goal) => void
  reset: () => void
  guide?: GuideAction
  onExport?: () => void
}

export function RateWarning({ latest }: { latest: string }) {
  const i18n = useMessages()
  const stale = useUtcNow(3_600_000) - Date.parse(latest) > 5 * dayMs
  return stale ? <p className="lab-stale" role="status">{i18n.t('sandbox.ratesAreOverFiveDaysOld', { prettyDate: i18n.prettyDate(latest) })}</p> : null
}

export function SandboxTitle({ goal, children, advanced = false, description }: {
  goal?: Goal
  description?: string
  children: ReactNode
  advanced?: boolean
}) {
  const i18n = useMessages()
  const subtitle = goal === 'expenses'
    ? i18n.t('sandbox.compareWhatYourDollarsCanBuy')
    : goal === 'revenue'
      ? i18n.t('sandbox.compareYourOverseasRevenueWithAnd')
      : i18n.t('sandbox.seeHowExchangeRatesAffectYour')

  return (
    <div className="lab-title">
      <div className="lab-title-row">
        <h1 tabIndex={advanced ? -1 : undefined} className="text-3xl font-semibold tracking-tight sm:text-4xl">{i18n.t('sandbox.fxSandbox')}</h1>
        {children}
      </div>
      <p className="mt-1 text-balance text-sm text-content-secondary sm:text-base">{description ?? subtitle}</p>
    </div>
  )
}

export function LabHeader({ latest, goal, changeGoal, reset, onExport, guide }: HeaderProps) {
  const i18n = useMessages()
  return (
    <>
      <SandboxTitle goal={goal} advanced>
        <div className={'flex items-center gap-2' + (guide ? ' lab-guided-actions' : '')}>
          {guide && (
            <button type="button" className="lab-button" onClick={guide.run}>
              <span className="insights-label">{guide.label}</span>
            </button>
          )}
          <button type="button" className="lab-button" onClick={reset} aria-label={i18n.t('sandbox.reset')}>
            <svg className="size-4" viewBox="0 0 16 16" aria-hidden="true">
              <path d="M2 7a6 6 0 1 1 1 4M2 2v5h5" />
            </svg>
            <span className="insights-label lab-reset-text">{i18n.t('sandbox.reset')}</span>
          </button>
          <button
            type="button"
            disabled={!onExport}
            className="lab-button lab-export"
            aria-label={i18n.t('sandbox.exportCsv')}
            title={i18n.t('sandbox.exportCsv')}
            onClick={onExport}
          >
            <svg className="size-4" viewBox="0 0 16 16" aria-hidden="true">
              <path d="M8 1v9M4 6l4 4 4-4M2 11v3h12v-3" />
            </svg>
            <span className="lab-export-text insights-label">{i18n.t('sandbox.exportCsv')}</span>
          </button>
        </div>
      </SandboxTitle>
      {guide && guide.scope !== 'browser' && (
        <p className="lab-note mb-3">
          {guide.scope === 'tab'
            ? i18n.t('sandbox.yourModeIsRememberedInThis')
            : i18n.t('sandbox.browserStorageIsBlockedYourMode')}
        </p>
      )}
      <SlidingGroup
        indicatorClassName="lab-goal-indicator"
        className="lab-goals"
        role="group"
        aria-label={i18n.t('sandbox.hedgingGoal')}
      >
        <button
          type="button"
          aria-pressed={goal === 'expenses'}
          onClick={() => {
            changeGoal('expenses')
          }}
        >
          {i18n.t('sandbox.protectSpending')}
          <span>{i18n.t('sandbox.shortUsd')}</span>
        </button>
        <button
          type="button"
          aria-pressed={goal === 'revenue'}
          onClick={() => {
            changeGoal('revenue')
          }}
        >
          {i18n.t('sandbox.protectRevenue')}
          <span>{i18n.t('sandbox.longUsd')}</span>
        </button>
      </SlidingGroup>
      <RateWarning latest={latest} />
    </>
  )
}

export function PrivateNote() {
  const i18n = useMessages()
  return (
    <p className="lab-private">
      <svg className="size-4" viewBox="0 0 14 16" aria-hidden="true">
        <rect x="2" y="6" width="10" height="8" rx="1" />
        <path d="M4 6V4a3 3 0 0 1 6 0v2M7 9v2" />
      </svg>
      {i18n.t('sandbox.financialInputsStayInThisTab')}
    </p>
  )
}

export function RateSource({ date, snapshot }: { date: string; snapshot: boolean }) {
  const i18n = useMessages()
  return (
    <div className="lab-source">
      <a href={ecbPage} target="_blank" rel="noreferrer">{i18n.t('sandbox.ecbDailyRates')}</a>
      <span>·</span><span>{snapshot ? i18n.t('sandbox.snapshot') : i18n.t('sandbox.updated')} {i18n.prettyDate(date)}</span>
      <span>·</span><span>{i18n.t('sandbox.modeledPlxyPrices')}</span>
    </div>
  )
}

export function Methodology({ revenue = false }: { revenue?: boolean }) {
  const i18n = useMessages()
  return (
    <details className="lab-method group">
      <summary className="lab-summary">{i18n.t('sandbox.howFxSandboxCalculatesTheseEstimates')}</summary>
      <div className="lab-inset grid gap-5 pb-5 text-sm leading-relaxed text-content-secondary sm:grid-cols-2">
        <div>
          <h3>{i18n.t('sandbox.dailyPrices')}</h3>
          <p>
            {i18n.rich('sandbox.weConvertFromTheSameDay', {
              link: (
                <a className="underline" target="_blank" rel="noreferrer" href={ecbPage}>
                  {i18n.t('sandbox.europeanCentralBankReferenceRates')}
                </a>
              ),
              version,
            })}
          </p>
        </div>
        {revenue ? (
          <div>
            <h3>{i18n.t('sandbox.oneSetOfRenewals')}</h3>
            <p>{i18n.t('sandbox.invoicesAreInUsdTheOpening')}</p>
          </div>
        ) : (
          <div>
            <h3>{i18n.t('sandbox.runwayAndBuyingPower')}</h3>
            <p>{i18n.t('sandbox.runwayDividesTheTreasuryByThe')}</p>
          </div>
        )}
        {revenue ? (
          <div>
            <h3>{i18n.t('sandbox.oneFixedLongUsdPosition')}</h3>
            <p>{i18n.t('sandbox.targetNotionalIsPlannedUsdBillings')}</p>
          </div>
        ) : (
          <div>
            <h3>{i18n.t('sandbox.oneFixedShortUsdPosition')}</h3>
            <p>{i18n.t('sandbox.theTargetIsHoldingsNonUsd')}</p>
          </div>
        )}
        <div>
          <h3>{i18n.t('sandbox.costsAndTiming')}</h3>
          <p>
            {i18n.t('sandbox.eachObservationValuesAFullExit', {
              state: revenue ? i18n.t('sandbox.entryRawPrice') : i18n.t('sandbox.2EntryRawPrice'),
            })}
          </p>
        </div>
        <div>
          <h3>{i18n.t('sandbox.marginChecks')}</h3>
          <p>{i18n.t('sandbox.onlyDepositedMarginAfterOpeningCharges')}</p>
        </div>
        {revenue && (
          <div>
            <h3>{i18n.t('sandbox.salesAndContribution')}</h3>
            <p>{i18n.t('sandbox.atListPriceTheAssumedLoss')}</p>
          </div>
        )}
        {revenue ? (
          <div>
            <h3>{i18n.t('sandbox.historicalRenewals')}</h3>
            <p>{i18n.t('sandbox.eachWindowStartsOnASeparate')}</p>
          </div>
        ) : (
          <div>
            <h3>{i18n.t('sandbox.varianceReduction')}</h3>
            <p>{i18n.t('sandbox.oneMinusTheVarianceOfHedged')}</p>
          </div>
        )}
      </div>
    </details>
  )
}
