import { useMessages } from '../i18n/sandbox'
import { useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react'
import { useQuery } from '@tanstack/react-query'
import { useSearchParams } from 'react-router-dom'
import { SlidingGroup } from '../components/SlidingGroup'
import { ErrorState, LoadingState, Panel } from '../components/ui'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { LabHeader, Methodology, PrivateNote, RateSource, SimulationResults, SimulationTabs, type GuideAction } from '../hedge/LabShell'
import { GuidedHeader, HedgeQuiz } from '../hedge/HedgeQuiz'
import { GuidedLesson } from '../hedge/GuidedLesson'
import { makeLesson, type Lesson } from '../hedge/lesson'
import { readPreferences, savePreferences, welcome, type Goal, type Preferences, type Profile, type Visit } from '../hedge/preferences'
import { RevenueLab } from '../hedge/RevenueLab'
import { useRevenueSimulation } from '../hedge/useRevenueSimulation'
import { CostBreakdown, CoverageComparison, ExposureBreakdown, ResultStats, RisingCostReview, Warnings } from '../hedge/Breakdown'
import { RunwayChart } from '../hedge/RunwayChart'
import { StressPanel } from '../hedge/StressPanel'
import { TreasuryForm } from '../hedge/TreasuryForm'
import { referenceMarket, type Market } from '../hedge/basket'
import { downloadCsv } from '../hedge/export'
import { parseSetup } from '../hedge/form'
import { readReferenceDays, referencePath, type Currency } from '../hedge/reference'
import { backtest, risingCosts, stressTest } from '../hedge/simulation'
import '../hedge/lab.css'
import '../hedge/revenue.css'
import '../hedge/theme.css'
import '../hedge/guide.css'

const periods = [
  [30, 'sandbox.period.30'],
  [90, 'sandbox.period.90'],
  [180, 'sandbox.period.180'],
  [365, 'sandbox.period.365'],
] as const

interface Rates {
  markets: Market[]
  snapshot: boolean
}

interface Navigation {
  preferences: Preferences
  guide: GuideAction
  advanced: () => void
  retake: () => void
}

interface Props extends Rates {
  navigation?: Navigation
  goal?: Goal
  onGoalChange?: (goal: Goal) => void
}

export function FxSandbox({ markets, snapshot, goal: controlledGoal, onGoalChange, navigation }: Props) {
  const i18n = useMessages()
  const [chosenGoal, setChosenGoal] = useState<Goal>('expenses')
  const goal = controlledGoal ?? chosenGoal
  const changeGoal = onGoalChange ?? setChosenGoal
  const latest = markets[markets.length - 1]
  const answers = navigation?.preferences.answers
  const takingQuiz = navigation?.preferences.view === 'quiz'
  const guided = navigation?.preferences.view === 'guided' && answers?.example && goal === answers.goal

  // Keep the guided sample separate from private edits. The sample supplies
  // defaults only until a visitor changes the corresponding advanced inputs.
  const [explored, setExplored] = useState<{ profile: Profile; lesson: Lesson; personalized: boolean }>()
  const sample = useMemo(() => makeLesson(answers ?? null, latest), [answers, latest])
  const current = explored?.profile === answers ? explored : undefined
  const lesson = current?.lesson ?? sample
  const [spending, setSpending] = useState<Partial<Omit<Lesson, 'business'>>>({})
  const [business, setBusiness] = useState<Lesson['business']>()
  const setup = spending.setup ?? lesson.setup
  const mode = spending.mode ?? lesson.mode
  const period = spending.period ?? lesson.period
  const metric = spending.metric ?? lesson.metric
  const scenario = spending.scenario ?? lesson.scenario
  const advanced = !takingQuiz && !guided
  const spendingActive = advanced && goal === 'expenses'
  const revenue = useRevenueSimulation(business ?? lesson.business, markets, advanced && goal === 'revenue')
  const goalPanel = usePanelSlide(advanced ? ['expenses', 'revenue'].indexOf(goal) : -1)
  const panel = useRef<HTMLDivElement>(null)
  const inputs = useMemo(() => (spendingActive ? parseSetup(setup) : null), [setup, spendingActive])
  const review = useMemo(() => (inputs && mode === 'history' ? risingCosts(inputs, markets) : null), [inputs, markets, mode])
  const replay = period === 'replay' ? review?.replay : null
  const history = useMemo(
    () => (inputs && mode === 'history' ? backtest(inputs, replay ?? markets, period === 'replay' ? 365 : period) : undefined),
    [inputs, markets, replay, period, mode],
  )
  const stress =
    inputs && mode === 'stress' ? stressTest(inputs, latest, scenario.shocks, scenario.days, scenario.frozen) : null
  const hedge = history?.hedge ?? stress?.hedge
  const point = history?.points.at(-1) ?? stress?.outcome
  const risk = history?.worst ?? stress?.risk ?? null

  if (takingQuiz) return null
  if (guided) {
    // Applying the form explicitly updates the same amounts in an existing
    // Advanced plan. Preserve its other bills, risk settings and scenario.
    function applyNumbers(next: Lesson, profile: Profile, personalized: boolean) {
      setExplored({ profile, lesson: next, personalized })
      if (profile.goal === 'revenue' && business) {
        const { customers, price, unitCost } = next.business.setup
        setBusiness({ ...business, setup: { ...business.setup, customers, price, unitCost } })
      }
      if (profile.goal === 'expenses' && spending.setup) {
        const bill = next.setup.expenses[0]
        const bills = spending.setup.expenses
        const expenses = bills.some(line => line.currency === bill.currency)
          ? bills.map(line => (line.currency === bill.currency ? bill : line))
          : [...bills, bill]
        setSpending({ ...spending, setup: { ...spending.setup, treasury: next.setup.treasury, expenses } })
      }
    }

    const personalized = current?.personalized ?? false
    return (
      <GuidedLesson
        profile={answers}
        lesson={lesson}
        markets={markets}
        snapshot={snapshot}
        personalized={personalized}
        apply={next => {
          applyNumbers(next, answers, true)
        }}
        restore={() => {
          applyNumbers(sample, answers, false)
        }}
        explore={next => {
          setExplored({ profile: answers, lesson: next, personalized })
        }}
        advanced={navigation.advanced}
        retake={navigation.retake}
        scope={navigation.guide.scope}
      />
    )
  }

  function reset() {
    if (goal === answers?.goal) setExplored(undefined)
    if (goal === 'revenue') setBusiness(undefined)
    else setSpending({})
  }

  const exportSpending =
    hedge && point
      ? () => {
          downloadCsv(hedge, history?.points ?? [point], mode)
        }
      : undefined
  const header = (
    <LabHeader
      latest={latest.date}
      goal={goal}
      changeGoal={changeGoal}
      reset={reset}
      guide={navigation?.guide}
      onExport={revenue ? revenue.onExport : exportSpending}
    />
  )

  if (revenue) {
    return (
      <div className="lab revenue-lab">
        {header}
        <div ref={goalPanel}>
          <RevenueLab snapshot={snapshot} onChange={setBusiness} simulation={revenue} />
        </div>
      </div>
    )
  }

  function showPanel() {
    panel.current?.focus({ preventScroll: true })
    panel.current?.scrollIntoView({ block: 'start' })
  }

  function testMove(code: Currency) {
    setSpending({ ...spending, scenario: { ...scenario, shocks: { [code]: 500 } }, mode: 'stress' })
    showPanel()
  }

  return (
    <div className="lab">
      {header}
      <div className="lab-grid" ref={goalPanel}>
        <aside className="min-w-0">
          <TreasuryForm
            setup={setup}
            onChange={next => {
              setSpending({
                ...spending,
                setup: next,
                period: period === 'replay' && next.expenses !== setup.expenses ? 365 : period,
              })
            }}
            hedge={hedge}
          />
          <PrivateNote />
        </aside>
        <div className="min-w-0 scroll-mt-24" ref={panel} tabIndex={-1}>
          <Panel className="lab-results">
            <div className="lab-toolbar lab-inset">
              <SimulationTabs
                mode={mode}
                change={next => {
                  setSpending({ ...spending, mode: next })
                }}
              />
              <SlidingGroup
                className="lab-switch"
                indicatorClassName="bg-surface-raised"
                role="group"
                aria-label={i18n.t('sandbox.displayMetric')}
              >
                <button
                  type="button"
                  aria-pressed={metric === 'months'}
                  onClick={() => {
                    setSpending({ ...spending, metric: 'months' })
                  }}
                >
                  {i18n.t('sandbox.runway')}
                </button>
                <button
                  type="button"
                  aria-pressed={metric === 'power'}
                  onClick={() => {
                    setSpending({ ...spending, metric: 'power' })
                  }}
                >
                  {i18n.t('sandbox.buyingPower')}
                </button>
              </SlidingGroup>
            </div>
            <SimulationResults mode={mode}>
              {hedge && point ? (
                <>
                  <Warnings hedge={hedge} risk={history?.breach ?? risk} history={!!history} />
                  {history && (
                    <div className="lab-inset pb-5">
                      <div className="mt-4 flex flex-wrap items-center justify-between gap-2">
                        <h2 className="lab-heading">
                          {metric === 'months' ? i18n.t('sandbox.treasuryRunway') : i18n.t('sandbox.buyingPower')}
                        </h2>
                        <SlidingGroup
                          className="lab-period"
                          indicatorClassName="lab-chip-indicator"
                          role="group"
                          aria-label={i18n.t('sandbox.historyPeriod')}
                        >
                          {periods.map(([days, key]) => (
                            <button
                              key={days}
                              type="button"
                              aria-pressed={period === days}
                              onClick={() => {
                                setSpending({ ...spending, period: days })
                              }}
                            >
                              {i18n.t(key)}
                            </button>
                          ))}
                        </SlidingGroup>
                      </div>
                      {replay && <p className="lab-note mt-3">{i18n.t('sandbox.replayingTheLargestIncreaseInMonthly')}</p>}
                      <RunwayChart key={period} result={history} metric={metric} />
                    </div>
                  )}
                  {stress && (
                    <StressPanel
                      result={stress}
                      scenario={scenario}
                      onChange={next => {
                        setSpending({ ...spending, scenario: next })
                      }}
                      metric={metric}
                    />
                  )}
                  <ResultStats hedge={hedge} point={point} history={history} risk={risk} />
                  {history && (
                    <CoverageComparison
                      history={history}
                      metric={metric}
                      select={coverage => {
                        setSpending({ ...spending, setup: { ...setup, coverage } })
                      }}
                    />
                  )}
                </>
              ) : (
                <div className="lab-pad text-sm text-brand-yellow" role="alert">
                  {i18n.t('sandbox.input.spending')}
                </div>
              )}
            </SimulationResults>
          </Panel>
          <RateSource date={latest.date} snapshot={snapshot} />
        </div>
      </div>
      {review && setup.coverage > 0 && (
        <RisingCostReview
          review={review}
          onReplay={() => {
            setSpending({ ...spending, period: 'replay' })
            showPanel()
          }}
        />
      )}
      {hedge && point && (
        <div className="lab-details">
          <ExposureBreakdown hedge={hedge} onTest={testMove} />
          <CostBreakdown hedge={hedge} point={point} history={history} />
        </div>
      )}
      <Methodology />
    </div>
  )
}

interface ExperienceProps {
  data?: Rates
  pending?: ReactNode
  goal?: Goal
  onGoalChange?: (goal?: Goal) => void
  // Isolate Storybook examples from the visitor's real browser preferences.
  initial?: Preferences
}

export function FxSandboxExperience({ data, pending, goal: linkedGoal, onGoalChange, initial }: ExperienceProps) {
  const i18n = useMessages()
  const [{ preferences, scope }, setVisit] = useState<Visit>(() => initial
    ? { preferences: initial, scope: 'browser' } : readPreferences())
  const [chosenGoal, setChosenGoal] = useState<Goal | undefined>()
  const { answers, view } = preferences
  const preferred = linkedGoal ?? chosenGoal
  const defaultGoal = answers?.goal ?? 'expenses'
  const goal = preferred ?? defaultGoal
  const container = usePanelSlide(['quiz', 'guided', 'advanced'].indexOf(view))
  const previous = useRef(preferences)
  useLayoutEffect(() => {
    if (previous.current === preferences || (!data && view !== 'quiz')) return
    previous.current = preferences
    // The trigger may have been at the bottom of a long mobile screen.
    // Keep the new heading and the mode switch within reach.
    const heading = container.current?.querySelector<HTMLElement>('h1[tabindex="-1"], h2[tabindex="-1"]')
    heading?.focus({ preventScroll: true })
    if (window.scrollY > 0) window.scrollTo({ top: 0, behavior: 'instant' })
  }, [preferences, data, view, container])

  function selectGoal(next?: Goal) {
    if (onGoalChange) onGoalChange(next)
    else setChosenGoal(next)
  }

  function change(next: Preferences) {
    if (next.answers && preferred && preferred !== next.answers.goal) selectGoal()
    setVisit({ preferences: next, scope: initial ? 'browser' : savePreferences(next) })
  }

  const advanced = () => { change({ view: 'advanced', answers }) }
  const guide = {
    scope,
    label: answers?.example ? i18n.t('sandbox.guidedMode') : answers ? i18n.t('sandbox.resumeQuiz') : i18n.t('sandbox.takeQuiz'),
    run: () => { change({ view: answers?.example ? 'guided' : 'quiz', answers }); },
  }
  return (
    <div ref={container} className="fx-sandbox">
      {view === 'quiz' && <HedgeQuiz answers={answers} preferredGoal={preferred}
        change={change} advanced={advanced} scope={scope} />}
      {data && <FxSandbox {...data} goal={goal} onGoalChange={next => { selectGoal(next === defaultGoal ? undefined : next); }}
        navigation={{ preferences, guide, advanced, retake: () => { change(welcome); } }} />}
      {!data && view !== 'quiz' && <div className="lab lab-intro">
        {view === 'guided' && <GuidedHeader advanced={advanced} goal={answers?.goal} />}
        {pending}
      </div>}
    </div>
  )
}

export default function FxSandboxPage() {
  const i18n = useMessages()
  const [params, setParams] = useSearchParams()
  const requested = params.get('goal')
  const goal = requested === 'revenue' || requested === 'expenses' ? requested : undefined
  function changeGoal(next?: Goal) {
    if (goal === next) return
    const updated = new URLSearchParams(params)
    if (next) updated.set('goal', next)
    else updated.delete('goal')
    setParams(updated)
  }
  const rates = useQuery({
    queryKey: ['insights', 'hedge', 'ecb'],
    staleTime: 60 * 60 * 1000,
    retry: 1,
    queryFn: async ({ signal }) => {
      const response = await fetch(referencePath, { signal, credentials: 'omit' })
      if (!response.ok) throw new Error('Reference rates unavailable')
      return {
        markets: readReferenceDays(await response.json()).map(referenceMarket),
        snapshot: response.headers.get('X-Rates-Source') !== 'ecb',
      }
    },
  })
  return <FxSandboxExperience goal={goal} onGoalChange={changeGoal} data={rates.data}
    pending={rates.isError
      ? <ErrorState title={i18n.t('sandbox.fxSandbox')} message={i18n.t('sandbox.aCompleteYearOfDailyExchange')} onRetry={() => void rates.refetch()} />
      : <LoadingState />} />
}
