import { useMessages } from '../i18n/sandbox'
import { usePanelSlide } from '../hooks/usePanelSlide'
import { SandboxTitle } from './LabShell'
import { isSpendingCurrency, spendingCurrencies, type Goal, type Persistence, type Preferences, type Progress } from './preferences'
import { indexCurrencies } from './reference'

interface IntroProps {
  advanced: () => void
}

export function GuidedHeader({ advanced, goal, description }: IntroProps & { goal?: Goal; description?: string }) {
  const i18n = useMessages()
  return (
    <SandboxTitle goal={goal} description={description}>
      <button type="button" className="lab-button lab-export" onClick={advanced}>
        <span className="insights-label">{i18n.t('sandbox.advancedMode')}</span>
        <svg className="size-4" viewBox="0 0 16 16" aria-hidden="true">
          <path d="M2 4h3m4 0h5M2 12h6m4 0h2" />
          <circle cx="7" cy="4" r="2" />
          <circle cx="10" cy="12" r="2" />
        </svg>
      </button>
    </SandboxTitle>
  )
}

export function StorageNote({ scope }: { scope: Persistence }) {
  const i18n = useMessages()
  return (
    <p className="lab-note quiz-storage">
      <svg className="size-4" viewBox="0 0 14 16" aria-hidden="true">
        <rect x="2" y="6" width="10" height="8" rx="1" />
        <path d="M4 6V4a3 3 0 0 1 6 0v2M7 9v2" />
      </svg>
      {scope === 'browser'
        ? i18n.t('sandbox.thisBrowserRemembersYourQuizChoices')
        : scope === 'tab'
          ? i18n.t('sandbox.thisBrowserCanOnlySaveAnswers')
          : i18n.t('sandbox.storageIsBlockedAnswersWillReset')}
    </p>
  )
}

const icons = {
  expenses: 'M3 5l7 7 4-4 7 10M14 18h7v-7',
  revenue: 'M3 19l7-7 4 4 7-10M14 6h7v7',
  prices: 'M3 4h9l9 9-8 8-10-10V4ZM8 8h.1',
  demand: 'M3 20v-1a5 5 0 0 1 5-5h3a5 5 0 0 1 5 5v1M6 7a3.5 3.5 0 1 0 7 0 3.5 3.5 0 1 0-7 0M16 4a3.5 3.5 0 0 1 0 6.5M18 14a5 5 0 0 1 3 5v1',
  stress: 'M3 6h7m6 0h5M3 18h2m6 0h10M10 6a3 3 0 1 0 6 0 3 3 0 1 0-6 0M5 18a3 3 0 1 0 6 0 3 3 0 1 0-6 0',
  history: 'M3 4v6h6M3 10a9 9 0 1 1 2 8M12 7v5l3 2',
}

function Choice({ icon, label, detail, pick }: {
  icon: keyof typeof icons
  label: string
  detail: string
  pick: () => void
}) {
  return (
    <button className="quiz-choice" type="button" onClick={pick}>
      <svg className="quiz-icon size-6" viewBox="0 0 24 24" aria-hidden="true"><path d={icons[icon]} /></svg>
      <span>
        <strong className="insights-label">{label}</strong>
        <span className="quiz-detail">{detail}</span>
      </span>
      <svg className="size-4" viewBox="0 0 16 16" aria-hidden="true"><path d="m6 3 5 5-5 5"/></svg>
    </button>
  )
}

interface Props extends IntroProps {
  answers: Progress | null
  scope: Persistence
  change: (next: Preferences) => void
  preferredGoal?: Goal
}

export function HedgeQuiz({ answers, change, advanced, scope, preferredGoal }: Props) {
  const i18n = useMessages()
  const step = !answers ? 1 : !answers.focus ? 2 : 3
  const questionPanel = usePanelSlide(step, { resize: true })

  function next(progress: Progress | null) {
    change({ view: progress?.example ? 'guided' : 'quiz', answers: progress })
  }

  const question = !answers ? i18n.t('sandbox.whichChangeWouldHurtYou')
    : answers.focus ? i18n.t('sandbox.howWouldYouLikeToExplore')
    : answers.goal === 'expenses' ? i18n.t('sandbox.whichCurrencyDoYouSpend')
    : i18n.t('sandbox.wouldYouChangeYourPrice')

  const situations = {
    expenses: <Choice key="expenses" icon="expenses" label={i18n.t('sandbox.aWeakerDollar')}
      detail={i18n.t('sandbox.iKeepMoneyInDollarsAnd')} pick={() => { next({ goal: 'expenses' }); }} />,
    revenue: <Choice key="revenue" icon="revenue" label={i18n.t('sandbox.aStrongerDollar')}
      detail={i18n.t('sandbox.iChargeInDollarsMyOverseas')} pick={() => { next({ goal: 'revenue' }); }} />,
  }
  return (
    <div className="lab lab-intro">
      <GuidedHeader advanced={advanced} goal={answers?.goal} />
      <section className="quiz-card" aria-labelledby="hedge-question">
        <div className="quiz-progress" aria-hidden="true">
          {[1, 2, 3].map(n => <span key={n} className={n <= step ? 'quiz-complete' : ''} />)}
        </div>
        <div ref={questionPanel} className="quiz-body">
          <div className="quiz-meta">
            <span>{i18n.t('sandbox.questionOf3', { step })}</span>
            {answers && <button type="button" onClick={() => { next(answers.focus ? { goal: answers.goal } : null); }}>
              <span aria-hidden="true">← </span><span className="insights-label">{i18n.t('sandbox.back')}</span>
            </button>}
          </div>
          <h2 tabIndex={-1} id="hedge-question" className="quiz-heading">{question}</h2>
          {!answers ? <>
            <p className="quiz-prompt">{i18n.t('sandbox.aHedgeIsATradeThat')}</p>
            <div className="quiz-options">
              {preferredGoal === 'revenue' ? [situations.revenue, situations.expenses] : [situations.expenses, situations.revenue]}
            </div>
          </> : answers.focus ? <>
            <p className="quiz-prompt">
              {answers.goal === 'expenses' ? i18n.t('sandbox.weLlUseBillsAndA', { focus: answers.focus })
                : answers.focus === 'prices' ? i18n.t('sandbox.seeHowMuchOfYourDiscount')
                : i18n.t('sandbox.seeHowLosingCustomersCouldAffect')}
            </p>
            <div className="quiz-options">
              <Choice icon="stress" label={i18n.t('sandbox.tryACurrencyMove')} detail={i18n.t('sandbox.moveASliderAndCompareThe')}
                pick={() => { next({ ...answers, example: 'stress' }); }} />
              <Choice icon="history" label={i18n.t('sandbox.replayThePastYear')} detail={answers.goal === 'expenses'
                ? i18n.t('sandbox.seeTheBiggestRiseInYour')
                : i18n.t('sandbox.seeTheBiggestRiseInThe')}
                pick={() => { next({ ...answers, example: 'history' }); }} />
            </div>
          </> : answers.goal === 'expenses' ? <>
            <p className="quiz-prompt">{i18n.t('sandbox.pickTheCurrencyOfYourMain')}</p>
            <div className="quiz-currencies">
              {indexCurrencies.map(code => <button key={code} type="button"
                onClick={() => { next({ goal: 'expenses', focus: code }); }}>
                <strong className="insights-label">{code}</strong><span>{i18n.currencyName(code)}</span>
              </button>)}
            </div>
            <select className="lab-select quiz-other" value="" aria-label={i18n.t('sandbox.moreCurrencies')} onChange={event => {
              const focus = event.target.value
              if (isSpendingCurrency(focus)) next({ goal: 'expenses', focus })
            }}>
              <option disabled value="">{i18n.t('sandbox.moreCurrencies')}</option>
              {spendingCurrencies.filter(c => !indexCurrencies.some(code => c === code)).map(code => (
                <option key={code} value={code}>{code} · {i18n.currencyName(code)}</option>
              ))}
            </select>
          </> : <>
            <p className="quiz-prompt">{i18n.t('sandbox.aStrongerDollarMakesYourProduct')}</p>
            <div className="quiz-options">
              <Choice icon="prices" label={i18n.t('sandbox.offerADiscount')} detail={i18n.t('sandbox.iDLowerMyDollarPrice')}
                pick={() => { next({ goal: 'revenue', focus: 'prices' }); }} />
              <Choice icon="demand" label={i18n.t('sandbox.keepMyDollarPrice')} detail={i18n.t('sandbox.iDAcceptTheRiskOf')}
                pick={() => { next({ goal: 'revenue', focus: 'demand' }); }} />
            </div>
          </>}
          <StorageNote scope={scope} />
        </div>
      </section>
    </div>
  )
}
