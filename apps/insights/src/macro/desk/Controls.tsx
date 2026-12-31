import { useMessages } from '../../i18n/macro'
import type { Segment } from '../../i18n/macro/format'
import type { ReactNode } from 'react'
import { SlidingGroup } from '../../components/SlidingGroup'
import type { TimeWindow } from './analysis'
import { tone } from './format'

export function Segments<T extends Segment>({ label, options, value, onChange, renderOption }: {
  label: string
  options: readonly T[]
  renderOption?: (option: T) => string
  value: T
  onChange: (value: T) => void
}) {
  const i18n = useMessages()
  return (
    <SlidingGroup role="group" aria-label={label} className="md-segments">
      {options.map(option => (
        <button type="button" key={option} aria-pressed={option === value} onClick={() => { onChange(option); }}>
          {renderOption ? renderOption(option) : i18n.option(option)}
        </button>
      ))}
    </SlidingGroup>
  )
}

export function Choice({ label, value, onChange, children }: {
  label: string
  value: number | string
  onChange: (value: string) => void
  children: ReactNode
}) {
  return (
    <span className="md-choice">
      <select aria-label={label} value={value} onChange={event => { onChange(event.target.value); }}>
        {children}
      </select>
      <svg viewBox="0 0 16 16" aria-hidden="true"><path d="m3.5 6 4.5 4.5L12.5 6" /></svg>
    </span>
  )
}

export function Move({ value, digits = 3 }: { value: number; digits?: number }) {
  const i18n = useMessages()
  return <span className={'md-mono ' + tone(value)}>{i18n.percent(value, digits, true)}</span>
}

export function StartPicker({ window, onChange, more = false }: {
  window: TimeWindow
  onChange: (start: number) => void
  more?: boolean
}) {
  const i18n = useMessages()
  return (
    <Choice label={more ? i18n.t('macro.chooseAnyStartMinute') : i18n.t('macro.startMinute')} value={more ? -1 : window.start}
      onChange={value => { onChange(Number(value)); }}>
      {more && <option disabled value={-1}>{i18n.t('macro.more')}</option>}
      {Array.from({ length: window.end }, (_, t) => (
        <option key={t} value={t}>{i18n.minute(t, i18n.t(more ? 'macro.preRelease' : 'macro.pre'))}</option>
      ))}
    </Choice>
  )
}

export function WindowControls({ window, ends, onChange }: {
  window: TimeWindow
  ends: number[]
  onChange: (next: TimeWindow) => void
}) {
  const i18n = useMessages()
  const starts = [...new Set([0, 1, 5, window.start])].filter(t => t < window.end).sort((a, b) => a - b)
  const setStart = (start: number) => { onChange({ ...window, start }); }
  const setEnd = (end: number) => { onChange({ start: window.start < end ? window.start : 0, end }); }
  return (
    <div className="md-controls" data-insights-filter="macro_window">
      <div>
        <span className="md-label">{i18n.t('macro.start')}</span>
        <div className="md-wide">
          <Segments label={i18n.t('macro.measureFrom')} options={starts} value={window.start} onChange={setStart} />
          {window.end > 1 && <StartPicker window={window} onChange={setStart} more />}
        </div>
        <div className="md-narrow">
          <StartPicker window={window} onChange={setStart} />
        </div>
      </div>
      <div>
        <span className="md-label">{i18n.t('macro.end')}</span>
        <div className={ends.length > 3 ? 'md-wide' : ''}>
          <Segments label={i18n.t('macro.measureThrough')} options={ends} value={window.end} onChange={setEnd} />
        </div>
        {ends.length > 3 && (
          <div className="md-narrow">
            <Choice label={i18n.t('macro.endMinute')} value={window.end} onChange={value => { setEnd(Number(value)); }}>
              {ends.map(t => <option key={t} value={t}>{i18n.minute(t)}</option>)}
            </Choice>
          </div>
        )}
      </div>
    </div>
  )
}
