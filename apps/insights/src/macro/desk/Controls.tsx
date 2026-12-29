import type { ReactNode } from 'react'
import { SlidingGroup } from '../../components/SlidingGroup'
import type { TimeWindow } from './analysis'
import { minute, percent, tone } from './format'

export function Segments<T extends string | number>({ label, options, value, onChange }: {
  label: string
  options: readonly T[]
  value: T
  onChange: (value: T) => void
}) {
  return (
    <SlidingGroup role="group" aria-label={label} className="md-segments">
      {options.map(option => (
        <button type="button" key={option} aria-pressed={option === value} onClick={() => { onChange(option); }}>
          {typeof option === 'number' ? minute(option) : option}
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
  return <span className={'md-mono ' + tone(value)}>{percent(value, digits, true)}</span>
}

export function StartPicker({ window, onChange, more = false }: {
  window: TimeWindow
  onChange: (start: number) => void
  more?: boolean
}) {
  return (
    <Choice label={more ? 'Choose any start minute' : 'Start minute'} value={more ? -1 : window.start}
      onChange={value => { onChange(Number(value)); }}>
      {more && <option disabled value={-1}>More</option>}
      {Array.from({ length: window.end }, (_, t) => (
        <option key={t} value={t}>{minute(t, more ? 'Pre-release' : 'Pre')}</option>
      ))}
    </Choice>
  )
}

export function WindowControls({ window, ends, onChange }: {
  window: TimeWindow
  ends: number[]
  onChange: (next: TimeWindow) => void
}) {
  const starts = [...new Set([0, 1, 5, window.start])].filter(t => t < window.end).sort((a, b) => a - b)
  const setStart = (start: number) => { onChange({ ...window, start }); }
  const setEnd = (end: number) => { onChange({ start: window.start < end ? window.start : 0, end }); }
  return (
    <div className="md-controls" data-insights-filter="macro_window">
      <div>
        <span className="md-label">Start</span>
        <div className="md-wide">
          <Segments label="Measure from" options={starts} value={window.start} onChange={setStart} />
          {window.end > 1 && <StartPicker window={window} onChange={setStart} more />}
        </div>
        <div className="md-narrow">
          <StartPicker window={window} onChange={setStart} />
        </div>
      </div>
      <div>
        <span className="md-label">End</span>
        <div className={ends.length > 3 ? 'md-wide' : ''}>
          <Segments label="Measure through" options={ends} value={window.end} onChange={setEnd} />
        </div>
        {ends.length > 3 && (
          <div className="md-narrow">
            <Choice label="End minute" value={window.end} onChange={value => { setEnd(Number(value)); }}>
              {ends.map(t => <option key={t} value={t}>{minute(t)}</option>)}
            </Choice>
          </div>
        )}
      </div>
    </div>
  )
}
