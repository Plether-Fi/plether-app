import { useId, useState, type ReactNode } from 'react'
import { symbol } from './desk/format'
import type { MacroCatalyst } from './types'

export function EventBrief({ catalyst, id, hidden }: { catalyst: MacroCatalyst; id?: string; hidden?: boolean }) {
  const brief = catalyst.eventBrief
  return (
    <p className="md-brief" id={id} hidden={hidden}>
      {brief ? (
        <>
          {brief.whatItMeasures} {brief.whyItMovesUsd}
          <span>{brief.whipsawLead && <strong>{brief.whipsawLead} </strong>}{brief.whipsawDrivers}</span>
        </>
      ) : catalyst.seriesDefinition}
    </p>
  )
}

// Keep the release figures above the expandable text when the header stacks.
export function EventMeta({ catalyst, children, note, showNote, figures }: {
  catalyst: MacroCatalyst
  children: ReactNode
  note?: ReactNode
  showNote?: boolean
  figures?: ReactNode
}) {
  const [expanded, setExpanded] = useState(false)
  const id = useId()
  return (
    <>
      <div className={figures ? 'md-release-time' : 'md-meta'}>
        {children}
        <div className="md-brief-actions">
          {note && (
            <details className="md-warning" open={showNote}>
              <summary>Schedule note</summary>
              {note}
            </details>
          )}
          <button type="button" data-insights-expand="macro_brief" aria-expanded={expanded} aria-controls={id} onClick={() => { setExpanded(!expanded) }}>
            About {symbol(catalyst.key)}
          </button>
        </div>
      </div>
      {figures}
      <EventBrief catalyst={catalyst} id={id} hidden={!expanded} />
    </>
  )
}
