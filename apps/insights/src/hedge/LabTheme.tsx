import { useContext, useState, type ReactNode } from 'react'
import { createPortal } from 'react-dom'
import { HeaderActions } from '../components/headerActions'
import { readTheme, saveTheme, type LabTheme } from './preferences'

// Keep the calculator mounted across theme changes. Storybook supplies an
// initial theme so toggling a preview never changes browser preferences.
export function LabAppearance({ initial, children }: { initial?: LabTheme; children: ReactNode }) {
  const header = useContext(HeaderActions)
  const [current, setCurrent] = useState(() => initial ?? readTheme())
  const next = current === 'plum' ? 'white' : 'plum'
  const label = next === 'white' ? 'Switch to White theme' : 'Switch to Plum theme'

  function toggle() {
    setCurrent(next)
    if (!initial) saveTheme(next)
  }

  return (
    <div data-hedge-theme={current}>
      {header && createPortal(
        <button type="button" className="lab-theme" aria-label={label} title={label} onClick={toggle}>
          <svg width="20" height="20" viewBox="0 0 20 20" aria-hidden="true">
            {next === 'white' ? (
              <>
                <circle cx="10" cy="10" r="3.6" />
                <path d="M10 1.5v2M10 16.5v2M1.5 10h2M16.5 10h2M4 4l1.4 1.4m9.2 9.2L16 16M4 16l1.4-1.4m9.2-9.2L16 4" />
              </>
            ) : (
              <path d="M17.3 12.2a7.65 7.65 0 0 1-9.5-9.5 7.65 7.65 0 1 0 9.5 9.5Z" />
            )}
          </svg>
        </button>,
        header,
      )}
      {children}
    </div>
  )
}
