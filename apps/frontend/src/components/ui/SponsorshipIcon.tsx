import { useId } from 'react'

export interface SponsorshipIconProps {
  enabled: boolean
  className?: string
  testId?: string
}

export function SponsorshipIcon({ enabled, className, testId }: SponsorshipIconProps) {
  const maskId = useId()

  return (
    <svg
      data-testid={testId}
      aria-hidden="true"
      viewBox="0 0 24 24"
      fill="none"
      stroke="currentColor"
      strokeWidth="1.9"
      strokeLinecap="round"
      strokeLinejoin="round"
      className={className}
    >
      {enabled ? (
        <>
          <path d="M12 2.5v19" />
          <path d="M16 8.25C16 6.18 14.21 4.5 12 4.5C9.79 4.5 8 6.18 8 8.25C8 10.32 9.79 11.35 12 12C14.21 12.65 16 13.68 16 15.75C16 17.82 14.21 19.5 12 19.5C9.79 19.5 8 17.82 8 15.75" />
        </>
      ) : (
        <>
          <defs>
            <mask id={maskId}>
              <rect width="24" height="24" fill="white" />
              <line x1="3.5" y1="3.5" x2="20.5" y2="20.5" stroke="black" strokeWidth="4.2" />
            </mask>
          </defs>
          <g mask={`url(#${maskId})`}>
            <path d="M12 2.5v19" />
            <path d="M16 8.25C16 6.18 14.21 4.5 12 4.5C9.79 4.5 8 6.18 8 8.25C8 10.32 9.79 11.35 12 12C14.21 12.65 16 13.68 16 15.75C16 17.82 14.21 19.5 12 19.5C9.79 19.5 8 17.82 8 15.75" />
          </g>
          <line x1="3.5" y1="3.5" x2="20.5" y2="20.5" />
        </>
      )}
    </svg>
  )
}
