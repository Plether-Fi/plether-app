import { useMemo, useRef } from 'react'
import { useSlidingIndicator } from '../../hooks/useSlidingIndicator'

export interface FilterTabItem<T extends string = string> {
  id: T
  label: string
}

export type FilterTabsSize = 'xs' | 'sm'

export interface FilterTabsProps<T extends string = string> {
  options: readonly FilterTabItem<T>[]
  value: T
  onChange: (value: T) => void
  ariaLabel: string
  /** `'xs'` fits compact modal toolbars (like Activity); `'sm'` fits panel toolbars (like History). */
  size?: FilterTabsSize
  /** Optional custom `data-*` attribute name applied to the sliding indicator alongside `data-filter-tab-indicator`. */
  indicatorDataAttribute?: `data-${string}`
  className?: string
}

const BUTTON_SIZE_CLASSES: Record<FilterTabsSize, string> = {
  xs: 'min-h-6 px-2 text-[11px]',
  sm: 'min-h-7 px-2.5 text-[11px] sm:px-3 sm:text-xs',
}

export function FilterTabs<T extends string = string>({
  options,
  value,
  onChange,
  ariaLabel,
  size = 'sm',
  indicatorDataAttribute,
  className = '',
}: FilterTabsProps<T>) {
  const groupRef = useRef<HTMLDivElement>(null)
  const indicatorRef = useRef<HTMLSpanElement>(null)
  const itemIds = useMemo(() => options.map((option) => option.id), [options])

  const { setItemRef } = useSlidingIndicator({
    containerRef: groupRef,
    indicatorRef,
    activeId: value,
    itemIds,
    axis: 'both',
  })

  const extraIndicatorAttr = indicatorDataAttribute ? { [indicatorDataAttribute]: value } : undefined

  return (
    <div className={`inline-flex max-w-full border border-brand-border/25 bg-app-bg p-1 ${className}`}>
      <div
        ref={groupRef}
        className="relative isolate inline-flex flex-wrap items-center overflow-hidden"
        role="group"
        aria-label={ariaLabel}
      >
        <span
          ref={indicatorRef}
          aria-hidden="true"
          data-filter-tab-indicator={value}
          {...extraIndicatorAttr}
          className="filter-tab-indicator pointer-events-none absolute top-0 left-0 z-10 bg-brand-orange motion-reduce:transition-none"
        />
        {options.map((option) => {
          const active = value === option.id
          return (
            <button
              key={option.id}
              ref={(element) => {
                setItemRef(option.id, element)
              }}
              type="button"
              aria-pressed={active}
              onClick={() => {
                onChange(option.id)
              }}
              className={[
                'filter-tab-button relative inline-flex cursor-pointer items-center justify-center font-semibold uppercase tracking-wider focus-visible:outline-none motion-reduce:transition-none after:pointer-events-none after:absolute after:inset-0 after:z-20 focus-visible:after:ring-2 focus-visible:after:ring-inset focus-visible:after:ring-current',
                BUTTON_SIZE_CLASSES[size],
                active
                  ? 'text-content-primary'
                  : 'text-content-secondary hover:bg-[#3B212D]/60 hover:text-content-primary',
              ].join(' ')}
            >
              <span className="relative z-20">{option.label}</span>
            </button>
          )
        })}
      </div>
    </div>
  )
}
