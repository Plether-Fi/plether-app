export interface SegmentedTabItem<T extends string = string> {
  id: T
  label: string
}

export interface SegmentedTabsProps<T extends string = string> {
  tabs: readonly SegmentedTabItem<T>[]
  value: T
  onChange: (value: T) => void
  ariaLabel: string
  disabled?: boolean
  className?: string
}

export function SegmentedTabs<T extends string = string>({
  tabs,
  value,
  onChange,
  ariaLabel,
  disabled = false,
  className = '',
}: SegmentedTabsProps<T>) {
  const count = Math.max(1, tabs.length)
  const rawIndex = tabs.findIndex((tab) => tab.id === value)
  const activeIndex = rawIndex >= 0 ? rawIndex : 0

  return (
    <div className={`border border-brand-border/25 bg-app-bg p-1 ${className}`}>
      <div
        role="tablist"
        aria-label={ariaLabel}
        className="relative isolate grid overflow-hidden"
        style={{ gridTemplateColumns: `repeat(${String(count)}, minmax(0, 1fr))` }}
      >
        <span
          aria-hidden="true"
          data-segmented-tab-indicator={value}
          className={`segmented-tab-indicator pointer-events-none absolute inset-y-0 left-0 z-10 bg-brand-orange motion-reduce:transition-none ${
            disabled ? 'opacity-50' : ''
          }`}
          style={{
            width: `${String(100 / count)}%`,
            transform: `translate3d(${String(activeIndex * 100)}%, 0, 0)`,
          }}
        />
        {tabs.map((tab) => {
          const selected = value === tab.id
          return (
            <button
              key={tab.id}
              type="button"
              role="tab"
              aria-selected={selected}
              disabled={disabled}
              onClick={() => {
                onChange(tab.id)
              }}
              className={[
                'segmented-tab-button group relative min-h-10 cursor-pointer px-2 text-xs font-semibold uppercase tracking-wider focus-visible:outline-none motion-reduce:transition-none after:pointer-events-none after:absolute after:inset-0 after:z-20 focus-visible:after:ring-2 focus-visible:after:ring-inset focus-visible:after:ring-current disabled:cursor-not-allowed disabled:opacity-50',
                selected
                  ? 'text-content-primary'
                  : 'text-content-secondary enabled:hover:bg-[#3B212D]/60 enabled:hover:text-content-primary',
              ].join(' ')}
            >
              <span className="relative z-20">{tab.label}</span>
            </button>
          )
        })}
      </div>
    </div>
  )
}
