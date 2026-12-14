import { useCallback, useEffect, useLayoutEffect, useRef, useState, type CSSProperties, type KeyboardEvent } from 'react'
import { createPortal } from 'react-dom'
import { usePresence } from '../hooks/usePresence'
import { BridgeNetworkIcon } from './BridgeNetworkIcon'

export interface BridgeNetworkSelectOption<TChainId extends number = number> {
  readonly chainId: TChainId
  readonly name: string
  readonly shortName: string
  readonly isSameChainSwap?: boolean
  readonly badgeLabel?: string
}

export interface BridgeNetworkSelectProps<TChainId extends number = number> {
  id?: string
  label?: string
  chains: readonly BridgeNetworkSelectOption<TChainId>[]
  value: TChainId
  disabled?: boolean
  onChange: (chainId: TChainId) => void
}

const MENU_MIN_WIDTH = 232
const MENU_MAX_HEIGHT = 240
const MENU_OFFSET = 4
const VIEWPORT_PADDING = 8

interface MenuLayout {
  portalTarget: HTMLElement
  openUpward: boolean
  style: CSSProperties
}

export function BridgeNetworkSelect<TChainId extends number = number>({
  id = 'bridge-origin-network',
  label = 'From network',
  chains,
  value,
  disabled = false,
  onChange,
}: BridgeNetworkSelectProps<TChainId>) {
  const [open, setOpen] = useState(false)
  const { isMounted: isMenuMounted, isExiting: isMenuExiting } = usePresence(open)
  const [menuLayout, setMenuLayout] = useState<MenuLayout | null>(null)
  const containerRef = useRef<HTMLDivElement>(null)
  const triggerRef = useRef<HTMLButtonElement>(null)
  const menuRef = useRef<HTMLUListElement>(null)
  const selectedChain = chains.find((chain) => chain.chainId === value) ?? chains[0]
  const labelId = `${id}-label`
  const listboxId = `${id}-listbox`

  const computeMenuLayout = useCallback((): MenuLayout | null => {
    const trigger = triggerRef.current
    if (!trigger || typeof document === 'undefined') return null
    const rect = trigger.getBoundingClientRect()
    const width = Math.max(rect.width, MENU_MIN_WIDTH)
    const maxLeft = Math.max(VIEWPORT_PADDING, window.innerWidth - width - VIEWPORT_PADDING)
    const left = Math.min(Math.max(VIEWPORT_PADDING, rect.left), maxLeft)
    const spaceBelow = window.innerHeight - rect.bottom - VIEWPORT_PADDING
    const spaceAbove = rect.top - VIEWPORT_PADDING
    const openUpward = spaceBelow < 180 && spaceAbove > spaceBelow
    const maxHeight = Math.max(
      120,
      Math.min(MENU_MAX_HEIGHT, (openUpward ? spaceAbove : spaceBelow) - MENU_OFFSET),
    )

    // Portal into the Modal overlay container when inside a Modal so the menu
    // is never clipped by modal overflow-hidden/overflow-y-auto and never marked inert.
    const portalTarget =
      trigger.closest<HTMLElement>('[role="dialog"]')?.parentElement ?? document.body

    return {
      portalTarget,
      openUpward,
      style: {
        position: 'fixed',
        left,
        width,
        maxHeight,
        ...(openUpward
          ? { bottom: window.innerHeight - rect.top + MENU_OFFSET }
          : { top: rect.bottom + MENU_OFFSET }),
        zIndex: 70,
      },
    }
  }, [])

  const openMenu = useCallback(() => {
    setMenuLayout(computeMenuLayout())
    setOpen(true)
  }, [computeMenuLayout])

  useLayoutEffect(() => {
    if (!open) return undefined
    const handleReposition = () => {
      setMenuLayout(computeMenuLayout())
    }
    window.addEventListener('resize', handleReposition)
    window.addEventListener('scroll', handleReposition, true)
    return () => {
      window.removeEventListener('resize', handleReposition)
      window.removeEventListener('scroll', handleReposition, true)
    }
  }, [open, computeMenuLayout])

  useEffect(() => {
    if (!open) return undefined
    const handlePointerDown = (event: MouseEvent) => {
      const target = event.target as Node
      if (
        containerRef.current?.contains(target) ||
        menuRef.current?.contains(target)
      ) {
        return
      }
      setOpen(false)
    }
    const handleKeyDown = (event: globalThis.KeyboardEvent) => {
      if (event.key === 'Escape') {
        event.stopPropagation()
        setOpen(false)
      }
    }
    document.addEventListener('mousedown', handlePointerDown)
    document.addEventListener('keydown', handleKeyDown, true)
    return () => {
      document.removeEventListener('mousedown', handlePointerDown)
      document.removeEventListener('keydown', handleKeyDown, true)
    }
  }, [open])

  const handleTriggerKeyDown = (event: KeyboardEvent<HTMLButtonElement>) => {
    if (disabled) return
    const currentIndex = chains.findIndex((chain) => chain.chainId === value)
    if (event.key === 'ArrowDown') {
      event.preventDefault()
      if (!open) {
        openMenu()
        return
      }
      const next = chains[(currentIndex + 1) % chains.length]
      onChange(next.chainId)
    } else if (event.key === 'ArrowUp') {
      event.preventDefault()
      if (!open) {
        openMenu()
        return
      }
      const prev = chains[(currentIndex - 1 + chains.length) % chains.length]
      onChange(prev.chainId)
    }
  }

  return (
    <div ref={containerRef} className="relative">
      <label id={labelId} htmlFor={id} className="mb-1.5 block text-xs font-medium uppercase tracking-wider text-content-secondary">
        {label}
      </label>
      <button
        ref={triggerRef}
        id={id}
        type="button"
        role="combobox"
        aria-labelledby={labelId}
        aria-controls={listboxId}
        aria-expanded={open}
        aria-haspopup="listbox"
        disabled={disabled}
        onClick={() => {
          if (open) {
            setOpen(false)
          } else {
            openMenu()
          }
        }}
        onKeyDown={handleTriggerKeyDown}
        className="flex min-h-11 w-full cursor-pointer items-center justify-between gap-2 border border-brand-border/30 bg-app-bg px-3 text-left text-sm font-medium text-content-primary transition-colors hover:border-brand-border/60 focus:border-brand-peach focus:outline-none disabled:cursor-not-allowed disabled:opacity-50"
      >
        <span className="flex min-w-0 items-center gap-2">
          <BridgeNetworkIcon chainId={selectedChain.chainId} size={20} />
          <span className="truncate">{selectedChain.shortName}</span>
        </span>
        <span
          aria-hidden="true"
          className={`material-symbols-outlined shrink-0 text-lg text-content-secondary transition-transform duration-150 motion-reduce:transition-none ${open ? 'rotate-180' : ''}`}
        >
          expand_more
        </span>
      </button>

      {isMenuMounted && menuLayout
        ? createPortal(
            <ul
              ref={menuRef}
              id={isMenuExiting ? undefined : listboxId}
              role={isMenuExiting ? undefined : 'listbox'}
              aria-hidden={isMenuExiting || undefined}
              aria-labelledby={isMenuExiting ? undefined : labelId}
              data-menu-placement={menuLayout.openUpward ? 'top' : 'bottom'}
              data-menu-state={isMenuExiting ? 'exiting' : 'open'}
              style={menuLayout.style}
              className={`${isMenuExiting ? 'popover-exit pointer-events-none' : 'popover-enter'} ${menuLayout.openUpward ? 'popover-enter-top' : 'popover-enter-bottom'} motion-reduce:animate-none overflow-y-auto border border-brand-border/40 bg-surface-panel py-1 shadow-xl`}
            >
              {chains.map((chain) => {
                const isSelected = chain.chainId === value
                return (
                  <li key={chain.chainId} role="option" aria-selected={isSelected}>
                    <button
                      type="button"
                      onClick={() => {
                        onChange(chain.chainId)
                        setOpen(false)
                      }}
                      className={[
                        'flex min-h-10 w-full cursor-pointer items-center justify-between gap-2 px-3 py-2 text-left text-sm transition-colors',
                        isSelected
                          ? 'bg-brand-orange/20 text-content-primary'
                          : 'text-content-secondary hover:bg-app-bg hover:text-content-primary',
                      ].join(' ')}
                    >
                      <span className="flex min-w-0 items-center gap-2.5">
                        <BridgeNetworkIcon chainId={chain.chainId} size={20} />
                        <span className="truncate font-medium text-content-primary">{chain.name}</span>
                      </span>
                      {(chain.badgeLabel ?? (chain.isSameChainSwap ? 'Swap' : undefined)) ? (
                        <span className="shrink-0 border border-brand-border/30 px-1.5 py-0.5 font-mono text-[10px] uppercase text-content-secondary">
                          {chain.badgeLabel ?? 'Swap'}
                        </span>
                      ) : null}
                    </button>
                  </li>
                )
              })}
            </ul>,
            menuLayout.portalTarget,
          )
        : null}
    </div>
  )
}
