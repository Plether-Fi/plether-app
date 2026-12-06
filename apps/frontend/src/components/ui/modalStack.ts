interface ModalStackEntry {
  id: string
  getOverlay: () => HTMLElement | null
  inertBackground: boolean
}

interface SavedInertState {
  ariaHidden: string | null
  wasInert: boolean
}

const stack: ModalStackEntry[] = []
const listeners = new Set<() => void>()
const savedInert = new Map<Element, SavedInertState>()
let savedBodyOverflow: string | null = null

function notify() {
  listeners.forEach((listener) => { listener() })
}

function syncBodyScroll() {
  if (typeof document === 'undefined') return
  if (stack.length > 0) {
    if (savedBodyOverflow === null) {
      savedBodyOverflow = document.body.style.overflow
      document.body.style.overflow = 'hidden'
    }
  } else if (savedBodyOverflow !== null) {
    document.body.style.overflow = savedBodyOverflow
    savedBodyOverflow = null
  }
}

function restoreElementInert(element: Element, state: SavedInertState) {
  if (state.ariaHidden === null) {
    element.removeAttribute('aria-hidden')
  } else {
    element.setAttribute('aria-hidden', state.ariaHidden)
  }
  if (!state.wasInert) {
    element.removeAttribute('inert')
  }
}

function syncInertBackground() {
  if (typeof document === 'undefined') return

  const topEntry = stack.at(-1)
  const shouldInert = topEntry?.inertBackground === true
  const activeOverlay = shouldInert ? topEntry.getOverlay() : null

  if (!shouldInert || !activeOverlay) {
    savedInert.forEach((state, element) => {
      if (element.isConnected) {
        restoreElementInert(element, state)
      }
    })
    savedInert.clear()
    return
  }

  // Restore any previously inerted element that is now the active overlay or disconnected.
  for (const [element, state] of Array.from(savedInert.entries())) {
    if (!element.isConnected) {
      savedInert.delete(element)
      continue
    }
    if (element === activeOverlay || element.contains(activeOverlay)) {
      restoreElementInert(element, state)
      savedInert.delete(element)
    }
  }

  // Mark all other direct children of document.body as aria-hidden + inert.
  for (const child of Array.from(document.body.children)) {
    if (child === activeOverlay || child.contains(activeOverlay)) continue
    if (!savedInert.has(child)) {
      savedInert.set(child, {
        ariaHidden: child.getAttribute('aria-hidden'),
        wasInert: child.hasAttribute('inert'),
      })
    }
    child.setAttribute('aria-hidden', 'true')
    child.setAttribute('inert', '')
  }
}

export function registerModalLayer(entry: ModalStackEntry): () => void {
  const existingIndex = stack.findIndex((item) => item.id === entry.id)
  if (existingIndex !== -1) {
    stack.splice(existingIndex, 1)
  }
  stack.push(entry)
  syncBodyScroll()
  syncInertBackground()
  notify()

  return () => {
    const index = stack.findIndex((item) => item.id === entry.id)
    if (index === -1) return
    stack.splice(index, 1)
    syncBodyScroll()
    syncInertBackground()
    notify()
  }
}

export function updateModalLayer(id: string, patch: Partial<Pick<ModalStackEntry, 'inertBackground'>>) {
  const entry = stack.find((item) => item.id === id)
  if (!entry) return
  if (patch.inertBackground !== undefined) {
    entry.inertBackground = patch.inertBackground
  }
  syncInertBackground()
}

export function isTopModalLayer(id: string): boolean {
  return stack.at(-1)?.id === id
}

export function getModalLayerZIndex(id: string): number {
  const index = stack.findIndex((item) => item.id === id)
  return 50 + Math.max(0, index) * 10
}

export function subscribeModalStack(listener: () => void): () => void {
  listeners.add(listener)
  return () => {
    listeners.delete(listener)
  }
}
