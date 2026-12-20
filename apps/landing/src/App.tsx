import {
  Suspense,
  lazy,
  memo,
  useEffect,
  useRef,
  useState,
  type CSSProperties,
  type RefObject,
} from 'react'

const SolidityCodeBlock = lazy(() => import('./SolidityCodeBlock'))

const SITE_ORIGIN = 'https://plether.com'
const APP_URL = 'https://app.plether.com'
const SEPOLIA_APP_URL = 'https://app.sepolia.plether.com'
const DOCS_URL = 'https://docs.plether.com'
const ONCHAIN_EXIT_DOCS_URL = 'https://docs.plether.com/builders-and-reference/onchain-exit-guide'
const X_URL = 'https://x.com/plether_fi'
const DISCORD_URL = 'https://plether.com/discord'
const BLOG_URL = 'https://blog.plether.com/'
const CORE_REPO_URL = 'https://github.com/Plether-Fi/plether-core'
const MANIFESTO_URL = '/manifesto'
const MEDIA_KIT_URL = '/media-kit'
const AUDITS_URL = 'https://github.com/Plether-Fi/plether-core/tree/master/audits'
const STABLECOINS_URL = 'https://app.rwa.xyz/stablecoins'
const ECB_STABLECOIN_URL = 'https://x.com/ecb/status/2052644951427805440?s=20'
const PRIMITIVE_SCRUB_DISTANCE = 640
const PRIMITIVE_MOBILE_SCRUB_DISTANCE = 420
const TRUST_SLIDE_STEP_MIN = 420
const TRUST_SLIDE_STEP_MAX = 720
const TRUST_SLIDE_STEP_RATIO = 0.72
const TRUST_SLIDE_ACTIVATION_BIAS = 0.08
const EXPOSURE_REPLAY_IDLE_MS = 1000
const EXPOSURE_REPLAY_TRANSITION_MS = 2880
const EXPOSURE_REPLAY_REVERSE_PAUSE_MS = 1000
const PRIMITIVE_MOBILE_MEDIA = '(max-width: 680px)'
const REDUCED_MOTION_MEDIA = '(prefers-reduced-motion: reduce)'

type HeaderTheme = 'orange' | 'dark' | 'light'

export interface RouteMeta {
  title: string
  description: string
  canonicalUrl: string
  noindex?: boolean
}

export function normalizePathname(pathname: string): string {
  const withoutQuery = pathname.split(/[?#]/, 1)[0] || '/'
  if (withoutQuery === '/' || withoutQuery === '/index.html') {
    return '/'
  }
  const trimmed = withoutQuery.replace(/\/+$/, '')
  return trimmed === '' ? '/' : trimmed
}

export function getRouteMeta(pathname: string): RouteMeta {
  const normalized = normalizePathname(pathname)

  if (normalized === '/manifesto') {
    return {
      title: 'Manifesto — Plether',
      description:
        'Why we are building the permissionless, self-custodial, open-source onchain FX layer above dollar stablecoins.',
      canonicalUrl: `${SITE_ORIGIN}/manifesto`,
    }
  }

  if (normalized === '/media-kit') {
    return {
      title: 'Media Kit — Plether',
      description: 'Official Plether logos, logomarks, and brand colors.',
      canonicalUrl: `${SITE_ORIGIN}/media-kit`,
    }
  }

  if (normalized === '/exit') {
    return {
      title: 'Jurisdiction Notice & Onchain Exit — Plether',
      description:
        'The hosted Plether mainnet frontend does not serve restricted jurisdictions. Review direct onchain exit instructions or try the unrestricted Sepolia testnet app.',
      canonicalUrl: `${SITE_ORIGIN}/exit`,
      noindex: true,
    }
  }

  if (normalized !== '/') {
    return {
      title: 'Page Not Found — Plether',
      description: 'The requested page could not be found on Plether.',
      canonicalUrl: `${SITE_ORIGIN}/`,
      noindex: true,
    }
  }

  return {
    title: 'Plether.com - Trade & hedge dollar index perpetuals. Onchain.',
    description:
      'Trade and hedge dollar index perpetuals onchain with Plether. Immutable contracts, no ADL, MEV-resistant, settled in USDG.',
    canonicalUrl: `${SITE_ORIGIN}/`,
  }
}

const ALLOWED_ATTRIBUTION_SOURCES = new Set(['x_brand', 'x_founder', 'insights'])

function readAllowedAttributionSource(): string | undefined {
  if (typeof window === 'undefined') return undefined
  const raw = new URLSearchParams(window.location.search).get('src')?.trim().toLowerCase()
  return raw && ALLOWED_ATTRIBUTION_SOURCES.has(raw) ? raw : undefined
}

function appendAttributionSource(baseUrl: string, source: string | undefined): string {
  if (!source) return baseUrl
  const url = new URL(baseUrl)
  url.searchParams.set('src', source)
  return url.toString()
}

function useAttributedAppUrls(): { appUrl: string; sepoliaAppUrl: string } {
  const [source, setSource] = useState<string | undefined>(undefined)

  useEffect(() => {
    setSource(readAllowedAttributionSource())
  }, [])

  return {
    appUrl: appendAttributionSource(APP_URL, source),
    sepoliaAppUrl: appendAttributionSource(SEPOLIA_APP_URL, source),
  }
}

const MOBILE_MENU_ITEMS = [
  { href: APP_URL, label: 'Launch App', opensInNewWindow: true, firstParty: true, isMainApp: true },
  { href: X_URL, label: 'X', opensInNewWindow: true, firstParty: false, isMainApp: false },
  { href: DISCORD_URL, label: 'Discord', opensInNewWindow: true, firstParty: false, isMainApp: false },
  { href: BLOG_URL, label: 'Blog', opensInNewWindow: true, firstParty: true, isMainApp: false },
  { href: DOCS_URL, label: 'Read Docs', opensInNewWindow: true, firstParty: true, isMainApp: false },
  { href: MANIFESTO_URL, label: 'Manifesto', opensInNewWindow: false, firstParty: true, isMainApp: false },
  { href: AUDITS_URL, label: 'Audit Reports', opensInNewWindow: true, firstParty: false, isMainApp: false },
]

const TRUST_ITEMS = [
  {
    title: 'Open Source',
    description:
      'All Plether code—contracts, front-end, infrastructure—is open source under the AGPL license. Audit it, fork it, run your own interface.',
  },
  {
    title: 'No VC Funding',
    description:
      'Self-funded. No outside investors, no board seats, no insider token allocations waiting to unlock.',
  },
  {
    title: 'Immutable Contracts',
    description:
      'No upgradeable proxies. The deployed code cannot be modified by anyone. What you verify is what runs, permanently.',
  },
  {
    title: 'Passes Walkaway Test',
    description:
      'No off-chain dependencies, no maintenance. The protocol runs without the team, indefinitely.',
  },
  {
    title: 'No allowlist, no KYC',
    description:
      'No identity checks, no approvals, no geofencing at the contract level. Anyone with a wallet can enter and nothing can block your exit.',
  },
]

const MEDIA_ASSETS = [
  {
    label: 'Logotype',
    variant: 'logotype',
    downloadHref: '/logotype.svg',
    downloadName: 'plether-logotype.svg',
  },
  {
    label: 'Logo Lockup',
    variant: 'lockup',
  },
  {
    label: 'Logomark',
    variant: 'logomark',
    downloadHref: '/logomark.svg',
    downloadName: 'plether-logomark.svg',
  },
] as const

const MEDIA_COLORS = [
  {
    label: 'Primary Color',
    colors: [
      { value: 'var(--plether-orange)', code: '#FF512F' },
      { value: 'var(--plether-soft-orange)', code: '#FFAB96' },
    ],
  },
  {
    label: 'Accent Color',
    colors: [
      { value: 'var(--plether-yellow)', code: '#F7D977' },
      { value: '#f7e4b2', code: '#F7E4B2' },
    ],
  },
  {
    label: 'Dark Color',
    colors: [
      { value: 'var(--plether-ink)', code: '#250917' },
      { value: '#9a8890', code: '#9A8890' },
    ],
  },
] as const

function SkipLink() {
  return (
    <a className="skip-link" href="#main-content">
      Skip to main content
    </a>
  )
}

function Brand() {
  return (
    <a className="brand" href="/" aria-label="Plether home">
      <img className="brand__mark" src="/logomark.svg" alt="" width={211} height={211} decoding="async" />
      <img className="brand__type" src="/logotype.svg" alt="plether" width={297} height={77} decoding="async" />
    </a>
  )
}

function AnimatedFooterLogomark() {
  return (
    <svg
      aria-hidden="true"
      className="footer__mark footer-logomark"
      fill="none"
      viewBox="0 0 211 211"
      width="211"
      height="211"
      xmlns="http://www.w3.org/2000/svg"
    >
      <defs>
        <clipPath id="footer-logomark-center-clip">
          <rect height="64.82" width="64.86" x="73.13" y="72.82" />
        </clipPath>
      </defs>

      <g className="footer-logomark__mark">
        <circle className="footer-logomark__falling-circle footer-logomark__falling-circle--cream" cx="105.56" cy="105.23" r="28.85" />

        <rect className="footer-logomark__center-square" height="64.82" width="64.86" x="73.13" y="72.82" />

        <g clipPath="url(#footer-logomark-center-clip)">
          <circle className="footer-logomark__falling-circle footer-logomark__falling-circle--orange" cx="105.56" cy="105.23" r="28.85" />
        </g>

        <rect className="footer-logomark__square footer-logomark__square--top-left" height="64.82" width="64.85" x="0.28" y="0" />
        <rect className="footer-logomark__square footer-logomark__square--top-center" height="64.82" width="64.85" x="73.13" y="0" />
        <rect className="footer-logomark__square footer-logomark__square--top-right" height="64.82" width="64.86" x="145.98" y="0" />
        <rect className="footer-logomark__square footer-logomark__square--middle-left" height="64.82" width="64.86" x="0.27" y="72.82" />
        <rect className="footer-logomark__square footer-logomark__square--middle-right" height="64.82" width="64.86" x="145.98" y="72.82" />
        <rect className="footer-logomark__square footer-logomark__square--bottom-left" height="64.83" width="65.4" x="0" y="145.64" />
        <rect className="footer-logomark__square footer-logomark__square--bottom-center" height="64.83" width="64.86" x="73.13" y="145.64" />
        <rect className="footer-logomark__square footer-logomark__square--bottom-right" height="64.83" width="64.86" x="145.98" y="145.64" />
        <circle className="footer-logomark__bottom-right-dot" cx="178.41" cy="178.06" r="28.85" />
      </g>
    </svg>
  )
}

const FooterBrand = memo(function FooterBrand() {
  const brandRef = useRef<HTMLDivElement | null>(null)
  const [hasEnteredViewport, setHasEnteredViewport] = useState(false)

  useEffect(() => {
    if (hasEnteredViewport) {
      return
    }

    const brand = brandRef.current

    if (!brand) {
      return
    }

    if (!('IntersectionObserver' in window)) {
      setHasEnteredViewport(true)
      return
    }

    const observer = new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) {
          setHasEnteredViewport(true)
          observer.disconnect()
        }
      },
      { threshold: 0.2 },
    )

    observer.observe(brand)

    return () => observer.disconnect()
  }, [hasEnteredViewport])

  return (
    <div aria-hidden="true" className={`footer__brand${hasEnteredViewport ? ' footer__brand--visible' : ''}`} ref={brandRef}>
      <AnimatedFooterLogomark />
      <img
        className="footer__type"
        src="/logotype.svg"
        alt=""
        width={297}
        height={77}
        loading="lazy"
        decoding="async"
      />
    </div>
  )
})

function DividerDot() {
  return <span className="nav-dot" aria-hidden="true" />
}

const SiteFooter = memo(function SiteFooter({ footerRef }: { footerRef?: RefObject<HTMLElement | null> }) {
  return (
    <footer ref={footerRef} className="footer">
      <div className="footer__inner">
        <FooterBrand />
        <div className="footer__bottom">
          <p>© 2026 Plether Labs Limited</p>
          <nav className="footer__nav" aria-label="Footer navigation">
            <a href={X_URL} target="_blank" rel="noopener noreferrer">X</a>
            <DividerDot />
            <a href={DOCS_URL} target="_blank" rel="noopener">Docs</a>
            <DividerDot />
            <a href={MANIFESTO_URL}>Manifesto</a>
            <DividerDot />
            <a href={MEDIA_KIT_URL}>Media Kit</a>
            <DividerDot />
            <a href={AUDITS_URL} target="_blank" rel="noopener noreferrer">Audit Reports</a>
          </nav>
        </div>
      </div>
    </footer>
  )
})

const SiteHeader = memo(function SiteHeader({
  theme,
  headerRef,
  appUrl = APP_URL,
}: {
  theme: HeaderTheme
  headerRef: RefObject<HTMLElement | null>
  appUrl?: string
}) {
  const [isMenuOpen, setIsMenuOpen] = useState(false)
  const toggleButtonRef = useRef<HTMLButtonElement | null>(null)
  const closeButtonRef = useRef<HTMLButtonElement | null>(null)
  const dialogRef = useRef<HTMLDivElement | null>(null)

  useEffect(() => {
    if (!isMenuOpen) {
      return
    }

    const previousOverflow = document.body.style.overflow
    document.body.style.overflow = 'hidden'
    closeButtonRef.current?.focus()

    const handleKeyDown = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        setIsMenuOpen(false)
        return
      }

      if (event.key !== 'Tab' || !dialogRef.current) {
        return
      }

      const focusable = dialogRef.current.querySelectorAll<HTMLElement>(
        'a[href], button:not([disabled]), [tabindex]:not([tabindex="-1"])',
      )

      if (focusable.length === 0) {
        return
      }

      const first = focusable[0]
      const last = focusable[focusable.length - 1]

      if (event.shiftKey && document.activeElement === first) {
        event.preventDefault()
        last.focus()
      } else if (!event.shiftKey && document.activeElement === last) {
        event.preventDefault()
        first.focus()
      }
    }

    window.addEventListener('keydown', handleKeyDown)

    return () => {
      document.body.style.overflow = previousOverflow
      window.removeEventListener('keydown', handleKeyDown)
      toggleButtonRef.current?.focus()
    }
  }, [isMenuOpen])

  return (
    <>
      <header ref={headerRef} className={`site-header site-header--${theme}`}>
        <div className="site-header__inner">
          <Brand />
          <nav className="site-nav" aria-label="Primary navigation">
            <a href={X_URL} aria-label="Plether on X" target="_blank" rel="noopener noreferrer">X</a>
            <DividerDot />
            <a href={DISCORD_URL} target="_blank" rel="noopener noreferrer">Discord</a>
            <DividerDot />
            <a href={BLOG_URL} target="_blank" rel="noopener">Blog</a>
            <DividerDot />
            <a className="launch-button launch-button--nav" href={appUrl} target="_blank" rel="noopener">
              <span className="button-label">Launch App</span>
            </a>
          </nav>
          <button
            ref={toggleButtonRef}
            className="mobile-menu-toggle"
            type="button"
            aria-label="Open menu"
            aria-expanded={isMenuOpen}
            aria-controls="mobile-menu"
            onClick={() => setIsMenuOpen(true)}
          >
            <span />
            <span />
            <span />
          </button>
        </div>
      </header>

      {isMenuOpen ? (
        <div
          ref={dialogRef}
          className="mobile-menu"
          id="mobile-menu"
          role="dialog"
          aria-modal="true"
          aria-label="Mobile navigation"
        >
          <div className="mobile-menu__header">
            <Brand />
            <button
              ref={closeButtonRef}
              className="mobile-menu__close"
              type="button"
              aria-label="Close menu"
              onClick={() => setIsMenuOpen(false)}
            >
              <span />
              <span />
            </button>
          </div>
          <nav className="mobile-menu__nav" aria-label="Mobile navigation">
            {MOBILE_MENU_ITEMS.map((item) => (
              <a
                href={item.isMainApp ? appUrl : item.href}
                key={item.label}
                onClick={() => setIsMenuOpen(false)}
                target={item.opensInNewWindow ? '_blank' : undefined}
                rel={item.opensInNewWindow ? (item.firstParty ? 'noopener' : 'noopener noreferrer') : undefined}
              >
                {item.label}
              </a>
            ))}
          </nav>
          <div className="mobile-menu__bottom">
            <span className="mobile-menu__mark" aria-hidden="true" />
            <p>© 2026 Plether Labs Limited</p>
          </div>
        </div>
      ) : null}
    </>
  )
})

function SplitIllustration() {
  return (
    <div className="split-illustration" aria-hidden="true">
      <span className="split-illustration__circle split-illustration__circle--left" />
      <span className="split-illustration__circle split-illustration__circle--right" />
      <span className="split-illustration__side split-illustration__side--left">
        <span className="split-illustration__track">
          <span className="split-illustration__boxed">
            <span />
          </span>
        </span>
      </span>
      <span className="split-illustration__side split-illustration__side--right">
        <span className="split-illustration__track">
          <span className="split-illustration__boxed">
            <span />
          </span>
        </span>
      </span>
    </div>
  )
}

function SolvencyIllustration() {
  return (
    <div className="solvency-illustration" aria-hidden="true">
      {Array.from({ length: 4 }).map((_, index) => (
        <span className={`solvency-illustration__drop-dot solvency-illustration__drop-dot--${index + 1}`} key={`drop-dot-${index}`} />
      ))}
      {Array.from({ length: 9 }).map((_, index) => (
        <span className={`solvency-illustration__cell solvency-illustration__cell--${index + 1}`} key={index} />
      ))}
    </div>
  )
}

function CardBreak() {
  return (
    <>
      <br className="feature-card__desktop-break" />
      <span className="feature-card__mobile-space"> </span>
    </>
  )
}

const ExposureSection = memo(function ExposureSection({
  sectionRef,
  isActive,
}: {
  sectionRef: RefObject<HTMLElement | null>
  isActive: boolean
}) {
  const [isReversed, setIsReversed] = useState(false)

  useEffect(() => {
    if (!isActive) {
      setIsReversed(false)
      return
    }

    const reducedMotionQuery = window.matchMedia(REDUCED_MOTION_MEDIA)

    if (reducedMotionQuery.matches) {
      setIsReversed(false)
      return
    }

    let idleTimer: number | undefined
    let reverseTimer: number | undefined
    let reversePauseTimer: number | undefined
    let forwardTimer: number | undefined
    let isDisposed = false

    const queueReplay = (delayMs = EXPOSURE_REPLAY_IDLE_MS) => {
      idleTimer = window.setTimeout(() => {
        if (isDisposed) {
          return
        }

        setIsReversed(true)

        reverseTimer = window.setTimeout(() => {
          if (isDisposed) {
            return
          }

          reversePauseTimer = window.setTimeout(() => {
            if (isDisposed) {
              return
            }

            setIsReversed(false)

            forwardTimer = window.setTimeout(() => {
              if (!isDisposed) {
                queueReplay()
              }
            }, EXPOSURE_REPLAY_TRANSITION_MS)
          }, EXPOSURE_REPLAY_REVERSE_PAUSE_MS)
        }, EXPOSURE_REPLAY_TRANSITION_MS)
      }, delayMs)
    }

    setIsReversed(false)
    queueReplay(EXPOSURE_REPLAY_TRANSITION_MS + EXPOSURE_REPLAY_IDLE_MS)

    return () => {
      isDisposed = true
      window.clearTimeout(idleTimer)
      window.clearTimeout(reverseTimer)
      window.clearTimeout(reversePauseTimer)
      window.clearTimeout(forwardTimer)
    }
  }, [isActive])

  return (
    <section
      ref={sectionRef}
      className={`landing-section landing-section--exposure${isActive && !isReversed ? ' landing-section--exposure-active' : ''}`}
      aria-labelledby="exposure-title"
    >
      <div className="exposure">
        <h2 id="exposure-title">Macro exposure that fits your DeFi stack.</h2>
        <div className="feature-grid">
          <article className="feature-card">
            <div className="macro-illustration" aria-hidden="true">
              <img
                src="/illustration-grid.svg"
                alt=""
                width={360}
                height={360}
                loading="lazy"
                decoding="async"
              />
            </div>
            <h3>Macro exposure<CardBreak />without leaving DeFi</h3>
            <p>Settles in USDG. Self-custodial.<CardBreak />No KYC, no offchain backend.</p>
          </article>

          <article className="feature-card">
            <SplitIllustration />
            <h3>The dollar index,<CardBreak />tradeable onchain</h3>
            <p>Perp DEX for the dollar index.<CardBreak />Trade or hedge the dollar,<CardBreak />onchain.</p>
          </article>

          <article className="feature-card">
            <SolvencyIllustration />
            <h3>Built around solvency,<CardBreak />not extraction.</h3>
            <p>No ADL. No cascading<CardBreak />liquidations. MEV-resistant.<CardBreak />Predictable fees.</p>
          </article>
        </div>
      </div>
    </section>
  )
})

const SourceCodePlaceholder = (
  <pre className="source-code" aria-label="OrderRouter Solidity source">
    <code>Loading contract source…</code>
  </pre>
)

const SourceSection = memo(function SourceSection({
  sectionRef,
}: {
  sectionRef: RefObject<HTMLElement | null>
}) {
  const [shouldLoadSource, setShouldLoadSource] = useState(false)

  useEffect(() => {
    if (shouldLoadSource) {
      return
    }

    const section = sectionRef.current

    if (!section || !('IntersectionObserver' in window)) {
      setShouldLoadSource(true)
      return
    }

    const observer = new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) {
          setShouldLoadSource(true)
          observer.disconnect()
        }
      },
      { rootMargin: '600px 0px' },
    )

    observer.observe(section)

    return () => observer.disconnect()
  }, [sectionRef, shouldLoadSource])

  return (
    <section
      ref={sectionRef}
      className="landing-section landing-section--source"
      aria-labelledby="source-title"
    >
      <div className="source">
        <h2 id="source-title">See for yourself.</h2>
        <p>
          Every Plether contract is{' '}
          <a className="text-link" href={CORE_REPO_URL} target="_blank" rel="noopener noreferrer">
            open source
          </a>
          . Read it line by line.
        </p>
        <div className="source__card">
          {shouldLoadSource ? (
            <Suspense fallback={SourceCodePlaceholder}>
              <SolidityCodeBlock />
            </Suspense>
          ) : (
            SourceCodePlaceholder
          )}
        </div>
      </div>
    </section>
  )
})

function LandingPage() {
  const headerRef = useRef<HTMLElement | null>(null)
  const primitiveSectionRef = useRef<HTMLElement | null>(null)
  const primitiveMarkRef = useRef<HTMLDivElement | null>(null)
  const exposureSectionRef = useRef<HTMLElement | null>(null)
  const builtSectionRef = useRef<HTMLElement | null>(null)
  const trustSectionRef = useRef<HTMLElement | null>(null)
  const sourceSectionRef = useRef<HTMLElement | null>(null)
  const ctaSectionRef = useRef<HTMLElement | null>(null)
  const footerRef = useRef<HTMLElement | null>(null)

  const headerThemeRef = useRef<HeaderTheme>('orange')
  const isExposureActiveRef = useRef(false)
  const isBuiltActiveRef = useRef(false)
  const primitiveMarkProgressRef = useRef(0)
  const activeTrustSlideIndexRef = useRef(0)
  const isTrustSlideInitializedRef = useRef(false)

  const [headerTheme, setHeaderTheme] = useState<HeaderTheme>('orange')
  const { appUrl } = useAttributedAppUrls()
  const [isExposureAnimationActive, setIsExposureAnimationActive] = useState(false)
  const [isBuiltAnimationActive, setIsBuiltAnimationActive] = useState(false)
  const [activeTrustSlideIndex, setActiveTrustSlideIndex] = useState(0)
  const [trustMarkerSpinStep, setTrustMarkerSpinStep] = useState(0)

  useEffect(() => {
    const reducedMotionQuery = window.matchMedia(REDUCED_MOTION_MEDIA)
    const mobileQuery = window.matchMedia(PRIMITIVE_MOBILE_MEDIA)

    let headerHeight = 0
    let scrubDistance = PRIMITIVE_SCRUB_DISTANCE
    let trustScrollDistance = 1
    let primitiveTriggerY = 0
    let trustStart = 0
    let rafId = 0

    const clampProgress = (value: number) => Math.min(1, Math.max(0, value))
    const shouldReduceMotion = () => reducedMotionQuery.matches

    const setTrustSlide = (nextIndex: number) => {
      const clampedIndex = Math.min(TRUST_ITEMS.length - 1, Math.max(0, nextIndex))

      if (activeTrustSlideIndexRef.current === clampedIndex) {
        isTrustSlideInitializedRef.current = true
        return
      }

      activeTrustSlideIndexRef.current = clampedIndex
      setActiveTrustSlideIndex(clampedIndex)

      if (isTrustSlideInitializedRef.current) {
        setTrustMarkerSpinStep((step) => step + 1)
      } else {
        isTrustSlideInitializedRef.current = true
      }
    }

    const setPrimitiveProgress = (nextProgress: number) => {
      const clampedProgress = clampProgress(nextProgress)

      if (Math.abs(primitiveMarkProgressRef.current - clampedProgress) < 0.001) {
        return
      }

      primitiveMarkProgressRef.current = clampedProgress
      primitiveMarkRef.current?.style.setProperty('--primitive-mark-progress', clampedProgress.toFixed(4))
    }

    // Only mutate :root layout custom properties on mount/resize/media changes (never on scroll).
    const updateLayoutMetrics = () => {
      headerHeight = headerRef.current?.offsetHeight ?? 0
      scrubDistance = mobileQuery.matches ? PRIMITIVE_MOBILE_SCRUB_DISTANCE : PRIMITIVE_SCRUB_DISTANCE

      const visibleViewportHeight = window.innerHeight - headerHeight
      const trustSlideStep = Math.min(
        TRUST_SLIDE_STEP_MAX,
        Math.max(TRUST_SLIDE_STEP_MIN, visibleViewportHeight * TRUST_SLIDE_STEP_RATIO),
      )
      trustScrollDistance = shouldReduceMotion() ? 1 : (TRUST_ITEMS.length - 1) * trustSlideStep

      document.documentElement.style.setProperty('--site-header-height', `${headerHeight}px`)
      document.documentElement.style.setProperty('--primitive-scroll-space', shouldReduceMotion() ? '0px' : `${scrubDistance}px`)
      document.documentElement.style.setProperty(
        '--trust-scroll-space',
        shouldReduceMotion() ? '0px' : `${(TRUST_ITEMS.length - 1) * trustSlideStep}px`,
      )

      primitiveTriggerY = (primitiveSectionRef.current?.offsetTop ?? 0) - headerHeight
      trustStart = (trustSectionRef.current?.offsetTop ?? 0) - headerHeight
    }

    const updateScrollState = () => {
      rafId = 0

      if (!headerRef.current) {
        return
      }

      const scrollY = window.scrollY

      if (shouldReduceMotion()) {
        setPrimitiveProgress(scrollY >= primitiveTriggerY ? 1 : 0)
      } else {
        setPrimitiveProgress((scrollY - primitiveTriggerY) / scrubDistance)
      }

      const sections = [
        { ref: primitiveSectionRef, theme: 'dark' as const },
        { ref: exposureSectionRef, theme: 'light' as const },
        { ref: builtSectionRef, theme: 'light' as const },
        { ref: trustSectionRef, theme: 'orange' as const },
        { ref: sourceSectionRef, theme: 'light' as const },
        { ref: ctaSectionRef, theme: 'light' as const },
        { ref: footerRef, theme: 'orange' as const },
      ]

      let nextTheme: HeaderTheme = 'orange'

      for (let index = sections.length - 1; index >= 0; index -= 1) {
        const section = sections[index]

        if (section.ref.current && section.ref.current.getBoundingClientRect().top <= headerHeight + 1) {
          nextTheme = section.theme
          break
        }
      }

      if (headerThemeRef.current !== nextTheme) {
        headerThemeRef.current = nextTheme
        setHeaderTheme(nextTheme)
      }

      const exposureRect = exposureSectionRef.current?.getBoundingClientRect()
      const nextExposureActive = Boolean(
        exposureRect && exposureRect.top <= headerHeight + 1 && exposureRect.bottom > headerHeight,
      )

      if (isExposureActiveRef.current !== nextExposureActive) {
        isExposureActiveRef.current = nextExposureActive
        setIsExposureAnimationActive(nextExposureActive)
      }

      const nextBuiltActive =
        (builtSectionRef.current?.getBoundingClientRect().top ?? Number.POSITIVE_INFINITY) <= headerHeight + 1

      if (isBuiltActiveRef.current !== nextBuiltActive) {
        isBuiltActiveRef.current = nextBuiltActive
        setIsBuiltAnimationActive(nextBuiltActive)
      }

      const trustSection = trustSectionRef.current

      if (!trustSection) {
        setTrustSlide(0)
        return
      }

      const trustRect = trustSection.getBoundingClientRect()
      const trustEnd = trustStart + trustScrollDistance

      if (scrollY < trustStart) {
        setTrustSlide(0)
        return
      }

      if (trustRect.bottom <= headerHeight) {
        setTrustSlide(TRUST_ITEMS.length - 1)
        return
      }

      const trustProgress = clampProgress((scrollY - trustStart) / Math.max(1, trustEnd - trustStart))
      const activeTrustIndex = Math.round(trustProgress * (TRUST_ITEMS.length - 1) + TRUST_SLIDE_ACTIVATION_BIAS)
      setTrustSlide(activeTrustIndex)
    }

    const scheduleScrollUpdate = () => {
      if (rafId !== 0) {
        return
      }
      rafId = window.requestAnimationFrame(updateScrollState)
    }

    const handleResizeOrMediaChange = () => {
      updateLayoutMetrics()
      scheduleScrollUpdate()
    }

    updateLayoutMetrics()
    updateScrollState()

    window.addEventListener('scroll', scheduleScrollUpdate, { passive: true })
    window.addEventListener('resize', handleResizeOrMediaChange, { passive: true })
    reducedMotionQuery.addEventListener('change', handleResizeOrMediaChange)
    mobileQuery.addEventListener('change', handleResizeOrMediaChange)

    return () => {
      if (rafId !== 0) {
        window.cancelAnimationFrame(rafId)
      }
      window.removeEventListener('scroll', scheduleScrollUpdate)
      window.removeEventListener('resize', handleResizeOrMediaChange)
      reducedMotionQuery.removeEventListener('change', handleResizeOrMediaChange)
      mobileQuery.removeEventListener('change', handleResizeOrMediaChange)
      document.documentElement.style.removeProperty('--site-header-height')
      document.documentElement.style.removeProperty('--primitive-scroll-space')
      document.documentElement.style.removeProperty('--trust-scroll-space')
    }
  }, [])

  return (
    <>
      <SkipLink />
      <SiteHeader theme={headerTheme} headerRef={headerRef} appUrl={appUrl} />
      <main id="main-content" className="landing-page">
        <section className="landing-section landing-section--hero">
          <div className="hero" aria-labelledby="hero-title">
            <div className="hero__copy">
              <h1 id="hero-title">Trade &amp; hedge<br />dollar index<br className="mobile-only-break" /> perpetuals.</h1>
            </div>

            <div className="hero__bottom">
              <div className="hero__actions">
                <p>Immutable contracts.<br />No ADL. MEV-resistant.<br />Settled in USDG.</p>
                <div className="button-row">
                  <a className="launch-button" href={appUrl} target="_blank" rel="noopener">
                    <span className="button-label">Launch App</span>
                  </a>
                  <a className="docs-button" href={DOCS_URL} target="_blank" rel="noopener">
                    <span className="button-label">Read Docs</span>
                  </a>
                </div>
              </div>

              <p className="onchain-word">Onchain.</p>
            </div>
          </div>
        </section>

        <section
          ref={primitiveSectionRef}
          className="landing-section landing-section--primitive"
          aria-labelledby="primitive-title"
        >
          <div className="primitive">
            <div
              ref={primitiveMarkRef}
              className="primitive__mark"
              style={{ '--primitive-mark-progress': 0 } as CSSProperties}
              aria-hidden="true"
            >
              <span />
            </div>
            <h2 id="primitive-title">The dollar&apos;s missing primitive.</h2>
            <p>
              The dollar is the most-used asset in DeFi and the most-traded asset in global macro, but it has no onchain primitive for taking a position on it. Traders can&apos;t trade it. Holders can&apos;t hedge it. Now you can.
            </p>
          </div>
        </section>

        <ExposureSection sectionRef={exposureSectionRef} isActive={isExposureAnimationActive} />

        <section
          ref={builtSectionRef}
          className={`landing-section landing-section--built${isBuiltAnimationActive ? ' landing-section--built-active' : ''}`}
          aria-labelledby="built-title"
        >
          <div className="built">
            <h2 id="built-title">Plether is built different</h2>
            <div className="principle-grid">
              <article className="principle-card">
                <span className="principle-card__dot" aria-hidden="true"><span /></span>
                <h3>Tailor made for FX markets.</h3>
                <p>The dollar index oracle updates Monday to Friday during FX market hours. No stale prices, no weekend gap risk.</p>
              </article>

              <article className="principle-card">
                <span className="principle-card__dot" aria-hidden="true"><span /></span>
                <h3>Your winning trades stay yours.</h3>
                <p>Maximum payouts are guaranteed at entry. No Auto-Deleverage. No socialized losses.</p>
              </article>

              <article className="principle-card">
                <span className="principle-card__dot" aria-hidden="true"><span /></span>
                <h3>No front-running. Ever.</h3>
                <p>Orders commit without a price. A keeper reveals them at the oracle. Passive value extraction is impossible by design.</p>
              </article>

              <article className="principle-card">
                <span className="principle-card__dot" aria-hidden="true"><span /></span>
                <h3>Hold positions without bleeding fees.</h3>
                <p>Carry fee proportional to leverage, not a variable funding rate. Predictable cost, no surprises.</p>
              </article>
            </div>
          </div>
        </section>

        <section
          ref={trustSectionRef}
          className="landing-section landing-section--trust"
          aria-labelledby="trust-title"
        >
          <div className="trust">
            <span className={`trust__marker${trustMarkerSpinStep === 0 ? '' : ' trust__marker--value-step'}`} aria-hidden="true">
              <span key={`trust-marker-top-${trustMarkerSpinStep}`} />
            </span>
            <h2 id="trust-title" className="sr-only">Plether trust guarantees</h2>
            <div className="trust-slide-stage" role="list">
              {TRUST_ITEMS.map((item, index) => {
                const titleId = `trust-title-${index}`
                const slideOffset = index - activeTrustSlideIndex
                const isActive = activeTrustSlideIndex === index
                const slideState = slideOffset < 0 ? 'previous' : slideOffset > 0 ? 'next' : 'active'

                return (
                  <div
                    className={`trust-slide trust-slide--${slideState}`}
                    role="listitem"
                    key={item.title}
                    aria-hidden={!isActive}
                    style={{ '--trust-slide-offset': slideOffset } as CSSProperties}
                  >
                    <h3 className="trust-slide__title" id={titleId}>
                      {item.title}
                    </h3>
                    <p className="trust-slide__description" aria-labelledby={titleId}>{item.description}</p>
                  </div>
                )
              })}
            </div>
            <span
              className={`trust__marker trust__marker--bottom${trustMarkerSpinStep === 0 ? '' : ' trust__marker--value-step'}`}
              aria-hidden="true"
            >
              <span key={`trust-marker-bottom-${trustMarkerSpinStep}`} />
            </span>
          </div>
        </section>

        <SourceSection sectionRef={sourceSectionRef} />

        <section
          ref={ctaSectionRef}
          className="landing-section landing-section--cta"
          aria-labelledby="cta-title"
        >
          <div className="cta">
            <h2 id="cta-title">
              Onchain FX starts{' '}
              <a className="cta__title-link" href={MANIFESTO_URL}>
                here.
              </a>
            </h2>
            <a className="launch-button cta__button" href={appUrl} target="_blank" rel="noopener">
              <span className="button-label">Launch App</span>
            </a>
          </div>

          <SiteFooter footerRef={footerRef} />
        </section>
      </main>
    </>
  )
}

function ManifestoPage() {
  const headerRef = useRef<HTMLElement | null>(null)
  const { appUrl } = useAttributedAppUrls()

  return (
    <div className="manifesto-shell">
      <SkipLink />
      <SiteHeader theme="light" headerRef={headerRef} appUrl={appUrl} />
      <main id="main-content" className="manifesto-page" aria-labelledby="manifesto-title">
        <article className="manifesto">
          <h1 id="manifesto-title">Manifesto</h1>
          <div className="manifesto__copy">
            <p>
              We believe USD stablecoins already won.{' '}
              <a href={STABLECOINS_URL} target="_blank" rel="noopener noreferrer">99% of stablecoins are in dollars</a>
              . Even the ECB isn&apos;t trying to compete—Christine Lagarde called stablecoins{' '}
              <a href={ECB_STABLECOIN_URL} target="_blank" rel="noopener noreferrer">&quot;not an efficient way to strengthen the international role of the euro.&quot;</a>{' '}
              Stablecoins became the working balance sheet of onchain finance. That balance sheet is dollars.
            </p>
            <p>That doesn&apos;t make the dollar fair. It makes it dominant.</p>
            <p>We&apos;ve watched what happens when you treat dominant money as safe money. Japanese dollar holders lost half their yen purchasing power after the 1985 Plaza Accord. European dollar holders lost 45% of their euro purchasing power during the 2002–2008 DXY collapse. We lived outside the US in 2025, when the dollar index fell 10% and our USDC stayed flat while our rent cost 10% more.</p>
            <p>This isn&apos;t a case against the dollar. The point is that holding any currency you don&apos;t spend is a position, whether you opted in or not.</p>
            <p>We want to give people the tools to hold the dollar without being silently long it. No investors, no rent-seeking roadmap.</p>
            <p>The permissionless, self-custodial, and open-source layer above dollar stablecoins does not yet exist onchain. We are building it. The first instrument is a dollar index. One position to hedge or trade the dollar, powered by the largest stablecoin liquidity. Onchain FX starts here.</p>
          </div>
        </article>
      </main>
      <SiteFooter />
    </div>
  )
}

function MediaAssetPreview({ asset }: { asset: (typeof MEDIA_ASSETS)[number] }) {
  const preview = (
    <div className="media-kit-preview media-kit-preview--brand">
      {asset.variant === 'logotype' ? (
        <img className="media-kit-preview__logotype" src="/logotype.svg" alt="Plether logotype" width={297} height={77} decoding="async" />
      ) : null}
      {asset.variant === 'lockup' ? (
        <span className="media-kit-preview__lockup">
          <img className="media-kit-preview__logomark" src="/logomark.svg" alt="" width={211} height={211} decoding="async" />
          <img className="media-kit-preview__lockup-type" src="/logotype.svg" alt="Plether logo lockup" width={297} height={77} decoding="async" />
        </span>
      ) : null}
      {asset.variant === 'logomark' ? (
        <img className="media-kit-preview__mark-only" src="/logomark.svg" alt="Plether logomark" width={211} height={211} decoding="async" />
      ) : null}
    </div>
  )

  if ('downloadHref' in asset) {
    return (
      <a
        className="media-kit-preview-link"
        href={asset.downloadHref}
        download={asset.downloadName}
        aria-label={`Download ${asset.label} SVG`}
        title={`Download ${asset.label} SVG`}
      >
        {preview}
      </a>
    )
  }

  return preview
}

function MediaKitPage() {
  const headerRef = useRef<HTMLElement | null>(null)
  const { appUrl } = useAttributedAppUrls()

  return (
    <div className="media-kit-shell">
      <SkipLink />
      <SiteHeader theme="light" headerRef={headerRef} appUrl={appUrl} />
      <main id="main-content" className="media-kit-page" aria-labelledby="media-kit-title">
        <section className="media-kit">
          <h1 id="media-kit-title">Media kit</h1>

          <div className="media-kit__asset-grid">
            {MEDIA_ASSETS.map((asset) => (
              <article className={`media-kit-item media-kit-item--${asset.variant}`} key={asset.label}>
                <MediaAssetPreview asset={asset} />
                <h2>{asset.label}</h2>
              </article>
            ))}
          </div>

          <div className="media-kit__divider" aria-hidden="true" />

          <div className="media-kit__color-grid">
            {MEDIA_COLORS.map((colorGroup) => (
              <article className="media-kit-item media-kit-item--color" key={colorGroup.label}>
                <div
                  className="media-kit-preview media-kit-preview--color"
                  style={{ background: colorGroup.colors[1].value } as CSSProperties}
                >
                  {colorGroup.colors.map((color) => (
                    <span
                      className="media-kit-color-swatch"
                      style={{ background: color.value }}
                      key={color.code}
                      tabIndex={0}
                      aria-label={`${colorGroup.label} ${color.code}`}
                    >
                      <span className="media-kit-color-code">{color.code}</span>
                    </span>
                  ))}
                </div>
                <h2>{colorGroup.label}</h2>
              </article>
            ))}
          </div>
        </section>
      </main>
      <SiteFooter />
    </div>
  )
}

function ExitPage() {
  const headerRef = useRef<HTMLElement | null>(null)
  const { appUrl, sepoliaAppUrl } = useAttributedAppUrls()

  return (
    <div className="manifesto-shell">
      <SkipLink />
      <SiteHeader theme="light" headerRef={headerRef} appUrl={appUrl} />
      <main id="main-content" className="exit-page" aria-labelledby="exit-title">
        <article className="exit">
          <p className="exit__eyebrow">Restricted Jurisdiction Notice</p>
          <h1 id="exit-title">This frontend is not available in your region.</h1>
          <div className="exit__copy">
            <p>
              The hosted Plether mainnet application (<strong>app.plether.com</strong>) and API operated by
              Plether Labs Limited do not serve users located in or residents of restricted jurisdictions:
            </p>
            <ul className="exit__list">
              <li>
                <strong>Restricted regulatory jurisdictions:</strong> the United States (including Puerto Rico,
                the U.S. Virgin Islands, Guam, American Samoa, the Northern Mariana Islands, and U.S. Minor
                Outlying Islands), the United Kingdom, Canada, and the British Virgin Islands.
              </li>
              <li>
                <strong>Sanctioned territories:</strong> Cuba, Iran, North Korea (DPRK), Russia, Belarus,
                Myanmar (Burma), Syria, and the Crimea, Sevastopol, Donetsk, Luhansk, Kherson, and
                Zaporizhzhia regions of Ukraine.
              </li>
            </ul>
            <p>
              Using VPNs, proxies, or other technical workarounds to circumvent geographic restrictions is
              prohibited under our Terms of Service.
            </p>
            <p>
              Plether&rsquo;s core smart contracts on Arbitrum One are permissionless and self-custodial. If
              you already hold an open position, Margin Account balance, or LP vault shares, you can manage or
              exit your position directly onchain outside of the hosted frontend. If you want to explore how
              Plether works without real funds, the Arbitrum Sepolia testnet trading app is open with no
              geographic restrictions.
            </p>
          </div>

          <div className="exit__actions" aria-label="Available options">
            <a
              className="exit-button exit-button--primary"
              href={sepoliaAppUrl}
              target="_blank"
              rel="noopener"
            >
              <span className="button-label">Launch Testnet</span>
            </a>
            <a
              className="exit-button exit-button--secondary"
              href={ONCHAIN_EXIT_DOCS_URL}
              target="_blank"
              rel="noopener"
            >
              <span className="button-label">Onchain Exit Guide</span>
            </a>
          </div>

          <p className="exit__meta">
            The Sepolia testnet app uses test USDG with no real-world value. If you believe your location was
            misidentified, contact{' '}
            <a href="mailto:contact@plether.com">contact@plether.com</a>.
          </p>
        </article>
      </main>
      <SiteFooter />
    </div>
  )
}

function NotFoundPage() {
  const headerRef = useRef<HTMLElement | null>(null)
  const { appUrl } = useAttributedAppUrls()

  return (
    <div className="manifesto-shell">
      <SkipLink />
      <SiteHeader theme="light" headerRef={headerRef} appUrl={appUrl} />
      <main id="main-content" className="not-found-page" aria-labelledby="not-found-title">
        <section className="not-found">
          <p className="not-found__code">404</p>
          <h1 id="not-found-title">Page not found.</h1>
          <p className="not-found__copy">The page you are looking for does not exist or has moved.</p>
          <a className="launch-button cta__button" href="/">
            <span className="button-label">Back to Home</span>
          </a>
        </section>
      </main>
      <SiteFooter />
    </div>
  )
}

export function App({ pathname }: { pathname?: string }) {
  const resolvedPathname = normalizePathname(
    pathname ?? (typeof window !== 'undefined' ? window.location.pathname : '/'),
  )

  if (resolvedPathname === '/') {
    return <LandingPage />
  }

  if (resolvedPathname === '/manifesto') {
    return <ManifestoPage />
  }

  if (resolvedPathname === '/media-kit') {
    return <MediaKitPage />
  }

  if (resolvedPathname === '/exit') {
    return <ExitPage />
  }

  return <NotFoundPage />
}
