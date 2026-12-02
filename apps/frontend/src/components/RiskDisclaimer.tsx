import { useState } from 'react'
import { Link, useLocation } from 'react-router-dom'
import { hasAcceptedCurrentLegal, useSettingsStore } from '../stores/settingsStore'
import { Button, Modal } from './ui'

const LEGAL_PATHS = new Set(['/terms', '/privacy', '/risk'])

export function RiskDisclaimer() {
  const location = useLocation()
  const legalAccepted = useSettingsStore(hasAcceptedCurrentLegal)
  const analyticsConsent = useSettingsStore((s) => s.analyticsConsent)
  const acceptRisk = useSettingsStore((s) => s.acceptRisk)
  const setAnalyticsConsent = useSettingsStore((s) => s.setAnalyticsConsent)
  const [checked, setChecked] = useState(false)
  const [analyticsOptIn, setAnalyticsOptIn] = useState(analyticsConsent === 'granted')

  const isLegalRoute = LEGAL_PATHS.has(location.pathname)
  const isOpen = !legalAccepted && !isLegalRoute

  function handleProceed() {
    if (!checked) return
    acceptRisk()
    setAnalyticsConsent(analyticsOptIn ? 'granted' : 'denied')
  }

  return (
    <Modal
      isOpen={isOpen}
      onClose={() => { /* Non-dismissible until the user affirms the legal terms. */ }}
      title="Legal Notice & Risk Acknowledgment"
      size="lg"
      showCloseButton={false}
      closeOnBackdrop={false}
      closeOnEscape={false}
      bodyClassName="p-0"
      footer={
        <div className="space-y-3">
          <label className="flex min-h-11 cursor-pointer items-start gap-3 text-sm text-content-secondary">
            <input
              type="checkbox"
              checked={checked}
              onChange={(e) => {
                setChecked(e.target.checked)
              }}
              className="mt-1 h-4 w-4 shrink-0 accent-brand-orange"
            />
            <span>
              I have read and agree to the{' '}
              <Link to="/terms" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
                Terms of Service
              </Link>{' '}
              (including binding BVI IAC arbitration and class-action waiver),{' '}
              <Link to="/privacy" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
                Privacy Policy
              </Link>
              , and{' '}
              <Link to="/risk" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
                Risk Disclosure
              </Link>
              , and confirm I am not in a restricted jurisdiction or using a VPN/proxy to circumvent restrictions.
            </span>
          </label>
          <label className="flex cursor-pointer items-start gap-3 text-xs text-content-secondary/90">
            <input
              type="checkbox"
              checked={analyticsOptIn}
              onChange={(e) => {
                setAnalyticsOptIn(e.target.checked)
              }}
              className="mt-0.5 h-4 w-4 shrink-0 accent-brand-orange"
            />
            <span>
              Optional: allow cookie-free analytics, sanitized crash diagnostics, and sampled masked session replay via PostHog EU Cloud. You can change this anytime in our Privacy Policy.
            </span>
          </label>
          <Button
            type="button"
            variant="danger"
            onClick={handleProceed}
            disabled={!checked}
            className="w-full"
          >
            Accept &amp; Proceed
          </Button>
        </div>
      }
    >
      <div className="space-y-4 panel-padding text-sm text-content-secondary">
        <p>
          Plether is a non-custodial interface operated by Plether Labs Limited (British Virgin Islands)
          for interacting with Plether Perps and USDG Liquidity Vaults on Arbitrum One. Before using this
          interface, review and acknowledge the following:
        </p>

        <div className="space-y-3">
          <div>
            <h3 className="font-medium text-content-primary">Leveraged Perpetuals &amp; Full-Liquidation Risk</h3>
            <p>
              Trading plDXY perpetuals involves high leverage, continuous 24/7 carry, binding delayed
              FIFO execution, uncapped close-order slippage on UI TP/SL triggers, a 20&times; maintenance
              margin jump (0.10% to 2.00%) during FX market-close windows, and full liquidation with total
              loss of assigned collateral. Winning payouts may settle as delayed senior trader claims.
            </p>
          </div>

          <div>
            <h3 className="font-medium text-content-primary">Liquidity Provider (Senior &amp; Junior) Risk</h3>
            <p>
              Senior (psLP) and Junior (pjLP) vault deposits underwrite trader payouts and bad debt. Neither
              principal nor yield is guaranteed; Junior absorbs first losses and both tranches can be wiped out
              or experience delayed hourly withdrawals.
            </p>
          </div>

          <div>
            <h3 className="font-medium text-content-primary">Smart Contracts, Smart Accounts &amp; Pending Audit</h3>
            <p>
              Core Perps and Vault contracts are non-upgradeable, while your Kernel v4 Trading Account is a
              UUPS proxy upgradeable solely by your owner wallet (never by Plether Labs). A formal production
              security audit report is currently pending. Gas sponsorship, keepers, and TP/SL workers are
              best-effort services with no uptime guarantee.
            </p>
          </div>

          <div>
            <h3 className="font-medium text-content-primary">Restricted Jurisdictions &amp; No Financial Advice</h3>
            <p>
              This interface is unavailable to persons in comprehensively sanctioned territories (including
              Cuba, Iran, North Korea, Russia, Belarus, Myanmar, Syria, and occupied regions of Ukraine) or
              restricted regulatory jurisdictions (including the United States and its territories, the United
              Kingdom, Canada, and the British Virgin Islands). VPN or proxy circumvention is prohibited.
              Nothing on this site constitutes financial, investment, legal, or tax advice.
            </p>
          </div>
        </div>

        <p className="text-xs text-content-secondary/80">
          You may read our full{' '}
          <Link to="/terms" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Terms of Service
          </Link>
          ,{' '}
          <Link to="/privacy" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Privacy Policy
          </Link>
          , and{' '}
          <Link to="/risk" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Risk Disclosure
          </Link>{' '}
          before accepting.
        </p>
      </div>
    </Modal>
  )
}
