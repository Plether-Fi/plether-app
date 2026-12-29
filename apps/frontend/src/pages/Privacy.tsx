import { useEffect } from 'react'
import { useLocation } from 'react-router-dom'
import { Button } from '../components/ui/Button'
import { useSettingsStore } from '../stores/settingsStore'

export function Privacy() {
  const location = useLocation()
  const analyticsConsent = useSettingsStore((s) => s.analyticsConsent)
  const setAnalyticsConsent = useSettingsStore((s) => s.setAnalyticsConsent)

  useEffect(() => {
    if (location.hash === '#privacy-preferences') {
      document.getElementById('privacy-preferences')?.scrollIntoView({ behavior: 'smooth', block: 'start' })
    }
  }, [location.hash])

  const analyticsStatusLabel =
    analyticsConsent === 'granted'
      ? 'Enabled (opted in)'
      : analyticsConsent === 'denied'
        ? 'Disabled (opted out)'
        : 'Disabled (default until you opt in)'

  return (
    <div className="page-stack max-w-3xl mx-auto text-sm text-content-secondary leading-relaxed">
      <div>
        <h1 className="text-2xl font-bold text-content-primary mb-2">Privacy Policy</h1>
        <p className="text-xs text-content-secondary/70">Last updated: December 2026</p>
      </div>

      <p>
        This Privacy Policy explains how{' '}
        <span className="text-content-primary font-medium">Plether Labs Limited</span>, a company incorporated
        in the British Virgin Islands (&ldquo;Plether Labs&rdquo;, &ldquo;we&rdquo;, &ldquo;us&rdquo;, or
        &ldquo;our&rdquo;), collects, uses, stores, and shares information when you use our hosted interfaces
        and services, including <span className="text-content-primary">app.plether.com</span>,{' '}
        <span className="text-content-primary">plether.com</span>,{' '}
        <span className="text-content-primary">insights.plether.com</span>,{' '}
        <span className="text-content-primary">docs.plether.com</span>, and{' '}
        <span className="text-content-primary">api.plether.com</span> (collectively, the &ldquo;Services&rdquo;).
      </p>
      <p>
        Plether Labs Limited is the data controller for personal data processed under this Policy in accordance
        with the <span className="text-content-primary">British Virgin Islands Data Protection Act, 2021 (DPA)</span>{' '}
        and, where applicable to international users, the EU/UK GDPR and CCPA/CPRA. You can reach us regarding
        any privacy matter at{' '}
        <a
          href="mailto:contact@plether.com"
          className="text-brand-peach underline underline-offset-4 hover:text-content-primary"
        >
          contact@plether.com
        </a>
        .
      </p>

      <section
        id="privacy-preferences"
        className="scroll-mt-28 space-y-3 border border-brand-border/35 bg-surface-panel/70 p-4 sm:p-5"
      >
        <div className="flex flex-wrap items-center justify-between gap-2">
          <h2 className="text-base font-semibold text-content-primary">
            Analytics &amp; Session Replay Preferences
          </h2>
          <span className="border border-brand-border/30 bg-app-bg/70 px-2.5 py-1 font-mono text-xs text-content-primary">
            Status: {analyticsStatusLabel}
          </span>
        </div>
        <p className="text-xs leading-relaxed">
          Optional frontend product analytics, sanitized crash diagnostics, structured frontend error logs, and
          sampled masked session replay (PostHog EU Cloud) remain <span className="text-content-primary">off by default</span>{' '}
          until you opt in. The controls below apply to the trading app. Opting out immediately stops session
          recording and disables client-side PostHog capture here.
        </p>
        <p className="text-xs leading-relaxed">
          Plether Insights asks separately. Use <span className="text-content-primary">Analytics settings</span>{' '}
          in the Insights footer to change your choice or turn off collection and clear the Insights analytics
          identifiers from this browser.
        </p>
        <div className="flex flex-wrap gap-2 pt-1">
          <Button
            type="button"
            variant={analyticsConsent === 'granted' ? 'primary' : 'secondary'}
            size="sm"
            onClick={() => { setAnalyticsConsent('granted') }}
          >
            Enable optional analytics
          </Button>
          <Button
            type="button"
            variant={analyticsConsent !== 'granted' ? 'primary' : 'secondary'}
            size="sm"
            onClick={() => { setAnalyticsConsent('denied') }}
          >
            Disable / Opt out
          </Button>
        </div>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">1. Information We Collect &amp; Process</h2>
        <p>We minimize data collection to what is needed to operate, secure, and support our Services:</p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Public Blockchain &amp; Indexed Activity:</span> Public
            owner-wallet addresses, deterministic Kernel v4 Trading Account addresses, and Arbitrum One onchain
            transactions, orders, protections, and LP vault events indexed in our backend database to display
            account history and protocol analytics.
          </li>
          <li>
            <span className="text-content-primary">Authentication &amp; Embedded Wallet Data (Privy):</span>{' '}
            Email addresses, Google OAuth identifiers, WebAuthn passkey credentials, MFA status, and
            authentication session tokens when you choose email, Google, or passkey sign-in through Privy.
          </li>
          <li>
            <span className="text-content-primary">Signed Terms of Service Acceptances:</span> When you connect a
            wallet and sign our offchain versioned Terms acceptance message, our backend verifies the EIP-191
            signature and stores your owner-wallet address, accepted Terms version, canonical signed message,
            cryptographic signature, and acceptance timestamps in our PostgreSQL database as a compliance record.
          </li>
          <li>
            <span className="text-content-primary">Passkey Labels:</span> If you name a registered passkey in
            your wallet settings, our backend stores your Privy user ID, WebAuthn credential ID, and custom
            passkey label so your labels persist across sessions.
          </li>
          <li>
            <span className="text-content-primary">Network, Geo-Compliance &amp; Account Abstraction Data:</span>{' '}
            Your IP address and Cloudflare edge country/region metadata are evaluated at Cloudflare&rsquo;s edge
            to enforce geographic restrictions and prevent abuse. For Account Abstraction (AA) gas sponsorship
            and operation recovery, our backend stores owner and Trading Account addresses, signed UserOperation
            payloads, and a keyed cryptographic pseudonym (<span className="font-mono">HMAC-SHA256</span>) of
            your IP address for rate limiting and budget enforcement.
          </li>
          <li>
            <span className="text-content-primary">Plether Insights, Divisions &amp; Competitions:</span>{' '}
            If you voluntarily link Discord on <span className="text-content-primary">insights.plether.com</span>{' '}
            (including on mainnet), we collect and store your Discord user ID, Discord username (using Discord&rsquo;s{' '}
            <span className="font-mono">identify</span> scope only — we do not request your Discord email or
            posting permissions), verified owner wallet, Trading Account, and consent versions.{' '}
            <span className="text-content-primary">Linking makes your Discord handle publicly visible</span>{' '}
            beside your Trading Account on Divisions leaderboards and related community announcements. For
            archived or future registered competitions where explicitly opted into, we may also store encrypted
            email addresses, X handles, owner-to-Trading-Account integrity links, and optional promotional email
            consent.
          </li>
          <li>
            <span className="text-content-primary">Opt-In Product Telemetry &amp; Crash Diagnostics:</span>{' '}
            Only when you explicitly opt in above, the trading app sends strictly allowlisted, redacted interaction
            events, sanitized structured error logs, sanitized React crash reports, random support/attempt UUIDs,
            Cloudflare Ray IDs (<span className="font-mono">cf_ray</span>), and 5%-sampled fully masked session
            replay to PostHog EU Cloud. Wallet addresses, transaction hashes, order IDs, exact amounts,
            balances, signatures, permits, and Privy dialogs are filtered or blocked from frontend telemetry.
            Separately, backend services forward strictly allowlisted, non-identifying operational counters
            (containing no user identifiers, addresses, or payloads) to PostHog EU Cloud for infrastructure
            reliability monitoring.
          </li>
          <li>
            <span className="text-content-primary">Optional Insights analytics.</span>{' '}
            If you opt in on Insights, PostHog EU Cloud measures visits, page types, time spent, feature use,
            referring domains, device types, estimated country and clicks through to the trading app. Insights
            excludes search text, wallet addresses, transaction hashes and session replay. Independently,
            if you opt in on the trading app, it can record that a visit, deposit or trade came from an
            Insights link, including the broad Macro category. The two sites do not share an analytics identifier.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          2. Purposes &amp; Lawful Bases for Processing
        </h2>
        <p>
          In line with BVI DPA Section 8 (Notice and Choice) and GDPR Article 6, we process information only
          where supported by a valid legal basis:
        </p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Contract / Service Delivery:</span> Authenticating your
            login method and embedded wallet, preparing/recovering smart-account operations, displaying
            balances, positions, and history, saving passkey labels, and completing voluntary Discord linking.
          </li>
          <li>
            <span className="text-content-primary">Legal &amp; Regulatory Compliance:</span> Enforcing
            sanctions and restricted-jurisdiction geographic blocks at the edge and preventing prohibited access.
          </li>
          <li>
            <span className="text-content-primary">Legitimate Interests:</span> Securing infrastructure,
            enforcing AA paymaster budgets and rate limits, preventing bots/spam (Cloudflare Turnstile), and
            maintaining operational reliability logs.
          </li>
          <li>
            <span className="text-content-primary">Express Consent (Withdrawable Anytime):</span> Client-side
            PostHog analytics, crash diagnostics, and sampled masked session replay, as well as any optional
            newsletter or competition update emails.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          3. Cookies, Local Storage &amp; IndexedDB
        </h2>
        <p>
          We do not use advertising or cross-site tracking cookies. We use minimal first-party storage for
          essential operation, smart-account recovery, preferences, optional analytics, and functional
          referral attribution when you arrive via a Plether referral link:
        </p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Strictly Necessary Session Cookie (Insights):</span>{' '}
            When you initiate Discord/wallet linking on <span className="text-content-primary">insights.plether.com</span>,
            our backend sets a short-lived <span className="font-mono">HttpOnly; Secure; SameSite=Lax</span>{' '}
            cookie (<span className="font-mono">__Host-plether_divisions</span>) solely to secure the
            registration and OAuth flow.
          </li>
          <li>
            <span className="text-content-primary">Functional Referral Attribution Cookie (*.plether.com):</span>{' '}
            When you visit a valid Plether referral link across{' '}
            <span className="text-content-primary">plether.com</span>,{' '}
            <span className="text-content-primary">app.plether.com</span>, or{' '}
            <span className="text-content-primary">insights.plether.com</span>, our edge proxy stores the
            verified referral code in a first-party cookie (<span className="font-mono">plether_ref</span> on{' '}
            <span className="font-mono">Domain=plether.com; Secure; SameSite=Lax</span>, up to 30 days) so the
            code persists across Plether subdomains until you sign Terms or click{' '}
            <span className="text-content-primary">Remove referral</span> in the Terms modal. This cookie is not
            used for advertising or cross-site tracking and is cleared once Terms acceptance completes.
          </li>
          <li>
            <span className="text-content-primary">Browser localStorage:</span> Stores your slippage and UI
            settings, legal acknowledgment version/timestamp, analytics opt-in/out preference, gas-payment mode
            (<span className="text-content-primary">Sponsored by Plether</span> vs.{' '}
            <span className="text-content-primary">Pay with ETH</span>), selected owner wallet, cached LP vault
            request IDs, temporary authorization metadata, and 7-day AA operation recovery credentials (capped
            at 1,000 entries).
          </li>
          <li>
            <span className="text-content-primary">Browser sessionStorage:</span> Stores temporary state during
            Google OAuth sign-in returns.
          </li>
          <li>
            <span className="text-content-primary">Browser IndexedDB:</span> Stores durable local recovery
            journals for signed Kernel UserOperations (up to 100 entries) and pending owner-wallet deposits so
            interrupted submissions can be reconciled safely across reloads, alongside wallet SDK caches.
          </li>
          <li>
            <span className="text-content-primary">Optional Insights storage.</span> Insights remembers your
            analytics choice in local storage. With permission it also stores a random browser identifier for
            repeat visits and a short-lived session identifier. Insights stops reusing the browser identifier
            after 90 days. Neither identifier is linked to a wallet or login.
          </li>
          <li>
            <span className="text-content-primary">PostHog &amp; Self-Hosted Fonts:</span> The trading app
            initializes PostHog only after you opt in. It disables PostHog browser persistence
            (<span className="font-mono">disable_persistence: true</span>) and person profiles, and masks all
            text and inputs. We self-host interface fonts (Uncut Sans and Material Symbols), so the browser
            sends no requests to Google Fonts.
          </li>
          <li>
            <span className="text-content-primary">Third-Party Cookies / Storage:</span> Integrated providers
            such as Privy, WalletConnect, Coinbase Wallet, and Cloudflare Turnstile may store their own
            authentication or anti-bot tokens locally under their respective policies.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          4. Third-Party Service Providers &amp; Sub-Processors
        </h2>
        <p>The Services rely on the following third-party providers, each governed by its own privacy policy:</p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Amazon Web Services (AWS):</span> Cloud infrastructure,
            encrypted PostgreSQL database (RDS), KMS signing, CloudWatch operational logging, and self-hosted
            Arbitrum RPC infrastructure hosted in <span className="text-content-primary">Singapore (ap-southeast-1)</span>.
          </li>
          <li>
            <span className="text-content-primary">Cloudflare:</span> Pages hosting, Workers edge proxy, CDN,
            edge geo-blocking, <span className="font-mono">cf-ray</span> diagnostics, and Cloudflare Turnstile
            anti-bot verification.
          </li>
          <li>
            <span className="text-content-primary">Privy:</span> Email, Google, and passkey/MFA authentication,
            sessions, and embedded wallets.
          </li>
          <li>
            <span className="text-content-primary">Google:</span> Google OAuth sign-in (only if you choose to
            sign in with or link a Google account through Privy).
          </li>
          <li>
            <span className="text-content-primary">WalletConnect (Reown) &amp; Coinbase Wallet / WalletLink:</span>{' '}
            External wallet connectivity (only when you connect those wallets).
          </li>
          <li>
            <span className="text-content-primary">Pyth Network:</span> Live FX oracle price feeds queried from
            Pyth Hermes (<span className="font-mono">hermes.pyth.network</span>).
          </li>
          <li>
            <span className="text-content-primary">Blockchain RPC Providers:</span> Plether&rsquo;s self-hosted
            RPC gateway and third-party RPC providers (including Alchemy, Arbitrum public RPCs, Infura, and
            Thirdweb) to read onchain state and submit transactions to Arbitrum One and supported testnets.
          </li>
          <li>
            <span className="text-content-primary">PostHog EU Cloud:</span> Opt-in frontend analytics, crash
            diagnostics, and 5%-sampled masked session replay, plus allowlisted non-identifying backend
            operational logs hosted in the EU (<span className="font-mono">eu.i.posthog.com</span>).
          </li>
          <li>
            <span className="text-content-primary">Discord (and X for applicable competitions):</span> OAuth
            identity verification when you voluntarily link an account on{' '}
            <span className="text-content-primary">insights.plether.com</span>.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">5. International Data Transfers</h2>
        <p>
          Because Plether Labs Limited is incorporated in the British Virgin Islands and operates global cloud
          infrastructure — including AWS servers in Singapore (<span className="font-mono">ap-southeast-1</span>),
          PostHog EU Cloud in the European Union, and sub-processors operating in the United States and
          globally — your information may be transferred outside your country of residence and outside the BVI.
          Where required under Section 7(1)(c) of the BVI DPA, GDPR, or UK GDPR, we rely on appropriate
          safeguards such as Standard Contractual Clauses, adequacy determinations, processor security
          commitments, or your express consent.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">6. Data Retention</h2>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Onchain Blockchain Data:</span> Permanent and publicly
            accessible on Arbitrum One; cannot be altered or deleted.
          </li>
          <li>
            <span className="text-content-primary">Operational Logs &amp; Backups:</span> Mainnet AWS
            CloudWatch service logs are retained for 30 days (14 days on testnet; 90 days for incident-observer
            logs). Automated RDS database backups are retained for 14 days.
          </li>
          <li>
            <span className="text-content-primary">AA Sponsorship &amp; Recovery Records:</span> Cross-IP
            recovery capabilities expire after 7 days; backend preparation and sponsorship records are retained
            for reconciliation, budget enforcement, and audit integrity.
          </li>
          <li>
            <span className="text-content-primary">Registration Sessions &amp; Cookies:</span> Short-lived
            Divisions registration sessions and cookies expire automatically (typically within 30 minutes).
          </li>
          <li>
            <span className="text-content-primary">Signed Terms Acceptance &amp; Referral Attribution Records:</span>{' '}
            Signed Terms acceptances are retained for legal compliance, version tracking, and dispute-resolution
            auditability while the Services operate and as required by applicable law. When you sign Terms with an
            active referral code and verification succeeds, the resulting Trading Account referral connection is
            retained permanently for program integrity and displayed publicly on{' '}
            <span className="text-content-primary">insights.plether.com</span> (alongside your Trading Account
            address, any voluntarily linked public Discord handle, and Divisions badge; owner wallets are not
            published on public referral tables). Unverified or rejected referral attempts are not publicly
            displayed.
          </li>
          <li>
            <span className="text-content-primary">Passkey Labels &amp; Divisions Links:</span> Passkey labels
            are retained until cleared or deleted. Discord-to-wallet links (and archived competition integrity
            records) are retained while active or required for leaderboard/scoring integrity, or until you
            request removal where applicable.
          </li>
          <li>
            <span className="text-content-primary">Local Browser Storage &amp; Privy Data:</span> Local
            preferences and IndexedDB recovery journals stay on your device until cleared by you. Privy manages
            authentication and linked-account records under its own retention policy.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">7. Security Measures</h2>
        <p>
          We implement technical and organizational safeguards including TLS encryption in transit, encrypted
          RDS database storage, AES-GCM encryption for sensitive competition registration fields, keyed
          HMAC-SHA256 pseudonymization of IP addresses in AA tables, strict Content Security Policy headers,
          and allowlist-based telemetry redaction. No internet transmission or storage system is completely
          secure.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">8. Your Privacy Rights</h2>
        <p>
          Depending on your jurisdiction (including under the BVI DPA, GDPR/UK GDPR, and CCPA/CPRA), you may
          have the right to:
        </p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>Request access to or a copy of personal data we hold about you;</li>
          <li>Request rectification of inaccurate personal data;</li>
          <li>
            Request erasure of off-chain personal data we control (such as stored passkey labels, Discord
            linking records, or optional email subscriptions);
          </li>
          <li>Request restriction of processing, object to legitimate-interest processing, or request portability;</li>
          <li>
            Withdraw consent at any time using the trading app controls above, Analytics settings in the
            Insights footer or the unsubscribe option in emails, without affecting prior lawful processing;
          </li>
          <li>
            Lodge a complaint with the British Virgin Islands Office of the Information Commissioner or your
            local supervisory authority.
          </li>
        </ul>
        <p>
          <span className="text-content-primary font-medium">No Sale or Sharing of Personal Information:</span>{' '}
          We do not sell personal information and do not share personal information for cross-context behavioral
          advertising as defined under California law (CCPA/CPRA).
        </p>
        <p>
          To exercise any right, email{' '}
          <a
            href="mailto:contact@plether.com"
            className="text-brand-peach underline underline-offset-4 hover:text-content-primary"
          >
            contact@plether.com
          </a>
          . You may also log out and clear browser storage at any time, and review Privy&rsquo;s privacy policy
          for data controlled directly by Privy. Public blockchain data cannot be deleted.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">9. Children&rsquo;s Privacy</h2>
        <p>
          The Services are not directed to individuals under 18 years of age (or the age of legal majority in
          their jurisdiction). We do not knowingly collect personal information from minors.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">10. Changes &amp; Contact</h2>
        <p>
          We may update this Privacy Policy from time to time by posting a revised version on this page with an
          updated revision date. For questions, data-subject requests, or complaints, contact{' '}
          <span className="text-content-primary">Plether Labs Limited</span> (British Virgin Islands) at{' '}
          <a
            href="mailto:contact@plether.com"
            className="text-brand-peach underline underline-offset-4 hover:text-content-primary"
          >
            contact@plether.com
          </a>
          .
        </p>
      </section>
    </div>
  )
}

export default Privacy
