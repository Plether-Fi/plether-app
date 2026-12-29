import { Link } from 'react-router-dom'

export function Terms() {
  return (
    <div className="page-stack max-w-3xl mx-auto text-sm text-content-secondary leading-relaxed">
      <div>
        <h1 className="text-2xl font-bold text-content-primary mb-2">Terms of Service</h1>
        <p className="text-xs text-content-secondary/70">
          Last updated: December 2026 &middot; Version december-2026
        </p>
      </div>

      <div className="border border-brand-border/35 bg-surface-panel/70 p-4 text-xs text-content-primary space-y-1.5">
        <p className="font-semibold uppercase tracking-wide text-content-primary">
          Important Notice — Arbitration, Class-Action Waiver &amp; Restricted Jurisdictions
        </p>
        <p className="text-content-secondary">
          Section 15 of these Terms contains a binding individual arbitration agreement administered by the
          British Virgin Islands International Arbitration Centre (BVI IAC) and a waiver of class, collective,
          and representative actions. Section 3 prohibits access from sanctioned territories and restricted
          jurisdictions (including the United States, United Kingdom, Canada, and British Virgin Islands) and
          strictly prohibits using VPNs or proxies to circumvent geographic restrictions.
        </p>
      </div>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">1. Acceptance of Terms &amp; Scope</h2>
        <p>
          These Terms of Service (&ldquo;Terms&rdquo;) form a legally binding agreement between you and{' '}
          <span className="text-content-primary font-medium">Plether Labs Limited</span>, a company
          incorporated in the British Virgin Islands (&ldquo;Plether Labs&rdquo;, &ldquo;we&rdquo;,
          &ldquo;us&rdquo;, or &ldquo;our&rdquo;). These Terms govern your access to and use of our hosted
          web interfaces and related services, including{' '}
          <span className="text-content-primary">app.plether.com</span>,{' '}
          <span className="text-content-primary">plether.com</span>,{' '}
          <span className="text-content-primary">insights.plether.com</span>,{' '}
          <span className="text-content-primary">docs.plether.com</span>, and our public read-only APIs at{' '}
          <span className="text-content-primary">api.plether.com</span> (collectively, the
          &ldquo;Interfaces&rdquo; or &ldquo;Services&rdquo;).
        </p>
        <p>
          By accessing or using any Interface, connecting a wallet, signing our offchain versioned Terms
          acceptance message, or submitting an onchain interaction through the Interfaces, you agree to be bound
          by these Terms, our{' '}
          <Link to="/privacy" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Privacy Policy
          </Link>
          , and our{' '}
          <Link to="/risk" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Risk Disclosure
          </Link>
          , each of which is incorporated into these Terms by reference. Connecting a wallet requires confirming
          and signing the current Terms version; if you decline, your wallet will be disconnected. If you do not
          agree, do not access or use the Interfaces.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          2. The Plether Protocol, Non-Custodial Role &amp; Governance Boundaries
        </h2>
        <p>
          The Interfaces provide a web-based front-end for interacting with the Plether Protocol, a suite of
          smart contracts deployed on <span className="text-content-primary">Arbitrum One</span> (an Ethereum
          Layer-2 network) for USDG-settled dollar-index perpetuals (<span className="font-mono">PLXY</span>)
          and Senior (<span className="font-mono">psLP</span>) and Junior (<span className="font-mono">pjLP</span>)
          liquidity vaults. Legacy Ethereum Spot markets are retired and are not part of this mainnet release.
        </p>
        <p>
          <span className="text-content-primary font-medium">Software Provider Only — Not a Counterparty or Custodian:</span>{' '}
          Plether Labs Limited is solely a software and interface developer. We are not a broker, dealer,
          exchange, clearinghouse, custodian, fiduciary, or investment adviser. We never take custody of your
          digital assets, cannot reverse confirmed blockchain transactions, and are not the counterparty to
          your trades — all perpetual positions are settled against the onchain shared USDG liquidity pool.
        </p>
        <p>
          <span className="text-content-primary font-medium">Immutability &amp; Governance Controls:</span>{' '}
          The core Perps and Vault smart contracts (<span className="font-mono">CfdEngine</span>,{' '}
          <span className="font-mono">OrderRouter</span>, <span className="font-mono">HousePool</span>,{' '}
          <span className="font-mono">TrancheVault</span>, <span className="font-mono">MarginClearinghouse</span>,{' '}
          <span className="font-mono">PositionProtectionBook</span>, <span className="font-mono">PletherOracle</span>,
          and <span className="font-mono">PletherKernelVerifyingPaymaster</span>) are non-upgradeable. However,
          protocol governance retains bounded onchain powers, including: (a) updating risk, margin, carry, fee,
          calendar, and oracle parameters (and migrating to a new oracle contract) subject to a{' '}
          <span className="text-content-primary">72-hour timelock</span>; (b) activating{' '}
          <span className="text-content-primary">immediate emergency pauses</span> via{' '}
          <span className="font-mono">EmergencyPauseCoordinator</span> (blocking new opens, new LP deposits,
          or hourly LP epoch processing); and (c) clearing an automatic Degraded Mode latch after solvency
          recovers. Plether Labs also operates discretionary off-chain infrastructure (the hosted Interfaces,
          indexer/REST API, verifying paymaster, private Alto bundler, and keeper/protection/LP-settlement
          workers).
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          3. Eligibility, Restricted Jurisdictions, Sanctions &amp; Anti-Circumvention
        </h2>
        <p>
          You must be at least 18 years old (and of legal age to form a binding contract in your jurisdiction)
          to use the Interfaces. If you access the Interfaces on behalf of a legal entity, you represent that
          you have authority to bind that entity to these Terms.
        </p>
        <p>
          <span className="text-content-primary font-medium">Sanctioned Territories &amp; Prohibited Persons (Tier 1):</span>{' '}
          You represent and warrant that you are not located in, ordinarily resident in, organized under the
          laws of, or acting on behalf of any person or entity in{' '}
          <span className="text-content-primary">
            Cuba, Iran, North Korea (DPRK), Russia, Belarus, Myanmar (Burma), Syria, or the Crimea,
            Sevastopol, Donetsk, Luhansk, Kherson, or Zaporizhzhia regions of Ukraine
          </span>
          . You further represent that neither you nor any wallet or funds you use are listed on, owned or
          controlled by, or acting for any person on the UK Sanctions List (as extended to the British Virgin
          Islands), the U.S. OFAC Specially Designated Nationals (SDN) List, the UN Security Council
          Consolidated List, the EU Consolidated Sanctions List, or any other applicable sanctions or
          prohibited-party list.
        </p>
        <p>
          <span className="text-content-primary font-medium">Restricted Regulatory Jurisdictions (Tier 2):</span>{' '}
          The hosted Interfaces, API, and gas sponsorship are not offered to and may not be accessed or used by
          residents, citizens (where applicable), entities organized in, or persons physically located in the{' '}
          <span className="text-content-primary">
            United States (including Puerto Rico, the U.S. Virgin Islands, Guam, American Samoa, the Northern
            Mariana Islands, and U.S. Minor Outlying Islands), the United Kingdom, Canada, or the British
            Virgin Islands
          </span>
          , or any other jurisdiction where accessing or using leveraged derivatives or decentralized finance
          interfaces is prohibited or restricted by law.
        </p>
        <p>
          <span className="text-content-primary font-medium">Strict Prohibition on VPN / Proxy Circumvention:</span>{' '}
          We enforce geographic restrictions at the network edge. You must not use Virtual Private Networks
          (VPNs), proxy servers, anonymizing networks, location spoofing, or any other technical or
          non-technical method to conceal your true jurisdiction or circumvent geographic or access controls.
          Any attempt to circumvent these restrictions is a material breach of these Terms.
        </p>
        <p>
          <span className="text-content-primary font-medium">Direct Onchain Exit for Existing Positions:</span>{' '}
          Because Plether&rsquo;s core smart contracts on Arbitrum One are permissionless, persons in
          restricted regulatory jurisdictions who already hold an open onchain position or LP vault shares may
          close or withdraw directly through the smart contracts without using the hosted Interfaces. Direct
          exit instructions and unrestricted Sepolia testnet access are available at{' '}
          <a
            href="https://plether.com/exit"
            target="_blank"
            rel="noopener"
            className="inline-flex items-baseline gap-0.5 text-brand-peach hover:text-content-primary"
          >
            <span className="underline underline-offset-4">plether.com/exit</span>
            <span
              aria-hidden="true"
              className="material-symbols-outlined self-center !text-[13px] !leading-none"
            >
              open_in_new
            </span>
          </a>
          .
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          4. Wallets, Smart Trading Accounts &amp; Self-Custody
        </h2>
        <p>
          Perps trading uses a deterministic ERC-4337 <span className="text-content-primary">Kernel v4</span>{' '}
          smart Trading Account controlled by your connected owner wallet (external wallet or Privy embedded
          wallet via email, Google, or passkey). Your Kernel v4 Trading Account is a UUPS proxy{' '}
          <span className="text-content-primary">upgradeable solely by your owner wallet</span> — never by
          Plether Labs Limited or protocol governance. Any user-initiated modification or upgrade to a Trading
          Account outside Plether&rsquo;s pinned profile is unsupported and undertaken strictly at your own
          risk.
        </p>
        <p>
          You are solely responsible for safeguarding your private keys, seed phrases, passkeys, multi-factor
          authentication (MFA), wallet recovery settings, and linked email or Google credentials. Plether Labs
          cannot recover compromised or lost wallets or undo unauthorized signatures. LP vault deposits and
          withdrawals execute directly from your owner wallet, not your Trading Account.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          5. Gas Sponsorship, Keepers, Automation &amp; Programmatic Access
        </h2>
        <p>
          <span className="text-content-primary font-medium">Discretionary Gas Sponsorship:</span>{' '}
          Gas sponsorship through our self-hosted verifying paymaster and private Alto bundler is a
          discretionary, best-effort convenience subject to action-policy validation, per-account, per-IP, and
          global budgets, rate limits, and immediate suspension or termination at any time without notice. You
          remain responsible for maintaining Arbitrum One ETH to use{' '}
          <span className="text-content-primary">Pay with ETH</span> fallback or direct onchain contract
          execution whenever sponsorship is unavailable.
        </p>
        <p>
          <span className="text-content-primary font-medium">Keepers, TP/SL &amp; Indexers:</span>{' '}
          Plether-operated order keepers, liquidation keepers, hourly LP settlement workers, TP/SL protection
          workers, and REST APIs are best-effort convenience services with no execution, latency, or uptime
          SLA. Always treat canonical Arbitrum One smart-contract state and transaction receipts as
          authoritative over Interface or API views.
        </p>
        <p>
          <span className="text-content-primary font-medium">Automated Software &amp; AI Trading Agents:</span>{' '}
          Public read-only REST endpoints are rate-limited and provided without warranty. Web gas sponsorship
          is intended exclusively for ordinary web-interface users; automated trading scripts and AI agents
          must fund their own Arbitrum One ETH gas. If you deploy automated software or AI trading agents, you
          are solely responsible and liable for all signed orders, execution outcomes, bugs, and compliance
          with these Terms.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">6. Fees, Protocol Charges &amp; Taxes</h2>
        <p>
          Interactions with the Protocol incur onchain charges governed by the smart contracts, which may
          include protocol execution fees, continuous 24/7 carry, Virtual Price Impact (VPI), keeper and TP/SL
          execution rewards, liquidation charges, weekend frozen-close spreads, frozen LP withdrawal
          surcharges, and any timelocked Junior annual maintenance fee, as well as Arbitrum One network ETH
          gas fees (including for all owner-wallet LP vault actions and for ETH-paid UserOperations, which may
          consume gas even if reverted or expired).
        </p>
        <p>
          You are solely responsible for determining what, if any, taxes apply to your trading, carry,
          liquidity provision, or digital asset transactions, and for reporting and remitting the correct tax
          to the appropriate tax authorities. Plether Labs does not provide tax advice or tax reporting.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          7. No Financial Advice &amp; Assumption of Risk
        </h2>
        <p>
          Nothing made available through the Interfaces constitutes financial, investment, trading, legal, or
          tax advice, or a recommendation or solicitation to buy, sell, or hold any asset or derivative.
          Using leveraged perpetuals and liquidity vaults involves substantial risk of total loss. While core
          Perps smart contracts have undergone external security reviews (including an Immunefi Audit
          Competition and Mitigation Review), audits are scope- and revision-specific and do not guarantee
          that smart contracts are free from defects. By using the Interfaces, you acknowledge that you have
          read and accepted all risks described in our{' '}
          <Link to="/risk" className="text-brand-peach underline underline-offset-4 hover:text-content-primary">
            Risk Disclosure
          </Link>{' '}
          and assume full responsibility for your financial decisions.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          8. Intellectual Property, Open-Source Software &amp; Prohibited Use
        </h2>
        <p>
          <span className="text-content-primary font-medium">Open-Source Code &amp; Third-Party Assets:</span>{' '}
          Plether&rsquo;s open-source smart contract and application repositories are licensed under the GNU
          Affero General Public License v3.0 (<span className="font-mono">AGPL-3.0-only</span>); nothing in
          these Terms restricts rights granted under that license for covered source code. All Plether names,
          trademarks, logos, and brand assets remain the exclusive property of Plether Labs Limited.
          Proprietary third-party software and market data embedded in the Interfaces (including{' '}
          <span className="text-content-primary">TradingView Advanced Charts</span> and external oracle/price
          data) remain the property of their respective licensors and may not be copied, extracted,
          redistributed, or commercially exploited without all required licenses.
        </p>
        <p>
          <span className="text-content-primary font-medium">Index Disclaimer:</span>{' '}
          The <span className="font-mono">PLXY</span> index is an independent, custom six-currency Pyth FX
          basket. Plether Labs Limited is not affiliated with, sponsored by, or endorsed by ICE Data Indices,
          LLC or Intercontinental Exchange, Inc.
        </p>
        <p>
          <span className="text-content-primary font-medium">Prohibited Conduct:</span> You agree not to:
        </p>
        <ul className="list-disc list-inside space-y-1 ml-2">
          <li>Violate any applicable law, regulation, sanctions regime, or export-control rule;</li>
          <li>Circumvent geographic blocking, rate limits, or security controls using VPNs, proxies, or other workarounds;</li>
          <li>Engage in market manipulation, oracle manipulation, wash trading, or deceptive trading practices;</li>
          <li>Abuse, overload, or exploit the gas-sponsorship paymaster, bundler, RPC proxy, or REST APIs;</li>
          <li>Use sybil accounts or automated manipulation to distort Divisions leaderboards or community programs;</li>
          <li>Introduce malware, interfere with Interface availability, or scrape non-public endpoints.</li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          9. Plether Insights, Divisions &amp; Community Features
        </h2>
        <p>
          Access to <span className="text-content-primary">insights.plether.com</span>, protocol telemetry,
          leaderboards, Plether Divisions, the Plether Referral Program, and optional Discord-to-wallet linking
          is subject to these Terms and any published methodology or program rules. Voluntarily linking your
          Discord account publishes your Discord username beside your Trading Account on public leaderboards and
          related community announcements. Signing these Terms with an active referral code permanently attributes
          your Trading Account to the referring trader or partner once verified and publishes that Trading Account
          referral connection on <span className="text-content-primary">insights.plether.com</span>. Self-referrals,
          sybil signups, and automated manipulation are prohibited. Plether Labs reserves the right to modify,
          suspend, disqualify abusive entries from, or discontinue leaderboards, Divisions, referral programs, or
          community programs at any time without liability.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">10. Third-Party Services &amp; Protocols</h2>
        <p>
          The Interfaces rely on or integrate with independent third-party networks, issuers, and service
          providers, including Arbitrum One, Ethereum, Global Dollar (<span className="font-mono">USDG</span>)
          and its issuer, Pyth Network, Privy, WalletConnect (Reown), Coinbase Wallet, Cloudflare, Amazon Web
          Services, TradingView, Discord, and blockchain RPC providers. We do not control and are not
          responsible or liable for the availability, security, accuracy, solvency, or actions of any
          third-party network, stablecoin issuer, wallet provider, or service.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">11. Disclaimer of Warranties</h2>
        <p className="uppercase text-xs leading-relaxed">
          THE INTERFACES, APIS, GAS SPONSORSHIP, KEEPERS, AND ALL RELATED SOFTWARE AND INFORMATION ARE
          PROVIDED &ldquo;AS IS&rdquo; AND &ldquo;AS AVAILABLE&rdquo; WITHOUT WARRANTIES OF ANY KIND, WHETHER
          EXPRESS, IMPLIED, OR STATUTORY. TO THE MAXIMUM EXTENT PERMITTED BY APPLICABLE LAW, PLETHER LABS
          LIMITED DISCLAIMS ALL IMPLIED WARRANTIES, INCLUDING MERCHANTABILITY, FITNESS FOR A PARTICULAR
          PURPOSE, TITLE, NON-INFRINGEMENT, QUIET ENJOYMENT, ACCURACY, AND UNINTERRUPTED OR ERROR-FREE
          AVAILABILITY.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">12. Limitation of Liability</h2>
        <p className="uppercase text-xs leading-relaxed">
          TO THE MAXIMUM EXTENT PERMITTED BY APPLICABLE LAW, PLETHER LABS LIMITED AND ITS DIRECTORS, OFFICERS,
          SHAREHOLDERS, EMPLOYEES, CONTRACTORS, AND AFFILIATES SHALL NOT BE LIABLE FOR ANY INDIRECT,
          INCIDENTAL, SPECIAL, CONSEQUENTIAL, EXEMPLARY, OR PUNITIVE DAMAGES, OR ANY LOSS OF PROFITS, REVENUE,
          DATA, GOODWILL, TRADING OPPORTUNITIES, OR DIGITAL ASSETS (INCLUDING LOSSES RESULTING FROM SMART
          CONTRACT BUGS, ORACLE FAILURES, LIQUIDATIONS, DELAYED TRADER CLAIMS, LP PRINCIPAL IMPAIRMENT,
          SPONSORSHIP OR KEEPER OUTAGES, OR COMPROMISED WALLETS), WHETHER IN CONTRACT, TORT (INCLUDING
          NEGLIGENCE), STRICT LIABILITY, OR OTHERWISE, EVEN IF ADVISED OF THE POSSIBILITY OF SUCH DAMAGES.
        </p>
        <p className="uppercase text-xs leading-relaxed">
          TO THE MAXIMUM EXTENT PERMITTED BY APPLICABLE LAW, OUR TOTAL AGGREGATE LIABILITY FOR ALL CLAIMS
          ARISING OUT OF OR RELATING TO THESE TERMS OR THE INTERFACES SHALL NOT EXCEED THE GREATER OF: (A) THE
          TOTAL INTERFACE FEES PAID BY YOU DIRECTLY TO PLETHER LABS LIMITED DURING THE TWELVE (12) MONTHS
          PRECEDING THE EVENT GIVING RISE TO LIABILITY, OR (B) ONE HUNDRED U.S. DOLLARS (USD 100).
        </p>
        <p>
          Nothing in these Terms excludes or limits liability for fraud, fraudulent misrepresentation, or any
          other liability that cannot lawfully be excluded or limited under applicable British Virgin Islands
          law.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">13. Indemnification</h2>
        <p>
          You agree to indemnify, defend, and hold harmless Plether Labs Limited and its directors, officers,
          employees, contractors, and affiliates from and against any and all claims, demands, actions,
          damages, losses, liabilities, fines, penalties, and expenses (including reasonable legal fees)
          arising out of or relating to: (a) your access to or use of the Interfaces or the Protocol; (b) any
          breach of these Terms (including geographic, sanctions, or anti-circumvention representations);
          (c) any automated script or AI trading agent you operate; or (d) your violation of any law or
          third-party right.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          14. Suspension, Termination &amp; Modifications
        </h2>
        <p>
          We may suspend, restrict, or terminate your access to any hosted Interface, API, or gas-sponsorship
          service at any time, with or without notice, including to comply with legal, regulatory, sanctions,
          or security obligations. Such restriction affects only our hosted Services and does not alter your
          independent ability to interact directly with permissionless onchain smart contracts.
        </p>
        <p>
          We reserve the right to modify these Terms at any time. Updated Terms become effective upon posting
          with a revised update date (and, for material changes, upon re-acknowledgment where prompted). Your
          continued use of the Interfaces after changes take effect constitutes acceptance of the revised Terms.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          15. Governing Law, Binding Arbitration (BVI IAC) &amp; Class-Action Waiver
        </h2>
        <p>
          <span className="text-content-primary font-medium">Governing Law:</span> These Terms and any
          dispute, controversy, or claim (contractual or non-contractual) arising out of or relating to these
          Terms or the Interfaces shall be governed by and construed in accordance with the laws of the{' '}
          <span className="text-content-primary">British Virgin Islands</span>, without regard to conflict-of-laws
          principles.
        </p>
        <p>
          <span className="text-content-primary font-medium">Mandatory Informal Dispute Resolution:</span>{' '}
          Before commencing arbitration, you agree to send a written notice of your dispute to{' '}
          <a
            href="mailto:contact@plether.com"
            className="text-brand-peach underline underline-offset-4 hover:text-content-primary"
          >
            contact@plether.com
          </a>{' '}
          describing the factual and legal basis of the claim and the relief sought, and to negotiate in good
          faith for at least thirty (30) calendar days to resolve the dispute informally.
        </p>
        <p>
          <span className="text-content-primary font-medium">Binding Individual Arbitration:</span>{' '}
          Any dispute not resolved within thirty (30) days of written notice shall be finally referred to and
          resolved by binding arbitration administered by the{' '}
          <span className="text-content-primary">
            British Virgin Islands International Arbitration Centre (BVI IAC)
          </span>{' '}
          in accordance with the BVI IAC Arbitration Rules in force at the time the Notice of Arbitration is
          submitted. The seat (legal place) of arbitration shall be{' '}
          <span className="text-content-primary">Road Town, Tortola, British Virgin Islands</span>, the
          language of the arbitration shall be <span className="text-content-primary">English</span>, and
          hearings may be conducted remotely by video conference unless the tribunal directs otherwise. There
          shall be one (1) arbitrator appointed in accordance with the BVI IAC Rules unless the parties agree
          otherwise in writing. The arbitration proceedings, pleadings, evidence, and award shall remain
          strictly confidential, except to the extent disclosure is required by applicable law, necessary to
          enforce or challenge an award, or made to professional advisers bound by confidentiality obligations.
          Judgment on any arbitral award may be entered in any court of competent jurisdiction. Nothing in this
          Section prevents either party from seeking urgent interim or injunctive relief from the Commercial
          Division of the High Court of the British Virgin Islands (or another court of competent jurisdiction)
          to preserve rights pending arbitration.
        </p>
        <p className="uppercase text-xs leading-relaxed">
          <span className="text-content-primary font-semibold">Class-Action &amp; Consolidation Waiver:</span>{' '}
          TO THE FULLEST EXTENT PERMITTED BY APPLICABLE LAW, YOU AND PLETHER LABS LIMITED AGREE THAT EACH MAY
          BRING CLAIMS AGAINST THE OTHER ONLY IN AN INDIVIDUAL CAPACITY AND NOT AS A PLAINTIFF OR CLASS MEMBER
          IN ANY PURPORTED CLASS, COLLECTIVE, CONSOLIDATED, MASS, OR REPRESENTATIVE PROCEEDING. UNLESS BOTH YOU
          AND PLETHER LABS LIMITED EXPRESSLY AGREE IN WRITING, THE ARBITRATOR MAY NOT CONSOLIDATE MORE THAN ONE
          PERSON&rsquo;S CLAIMS (NOTWITHSTANDING ANY DEFAULT CONSOLIDATION PROVISIONS IN THE BVI IAC RULES) AND
          MAY NOT PRESIDE OVER ANY FORM OF REPRESENTATIVE OR CLASS PROCEEDING. IF THIS CLASS-ACTION WAIVER IS
          HELD UNENFORCEABLE AS TO A PARTICULAR CLAIM OR REQUEST FOR RELIEF, THEN THAT CLAIM OR REQUEST FOR
          RELIEF (AND ONLY THAT CLAIM OR REQUEST) SHALL BE SEVERED FROM ARBITRATION AND BROUGHT EXCLUSIVELY IN
          THE COURTS OF THE BRITISH VIRGIN ISLANDS, AND IN NO EVENT SHALL CLASS, COLLECTIVE, OR REPRESENTATIVE
          ARBITRATION BE PERMITTED.
        </p>
        <p>
          <span className="text-content-primary font-medium">One-Year Limitation Period:</span> To the maximum
          extent permitted by applicable law, any claim or cause of action arising out of or relating to these
          Terms or the Interfaces must be commenced within one (1) year after the claim or cause of action
          arose, or it is permanently barred.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">16. General Provisions &amp; Contact</h2>
        <p>
          If any provision of these Terms is held invalid or unenforceable, the remaining provisions remain in
          full force and effect. Failure to enforce any right is not a waiver of that right. You may not assign
          these Terms without our prior written consent; we may assign them in connection with a restructuring
          or transfer of assets. We are not liable for delays or failures caused by events beyond our
          reasonable control (force majeure). Sections 2 through 16 survive termination. These Terms, together
          with our Privacy Policy and Risk Disclosure, constitute the entire agreement regarding the Interfaces.
        </p>
        <p>
          Legal notices and inquiries may be sent to{' '}
          <span className="text-content-primary">Plether Labs Limited</span> at{' '}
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

export default Terms
