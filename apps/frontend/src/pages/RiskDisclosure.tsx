export function RiskDisclosure() {
  return (
    <div className="page-stack max-w-3xl mx-auto text-sm text-content-secondary leading-relaxed">
      <div>
        <h1 className="text-2xl font-bold text-content-primary mb-2">Risk Disclosure</h1>
        <p className="text-xs text-content-secondary/70">Last updated: December 2026</p>
      </div>

      <p>
        Interacting with Plether Perps and USDG Liquidity Vaults on Arbitrum One involves substantial risk of
        loss. Plether can bound a modeled worst-case payout — it cannot eliminate market, liquidity, smart
        contract, or infrastructure risk. Traders can lose all assigned margin and additional drained collateral,
        liquidity providers can lose all principal, and both traders and liquidity providers may experience
        extended delays accessing <span className="font-mono">USDG</span>. Do not interact with the protocol
        unless you fully understand and accept these risks. This disclosure is not exhaustive.
      </p>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          1. Smart Contract, Immutability &amp; Audit Scope Risk
        </h2>
        <p>
          The Plether Protocol operates via smart contracts deployed on{' '}
          <span className="text-content-primary">Arbitrum One</span>. Core Perps and Vault contracts are{' '}
          <span className="text-content-primary">non-upgradeable</span> — while this prevents silent in-place
          logic changes, it also means critical bugs or vulnerabilities cannot be hot-patched and could result
          in permanent loss of funds or require migration to a new deployment.
        </p>
        <p>
          <span className="text-content-primary font-medium">Audit Scope &amp; Limitations:</span>{' '}
          Core Perps smart contracts have undergone external security reviews — including an SC Audit Studio
          pre-audit consultation, a Cecuro AI audit, an Immunefi Audit Competition, and an Immunefi Mitigation
          Review (published in the{' '}
          <a
            href="https://github.com/Plether-Fi/plether-core/tree/master/audits"
            target="_blank"
            rel="noopener noreferrer"
            className="text-brand-peach underline underline-offset-4 hover:text-content-primary"
          >
            audit archive
          </a>
          ). Each report applies strictly to its stated contract scope and reviewed commit — excluding
          out-of-scope components such as paymaster and account-abstraction infrastructure and any subsequent
          changes. Audits do not guarantee that smart contracts are free from defects, economic exploits, or
          logic errors. Blockchain transactions are irreversible once confirmed.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          2. Leveraged Perpetuals, Margin &amp; Full-Liquidation Risk
        </h2>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Leverage &amp; Total Loss:</span>{' '}
            <span className="font-mono">PLXY</span> LONG USD and SHORT USD perpetuals are leveraged derivative
            instruments. Small adverse FX movements can rapidly wipe out your entire assigned collateral. Even
            directionally correct trades can lose money after execution fees, VPI, carry, and confidence shifts.
          </li>
          <li>
            <span className="text-content-primary">Full Liquidation Only (No Partial Liquidation):</span>{' '}
            Plether never partially liquidates positions. If position equity reaches or falls below maintenance
            margin (0.10% during live trading), or if carry or VPI rebate reserves go uncovered, any
            permissionless keeper can execute a full liquidation of your entire position, deducting a
            liquidation charge (0.10%, minimum 1.00 USDG, split 50% keeper / 50% LPs).
          </li>
          <li>
            <span className="text-content-primary">20&times; Market-Close (FAD) Maintenance Margin Jump:</span>{' '}
            During weekly FX close-only windows (Friday 16:50 to Sunday 17:05 America/New_York) and holiday
            closure overrides, maintenance margin jumps 20&times; from <span className="text-content-primary">0.10%</span>{' '}
            to <span className="text-content-primary">2.00%</span>. Leveraged positions entering a close-only
            window without sufficient margin can be immediately liquidated.
          </li>
          <li>
            <span className="text-content-primary">Isolated Position Margin vs. Carry Drain:</span>{' '}
            Free USDG sitting in your Margin Account does <span className="text-content-primary">not</span>{' '}
            back price losses or raise price-liquidation equity until explicitly assigned via{' '}
            <span className="text-content-primary">Add Margin</span>. However, continuous carry collects from
            active position margin first and then free USDG — meaning carry can pull a quiet position into
            liquidation even while free USDG remains in your account.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          3. Index Construction, Bounded Payoff &amp; Basis Risk
        </h2>
        <p>
          The <span className="font-mono">PLXY</span> index is a custom, non-rebalancing arithmetic basket of
          six Pyth FX feeds (EUR 57.6%, JPY 13.6%, GBP 11.9%, CAD 9.1%, SEK 4.2%, CHF 3.6%), computed
          internally as an inverse foreign-currency basket and displayed as <span className="font-mono">2.00 &minus; B</span>,
          permanently clamped between <span className="font-mono">0.00</span> and{' '}
          <span className="font-mono">2.00</span>. Effective currency weights drift over time, returns can
          diverge materially from the ICE U.S. Dollar Index (DXY) or single-currency FX pairs (basis risk),
          and external FX rates can move outside the clamped <span className="font-mono">[0.00, 2.00]</span>{' '}
          settlement range. Plether is not affiliated with ICE Data Indices.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          4. Delayed Binding FIFO Execution, Costs &amp; TP/SL Limitations
        </h2>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Binding Delayed Orders:</span> Orders never execute in the
            same block they are committed. Once confirmed onchain, an order enters a global FIFO queue, is{' '}
            <span className="text-content-primary">binding and non-cancellable</span>, and settles against the
            first eligible post-commit Pyth observation. Orders can fail on slippage/risk checks or expire
            after 30 seconds; opens and increases still pay their 0.01&ndash;0.25 USDG execution reward on
            failure or expiry (or forfeit it on liquidation). A pending close provides{' '}
            <span className="text-content-primary">zero liquidation protection</span>.
          </li>
          <li>
            <span className="text-content-primary">Trading Costs &amp; 24/7 Carry:</span> Trades incur a 0.04%
            execution fee, quadratic Virtual Price Impact (VPI), a 0.25&times; adverse oracle confidence shift,
            and continuous carry (5.00% APR base rate on full bounded maximum-profit exposure, independent of
            margin or pool utilization). Carry is not peer-to-peer funding — both LONG and SHORT positions can
            pay carry simultaneously, and carry accrues 24/7 through weekends, closures, and outages.
          </li>
          <li>
            <span className="text-content-primary">TP/SL Automation Limits:</span> Take-Profit and Stop-Loss
            triggers queue standard full closes and never guarantee a fill price or prevent liquidation. The
            web interface submits TP/SL close intents with{' '}
            <span className="text-content-primary">uncapped (<span className="font-mono">uint256.max</span>) close bounds</span>{' '}
            (trigger automation without finite slippage protection). New TP/SL triggers are paused during
            weekend <span className="font-mono">oracleFrozen</span> periods, and the protection worker indexes
            12 blocks behind chain head, polls every 5 seconds, and does not fee-bump transactions.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          5. Oracle, 6-Feed Alignment &amp; Weekend FX Closure Risk
        </h2>
        <p>
          Live pricing depends on all six Pyth Network FX feeds being fresh, aligned within 5 seconds, and
          within confidence limits (0.25% max basket confidence ratio). Any single feed compromise, Pyth
          outage, or Hermes disruption can halt execution, liquidations, TP/SL triggers, or LP epoch settlement.
          During weekend FX closures (<span className="font-mono">oracleFrozen</span>, Friday 17:00 to Sunday
          17:00 New York time), new risk and LP deposits are blocked, voluntary closes incur a{' '}
          <span className="text-content-primary">0.50% (50 bps) LP-owned frozen-close spread</span>, frozen
          pricing expires after 3 days of staleness, and live FX markets can gap sharply upon Sunday reopen.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          6. Settlement Liquidity &amp; Senior Trader Claims Risk
        </h2>
        <p>
          Plether has no counterparty auto-deleveraging (ADL), meaning another trader&rsquo;s default does not
          forcibly trim your winning position. However, immediate cash payout of realized profits is{' '}
          <span className="text-content-primary">never guaranteed</span>. If free recognized pool cash cannot
          fund a fresh profit payout in full at settlement, the entire fresh payout is recorded as a{' '}
          <span className="text-content-primary">
            non-interest-bearing, non-transferable senior trader claim
          </span>{' '}
          with no guaranteed settlement date. Claims settle all-or-nothing only when physical pool assets cover
          all outstanding claims, and are netted first against any later same-account price losses.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          7. Liquidity Provider (<span className="font-mono">psLP</span> Senior &amp;{' '}
          <span className="font-mono">pjLP</span> Junior) Tranche Risks
        </h2>
        <p>
          Liquidity providers supply the USDG balance sheet that underwrites all trader exposure. LP returns
          are compensation for underwriting directional skew, winning trader payouts, VPI rebates, and bad debt
          — <span className="text-content-primary">not fixed or risk-free yield</span>.
        </p>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Junior Tranche (<span className="font-mono">pjLP</span>):</span>{' '}
            First-loss capital and subordinated for withdrawals. Junior funds Senior&rsquo;s target coupon,
            absorbs pool losses first, can be wiped out to zero while Senior remains intact, and may be diluted
            if governance activates a nonzero annual vault maintenance fee (subject to a 72-hour timelock).
          </li>
          <li>
            <span className="text-content-primary">Senior Tranche (<span className="font-mono">psLP</span>):</span>{' '}
            Last-loss priority inside the LP stack, <span className="text-content-primary">not principal-protected or yield-guaranteed</span>.
            Senior&rsquo;s target coupon is funded strictly from available Junior principal (unpaid coupon
            never accrues as debt), and Senior principal takes losses and can be wiped out completely once
            Junior reaches zero.
          </li>
          <li>
            <span className="text-content-primary">Withdrawal Illiquidity, Hourly Queues &amp; Cooldowns:</span>{' '}
            Trader liabilities, the 0.25% solvency buffer, and senior trader claims rank ahead of both LP
            vaults, and Senior withdrawals settle ahead of Junior. Positive Terminal NAV (which includes
            non-cash collectible marked trader losses) does not guarantee immediate withdrawable USDG. All
            deposits and withdrawals execute at future hourly batch share prices (with a 5-minute pre-hour
            cutoff and a narrow pre-boundary cancellation window). A{' '}
            <span className="text-content-primary">1-hour withdrawal cooldown</span> applies after deposit
            activation and{' '}
            <span className="text-content-primary">restarts for your entire tranche wallet balance</span>{' '}
            whenever you cancel a withdrawal or return shares. Frozen-oracle withdrawals incur a surcharge
            (0.25% Senior / 0.75% Junior). LP vault transactions execute directly from your owner wallet and
            are <span className="text-content-primary">not gas-sponsored</span> (requiring Arbitrum One ETH).
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          8. Smart Trading Accounts, Embedded Wallets &amp; Gas Sponsorship Risks
        </h2>
        <ul className="list-disc list-inside space-y-1.5 ml-2">
          <li>
            <span className="text-content-primary">Owner-Upgradeable Kernel v4 Trading Account:</span>{' '}
            Perps trading uses an ERC-4337 <span className="font-mono">Kernel v4</span> (EntryPoint v0.9) UUPS
            proxy Trading Account. Only your root owner wallet — never Plether Labs Limited — can authorize
            actions or upgrades. If your owner wallet is compromised, an attacker can upgrade or drain your
            Trading Account and all margin, positions, and claims it holds. User-initiated upgrades outside
            Plether&rsquo;s pinned profile are unsupported and may break interface compatibility or recovery.
          </li>
          <li>
            <span className="text-content-primary">Embedded Wallets &amp; Login Providers:</span>{' '}
            If you use a Privy embedded wallet (email, Google, or passkey), losing access to your login
            method, passkey device, or MFA credentials — or experiencing a Privy outage — can impair access
            unless you have configured wallet recovery or exported your key.
          </li>
          <li>
            <span className="text-content-primary">Gas Sponsorship &amp; Bundler Dependency:</span>{' '}
            Gas-sponsored trading relies on Plether&rsquo;s self-hosted paymaster and private Alto bundler.
            Rate limits, budget caps, simulation failures, pauses, or outages can block urgent closes or margin
            top-ups while positions, carry, and liquidations remain live. Switching to{' '}
            <span className="text-content-primary">Pay with ETH</span> requires Arbitrum One ETH, and already
            signed ETH-paid UserOperations can consume ETH gas even if they revert or expire. Clearing browser
            storage can remove locally stored cross-IP recovery credentials.
          </li>
        </ul>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          9. Stablecoin (<span className="font-mono">USDG</span>), Arbitrum One &amp; Infrastructure Risk
        </h2>
        <p>
          The protocol settles exclusively in <span className="text-content-primary">Global Dollar (USDG)</span>,
          a centrally issued stablecoin subject to issuer insolvency, reserve, smart-contract upgrade,
          regulatory action, depegging, and address-blacklisting or freezing risks (including freezing of
          protocol or user balances).
        </p>
        <p>
          <span className="text-content-primary">Arbitrum One</span> is an Ethereum Layer-2 rollup subject to
          centralized sequencer downtime or censorship, Ethereum L1 data-fee spikes, bridge delays, chain
          reorganizations, soft-versus-safe finality lag, and rollup governance/upgradeability risks. Off-chain
          indexers, RPCs, keepers, and UI views may lag or fail — always verify authoritative onchain contract
          state and receipts directly.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          10. Governance, Timelocks, Emergency Pauses &amp; Degraded Mode
        </h2>
        <p>
          Although core contract logic and the <span className="font-mono">[0.00, 2.00]</span> settlement
          bounds are immutable, protocol governance controls risk-sensitive parameters (margin rates, FAD rate,
          carry rate, execution fees, VPI factor, skew limits, Senior coupon, Junior annual maintenance fee,
          closure overrides, and oracle contract migration) under a 72-hour timelock. Timelocks provide advance
          notice, not protection against adverse parameter decisions or governance key compromise, and
          parameter changes can increase trading costs or trigger liquidations.
        </p>
        <p>
          Emergency pauses take effect <span className="text-content-primary">immediately</span> without
          timelock, and a terminal solvency shortfall automatically latches{' '}
          <span className="text-content-primary">Degraded Mode</span> — blocking new trader risk, new LP
          deposits, and new LP withdrawal USDG allocation until solvency recovers and governance clears the
          latch.
        </p>
      </section>

      <section className="space-y-3">
        <h2 className="text-lg font-semibold text-content-primary">
          11. Regulatory Risk &amp; No Guarantee of Returns
        </h2>
        <p>
          Laws and regulations governing leveraged perpetuals, FX derivatives, stablecoins, and decentralized
          finance are rapidly evolving worldwide and may restrict, tax, or prohibit your access to or use of
          the protocol or its hosted interfaces. You are solely responsible for complying with applicable laws
          in your jurisdiction and for honoring all geographic restrictions and VPN prohibitions.
        </p>
        <p>
          Plether Labs Limited makes no representations, warranties, or guarantees regarding protocol solvency,
          token or share values, execution timing, liquidity, or interface availability. The protocol and
          interfaces are provided &ldquo;as is&rdquo; entirely at your own risk.
        </p>
      </section>
    </div>
  )
}

export default RiskDisclosure
