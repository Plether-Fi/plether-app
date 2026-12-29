# Plether Referral Program Specification

## 1. Eligibility & Code Generation

- **Self-service Silver+ tier unlock:** Generating a self-service affiliate code requires a current published Plether Divisions tier of **Silver or higher** (`Silver`, `Gold`, `Platinum`, or `Diamond`) in the latest authoritative `divisions_publications` row for the active chain (`chain_id`).
- **Permanent retention after generation:** Once a Silver+ trader generates their self-service code, it remains permanently active even if they later demote to `Bronze` or `Iron`. If a trader demotes before clicking Generate, they must earn `Silver` again.
- **Self-service code format:** Immutable, cryptographically random 8-character Crockford Base32 code (`[0-9a-hjkmnp-tv-z]`), max one self-service code per trader (`UNIQUE` on `(chain_id, referrer_owner_wallet)` and `(chain_id, referrer_trading_account)` where `source = 'self_service'`).
- **Partner / custom codes:** Operators can attach custom readable slugs (`^[a-z0-9][a-z0-9_-]{2,31}$`, excluding reserved route names) to any wallet/partner **even without Silver division** via `plether-insights-admin` (`referral-assign-partner-code`, `referral-list-codes`, `referral-set-code-active`) and `.github/workflows/insights-admin.yml`. Partner codes may coexist with a trader's self-service code and aggregate under `referrer_trading_account` in Insights.
- **Chain-bound EIP-191 signature:** Code generation signs an offchain EIP-191 `personal_sign` message binding `Wallet`, `Chain ID`, `Action`, and `Signed At` (±15 min clock skew). The backend proves `owner_wallet → Kernel v4 trading_account` via `Plether.AA.KernelGateway.resolveOwnedKernelTradingAccount`.

## 2. Cross-Subdomain Storage (`*.plether.com`)

Referral links work across all three Plether web surfaces (`?ref=<code>` on any page route and `/r/<code>` short links):

- **Mainnet (`plether.com`, `app.plether.com`, `insights.plether.com`):** `plether_ref=<code>; Domain=plether.com; Path=/; Max-Age=2592000; Secure; SameSite=Lax`
- **Sepolia (`app.sepolia.plether.com`, `insights.sepolia.plether.com`, `sepolia.plether.com`):** `plether_ref_sepolia=<code>; Domain=sepolia.plether.com; Path=/; Max-Age=2592000; Secure; SameSite=Lax`
- **Verified Last-Touch Rule (30-day TTL):** Cloudflare Pages Workers on `apps/landing`, `apps/frontend`, and `apps/insights` verify that a candidate `?ref=` code is active (`200 OK` from `/api/referrals/codes/:code`) before setting or overwriting the cookie via HTTP `Set-Cookie` + `302` redirect (`Cache-Control: private, no-store, max-age=0`). On `404` or lookup failure, any existing valid cookie is preserved.
- **Edge Cache Safety:** `apps/frontend/public/_worker.js` and `apps/insights/public/_worker.js` ignore `plether_ref` / `plether_ref_sepolia` when evaluating public anonymous edge-cache eligibility (`hasNonReferralCookie`) and strip `Cookie` before forwarding cached public reads upstream.

## 3. Permanent Attribution on Terms Signing

- When a new user connects their owner wallet on `app.plether.com` and signs Terms (`WalletTermsAcceptanceModal`), an active referral code is previewed with an explicit public-visibility disclosure and a **Remove referral** opt-out button before signing.
- Direct (non-referred) users sign the exact unchanged `december-2026` Terms message. Referred users sign a chain-bound message embedding `Chain ID`, `Referral Code`, and `Referral Disclosure`.
- **Atomic first acceptance:** Inside `saveAcceptanceWithReferral`, Postgres acquires `pg_advisory_xact_lock(7434, hashtext(wallet))`, checks prior `legal_terms_acceptances` across all versions, and executes `INSERT INTO legal_terms_acceptances ... ON CONFLICT (wallet_address, terms_version) DO NOTHING RETURNING ...`. Only the transaction that actually inserts the wallet's very first acceptance can write `referral_attributions` (enforced via FK to `legal_terms_acceptances`).
- **Three-state attribution ledger (`referral_attributions.status`):**
  - `pending`: Signed referral recorded during transient Kernel RPC unavailability; hidden from all public Insights queries until verified by `plether-insights-worker`.
  - `assigned`: Kernel ownership, active code, non-self (`referee ≠ referrer`), and as-of-signup new-user eligibility verified. Permanent & immutable; the **only** status surfaced in Insights.
  - `rejected`: Ineligible (`existing_user`, `self_referral`, `inactive_code`, `owner_wallet_is_contract`, `trading_account_already_attributed`, `verification_expired`). Terms acceptance always succeeds independently.
- **Prior-participation check (`hasPriorParticipationBefore`):** Evaluated strictly before `cutoff = LEAST(terms_signed_at, created_at)` across `aa_kernel_operations` (`status IN ('included', 'nonce_consumed')` — explicitly excluding unsigned `aa_kernel_preparations`), `perps_orders`, `perps_account_activity`, `vault_request_events`, `insights_divisions_links`, and `divisions_publications`.

## 4. Public Insights Display & Leaderboard

- **Public identity:** Referrers and referees are displayed by **Kernel v4 Trading Account**, linked public Discord handle (if registered via `/register`), partner label (if assigned), and Divisions badge — never raw `owner_wallet` addresses in public referral tables.
- **Surfaces:**
  - `/referrals`: Affiliate link generator (Silver+ self-service & partner codes), program overview KPIs, **Top Referrers** leaderboard (ranked primarily by **Active Referred Traders** with executed Perps trades, secondary by total verified signups), and **Recent Connections** feed.
  - `/wallets/:address` (`?tab=referrals` + header badge): Referrer attribution, affiliate codes, KPIs, and paginated verified referees.
  - `/divisions/wallets/:address`: Compact referrer badge and Silver referral unlock indicator.
- **Sepolia note:** Arbitrum Sepolia Divisions (`chainId: 421614`) is discontinued after Week 9 (`1796590800`); staging tests use archived Week 9 Silver+ holders and admin-assigned partner codes. Arbitrum One (`42161`) includes migrated seed badges from `1796590800` and live weekly publications.
