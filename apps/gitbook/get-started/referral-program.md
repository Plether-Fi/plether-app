# Plether Referral Program

> **Reach Silver division on Arbitrum One. Unlock a permanent affiliate link across `plether.com`. Track every verified connection on Plether Insights.**

The **Plether Referral Program** lets **Silver+** traders (and approved partners) generate shareable affiliate links that work across the **Main Page** (`plether.com`), **Trading App** (`app.plether.com`), and **Plether Insights** (`insights.plether.com`). When a new user arrives through your link, connects a wallet, and accepts Terms for the first time, Plether verifies the connection and displays it permanently on [insights.plether.com/referrals](https://insights.plether.com/referrals).

> **Tracking and rankings live today — no fee sharing or monetary rewards**
>
> The Referral Program currently tracks verified signups, active referred traders, and public rankings on Plether Insights. There is **no fee sharing, rebate, or monetary payout** active today.

## Who can generate an affiliate link

Self-service eligibility is tied to your tier in [Plether Divisions](plether-divisions.md) on **Arbitrum One** (`Core v2.3.0`), alongside custom partner grants:

| Account type | Requirement | Code format | Permanence |
| --- | --- | --- | --- |
| **Silver+ trader (self-service)** | Current Divisions tier of **Silver**, **Gold**, **Platinum**, or **Diamond** (including carried-over tiers from archived Sepolia Divisions) | Unique 8-character code (one per Trading Account) | **Permanent once generated** — stays active forever even if you are later demoted below Silver |
| **Approved partner** | Assigned by Plether (no Silver division required) | Custom slug (`3–32` characters, case-insensitive) | Active unless paused by Plether |

**Timing rule for Silver+ traders:**

* **Once generated, your code stays forever.** Future demotions below Silver never deactivate an existing code.
* **Generate while eligible.** If you reach Silver and drop to Bronze or Iron before clicking **`Generate affiliate link`**, you must earn **Silver** again to unlock self-service generation.

*(Arbitrum Sepolia Divisions has been archived, so no new Silver badges are issued on Sepolia. Archived Sepolia Silver+ holders and partner codes remain usable for testnet verification at [insights.sepolia.plether.com/referrals](https://insights.sepolia.plether.com/referrals).)*

## Generate your affiliate link

1. Open [insights.plether.com/referrals](https://insights.plether.com/referrals).
2. Connect the **Owner Wallet** (or Privy account) tied to your Silver+ Plether Trading Account.
3. Click **`Generate affiliate link`** and sign one free offchain wallet message (no gas, no onchain transaction).

![Affiliate panel showing a connected Silver+ trader ready to generate a permanent affiliate code on Plether Insights](../.gitbook/assets/screenshots/storybook-insights-referral-program--affiliate-panel-silver-ready-to-generate.png)

## Share across `*.plether.com` and track the leaderboard

Once generated, your code works on every Plether subdomain. Choose a destination in the **Your Affiliate Link** panel and copy the link:

| Destination | URL format | Best for |
| --- | --- | --- |
| **Main Page** | `https://plether.com/?ref=<CODE>` | Newcomers who want the protocol overview first; attribution carries over when they open the Trading App |
| **Short Link** | `https://plether.com/r/<CODE>` | Social bios, posts, and compact messages; validates the code, stores attribution, and redirects cleanly to `plether.com` |
| **Trading App** | `https://app.plether.com/?ref=<CODE>` | Sending traders straight into Perps and LP Vaults |
| **Insights** | `https://insights.plether.com/?ref=<CODE>` | Sharing analytics, Divisions standings, or wallet pages while keeping attribution active |

### Verified last-touch cross-domain attribution

* Opening any `?ref=<CODE>` or `/r/<CODE>` link on `plether.com`, `app.plether.com`, or `insights.plether.com` verifies that the code is **active**, stores it in a first-party `plether_ref` cookie across `*.plether.com` for up to **30 days**, and redirects cleanly to strip `?ref=` from the address bar.
* **Last-touch with protection:** Visiting a second *valid* link updates the cookie to the latest referrer. Visiting an invalid, inactive, or nonexistent link (`?ref=invalid`) **never overwrites** an existing valid referral cookie.

### Top Referrers leaderboard

The **Referrals Hub** at [insights.plether.com/referrals](https://insights.plether.com/referrals) publishes network totals, the **Top Referrers** leaderboard, and the **Recent Connections** feed.

* **Ranked by active traders, not empty signups:** Affiliates are ranked primarily by **Active Referred Traders** (referred Trading Accounts that have executed at least one trade on Plether Perps), with **Total Signups** and **Divisions Ranked** shown alongside for context.

![Plether Insights Referrals Hub showing network summary metrics, Silver+ affiliate link controls, and the Top Referrers leaderboard](../.gitbook/assets/screenshots/storybook-insights-referral-program--referrals-hub-mainnet.png)

### Attach your referral link to Share Cards

On Plether Insights, connected Silver+ traders and partners can embed their code directly inside the **Share Card Studio** on Divisions badges, position cards, and account summaries:

* Check **Include referral link** in the Share Card modal and select which of your active codes to attach.
* Both the rendered card (`REF plether.com/r/<CODE>`) and the copied share URL (`?ref=<CODE>`) automatically carry your code when shared on X or Discord.

![Share Card Studio modal showing a Division badge card with an attached Silver+ affiliate referral link](../.gitbook/assets/screenshots/storybook-insights-referral-program--share-card-studio-with-referral.png)

## How new-user attribution works

Referred traders do not need an extra signature — attribution is recorded during their normal first-time Terms acceptance on [app.plether.com](https://app.plether.com):

1. A new visitor connects their Owner Wallet on `app.plether.com` while a `plether_ref` cookie is active.
2. The **Terms of Service, Privacy Policy, and Risk Disclosure** modal shows who invited them, notes that verified referral connections appear publicly on Plether Insights, and includes a **`Remove referral`** link to opt out before signing.
3. Clicking **`Accept`** prompts a single free offchain wallet signature that covers Terms acceptance and (unless removed) the referral code.
4. Once Terms acceptance finishes, the `plether_ref` cookie is cleared from the browser.

![Onboarding Terms and Privacy modal showing an active Silver+ referral banner, public Insights disclosure, and Remove referral opt-out button](../.gitbook/assets/screenshots/storybook-onboarding-wallet-terms-referral-modal--referred-by-silver-trader.png)

### Verification and eligibility rules

Terms acceptance always succeeds independently, so a temporary network hiccup or an ineligible code never blocks onboarding. If ownership verification is temporarily delayed, Plether retries it automatically in the background against eligibility at signup time. Only **verified** connections appear publicly on Plether Insights.

For a referral connection to be verified and permanently assigned, all of the following must hold:

* **First-time Terms acceptance:** Attribution can only be set the first time a wallet accepts Terms. Existing wallets cannot add a referrer later.
* **Genuinely new user:** Neither the Owner Wallet nor its derived Plether Trading Account can have prior protocol activity before signing Terms (Perps orders or fills, LP vault requests, Divisions rankings, or a prior Divisions Discord link).
* **No self-referrals:** The referee's Owner Wallet and derived Trading Account must both differ from the referrer's.
* **Standard wallets and Privy accounts:** Smart-contract wallets (such as Safe multisigs) cannot be used as Owner Wallets for referral attribution.
* **Permanent and one-to-one:** Once verified, a Trading Account's referrer cannot be changed or reassigned.

## Inspect any wallet's referral profile

Every Trading Account page on Plether Insights (`insights.plether.com/wallets/<address>?tab=referrals`) includes a public **Referrals** tab showing:

* **Referred by:** Who invited the account (also shown in the page header when applicable).
* **Affiliate profile:** The wallet's active Silver+ or partner code(s) and verified referral counts.
* **Referred traders table:** Each verified referee's Trading Account, linked Discord handle (if any), Divisions badge, status (**Active Trader** vs. **Signed Terms**), code used, and verification timestamp.

![Wallet profile page on Plether Insights showing the Referrals tab, Referred by header pill, affiliate code summary, and referred traders table](../.gitbook/assets/screenshots/storybook-insights-referral-program--account-page-referrals-tab.png)

[![Plether Insights banner: Generate links and view top referrers — Silver+ affiliate code generator and verified referral leaderboard at insights.plether.com/referrals](../.gitbook/assets/banners/insights-referrals-hub.svg)](https://insights.plether.com/referrals)

## Privacy, cookies and opt-out

* **First-party functional cookie only:** `plether_ref` is scoped strictly to `*.plether.com` for up to 30 days, is never used for advertising or cross-site tracking, and is cleared once Terms acceptance completes.
* **Opt out before signing:** Click **`Remove referral`** in the Terms modal to sign without linking your wallet to any referrer.
* **Public visibility:** Verified Trading Account referral connections are permanently visible on Plether Insights, and the Terms modal discloses this explicitly before you sign. See the [Privacy Policy](https://app.plether.com/privacy) for full details.

## Frequently asked questions

* **Are there fee rebates or monetary payouts for referrals right now?** No. The current release focuses on verified attribution, permanent Silver+ affiliate links, and public tracking on Insights.
* **What happens to my link if I drop below Silver?** Nothing — once generated, your code remains active permanently regardless of future demotions. Only traders who never clicked **`Generate affiliate link`** while at Silver+ need to qualify again.
* **Can an existing Plether trader add a referral code retroactively?** No. Attribution is locked on a wallet's first-ever Terms acceptance and requires no prior trading, LP vault, or Divisions activity.
* **What if someone clicks two referral links before signing up?** Plether uses verified last-touch attribution: the latest *valid* link updates the cookie, while invalid or inactive links never overwrite an existing valid code.
* **Why isn't a brand-new signup showing on Insights yet?** Only verified connections are published. If account verification was briefly delayed at signup, Plether retries it automatically in the background; ineligible or opted-out signups are never published.

## Continue from here

* Reach Silver division through [Plether Divisions (weekly leaderboard)](plether-divisions.md).
* New to Plether Perps? Start with the [Trader quickstart](../trader-quickstart.md).
* Generate your link or explore live verified referrals at [insights.plether.com/referrals](https://insights.plether.com/referrals).
