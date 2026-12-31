# Plether Insights

The homepage is **Plether Divisions**, a weekly testnet ranking program launching
12 October 2026. The first trading window is Sunday 11 October at 21:00 UTC
through Friday 16 October at 21:00 UTC; first badges publish Monday 19 October.

Weekly returns use cash-flow-adjusted equity, after incurred fees. Two distinct
active FX-session days and strictly positive profit qualify a wallet. Earned
tiers persist across weeks, with one-step promotions and one-step demotions after
two consecutive non-qualifying weeks. The complete rules are in
[`specs/plether-divisions.md`](../../specs/plether-divisions.md).

## Ranking and publication

`src/divisions/engine.ts` is a pure, deterministic weekly ranking engine. It
consumes complete account snapshots, includes inactive previously ranked wallets,
and emits tier state, standings, and weekly announcement data. It uses exact
integer ratios to rank percentage returns, without floating-point rounding.

The home page shows live rankings, current awarded badges, and the total number
of wallets registered with Discord. `/api/insights/v1/divisions/stats` returns
`registeredWallets`, counting completed Discord/wallet links across all releases,
including non-traders. Pending OAuth or wallet-verification sessions do not count.
The counter refreshes every minute and remains available before weekly rankings. Completed results live
on `/results` (Last week’s results), with older/newer navigation using stable week-start
cursors in the URL. `/api/insights/v1/divisions/history?week=<epoch-seconds>` returns
one saved publication plus `olderCursor` and `newerCursor`; omitting `week` selects
the latest published week. Empty published weeks remain browsable.

Each week has one persisted contract assignment in `divisions_weeks`, keyed by
chain and week. On Arbitrum Sepolia (`421614`), October 11, 18 and 25 use Core
v1.3.1 (mock USDC); November 1 through November 22 use Core v2.0.0 (USDG);
November 29 uses Core v2.1.0 (USDG); and December 6 uses Core v2.2.0 (USDG),
after which Sepolia Divisions was discontinued as a read-only archive. On
Arbitrum One mainnet (`42161`), the migrated starting-badge baseline
(`1796590800`, carrying over all verified Discord links and final December 6
Kernel v4 badges) and live weekly scoring from December 13 (`1797195600`)
onward use Core v2.3.0 (USDG). Append
future cutovers only at week boundaries; startup rejects any change to an
existing assignment. Results show the assigned
version as read-only text. The API ignores legacy `releaseRouter` selectors;
old frontend bookmarks redirect to the same week without the selector.

### Sepolia -> Arbitrum One mainnet handoff

Use the audited `Insights Admin` workflow actions:

1. On Sepolia (`environment=sepolia`): run `divisions-export-mainnet-seed` with
   an ephemeral 32-byte base64url transfer key to export the AES-256-GCM
   encrypted Discord links bundle and canonical SHA-256 hashes of the links and
   December 6 (`v2.2.0`) Kernel v4 standings.
2. On Mainnet (`environment=mainnet`): run `divisions-seed-mainnet-preflight`
   and then `divisions-seed-mainnet-apply` to verify all links on Arbitrum One,
   confirm exact SHA-256 hashes, seed `insights_divisions_links` and the
   December 6 (`1796590800`) migrated starting-badge baseline, and unlock
   automatic publication of mainnet Week 1 (`1797195600`, December 13–18).

### Kernel v4 account-address migration (November 29 cutover)

On November 29, 2026, Plether switched from SimpleAccount (EntryPoint v0.8) to
Kernel v4 UUPS (EntryPoint v0.9). Use the audited `Insights Admin` workflow
actions (`divisions-kernel-v4-preflight`, then `divisions-kernel-v4-migrate`) to:

1. Derive every registered owner's Kernel v4 `trading_account` in
   `insights_divisions_links`, preserving their retired SimpleAccount in
   `legacy_trading_account` so pre-November 29 history retains Discord handles.
2. Verify all November 22 SimpleAccount badge holders on-chain via
   `SimpleAccount.owner()` -> `SimpleAccountFactory.getAddress(owner, 0)` ->
   `KernelFactory.getAddress(deployArgs(owner, 0))` and record the mapping in
   `divisions_account_migrations`.
3. Archive the original November 29 publication in
   `divisions_publication_corrections` and republish November 29 with migrated
   Kernel v4 prior tiers and streaks (also recomputing December 6 if already
   published). Week 9 (`1796590800`) automatic publication pauses until this
   migration completes.

History and current badges use only publications matching that week's assignment.
Week navigation crosses contract upgrades, and earned tiers continue for the same
wallet. Each week's balances, funding and trades come solely from its assigned
release. Publication captures all prior badge holders as well as the new release's
traded roster, so inactivity and promotion rules continue without inventing scores.
Alternative-release publications remain untouched for audit and never count twice.
The API normalizes historical `weeklyPnlUsdc` / `adjustedEquityUsdc` fields to
`*Assets` when reading and includes `scoringRelease` metadata for the correct unit.
Deploy the backend before the Insights frontend; startup creates and seeds the
weekly assignment table before serving requests.

This exposes existing publications; it does not rebuild missing weeks from a
retired release. Before switching contracts, verify that its final completed
week has been published, or arrange a replay with that release's original
contract manifest, finalized indexed history and archive RPC access. Never copy
or relabel a new deployment's empty weeks as the previous deployment's results.

To check whether a retired release already has the needed publication, use the
existing restricted database access with a read-only transaction. This lists
publication coverage and trader counts without exposing account balances:

```sql
BEGIN READ ONLY;
SELECT release_router, publication->'week'->>'startsAt' AS starts_at,
       publication->'week'->>'closesAt' AS closes_at,
       jsonb_array_length(publication->'standings') AS traders,
       publication->>'publishedAt' AS published_at
FROM divisions_publications
WHERE chain_id = 421614
ORDER BY week_start DESC, release_router;
ROLLBACK;
```

The UI reads `/api/insights/v1/divisions/current` from the backend. The Insights
worker captures finalized boundary values for every traded account, checks
external funding against indexed settlement-token transfers, and appends each
completed week to `divisions_publications`. It backfills from the first week in order,
including empty weeks, one week per cycle. Publication starts Monday at 00:00
UTC; failed captures leave the previous awards intact and retry next cycle.
Awards persist across deployments and never expire with live snapshot freshness.
Every badge, including Iron, is awarded only in a completed week’s publication.
New traders show “Not yet awarded” until included in published results; returning
traders keep their last awarded tier throughout the active week. Current-week
returns remain provisional and never grant a badge.

For `depositFor`, the worker verifies the canonical receipt's consecutive
`Transfer`, `Deposit`, and `DepositFor` logs to identify the actual payer. It
caches that proof in `divisions_deposit_payers`, scoped to the exact release,
transaction, block hash, beneficiary, amount, and log positions, and still
requires the matching indexed token transfer. The beneficiary's deposit counts
once as external funding; it is not trading profit. Existing indexed deposits
are repaired lazily, without replaying trade history. Worker/API startup creates
the additive proof table. Deploy the worker to resume live captures; invalid or
unavailable evidence continues to block publication.

The API adds current registered Discord handles to published display names.
The backend and TypeScript engines share multi-week regression fixtures.

The standalone publisher remains available for offline replay and audit:

Use Node **22.18+** to run the publisher (native TypeScript support):

```sh
# First week
npm run divisions:publish -- /path/to/week-2026-10-11.json public/divisions

# Next week: supply the immediately preceding publication
npm run divisions:publish -- /path/to/week-2026-10-18.json public/divisions \
  public/divisions/weeks/2026-10-11.json
```

The input shape is `WeeklyInput` in `src/divisions/types.ts`. Every wallet that has
traded must be supplied each week, whether active or inactive. A wallet with no
trading history (`hasTraded: false`) is excluded. Amounts are six-decimal USDC
integer strings. Supply full opening and closing economic values, verified
external deposits/withdrawals, and timestamps of successfully executed nonzero
voluntary position changes. The exporter must verify event emitter, asset,
canonicality, finalized boundary blocks, and complete wallet coverage. Retain
source inputs and their block hashes privately for replay/audit.

The production worker uses the Divisions all-account feed, independent of the
September competition roster. It retains exact adjusted equity, P&L and canonical
boundary hashes in immutable weekly publications. Missing prior wallets, invalid
funding, failed account reads, premature publication and skipped weeks prevent
publication. Existing weeks are never overwritten, including during rolling
deployments. Canonical-history corrections require an explicit correction process.

The standalone file publisher enforces the same sequencing and progression rules
and writes an immutable weekly archive. Its files are not the production data
source. Discord role assignment and posting remain separate from badge display.

## September archive

September's historical standings, wallet breakdowns, and approved fee-share
exceptions remain available at `/archive/september-2026`, with their original
rules at `/archive/september-2026/methodology`. Its registration route redirects
to the archive. The new `/register` route links a Discord account to one owner
wallet for future Divisions roles. Linking does not gate rankings or assign a
role yet. Historical API and backend records are preserved. Divisions does not
reuse competition cash-prize eligibility.

## P&L by currency

Open an individual PLXY position at `/wallets/:address/positions/:positionId`
and select **Explain P&L**. The position detail API includes an optional
`attribution` object with fills keyed by lifecycle event ID, up to 96 sampled
Pyth updates, and the current mark for an open position. No additional browser
requests are needed to replay the position.

The backend matches each execution to its neutral price and oracle publication
window. All six normalized components must reconstruct the basket. The replay
multiplies each change in weighted raw price by the size held before the next
fill, reversing the sign for longs because PLXY displays the cap minus the
basket. Fill price differences appear separately. Margin additions do not
change the exposure used for this calculation.

The page distinguishes directional P&L from P&L after fill costs. The latter uses
settlement and trader claim balance changes, subtracts commitment carry once,
and includes unrealized P&L on remaining size. It covers executed orders only.
Missing receipts leave net P&L unavailable. Pending settlement explanations and
unexplained differences remain visible. Missing fill prices stop replay at the
last verified point, including before a liquidation without a matching order.

## Internationalization pilot

The [implementation plan](../../docs/plans/insights-internationalization.md)
now covers shared navigation, search, consent, page titles, Overview (`/`),
Weekly Results (`/results`), read-only analytics, Divisions, identity flows,
FX Sandbox and Macro.

| Area | Reports included in the pilot |
| --- | --- |
| Markets | Execution, Oracle health, individual updates and feeds |
| Accounts and trades | Wallet tabs, position replay and transaction receipts |
| Liquidity | Operations, settlement epochs and Treasury |
| System | Protocol, contract inspector, Keepers, Trading Accounts, Sponsored and Infra, including keeper and account details |
| Divisions | Live standings, trader pages, published badges, historical weeks and methodology |
| Identity | Discord and wallet registration, Insights sign-in controls, referrals and affiliate links |
| Competition archive | September leaderboard, rules and individual competition wallets |
| FX Sandbox | Quiz, guided lessons, spending and revenue models, shocks, history and downloads |
| Macro | Release calendar, risk scanner, eight series, event replays, comparisons, joint PCE and GDP releases and methodology |

Chart readouts, accessible labels, share dialogs, exported images and
suggested post text follow the selected language. Public link previews
and command-line renders stay in English.
Contract names, ABI arguments, event identifiers, raw diagnostics and source
documents retain their original text. Macro labels original English material,
including statements, corrections and published summaries. External sign-in
screens, verification widgets and legal documents follow their providers’
language settings.

Run the pilot locally from `apps/insights` after `npm ci`.

```sh
VITE_INSIGHTS_I18N_PILOT=true npm run dev
```

Open the Settings gear on desktop or the navigation menu on mobile.
Look for the globe above the theme switch. The pilot offers English
and the 11 [translation candidates](src/i18n/translations.json).
Expanded English (`en-XA`) and the right-to-left preview (`ar-XB`) are
generated from English for layout checks.

| Selector name | Locale | Browser language matches | Public status |
| --- | --- | --- | --- |
| Deutsch | `de-DE` | `de`, `de-DE` | Disabled pending review |
| Español | `es-ES` | `es`, `es-ES` | Disabled pending review |
| Français | `fr-FR` | `fr`, `fr-FR` | Disabled pending review |
| Português (Brasil) | `pt-BR` | `pt`, `pt-BR` | Disabled pending review |
| 日本語 | `ja-JP` | `ja`, `ja-JP` | Disabled pending review |
| 한국어 | `ko-KR` | `ko`, `ko-KR` | Disabled pending review |
| 简体中文 | `zh-CN` | `zh`, `zh-CN` | Disabled pending review |
| Türkçe | `tr-TR` | `tr`, `tr-TR` | Disabled pending review |
| Tiếng Việt | `vi-VN` | `vi`, `vi-VN` | Disabled pending review |
| Bahasa Indonesia | `id-ID` | `id`, `id-ID` | Disabled pending review |
| Italiano | `it-IT` | `it`, `it-IT` | Disabled pending review |

The [release settings](src/i18n/release.json) keep public builds English-only.
They omit the chooser and all translation assets even if the pilot flag or an
old preference is present. Each language needs its own
[review and approval](#language-release-and-rollback).

The browser stores explicit choices under `plether.insights.locale.v1`, with
tab and memory fallbacks. “Use browser language” clears the override. Only
enabled languages and their listed aliases match, in browser order. Other
regions such as `es-MX`, `fr-CA` and `pt-PT` fall through to the next supported
preference. Simplified Chinese matches `zh` and `zh-CN` only. A request for
`zh-TW` or `zh-Hant` continues to the next preference. Disabled and invalid
choices are ignored. English is the final fallback. Language never enters
an API parameter, shared link or query key.

### Adding or reviewing messages

1. Add matching IDs to `src/i18n/<feature>/en.json` and the adjacent
   `<locale>.json` file for every [registered translation](src/i18n/translations.json).
   The English catalogs define the TypeScript IDs. Use `useI18n()` for the shell,
   `useCatalog(messages)` for a single feature or the feature's `useMessages()`
   for feature-specific formatting. Use `t` for ICU messages, `rich` for React
   slots and `fmt` for values. Keep amounts in raw units until display.
   Pass percentage points to `fmt.percent` and basis points
   to `fmt.formatRoi`. Provide surrounding context and screenshots for reviewers.
2. Keep PLXY, USDG, chain names, addresses and IDs intact. Distinguish weekly
   return on adjusted equity from net P&L. Preserve charge and rebate signs,
   missing values, settlement units and UTC observation times.
3. Run `npm run i18n:extract` to see additions, removals and changed source IDs.
   Review all translations of changed messages before accepting an English edit with
   `node scripts/i18n.mjs review <id> [<id> ...]`. Commit the updated
   `src/i18n/source-hashes.json` with the catalogs. This tracks source changes
   separately from final language approval.
4. Import the English catalog from the lazy feature. Register its route and
   shared dependencies in [catalog.ts](src/i18n/catalog.ts). Add an example
   for each new route, lazy page or redirect to [i18n-routes.json](scripts/i18n-routes.json).
   Use a concrete URL for every dynamic segment. `npm run i18n:check` discovers
   catalogs and follows imports from `main.tsx` to check browser components.
   The [route tests](src/i18n/RouteCoverage.test.ts) exercise titles, shared
   messages and feature coverage in every translation against those examples.

To add a language, register its regional tag, native name, direction and
browser alias in `translations.json`. Add a matching entry in `release.json`
with `enabled` set to `false` and `reviewedCatalog` set to `null`. Supply one
complete JSON file per feature. Run `npm run i18n:check`, test the locale’s
numeric formats and review both themes before requesting approval.

For analytics, pass the response's settlement symbol to the page's
`useMessages(symbol)` and `AnalyticsPage`. Nested controls inherit the unit.
Keep query data and filter values in their original form. Resolve labels and
helper text during render, using the stable code or registry key. Use
`i18n.activity(value)` for trade events and chart points, and `i18n.code(value)`
for statuses and position directions. In German, an opening trade is
“Eröffnung” and an open position is “Offen”. Pass the current messages into
pure presentation helpers and include them in memo dependencies. The
[card renderer](src/share/render.ts) accepts the same message binding.
Without that binding, the Worker and CLI render in English.

For Divisions, keep tier IDs, ranks, week cursors, Discord handles and
referral codes unchanged. Translate tier names at display time. Separate
provisional live ranks from published badges. Only Arbitrum One mainnet
trades count toward current weekly rankings. Use USDG for external cash
flows. The archived Sepolia standings retain their historical scoring
assets. The September competition uses `mock USDC` for trading balances
and `USDC` for cash prizes. A manual fee-share approval applies only to
the named competition and wallet.

For registration, send the original `challenge.message` to the wallet.
Referral generation signs the exact text from
[`buildReferralCodeGenerationMessage`](src/api/referrals.ts). Translate the
surrounding instructions and store error codes until render. A language
switch must preserve the current challenge, verification token, consent
choices and selected wallet. A wallet change invalidates a pending signature.

For FX Sandbox, [parse each field](src/hedge/input.ts) in the language
used to start the edit. English, Simplified Chinese, Japanese and Korean
use `1,234.50`. Brazilian Portuguese, German, Spanish, Turkish, Vietnamese,
Indonesian and Italian use `1.234,50`. French uses `1 234,50`. All represent
`1234500000n` in six-decimal units. French also accepts correctly grouped
pasted amounts with regular or nonbreaking spaces. An unfinished draft
keeps its text and separators through a language change. Finish the edit
using those separators or clear it to start in the new language.
Committed amounts reformat on blur. The model uses stable scenario IDs
and canonical decimal strings. Both [CSV formats](src/hedge/export.ts)
retain the original English headers, unit names, breach reasons and
decimal points.

Check Simplified Chinese, Japanese and Korean line breaks and local fonts
in both themes at phone widths. These three languages retain K, M and B
for compact trading amounts. Macro payrolls use 千 or 천 for thousands of
jobs. Check month labels for 月 or 월. Check Vietnamese tone marks with
local fallback fonts. In Turkish the percent sign precedes the
number and follows any sign, as in `-%0,25`. Indonesian clocks use dots.
A Tokyo session at `11.30–13.30 JST` spans `02.30–04.30 UTC`.

For Macro, keep URL parameters such as `breakdown=dots` and `limit=0.15`
independent of labels. Use [Macro formatters](src/i18n/macro/format.ts) for
scaled values and display dates. A day-only BoJ decision has a Tokyo session
window and no confirmed decision minute. Keep the UTC and JST labels distinct.
Mark original English passages with `lang="en"` and `dir="ltr"` and show the
[language notice](src/macro/SourceLanguage.tsx) alongside them. The publisher,
snapshot validators and public preview renderers do not use UI translations.

### Reviewing the pilot

Set `locale` to the candidate under review. The interactive review and
packet commands default to German when `--locale` is omitted.

```sh
locale=es-ES
npm run i18n:review -- --locale "$locale"
npm run design:review -- / /results /keepers /oracle --locale "$locale"
npm run design:review -- / /results /keepers /oracle --locale en-XA
npm run design:review -- / /results /keepers /oracle --locale ar-XB

wallet=0x0000000000000000000000000000000000000001
npm run design:review -- /divisions "/divisions/wallets/$wallet" /methodology \
  /register /referrals /archive/september-2026 /archive/september-2026/methodology \
  "/competitions/testnet-trading-2026-09/wallets/$wallet" --locale "$locale"
npm run design:review -- /sandbox "/sandbox?goal=revenue" /macro /macro/risk-scanner \
  /macro/methodology /macro/nfp /macro/cpi /macro/ppi /macro/fomc /macro/ecb /macro/boj \
  /macro/nfp-2026-12-04 /macro/boj-2027-01-22 --locale "$locale"
```

These commands use local fixtures. The interactive review covers switching
on a filtered historical week, a failed download and retry, cached results,
an empty week, reload, the mobile drawer, 404 and navigation to Overview.
It also follows a single synthetic close through Execution, the wallet's
Trades tab, the transaction receipt and the position replay. Check the gross
gain, VPI rebate, receipt balance change and lifetime net result separately.
The replay's share dialog should show the same gain in the selected
language on both card styles. Check the visible labels, SVG title, image
description and suggested post together. A copied URL has an English
preview even when the image is translated.

The same review exercises a tier filter, a pinned badge, both Divisions
share previews, keyboard navigation between referral tabs, legacy redirects
and an archive search by address. The
[registration](src/pages/DivisionsRegistrationPage.test.tsx) and
[referral](src/pages/ReferralsPage.test.tsx) tests use simulated providers
to check signed bytes, pending actions, wallet changes and recovery without
external submissions.

The [Sandbox review](scripts/i18n-sandbox-review.mjs) starts on a legacy
`/hedge` link, switches during an edit, checks chart inspection and compares
downloaded CSV bytes. The [Macro review](scripts/i18n-macro-review.mjs)
follows a risk threshold into a replay, checks the Fed dot plot, reverses
an ECB date pair, switches BoJ windows and sorts the calendar. It compares
both card styles, the caption and the social link in English and the
selected language. Both reviews use local data. Run
`npm run macro:check -- --verify-built` after building to verify the publication.

Open the captures in `test-results/design/pilot-<locale>/` (`pilot/` for German)
and `test-results/design/fixtures-<locale>/` alongside the normal
[`design:check` review](#validation).

### Language release and rollback

Prepare the review from `apps/insights`. Install Chromium with
`npx playwright install --only-shell chromium` if it is missing. Build the
Macro fixtures first on a fresh checkout.

```sh
npm run build
npm run i18n:smoke
npm run i18n:rehearse
for locale in de-DE es-ES fr-FR pt-BR ja-JP ko-KR zh-CN tr-TR vi-VN id-ID it-IT; do
  npm run i18n:review -- --locale "$locale"
  npm run design:review -- --locale "$locale"
  npm run i18n:packet -- --locale "$locale"
done
```

- **Review one candidate at a time.** Open `test-results/design/<locale>-review.html`
  locally. Each packet includes all English messages and their translations,
  route context, a glossary drawn from the catalog and available screenshot
  pairs. The packet reads matching fixture reports from the candidate’s
  design review, interactive pilot and optional `release-<locale>/` directory
  under `test-results/design/`. Additional local fixture captures can use the same
  `report.json` format as `design:review`. The packet omits flagged captures
  and those from other catalog revisions. Keep the images beside the HTML.
  Review every route, including both Macro detail branches, redirects and
  the unknown page. Check the [release criteria](../../docs/plans/insights-internationalization.md#translation-and-release-checks)
  and record fluent review plus domain approval of monetary inputs, risk,
  settlement, consent and signing instructions in the release change.
- **Exercise both builds.** `i18n:rehearse` writes English-only and all-candidate
  static builds under `test-results/` without changing `dist` or the allowlist.
  The [smoke test](scripts/i18n-smoke.mjs) checks saved, detected, disabled
  and unsupported choices, the gear and mobile menus, reload, glyphs,
  deep links and recovery from a blocked catalog. It also checks that only
  the chosen language is fetched and that switching back reuses cached
  files. Compare gzip sizes and request counts in
  `test-results/design/i18n-release.json`.
- **Enable only after approval.** Copy the reviewed packet’s SHA-256 into
  `reviewedCatalog` and set `enabled` to `true` for that locale alone in
  [release.json](src/i18n/release.json). The digest covers sorted message IDs
  and the English and translated text. A translation edit changes that
  language’s digest. An English edit changes every digest. The build
  checks the recorded revision for each enabled language. Human review
  remains a separate decision.
  Rerun `npm run i18n:check`, `npm test`, `npm run design:check`, `npm run build`,
  `npm run macro:check -- --verify-built` and `npm run i18n:smoke`. Run
  `npm run test:storybook` in `apps/frontend` for shared previews.
- **Verify publication.** Use the manual [Insights deployment](../../.github/workflows/deploy-insights.yml)
  from `master` through the GitHub CLI. Check Sepolia before mainnet. The
  workflow tests the built files before publishing, then checks the exact
  entry script, page titles, headings and language behavior on the custom
  domain. To repeat with the corresponding `dist`, use
  `npm run i18n:smoke -- --origin https://insights.sepolia.plether.com`
  or the mainnet origin `https://insights.plether.com`. Remote checks use fresh
  browser contexts and allow only same-origin GET and HEAD requests.
- **Roll back.** If the language changes financial meaning, breaks signing
  or makes a route unusable, set `enabled` to `false`, rebuild and republish.
  A saved preference for the disabled language then falls through to the next
  supported browser language or English. Recheck the deployed links.
  No URL, storage or data migration is needed.

## Insights themes

Open the navigation menu on smaller screens or the Settings gear on desktop.
Use the sun or moon there to switch between Plum (the default) and Ivory.
The setting is shared across routes, dialogs and charts. The browser remembers
it under `plether.insights.theme.v1`. Until a new choice is saved, the
existing `plether.insights.hedge.theme.v1` preference is honored. A `white`
preference opens Ivory on the first paint. New choices use `plum` or `ivory`.

## Social share cards

Every share dialog opens with **Orange** first and **Plum** second. Orange
puts dark type over color highlights for gains, losses and other key details.
The card style is independent of the interface theme. Switching between cards
keeps the selected style until the dialog closes. Shared Insights links with
`style=plum` reopen in Plum and use the same style for their link preview.
Image-only cards stay private to the export.

The [shared frame](src/share/frame.ts) uses the media kit's 54 px mark,
18 px gap and 199 px wordmark. Keep [the inline paths](src/share/brandArtwork.ts)
in sync with `public/logomark.svg`, `public/logotype.svg` and
`public/insights-logotype.svg`. The [artwork tests](src/utils/shareCard.test.ts)
compare the paths with the original assets. Inlining lets browser exports,
Open Graph previews and the command-line renderers use the same artwork
without loading images or relying on a font for the brand.

The dialog renders the selected observation in the current language.
Download, Copy image and Share image use the same SVG as the preview.
The image description and the suggested X post use the same localized
figures, units and UTC dates. A long translated receipt can omit the
trader label and holding time from the post. Its image description keeps
both. A return-only image omits account details, the timestamp, referrals
and public links.

Keep raw values and stable identifiers in the card data. Translate labels
in [sharing](src/i18n/sharing/en.json) or [Macro](src/i18n/macro/en.json)
at render time. Macro history lines have one intentional line break beside
the count. Keep the two lines together as a sentence in the caption.
Use [the card tests](src/i18n/ShareCards.test.tsx) and the
[browser checks](scripts/i18n-share-review.mjs) to compare both styles.

Links retain the card, style and any eligible referral. The recipient’s
language preference controls the app. Public link metadata and crawler
images use English. Share the image file to preserve its language.
The two layout pseudolocales also use English artwork.

Both command-line renderers default to Orange and accept `--style orange`
or `--style plum`.

```sh
node scripts/render-social-card.mjs --preset trading-summary --out volume.png
npm run macro:card -- --slug nfp-2026-12-04 --variant matrix --style plum --out payrolls.png
```

## FX Sandbox

On the first visit to `/sandbox`, three questions select a guided example.
Existing `/hedge` links redirect to `/sandbox` and keep their query parameters.
The first maps a weaker dollar to short USD for overseas spending and a
stronger dollar to long USD for a seller charging overseas customers in dollars.
The second picks a spending currency or the seller's pricing policy.
The third selects an interactive exchange-rate change or a historical replay.
The revenue example uses euros as the customers' local currency.

Guided results start with the balance or customer invoices, the change in
exchange rates and the time period. A replay shows the dates of the largest
increase in the past year's roughly 30-day periods. It uses the first
available quote on or after day 30.

The comparison shows the change in local buying power or the amount of the
discount or lost earnings the hedge covers. Changes in buying power use the
displayed local balances so the difference agrees to the cent or yen. The
percentage recovered uses the unrounded amounts. The page shows cash to
open (deposit plus opening reward), leverage and when additional margin
would be needed to keep the position open. The simulation assumes no
additional deposits.
Both directions default to 25× leverage. Advanced mode lets visitors
change leverage independently for each direction.
The three buttons compare the same hedge after costs for the selected
move, unchanged exchange rates and the opposite move. Tap or drag the
chart, or use the arrow keys, to change the move on both sides of the
opening rate. Each point shows the net hedge result in dollars, using
one percentage point per step for spending and one cent per euro for
revenue. The headline translates this into buying power or business impact.

The striped region marks tested rates where the position fails its margin
check. The line ends at the last priced result because the exit proceeds
are unknown. The example near the opening deposit is the nearest tested
rate that fails the check. It cannot predict an exact liquidation price or
the time of closure. Historical replays check the observed path and compare
it against flat rates over the same number of calendar days.

**Use my numbers** edits the dollar balance and one monthly bill, or the
customer count, dollar price and variable cost per customer. **Apply numbers**
also updates those fields in Advanced mode, preserving any other bills and
settings. **Cancel** discards the draft. **Reset example** restores the
guided scenario and its sample amounts without repeating the quiz.

Advanced mode is available at every step. It opens the corresponding
simulation and skips the quiz on future visits. **Guided mode** returns to
the example. **Take quiz** or **Resume quiz** is available if the visitor
skipped questions. **Change answers** clears the choices and starts again.
The `?goal=revenue` and `?goal=expenses` links can select the advanced
goal without changing the saved answers.

The mode and quiz answers are stored separately from the theme, under
`plether.insights.hedge.v1`. Changing themes preserves in-progress edits.
Partial answers resume at the next question.
If local storage is unavailable, the page tries session storage, then falls
back to memory. Slider values, invoices, balances and other financial inputs
stay in memory and clear on reload. Moving a guided slider preserves
existing Advanced edits. Downloaded CSVs include the
amounts entered, simulated outcomes and rates.

### Protect spending

- The replay opens on the first observation within the selected lookback.
  Runway measures how many months of bills the treasury could cover at each
  observation, without withdrawals, income or yield. For one spending
  currency, the balance converts at the full exchange rate regardless of
  the monthly bill amount. For multiple currencies,
  buying power uses the cost of the same bundle at opening rates.
- The target uses the starting non-USD share of expenses. The model rounds
  the short USD position down to 100 PLXY lots, then holds quantity constant.
  Fees and carry use the Arbitrum One Core v2.3.0 assumptions even before
  launch. Oracle shifts and VPI charges can be changed in the form.
- The rising-cost review independently sizes each overlapping period in the
  trailing year. Each exits at the first observation at least 30 days later.
  Counts describe historical outcomes and do not estimate future probabilities.

### Protect revenue

- One batch of USD renewals faces a change in EUR/USD. Keeping a $110
  invoice when EUR/USD falls from 1.10 to 1.00 raises the customer's price
  from €100 to €110. A $100 invoice preserves the original euro price.
  The cap rounds down to cents and never increases the list price.
- Long USD size applies to planned billings before any lost renewals. A
  separate deposit and opening reward fund the trade. A fixed number of
  whole 100 PLXY lots is held until renewal. Net gains may finance only
  part of the discount because PLXY tracks six currencies. The comparison
  holds the euro quotes constant while changing the other five currencies.
- The loss rate is a user assumption for a higher euro bill. The cap assumes
  every customer renews. Sales exclude hedge P&L. Contribution subtracts
  variable costs and includes net P&L where applicable. When both strategies
  use the same hedge, its return cancels out. For 1,000 renewals with a $22
  unit cost, the $10,000 discount must save at least 114 renewals at $88
  contribution each. The alternative comparison against an unhedged list
  price includes the hedge in the cap strategy only.
- History replays one independent position per opening quote in the trailing
  year. Each closes at the first observation at or after the horizon. Overlapping
  windows are never added together. The CSV flags the selected window.

### Data and limitations

Each observation estimates a full exit. After a modeled margin breach,
proceeds are unknown. Missing publication days approximate a closed market
with the previous quote and continuing carry. Stress tests check only the
selected endpoint. Intraday moves, liquidity constraints and settlement
delays can change actual outcomes.

The Pages Worker fetches the [ECB reference rate archive](https://www.ecb.europa.eu/stats/eurofxref/eurofxref-hist.xml)
at a fixed URL, validates 270 daily observations and caches the result for an
hour. Vite and Storybook use the bundled `public/hedge-data/ecb.json` snapshot,
which also serves as a fallback if the upstream request fails. The snapshot
contains a subset of [European Central Bank reference rates](https://www.ecb.europa.eu/stats/policy_and_exchange_rates/euro_reference_exchange_rates/html/index.en.html)
in JSON. The app converts euro quotes to USD per unit and reconstructs the
six PLXY components using the protocol's weights, base prices and rounding.
These estimates can differ from historical Pyth observations and fills.

From `apps/insights`, run the following with a Node version that supports
TypeScript type stripping. A local copy of `eurofxref-hist.xml` can optionally
be supplied as the script's first argument.

```sh
node scripts/refresh-hedge-rates.mjs
npm test -- src/hedge src/pages/FxSandboxPage.test.tsx
```

## Macro category data

The category views read the same published releases and price windows as the
event pages. Optional currency attribution is stored in
`data/macro/currency-moves.json`, keyed by release, window part and revision.
Each entry includes the source window digest, reconstructed starting PLXY and
six signed changes in 1e-8 display units. A missing or stale entry leaves the
currency breakdown unavailable. The archived return stays intact.

For new or revised price windows, run the following from `apps/insights` with
`PYTH_API_KEY` set in the shell for the first command only. A single release
can be refreshed with `npm run macro:currencies -- --slug cpi-2026-10-14`.

```sh
npm run macro:currencies
npm run macro:build
npm run macro:check -- --verify-built
```

Only the first command contacts Pyth. It fetches complete synchronized FX
minute closes for the six dxy-v1 components and skips unchanged window
digests. Reconstructed windows must reproduce every archived close exactly.
Observed or sampled windows can have different price timestamps. Category
views label their independent minute-close calculation separately. Review
and commit the derived archive and rebuilt public snapshots together. Builds
and browser requests need no Pyth credential.

### AI summaries and pair comparisons

The checked-in backfill covers 85 published reports and all 426 same-series
pairs. Codex wrote the individual narratives from dated report fields. The
archive is `data/macro/summaries.json`. Its keys are a release slug or two
slugs joined by `|` in publication order. The browser reads the final text,
model, UTC generation time and source references from the regular event and
series assets. Open **Sources and method** for the original publications.
The comparison text is chronological. The signed difference uses the second
selection minus the first, so it reverses on swap.

`summaryFacts.ts` admits only published reports whose headline and period
match the first actual. It omits prices of PLXY, predictions from polls,
later press conferences, minutes and later revisions. PPI, PCE and GDP can
include revisions **announced in** that report. A projection change uses the same
measure and forecast year in two dated rounds. BoJ fiscal years and realized
figures remain distinct. The publisher inserts formatted numbers and dates
into the model’s prose. Each draft is bound to the exact input digest,
including the report revision and relevant prior forecast values.

Ordinary builds, actual publication, browser requests and checks run offline
for this feature. A missing, stale or rejected entry leaves the existing
report lead and comparison data available. `macro:check` warns about rejected
entries. The stricter coverage audit also detects missing summaries.

```sh
npm run macro:summaries -- --check
npm run macro:summaries -- --facts nfp-2026-08-07
npm run macro:summaries -- --facts ecb-2026-12-17 --compare ecb-2026-09-10
```

Only `--draft` makes model requests. It uses the OpenAI Responses API with
[structured outputs](https://developers.openai.com/api/docs/guides/structured-outputs)
and requires `OPENAI_API_KEY` and `OPENAI_MODEL` in the publisher shell. Use a
model that supports the schema. Keep credentials out of Vite variables, data
files and the client. One invocation with a slug makes one request.
`--compare SLUG` generates only the selected pair. `--with-comparisons`
generates the release and one pair per other published report in that series,
including pairs with later reports when correcting old data. Use a new output
file. Completed drafts remain available there if a later request fails.

```sh
npm run macro:summaries -- --draft ecb-2026-12-17 --with-comparisons --out /tmp/ecb-drafts.json
npm run macro:summaries -- --review /tmp/ecb-drafts.json
```

Read each rendered draft against the linked publications before accepting it.
Check the direction of changes, attribution, vote reasons and forecast years.
Validation can catch wrong field names, literal figures and stale inputs.
It cannot verify all natural-language interpretations. For a draft written
from the offline facts, use the same archive shape with its exact `basis`,
model name, UTC `generatedAt` and `template`. Use `{headline}` and supporting
fields for a release. Include `{a.date}`, `{b.date}` and evidence from both
dates for a comparison.

After review, apply the selected drafts locally. This advances the publication
revision and leaves the economic records and price windows intact. Rebuild and
commit the archive, catalog header and public assets together. These commands
do not promote anything to a live environment.

```sh
npm run macro:summaries -- --apply /tmp/ecb-drafts.json
npm run macro:summaries -- --check
npm run macro:build
npm run macro:check -- --verify-built
```

### First-release payrolls and CPI

The 2026 payrolls and CPI archive covers the December 2025 through November 2026 reference
months. Each published event in `data/macro/events.json` can carry an optional
`values.report`. Start with the same kind of dated BLS archive and the same
schema as the latest reviewed report. The human-reviewed inputs live in the
catalog so local builds and readers never need to fetch BLS.

- Use the release URL and original publication time, reference month and
  headline from that event. Record the actual capture and verification times
  in UTC. Keep later revisions in the report that announced them.
- For payrolls use Summary A, A-15, Summary B and B-1 through B-4 and B-8.
  The headline is in thousands. Store industry changes and revisions in jobs,
  household changes in people, pay in cents and hours, rates and indexes in
  tenths. Retain the published monthly earnings precision with `not_stated`
  when the change was given only in cents.
- For CPI use Tables 1 and 6. Enter rates in tenths of a percent, prior
  relative importance in thousandths of a percent and published monthly
  effects in thousandths of a percentage point. Preserve `missing_base` for
  omitted annual rates and `unavailable` for unpublished monthly rates.
  Attach Real Earnings only for a matching publication time. Check row
  definitions, seasonal flags and footnotes against `src/macro/report.ts`
  and the display labels before importing a new vintage.
- The builder finds the jobs report by reference month among published
  payrolls. The CPI view shows nominal pay only if there is one matching
  report and it was published by the time CPI came out. The original jobs
  page contains no later inflation or real earnings observations.
- For the CPI series comparison, `cpiIndexes` in the catalog contains a
  separate vintage of seasonally adjusted [all items](https://fred.stlouisfed.org/data/CPIAUCSL)
  and [core](https://fred.stlouisfed.org/data/CPILFESL) indexes from BLS via
  FRED. Both tables were updated on December 10, 2026. Use the later update
  time as `asOf`. Refresh both full series together in thousandths of an
  index point, keeping the original dated BLS reports intact. Omit months
  with missing observations. A three- or six-month annualized rate requires
  every index level from start to finish, including intermediate months.
  The December 2026 vintage agrees with all 24 original monthly rates at
  published precision. If seasonal factors change, review differences
  against the new vintage before updating that regression check.
- Detail can follow a verified headline. Save just the report object in a
  JSON file and supply the event's current content revision. A different
  report needs a newer verification time. An identical retry is a no-op.
  For a local review, use an offline dry run from `apps/insights` as below.
  The slug, path and revision are examples.

```sh
npm run macro:publish-actual -- --slug nfp-2026-08-07 --report /tmp/payrolls.json --expected-revision 2 --dry-run
```

Add `--write-event` to that dry run to update the local catalog. Use the
existing headline correction flow for an incorrect first actual. A change to
that number clears incompatible detail. The publisher keeps historical inputs
needed by frozen comparisons in `priorPrints`. Never manufacture observations
for an absent survey or market window. Review the rebuilt catalog and assets
together after running these checks.

```sh
npm run macro:build
npm run macro:check -- --verify-built
npm test -- src/macro
```

### First-release PPI and revision history

The [BLS PPI archive](https://www.bls.gov/bls/news-release/ppi.htm) has 13
publications in 2026. They cover November 2025 through November 2026.
[January 14](https://www.bls.gov/news.release/archives/ppi_01142026.htm)
also published the first October 2025 estimates after the shutdown. The
January 30 report covers December. The February 12 and March 12 route IDs
are stable, with the corrected BLS dates February 27 and March 18 in
`effectiveAt`. The first four events lack verified consensus and price windows.

The `ppi` report binds to the published monthly final demand headline.
[ppi.ts](src/macro/ppi.ts) maps the BLS group and item codes to the displayed
rows. Rates use tenths of a percent. Annual rates are unadjusted. The Table 1
weights are that edition’s December relative importance in thousandths of a
percent. The exclusion indexes overlap the main sectors. Product prices,
distributor margins and intermediate demand are separate measures. Source
any quantitative attribution in `drivers` directly from the release narrative.

Table A has ten monthly series. The importer matches 12 earlier months to the
preceding edition by reference period. A value first reported after a gap gets
`first_published`. Keep unchanged rates and zeroes. A later edition can change
the preceding four months and older rates during a seasonal update. Leave
the original headline and archived surprise intact. Economic revisions to
other months live in `values.report.revisions`, separate from editorial
corrections. In **Revisions → All months**, open a reference month to inspect
every available edition. Filters select first releases and retain the subsequent
updates. The latest CPI in the event is limited to already published first
prints. The series also offers a retrospective same-month match.

#### Prepare an offline PPI candidate

1. Record the verified first actual. Use the dated BLS archive URL for each
   edition. Check the publication times, product definitions, Table 1 weight
   date and Table 2 footnotes.
2. Save the current edition’s Tables A, 1 and 2 as one tab-separated file
   with one row per line and their `Table A.`, `Table 1.` and `Table 2.`
   headings. Save the previous edition’s Table A separately. Keep the year
   separators, all 13 months, group and item columns as strings, leading
   zeros, published decimal precision, final-demand category rows and the
   `(2)` suffix for unadjusted products. Pipe-separated cells also work.
   The [December](src/macro/__fixtures__/ppi-2026-12-15.tsv) and
   [November](src/macro/__fixtures__/ppi-2026-11-13-a.tsv) test files show
   the required rows with shortened labels.
3. Prepare the human-reviewed metadata. The example below reproduces the
   [December 15 release](https://www.bls.gov/news.release/archives/ppi_12152026.htm)
   from its reviewed inputs. For a new release, replace the dates, both
   sources, the optional count of unadjusted products, the narrative and
   any optional `note`. Use the actual UTC capture and verification times.

```json
{
  "sourceUrl": "https://www.bls.gov/news.release/archives/ppi_12152026.htm",
  "capturedAt": "2026-12-29T08:21:26Z",
  "verifiedAt": "2026-12-29T08:21:26Z",
  "weightsAsOf": "2025-12",
  "unadjustedProductCount": 19,
  "drivers": "Gasoline fell 15.6% while fuel and lubricant retail margins rose 27.4%. BLS attributed over 80% of the goods decline to gasoline.",
  "previousRelease": {
    "sourceUrl": "https://www.bls.gov/news.release/archives/ppi_11132026.htm",
    "publishedAt": "2026-11-13T13:30:00Z",
    "referencePeriod": "2026-10"
  }
}
```

Save that JSON to `/tmp/ppi-review.json`. From `apps/insights`, generate and
review the candidate before using the existing report publisher. These
commands only create a local candidate and run a dry check.

```sh
node scripts/prepare-ppi-report.mjs --slug ppi-2026-12-15 \
  --review /tmp/ppi-review.json --current src/macro/__fixtures__/ppi-2026-12-15.tsv \
  --previous src/macro/__fixtures__/ppi-2026-11-13-a.tsv > /tmp/ppi-report.json
npm run macro:publish-actual -- --slug ppi-2026-12-15 --report /tmp/ppi-report.json --expected-revision 2 --dry-run
```

The importer checks overlapping months in Tables A and 1 and the parent
indexes in Tables 1 and 2. When the preceding PPI edition is in the archive,
the publisher also checks its publication time and every matching Table A
value across all ten series. Compare the output with Tables B and C for
intermediate demand and verify each product’s adjustment flag. On a
changed BLS layout or footnote convention, review the mapping and tests
before importing. Follow the local build and verification steps above.

### BEA personal income, spending and gross domestic product

The 2026 archive covers 12 [Personal Income and Outlays](https://www.bea.gov/data/income-saving/personal-income)
releases for December 2025 through November 2026 and all three [GDP estimates](https://www.bea.gov/data/gdp/gross-domestic-product)
for each quarter from Q4 2025 through Q3 2026. The release date drives the
calendar and price chart. The reference period drives the economic comparison.

- PCE measures the **monthly change in the price index**. The report also shows
  core and annual inflation, real spending by category, income and the saving
  rate. Contributions are percentage points of monthly inflation. Energy,
  housing and services excluding both are supplemental cuts of the same total.
  Each edition stores changes for the previous three months. The history view
  follows each original month through the available subsequent editions within
  that scope. Annual updates can change earlier periods outside this scope.
- GDP measures **annualized quarterly real growth**. Store the quarter as
  `YYYY-Qn` and set `gdpEstimate` to `advance`, `second` or `third`.
  Only compare a revision to the preceding estimate for that quarter. A new
  quarter starts with a null `previousEstimate`. The current release's
  `priorQuarter` can reflect an annual update. Keep the prior quarter's own
  report as originally published. Contributions already include the sign for
  imports. Private domestic demand is real final sales to private domestic
  purchasers, covering consumption and private fixed investment.
- Store rates in tenths of a percent, contributions in hundredths of a
  percentage point and saving as a percent of disposable income. Preserve
  the first headline and any numerical zeros. Leave unverified forecasts
  empty. Both series can display reports and AI comparisons without prices
  or a survey. The 2026 backfill has no verified pre-release survey vintages.

#### Reproduce or prepare an edition

1. Confirm the [BEA calendar](https://www.bea.gov/news/schedule/full) and
   the dated release. Set the official first actual, UTC publication time,
   capture time, verification time and previous value as known before release.
   Match the news URL to that edition. For a joint announcement, use the
   publisher's batch option for both slugs when both figures are available.
2. Open the [BEA National Accounts Data Archive](https://apps.bea.gov/histdata/).
   Select GDP and Personal Income for the exact publication date. Export the
   worksheets below from the original Section 1 and Section 2 workbooks as
   UTF-8 TSV files named after the sheets. Retain the title, data publication
   date, `Line` header, line numbers, BEA series codes and original precision.
   Use unformatted numeric values and preserve blank cells. Check the latest
   period and the release date on every sheet.
3. For PCE use the monthly worksheets `T20600-M`, `T20801-M`, `T20804-M`,
   `T20807-M` and `T20808-M`. Keep at least 13 months. Export the income,
   real spending and price-change tables from the previous publication into a
   second directory. The first baseline is the joint October and November
   2025 report published January 22, 2026.
4. For GDP use `T10102-Q`, `T10107-Q` and `T20307-Q` with the prior quarter
   included. Read private demand from the release text. Pass 55 for 5.5%.
   Process each quarter in estimate order so the preceding estimate can be
   checked against the archive.

```sh
node scripts/prepare-bea-report.mjs --slug pce-2026-12-23 \
  --tables ./december --previous ./november
node scripts/prepare-bea-report.mjs --slug gdp-2026-12-23 \
  --tables ./december --demand-tenths 55
```

These commands read local files and print candidate JSON. Review the rates,
contribution totals and revisions against the press release and original
workbooks before adding `values.report`. Rebuild and verify the summaries
as described above. The browser links to those vintage workbooks.

#### One PLXY window for a joint release

When PCE and GDP share a confirmed instant, set the GDP event's
`sharedWindowSlug` to the PCE slug and keep both `activeWindowRevision`
values identical. Import prices and calculate currency moves once using
the PCE slug. The export manifest uses the same owner even with a GDP
filter. The event, series and share views identify both reports. The
risk scanner counts identical paired samples once. Separate releases
retain their own price windows. Remove the alias if the timing changes.

February 20 and March 13 have no complete six-feed history. April 9 through
October 29 use eight reconstructed Pyth windows. November 25 and December 23
use public protocol candles. Each available window contains 76 minutes.
The April 30 and October 29 windows also overlap ECB decisions. Excluding
overlaps removes those observations while keeping the other joint releases.

### FOMC decisions and projections

The archive covers all eight [2026 policy statements](https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm).
The December 2025 statement and projections in `fomcBaseline` supply the
comparison for the first 2026 statement and first 2026 SEP. They add no
extra observation to the reaction study. January and March 2026 have
official upper bounds, with no verified consensus or PLXY window. Existing
frozen cohorts retain their original inputs. The apparent disagreement in
April illustrates why a policy tally, a preferred rate action and a Board
vote need separate fields.

- Set `projectionsScheduled` from the Fed meeting calendar. Check the
  statement date and time, both bounds of the previous and new ranges and
  the implementation note. Store rate levels and changes in basis points.
  The surprise calculation still uses the first upper bound. Only a
  published decision can carry a report.
- Match the `FomcReport` schema in [fomc.ts](src/macro/fomc.ts). Include
  statement supporters only if the statement names them. Record the
  preferred change from the prior range for every dissenter. A member can
  support the rate action and oppose the guidance. Keep a later roll call
  under `minutes`, with its release date. A conference note needs a dated
  transcript, speaker, page and preliminary status. Omit follow-ups until
  available. Refresh verification time on each update.
- Write a short takeaway and summaries for all six statement topics.
  Compare the original with the previous statement, retaining the exact
  earlier summary when the substance is unchanged. The UI compares
  summaries by topic and links to the statements for exact wording.
- In projection months use the [Fed’s accessible tables](https://www.federalreserve.gov/monetarypolicy/fomcprojtabl20261209.htm).
  Preserve Table 1 medians, central tendencies and ranges in tenths of a
  percent. Use Figure 2 counts at exact levels in thousandths. Figure 3
  bins span two tenths. Retain the current edition only and match years
  by label, especially in September. Cross-check prior columns against the
  preceding edition. The longer run has no core PCE. Some horizons have
  fewer participants. The builder carries forward only a dated reference
  to the last actual projections and a separate prior statement.

#### Prepare an offline Fed candidate

Save the statement and implementation note as visible text with their
publication dates. Include the statement release time in Eastern time.
Use the [December example](src/macro/__fixtures__/fomc-2026-12-09.tsv)
for the normalized SEP file. Omit `--sep` on other dates. The review JSON
contains `sourceUrl`, `capturedAt`, `verifiedAt`, `previousLower`, `takeaway`,
`topics`, `vote`, `purchases`, `reinvestment` and optional `minutes` and
`conference`. The two balance-sheet summaries are top-level review fields.
The importer places them under `implementation` alongside the parsed rates.

```sh
node scripts/prepare-fomc-report.mjs --slug fomc-2026-12-09 \
  --review /tmp/review.json --statement /tmp/statement.txt \
  --implementation /tmp/implementation.txt --sep /tmp/sep.tsv > /tmp/decision.json
npm run macro:publish-actual -- --slug fomc-2026-12-09 --report /tmp/decision.json --expected-revision 2 --dry-run
```

The offline importer checks both 2026 statement formats. A new layout,
unexpected dissent explanation or split Board vote needs manual review.
Verify the dated sources and use the local build steps above. Calendar
and report changes require refreshed snapshots together with the catalog.
Compare two decisions at `/macro/fomc?a=fomc-2026-04-29&b=fomc-2026-07-29&breakdown=votes#compare`
or all projection releases at `/macro/fomc?meeting=sep&breakdown=dots&year=2027&history=all#decision`.
For one edition’s full rate path use `/macro/fomc-2026-12-09?breakdown=dots&plot=path`.

### ECB decisions and staff projections

The archive covers all eight [2026 Governing Council decisions](https://www.ecb.europa.eu/press/govcdec/mopo/html/index.en.html).
`ecbBaseline` holds the December 2025 statement and projections for the first comparisons.
February and March have dated decisions but no verified consensus or price window.
The six covered decisions keep their original first prints, forecasts and PLXY evidence.
Frozen peer sets retain the historical inputs. Upcoming meetings can link to the latest
published forecasts without receiving a report.

1. Verify the decision time in Frankfurt, the previous release, all three rates and the
   [date the rates took effect](https://www.ecb.europa.eu/stats/policy_and_exchange_rates/key_ecb_interest_rates/html/index.en.html).
   Store rates in integer basis points. A hold retains the original effective date.
   The announced deposit facility rate drives the forecast surprise and the gap to the
   last known Fed upper bound. Set `projectionsScheduled` on the event.
2. Save the visible English decision text including its date, interest rate paragraph and
   press conference time. Prepare review JSON matching [EcbReport](src/macro/ecb.ts)
   with `sourceUrl`, `capturedAt`, `verifiedAt`, `previous`, `takeaway` and `topics`.
   Compare all seven summaries with the previous decision and keep the same text where
   the substance is unchanged. The importer parses the new rates and effective date.
3. For a [staff projection round](https://www.ecb.europa.eu/press/projections/html/index.en.html)
   include `projections.sourceUrl`, `assumptionsAsOf` and, when alternatives are published,
   `scenarioNote` in the projection block. Use [the December TSV](src/macro/__fixtures__/ecb-2026-12-17.tsv)
   for row names, precision and order of horizons. Omit the projection block and
   `--projections` on other dates. Match the ECB staff edition in March and September
   and the Eurosystem staff edition in June and December.
4. Transcribe the final baseline from the activity, price and technical assumption tables.
   Use unmodified real GDP and GDP per employee. Match the years in the scenario table
   and check its baseline against the headline forecasts. Exclude revision columns,
   prior annual outturns and preliminary cutoffs. The importer stores percentage rates,
   oil in USD/barrel and gas in EUR/MWh in tenths, and USD per EUR in cents.
   Keep `NA` for unpublished rows or years, including March services, goods and unit profits
   and December’s missing 2026 alternatives. Use the original release levels to compute
   comparisons. Rounding can affect the last decimal.
5. Add `briefing` only after checking the dated transcript. Record credit rates and annual
   loan growth in tenths and keep their reference months separate. Include Council
   support only when explicit. Attach the [meeting account](https://www.ecb.europa.eu/press/accounts/html/index.en.html)
   later under `account` with its publication date. Update the verification time on each pass.
6. For selected US releases, check the exact US publication instant against the source.
   Optional `nearby` entries cover US PPI and simultaneous advance GDP and income releases.
   Match a release during the window to an `overlap` marker on the event. Include outside
   releases in `overlappingReleases` when they actually overlap. The builder already detects
   the in-catalog PPI, GDP and PCE windows. October's US announcement preceded
   the ECB decision by 45 minutes. The two price windows overlap, so the filter
   applies even though the earlier announcement has no marker inside the ECB chart.

Use the importer after publishing the deposit rate. It prints a candidate and makes
no network requests or catalog changes. Use the current revision for each dry run.

```sh
node scripts/prepare-ecb-report.mjs --slug ecb-2026-12-17 \
  --review /tmp/review.json --decision /tmp/decision.txt \
  --projections /tmp/projections.tsv > /tmp/meeting.json
npm run macro:publish-actual -- --slug ecb-2026-12-17 --report /tmp/meeting.json --expected-revision 2 --dry-run
```

Follow the local build and verification steps above. Recheck the parser and the dated
permalink rules when source layouts change. Example views include
`/macro/ecb-2026-12-17?breakdown=projections&year=2027`,
`/macro/ecb?a=ecb-2026-09-10&b=ecb-2026-12-17&breakdown=scenarios&year=2027#decision`
and `/macro/ecb?history=all&breakdown=statement&topic=inflation#decision`.

### BoJ decisions and Outlook Reports

The archive covers all eight [2026 policy decisions](https://www.boj.or.jp/en/mopo/mpmdeci/mpr_2026/index.htm)
and four quarterly [Outlook Reports](https://www.boj.or.jp/en/mopo/outlook/index.htm).
The December 2025 decision and October 2025 Outlook supply the first comparisons.
January and March 2026 have no verified consensus or price archive. The six remaining
meetings retain their existing forecast locks, original Tokyo sessions and separate
press conferences. Each has a second decision revision aligned to the minute the
Bank confirmed on the final reference page of its decision.

1. Keep scheduled meetings at `day_only` with a null `effectiveAt`. After release, check the
   decision's publication time in JST against the date on the cover. Record that instant
   in UTC as both `effectiveAt` and `firstActual.publishedAt`, with `confirmed_minute`
   precision and the dated decision PDF as the source. Keep the original schedule.
   The end of the meeting, capture time and date the new rate takes effect are different.
2. Record the overnight target and the previous decision in basis points. Use
   [BojReport](src/macro/boj.ts) for the review JSON. Supply `previous` with all three rates,
   effective date, prior publication instant and source URL. Put the rate dissenters in
   `against` in the order printed, family name first, with their preferred rate and a
   short reason. The importer verifies the tally and the named roll call. Keep objections
   to wording in `wording` and separate motions in `operations.motion`. Record approximate
   monthly JGB purchases, quarterly reductions and annual ETF and J-REIT disposal plans
   in ¥ billion. Use only plans public by the decision and give dates for future changes.
3. Include reviewed `topics`, `takeaway`, `capturedAt` and `verifiedAt`. Summarize the
   statement and any same-day Bank’s View. For a forecast meeting supply
   `projections.growthRisk`, `projections.priceRisk` and, once public, `projections.fullReport`.
   Save the English decision and Bank’s View PDFs separately and use
   `pdftotext -layout` to preserve table rows and page breaks. The importer reads the
   majority ranges and bracketed medians in tenths of a percentage point and skips
   the earlier edition printed between rows. Fiscal years begin in April. Realized CPI
   readings in April are distinct from the GDP projection for the year just ended.
4. Add the [Japanese transcript](https://www.boj.or.jp/about/press/kaiken_2026/index.htm)
   under `conference` after verifying its date, speaker, start time and approximate duration.
   Add `opinions` and `minutes` from the [meeting archive](https://www.boj.or.jp/en/mopo/mpmsche_minu/index.htm)
   only when published. An 08:50 JST release is at 23:50 UTC on the preceding day.
   Update the verification timestamp on each pass. Do not assign anonymous opinions to voters.

The offline importer prints a candidate for a released meeting. It reads the local
catalog and leaves all files unchanged. Omit `--outlook` between quarterly reports.
For a round trip, use the archived report as the review with `vote.against` copied
to the top-level `against` field. Only the time, rates, votes and table values
read from the source documents populate their corresponding imported fields.

```sh
node scripts/prepare-boj-report.mjs --slug boj-2026-04-28 \
  --review /tmp/boj-review.json --decision /tmp/decision.txt \
  --outlook /tmp/banks-view.txt > /tmp/boj-report.json
npm run macro:publish-actual -- --slug boj-2026-04-28 \
  --report /tmp/boj-report.json --expected-revision 2 --dry-run
```

For a historical session add `--session data/macro/windows/boj-2026-04-28/1.json`
to the importer to print the aligned price revision instead. Retain the original
file and point `sessionWindow.archiveRevision` at it. Set `activeWindowRevision`
to the new revision. A valid window contains all 76 final one-minute candles
in `[T−16m, T+60m)`. The close at T is offset zero. Validation derives every candle
again from the pinned session, including the original source digest. Session changes
use the first and last closes (02:31–04:30 UTC). Press conference changes use a
separate 06:30 UTC reference. Currency contributions stay with the exact archived
window. The new decision revisions have no independently verified currency splits.

Use the local build and verification steps above. Recheck document formats when
the release layout or voting convention changes. Example views include
`/macro/boj-2026-06-16?breakdown=votes&window=tokyo`,
`/macro/boj?a=boj-2026-07-31&b=boj-2026-10-30&breakdown=projections&year=2027#decision`
and `/macro/boj?history=all&breakdown=statement&topic=guidance#decision`.

## Optional analytics

The [mainnet dashboard and rollout guide](../../docs/operations/insights-dashboard.md)
cover traffic, engagement, feature use and trading app referrals. Analytics
is off until the visitor opts in. The footer's **Analytics settings** control
lets them change their choice and remove the browser and session identifiers.
Mainnet keeps all consented sessions. Sepolia keeps 10% of consented sessions
using the random suffix of the existing session UUID. Returning to the same
session preserves the sampling decision across page loads.

The Insights workflow passes the existing public ingestion token
(`VITE_POSTHOG_KEY`) and `VITE_DEPLOYMENT_ENV`. The client checks the hostname
and chain before enabling the consent controls. It sends events only to the EU
ingestion endpoint. Local development requires an explicit `development`
environment and a test project key. Leave the key blank for everyday development.

Add new page categories in [pages.ts](src/analytics/pages.ts) and new control
categories in [interactionTypes.ts](src/analytics/interactionTypes.ts).
Use `trackInteraction` for actions outside the shared handlers. Do not send
raw URLs, DOM text, search terms, wallet or transaction identifiers.
Run `npm test -- src/analytics` to check the event contract and SDK payloads
without submitting data to PostHog.

## Local development

```sh
npm ci
npm run dev:registration # separate terminal for the local registration API
npm run dev
```

Vite proxies `/api/insights/v1` to `VITE_API_PROXY_TARGET` (default `http://127.0.0.1:3001`) without rewriting the path.
Registration requests are routed first to the local test backend at
`VITE_REGISTRATION_API_PROXY_TARGET` (default `http://127.0.0.1:3003`). This
development-only service mocks X, Discord, and chain activity checks, but still creates
an HttpOnly session with CSRF protection and verifies the connected wallet's
signed challenge. It is not used by production builds or the Pages Worker.

Registration also requires the public `VITE_TURNSTILE_SITE_KEY` and
`VITE_PRIVY_APP_ID` build variables. The optional `VITE_PRIVY_CLIENT_ID`
selects the Insights app client. The optional
`VITE_ARBITRUM_SEPOLIA_RPC_URL` defaults to the public Arbitrum Sepolia RPC.
These values are browser-visible identifiers and URLs; backend Turnstile, X,
encryption, edge-origin, Privy app, and OAuth provider secrets must never use a
`VITE_` prefix.
Local Vite development uses Cloudflare's documented always-pass Turnstile test
site key when that variable is absent. There is no fallback Privy app ID: wallet
connection is disabled until a real app ID is configured, while public pages
remain available. Production builds do not use the Turnstile fallback, and the
deployment workflow requires both public identifiers explicitly.

Use the same Privy application as the Arbitrum Sepolia trading frontend, even
though this site is deployed as production. Configure the exact
`https://insights.plether.com` and `https://app.sepolia.plether.com` origins in
Privy, enable the displayed login methods, and configure their OAuth callbacks.
The same email login must resolve the same embedded owner address in both apps;
the browser may require login on each origin. Separate app client IDs can scope
each origin. Use a separate shared development application for local tests.
External wallets retain connection-only access; the registration wallet step
still verifies its one-time owner signature. Privy login does not replace the
competition's X verification, eligibility checks, HttpOnly session, or CSRF rules.
Reown sessions and embedded-wallet keys are not migrated.

`npm test` includes wallet integration tests using the installed Privy/Wagmi
bridge, actual Wagmi connectors, and recoverable test signatures. They cover
same-extension owner changes, session restoration, email completion/cancellation,
unavailable owners, and the registration challenge/signature handoff. Remote
Privy authentication and registration API responses are fixtures; the suite
does not deliver live email OTPs or submit a production registration.

The connection picker always offers **Log in with Email** or, when already
authenticated, **Use email wallet**. Its close action uses the pinned UI-only
Privy extension installed by `scripts/patch-privy-wallet-dialog.mjs`; the script
verifies SDK version/file checksums and must be reviewed with any Privy upgrade.

Google and passkeys must both be enabled in **Privy Dashboard → Login methods**
for the shared app. Enable standard Google OAuth (not custom OAuth), configure
its provider credentials and callback URL as shown by Privy (development apps
can use Privy's default Google credentials), and allow each exact
application origin, including local development. Passkeys require HTTPS or a
browser-trusted localhost origin. IP addresses (including `127.0.0.1` and
`[::1]`) cannot be used as WebAuthn relying-party IDs: open `http://localhost`
on the same port for local passkey testing. The picker disables passkey login
and enrollment on unsupported origins and offers a localhost link on loopback. Credentials are scoped to the configured relying
party: do not assume a passkey enrolled on localhost works on a hosted origin.

Signed-out pickers offer **Log in with Google** and **Log in with passkey**.
The Google button starts OAuth directly, without an intermediate Privy login
screen. Returning users reuse their linked embedded wallet; new Google users
get a wallet after Privy installs the verified session. Wallet preparation
failures can be retried with **Use email wallet** without signing in again.
The passkey button also calls the headless login API directly, opening the
device prompt without a second Privy confirmation screen. Dismissing that prompt
leaves the selected owner unchanged and shows no error. The connection picker remains open during passkey sign-in; failures update an inline error in the same modal, alongside retry and other login methods. Passkey signup remains
disabled; users enroll a passkey after signing in with email or Google.
Sign in to the existing account with email first, then open the connection picker
(or **Connect new wallet** in the trading app's native wallet dialog) and choose
**Link Google account** or **Add passkey**. Link before using another method to
preserve the existing embedded wallet. An account already belonging to another
Privy user cannot be silently merged. Linking never selects a different trading
owner or migrates funds. Already-linked Google accounts are labeled **Google linked**;
additional passkeys may be added through Privy's native management modal.

Google redirects retain a short-lived, owner-bound request marker in session
storage. Only a verified Privy login callback for that explicit request may select
the embedded wallet. Cancellation, disconnect, and owner changes invalidate it.
Automated integration tests cover Google/passkey success, cancellation, linking,
conflicts, and Google redirect restoration with the installed wallet bridge.
Live Google consent and device passkey enrollment remain hosted-service checks.

**Deploy Insights** reads GitHub Actions variables `PRIVY_APP_ID` (shared with
the trading app) and optional `PRIVY_INSIGHTS_CLIENT_ID`. It publishes on pushes
to `master` affecting this app, so verify social/external wallet registration
locally or against an isolated preview backend before merging. A normal Pages
preview is not an authorized registration origin for the production backend.

The legacy registration components and their tests remain for historical
maintenance; the public app no longer mounts the September application flow.
The Divisions link uses the same first-party proxy and Turnstile configuration.
The backend additionally requires `INSIGHTS_DIVISIONS_REGISTRATION_ENABLED=true`,
`DISCORD_OAUTH_CLIENT_ID`, `DISCORD_OAUTH_CLIENT_SECRET`, and the exact callback
`https://insights.plether.com/api/insights/v1/divisions/registrations/discord/callback`.
Register that URI in the Discord application. Only the `identify` scope is
requested; Discord email and posting permissions are not used. Store the client
secret outside Terraform as `/plether/sepolia/discord-oauth-client-secret` in
SSM Parameter Store. Terraform keeps the new flow disabled until the application
ID, secret, and callback are provisioned.

## Validation

For frontend work, first read [DESIGN.md](DESIGN.md) and follow the
[Insights frontend skill](.agents/skills/insights-frontend-design/SKILL.md).
`npm run design:check` includes lint, all ten consistency checks and the
Chromium screenshot review. Install Chromium with `npx playwright install chromium`
if needed. Inspect the screenshots and cover any changed states outside the default matrix.

```sh
npm test
npm run design:check
npm run build
```

### Lighthouse

After building, start `npm run preview -- --host 127.0.0.1` with the same
`VITE_API_PROXY_TARGET` as your development server. Open
`http://127.0.0.1:4174/macro` in a clean Chrome profile and check that the
release history and chart load. Run the Lighthouse desktop navigation audit.
The development server serves uncompressed modules, source maps and hot
reload code, so its score measures a different workload.

## Deployment

Insights deployment is manual-only. Pushes and merges to `master` do not publish
the application. Deploy after confirming that the backend supports the API fields
used by the selected frontend release:

```sh
gh workflow run deploy-insights.yml --repo Plether-Fi/plether-app --ref master
```

Cloudflare Pages serves the SPA through `public/_worker.js`. Configure
`INSIGHTS_BACKEND_URL` as a clean HTTPS origin; HTTP, credentials, paths, query
parameters, and fragments are rejected. API requests preserve the complete
`/api/insights/v1/...` path. Successful public GET and HEAD responses are cached
at the edge for 15 seconds (leaderboards and wallets) or 30 seconds (status).
Current-competition metadata, errors, mutations, and requests carrying Cookie,
Authorization, or Range are not cached. Credentials are stripped before
anonymous public handlers. Registration is accepted only on the configured
canonical origin, authenticated to the backend with the private Pages secret,
and never cached upstream or downstream. The deployment workflow also requires
the backend status endpoint to succeed before publishing Pages.

## Manual fee-share approvals

`src/feeShareApprovals.ts` records organizer-approved exceptions for the September
competition. On October 8, 2026, Stan approved `@nightpuper` and
`@FishesReal72265` after a verification call, waiving normal fee-share conditions.
Their wallet identities were checked against the public Insights API.
The category appears on the leaderboard and approved wallet pages, with badges
on desktop and mobile standings. Matching uses competition slug and wallet, not
handles. These are fee-share decisions only: the backend's cash-prize review,
rank, and payout calculations are unchanged. This frontend registry is not an
onchain grant or an automated fee distribution mechanism; include these approved
wallets when preparing the fee-share distribution.
