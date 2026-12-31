# Plether Insights internationalization plan

[`apps/insights`](../../apps/insights/) · Baseline `3f23ff0a`

**Implementation update.** Steps 1 through 3d and the engineering work for
step 4 are in place. The [production configuration](../../apps/insights/src/i18n/release.json)
enables English and eleven translations. These are German
(`de-DE`), Spanish for Spain (`es-ES`), French for France (`fr-FR`),
Brazilian Portuguese (`pt-BR`), Japanese (`ja-JP`), Korean (`ko-KR`),
Simplified Chinese (`zh-CN`), Turkish (`tr-TR`), Vietnamese (`vi-VN`),
Indonesian (`id-ID`) and Italian (`it-IT`). Publication requires a separate
manual deployment from `master`.
The [review and release guide](../../apps/insights/README.md#language-release-and-rollback)
covers the review packets, activation, verification and rollback.

The [language selector](../../apps/insights/README.md#internationalization)
defaults to the first supported browser preference. A saved selection takes
precedence and English is the fallback. Each language has 7,371 messages
across 32 catalogs. English JSON defines the typed IDs and fallback copy.
Each translation loads from separate same-origin
assets for the shared controls and the active route. The cache key includes
both the locale and the catalog name.

| Historical build measurement | Baseline gzip | Step 2, flag off | Step 3a, flag off | Step 3b, flag off | Steps 3c–3d, flag off | Step 4, English only | Step 4, German candidate |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| Entry JavaScript | 135.08 kB | 158.32 kB | 153.99 kB | 153.63 kB | 153.32 kB | 154.85 kB | 155.50 kB |
| Overview page chunk | 7.87 kB | 7.78 kB | 10.45 kB | 10.45 kB | 10.43 kB | 10.43 kB | 10.44 kB |
| Weekly Results page chunk | 3.65 kB | 3.45 kB | 3.46 kB | 3.47 kB | 3.47 kB | 3.47 kB | 3.47 kB |

These historical Vite measurements cover individual files, excluding other
shared dependencies. [Step 4 readiness](#step-4-readiness) compares cold
loads for all 11 candidates. English defaults for reports now load with the lazy
modules. Only the shell, shared UI and formatting defaults belong in the
entry. English sessions make no translation catalog requests.

The [route catalog](../../apps/insights/src/i18n/catalog.ts) lists the
dependencies for each report. Step 3a covers 18 routes, including detail
pages, charts, receipt explanations and share previews. The
[browser review](../../apps/insights/scripts/i18n-review.mjs) compares one
close across the four linked reports. Its fixture distinguishes a 115 USDG
directional gain, a 1 USDG rebate, a 110.50 USDG balance increase and a
101 USDG net result over the full position. The
[presentation tests](../../apps/insights/src/i18n/AnalyticsPresentation.test.tsx)
also compare translated captions, both artwork styles and the English
publishing fallback across locales.

Step 3b covers eight routes across the live leaderboard, Divisions wallets,
methodology, registration, referrals and the competition archive. The
[Divisions tests](../../apps/insights/src/i18n/DivisionsPresentation.test.tsx)
check catalog loading, eligibility, share links and localized artwork. The
[registration tests](../../apps/insights/src/pages/DivisionsRegistrationPage.test.tsx)
exercise exact challenge text, consent and recovery after an ambiguous response.
The [referral tests](../../apps/insights/src/pages/ReferralsPage.test.tsx)
compare the signed bytes in all 14 pilot modes and check that changing
wallets cancels a pending signature. These checks use simulated providers.

Step 3c adds 510 messages for FX Sandbox. The
[Sandbox tests](../../apps/insights/src/i18n/SandboxPresentation.test.tsx)
cover editing, localized grouping and decimals, exact units, saved answers,
chart selection and both CSV formats. The
[browser review](../../apps/insights/scripts/i18n-sandbox-review.mjs)
exercises the `/hedge` redirect and compares actual downloads across languages.

The Macro catalogs contain 1,570 messages for the eight series and 171 for
methodology. The [Macro tests](../../apps/insights/src/i18n/MacroPresentation.test.tsx)
cover the risk scanner, scaled values, UTC and Tokyo times, deep links,
keyboard selection, source language, GDP estimates and comparison order. They also
replay a price outage, a delayed feed and recovery at the 15-minute close.
The [browser review](../../apps/insights/scripts/i18n-macro-review.mjs)
sorts the calendar, checks that the GDP estimate filter survives a language
switch and compares both styles of the “Forecast vs actual” and joint PCE
and GDP cards, their captions and social links using checked-in snapshots.
Original English texts remain attached to their publications.

The [share card renderer](../../apps/insights/src/share/render.ts) now uses
the same language as the dialog for Orange and Plum, including PNG exports,
accessible descriptions and suggested social posts. Keep observations,
rankings, original publication text, referral codes and URLs independent
of the language. The [card tests](../../apps/insights/src/i18n/ShareCards.test.tsx)
exercise the candidate languages, return bases, private images and Macro
story variants, including PCE and GDP releases that share a single PLXY
price window. [Browser checks](../../apps/insights/scripts/i18n-share-review.mjs)
read the labels in the actual SVG and compare its title with the image
description, caption and post.

### Step 4 readiness

The [route inventory](../../apps/insights/scripts/i18n-routes.json) covers all
37 patterns and 33 lazy page modules in [App.tsx](../../apps/insights/src/App.tsx).
Its 38 examples include both Macro detail branches, redirects, parameterized
links and the unknown page. [CI](../../.github/workflows/test.yml) checks the
inventory, built app, all 11 candidates and English rollback. The development
pilot flag cannot publish a translation or either pseudolocale.

The [release rehearsal](../../apps/insights/scripts/i18n-smoke.mjs) opens
fresh Chromium contexts against both static builds. These local measurements
sum the gzip sizes of JavaScript, CSS and catalog files requested on cold
loads, excluding fonts, API responses and published data. The totals use
Node gzip for both builds. The individual chunk measurements above use Vite.

| Build and display language | Overview | Historical Weekly Results | Macro methodology |
| --- | ---: | ---: | ---: |
| Rollback, English | 204.35 kB | 184.81 kB | 190.60 kB |
| All candidates, English | 210.70 kB | 191.16 kB | 196.95 kB |
| German | 220.18 kB | 197.18 kB | 213.93 kB |
| Spanish | 220.11 kB | 197.11 kB | 213.09 kB |
| French | 220.32 kB | 197.27 kB | 213.62 kB |
| Brazilian Portuguese | 220.18 kB | 197.12 kB | 212.94 kB |
| Japanese | 221.23 kB | 197.88 kB | 214.00 kB |
| Korean | 220.53 kB | 197.45 kB | 213.18 kB |
| Simplified Chinese | 220.18 kB | 197.12 kB | 213.02 kB |
| Turkish | 219.92 kB | 197.01 kB | 212.65 kB |
| Vietnamese | 220.58 kB | 197.41 kB | 212.84 kB |
| Indonesian | 219.36 kB | 196.61 kB | 211.71 kB |
| Italian | 219.84 kB | 196.92 kB | 212.65 kB |

In a translated session, Overview loads five catalogs. Historical Weekly
Results and Macro methodology each load four. English sessions request
zero catalogs. The combined rehearsal emits 352 translation assets.
Disabling a language removes its 32 assets. Switching languages loads
only the new language’s required catalogs. Switching back uses cached
messages. When a Results catalog failed to load, the page displayed
English and offered a retry. The query and fragment survived the retry
without a page reload. The local browser verified the
bundled Latin glyphs, including Turkish letters. It checked the Portuguese
ordinal signs, Vietnamese vowels outside Uncut Sans and distinct Chinese,
Japanese and Korean characters using the local fonts.

**Before publication**, obtain fluent and domain review of each exact paired
catalog, including monetary inputs, risk terms, release windows, consent and
signing instructions. Keep each new language disabled until approved.
Record reviewer sign-off separately from the catalog digests.
Editing a translation invalidates that language’s review
digest. Editing English invalidates every translation’s review digest.

**After publication**, the [manual workflow](../../.github/workflows/deploy-insights.yml)
must verify the deployed build and representative deep links with saved,
detected and unsupported preferences. Deployment and live verification are
still pending.

For review estimates, count shared terms once. Time the first fluent review
of the 62 Results messages and the denser 164 Overview messages separately.
Review the 428 shared analytics messages before the individual reports.
Have the domain owners review public handle disclosure, consent, signing
instructions, fee-share eligibility and the units used for historical prizes.

For every language, compare the trader’s
[change in balance and claims](../../apps/insights/src/i18n/AnalyticsPresentation.test.tsx)
with the pool’s [return breakdown](../../apps/insights/src/components/JuniorReturnAttributionSection.test.tsx).
Released margin is collateral. The [FX Sandbox](../../apps/insights/src/i18n/SandboxPresentation.test.tsx)
charges the opening keeper reward separately from the margin deposit.
Check the [optional analytics choice](../../apps/insights/src/components/AnalyticsConsent.test.tsx)
separately from registration. The wallet displays the original English
messages for registration and referral code generation.

Only trades on Arbitrum One mainnet count toward live Divisions rankings.
The [weekly rules](../../apps/insights/src/i18n/methodology/en.json)
use percentage return and external USDG cash flows. The first mainnet
trading week began on 13 December 2026 at 21:00 UTC. Keep the
[Sepolia archive](../../apps/insights/src/i18n/divisions/en.json) read-only
and preserve each historical week's
[original scoring asset](../../apps/backend/src/Plether/Insights/Divisions.hs).

## Goal

Give visitors a language choice that follows them across Insights without
changing the report, account, time window or transaction they are inspecting.
Keep English as source and fallback. Check long labels, decimal commas
and narrow nonbreaking spaces in French. Check local fonts, line breaks,
month labels and the order of dates in Simplified Chinese, Japanese and
Korean. Verify Vietnamese tone marks, Turkish signed percentages,
Indonesian UTC and Tokyo clock separators, and Italian singular and plural
labels for counts.
Use the expanded English and right-to-left pseudolocales for layout review only.

## Delivery order

Steps 3a–3d can proceed in parallel once the pilot establishes the shared message and formatting APIs.

| Step | Work | Exit condition |
| --- | --- | --- |
| 1. Baseline and tooling | Inventory JSX, helpers, CSS, accessibility strings and source-owned prose. Record current bundle sizes and English fixtures. Add the provider, extraction, catalog checks and pseudolocalization. | English tests and build pass. English sessions fetch no other locale. |
| 2. Internal pilot | Migrate the header, footer, search, consent, shared states, 404, `/` and `/results`. Include the chooser, title resolver, amounts, dates and mobile labels. | Pass the pilot test below. Use its message counts and review time to estimate the remaining work. |
| 3a. Read-only analytics | Cover Execution, Oracle, wallet, position and transaction details, Liquidity, Treasury, Protocol, Keepers, Trading Accounts, Sponsored and Infra. Migrate charts and share dialogs with their callers. | Exact-value, freshness, status, chart and cross-page comparisons pass. |
| 3b. Divisions and identity | Cover the leaderboard, wallet pages, badges, methodology, competition archive, registration and referrals. | Rank order, signed bytes, registration recovery and legacy links remain unchanged. |
| 3c. FX Sandbox | Cover the quiz, lessons, spending and revenue simulations, charts, inputs, validation and downloads. | Switching during an edit preserves the scenario. Existing `/hedge` links and both CSV formats still work. |
| 3d. Macro | Cover the hub, risk scanner, series, events, comparisons and methodology. Separate UI messages from editorial sources. | Deep links, replay selection and release windows agree across languages. No publication changes. |
| 4. Release translations | Review coverage against every route in `App.tsx` for each language. | All [release checks](#translation-and-release-checks) pass. Verify the deployed shell and representative deep links with saved, detected and unsupported locales. |

**Pilot test.** Extend [WeeklyResultsPage.test.tsx](../../apps/insights/src/pages/WeeklyResultsPage.test.tsx) with a populated historical `/results?week=<cursor>` fixture. Filter by handle, switch language and verify that the heading, count, date and accessible names update while the URL, search text, ranking, settlement asset and query key stay fixed. Repeat with an empty week and a failed refresh that retains saved results. In Playwright, check the mobile labels and reload to verify persistence.

## What ships together

| Surface | First public release | Separate follow-up |
| --- | --- | --- |
| Browser | Language chooser, page titles, navigation, controls, charts, tables, dialogs, explanations, errors, empty states and accessible names on all routes | Additional languages and scripts after their own review |
| Data and published writing | Localized labels and values derived from structured facts. Identify source-language material in place | Reviewed translations of Macro editorial content, tied to the exact source revision |
| Sharing and discovery | Localize controls, browser artwork, image exports, descriptions and suggested posts. Explain the English preview when sharing a public link | Localized public previews and indexable URLs if there is demand for language-specific links |
| Connected services | Translate Insights-owned guidance around authentication, consent and external links | Coordinate provider-owned dialogs, linked legal documents and other Plether apps with their owners |

At the baseline, [App.tsx](../../apps/insights/src/App.tsx) lazy-loads 33 page modules. There is no app translation catalog. A search for `en-US` and `en-GB` finds 241 lines across 69 non-test source files. Some of those formats are part of published data or time calculations. Classify each use before changing it. Also check implicit browser defaults such as `toLocaleString()` on Weekly Results.

## Runtime and catalogs

### Language choice

1. Use the allowlist in `src/i18n/locales.ts`. Read each translation’s BCP 47 tag, native name, direction and bare language alias from `translations.json`, with independent release settings in `release.json`. Use an explicit selection first, then the first supported entry in `navigator.languages`, then English. Match exact tags before approved aliases. Ignore invalid, disabled and test-only entries.
2. Reuse [browserPreferences.ts](../../apps/insights/src/utils/browserPreferences.ts) with `plether.insights.locale.v1`. Save only explicit choices, offer “Use browser language” and support tab or memory fallback when storage fails. Avoid a locale cookie. [The Pages Worker](../../apps/insights/public/_worker.js) bypasses public API caching for non-referral cookies.
3. Keep the keyboard-accessible language selector above the theme switch in the desktop Settings menu and mobile navigation drawer. Mark it with a globe and give it a translated name for screen readers. Use each language's own name and preserve search space, focus and drawer behavior. Update the document's `lang`, `dir` and [title](../../apps/insights/src/components/Layout.tsx) in the same render cycle.
4. Keep paths, hashes, queries and redirects unchanged. A shared link opens in the recipient's language. Switching must preserve form drafts, selected charts and filters, wallet connection, registration progress and query cache. Keep `captureReferralFromUrl()` at startup. Never key the router, query client or wallet provider by language.

### Messages and loading

Use **FormatJS (`react-intl`) and native `Intl`** in Insights. ICU messages let translators reorder variables and choose plural forms. Keep financial rounding in the existing domain code. Validate the dependency and build cost in the pilot before migrating the rest of the app.

- Define statically extractable descriptors next to each feature with stable semantic IDs, English defaults and translator notes. For example, `oracle.update.settledOrders` can use `{count, plural, one {# settled order} other {# settled orders}}`. Give compact labels their own IDs. Translate complete sentences, including punctuation and links. Supply React elements for rich text and escape interpolated values.
- Generate the English inventory and derive typed IDs from the English catalogs. Keep each translation beside its source in `src/i18n/<feature>/<tag>.json`. Group messages by shell, shared components and route family. Separate distinct meanings of “return”, “position”, “charge” and “share”.
- Mount a stable locale provider inside `BrowserRouter` above `Layout` in `App.tsx`. Resolve the initial preference at startup. Load the shell and active feature catalogs alongside the lazy page, including shared dependencies such as the Macro header pill. Bundle English defaults with their components. Fetch only the selected locale's versioned JSON assets from the same origin. Keep React and browser storage out of Worker, CLI and publisher modules.
- Commit a switch once the required catalogs are ready. Ignore superseded requests. On a failed switch retain the current language and offer retry. On cold start or route load failure use English defaults for missing content. Test that optional asset failures cannot trigger the global `vite:preloadError` reload in [main.tsx](../../apps/insights/src/main.tsx). Never expose a message ID to visitors.
- Resolve descriptors at render time. Pass an explicit formatter to pure presentation helpers, include locale in memo dependencies and keep raw query data independent of language. Give isolated tests and [Storybook previews](../../apps/frontend/src/stories/InsightsPreviewLayout.tsx) a deterministic provider with an explicit locale and no preference writes.

## Changes that protect correctness

### Separate labels from behavior

| Existing dependency | Migration and regression check |
| --- | --- |
| [Navigation](../../apps/insights/src/navigation/routes.ts) stores full and short labels, descriptions and English titles | Keep pillar IDs and matchers. Return title descriptors with named route values. Switch language on a detail page and verify the title, breadcrumbs, current tab and back button. |
| [PublishedResults](../../apps/insights/src/divisions/PublishedResults.tsx) infers gain or loss from the first character of a formatted return | Derive the color from the signed amount and denominator validity. Preserve the integer rounding in `divisions/engine.ts`. Check positive, negative, zero and unavailable returns with locale-specific signs. |
| [DecisionBreakdown](../../apps/insights/src/macro/desk/DecisionBreakdown.tsx) derives query values from English tabs. `ReportBreakdown` and `hedge/revenueForm.ts` branch on display text | Use stable view and scenario IDs. Verify `?breakdown=dots`, risk limits such as `0.15` and saved Sandbox choices select the same data in every language. |
| [TradeBreakdown](../../apps/insights/src/components/TradeBreakdown.tsx) matches fee labels and notices. [Share formatting](../../apps/insights/src/share/format.ts) infers a weekly period from English text | Carry charge and notice codes, explicit windows, raw basis points and asset symbols. Remove regexes over formatted text from UI and card paths. Compare the same fill on Wallet, Execution, Position, Transaction and the exported card. |
| [Mobile tables](../../apps/insights/src/index.css) inject nine English labels with `::before` | Render translated labels in the DOM or use translated `data-label` values with semantic headers. Check both the phone and desktop reading order. |

### Format at the display boundary

Start with [utils/format.ts](../../apps/insights/src/utils/format.ts), then migrate formatting in `src/api/`, `utils/positionFormat.ts`, `macro/desk/`, `hedge/` and page-local helpers. Cache formatters by locale and options. Preserve today's English conventions, including US number grouping and British-style UTC dates where used.

| Case | Required behavior and test |
| --- | --- |
| Settlement and P&L | Keep six-decimal amounts as integer strings or `bigint` through rounding. Use locale parts for grouping, digits, sign and decimal separator. Test values above the safe integer range, compact thresholds, missing versus zero and `-1` raw unit as `-0.000001 USDG` in English and `-0,000001 USDG` in German. Retain the release's actual settlement symbol, including mock USDC. |
| Prices, rates and counts | Preserve PLXY inversion and eight-decimal scaling. Test raw `94743619` as `1.05256` or `1,05256`. Convert 100 bps to +1% exactly once. Keep currency codes, precision and charge/rebate signs. Localize compact units, relative times, countdowns and plural forms, including zero. |
| Dates and charts | Keep UTC observations, 21:00 UTC Divisions boundaries, Gregorian release dates and day-only events intact. Preserve separately labeled local and Tokyo times. Test midnight and DST transitions. Replace `SeriesChart.tsx` date splitting with date parts and size `ChartTimeAxis.tsx` ticks for actual labels. Check tooltips, keyboard inspection and screen-reader values. |
| FX Sandbox | Migrate `hedge/Fields.tsx`, `format.ts`, `form.ts` and `revenueForm.ts` together. Parse localized digits, grouping and decimals under the field's edit locale. Validate each field's precision and range. Reject ambiguous input. Preserve incomplete drafts and reformat committed values on switch. English, Simplified Chinese, Japanese and Korean `1,234.50`, German, Spanish, Brazilian Portuguese, Turkish, Vietnamese, Indonesian and Italian `1.234,50` and French `1 234,50` must produce the same `1234500000n` amount. Test paste, blur, percent, integer customer counts and FX quotes. |
| Machine output | Preserve existing serialization of URLs, API payloads, identifiers, ABI inputs and exports. Keep numeric fields in their canonical format. Split `hedge/export.ts` units and breach reasons from UI strings. Compare both CSV exports byte for byte on the same fixtures. |

### Respect content ownership

- **API and wallet.** Map known status, mask, eligibility and error codes to messages. Use `InsightsApiError.code`, status and retry seconds for recovery copy. Give unknown errors a localized, actionable fallback without displaying arbitrary provider text. Keep raw diagnostic data available where inspection is the task. Preserve tier IDs, rankings, handles, addresses, hashes, contract names, ABI signatures and copied values.
- **Registration and referrals.** Translate the explanation around the signature. Pass [`challenge.message`](../../apps/insights/src/pages/DivisionsRegistrationPage.tsx) through verbatim and compare the bytes of [`buildReferralCodeGenerationMessage`](../../apps/insights/src/api/referrals.ts) in each locale. Preserve OAuth callbacks, consent versions and provider state. Keep [analytics categories](../../apps/insights/src/analytics/pages.ts) and opt-in behavior stable. Keep translated text, form contents and identifiers out of analytics.
- **Macro.** Translate catalyst labels, scenarios and report controls from stable keys. Format structured scaled values for display. Keep `macro/math.ts` schedule calculations, validators, builder output and the [legacy parser](../../apps/insights/src/macro/desk/legacyValue.ts) deterministic. Mark original statements, corrections and [published summaries](../../apps/insights/README.md#ai-summaries-and-pair-comparisons) with their source language. Later, key reviewed translations by locale, release slug or ordered pair, source revision and digest. Fall back to the original when stale. Keep translation off the live publication path.
- **Public previews.** The Worker and both CLI renderers use the shared renderer’s English defaults. Only the browser supplies route messages. For future localized links, design the URL, canonical and alternate tags, sitemap, Worker route validation and `previewQuery` cache key together. Include the locale in image URLs and cache tests. Bundle matching fonts in `scripts/build-worker.mjs` and compare browser, CLI and Worker output in Orange and Plum.

## Translation and release checks

1. **Catalog review.** Add an `i18n:extract` script to generate an English diff with each change. Include context, screenshots and a glossary covering directional versus net P&L, realized versus unrealized, VPI, LP tranches and forecast versus actual. A fluent reviewer checks translations in context. Domain owners review financial, consent and signing language. Record the reviewed source hash per message so an English edit flags translations for review.
2. **Automated checks.** Add `i18n:check` to [Insights CI](../../.github/workflows/test.yml). Fail on duplicate IDs, invalid ICU, incompatible arguments or tags, missing plural fallbacks and missing or stale translations for enabled locales. Flag new hardcoded copy in migrated files. Generate pseudolocales by expanding literal text while preserving ICU syntax, placeholders and tags.
3. **Regression tests.** Cover locale precedence, blocked storage, failed assets, switching races, error states and unchanged analytics payloads. Run `npm test` and `npm run build` from `apps/insights`, then `npm run macro:check -- --verify-built` for publication changes. Run `npm run test:storybook` from `apps/frontend` for the shared previews.
4. **Visual and accessibility review.** Follow [Insights frontend guidance](../../apps/insights/AGENTS.md) for every frontend change, including `npm run design:check` and manual review of affected routes beyond the defaults. Extend [design-review.mjs](../../apps/insights/scripts/design-review.mjs) beyond its fixed English locale and selectors. Preserve the English baseline. Inspect Plum and Ivory at 320, 390, 768, 1024 and 1440 px with expanded text and the candidate locale. Verify headings, numeric alignment, charts, focus, touch targets, accessible names and dialogs.
5. **Script coverage.** Check the bundled Latin fonts and local fallback fonts for Vietnamese, Simplified Chinese, Japanese and Korean on target devices. Verify that every supported script renders without missing glyphs. Exercise a right-to-left pseudolocale, use logical spacing and isolate identifiers with `bdi` or `dir="ltr"`. Review chronological axes and signed values before enabling an RTL language.
6. **Release and rollback.** Compare cold-start bytes and catalog requests against the baseline. Verify the English fallback with a blocked catalog request. If a translation changes financial meaning, breaks signing or makes a route unusable, disable that locale in the release allowlist and republish the app. A saved choice for a disabled locale must fall back through the normal language selection rules without changing data or links.
