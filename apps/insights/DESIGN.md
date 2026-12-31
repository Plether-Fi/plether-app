# Plether Insights design

Read this guide before every Insights frontend change, including shared UI, styling, data presentation and responsive states. Follow [the frontend skill](.agents/skills/insights-frontend-design/SKILL.md) through the [ten consistency checks](#ten-consistency-checks), screenshot review and corrections.

## What users need to see

Insights is a public PLXY dollar-index perpetuals dashboard, explorer, competition record and FX sandbox. The overview is the entry point. The Level 01 dollar perps brief identifies three readers and their priorities.

| Reader | First question | Layout consequence |
| --- | --- | --- |
| Alex, macro event speculator, primary | What changed and can I trust the mark right now? | Lead with the mark, market status, timestamps and execution conditions. Keep stale data and liquidation warnings visible at phone widths. |
| Ben, macro investor | How much cash is tied up over a month? | Align comparable figures and their periods. Distinguish exposure, costs, collateral and loss reserves. Put definitions near the figures. |
| Clara, portfolio risk lead | How much downside remains after a hedge? | Pair baseline and scenario, identify assumptions and units, and keep remaining loss next to the outcome. Preserve explanatory text when stacking. |

## One system

Use **Fluent 2 for web** for layout, spacing and type sizes. Its four-pixel unit maps to Tailwind v4, including the small offsets already used in dense rows. Its 640 and 1024 transitions match the existing table and navigation changes. A twelve-column layout supports both paired comparisons and an unequal primary/detail split. Keep React 19, TypeScript, Vite, existing components, Plether fonts, square surfaces, Plum and Ivory. No component library or second spacing scale is needed.

### Source review

These are the alternatives considered. Only the Fluent row governs implementation. Native points and dp are platform units.

| Official guidance | Layout and spacing | Adaptation and hierarchy |
| --- | --- | --- |
| [Apple HIG](https://developer.apple.com/design/human-interface-guidelines/layout) | Align leading edges, indent subordinate content, group by proximity and respect safe areas. Numeric TV grids are platform-specific. | Compact and regular in both axes. Preserve tasks through resizing, disclosure, text growth and localization. |
| [Material 3](https://m3.material.io/foundations/layout/canonical-examples/overview) | Feed, list and detail, or a dominant pane with roughly one-third support. Align to [shared guides](https://m3.material.io/foundations/layout/grids-spacing/grids) and group related items. | [Width transitions](https://m3.material.io/foundations/layout/breakpoints/overview) at 600, 840, 1200 and 1600 dp. Reveal panes as space permits. |
| [Fluent 2](https://fluent2.microsoft.design/layout) | Flexible 12-column model, four-pixel ramp with optical steps. Center icons, align text and use whitespace to signal rank. | 320, 480, 640, 1024, 1366 and 1920. Resize, move, reflow, disclose or restructure the view. |
| [Carbon](https://carbondesignsystem.com/building-blocks/foundations/spacing/overview) | Fixed steps from 2 through 160px. Parent stacks own gaps. Give dense data quieter surroundings. | [2x Grid](https://www.carbondesignsystem.com/building-blocks/foundations/2x-grid/overview) uses 4, 8 and 16 columns at 320, 672 and 1056, with wider stages at 1312 and 1584. |
| [Atlassian](https://atlassian.design/foundations/spacing/) | Fractional and whole multiples of 8px from 0 to 80. Repeat gaps for peers, vary them for rank. | [Grid](https://atlassian.design/foundations/grid/) uses 2, 6 or 12 columns across 320, 480, 768, 1024, 1440 and 1768. |
| [Ant Design](https://ant.design/docs/spec/layout/) | 24 columns, 8px rhythm, fixed gutters and fluid content. Define span boundaries explicitly. | [Grid](https://ant.design/components/grid/) starts fluid and changes at 576, 768, 992, 1200, 1600 and 1920. A side rail may stay fixed. |

## Grid and reflow

Use `insights-shell` for header, section navigation, main and footer boundaries. It centers the existing 80rem content frame, including its insets. Children inherit these edges. Do not add a second page gutter. These are Insights mappings of the Fluent ranges at a 16px root.

| Width | Variant | Shell inset | Composition |
| --- | --- | --- | --- |
| 320–479 | base | 12 | Stack sections. Compact branding, drawer, wrapping section links and mobile activity list. |
| 480–639 | xs | 16 | Allow pairs of short controls. Keep the primary reading order. |
| 640–1023 | sm | 24 | Two equal panels or three short metrics where labels fit. Local table scrolling. Keep drawer. |
| 1024–1365 | lg | 32 | Show primary navigation. 12 tracks, 6+6 comparisons or 8+4 primary and detail. |
| 1366–1919 | xl | 32 | More room for search and navigation. Place activity and leaders on 7+5 tracks. |
| 1920+ | 2xl | 32 | Center the capped frame. Let outer whitespace grow. |

Use `grid grid-cols-1 gap-4 lg:grid-cols-12 lg:gap-6` with `min-w-0 lg:col-span-6` for paired panels. Equal subgroups may use simpler equal tracks. Use 12–16 for compact gutters, 16–24 between panels, and zero inside a band with shared rules. Order the DOM by reading priority. Keep related controls next to the data they affect. Wrap grouped actions and grow rows before dropping details into disclosure. Keep long tables in their own `overflow-x-auto` region, retain column headings and keep identifiers copyable. Never hide page overflow to mask a broken layout.

Below 1024, reflow Divisions rankings into two columns within each row. Group rank with badge, wallet with weekly return, and outcome with net profit. Leave the table header available to assistive technology. The overview keeps the two activity tables stacked until both fit at xl. Below 640, reflow each trade and leader row so the amount, P&L and weekly return stay in view without horizontal scrolling.

## Plum and Ivory

Plum is the default for market monitoring. Ivory uses warm paper and forest ink for reading tables and comparing scenarios. Both themes use the same components, hierarchy and layout. The toggle applies to the whole document, including dialogs, wallet controls and charts. Preserve the visitor's choice. Read the previous `white` value as `ivory` before first paint and in React, and save only `plum` or `ivory`.

Choose by meaning. The names below correspond to `--color-*` in [tokens.css](src/tokens.css) and to Tailwind utilities such as `text-interactive` and `bg-warning/10`. Keep color values in the token file. Match browser chrome and third-party theme settings to these roles.

| Role | Plum | Ivory | Use |
| --- | --- | --- | --- |
| `app-bg`, `surface-panel` | Deep aubergine and lighter plum | Warm ivory and near-white | Let the change of surface separate sections. Use low-opacity `brand-border` rules between cells. |
| `surface-canvas`, `surface-raised` | Inset plum and lifted mauve | Warm inset and pale teal | Separate chart fields and selected controls. |
| `content-primary`, `content-secondary`, `content-tertiary` | Warm white to muted lavender | Forest ink to slate | Lead values, supporting text, then captions. Use neutral text for zero or unavailable values. |
| `interactive`, `on-accent` | Peach and deep plum | Deep teal and warm white | Links, selected controls, focus rings and primary actions. Use `on-accent` on solid action fills. |
| `brand-detail` | Soft peach | Dark copper | Small noninteractive section labels and editorial accents. |
| `neutral-info` | Dusty lavender | Slate | Versions, static metadata, open and close actions. Use the `info` pill for a known fact and `unknown` when the fact is missing. |
| `positive` | Mint | Emerald | Gains, verified success or confirmed health. |
| `negative` | Rose | Crimson | Losses, blocked actions and failures. |
| `warning` | Gold | Amber | Stale or degraded data, constraints and pending checks. Show age or context alongside the warning. |

For existing utilities, `brand-peach`, `brand-orange` and `brand-yellow` resolve to `interactive`, `negative` and `warning` respectively. Use the semantic names for new work. Never use a failure color for navigation or a success color just because data loaded.

Use `chart-blue` and `chart-violet` for long and short exposure, and `chart-gold` and `chart-accent` for senior and junior capital. Keep the same series color in the plot, legend and readout. A short position can be profitable. Show direction separately from signed P&L. Give comparisons a label, sign, marker or line style so color alone never carries the distinction.

Macro uses the default `SlidingGroup` indicator with `interactive` text for time, session and view controls. Use `chart-blue` for Long and `chart-violet` for Short throughout Macro. The USD exposure selector uses the same sliding indicator with a 10% tint and a 75% border in the selected side’s color. An individual PLXY return changes color at zero. When comparing release dates, use a stable series color per date across the plot, readout and table, with `chart-cyan` and `chart-lime` available for the extra paths.

Check actual foreground and background pairs, including tinted badges within banners. Target at least 4.5:1 for normal text and 3:1 for large text and essential graphical marks. Compare both themes on the same route at phone and desktop widths. Check focus, hover, selection, stale data and unavailable data in each.

## Tokens and components

[Shared tokens](src/tokens.css) are the source of truth. Use Tailwind utilities in JSX and the corresponding variables in CSS. Each numeric spacing step multiplies `--spacing` (0.25rem or 4px at the default root). For example, `gap-4` and `var(--space-16)` both give 16px. Keep the pixel-named CSS aliases in `:root` outside `@theme` so they cannot override Tailwind's `space-y-*` utilities. Dimensions scale with rem unless intrinsically tied to content or a stroke.

| Purpose | Allowed spacing in px | Examples |
| --- | --- | --- |
| Flush edges, fine alignment | 0, 2, 4, 6, 8, 10 | `mt-0.5`, `gap-1`, `gap-1.5`, `gap-2`, `px-2.5` |
| Rows, panels, controls | 12, 16, 20, 24 | `py-3`, `p-4`, `p-5`, `sm:p-6` |
| Sections and breathing room | 28, 32, 36, 40, 48, 52, 56 | `space-y-7`, `gap-8`, `py-10`, `py-14` |

- Let the parent set the rhythm. Keep label and value closer than adjacent metrics. Repeat the same insets across a panel's heading, rows and footer. Reserve more space around a new section than between its rows. Avoid stacked margins or decorative empty cards.
- Use `Panel`, `StatusPill`, `SlidingGroup`, `Modal` and the existing action styles. Use square corners (`--radius-surface`) for panels, buttons, inputs and dialogs. Reserve `rounded-full` for circles and status pills. Hairlines can be 1px.
- Use `--size-touch` (44px) for standalone mobile actions and `--size-control` (36px) for compact desktop controls. Use `action-target` for secondary action links. The same minimums apply to primary actions and grouped buttons. Use one focusable slider with step controls for dense interval timelines. Keep hit regions distinct. Center icons in their box. Prefer 16, 20 or 24 for icons. Allow labels to wrap and inputs to grow. Use named container widths for dialogs, tables and constrained text.
- Size components with the spacing steps above. For larger measures use multiples of 16px starting at 64px, or a named role. Use `tier` for the large badge, `rate` for a numeric column, `readout` for four lines of chart data, and `pin`, `pin-offset`, `chart-key` and `chart-inset` for chart annotations. Keep dialog height, safe areas, wallet options and ABI content on their own shared roles.
- Use the existing semantic color pairs for surfaces, content, status, focus, selection and charts. Verify both themes. Pair a sign or status label with color. Keep focus rings visible, respect reduced motion and reserve safe area insets for fixed actions.
- Do not use ad hoc CSS lengths, bracketed literal sizes, alternate breakpoints or inline pixel adjustments. If the scale cannot express a recurring need, define a named role in the shared tokens and document it here. Sandbox-only roles in [its theme](src/hedge/theme.css) derive from the same primitives. Fluid fractions, measured charts, SVG viewBox geometry, intrinsic aspect ratios and safe areas may follow their data or environment.

### Hierarchy and alignment

Use the [Fluent web type ramp](https://fluent2.microsoft.design/typography) with Uncut Sans for reading, the display serif for page titles, and monospace with tabular figures for comparable values, addresses and times.

Simplified Chinese, Japanese and Korean use local script fonts from the same type tokens. Keep Latin digits and units in the existing faces. Use system fallback for Vietnamese vowels outside the bundled font. Apply strict line breaking in Chinese and Japanese and keep Korean words together where space allows. Check dense labels and mixed-script amounts in both themes at phone widths.

| Role | Utility | Size / leading in px |
| --- | --- | --- |
| Small secondary annotation, caption | text-2xs, text-xs | 10/14, 12/16 |
| Rows, body, labels | text-sm | 14/20 |
| Strong body, subsection | text-base, text-xl | 16/22, 20/26 |
| Metric, compact heading | text-2xl, text-3xl | 24/32, 28/36 |
| Page title, feature value | text-4xl, text-5xl | 32/40, 40/52 |

Use one h1. Use `DashboardHeading` on peer dashboards. Start at the shell edge with 12px gaps between the section label, 28px title (32px from sm) and description. Place actions next to or below the heading. On the overview the mark leads visually and the accessible title identifies the page. Put context, period and freshness near the main value. Use h2 for sections and h3 for subgroups. Align labels to the start, amounts and corresponding table headers to the end, and adjacent values to a common baseline. Do not shrink critical numbers to annotation size. Separate unavailable values from zero and show stale, loading, empty and error states deliberately.

## Ten consistency checks

Run all ten on every frontend change. Apply each rule to every new surface that presents the same information. The [automated suite](scripts/check-design-consistency.mjs) exercises representative cases. Extend it when a new state, chart, table or rendering path introduces a way to break a rule.

| # | Rule | What must hold in Plum and Ivory |
| --- | --- | --- |
| 1 | Position returns | Identify directional P&L as realized or including unrealized P&L. Show position ROI on peak margin and state that both figures exclude fees, VPI and settlement adjustments. Keep page, wallet, receipt and share cards consistent about units and rounding. Reserve “net” for reconciled amounts. A closing fill alone cannot establish the position’s after-cost return. |
| 2 | Charges and rebates | Use `VpiImpact` for trader-facing impact. Charges are negative and rebates positive. Keep a separate nonzero spread visible even at zero VPI. Preserve sub-cent signs, expose precision and distinguish zero from missing data. Compare the same fill across Wallet, Execution, Position and Transaction. |
| 3 | Selected trade direction | A point keeps the sign and colour of its own fill during hover, focus and touch selection. Indicate selection separately. Test a gain in a losing period and a loss in a profitable period. |
| 4 | Touch and timeline controls | Below `lg`, give primary, secondary and grouped actions at least 44 × 44 CSS pixels. Use `action-target` for standalone links. Dense intervals use one focusable `IntervalTimeline` with labelled steps. Reach every interval by keyboard and touch, including both ends at 320px. Preserve vertical scrolling. |
| 5 | Source and freshness | Pair each block with its own observation and show the source and UTC time. Distinguish protocol telemetry, pool snapshots and the archive’s competition indexer. Keep healthy context visible. A missing or failed protocol observation must never inherit an archive block. |
| 6 | Status and navigation | Keep zero counts and unavailable values neutral. Show warnings separately with context. Use `interactive` for navigation and hover. Show the current section on desktop and in the mobile drawer, with `aria-current="page"` for an exact match and `location` for its active parent on detail views. |
| 7 | Graphical contrast | Essential marks must reach 3:1 against their adjacent surface after opacity and overlays. Verify inactive and selected states independently. Turnover volume bars and their key share `chart-accent` at 80% for the resting state. Check rendered pixels when a chart or its backdrop changes. |
| 8 | Chart meaning and input | Match the series, legend and readout. Only show keys for visible marks in the current mode. Preserve equivalent pointer, touch and keyboard inspection through `chartInspection`, with visible focus, meaningful values, arrow stepping and Home/End. Check switching modes and clearing selection. |
| 9 | Dashboard hierarchy | Use `DashboardHeading` for Markets, Liquidity and System dashboards. Align label, title and description with the shell inset, with 12px gaps and 28px titles rising to 32px at `sm`. Verify long headings and adjacent actions after wrapping. |
| 10 | Numeric columns | Align amounts, counts, percentages, latency, balances and block numbers to the end of their columns, including headers and nested flex rows. Keep identifiers and labels at the start. Check the first and last columns, long addresses and missing values in local phone scrollers. |

## Required verification

From `apps/insights`, run `npm run design:check` for every frontend change. It runs lint, token validation, the ten regression checks and the default Chromium screenshot matrix. `npm run lint` also enforces the ten checks on its own. A missing, skipped or failing required suite blocks sign-off.

Use the [frontend skill](.agents/skills/insights-frontend-design/SKILL.md) to cover affected routes and interactions beyond the defaults. Open the screenshots and inspect both palettes on phones and desktops. Check comparable edges and baselines, spacing between groups, prominence of the primary answer and phone usability. Fix defects, repeat the checks and review fresh captures. Report unavailable states as unverified. A passing fixture or fallback cannot establish that a populated live view works.
