# Plether Insights on mainnet

Open [Plether Insights · Mainnet](https://eu.posthog.com/project/208816/dashboard/1257761)
in PostHog EU. The dashboard contains 23 charts and a note on consent.
Most charts cover the last 30 days. Weekly retention covers six weeks.

| Section | What to look for |
| --- | --- |
| Traffic and returning visitors | [Unique browsers](https://eu.posthog.com/project/208816/insights/Y6hhDSYq), sessions, page views, visible time, daily and monthly visitors, [weekly returns](https://eu.posthog.com/project/208816/insights/rXQZuVmG), referring domains, countries and devices |
| Page views, paths and time spent | Top pages, average visible time by page, [transitions between pages](https://eu.posthog.com/project/208816/insights/K928GEph), Macro topics and Risk Scanner views |
| Search and feature use | Action types, search categories, filters, tabs, disclosures, [Macro and Risk Scanner controls](https://eu.posthog.com/project/208816/insights/xIK6MUGo) and explorer tools |
| Trade and Vaults conversions | Clicks by page, [clicks and app sessions](https://eu.posthog.com/project/208816/insights/agdHdpFt), [trades](https://eu.posthog.com/project/208816/insights/RTZnfAP3), [trades after funding](https://eu.posthog.com/project/208816/insights/CH3gnTo8) and [Vaults deposit requests](https://eu.posthog.com/project/208816/insights/aoW26VXZ) |

## Reading the numbers

Only consenting browsers send events. A browser identifier lasts up to 90 days.
Clearing storage, changing devices or declining and later accepting can split visits.
Time averages include only recorded page leaves and exclude time in hidden tabs.
Page names combine all details of the same type. Search categories omit search text.

The two sites ask for consent separately and share no visitor ID. A copied link
can also produce a tagged arrival. Compare clicks and arrivals in aggregate.
The [app funnels](../../apps/frontend/src/analytics/README.md#coarse-insights--macro-arrival-attribution)
follow ordered actions on the same app load within one day. The two trade funnels
overlap. A confirmed Vaults request can still await settlement.

## Checking a rollout

1. In PostHog Activity, filter by `env=mainnet` and `$host=insights.plether.com`.
   Check for `$pageview`, `$pageleave`, `insights interaction` and
   `insights outbound clicked` as consenting visits arrive. Expect route templates
   in `$pathname` and a category in `page`. No raw identifiers should appear.
2. Check `$host=app.plether.com` with `env=mainnet`, `src=insights` and
   `arrival_destination=trade` or `vaults`. Both app builds must ship for the full
   dashboard to populate. A single dashboard-wide host filter hides one side.
3. If a chart stays empty, compare its filters with [the client](../../apps/insights/src/analytics/client.ts)
   and [interaction labels](../../apps/insights/src/analytics/interactionTypes.ts).
   Check the date range and consent before interpreting an empty chart as no traffic.
   The integration cannot recover earlier visits.
