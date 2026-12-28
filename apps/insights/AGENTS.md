# Insights frontend

For every new or modified frontend page, including changes to shared components, styles, data presentation and responsive states, first read [DESIGN.md](DESIGN.md) in full and use [$insights-frontend-design](.agents/skills/insights-frontend-design/SKILL.md). Read the file directly if the skill is absent from the session catalog. This instruction is local to `apps/insights`.

For every frontend change, run `npm run design:check` from `apps/insights`. It includes [all ten consistency checks](DESIGN.md#ten-consistency-checks) and the default Chromium matrix. Also capture each affected route and interaction outside the defaults. Open the Plum and Ivory screenshots on desktop and mobile, inspect alignment, whitespace, hierarchy and mobile adaptation, fix defects and verify again. Report the checks, evidence and any blocked states. Do not sign off on skipped checks or uninspected changes.
