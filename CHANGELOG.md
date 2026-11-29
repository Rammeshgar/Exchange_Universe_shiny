# Changes

## Compact desktop layout — 29 November 2026

- Kept the currency cards, provider incident notice, chart, map and their controls on the first screen in typical desktop windows, including 125% display scaling with six comparison currencies.
- Preserved natural scrolling, readable controls and responsive mobile layout when the available height is too small for both figures.
- Added an offline browser regression for both themes, the incident banner and scaled/short viewports.

## Interactive rate guide — 14 October 2026

- Added a labelled **How it works** action beside Refresh rates. The dedicated
  guide opens directly to its controls and figure, without an About disclosure.
- Added four animated teaching examples with playback, scrubbing, numbered steps,
  part inspection and reversible detail zoom. Examples never start provider work.
- Kept actual server state separate in About, using an allowlisted read-only
  snapshot only while the technical panel is open and visible.
- Preserved reduced-motion alternatives, theme support and keyboard access;
  added dialog boundary focus handling and focus return to the guide's trigger.
- Added source/build scripts, retained Anatomy MIT notices and documented limits.
- Passed 46 focused checks and reviewed the actual app locally at desktop and
  390-pixel phone widths. These are not a full audit or performance certification.
- Added current guide screenshots and updated the README. The owner reported
  publishing this app update to Shiny; publishing source does not deploy Shiny.

## Remastered source update — 8 October 2026

- Replaced the original dashboard entry point with a modular `app.R` application; previous repository files are preserved by the update procedure.
- Added linked country/currency exploration, currency comparison, amount conversion and detailed data views.
- Added optional 3D plots, fullscreen controls, CSV/PNG exports, saved views and share links.
- Refined responsive settings, themes, typography, chart tooltips, map interactions and form labeling.
- Added local branding assets and self-hosted fonts.
- Hardened shared request backoff, history queue bounds and date validation. Owner-run focused mocked regressions reported 26 passes; this is not a full security audit.
- Fixed hash navigation and share URLs resolving against worker-specific Shiny base paths. Duplicate chart-library downloads disappeared in the subsequent supplied report.
- Reverted deferred chart/map slots after they caused a blank map and overlapping layout. Direct widget loading is retained; DataTables and optional 3D remain on-demand.
- Documented automatic public analytics-tag loading, preserved opt-outs and denied storage consent without explicit allowance.
- Completed dependency-lock entries for R recommended packages needed during deployment.

Remaining work: performance optimization with live interaction verification, complete security/accessibility review, durable archival storage, and an optional independent project page. No Netlify migration is included.
