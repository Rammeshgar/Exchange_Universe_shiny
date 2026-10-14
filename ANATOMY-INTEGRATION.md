# Anatomy in the running app

Open **How it works** beside **Refresh rates**. One click opens the dedicated
visitor guide, with scenario/playback controls and the mechanism visible together.
On phones the button remains labelled and the figure follows the compact controls.
Extra explanations and the glossary remain below; there is no disclosure to expand.
Technical state is separate: **About → Live server details — technical status**.

## Interactive revision

The default **Animated guide** gives four simplified visitor stories: compare
from saved observations; request newer rates; load missing daily history; wait
after a provider restriction. It explicitly says it is an example, not live API
activity. Example counts are never written into the real-status readouts.

The cabinet drawer slides, the request latch opens/closes, waiting cards appear,
and the provider press has an eased down/up stroke with a shank clipped at its
fixed crosshead. Click the mechanism or its plain-language buttons, play/replay,
pause, scrub the progress slider, choose a numbered step, or inspect at 4×.
The guide finishes rather than looping forever. Reduced motion uses Next step
instead of autoplay. Focus on the progress control pauses autoplay.

**Live app status** enables only after a validated server snapshot. Idle remains
idle: the teaching sequence is never used to imply real provider activity. The
glossary explains cache, provider, request, queue, cooldown and both timestamps.

The live mode is a practical, read-only explanation connected to the application's store.
It shows the latest cache age, active job, waiting
queue, active-plus-waiting history count, manual-refresh restriction and actual
quota-adapted automatic interval. The provider observation timestamp is shown
separately from cache age. Everything describes this one Shiny process's store,
not all workers or the hosting platform's durability guarantees.

The Anatomy cabinet, press, inbox and latch map those states onto a physical
machine. Select a part with a pointer, keyboard or touch to read its explanation.
Detail zoom is fourfold and reversible. Pause illustration leaves status updates
working. Escape exits detail zoom, then closes the panel and restores focus to its
trigger. The drawing follows the app theme and respects reduced motion.

## Boundaries and loading

- The visitor guide loads only when opened, and never enables server polling.
- Technical status loads only when its About disclosure is expanded. Only that
  open, visible disclosure receives five-second snapshots.
- Reading diagnostics never calls refresh, enqueue, retry, a provider job or a
  configuration loader. Existing store controls are unchanged.
- Payload fields are explicitly selected. There are no keys, raw provider
  responses, URLs, errors, queue arguments, cache paths or account objects.
- Parent/child messages require the exact iframe window and same origin; the
  frame accepts known enums, bounded counts and finite numeric metadata.
- Disconnection or fifteen seconds without a fresh snapshot changes the display
  to unknown/last-known. Client clocks far from the sampled timestamp also mark
  it stale; the UI never estimates remaining quota from traffic.
- The frame's content policy blocks network connections, external scripts,
  external fonts and form submission. It contains no analytics tags.
- Initial-page additions are a small scoped stylesheet and message bridge; the
  approximately 216 KB uncompressed figure is loaded on demand, not WebGL. Static geometry is
  precomputed; the browser uses the kit's projected axes without loading its
  unused geometry-building runtime. Teaching motion does not add provider traffic.

## Source and rebuilding

`R/store.R` adds a pure snapshot helper and a read-only diagnostics getter.
`app.R` adds the dedicated guide modal, optional technical disclosure and gated snapshot observer.
`www/app.js` adds the same-origin bridge, theme forwarding and close handling.

The compiled figure and license are included under `www/anatomy/`. They need no
Node runtime on shinyapps.io. To change the drawing or text locally:

```powershell
node scripts/anatomy/build.mjs
node scripts/anatomy/live-check.cjs
node scripts/anatomy/guide-check.mjs
& "C:\Program Files\R\R-4.3.2\bin\Rscript.exe" --vanilla scripts/anatomy/check.R .
```

Anatomy's MIT-licensed kit is vendored solely for reproducible builds; its license
is retained in source, in the generated HTML and beside the deployed figure.
Source used: anatomy commit e6600ffc4e8e6620eeb45bf49bcdbd5e4b84163f.

## Checks performed on 14 October 2026

- 18 R snapshot/syntax checks passed, including independent fetch/attempt ages,
  the exact 300-second boundary, finite/infinite cooldowns, duplicate work,
  active history accounting, missing-symbol capacity and read-only state.
- 18 offline browser-behaviour checks passed, including dedicated guide layout
  behaviour, technical-only mode, malformed/cross-origin
  messages, visible-card counts, stale/disconnected display, reduced motion,
  offscreen/closed gating, detail zoom, non-hover explanations, physical motion,
  pause, finite playback and separation of teaching/live counts.
- 10 pure timeline checks passed for the four stories, continuous press stroke,
  simplified request accounting, bounded values and finite endpoint.
- The actual Shiny app was reviewed locally with cached observations and a
  deliberately locked store, using a runner that skips credential loading and
  disables provider jobs. Real Shiny snapshots reached the iframe, updated their
  timestamp and matched the store's cached observation/queue state.
- Lazy loading, theme forwarding, close/reopen, keyboard controls, Escape and
  focus return to About were verified in the in-app browser.
- Phone-width review: outer page 390/390px and iframe 293/293px, with no horizontal
  overflow in the initial integration. In the interactive revision, a native
  gallery phone-width toggle provides a 390px frame; its usable document width
  and scroll width both measured 375px (the remaining 15px is its scrollbar).
  Steps and metrics adapt to two columns. The browser's page-wide viewport override
  did not apply reliably during this revision; these are embedded-figure checks,
  not a new full-page mobile Lighthouse run.
- Line checker reported zero problems in both themes, normal/detail states.
  Four-times cabinet, worker, inbox and gate views were inspected; a die stem,
  drawer shoes and rail seats were added after that review. Maximum inventory:
  78 solids (eight waiting cards and the example press sheet are conditional;
  cabinet sheets are illustrative). New detail includes supported/clipped press
  tooling, rooted rail scales, fasteners and an edge-to-edge side seam.
- No pipes, round bodies, shaders or turning groups are used; corresponding
  geometry/orbit audits are not applicable. This is not a full accessibility,
  security or browser-performance audit. Reduced-motion/offscreen assertions are
  fixture checks, not a throttled mobile hardware benchmark.

The owner reported publishing the Shiny update on 14 October 2026. The browser
checks above used the local offline preview, not a post-deployment public audit.
The GitHub source update is prepared separately; preparing it is not a push.
Preview screenshots and the offline runner remain outside this repository.

### Discoverability revision

The new guide was verified at desktop and 390×844 phone viewport sizes. The whole
mechanism and playback controls are visible on opening; neither page nor iframe
has horizontal overflow. Scenario selection works without automatic scroll jumps.
Keyboard Tab/Shift+Tab wraps between the guide's outer close controls; Escape from
the iframe closes the dialog and returns focus to How it works. The technical
About frame remains unloaded until expanded and opens in actual-status mode.
Existing geometry is unchanged. These checks are not a full accessibility audit.

The separate `Anatomy-Portfolio-Lab` folder contains the standalone guide and two
unmodified Anatomy references (measurement gauge and desktop computer), with
attribution and MIT license. Its loopback-only static server runs independently
of R at http://127.0.0.1:4896/ . Keyboard typing and Escape power-off were exercised
in the computer reference. Neither reference is an implemented portfolio feature.
The standalone final guide was loaded without browser warnings/errors. The
functional checks above do not constitute a full security/accessibility audit or
a measured mobile frame-time benchmark.
