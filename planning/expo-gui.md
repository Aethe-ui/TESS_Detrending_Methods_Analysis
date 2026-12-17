# TESS Expo • Can we remove a brightness drift without erasing a planet?

## Exhibit concept

Let a visitor choose a known dip, predict which method will preserve it, then reveal the measured result. The presenter can switch to a five-minute technical tour for judges. Design for one laptop connected to a 16:9 projector, with a mouse or trackpad, no network and no installation at the venue. Confirm screen size, time slot and venue restrictions before final rehearsal.

The companion expo-preview.html is a navigation and interaction prototype. Its comparison chart uses recorded results. It is not the full application.

## Visitor journey

| Screen | Main interaction | Evidence and explanation |
|---|---|---|
| 1 · Meet the star | Brush the full 18,278-point WASP-126 light curve. Toggle SAP, PDCSAP, transit masks and gap markers. Zoom to a dip. | Explain one target, Sector 1, two minutes per sample, eight known events. Draw breaks at gaps. Explain that instrument effects and stellar changes both affect brightness. |
| 2 · Transit lab | Choose quiet, ramp or noisy data, duration, depth, trial and two methods. Guess which is closer, then reveal. | Synchronize original, injected, fitted trend and cleaned panels. Show true and recovered depth, signed relative error and the ±20% success band. Mark which dip is artificial. Show unsupported outcomes explicitly. |
| 3 · Inside the algorithms | Select two of eight method cards. Animate a window over a fixed example one step at a time. Switch from intuition to equations and implementation. | Show which samples enter each fit, edge effects and actual parameter units. For global models show the whole segment. Map each example to source, fitted curve and limitations. |
| 4 · Drift challenge | Choose linear, ramp, two-day low/high sine or half-day sine. Compare the truth with the recovered change and residual. | Show paired RMSE and MAE in ppm, overlap counts, whole series vs ramp vs segment 2. Explain why the short wave is difficult. Separate direct estimates from paired estimates. |
| 5 · Real transits | Step through all eight observed events. Overlay cleaned SAP and PDCSAP and inspect their depth difference. | PDCSAP is a reference, not ground truth. Use identical valid samples. Explain why real transits stayed in these fits. |
| 6 · Findings | Switch between six or eight methods. Filter by region, duration and depth. Compare accuracy, success, usable counts and runtime. | Use paired trial IDs. Show counts before percentages. Include a region heatmap, paired differences, block intervals, parameter sensitivity and method guide. Keep locked settings distinct from sensitivity runs. |
| 7 · Evidence desk | Expand the pipeline, formulas, audit records, limitations and documents. | Show 540 planned → 420 feasible → 96 reserved + 324 held out. Only 72 quiet cases selected parameters. Show 24 noisy diagnostics, 316 common eight-method cases, ten held-out blocks, the approved 0.65-day ramp and the 0.3-day exponential decay constant. Link local PDFs, tables and reproducibility instructions. |

## Algorithm cards

| Method | Visual explanation | Frozen setting | Caution |
|---|---|---|---|
| Tukey biweight | Fade samples with low robust weights | 1 day | A zero MAD uses the median |
| Rolling median | Sort the samples inside the highlighted window | 1 day | Edges truncate the window |
| LOESS | Draw the local fitted line and nearby points | 2-day nominal scale | Actual span depends on density |
| Smoothing spline | Trace the smooth curve and show degrees of freedom | 4-day nominal scale | A flexible fit can absorb dips |
| Savitzky–Golay | Fit a local quadratic on real timestamps | 2 days | Gaps can leave too little support |
| Polynomial | Fit a cubic separately to each segment | Degree 3 | Limited response to rapid changes |
| SSA | Show half-hour bins, embedding matrix and leading component | 192 bins | Missing bins constrain interpolation |
| Gaussian process | Display covariance decay with time separation | 4-day length scale | Fixed kernel and half-hour binning restrict resolution |

## Screen and control design

Use a dark navy background, high-contrast off-white labels, cyan observations, amber truth and lilac estimates. Distinguish lines by dash pattern and direct labels. Place the plot across two-thirds of the screen with a compact explanation panel beside it. Keep the question, active cohort, units and sample size visible. Use at least 20 px presentation text and 44 px targets. Support Tab, Enter, arrow navigation, reset, full screen and reduced motion. Never rely on hover or colour alone. A short plain-language caption comes first. Technical details expand on demand.

Default to a quiet 3-hour, 0.30% held-out case chosen by stable trial ID before inspecting outcomes. Disable noisy 3- and 6-hour choices and explain the longest continuous span of 2.967 hours. Restrict controls to real trial combinations. Keep filters consistent across screens and show when a filter has changed the denominator. Offer a clearly labeled teaching simulation only as a later extension, isolated from benchmark data.

## Three-minute presenter route

1. **0:00–0:25** Show the raw curve. Ask which dips are worth preserving and point out the gap and ramp.
2. **0:25–1:10** Inject a known dip using a saved trial. Invite a guess between a cubic and a spline. Reveal the curves and error. Explain why one example cannot rank methods.
3. **1:10–1:40** Open a local quadratic fit and switch to a segment-wide cubic. Highlight the different data used by each.
4. **1:40–2:10** Switch from the ramp to the half-day wave. Highlight Savitzky–Golay’s 25.4 ppm overall ramp error versus 148.6 ppm in the ramp itself. Even the smallest half-day error was about 1,053 ppm.
5. **2:10–2:35** Show an observed transit and explain the reference series.
6. **2:35–3:00** Compare common-support results. Cubic and spline errors were both about 8.19% on 316 trials. The noisy subset had only 8–9 successes in 36 trials per method. End with the measured trade-off and the single-star limitation.

For a 60-second queue demo use screens 2, 4 and 6. For judges add the split, local support rules, normalized flux formula, paired bootstrap intervals and trial-level evidence.

## Build plan

Prefer local R Shiny and bslib, both installed, with a separate expo/ directory. Use Shiny plot brushing and lightweight local JavaScript for synchronized cursors. Keep the research scripts and frozen outputs read-only. Precompute compact display datasets once with Rscript. No live model fitting, internet, CDN, account or cloud service is needed on the floor. Bind to localhost. Make a standalone HTML backup with selected curves and results and retain the three PDFs.

| Owner | Deliverables | Acceptance |
|---|---|---|
| Worker 1 | Shell, accessible navigation, star view, transit lab and algorithm illustrations | Exact trial alignment, explicit masks and gaps, no fake combinations |
| Worker 2 | Data export, B/C views, findings dashboard, local document links and offline fallback | Every displayed metric matches a frozen table with explicit units, setting and denominator |
| Reviewer | Independently verify exports and calculations, test projector layout and offline recovery | Sign off on chart data, provenance, support, keyboard navigation, restart and fallback |
| Coordinator | Agree on the data contract, integrate modules, prepare launch script and presenter notes | Fresh offline launch, timed rehearsal, restore default screen in one click |

### Data contract

- Use data/preprocessed_light_curve.rds for time, segments and masks. Use results/split_manifest.csv for trial metadata. Public examples default to held-out IDs.
- Read data/injections.rds and the verified A caches under logs/run01/A by trial ID. Map trend columns through the frozen registry and locked settings. Export cropped time series at native cadence around each event. Existing results/A/traces.csv contains only representative median fits. Do not relabel them as other methods.
- Use results/A/common.csv for paired results and primary.csv for coverage by method. Validate filters against results/P12a. For success on supported cases, exclude unsupported rows from the denominator and display their count separately. Keep success per planned trial separately labeled.
- Read matched B/C predictions from logs/agent2/P11b and align with the original timestamps and truth vectors. Verify displayed errors against results/P12b/B_errors.csv and C_events.csv. When a cache is unavailable show an existing verified plot or label the curve unavailable.
- Use results/P12b/runtime_locked.csv with timing source visible. Never mix cached update times with full-fit times. Apply ppm = fractional flux × 1,000,000. Keep relative depth error in percent.
- Include file hashes, source columns, cohort, units and build date in a display manifest. Exclude personal paths, unrelated files and raw-data downloads. Confirm permissions before public distribution.

### Milestones and tests

1. Freeze the story, approved assets and venue constraints. Export one trial per region, five drift examples and all eight observed events. Independently recompute a displayed depth and drift error.
2. Build the three-minute path first, then the eight cards, full filter grid and judge details. Prefer prerendered plots over any incomplete demo.
3. Check every valid combination, blocked choices, unavailable rows, rounding and resets. Assert 324 core and 316 extended trials, with 104 quiet, 176 ramp and 36 noisy in the extended cohort. Check 17,212 versus 16,780 B timestamps and eight C events.
4. Rehearse at 1366×768 and 1920×1080 with Wi-Fi off. Target cold start under ten seconds and cached interactions under 250 ms. Measure these before claiming performance. Practice recovering from a closed browser and switching to the offline backup.
5. Before expo day confirm the project title, researcher names and credits, author review, display permissions, charging, spare adapter and second copy. Keep publication and external sharing separate from the local demo.
