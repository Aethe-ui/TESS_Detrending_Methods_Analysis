# Held-out analysis specification · 17 December 2026

Recorded before tuning completed. Keep the approved objective and selection procedure in P10a. No B or C tuning. Use full-grid outputs only as labeled sensitivity analyses.

## Transit preservation
Use absolute relative depth error (%) for the primary loss. Summarize signed bias, median and IQR of losses, within-20% success and failures with explicit denominators. Report both six-core and all-eight comparisons, each on its own common timestamps and complete paired trial IDs. Avoid comparing scores across these different supports as though they were paired. Also report method-specific coverage on all 324 cases. Give method, region, depth, duration and meaningful window/duration breakdowns. Pooling by trial gives the single ramp block 180/324 of the planned weight. Show region-level results alongside pooled summaries.

There are only ten held-out observation blocks, including one ramp and one noisy block. All trials share one target. Show exploratory Friedman tests on paired losses, then two-sided paired Wilcoxon signed-rank comparisons with Holm adjustment within each stated method set, explicitly documenting zero differences and ties. Report median paired loss differences. For descriptive 95% percentile intervals resample whole observing blocks with replacement, keeping all depths, durations and observations of sampled blocks together. Use 2,000 draws with seed 42. Report the number of blocks and avoid single-block intervals. No population or independence claims. Avoid subgroup significance searches.

## Drift recovery and observed events
Use paired incremental trends on common valid unmasked timestamps, reporting fractional RMSE and MAE overall, in segment 2 and during the adopted ramp. Keep direct estimates separate. For C use paired reference depth estimates at the eight predicted centres on matched support. PDCSAP is a comparison series. Limit these small related sets to descriptive summaries.

Separate cached incremental timings from full independent fit times and report setup cost. Keep all unavailable results explicit. Show updated denominators whenever coverage changes.
