# TESS detrending · WASP-126 b

This single-target R study compares transit preservation (A), known-drift recovery (B) and observed transit depths against a paired PDCSAP reference (C). The approved design uses 420 injections across 28 feasible cells. Eight methods each have five settings. See planning/analysis-before-test.md, logs/run01/decisions.md and checkpoints/C0.md through C12.md for the evidence behind the design.

## Run TESS Explorer from a fresh clone

The interactive R Shiny exhibit includes seven screens and all 324 held-out trials. No benchmark rerun, raw CSV, Git LFS or fit cache is required. Download the repository or clone it, open a terminal in the folder containing this README, and install the GUI packages once in R.

```r
install.packages(c("shiny", "bslib", "jsonlite", "digest"))
```

From the project root run

```sh
Rscript --vanilla expo/launch.R
```

On macOS you can also double-click **Start TESS.command**. Keep the terminal open and visit [TESS Explorer](http://127.0.0.1:7842) if the browser does not open automatically. Press Control-C to stop. All charts use local data. See [the presenter guide](expo/README.md) and [optional tests](expo/qa/README.md).

### What travels with the GUI

- `expo/assets/transits.rds` stores the exact displayed samples and locked trends for each trial. A0153 retains the full series for the algorithm explorer. Outside other display windows, trend values are intentionally unavailable.
- `expo/assets/drifts-events.rds` stores the seven full sets of locked predictions used for drift and observed-event comparisons. The app verifies both files against `expo/assets/SHA256SUMS`.
- Keep both small RDS files in `data/`, the CSV tables in `results/` and the documents in `paper/` with the app. The compressed author-review archive is a separate research artifact and does not contain the app.

Only maintainers rebuilding from the full research workspace need `Rscript --vanilla expo/build_assets.R`. Run it after the A/B/C caches and summary tables exist. Commit the two display files, checksums and matching results together. The ignore rules exclude the injection matrix, raw input, pilot runs, fit caches and local drafts. A few small timing and provenance files under logs are retained for statistical replay. Historical checkpoint paths may refer to private run files.

## Research environment and data

Run commands in a **separate working copy** from its project root. Stages write CSVs, plots, logs and RDS files. Keep the frozen checkpoints, code and original inputs intact. Forked workers require a Unix-like R environment. The recorded system was R 4.6.2 on arm64 macOS. Session logs stay in the original research workspace. No renv lock was available. The observed packages include tidyverse 2.0.0, zoo 1.9.1, Rssa 1.1, digest 0.6.39, signal 1.8.1, ggplot2 4.0.5, dplyr 1.2.1, tidyr 1.3.2, readr 2.2.0, scales 1.4.0, tidyselect 1.2.1, tibble 3.3.1, purrr 1.2.2, Rcpp 1.1.2 and ragg 1.5.2. Use those versions for close reproduction. Current CRAN versions can differ. For an initial installation in R use

```r
install.packages(c("tidyverse", "zoo", "Rssa", "digest", "signal", "ragg"))
```

The input is the researchers’ two-minute TESS Sector 01 CSV for TIC 25155310 with time in BTJD, SAP and PDCSAP fluxes, errors and quality. If omitted from a release, request the exact file from the authors. The [MAST portal](https://mast.stsci.edu/portal/Mashup/Clients/Mast/Portal.html) provides TESS observations by TIC and sector. A new export may have different filtering or byte representation. The original export procedure is not fully recorded. See R/01_preprocessing.R and the paper for data provenance. Confirm the file below before starting.

```sh
shasum -a 256 data/TIC_25155310_sector01_original.csv
# e2b7416170dbc6de9298a6052251cfa783c1efd2045f61df548fbd57bbae0a40
mkdir -p results plots logs/agent_1 logs/agent2
export VECLIB_MAXIMUM_THREADS=1 OPENBLAS_NUM_THREADS=1
```

## Reproduce the baseline and development pilot

Use the reviewed checkpoints distributed with this project. Run each command only after the previous one succeeds.

```sh
Rscript --vanilla main.R --stage preprocess
Rscript --vanilla main.R --stage baseline
Rscript --vanilla main.R --stage signals
Rscript --vanilla main.R --stage transit
Rscript --vanilla main.R --stage pilot
```

The baseline checks 18,278 ordered observations, two segments, 1,066 masked rows and eight events. Signals regenerates the 12 transit tests, region checks, five truth vectors, paired B inputs, 420-case injection bank and registry. The two validation stages inspect existing outputs. Pilot prints a directory under results/P09. Pass that exact directory to `Rscript --vanilla tests/P09.R DIRECTORY` to check 152 fits and 490 diagnostic rows. Pilot caches depend on main.R, so the final CLI can yield a different directory hash from the development run. The pilot includes a synthetic ramp and reserved A locations. Its B/C diagnostics never select settings.

## Rebuild the research summaries from frozen results

```sh
Rscript --vanilla main.R --stage stats
```

This regenerates tables and figures under results/P12a, results/P12b, plots/P12a and plots/P12b. The figures stage is an alias. Required inputs include results/A, results/B, results/C, results/tuning_results.csv, results/locked_parameters.csv, logs/agent_1/P11a.log (cache setup) and logs/agent2/P11b/<run>/fits.csv (unique timing records, where run is the identifier in results/B/primary.csv). Keep these logs in a reduced release. Summaries can be regenerated independently of the raw data and fit caches.

## Full replay of the approved experiment

After signals and pilot, use the following in the working copy. The test command takes substantially longer than the pilot. Preserve the original log elsewhere as the test stage writes a fresh logs/agent_1/P11a.log.

```sh
Rscript --vanilla main.R --stage tune
Rscript --vanilla main.R --stage test
Rscript --vanilla main.R --stage stats
```

The replay uses config.R v2 and seed 42. The grouped split reserves 96 tuning rows, of which only the 72 quiet trials enter the equal-weight objective. The remaining 24 are noisy diagnostics. The split and selected parameters are hash-checked. If a checksum differs, stop and compare data, package versions and the affected stage with logs/run01/lock.sha256. Do not edit the lock to force a match. A fresh run uses no prior cache directories. An interrupted run can reuse matching batch files by repeating its command. Numerical comparisons should allow small floating-point differences, with timings and rendered binary files checked separately.

Expected outputs include 3,840 tuning rows, eight locked parameters, 12,960 held-out A grid fits and 280 B/C fits. A updates reuse unchanged computations and exclude setup. B/C times use full fits. Do not sum repeated timing fields across events, areas or cohorts. Different concurrency levels also affect elapsed times.

## Interpretation

The six-core comparison retains 324 A trials. The all-eight comparison retains 316 on common support. The 0.65-day ramp is wholly held out. Noisy 3 h and 6 h cells were infeasible under the strict gap rules. All observations come from one star, many placements overlap, and each noisy or ramp test region has only one block. Use the separate region and attrition tables. Treat statistical tests as exploratory and C differences as comparisons with PDCSAP. Neither a new planet nor a universal method ranking is claimed.
