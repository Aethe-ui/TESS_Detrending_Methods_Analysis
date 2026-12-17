# TESS research automation plan

**Dormant.** This is a dispatch specification. No agents, triggers, jobs or experiment runs have been created. Only an explicit future start from the user unlocks START. The companion tasks.csv is the initial queue. Preserve it as a template and use a separate run ledger after activation.

## Assignments

Keep the experiment numbers from our discussion. Agent numbers differ from the playbook researcher numbers. They describe work packages, never human authorship.

- **Agent 1 · Experiment A (playbook R2)** owns region and gap validation, trial generation, R/lib/detrend_r2.R, SSA, A/C depth functions, grouped split, A execution and paired statistics. Write A outputs and results sections only. Review the baseline and pilot independently.
- **Agent 2 · Experiments B and C (playbook R1)** owns config.R, baseline replay, drifts and B inputs, R/lib/detrend_r1.R, GP, shared metric interface, registry, main.R, runner, tuning, B/C execution, reproducibility and document integration. Import Agent 1’s depth module without editing it. Use separate tests and output paths by owner.
- **Agent 3 · Independent reviewer** owns review records, regression checks in an isolated review folder, gate decisions, traceability and final replay. No production edits, tuning, moving boundaries or self-approval. Audit each worker individually and their combined output. The coordinator dispatches and records decisions, never overrides a failed review.

Use sources/TESS_Research_Automation_Playbook.docx for each corresponding P prompt and its acceptance criteria. Consult research_plan.pdf and Joint_Research_Progress_Report_v0.3.docx in ~/Downloads. The SRS defines intended scope. Resolve conflicting scientific choices with the researchers. Prior reports are historical context. Preserve original data, code snapshots and previous outputs.

## Dispatch and recovery after authorization

1. Create a run ID, copy the queue, snapshot inputs and code, record SHA-256 hashes, R/package versions and available compute. Check actual scripts for writes before replay in a scratch copy. Start P00 only. Agent 1 independently checks baseline counts. Agent 3 verifies C0.
2. Dispatch one ready task per worker concurrently in queue order. Skip blocked dependencies. At C0 start P01 and P03. If P02 stalls, Agent 1 can still do P06. If P04 stalls, Agent 2 can still do P05. A worker can prepare fixtures while awaiting review. No dependent execution until signed evidence exists.
3. Each worker records task, commands, seed, code/config/input hashes, output paths, expected and observed counts, diagnostics, warnings and deviations in checkpoints/<task>.md. Worker states progress from NOT RUN to RUNNING to REVIEW. Agent 3 reruns checks independently and writes checkpoints/C<number>.md with expected, observed, evidence, severity, verdict and next eligible work. Match P00 to C0 through P14 to C14. For split tasks require both parts reviewed before closing the gate. P10b requires an audited P10a split and prespecified objective. P13b can draft early but must integrate P13a before review.
4. PASS releases dependencies. C7 can close with explicit approved optional deferrals recorded individually. FAIL returns the smallest repair and regression test to the owner. Retry twice per defect, then escalate with evidence. BLOCKED pauses only dependent tasks. Never infer success from a missing file or elapsed time. Invalidate descendants of changed inputs. After integration rerun affected tests. On interruption resume only verified matching batches using unique keys and atomic writes. Keep failed rows and logs. Do not overwrite a frozen run.
5. Report completed gates, failures, blocked decisions and next work after each review cycle. Pause expensive launches if resources run short. Preserve a partial inventory. Human decisions remain required for scientific scope changes, split approval, manuscript review and release. No external posting or submission.

## Acceptance checklist for Agent 3

| Gate | Required evidence |
|---|---|
| C0 | Reproduce 18,278 rows, segments 9,410 and 8,868, eight events, 1,066 masked rows and 12 transit checks or reconcile differences. Freeze stable row IDs, seed 42 proposal, timing, units and mask semantics. TRUE excludes fitting. Require aligned trends, positive divisors, explicit unsupported values and segment isolation. |
| C1 | Recompute all nine duration × region cells. Existing results/injection_position_feasibility.csv reports 41, 0, 0 noisy centres for 1.5, 3, 6 h. Check each exclusion against actual timestamps, gaps, masks and estimator support. Use noisy BTJD 1347–1349.6 and measure the ramp boundary independently. Test touching intervals and missing cadences. Quiet needs 1.5 durations of extra clearance. Never widen regions to hit a quota. Present alternatives for approval if infeasible. |
| C2 | Test irregular times and shifted centres. Verify SAP × (1 − reduction), one injection per trial, unique keys, interval eligibility, unchanged outside samples and location groups. Target 4 × 3 × 3 × 15 = 540. Eight repeats cannot cure zero candidates. |
| C3–C4 | Check full-span downward 0.003 linear drift, segment-two −0.004 exponential with 0.3 d decay and sine amplitude/period pairs (0.0005, 2 d), (0.003, 2 d), (0.0015, 0.5 d). Check timestamps, phase, units, masks and y1/y0 − 1 = d on positive PDCSAP baseline. |
| C5–C7 | Six core methods first, five settings each. Test constants, known signals, rank, mask invariance, gaps, edge support, irregular cadence and SG parity on regular data. Validate SSA and GP separately. Target eight methods. Record reduced scope explicitly. |
| C8 | Freeze depth template, baseline support, signed relative error, absolute error and ±20% success. B uses T1/T0 − 1 on common valid unmasked rows, direct sensitivity, RMSE/MAE and separate ramp scores. C retains real transits and uses PDCSAP as reference. Test noise, hourly noise, SNR, runtime and coverage. |
| C9 | Clean-session pilot on disposable cases isolated from final evaluation. Test restart, output keys and measured cost. Freeze feasible scope before tuning. |
| C10 | Audit location groups and overlapping support, strata and exclusions before tuning. Lock coverage penalty, tie-breaks and objective before scoring. Tune on tuning rows only. Save split manifest, hashes and one setting per method for all experiments. Both researchers approve before test access. |
| C11 | Verify expected keys against actual manifests, failures and coverage. Separate full-grid sensitivity from locked primary outcomes. No retuning. Independently recompute sample A/B/C metrics. |
| C12 | Common paired IDs, Friedman and paired Wilcoxon with Holm adjustment where defensible, effect sizes and location-block uncertainty. Report dependence, attrition and sparse groups. Treat B/C descriptively. Trace plots to tables. |
| C13 | Verify every paper claim, source, caption, deviation, contribution and guide recommendation. Require editable manuscript, updated joint report, README, environment and author review. |
| C14 | Replay README from clean R through pilot and regenerate statistics and figures from frozen data. Distinguish replayed steps from log checks. Map FR1–FR14 to evidence and status. Inspect rendered documents and release archive. Exclude private files and unapproved raw data. Authors sign off. Record partial scope honestly. |

## Required handoff when R or plotting is unavailable

These user instructions apply to all three agents and override automatic retries for unavailable execution.

- If an agent cannot run an R script, have the coordinator ask the user to run it immediately. Give the project directory, exact command verified against the written script, prerequisites, expected output paths and what console output or errors to return. Never present expected results as observations.
- If an agent cannot generate a required plot, first finish the plotting code. Then explicitly ask the user to generate the plot with the exact command and share the output path or file. Combine requests when one command does both. If a generated plot cannot be inspected, ask for the image or PDF.
- Record NOT RUN for unexecuted work and BLOCKED for dependent checks. Continue unrelated tasks. Agent 3 must review actual run evidence and open each required plot before approving the corresponding checks. A script, filename, old plot or successful exit alone cannot establish what a new plot shows. Never infer its appearance or findings. Record user-run provenance separately from independent reruns.
