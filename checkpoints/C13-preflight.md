# C13 preflight · 17 Dec 2026 · author review pending
Traceability in paper/requirements_traceability.csv applies to implemented and approved scope. No release or submission authorized by these checks.

In logs/agent_3/C13 with copied code, config, checkpoints, original CSV and clean output directories, ran Rscript --vanilla main.R --stage for preprocess, baseline, signals, transit, pilot in order. Pilot verified with tests/P09.R and the new development hash. Bank and manifest byte-identical, all 152 fits and 490 diagnostic rows accounted for, exact diagnostic CSV match. Also ran --stage stats against copied frozen results/A, B, C, tuning and lock tables, setup log and B/C fit ledger. All P12 CSV and PNG files matched exactly. No new tuning or held-out computation. Original C10 and C11 execution audited separately. The final main.R routes P11a stdout to logs/agent_1/P11a.log automatically. Verified this change in an isolated dispatch-only test with stand-ins in logs/agent_3/dispatch. The earlier pilot and summary replay preceded that narrow change. A fresh full benchmark was not repeated.

Inspected paper/Guide.pdf and checked locked settings, support denominators, success counts, paired errors, C references and full tuning timings against C12 tables. One page, no clipping. Guide passes technical checks.

## Independent technical verdict · 17 Dec 2026
PASS for author review of the six-page Manuscript, three-page Report v0.4 and one-page Guide. All PDF pages inspected. No clipping or missing figures observed. The manuscript figure panels correspond to P12a success_heatmap and P12b C_depth. Tables 1–4 match split and support counts, settings, median losses, quartiles, success counts, the five paired RMSE columns and observed paired depth offsets. Verified polynomial versus spline paired median difference 0.0001354 percentage points, descriptive interval −0.002397 to 0.037957 and Holm-adjusted p = 0.199603. Report outcomes and contribution notes agree with the joint baseline report, approved design changes and C10–C12 evidence. No numerical discrepancy requiring repair identified.

Keep the distinction between shared support and native estimates, fitted centres and published ephemeris, and timing modes. Independent review here covers project records, numerical results and presentation. External citation verification, author attribution, programme requirements and release approval remain subject to human review. No author sign-off or final release.
e05332efecf22aee484d3d6f8d5ed72e310978decf33c707ce4bf3b7c6df85da  paper/Manuscript.pdf
0cda282d6d72481dfe40f8d9b7cee6422a0bac86bfcb6dffd20116a3a8b43d65  paper/Report.pdf
4e7ce2466a8e2fe751b3dcc448c1602837e6c3e3b7a11022b505d3e137d8976a  paper/Guide.pdf
