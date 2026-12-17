# P00 independent replay · Agent 1 · REVIEW

2026-12-16. Original script snapshot and raw input hashes in logs/agent_1/hashes.txt. No sampling or shared config used. Isolated root /private/tmp/tess1.kC7paN with only raw CSV and script copies, empty results and plots directories.

```sh
Rscript --vanilla R/01_preprocessing.R >pre.log 2>&1
mv Rplots.pdf pre.pdf
Rscript --vanilla R/02_signal_generation.R >sig.log 2>&1
Rscript --vanilla verify.R >verify.log
```

Both scripts completed. No warning lines detected. Logs, independent verification code, R version and generated PDFs in logs/agent_1/. Agent 3 to inspect pre.pdf (9 pages) and Rplots.pdf (1 page) before approval.

Expected and observed agree. 18,278 strictly increasing timestamps, finite retained raw fields, zero quality flags, both normalized medians 1, segments 9,410 and 8,868, eight transit IDs and 1,066 masked samples. Median cadence 2.000010 min and largest gap 1.134725 days. Published period 3.288787 days and epoch 1327.520637 BTJD agree with v0.3, fitted period 3.28926918 days. All 12 distinct depth-duration combinations passed. No production data written. Await C0 before P01.

Reviewed config.R 15866cd6 against P00 and P03. All parameters agree. Verified load_baseline() returns row_id 1:18278 and matching counts using Rscript --vanilla.
