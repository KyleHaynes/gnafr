# Review projects: speed (#57, step 2)

Measured 2026-12-14 on the home computer with
`reports/2026-12-14 review project benchmark.R`. Unreleased work on
`development` (commit 597f6be).

Setup: 20,000 addresses sampled (seed 20261214) from the PLI test inputs
(`p43_inputs.rds`), full G-NAF lookup (`gnaf_only.duckdb`) opened read-only,
cache off, default threads. One warm-up of each, then three alternating runs.
Nothing else heavy was running.

## Pass 1 against plain matching

Both run `gnaf_match(max_results = 1)` on the same rows. The project also
copies the input into its file, saves every match and works out the queue.

| Run | Plain `gnaf_match()` (s) | Project pass 1 (s) |
|----:|------------------------:|-------------------:|
| 1   | 10.78 | 11.53 |
| 2   | 10.47 | 11.30 |
| 3   | 10.44 | 11.25 |
| **Median** | **10.47** | **11.30 (+7.9%)** |

The +7.9% is under the 10% limit for looking into a slowdown. Plain
`gnaf_match()` and Batch are unchanged by this work, so their speed is not
affected; the cost only applies when you use a project.

## Pass 2 and the queue

- 1,546 of 20,000 rows (7.7%) needed a review.
- Pass 2 (up to 5 candidates for those rows): 6.9 s.
- Project file after both passes: 11.3 MB.

## Moving around the Review page

R's timer on Windows only measures in steps of about 10 ms, so read these as
upper bounds. Each one was repeated 200 times (decisions 100 times).

| Step | Median | 95th percentile |
|------|-------:|----------------:|
| Open a record | 10 ms | 20 ms |
| Queue page | 10 ms | 20 ms |
| Next row to review | under 10 ms | 20 ms |
| Save a decision and update the counts | 20 ms | 40 ms |

Moving between records costs far less than drawing the page in the browser.

## Not measured yet

- Projects much larger than 20,000 rows (for example 500,000).
- The work computer (see #60), where matching is slower overall.

## Steps 3, 4 and 6: filters, bulk decisions, searching again, geocoding again

Measured 2026-12-14 on the home computer with the same 20,000 rows, lookup
and settings (cache off, `candidates = 5`), comparing commit 519383b (before)
with the working tree (after). Each run is a fresh R process that creates the
project, runs both passes and exports a CSV. One warm-up of each, then three
alternating runs.

| Run | Before: both passes (s) | After: both passes (s) | Before: export (s) | After: export (s) |
|----:|------------------------:|-----------------------:|-------------------:|------------------:|
| 1   | 22.30 | 23.13 | 0.03 | 0.05 |
| 2   | 22.08 | 22.61 | 0.05 | 0.05 |
| 3   | 20.94 | 21.19 | 0.04 | 0.05 |
| **Median** | **22.08** | **22.61 (+2.4%)** | **0.04** | **0.05** |

Both give the same queue (1,546 rows). The change to geocoding is only which
rows each pass picks, so the +2.4% is within the run-to-run spread (21-23 s).
The export reads search runs only when a project has one; this project has
none.
