# Matching performance investigation

These benchmarks describe the database snapshot, package version and workload
used for each run. See the [deterministic lookup guide](DETERMINISTIC_LOOKUPS.md)
for measurements of the current lookup tables and rebuild instructions.

## Addresses with a state but no postcode, 15 December 2026 (#72)

With no postcode, the whole state is searched. Three parts of that search did
work that could not change the answer:

- **Comparing street names.** Each input was compared with every street in
  every postcode (114,283 in Queensland). Without a postcode a name scores the
  same wherever it is, so each distinct pair of names (46,788 street names) is
  now compared once. Names with too many different letters to qualify are
  discarded first, by counting letters (`.name_letter_limits()`).
- **Looking for the street under another number.** Every address on any street
  of that name in the state was scored. With no postcode and a number that
  doesn't agree, the score can't reach the cutoff of 60 (58 at most), so only
  addresses whose number can earn something are scored.
- **Rows with no street, number or lot** (`QLD`, `BRISBANE QLD`). Every address
  in the state was scored, twice. Such a row can't reach the cutoff, so it is
  no longer scored. It still reports `below_min_score`.

Queensland lookup (14.0 million rows), read-only, cache off, default settings,
`development` at 394c1a0 against the change. Median of three whole runs each,
alternating, after a warm-up:

| Inputs | Before | After |
|---|---:|---:|
| 10,000 misspelled, no postcode | 83.9 s | 21.3 s |
| 2,000 messy, no postcode | 18.6 s | 8.4 s |
| 20,000 misspelled, with postcode | 16.5 s | 16.5 s |
| 2,423 exact labels | 2.6 s | 2.6 s |
| 10,000 with units, each written five times | 9.2 s | 9.2 s |

Seven short rows such as `BRISBANE QLD`, `UNIT 3 QLD` and `ROAD QLD`, one run
each: 978 s before, 4.3 s after.

The 70,000-address test (`reports/2026-12-15 70k speed test.R`), one run of
each version, one straight after the other: 204.2 s → 36.9 s when about 15% of
the addresses are hard and have no postcode. The two sets with postcodes took
the same time (35.2 s and 35.8 s; 20.8 s and 20.9 s).

**Answers:** every column of every row was identical in all of these, and for
addresses with no suburb, no number or a number that doesn't exist (150 each),
five candidates per address (`max_results = 5, min_score = 40`), the legacy
scoring, and cutoffs of 20, 35 and 45. On 17.8 million pairs of names, the
letter count discarded none that qualified.

**Still slow:** at a very low cutoff, rows with no street can reach it, so they
are scored against the whole state as before. The same seven rows, one run
each: 506 s before and 53 s after at a cutoff of 35, but 503 s and 557 s at 20.
The app's "Find something for everything" setting uses a cutoff of 0.

## Does a missing postcode explain the slow run? 16 December 2026 (#60, #72)

Yes. Measured on a slower server (16 GB memory limit, no main-machine
tuning), Queensland from the November 2026 G-NAF Standard download (without
PLI), read-only, cache off, default settings, after a warm-up. The three
70,000-address sets from `reports/2026-12-15 70k speed test.R`, `development`
at 394c1a0 (before) against 3e01f95 (after), alternating:

| Set | Before | After |
|---|---:|---:|
| 1. All misspelled | 81.3 s (1 run) | 81.0 s (median of 3) |
| 2. About 85% quick, all postcodes | 46.6 s (1 run) | 47.2 s (median of 3) |
| 3. Same addresses, but the 30% misspelled have no postcode | 514.9 s (1 run) | 91.5 s (median of 3) |

Sets 2 and 3 hold the same addresses; only the postcodes differ. Before #72
dropping them made the run 11 times slower (47 s to 515 s). Now it is 1.9
times slower (47 s to 92 s). This is the run-to-run variation in #60: the
speed depends on how many addresses have no postcode and don't match quickly
(10,289 of 70,000 here).

Only one "before" run of set 3 finished. The old code needs more than this
server's 16 GB on that set, and the system stopped three further attempts. A
10,000-address slice of set 3 fits, so it was run three times each, alternating:

| Inputs | Before | After |
|---|---:|---:|
| 10,000 of set 3 | 63.9, 65.4, 64.2 s (median 64.2) | 26.3, 26.3, 26.2 s (median 26.3) |

All columns of every row were identical before and after in all three pairs.
Sets 1 and 2 are within 1% of each other, so there is no regression.

## Addresses with missing parts, 12 December 2026

`dev/benchmark_edge_cases.R` samples 2,000 real principal addresses (a third
with a unit) and writes each one in up to 24 ways: no state, no postcode, no
suburb, no street type, combinations of these, no commas, unit as `2/66` or
`U2`, `ST.`, lower case, a spaced number suffix, a care-of line, an `XXX`
placeholder. Every version is matched and scored against the address it came
from.

Labels that differ only by SAINT/ST or MOUNT/MT count as the same address:
G-NAF holds some addresses twice that way, and no input can tell them apart.
"Accepted" means `action = "accept"`.

What failed, and the fix for each:

- **The last word of a street name read as the street type.** "52 HOME HILL"
  parsed as HOME + type HILL, so HOME HILL ROAD scored 37.
  - The ladder now also reads the name plus the input's type word as the
    candidate's name, with the real type left out (`ST:O`).
  - With no type, the parser respells the last word as the nearest type
    (FOUR as FORD, PAULS as PALMS), so the word as typed is compared too.
  - When the type word is a real one (8 PARK RISE for PARK RISE LANE), the
    right street was never shortlisted. A second deterministic-key reading,
    name plus type word with no type, finds it. It only wins when exactly one
    address fits, and it beats the reading that needs the type changed.
- **No street type and no commas.** The parser can't tell where the street
  ends ("122 MOUNT COTTON CAPALABA" gave street MOUNT, suburb COTTON
  CAPALABA).
  - When the parsed suburb isn't one the postcode has (exactly or within one
    slip), words move back to the street until the rest is a known suburb of
    the postcode.
  - If no ending is a suburb, the input named none.
  - A comma before the suburb blocks this, so a misspelt suburb stays a
    suburb.
  - A compass word read as the type (5 SMITH NORTH LAKES) moves only into a
    suburb it begins.
- **A spaced number suffix.** "12 A SMITH ST" put the A in the street name.
  Real street names start with initials (T E PETERS DRIVE, 173 streets in
  QLD), so the A moves to the number only when the lookup has SMITH but not
  A SMITH in that postcode or suburb.
- **Ties hidden by aliases.** With no suburb, the suburb-alias rows of one
  address filled all three shortlist places. The same number on the same
  street in another suburb of the postcode was never seen, so a coin-flip
  was accepted at 98.
  - Each address now takes at most two places before any of its further rows.
  - In SQL this runs on a shortlist of 15 per input, which keeps the extra
    sort cheap.
- **Parser:**
  - initials ("L.G. SMITH") were read as level G;
  - `XXX` placeholders became a building name;
  - with no street type, the type guess also looked at words before the
    house number (VLLA 37 3 TOWNSHIP gave a VILLA street type);
  - an input range with the same number at both ends (3A-3B) lost its end in
    the deterministic key.

| Case | n | Correct before | Correct after | Accepted wrong before | after |
|---|---:|---:|---:|---:|---:|
| Full address | 2000 | 99.90% | 99.90% | 2 | 2 |
| No suburb (state + postcode) | 2000 | 99.25% | 99.35% | 12 | 0 |
| Postcode only | 2000 | 99.20% | 99.30% | 12 | 0 |
| No street type | 2000 | 95.30% | 99.10% | 3 | 0 |
| No street type, no commas | 2000 | 89.95% | 98.35% | 4 | 1 |
| No street type, no postcode | 2000 | 95.15% | 96.30% | 2 | 2 |
| No street type, no suburb | 2000 | 89.20% | 96.40% | 19 | 4 |
| Spaced number suffix (12 A) | 55 | 0.00% | 94.55% | 0 | 0 |
| Street and state only | 2000 | 86.05% | 86.05% | 0 | 0 |
| **All 41,281 inputs** | | **97.49%** | **98.64%** | **77** | **27** |

**Unchanged:** the other cases were already at 98.5% or better, among them:
- no state, no postcode, no commas;
- state written in full, postcode before state;
- `ST.`, units written as 2/66 or U2;
- care-of lines and placeholders.

**Street and state only:** no suburb and no postcode. Such inputs are honestly
ambiguous across the state, and the ties are now reported: 1,508 of
2,000 were tied or ambiguous, against 283 before.

**Held-out test split** (the simulated benchmark above):
- 99.34% correct, 84 wrong, against 99.35% and 85 before;
- 18.1 s against 17.9 s.

**The edge-case run itself was faster:** 119 s against 149 s, because fewer
inputs fall through to the second search.

## Ladder scoring, 12 December 2026

`scoring = "ladder"` (now the default, `R/score_ladder.R`) re-scores the best
three candidates the weighted search finds for each input:

- `confidence` = the ceiling of the deepest level reached, less fixed
  deductions per component code. Ceilings: ADDRESS/SUBADDRESS 100, RANGE 96,
  PRIMARY 88, UNIT_MISMATCH 84, STREET 70, LOCALITY 40.
- Caps of 69 when both the locality and the postcode are doubtful, and 75 for
  a state conflict.
- `status` compares against the runner-up. Aliases and same-label rows of one
  address are not competitors, and an identity match beats a fuzzy runner-up.

Two pieces mattered beyond the ladder itself:

- **Word-by-word street comparison.** Whole-name similarity rejected
  SKLN/SKYLINE, FERN GLY/FERN GULLY and MOUNT MEE/MT MEE. Words are now
  compared after expanding street-type words used inside names and the
  SAINT/ST and MOUNT/MT swaps, allowing a contraction or one typing slip per
  word. Name, type and suffix are also read together, which catches a street
  type the parser left in the name ("CASTLES RD" + "SOUTH" = CASTLES ROAD S).
- **A second search.** The weighted search keeps its floor of 60. Inputs still
  unmatched are searched again on a floor of 40. A floor of 40 for every input
  found the same answers but took 22 s; the retry costs about 5 s, and on the
  tune split it recovered 41 inputs (29 right, most of the rest below 70).

Recoverable inputs, same database as below:

| | Tune legacy + det | Tune ladder | **Test legacy + det** | **Test ladder** |
|---|---:|---:|---:|---:|
| Top-1 correct | 99.17% | 99.35% | 99.08% | **99.35%** |
| Wrong matches | 91 | 86 | 98 | **85** |
| Matched | 99.67% | 99.83% | 99.62% | **99.81%** |
| AUC of score (right vs wrong) | 0.56 | 0.69 | 0.52 | **0.66** |
| Accepted at score 95+ (share of inputs) | | 98.5% | 77.3% | **98.6%** |
| Precision at score 95+ | | 99.64% | 99.48% | **99.61%** |
| Seconds for 20,000 inputs | 11.2 | 17.4 | 11.4 | 17.9 |

The test split was run once, after tuning on the tune split only.

By status on the test split:
- `matched`: 99.62% correct
- `ambiguous`: 93.8% correct
- `tied`: 81.5% correct

The extra time is mostly a fixed cost of about 0.3 s per database step,
regardless of batch size, which the retry pays again. It is tracked
separately.

## Accuracy baseline and deterministic keys, 12 December 2026

`dev/benchmark_accuracy.R` now uses fixed splits of `simulated_inputs.rds`
that are disjoint by PID: **tune** (20,000 inputs) for development and
**test** (20,000) held back for final reporting. Database: a QLD build from
the November 2026 PSV (13.9M rows including aliases).

Two problems with the simulated truth are corrected in the benchmark:

- The `street_typo` perturbation also scrambles digits ("10 WOLLEMI ST" becomes
  "01 WOLLEMI ST"), so 1,709 of 20,000 tune inputs name a different real
  address. Before this correction, 598 "wrong" matches scored 100; almost all
  were the address as typed. Headline numbers now use the 18,291
  **recoverable** inputs, whose integer tokens are unchanged.
- Distinct PIDs can share a label, and an alias and its principal describe
  the same address. Either counts as correct.

| Tune split, recoverable inputs | Legacy | + deterministic keys |
|---|---:|---:|
| Top-1 correct | 99.16% | 99.17% |
| Wrong matches | 92 | 91 |
| Matched | 99.67% | 99.67% |
| Recall@5 (legacy) | 99.67% | |
| AUC of `total_score` (right vs wrong) | 0.561 | 0.560 |
| Seconds for 20,000 inputs | 12.5 | 11.2 |

Deterministic keys answered 6,514 inputs (36%) at 99.51% correct, against
99.08% for the inputs that still went through weighted scoring. The Queensland
key build in this run took about 10 seconds (45M keys, four key kinds).

The weak point is the score itself: an AUC of 0.56 means `total_score` barely
separates right answers from wrong ones (wrong matches average 92.8, correct
ones 96.0). That is the target of the scoring overhaul (issue #13).

Remaining real errors, for later work: a unit letter dropped against the
base address ("Unit A 11 Raintree Bvd" to "11 RAINTREE BOULEVARD", score 99);
a letter written before the number read as no suffix ("B1 EDWARD ST" to "1
EDWARD STREET" instead of 1B, score 100); and unmatched inputs with typos in
the street suffix ("STANLEY ST EATS") or abbreviated street names ("CR RD").


## Exact-label lookup and regression checks, 4 December 2026

On the Queensland database, fetching full address rows during exact-label
lookup became expensive at 51 distinct search labels. The median SQL time
at 51 keys fell from 1.57 s to 0.11 s when the join materialized just the
matching row IDs before fetching address columns. At 1,024 keys it fell
from 1.59 s to 0.25 s. A high-hit lookup using 99,994 distinct reference
labels returned the same 101,893 rows and took 1.08 s versus 1.81 s.
Each figure used three runs. Through 50 keys the
direct join was faster, so those batches keep the existing query. The two
queries apply the same alias filter and run within a single statement.

| Full `gnaf_match()` workload | Original `3658e7e` | Street pruning `3e7e43b` | With bulk label lookup |
|---|---:|---:|---:|
| 18,000 mixed addresses | 72.37, 74.63 s | 23.16, 22.38 s | 20.68, 20.55 s |
| 5,000 numbered BRISBANE inputs, all unmatched | 8.03, 7.22 s | 7.93, 7.22 s | 5.93, 5.81 s |

The immediate before/after comparison used the current query, prototype,
prototype and current query in that order, before editing package source.
The original revision ran in separate R processes. Every column, type and
row position agreed with the original, including all 180 unmatched inputs in
the mixed batch. Running the edited package in a fresh process confirmed
identical results in 21.58 s and 6.79 s respectively for the mixed and
all-unmatched workloads. A separate trial sharing street similarity between inputs
with the same name did not improve both workloads consistently.

These runs used DuckDB 2.0.0 with 16 threads, one data.table thread,
`C:/temp/test3d.duckdb` opened read-only, and `cache = FALSE`. For the mixed
batch, use the seed-1 sample in `dev/benchmark_match_speed.R` with
`GNAFR_SPEED_N=18000`. The unmatched inputs were
`paste(1:5000, "BRISBANE QLD", rep(4000:4004, 1000))`. Timings measure this
database and these batches.

## Street-level pruning, 3 December 2026

End to end against `3658e7e`, on `C:/temp/test3d.duckdb` opened read-only with
match caching disabled. These figures include the parser and SQL changes in the
next section. Inputs come from the seed-1 sample of `simulated_inputs.rds`.
Each time is a single run per version in a separate R process.

| Scenario | Baseline | Changed | Speedup |
|---|---:|---:|---:|
| 50,000 inputs, defaults | 151.9 s | 39.5 s | 3.85x |
| 8,000 inputs, defaults | 39.5 s | 15.8 s | 2.50x |
| 5,000 inputs, `max_results = 3`, `min_score = 80` | 37.0 s | 14.5 s | 2.56x |
| 3,000 inputs, fractional weights | 21.7 s | 10.7 s | 2.02x |
| 2,000 inputs, street-only fallback on, number-relaxed off | 18.0 s | 9.7 s | 1.86x |
| 3,000 inputs, `include_aliases = FALSE` | 15.1 s | 8.3 s | 1.82x |
| 300 inputs with the trailing postcode removed | 100.5 s | 20.3 s | 4.96x |
| 600 inputs, `max_results = 2`, `min_score = 0` | 17.6 s | 12.6 s | 1.39x |
| 10 separate one-address calls | 21.4 s | 21.4 s | 1.00x |

All returned columns, types, values and row order were identical in every
scenario. One degenerate batch got slightly slower: 5,000 unmatched
`<number> BRISBANE QLD <postcode>` strings over five postcodes took a median
4.4 s before and 4.8 s after (five runs each).

### Cause

The postcode query for 5,117 inputs joined each input to every address in its
postcode, computed street similarity on 11.2 million pairs, and kept 611,747.
Its operators took 236 CPU-seconds, mostly in that join and similarity.

### Changes

- The score upper bound depends only on the postcode and street name. The
  postcode, locality and state searches now apply it to each input and distinct
  street, then join address rows for the surviving streets
  (`.street_pruning_sql()`). Names are normalised once per input and street.
  That query fell from about 18.5 s to 6 s.
- The state search splits off inputs with no street name and scores them with
  the previous number joins, since no street can be ruled out for them.
- The six-branch number split now runs only for unpruned calls. With 30,000
  inputs the postcode query took 64 s split without pruning, 31 s split with
  pruning, and 15 s as a single pass with pruning.
- Ranked candidates fetch their address columns by `rowid` instead of PID. The
  street-number-relaxed query for 1,970 inputs fell from about 4.4 s to 2.5 s.
- `min_score = 0` cannot prune, so it keeps the previous plan.

One-address calls are unchanged. Their time goes mainly on passes over the
address table, one per search path, which this change does not reduce.

## R parser and DuckDB matching, 3 December 2026

The baseline was `3658e7e`. Both versions used the same seed-1 sample from
`simulated_inputs.rds` and opened `C:/temp/test3d.duckdb` read-only. DuckDB
2.0.0 used 16 threads and a 25 GiB memory limit. Match caching was disabled.

| Workload | Baseline | Changed |
|---|---:|---:|
| Full match, 4,000 inputs | 31.88 s | 28.50 s |
| Postcode SQL, 1,000 parsed inputs, up to three results | 7.45 s | 6.32 s |
| Exact-label SQL, 5,000 distinct lookup keys | 2.17 s | 1.76 s |
| Parse 10,000 distinct numbered streets with a comma before the locality | 0.50 s | 0.36 s |
| Parse the same 10,000 without commas | 0.63 s | 0.55 s |
| Parse 100,000 rows repeating four addresses | 0.82 s | 0.14 s |

Times are medians of three runs per version, interleaved in one R session
with one data.table thread. The 4,000-input experiment exercised the public
matcher before changing the package source. Baseline times were 31.79, 33.18
and 31.88 seconds. Prototype times were 28.50, 28.83 and 27.36 seconds.
All six runs agreed on every output column, type and row position, including
the 31 unmatched inputs. The SQL rows in the table are separate experiments
with their own inputs and cannot be added to the end-to-end result.

The baseline postcode profile for a 1,000-address full match computed street
and suburb similarity on 1,368,480 candidate pairs. Only 82,471 passed the
street-score bound. The query now evaluates suburb similarity in the scoring
stage, where it can rank the surviving pairs. Exact-label lookup also retrieves
the address columns directly from the label join, eliminating a second join
to the same table by PID. Both GNAF and custom addresses use that query.

A separate prototype reused street similarity across repeated pairs of names.
It improved the 1,000-input postcode query further but increased median time
on the 20-input query from 1.66 to 1.76 seconds. The package retains direct
street scoring.

The parser repairs encodings, normalizes each distinct raw string once, and
still merges structurally equivalent spellings before parsing. It reuses the
first state/postcode extraction and searches for street types only where the
comma rules still need them. A rejected comma inside a state name triggers
geographic extraction on the comma-free text. A separate comparison of 50,000
mixed inputs returned identical parser columns in both normalization modes.

To repeat the full-match comparison, run `dev/benchmark_match_speed.R` from
the package root in each checkout. Set `GNAFR_SPEED_DB` to the same database
and `GNAFR_SPEED_N` to the desired sample size. On the baseline set
`GNAFR_SPEED_SAVE` to a new RDS path. On the changed version set
`GNAFR_SPEED_COMPARE` to that baseline file and unset `GNAFR_SPEED_SAVE` or
choose another new path. The script stops if any returned column differs.

## Follow-up: default 50,000-input workload (18 September 2026)

The seed-1 sample from `simulated_inputs.rds` was run against
`C:/temp/test.duckdb`, with default matching settings except `cache = FALSE`.
The controlled comparison in fresh R sessions took **393.30 seconds before and
314.95 seconds after** the scoring shortcuts: 19.9% less elapsed time (1.25x
throughput). All returned columns, values, types and row order were identical,
including 49,837 matched inputs and 163 unmatched inputs. The original supplied
575.43-second run was not used as the controlled baseline.

The shortcuts avoid repeated abbreviation CASE evaluation for canonical types,
number-token extraction for digitless labels, suffix extraction where no suffix
can occur, and zero-padding regexes for identifiers that do not start with zero.
Reproduce with `dev/benchmark_match_speed.R`; its environment variables are
documented at the top of the script. These measurements precede the intentional
parsing and reference-index changes made on 20 September, so they establish
performance and result preservation for the scoring optimisations alone.

## Earlier investigation

13 September 2026. Workload: `simulated_inputs.rds`, rows `200000:300000`,
`C:/temp/gnafx23.duckdb`, `max_results = 1L`, `min_score = 80L`, `cache = FALSE`.
DuckDB 1.5.5 uses 16 threads and a 25 GiB memory limit on this machine.

## Measured results

The isolated end-to-end comparison used 10,001 inputs (`200000:210000`) against
the one-million-row reference database built from the RDS:

| Stage | Before | After |
|---|---:|---:|
| GNAF postcode scoring | 7.59 s | 1.25 s |
| GNAF locality scoring | 3.02 s | 0.46 s |
| Entire `gnaf_match()` call | 12.78 s | 4.03 s |

That is **3.17x faster end to end**, with every returned column, column type and
row order identical. Both runs matched 9,051 inputs and retained 950 unmatched
rows. These are single-run wall times; they are not a national accuracy estimate.

For the full database, the original postcode query completed in 769.56 seconds
and returned the same 93,293 rows reported in the original example. The baseline
process ended unexpectedly during locality fallback, so it did not produce a
new full-call elapsed time or a complete saved output. The supplied original
full-call time was 886.12 seconds.

## Why this workload is expensive

The database has 13,869,745 GNAF rows: 3,333,280 core rows and 10,536,465 aliases.
Locality synonyms alone account for 9,872,831 rows. The 100,001 inputs reduce to
99,956 distinct inputs across 434 postcodes. Number blocking still leaves many
candidate pairs to score, including synonyms that must remain eligible to win.

The full postcode profile produced **262,351,032 candidate pairs**. The early
street bound left **97,804,801** for component scoring, and **10,392,666** reached
the score threshold before ranking down to 93,293 rows. The expensive component
projection accounted for 11,179 of 11,893 cumulative operator seconds (94%).
This explains why optimizing the R output wrangling would make little difference.

The initial SQL inspection and query profiles identified three expensive operations:

- Number scoring builds a regular expression containing each candidate's street
  name. That expression also appears in the branch recovering suffixed house
  numbers from labels when the numeric database field is missing.
- The range branch joins ordinary input numbers against all rows in a postcode
  before establishing whether a candidate actually has a range.
- Locality fallback uses a postcode join with a combined number/lot predicate,
  then scores candidates with an upper bound that assumes full postcode credit
  even when the fallback postcode is far from the input postcode.

The small reference database used during initial investigation contained the
one million core records in the RDS. Its results are not a substitute for the
full database with aliases.

## Changes

### Reuse a constant number pattern

The number-token extraction introduced in this change (now in [R/score.R](../R/score.R))
finds the first literal occurrence of the candidate
street in its label and extracts the preceding number with a constant pattern.
The fast result is accepted only when both the house number and the street
boundary are valid. Building prefixes containing the street name, partial street
names and other unusual layouts fall back to the original expression.

On all one million reference labels in the RDS, extraction took **59.57 seconds
before and 1.43 seconds after**, with identical output. The fast path handled
996,765 labels (99.6765%). This is an isolated extraction measurement, not the
end-to-end matching speedup.

### Make number branches selective before joining

`R/match.R` keeps the exact-number hash join, explicit lot matching,
suffix recovery and missing-number branches. For ordinary inputs with no range
endpoint, the overlapping-range branch now requires a candidate range endpoint
and a start below the input number. Inputs with their own range retain the full
interval-overlap comparison. These branches are disjoint and preserve the
previous candidate set, including unusual or reversed intervals.

Locality fallback also uses the split number joins when its expanded input set
exceeds 100 rows, as the main bulk postcode path already does.

### Prune using the actual postcode score

The early score bound now uses:

```text
actual postcode score
+ rounded street similarity score
+ sum of ceilings of the remaining component weights
```

A candidate is removed only if this bound is below `min_score`. For example,
with default weights and a distant incorrect postcode, the maximum possible
score is 80. At `min_score = 80`, candidates with a street score below 40 cannot
qualify and no longer pay for all the remaining component calculations.

Ceilings preserve a conservative bound for fractional weights; zero street
weights and lower thresholds remain supported. The scoring formula is unchanged.

### Deduplicate fuzzy locality work

Fuzzy locality lookup now operates on distinct `(in_locality, in_state)` pairs
and expands the selected postcodes back to every input. Previously `input_id`
was part of the distinct key, so repeated locality spellings were compared
against the locality index repeatedly. State restrictions, missing states,
the five-postcode limit and postcode tie ordering are preserved.

## Validation

`tests/testthat/test-match-performance.R` covers number extraction boundaries,
building/unit prefixes, range and suffix tokens, punctuation in street names,
empty/missing values, split-versus-unsplit candidate and score equality, alias
filters, fractional and zero weights, bulk locality fallback, shared fuzzy
localities across states, input ownership and registration cleanup.

Pruning is checked against an unpruned result set at thresholds 60, 80 and 95,
including fractional weights and zero street weight. The full package suite
passes: **172 tests, 754 assertions, zero failures or errors**, including
matching, scoring, audit, linked-address, cache, application and geography tests.
There is one package-build-version warning for the installed `shiny`.

No database migration, index rebuild, cache enablement or alias exclusion is
required. Reload the package code before rerunning an existing R session:

```r
devtools::load_all(".")
```

## Reproduce and compare

`benchmark_match_performance.R` runs the exact slice above by default. It opens
the database read-only, disables match caching and leaves DuckDB settings alone.
Run each version with the same database and inputs, preferably with other heavy
work stopped. Close existing write connections with `gnaf_disconnect(con)`,
including connections in the current R session, before benchmarking.

Before applying a change:

```r
Sys.setenv(
  GNAFR_BENCH_DB = "C:/temp/gnafx23.duckdb",
  GNAFR_PERF_SAVE = "before.rds"
)
source("benchmark_match_performance.R")
```

After applying it, in a fresh R session:

```r
Sys.setenv(
  GNAFR_BENCH_DB = "C:/temp/gnafx23.duckdb",
  GNAFR_PERF_COMPARE = "before.rds",
  GNAFR_PERF_SAVE = "after.rds"
)
source("benchmark_match_performance.R")
```

The script refuses to overwrite an existing result file. It reports throughput,
matched input count, speedup and equality of every returned column and type,
including ranks, component scores and unmatched rows. A mismatch raises an error
after saving the output for inspection. Input loading and result serialization
are outside the match timing.

Optional settings: `GNAFR_PERF_INPUTS`, `GNAFR_PERF_START`, `GNAFR_PERF_N`,
`GNAFR_PERF_MIN_SCORE` and `GNAFR_PERF_MAX_RESULTS`. Defaults are the workload
above. The [seeded perturbation benchmark](../dev/benchmark_match.R) reports
source-PID recovery statistics.

## Further opportunities

Large synonym tables still repeat street/locality comparisons and other
candidate attributes. Computing scores at a smaller shared-address level could
reduce this work further, but would need to preserve alias-specific labels,
components and PID tie ordering. Persisting derived number tokens would also
require explicit invalidation when custom or GNAF rows change. Neither is needed
for the improvements here.

No new index or fixed fuzzy-similarity cutoff was introduced. Lower thresholds
and unusual custom weights can legitimately retain much larger candidate sets;
the runtime gain for this specific slice should not be treated as a guarantee
for those workloads.

DuckDB's [profiling documentation](https://duckdb.org/docs/current/dev/profiling)
describes the query profiles used for diagnosis. Its
[EXPLAIN ANALYZE guide](https://duckdb.org/docs/current/guides/meta/explain_analyze)
explains why summed operator times can exceed wall time when operators run in
parallel. The measured matching times should be compared as wall times.
