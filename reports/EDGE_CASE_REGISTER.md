# Geocoding edge-case register

This is the central record of investigated address formats, systematic failures,
fixes and their quality/performance evidence. Claude and Codex maintain it under
[the shared working guidance](../AGENTS.md). Detailed reports can sit beside
this file, but every investigation and measurement should be discoverable here.

## How to maintain this record

Use a stable `EC-NNN` ID for each failure family. Record an example, its meaning,
the actual failure, root cause, status, fix/test links, remaining limits and
release status. Distinguish **confirmed**, **in progress**, **verified in working
tree**, **released**, **deferred** and **not reproduced**. Never call an issue
solved just because one example now matches.

For each retained fix, add tests with realistic competing records and ordinary
controls. Specify exact-address, principal/alias or building-level correctness.
Keep different units distinct even at identical coordinates. Track false
accepts, correct matches, review/unmatched coverage and candidate recall where
available; retain unknown/unverified cases outside accuracy denominators.

Append a run-log entry with date, commit/release or working-tree state, corpus
and source, seed, reference snapshot, settings, cache state, thread count,
sample/denominators, quality results, elapsed time, throughput and memory when
relevant. Use `not measured` rather than estimating missing metrics. Link raw
artifacts or a reproducible script. Keep private inputs local.

Use matched baselines and at least three warmed, alternating runs for timing
comparisons. Compare ordinary batches as well as hard cases. Investigate a
repeated median slowdown above 10%; above 20%, redesign/defer the change. A
smaller slowdown still needs a justified quality gain. Do not remove protections
against wrong acceptances to win timing comparisons. Record timeouts and checks
that were stopped instead of treating them as passes.

## Case index

| ID | Failure family and example | Status | Evidence / checks |
|---|---|---|---|
| EC-001 | Explicit unit position: `25 Smith St, Unit 3` or a unit after the postcode; `Unit 3 at/of/@ 25` | Verified in working tree; unreleased | [Written-format report](WRITTEN_ADDRESS_FORMS.md), [regressions](../tests/testthat/test-written-address-forms.R), [corpus](../dev/address_format_corpus.csv) |
| EC-002 | Floors and decorated lot labels: `Second Floor`, `Ground Floor`, `Lot No. 7` | Verified in working tree; unreleased | Same report/tests; preserve floor, unit, lot and house as separate fields |
| EC-003 | Letter-prefixed units: `A12`, `B407`, `UNIT LG02/25` can lose letters and select numeric units | Verified in working tree; unreleased | Earlier single-letter work relates to [issue 43](https://github.com/KyleHaynes/gnafr/issues/43). Two-letter slash identifiers now survive both parser paths; explicit `UNIT U3/25` retains U3. [Competing-record and independent raw-evidence tests](../tests/testthat/test-systematic-identifiers.R) prevent loss of letters or a unit number hidden by the same house digits |
| EC-004 | Plan code/number evidence: `Lot 7 on RP25, 25 Smith St` against parcel `7/SP25` | Verified in working tree; unreleased | [Regression tests](../tests/testthat/test-systematic-identifiers.R): full prefix, plan number and lot must agree with recognised stored parcel metadata; conflicting or unavailable evidence is held back. This is an acceptance check, not a new lot/plan search API |
| EC-005 | Parenthesised subaddresses: `25 Smith St (Unit 3)` or `Unit 3 (25 Smith St)` | Confirmed; open | Street/house fields lost; current synthetic matching examples unmatched. Preserve genuine building/property names when repairing |
| EC-006 | Spaced unit suffix: `Unit 3 A, 25 Smith St` | Confirmed; open | Parsed unit 3, missing house, `A 25 SMITH` as street; requires guarded identifier handling, not blind letter removal |
| EC-007 | Building section between unit and street: `Suite 3, Building A, 25 Smith St` | Confirmed; open | Building text consumed as street; retain both building and unit evidence |
| EC-008 | Copied HTML/country tails: `<br>`, `(Australia)`, trailing `AU` | Confirmed; open | Missing geography and contaminated street text in format probes; foreign-country and legitimate-name controls required |
| EC-009 | Multiple addresses, intersections and rear qualifiers | Investigating; no wrong acceptance reproduced in the current small fixture | Clear multiple-address examples were unmatched; rear example went to review. Do not infer a unique physical address from ambiguous text |
| EC-010 | Compact levels: `L2 U3 25 Smith St` | Confirmed; open | Compact level lost in first format corpus; distinguish level identifiers from building names |
| EC-011 | Lot/plan strings parsed as address components: `Lot 7 RP12345 Smith St` | Confirmed; open | Plan contaminates street/number parsing. Keep separate from EC-004, which concerns acceptance of supplied parcel evidence |
| EC-012 | A real word before a comma read as a misspelt street type: `15 VIA ROMA, SURFERS PARADISE` became VIA + ROAD | Verified; ships in 2026.12.13.01 | [Issue 43](https://github.com/KyleHaynes/gnafr/issues/43). The exclusion list applies only at the comma boundary; applied without a comma it broke suburb splits such as `KINGS LANDINGS NOOSAVILLE`. [Parser tests](../tests/testthat/test-parse.R) keep `SMITH STRET,` as a control. Older databases need `gnaf_rebuild_street_type_index()`; `gnaf_check_lookups()` now reports a stale index |
| EC-013 | A lot written as a whole old address, and a number taken from inside a word: `LOT 16 PARK AVENUE 22 CRYSTAL REEF DRIVE`; `LEASE J SP215795 186 KLINGNER ROAD` read as house 15795 | Verified; ships in 2026.12.13.01 | [Issue 43](https://github.com/KyleHaynes/gnafr/issues/43), [parser tests](../tests/testthat/test-parse.R). The old-address pattern needs a unit word or a number straight after the old street: 0 false and 493 true hits in Queensland G-NAF labels. Limit: `LOT 50 FISHERMANS POCKET NO 1 ROAD` still parses oddly (unchanged from 0.0.6) |
| EC-014 | A misspelt street accepted as a different real street when another note was already attached: `MARY ST` taken as `MAY ST`, `BURTON STRET` | Verified; ships in 2026.12.13.01 | [Issue 46](https://github.com/KyleHaynes/gnafr/issues/46). The real-spelling check now covers `accept_with_changes` rows and adds to the existing reason. [Safety tests](../tests/testthat/test-match-safety.R) |

Open formats EC-005 to EC-011 are tracked together in
[issue 49](https://github.com/KyleHaynes/gnafr/issues/49).

## Measurement and investigation log

### 2026-12-13 — published release baseline

- Version: 2026.12.13 versus 0.0.4. Source:
  [release benchmark report](RELEASE_BENCHMARK_2026-12-13.md).
- Historical 100,000-input run: 52 seconds versus 271 seconds; reported source
  address recovery 99.01% versus 97.53%. Refer to that report for settings.
- This is historical context, not a baseline for the current repairs. Its
  interpretation of same-place/alternative-record outcomes is not sufficient
  to establish exact unit-level correctness. Do not equate a shared/nearby
  coordinate with the right unit in future reports.

### 2026-12-13 — EC-001 / EC-002 written-format pass

- State: unreleased working tree, including concurrent letter-prefix work;
  no before/after production accuracy claim.
- Exploration: 59 synthetic formats, with 13 marked repaired in
  [the saved corpus](../dev/address_format_corpus.csv).
- Software checks: 120 cases, 629 passing assertions across parser, existing
  edge cases, new formats and cache checks. Full suite not run for this pass.
- Read-only round trip: 211 source records and their variants, 623 inputs;
  all 623 recovered the exact source PID. Seed 13; reference
  `2026_12_12d_test.duckdb`; cache off, two DuckDB threads; 13.83 seconds.
  This is transformed-source recovery, not independently verified user data.
- Ordinary parser timing: 20,000 synthetic inputs, warmed, three alternating
  pairs. Helper disabled: 1.39 / 1.36 / 1.32 seconds; enabled:
  1.35 / 1.41 / 1.38 seconds. Median difference 0.02 seconds, about 1.5%,
  with overlapping ranges. Memory not measured; shared machine.
- Reproduction and limits: [detailed report](WRITTEN_ADDRESS_FORMS.md),
  [parser benchmark](../dev/bench_parse.R),
  [seeded matching benchmark](../dev/benchmark_edge_cases.R).
  An optional malformed-input baseline was stopped during slow fallback
  searches; it is not a completed before/after comparison.

### 2026-12-13 — EC-003 / EC-004 systematic identity pass

- Status: verified in working tree, unreleased. A 31-format synthetic probe used deliberately competing
  numeric/prefixed units, floors and house numbers. Reference rows were local
  fixtures; no production accuracy denominator applies.
- Confirmed failures: `UNIT LG02/25` returned unit `02`, action `accept`,
  confidence 98; `Lot 7 on RP25, 25 Smith St` accepted a record on `7/SP25`
  at confidence 98. Both demonstrate information loss hidden by digit overlap.
- Fixed: LG02 is preserved; explicitly labelled unit identifiers are checked
  independently of parsing, including letters, zero-padding and repeated-number
  roles. Explicit `UNIT U3/25` retains its U, while bare `U3/25` retains the
  existing shorthand interpretation. A building number is not treated as another
  unit in `BUILDING 2 UNIT 3`.
- Fixed: an explicit lot-on-plan reference is compared with the full stored
  `legal_parcel_id`. A different plan prefix, different lot, contradictory
  metadata, or unrecognised/missing reference prevents automatic acceptance.
  Verified plan digits are explained by the parcel instead of being treated as
  unexplained extra numbers. General cadastral validation and plan-based
  retrieval are outside this change; EC-011 remains open.
- Checks: 170 cases / 907 passing assertions across parser, safety, exact
  indexes, deterministic keys, cache and written-format tests. One existing
  warning explains that legacy weights do not set ladder confidence. A final
  focused run passed 24 assertions after adding repeated-role and explicit-U
  controls. Full package suite not run for this pass.
- Cache algorithm version 28 invalidates older parser/acceptance results.
- Limits: unsupported bare prefixes beyond two letters, spaced suffixes,
  brackets, building sections and complex cadastral descriptions remain open.
  Conservative checks do not prove correctness or resolve ambiguous input.

### 2026-12-13 — EC-003 / EC-004 acceptance-check timing

- Reference: `2026_12_12d_test.duckdb`, read-only; seed 29, 1,000 source rows;
  two DuckDB threads, cache off. Clean labels and a mixed corpus of labels,
  shortened street types and slash-unit notation. Three warmed alternating
  pairs; peak memory not measured.
- Baseline: the same working tree with only the new unit/parcel evidence
  helpers returning no evidence. This isolates their extra cost; it is not
  the previous release or a measurement of the slash-parser change alone.
- Clean (1,000 inputs): median 3.25 s baseline, 3.28 s enabled, +0.9%;
  about 305 inputs/s enabled. Mixed (2,333 inputs): median 7.74 s baseline,
  7.00 s enabled, about 333 inputs/s enabled. Ranges overlap and one baseline
  mixed run took 13.15 s; do not interpret this as an established speedup.
- No returned PIDs changed between paired controls. Matched counts stayed
  1,000 / 2,333; accepted counts stayed 979 / 2,286. These controls establish
  unchanged outcomes on this sample, not a production accuracy rate. New wrong
  acceptances are exercised separately by the competing-record fixtures.
- [Raw timing/control counts](edge_case_runs/2026-12-13-identity-01.csv).
  Reproduce with [the configurable benchmark](../dev/benchmark_identity_checks.R).
  No material slowdown was observed in these samples; large-batch release
  comparison and memory profiling remain unmeasured.

Plan references include their alphabetic prefix, not just their digits; see the
[Queensland guidance](https://environment.qld.gov.au/apps/property-searches-about).
Common RP/SP and BUP/GTP forms are recognised alongside explicitly labelled
lot-on-plan references. Unknown metadata is not silently treated as agreement.

### 2026-12-13 — EC-003 / EC-012 / EC-013 official-address self-test (issue 43)

- State: working tree before and after the issue 43 parser changes; the
  written-format repair was present in both. Reference `gnaf_pli.duckdb`
  (Queensland G-NAF + PLI), before the street-type index rebuild. 100,000
  G-NAF labels, seed 20261213, cache off.
- Parsed right 99.56% -> 99.62%; units 99.42% -> 99.56%; building names
  97.75% -> 98.03%. Came back as themselves 99.678% -> 99.707%; no match
  56 -> 38; `accept_with_changes` on a different address 7 -> 1; accepted as a
  different address 0 -> 0.
- Timing 41.2 s -> 40.9 s, one run each: no slowdown seen, but this is not a
  three-run timing comparison.
- Parse differences on 300,000 labels and 150,000 messy inputs: 206 and 88
  rows changed, and every one checked was a fix. The later EC-003 parser
  changes moved none of them.

### 2026-12-13 — release candidate 2026.12.13.01, full working tree

- State: everything in PR 44 (EC-001 to EC-004 and EC-012 to EC-014), cache
  algorithm version 28. Same reference and seed as above, with the street-type
  index rebuilt; cache off.
- Came back as themselves: 99,717 of 100,000 (99.717%). By action: accept
  92,762 itself and 108 same place; accept_with_changes 3,745 itself, 10 same
  place, 1 different address; review 3,210 itself, 38 same place, 96 different
  address; no match 30. Accepted as a different address: 0.
- Matching took 40.4 s, against 40.9 s above (single runs), so the new unit and
  parcel checks add no visible cost at this scale.
- Full package suite on the final tree: 445 tests, 2,423 expectations,
  0 failures, 0 errors, 0 skipped. The only warnings are the existing ones
  explaining that legacy weights do not set ladder confidence.
- Failure rows kept locally only (`C:/temp/claude_pli/selftest_100k_final`).

## Existing tools and deeper reports

- [Format benchmark and cases](../dev/benchmark_edge_cases.R): candidate
  correctness, wrong accepts, unmatched and ambiguity by written format.
- [Release comparison tooling](../dev/benchmark_release/run.R): separate
  installed versions, cache off, common inputs and reference data. Existing
  scripts have local paths; configure them for the current environment.
- [Parser timing](../dev/bench_parse.R) and
  [matching timing](../dev/benchmark_match_speed.R).
- [Matching review](MATCHING_REVIEW.md),
  [scoring/calibration review](SCORING_OVERHAUL.md),
  [lookup integrity checks](../man/gnaf_check_lookups.Rd),
  [performance history](MATCHING_PERFORMANCE.md).

## Next run template

`Date / EC IDs / commit or working-tree state / status / input source and
identity target / reference snapshot / seed / settings and threads / cache
state / sample sizes / correct, wrong-accepted, review and unmatched counts /
baseline and changed timing medians, throughput and memory / tests / artifacts /
limitations / release inclusion.`
