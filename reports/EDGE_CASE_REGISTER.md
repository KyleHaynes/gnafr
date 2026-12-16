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
| EC-001 | Explicit unit position: `25 Smith St, Unit 3` or a unit after the postcode; `Unit 3 at/of/@ 25` | Released in 2026.12.13.01 | [Written-format report](WRITTEN_ADDRESS_FORMS.md), [regressions](../tests/testthat/test-written-address-forms.R), [corpus](../dev/address_format_corpus.csv) |
| EC-002 | Floors and decorated lot labels: `Second Floor`, `Ground Floor`, `Lot No. 7` | Released in 2026.12.13.01 | Same report/tests; preserve floor, unit, lot and house as separate fields |
| EC-003 | Letter-prefixed units: `A12`, `B407`, `UNIT LG02/25` can lose letters and select numeric units | Released in 2026.12.13.01 | Earlier single-letter work relates to [issue 43](https://github.com/KyleHaynes/gnafr/issues/43). Two-letter slash identifiers now survive both parser paths; explicit `UNIT U3/25` retains U3. [Competing-record and independent raw-evidence tests](../tests/testthat/test-systematic-identifiers.R) prevent loss of letters or a unit number hidden by the same house digits |
| EC-004 | Plan code/number evidence: `Lot 7 on RP25, 25 Smith St` against parcel `7/SP25` | Released in 2026.12.13.01 | [Regression tests](../tests/testthat/test-systematic-identifiers.R): full prefix, plan number and lot must agree with recognised stored parcel metadata; conflicting or unavailable evidence is held back. This is an acceptance check, not a new lot/plan search API |
| EC-005 | Parenthesised subaddresses: `25 Smith St (Unit 3)` or `Unit 3 (25 Smith St)` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). A bracketed unit moves in front of the house number; a bracketed street after a unit loses its brackets; a bracketed name after the street becomes the building name. Locality notes such as `(LGA KINGAROY)` (72,282 Queensland labels) are left alone |
| EC-006 | Spaced unit suffix: `Unit 3 A, 25 Smith St` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). Only a lone letter between a unit number and the house number joins the unit; the written-unit check reads it the same way, so unit 3 is not accepted for 3A |
| EC-007 | Building section between unit and street: `Suite 3, Building A, 25 Smith St` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). The building section is moved in front of the unit, where building names are read; both stay as evidence |
| EC-008 | Copied HTML/country tails: `<br>`, `(Australia)`, trailing `AU` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). Line-break tags become commas and other tags go; `Australia`/`AU` is removed only in brackets, after the postcode, or between the state and the postcode. Other countries stay, so `(New Zealand)` does not read as Australian |
| EC-009 | Multiple addresses, intersections and rear qualifiers | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). The parser reads the first address; a new check sends corners, two streets, two numbers and rear/behind/opposite/near to review, unless the answer's own label has the same words (`REAR 1 12 JOHNSTON STREET`, `STONES CORNER`). Second streets are only cut where they end the street line, so building names such as `VORES ROAD/WHITESIDE ROAD LINK` are unchanged |
| EC-010 | Compact levels: `L2 U3 25 Smith St` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). Only with a compact unit beside it (`L2 U3`, `U3 L2`): a lone `L2` can be a unit identifier (EC-003) and is left alone |
| EC-011 | Lot/plan strings parsed as address components: `Lot 7 RP12345 Smith St` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-compound-address-forms.R). A plan after a lot (with or without `on`, three or more digits) is removed from the parsed text; the EC-004 check still compares it with the answer's parcel |
| EC-012 | A real word before a comma read as a misspelt street type: `15 VIA ROMA, SURFERS PARADISE` became VIA + ROAD | Released in 2026.12.13.01 | [Issue 43](https://github.com/KyleHaynes/gnafr/issues/43). The exclusion list applies only at the comma boundary; applied without a comma it broke suburb splits such as `KINGS LANDINGS NOOSAVILLE`. [Parser tests](../tests/testthat/test-parse.R) keep `SMITH STRET,` as a control. Older databases need `gnaf_rebuild_street_type_index()`; `gnaf_check_lookups()` now reports a stale index |
| EC-013 | A lot written as a whole old address, and a number taken from inside a word: `LOT 16 PARK AVENUE 22 CRYSTAL REEF DRIVE`; `LEASE J SP215795 186 KLINGNER ROAD` read as house 15795 | Released in 2026.12.13.01 | [Issue 43](https://github.com/KyleHaynes/gnafr/issues/43), [parser tests](../tests/testthat/test-parse.R). The old-address pattern needs a unit word or a number straight after the old street: 0 false and 493 true hits in Queensland G-NAF labels. Limit: `LOT 50 FISHERMANS POCKET NO 1 ROAD` still parses oddly (unchanged from 0.0.6) |
| EC-014 | A misspelt street accepted as a different real street when another note was already attached: `MARY ST` taken as `MAY ST`, `BURTON STRET` | Released in 2026.12.13.01 | [Issue 46](https://github.com/KyleHaynes/gnafr/issues/46). The real-spelling check now covers `accept_with_changes` rows and adds to the existing reason. [Safety tests](../tests/testthat/test-match-safety.R) |
| EC-015 | Suburb names with an old council area in brackets: `NARANGBA (LGA CABOOLTURE)` | Not harmful; no fix needed | [Issue 50](https://github.com/KyleHaynes/gnafr/issues/50). 72,282 Queensland G-NAF rows over 104 suburbs, all `LOCALITY:SYN` aliases of a plain-named main record; none from PLI rows; never in the self-test sample (it takes main records only). Removing them changed none of 30,000 results. [Regression test](../tests/testthat/test-compound-address-forms.R) |
| EC-016 | Free text in the middle of an address (building name, `ATTN`, `C/O`): `6019 ATTN JOHN SMITH 6 PARKLAND BVD`, `UNIT 6019 6 THE PINICLE PARKLAND BVD` | Confirmed; not fixed | [Issue 64](https://github.com/KyleHaynes/gnafr/issues/64). All probed forms return no match; no regression test yet. See the 2026-12-14 log entry |
| EC-017 | A suburb word written `EST` (EAST, WEST, NEST or ESTATE): `57 GOVERNMENT STREET BURPENGARY EST QLD 4508`, `RAILWAY EST`, `CROWS EST` | Verified on `development`; unreleased | [Issue 66](https://github.com/KyleHaynes/gnafr/issues/66). The parser no longer reads `EST` as the street type ESTATE (no lookup street has it), and `.repair_locality_short_word()` keeps the one reading that is a suburb of the postcode with the street and number; when several fit, the suburb is dropped so the postcode search shows them all. [Tests](../tests/testthat/test-short-suburb-words.R), [parser tests](../tests/testthat/test-parse.R). Related: a single trailing letter (`BURPENGARY E`), [issue 68](https://github.com/KyleHaynes/gnafr/issues/68) |

| EC-018 | Trailing suburb compass initial: `57 Government St Burpengary E QLD 4508` or `57 Government St Burpengary E QLD` | Verified in working tree, unreleased | [Issue 68](https://github.com/KyleHaynes/gnafr/issues/68), [tests](../tests/testthat/test-short-suburb-words.R). The geocoder expands an initial only when a postcode or state contains the written street and house number in the expanded locality and no locality is registered as written. `W` and `S` immediately before a postcode without a full state code can still be read as WA and SA. |
| EC-019 | Slash-separated parcel: `Lot 7/SP12345 Smith Rd` or `Lot 7/RP25, 25 Smith St` | Verified in working tree; unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49), [tests](../tests/testthat/test-systematic-identifiers.R). The street parser keeps the lot and the acceptance check compares its full plan reference with candidate metadata. Conflicting or missing parcel evidence sends a would-be acceptance to review. Candidate ranking still uses the street address. |
| EC-020 | Nonstandard unit slash from a pasted address: `3／25 Smith St` or `3\25 Smith St` | Verified in working tree, unreleased | [Issue 49](https://github.com/KyleHaynes/gnafr/issues/49). The parser previously read unit 3 as building text and produced house 25 with no unit. It now reads the fullwidth slash as a slash and recognizes a backslash between unit and house tokens at the start of an address field. The parcel check recognizes the fullwidth slash too. [Competing-record tests](../tests/testthat/test-systematic-identifiers.R), [corpus](../dev/address_format_corpus.csv). |
| EC-021 | An unlabelled hash after a street: `25 Smith St #3` | Confirmed parser failure; deferred | The parser puts `#3` in the street name and loses the street type. An unambiguous unit should be recoverable from the lookup; uncertainty about the role of `#3` requires review. The [audit](../dev/audit_written_identity.R) found that the base address goes to review even when unit 3 exists, with and without the postcode. |
| EC-022 | State search expands one street name into multiple postcode keys even when the postcode is omitted | Verified in working tree, unreleased | [Issue 72](https://github.com/KyleHaynes/gnafr/issues/72). Compare once per state and street key, then join address rows from every postcode. [Tests](../tests/testthat/test-match-performance.R) compare candidates, scores and diagnostics across states and postcodes. |
| EC-023 | Punctuation or an alternate slash hides the plan: `Lot 7/RP25. 25 Smith St` | Confirmed false acceptance | The written plan should send a candidate on `7/SP25` to review. The slash expression expects whitespace, a comma or end of string after the digits, leaving punctuation and some alternate separators outside the independent safety check. See the [audit](../dev/audit_written_identity.R) and [issue 76](https://github.com/KyleHaynes/gnafr/issues/76). |
| EC-024 | A letter on a lot changes its identity: `Lot 7A, 25 Smith St` or `Lot A7, 25 Smith St` | Confirmed false acceptance | The matcher accepts house 25 on lot 7 even while the fixture has a separate lot 7A at house 26. The safety check compares digit groups and can accept the same digits with a conflicting letter. Send contradictory written lots to review. [Audit](../dev/audit_written_identity.R), [issue 76](https://github.com/KyleHaynes/gnafr/issues/76). |
| EC-025 | A letter-only unit disappears: `Unit A 25 Smith St` or `A/25 Smith St` | Confirmed false acceptance at unit resolution | The parser drops `A` and accepts the base address. The explicit-unit evidence check requires a digit. Preserve the written letter and require review when the unit cannot be verified. [Audit](../dev/audit_written_identity.R), [issue 76](https://github.com/KyleHaynes/gnafr/issues/76). |
| EC-026 | A floor after the street: `25 Smith St, 3rd Floor` or `25 Smith St (Third Floor)` | Confirmed loss of a floor match or inaccurate reason | The comma form returns no match when level 3 exists. The parenthesized form finds level 3 with a reason saying the number 3 was missing. The prefix `Level 3 25 Smith St` recovers the exact level. [Audit](../dev/audit_written_identity.R), [issue 76](https://github.com/KyleHaynes/gnafr/issues/76). |

EC-005 to EC-011 were worked on together in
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

### 2026-12-13 — EC-005 to EC-011 compound forms (issue 49)

- State: working tree after release 2026.12.13.01, unreleased. Baseline: the
  released tree (commit c6b6613), same machine, data and settings.
- Format probes: every EC-005 to EC-011 example in
  [the corpus](../dev/address_format_corpus.csv) now parses to the intended
  parts (10 rows marked `repaired_compound_form`), and the four corner, rear
  and two-street rows are marked `held_for_review`. Against competing local
  fixtures (units 3, 3A and 4 at one house; levels 2 and 3; lots 7 and 8 on one
  plan; an official `REAR 1` unit), every repaired form returns the right
  record as `accept`, and corners, two numbers, two streets, rear and behind go
  to review. [Tests](../tests/testthat/test-compound-address-forms.R).
- Unchanged ordinary inputs: re-parsing 300,000 official labels and 150,000
  messy inputs changed 0 rows. A first version cut second streets and numbers
  from 6 official building names (`VORES ROAD/WHITESIDE ROAD LINK`,
  `BERTH 4, 5, 6 & 7`, `CNR FLORENCE STREET & LOT 872`) and 1 messy input;
  cuts were then limited to the end of the street line, and those names are now
  regression tests.
- Self-test, 100,000 labels, seed 20261213, `gnaf_pli.duckdb`, cache off:
  identical to the release (99,717 came back, 0 accepted as a different
  address, same action counts); 40.0 s. This and the matching timing below ran
  before the parse scan was made cheaper; the parsed output is the same.
- Matching timing, 20,000 messy inputs, 4 threads, cache off, warmed, three
  alternating pairs: release 57.11 / 55.50 / 53.97 s, changed 56.71 / 54.79 /
  54.05 s (medians 55.50 and 54.79). Matched, accepted and review counts
  identical (19,939 / 16,024 / 830). Peak memory not measured.
- Parse timing, warmed, three alternating pairs. The first version added a
  10.8% median on labels (20.65 to 22.89 s) and 7.9% on messy inputs, above
  the 10% threshold. Its broad pattern scan over every row was replaced with
  plain text searches and patterns run only on the rows they flag (2.0 s to
  0.56 s for the repair on 300,000 labels). Final: labels 20.51 / 20.31 /
  20.43 s against 20.60 / 20.64 / 20.56 s (median +0.8%); messy 9.63 / 9.83 /
  9.64 s against 9.88 / 10.11 / 9.89 s (median +2.6%).
- Cache algorithm version 29.

### 2026-12-13 — app testing mode (issue 47)

- Not a parser or matching change. App tests check that a testing session
  leaves `gnaf_match_cache` empty while the same session in real work fills
  it, that the R script carries `cache = FALSE` and any switched-off lookup,
  and that the Database page removes only the answers the session added.

### 2026-12-13 — EC-015 bracketed suburb aliases (issue 50)

- Sample: 3,000 main records from the 104 plain suburbs that have a bracketed
  alias and 3,000 from other Queensland suburbs (order by hash, fixed), each
  written five ways (label, no postcode, wrong postcode, suburb typo, no
  suburb): 30,000 inputs. Cache off, four threads.
- A/B: two copies of `gnaf_pli.duckdb`, one with the 72,282 bracketed
  `LOCALITY:SYN` rows removed. Both had the exact-label index and one-slip
  keys rebuilt by the current code, and the suburb index rebuilt.
- Result: 0 of 30,000 rows differed in answer, action, confidence, match
  level or reason; 0 results showed a bracketed label. The right address came
  back for 98.6% to 99.9% of inputs, the same in both copies. Time for the
  15,000 inputs in bracketed-alias suburbs, three warmed alternating pairs:
  38.64 / 38.77 / 38.92 s with them, 38.14 / 38.20 / 38.28 s without (median
  +1.5%). No fix made; a regression test checks that an alias like this never
  wins and that a pasted alias label still parses.
- Those suburbs do go to review more often (house labels 3.7% against 1.3%).
  That comes from a different pattern: an address in one suburb that G-NAF also
  lists under a neighbouring suburb's name, after a suburb was split (22 FIONA
  STREET in Bells Creek and in Nirimba, listed as Bells Creek). See
  [issue 52](https://github.com/KyleHaynes/gnafr/issues/52).
- **Earlier measurements on `gnaf_pli.duckdb` are affected.** Its exact-label
  index (version 1) and one-slip keys (version 3) were built by an older
  gnafr, so the current code silently skipped both. Every self-test and timing
  logged above on that database ran without those two fast lookups; comparisons
  between those runs stay valid, but their absolute times and actions are not
  what a freshly built database gives. Before rebuilding, the same 15,000
  inputs took 167 to 171 s; with both lookups current they took 39 s.
  `gnaf_check_lookups()` reports this; future runs should check it first.

### 2026-12-13 — release candidate 2026.12.13.02, current lookups

- State: PR 51 (EC-005 to EC-011, EC-015 test, app testing mode), cache
  algorithm version 29. Reference: the copy of `gnaf_pli.duckdb` with the
  exact-label index and one-slip keys rebuilt by this code. 100,000 labels,
  seed 20261213, cache off.
- Came back as themselves: 99,959 of 100,000 (99.959%). By action: accept
  92,976 itself and 10 same place; accept_with_changes 5,317 itself and 2 same
  place; review 1,666 itself, 3 same place, 24 different address; no match 2.
  Accepted as a different address: 0. Matching took 18.4 s.
- Not comparable with the 99.717% / 40 s runs above, which ran without the two
  fast lookups (see the EC-015 entry).

### 2026-12-14 — EC-016 free text inside an address ([Issue 64](https://github.com/KyleHaynes/gnafr/issues/64))

- Status: confirmed, not fixed. Reported by Kyle from real writing habits; the
  names in the examples are made up.
- State: `development` at efdaef3. Reference `gnafx.duckdb` (Queensland G-NAF
  November 2026 + PLI, built by `quick_start.R`), read-only, one-slip keys
  current, default settings, cache off.
- Target: `GAQLD163127137`, `UNIT 6019 6 PARKLAND BOULEVARD, BRISBANE CITY QLD
  4000`. `6` and `6A` without a unit are also in the data. No record holds a
  building name, so words such as `THE PINICLE` cannot be checked against it.
- Failed (no match): `6019 6 THE PINICLE PARKLAND BVD`, `U 6019 THE PINICLE 6
  PARKLAND BVD`, `6019 ATTN JOHN SMITH 6 PARKLAND BVD`, `UNIT 6019 6 ATTN: JOHN
  SMITH PARKLAND BVD`, and `C/O`, `UNIT ... ATTN ...` and comma-separated
  variants, each followed by `BRISBANE CITY 4000`.
- Correct today (controls): `UNIT 6019 6`, `6019/6` and `6019 6` forms (accept,
  100), and `ATTN JOHN SMITH UNIT 6019 6 ...` (accept, 98, words read as a
  building name).
- Cause: the extra words stay in the parsed street name; with words between the
  two numbers the house number is lost, or the unit is read as the house number.
- Timing and wider accuracy: not measured. No code changed.

### 2026-12-14 — EC-017 `EST` read as a street type ([Issue 66](https://github.com/KyleHaynes/gnafr/issues/66))

- Status: confirmed; a fix was tried in a scratch session only. Reported by
  Kyle.
- State: `development` at 8179404. Lookup `C:/temp/claude_pli/gnaf_only.duckdb`
  (G-NAF, no PLI), read-only, default settings, cache off.
- Target: `GAQLD155224577_LA427307`, `57 GOVERNMENT STREET, BURPENGARY EAST QLD
  4508`. It is one of six locality aliases of `GAQLD155224577` (principal:
  Deception Bay; also Bellmere, Burpengary, Mango Hill, Narangba).
- Failed (no match): `57 GOVERNMENT STREET BURPENGARY EST QLD 4508`, the same
  with `ST`, and without `QLD`. Parse: street `GOVERNMENT STREET BURPENGARY`,
  type ESTATE, no locality.
- Correct today (controls): with a comma after STREET (accept, 97, through the
  locality spelling check); `BURPENGARY EAST` (accept, 99); `BURPENGARY`
  (accept, 99, Burpengary alias); `BURPENGRY EAST`, `BURPENGARY EASR` (accept,
  97).
- Cause: `EST` maps to ESTATE in `street_types.csv`. `ESTATE` is in
  `.LOCALITY_COLLISION_WORDS`, but the check compares the raw word, so `EST`
  is not caught. No street in this lookup has type ESTATE; six localities end
  in ESTATE.
- Tried: adding `EST` to `.LOCALITY_COLLISION_WORDS` (namespace override, not
  committed). All three failing forms become accept, 97, at the right record.
  `12 SMITH EST QLD 4000` and `5 RIVER EST, BRISBANE QLD 4000` (no earlier
  street type) parse as before. Only 2 of the 20,000 inputs sampled for the
  review benchmark contain the word `EST`.
- Related, not fixed: `57 GOVERNMENT STREET BURPENGARY E QLD 4508` goes to
  review as Deception Bay (85); a trailing `E` is not read as EAST. Logged as
  [issue 68](https://github.com/KyleHaynes/gnafr/issues/68).
- Timing and wider accuracy: not measured.

### 2026-12-14 — EC-017 fixed ([Issue 66](https://github.com/KyleHaynes/gnafr/issues/66))

- State: `development` after c63f7d0, working tree. Same lookup and settings
  (`gnaf_only.duckdb`, read-only, cache off, `max_results = 1`).
- First attempt (only `EST` as a suburb word) was not enough: the suburb
  spelling check then chose between EAST, WEST and NEST by similarity
  (`38 QUAY STREET BUNDABERG EST` accepted as BUNDABERG WEST), and suburbs
  written `RAILWAY EST` / `INNISFAIL EST` fell from accept to review (85).
- Fix: `EST` is a suburb word in the parser, and
  `.repair_locality_short_word()` (R/parse_repair.R) tries ESTATE, EAST, WEST
  and NEST against the lookup: a reading is kept when it is a suburb of the
  postcode holding the street (and the written number). One fit replaces the
  suburb; several fits drop it, so the postcode search returns them all.
- Inputs: G-NAF labels from every Queensland suburb with EAST, WEST, NEST or
  ESTATE as a word, up to 15,000 per word (seed 20261214), that word written
  `EST`, commas removed: 43,339 inputs, 42,950 with a number or lot. "Right"
  means within 30 m of the label's own point.
- With a number or lot, before → after: right and accepted 14,023 → 41,519;
  wrongly accepted 35 → 13; review 10,457 → 1,384; no match 18,435 → 34.
  Eleven of the 13 are the same label 66-98 m away (two records of one
  address); two are lot-only `LOT 300/309 MT STANLEY ROAD` (accept with
  changes, a lot on another plan 2.7 km away). Most of the 35 before were a
  different street kilometres away.
- By word, all inputs (right accept, before → after): EAST 2,690 → 14,535;
  WEST 1,689 → 14,596; NEST 0 → 2,856; ESTATE 9,644 → 9,532 (right review
  354 → 468; wrong accept 27 → 19).
- Unchanged: 300,000 PLI-derived inputs (`p43_inputs.rds`) and 273,632 G-NAF
  labels with and without commas parse the same. Of 150,000 messy inputs, the
  132 holding `EST` mostly keep their answer; `HUME STREET EST TOOWOOMBA` and
  similar now find EAST TOOWOOMBA.
- Timing: `address_parse()` on 300,000 inputs 17.23 s → 17.19 s (median of
  three, alternating, after a warm-up). `gnaf_match()` on 20,000 inputs
  10.93 s → 11.12 s (+1.7%).
- Tests: `test-short-suburb-words.R` (EAST, ESTATE, NEST; two suburbs that
  both fit go to review; controls) and parser tests in `test-parse.R`.

### 2026-12-15 — EC-016, EC-018 to EC-021 format probes

- Baseline `4d64495`, Queensland G-NAF + PLI reference `gnafx.duckdb` opened
  read-only, two DuckDB threads, cache off, one result per input. This was a
  hand-picked probe with no sampling seed. The exact-label, one-slip and
  street-type indexes passed the database lookup checks.
- EC-016: seven variations that put note or building words between the unit,
  house and street still returned no match. This includes comma-delimited
  `6019/6, C/O JANE SMITH, PARKLAND BVD` and a parenthesized `ATTN` note. The
  plain unit, house and house-suffix controls recovered their own PIDs. A
  leading `ATTN JOHN SMITH` also recovered its unit PID. The unbounded note
  can be indistinguishable from street or building words. Issue 64 remains open.
- EC-018: `BURPENGARY E` and `BURPENGARY E.` both returned the principal
  Deception Bay label for review at confidence 85. The full Burpengary East
  label returned the authoritative locality alias `GAQLD155224577_LA427307`
  for `GAQLD155224577`, accepted at confidence 99.
- EC-019: the baseline parser left `/SP12345` in the street. In the controlled
  fixture, `Lot 7/RP25, 25 Smith St` accepted the address on `7/SP25`; the plan
  digits also appeared as the house number. The wrong lot `Lot 8/SP25` was
  accepted with changes. The regression checks both actions and covers
  matching and missing metadata and the same lot number on two plans.
- EC-020 and EC-021: the examples failed to parse into their intended parts.
  The sample strings have no verified source record in this probe, so no
  geocoding accuracy or speed estimate applies to them.

### 2026-12-15 — EC-018 and EC-019 seeded matching comparison

- Baseline `4d64495` versus the unreleased rules, cache algorithm 30. Same
  read-only Queensland `gnafx.duckdb` as above, two DuckDB threads, default
  ladder scoring, `max_results = 1`, cache off, seed `20261215`. Both versions
  warmed on each workload, then ran three alternating pairs on a shared
  workstation. Baseline functions were read from the commit and used in the
  same R session and connection. [Reproduction script](../dev/benchmark_written_identity.R).
- Trailing initials (100 transformed official labels): exact source PID
  81 → 99, authoritative alias of that source 18 → 1, review 84 → 2,
  unmatched 0 → 0. Neither version accepted a different address family.
  Slash parcels (100 numbered source labels with the matching parcel added):
  99 exact source PIDs and one authoritative alias in both versions. This
  positive sample showed no recovery gain for slash parcels. The new
  competing-record tests establish the gain for conflicting or missing plan
  evidence and for slash references whose plan entered the street name.
- The reported `BURPENGARY E` address, the dotted variant and the variant
  with postcode but no state all returned the same authoritative Burpengary
  East alias as the full spelling. All four were accepted at confidence 99.
- All control counts were unchanged, including three unmatched negatives.
  Three clean rows and two transformed controls were accepted or accepted
  with changes under another PID without a recorded link to the source.
  These differences occurred in both versions and were not independently
  adjudicated. Coordinates do not establish equivalence. These are source
  round trips against one snapshot.

| Workload | Inputs | Baseline median | Changed median | Changed inputs/s | Difference |
|---|---:|---:|---:|---:|---:|
| Clean | 3,000 | 3.08 s | 3.25 s | 923 | +5.5% |
| Unit/level | 3,000 | 2.84 s | 2.66 s | 1,128 | −6.3% |
| Duplicate-heavy | 3,000 | 2.95 s | 3.14 s | 955 | +6.4% |
| Mixed | 3,203 | 15.03 s | 15.26 s | 210 | +1.5% |

- The duplicate-heavy sample was slower in all three pairs. It repeated 300
  labels ten times, and the median increase was 0.19 s. The other workloads
  had overlapping ranges. Peak R heap by `gc()` was up to 208.7 MB of nodes
  and 98.1 MB of vector cells in both versions. Native DuckDB memory and
  standalone parser timing were not measured.
- Full package suite: 505 tests and 2,898 expectations, with no failures,
  errors or skips. Warnings concerned the installed Shiny version, app icons
  and the use of custom weights with ladder scoring.
- [Individual runs](edge_case_runs/2026-12-15-written-identity-timing.csv) and
  [quality counts](edge_case_runs/2026-12-15-written-identity-quality.csv).

### 2026-12-15 — speed without a postcode ([Issue 72](https://github.com/KyleHaynes/gnafr/issues/72))

- No case is added: this changes how candidates are found, not which. Every
  column of every result was identical before and after, on inputs with and
  without postcodes, including missing suburbs, missing and wrong numbers,
  bare states, five candidates per address and lower cutoffs.
- Timing (medians of three): 10,000 misspelled inputs without a postcode
  83.9 s → 21.3 s; with a postcode, clean and unit-heavy batches unchanged.
- Tests: `test-match-performance.R` compares the quicker searches with the full
  ones row by row. Details, limits and what is still slow are in the
  [performance history](MATCHING_PERFORMANCE.md).

### 2026-12-16 — do missing postcodes explain the slow run? ([Issue 60](https://github.com/KyleHaynes/gnafr/issues/60))

- No case is added. Working tree clean; 394c1a0 against 3e01f95, installed
  side by side. Queensland from the November 2026 G-NAF Standard download
  (no PLI), seed 20261215, read-only, cache off, default settings, on a server
  with a 16 GB memory limit.
- 70,000 addresses: the same addresses with postcodes take 47 s; with 30% of
  them lacking a postcode, 515 s before #72 and 91.5 s after (median of 3).
  Missing postcodes are what makes a run slow. A 10,000-address slice, three
  runs each, alternating: 64.2 s → 26.3 s, all columns identical.
- Limit: the old code ran out of memory on the full set 3 in three of four
  attempts, so its 515 s is a single run. Details in the
  [performance history](MATCHING_PERFORMANCE.md).

### 2026-12-16 — EC-018, EC-020 and EC-022 without postcodes

- Baseline `b89ac1e` versus the working tree, cache algorithm 31. The
  [benchmark](../dev/benchmark_no_postcode.R) used one read-only connection to
  Queensland G-NAF plus PLI (`gnafx.duckdb`), two DuckDB threads, one data.table
  thread, default ladder scoring, one result per input and cache off. It
  sampled source labels with seed `20261216`, warmed both versions on each
  workload and timed three alternating pairs on a shared workstation.
- EC-018 reproduction: `57 Government St Burpengary E QLD` returned the
  Burpengary East alias for review. The full suburb name recovered the same
  alias and accepted it. State-based expansion now requires the exact street
  and house, including any written house suffix. Competing records with the
  expanded locality in two postcodes go to review. The lookup preserves a
  registered literal locality and requires agreement with the written state,
  house number and suffix before expansion.
- EC-020 reproduction: both `3／25` and `3\25` parsed as house 25 without a
  unit. The fixtures now recover the exact unit with competing units and a
  base address at identical coordinates. The tests require the matcher to
  withhold acceptance when the written unit is missing or when a
  fullwidth-slash plan reference conflicts. `25 Smith St #3` still loses the
  unit and street type (EC-021). The role of a bare trailing hash identifier
  remains open.
- On 100 fullwidth-slash variants of official unit labels without postcodes,
  exact source PIDs rose from 0 to 100, accepts with a different unlinked PID
  fell from 97 to 0, and reviews fell from 3 to 0. On 100 labels with a
  trailing suburb initial and no postcode, exact PIDs rose from 66 to 100,
  authoritative aliases of the source fell from 34 to 0, and reviews fell
  from 100 to 0. Neither version accepted an unlinked PID in the initial
  sample. These are transformed-source round trips against one snapshot.
- Every returned column agreed across all paired runs for the controls,
  including missing and unmatched inputs and the 3,000 no-postcode street
  typos. Among the latter, both versions returned 2,940 exact PIDs and 12
  authoritative aliases, with 108 reviews, one unmatched input and 16 accepts
  with a different unlinked PID. Those differences were not adjudicated.

| Workload | Inputs | Baseline median | Changed median | Changed inputs/s |
|---|---:|---:|---:|---:|
| Clean | 3,000 | 2.58 s | 2.58 s | 1,163 |
| Unit and level | 3,000 | 2.03 s | 2.06 s | 1,456 |
| Duplicate-heavy | 3,000 | 2.23 s | 2.23 s | 1,345 |
| Mixed | 3,204 | 17.98 s | 17.96 s | 178 |
| Street typos, no postcode | 3,000 | 16.61 s | 14.10 s | 213 |

- The no-postcode median fell by 15.1%. The speedup varied across pairs
  (2.9%, 15.1% and 2.7%). Peak R heap on this batch was 210.2 MB for nodes
  and 136.1 MB for vector cells in both versions. Native DuckDB peak memory
  and standalone parser timing were not measured. The state search still
  examines candidates across the state, and low cutoffs still allow a wider
  search than the default.
- Full package suite on an isolated snapshot of the geocoding changes: 515
  tests, 2,966 passing expectations, zero failures, errors or skips. The 18
  warnings concerned Shiny, app icons and custom weights with ladder scoring.
- [Individual times](edge_case_runs/2026-12-16-no-postcode-timing.csv) and
  [quality counts](edge_case_runs/2026-12-16-no-postcode-quality.csv).

### 2026-12-16 — Written identity review on `df87315`

- Ran the parser, edge-case, postcode, matching-performance, safety, cache,
  exact-index and deterministic-key test files. 139 tests and 829 passing
  expectations, with zero failures, errors or skips. The 11 warnings were
  the scorer's custom-weight warnings.
- The [reusable audit](../dev/audit_written_identity.R) compared 56 synthetic
  inputs against seven same-coordinate records, including an ordinary building,
  three units, a level, a house with a letter suffix and the next house on lot
  7A. The same cases ran with and without a postcode. Both settings reproduced
  11 unsafe accepts and two floor outcomes requiring correction. The ordinary
  controls recovered the expected PIDs. A hash-only `#3` returned the base
  address for review in both settings (EC-021).
- The seeded sample used a read-only Queensland G-NAF plus PLI snapshot
  (`gnafx.duckdb`), two DuckDB threads, cache off, default ladder scoring and
  one result per input. The 100 selected G-NAF principal labels had known
  `SP` or `RP` parcels. Seed `20261216` selected six rows where the plan number
  equalled the house number first, then selected 94 other rows by PID hash.
  This deliberately exercises the missing-evidence check when digit groups
  coincide. The results describe these constructed tests on this snapshot.

| Variation | Inputs | Exact PID | Accept | Accept with changes | Review |
|---|---:|---:|---:|---:|---:|
| Unmodified label | 100 | 100 | 100 | 0 | 0 |
| Matching plan | 100 | 100 | 100 | 0 | 0 |
| Conflicting plan followed by a comma | 100 | 100 | 0 | 0 | 100 |
| Conflicting plan followed by a period | 100 | 100 | 6 | 94 | 0 |
| Conflicting plan followed by a semicolon | 100 | 100 | 6 | 94 | 0 |
| Conflicting plan in parentheses | 100 | 100 | 6 | 94 | 0 |
| Conflicting lot suffix | 100 | 100 | 99 | 1 | 0 |
| Letter-only unit on a primary address | 100 | 100 | 100 | 0 | 0 |

- The exact PID column counts the source building record. A returned source
  PID still conflicts with the rewritten lot or plan, or fails to identify
  the written unit. Every plain conflicting plan produced an explicit parcel
  reason. The punctuation variants produced none. No authoritative aliases
  or unmatched rows occurred in the seeded sample. Performance was not
  measured in this review.
- [Synthetic observations](edge_case_runs/2026-12-16-written-identity-review-fixtures.csv)
  and [seeded counts](edge_case_runs/2026-12-16-written-identity-review-sample.csv).
  The four findings remain open in [issue 76](https://github.com/KyleHaynes/gnafr/issues/76).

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
