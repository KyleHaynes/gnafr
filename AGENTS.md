# Working guidance for Codex

## Branches, issues and releases

Follow the repository workflow in [CLAUDE.md](CLAUDE.md), including its branch,
issue, pull request, NEWS and version instructions. Work on `development`,
commit only the files for your task and push to `origin/development`. Add the
resolved issue to the open `development` → `main` pull request with a closing
keyword. Kyle handles merges into `main`.

## Geocoding quality and speed

The aim is to improve geocoding quality continuously while preserving fast
batch matching. Read and maintain [the central edge-case register](reports/EDGE_CASE_REGISTER.md)
when investigating or changing parsing, candidate retrieval, ranking,
acceptance checks, lookup indexes or caching.

- Register each systematic issue with a stable ID, examples, the failure and
  expected result, status, test coverage, quality evidence and timing evidence.
  Include unresolved cases and unsuccessful investigations. Keep earlier run
  records; append new measurements instead of replacing history.
- Reproduce the problem before fixing it. Add tests for the correct record and
  realistic competing records: wrong units, floors, house suffixes, lots,
  plans, aliases and nearby addresses. Test false acceptance, not only parsing
  fields or whether a match was found. Preserve all written identity evidence.
- Define correctness at the intended resolution. Two units sharing coordinates
  are different addresses. A nearby point, high score or common building does
  not prove a correct unit/PID match. Separate exact, authoritative alias and
  building-level outcomes in reports.
- Extend the reusable format corpus and seeded benchmarks as cases accumulate.
  Keep verified inputs, seeds, database snapshot and comparison settings fixed.
  Include unmodified controls, unmatched inputs, duplicates, missing values,
  Unicode, negative controls and mixed-format batches where relevant.
- Benchmark hot-path changes against a recorded baseline on ordinary clean,
  unit/level, duplicate-heavy and messy batches, not just the new edge case.
  Keep cache state, threads, data and settings equal; warm up, alternate versions
  and report the median of at least three runs, throughput and relevant memory
  cost. Measure end-to-end matching for matching/acceptance changes and parsing
  separately when useful. Do not run competing heavy timing jobs concurrently.
- Aim for no material slowdown. Investigate a reproducible median slowdown over
  10%; a slowdown over 20% is a redesign/defer signal, not an acceptable default
  cost for an edge-case fix. These are investigation thresholds, not evidence
  that a smaller slowdown is worthwhile. Record absolute times, sample size,
  quality gain and any remaining tradeoff. Do not silently weaken acceptance
  checks to make a benchmark faster.
- Use cheap vectorised gates for uncommon formats. Avoid per-address SQL,
  repeated full-state scans, progress-driven chunking, or rebuilding shared
  indexes/lookups on the matching path. Keep ordinary-address fast paths intact.
- Run focused regressions as changes evolve; run broader matching, safety,
  cache and index checks for shared changes. Mark incomplete, timed-out or
  unavailable checks explicitly. Do not claim production accuracy from synthetic
  tests, or claim an unmeasured speedup. Bump cache/index versions when needed.
- Protect concurrent edits. Do not commit or overwrite somebody else's staged
  changes, or rewrite unrelated work while adding an edge-case fix.

Use the register's run log to show progress over time. Keep the released
version unchanged until a release is requested; record new work as unreleased.
