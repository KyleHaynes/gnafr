# gnafr

[![R-CMD-check](https://github.com/KyleHaynes/graphfast/workflows/R-CMD-check/badge.svg)](https://github.com/KyleHaynes/graphfast/actions)
[![Status](https://img.shields.io/badge/status-development-orange)](https://github.com/KyleHaynes/graphfast)

Fast, fuzzy Australian address matching against the [Geocoded National Address File
(G-NAF)](https://geoscape.com.au/data/g-naf/), backed by an embedded DuckDB database.

- **Bulk matching** — 100k+ addresses in a single call
- **Fuzzy matching** — handles abbreviations, typos, missing fields, and messy real-world strings
- **Agreement scoring** — transparent 0–100 score with per-component breakdown
- **Custom addresses** — add your own records and match them alongside G-NAF

Full documentation: <https://kylehaynes.github.io/gnafr>

## What's new

- The geocoder app writes everything you do as an R script you can run again, and has an Options panel you can save. [#37](https://github.com/KyleHaynes/gnafr/issues/37)
- The geocoder app is rebuilt: every result explains itself, single searches show the working, and batches get a summary, filters and a map. [#20](https://github.com/KyleHaynes/gnafr/issues/20)
- Each match gets a 0–100 confidence and a suggested action: accept or check. [#13](https://github.com/KyleHaynes/gnafr/issues/13)
- Addresses missing a street type, suburb or commas match far more often. [#17](https://github.com/KyleHaynes/gnafr/issues/17)
- Clean addresses are matched straight away, with no guesswork. [#12](https://github.com/KyleHaynes/gnafr/issues/12)
- G-NAF and the Queensland PLI build one lookup, keeping both map points. [#16](https://github.com/KyleHaynes/gnafr/issues/16)
- Bulk matching is 2 to 4 times faster. [#28](https://github.com/KyleHaynes/gnafr/issues/28)
- Building a database works on 32 GB computers. [#30](https://github.com/KyleHaynes/gnafr/issues/30)
- Large batches match about twice as fast again: 700,000 addresses in about 5 minutes. [#32](https://github.com/KyleHaynes/gnafr/issues/32)
- Near matches that are often wrong, and lots without a house number, now ask for a check ([why lots need a check](reports/LOT_ONLY_ADDRESSES.md)). [#35](https://github.com/KyleHaynes/gnafr/issues/35)
- A wrong suburb or street type is only fixed without a check when it is clearly a slip ([examples](reports/SUBURB_AND_STREET_TYPE_FIXES.md)). [#34](https://github.com/KyleHaynes/gnafr/issues/34)
- Fast matches are checked against what you wrote before they are accepted, and `gnaf_check_lookups()` checks a database's lookups ([how](reports/FAST_LOOKUP_SAFETY.md)). [#39](https://github.com/KyleHaynes/gnafr/issues/39)
- Loading the Queensland PLI adds far fewer duplicates and links nothing to the wrong address. [#33](https://github.com/KyleHaynes/gnafr/issues/33)

Details in [NEWS.md](NEWS.md).

---

## Installation

```r
devtools::install_github("KyleHaynes/gnafr")
```

---

## Getting G-NAF data

G-NAF is published by [Geoscape](https://geoscape.com.au/data/g-naf/) in two forms:

- **G-NAF Standard** (recommended) — the full pipe-delimited product: `ADDRESS_DETAIL`, `ADDRESS_ALIAS`, `STREET_LOCALITY_ALIAS`, `LOCALITY_ALIAS`, and more. Use this to get official locality/street *alias* records and the complete set of published columns.
- **G-NAF Core** — a simplified, flattened CSV per state/national extract. Smaller and simpler if you don't need the official alias tables.

gnafr can load either: `gnaf_build_db()` / `gnaf_load_psv()` for Standard, `gnaf_load()` for Core.

---

## Building the database

One call goes from a fresh DuckDB file to a match-ready database. This loads
Queensland from the **G-NAF Standard** product:

```r
library(gnafr)

con <- gnaf_connect("C:/temp/gnafx23.duckdb")

gnaf_build_db(
  con,
  gnaf_dir = "C:/temp/gnaf/G-NAF/G-NAF MAY 2026/Standard",
  states = "QLD"              # or a vector c("QLD","NSW"), or "all"
)
```

`gnaf_build_db()` runs `gnaf_init()`, `gnaf_load_psv()` and
`gnaf_build_street_aliases()` in sequence and prints a `gnaf_status()` summary.
It also builds the lookup indexes, including the exact-label index that lets
`gnaf_match()` answer already-clean addresses without parsing them. The DuckDB
file persists between sessions — build once, then reconnect with
`gnaf_connect()`.

If you edit `gnaf_addresses` yourself, rebuild that index afterwards:

```r
gnaf_rebuild_exact_index(con)
```

### Using G-NAF Core instead

With the G-NAF Core CSV rather than the Standard PSV files, use `gnaf_load()`:

```r
gnaf_load(con, "C:/temp/gnaf.qld.csv")
```

`gnaf_load()` reads the CSV straight into DuckDB — the file is never pulled into
R. Pass a vector of paths for multiple states; `overwrite = TRUE` wipes and
reloads. The two paths are alternatives: pick one per database.

---

### Smaller lookup tables for shared primary/secondary coordinates

Pass `collapse_same_coordinates = TRUE` when loading to remove GNAF secondaries
whose linked primary has exactly the same longitude and latitude:

```r
gnaf_build_db(con, "C:/temp/gnaf/Standard", states = "QLD",
              collapse_same_coordinates = TRUE)
# For Core CSV instead:
gnaf_load(con, "C:/temp/gnaf.qld.csv", collapse_same_coordinates = TRUE)
```

The option also works on `gnaf_load_psv()` and defaults to `FALSE`. It removes
aliases of collapsed secondaries, preserves the primary and its aliases, and
leaves custom addresses and records with missing links or coordinates untouched.
Coordinates must match exactly; unrelated addresses at the same point are retained.
CSV loading applies it to all loaded GNAF rows; PSV loading applies it to each
requested state. Indexes are rebuilt and the match cache is cleared automatically.

This reduces the rows searched by matching, potentially improving lookup speed,
but gives up unit-level detail and can change match scores or coverage. Reload the
source files with the option off to restore removed records. To keep all records
and only change the returned address, use `gnaf_match(return_primary = TRUE)`;
that existing option does not reduce the lookup table or require equal coordinates.

### Adding Queensland's Property Location Index (PLI)

G-NAF lags new development. The Queensland Government's Property Location Index
carries addresses G-NAF does not have yet, and `gnaf_load_pli()` adds them as an extra
step after the database is built:

```r
gnaf_load_pli(con, "C:/temp/DP_PROP_LOCATION_INDEX_QLD.zip")
```

Only addresses whose label G-NAF does not already have are added (with G-NAF-style
labels, GDA2020 coordinates, and a `source` of `"pli"`), and a summary reports how many
were already in G-NAF and how many were added. See [Adding PLI.md](Adding%20PLI.md) for
where to download the data and exactly how it is wrangled.

## Matching addresses

```r
library(gnafr)
con <- gnaf_connect("C:/temp/gnafx23.duckdb")

addresses <- c(
  "unit 110 120 musgrave Road red hill 4000 QLD",
  "18-20 drift cl goldsborough QLD 4865",
  "77 broadwater rd mount gravatt east 4122"
)

results <- gnaf_match(addresses, con, max_results = 1, min_score = 60)
```

`gnaf_match()` returns a `data.table` with one row per match: the matched G-NAF
fields (`address_detail_pid`, `address_label`, `longitude`, `latitude`, …) plus a
0–100 `total_score` and per-component scores (`score_postcode`, `score_suburb`,
`score_street_name`, `score_street_type`, `score_number`, `score_flat`). Inputs
with no match above `min_score` are retained with `matched = FALSE`.

If you already know an address's G-NAF PID, pass it instead of text — it is
resolved by primary-key lookup, skipping parsing and scoring. The argument is
row-parallel to `addresses`, so known PIDs and free text can be mixed:

```r
gnaf_match(con = con, address_detail_pid = "GAQLD156789012")
gnaf_match(c(NA, "77 broadwater rd mount gravatt east 4122"), con,
           address_detail_pid = c("GAQLD156789012", NA))
```

The six scoring buckets use evidence suited to each field:

| Bucket | Default weight | Comparison |
|---|---:|---|
| Postcode | 12 | Exact, existing numeric proximity tiers, limited adjacent-digit transposition credit |
| Suburb | 12 | Equal blend of reshaped Jaro–Winkler and squared normalised Damerau–Levenshtein similarity; opposing directions halve credit |
| Street name | 16 | Same name metrics; full credit requires equal normalised text |
| Street type | 10 | Canonical abbreviations, missing/conflicting type tiers, explicit direction checks |
| Number | 30 | Exact numbers, interval overlap, suffix checks; zero-padded lot identifiers normalised |
| Flat | 20 | Separate unit/level agreement, canonical types and zero-padding normalisation |

See [the scoring formulas](docs/03-theory.qmd#sec-scoring) for details. These are
agreement scores; the metric blend has not been calibrated as a probability.

Key arguments:

| Argument | Default | Effect |
|---|---|---|
| `max_results` | `1` | Return up to N candidates per input, ranked best first. |
| `min_score` | `60` | Drop candidates scoring below this. |
| `include_aliases` | `TRUE` | Include locality/street synonyms and official G-NAF alias records. |
| `resolve_principal` | `FALSE` | Add `principal_*` columns resolving alias matches back to their canonical address. |
| `return_principal` | `FALSE` | Return the full non-alias address linked by `principal_pid`. |
| `return_primary` | `FALSE` | Return the full primary address linked by `primary_pid`, after principal resolution if enabled. |
| `geographies` | `NULL` | Append saved geography attributes by registered name, or use `TRUE` for all available layers. |
| `weights` | defaults | Named list of score weights summing to 100. |

Matching details and review findings are in [MATCHING_REVIEW.md](reports/MATCHING_REVIEW.md).
Scores measure component agreement, rather than a probability of correctness.
Even 100 is not proof of a correct or unique match. When both a lot and street
number are supplied, the street number controls candidate retrieval and number
scoring; the lot is used for these only when the street number is absent.
Use `max_results > 1` to inspect alternatives. Principal/primary options follow
stored PID relationships after ranking and preserve the original address in
`matched_*` columns; they do not depend on the fallback threshold.

Use `gnaf_match_features(results)` to inspect separate number, lot, unit, level,
state and street-direction conflicts, missing evidence, both text comparisons,
and ties among returned candidates. The [scoring overhaul workflow](reports/SCORING_OVERHAUL.md)
provides a logistic baseline and validation process for verified historical data.
No probability model is fitted or enabled by default.

For an interpretation of that evidence, use the opt-in diagnostic layer:

```r
candidates <- gnaf_match(addresses, con, max_results = 5L, cache = FALSE)
diagnostics <- gnaf_match_diagnostics(candidates)
diagnostics[, .(input_id, address_label, total_score, match_completeness,
                returned_candidate_count, candidate_ambiguity, acceptance_status)]
diagnostics$review_reasons
```

`match_completeness` distinguishes complete addresses, compatible number ranges,
missing units/levels, incomplete addresses, street-only evidence, approximate
matches and explicit structural conflicts. It leaves all scores and ranks intact.
Optional postcode/state may be omitted, but supplied corrections remain visible.
`geocode_description` explains the existing point type separately from matching.

`returned_candidate_count` counts original candidate PIDs, preserving distinct
units even when coordinates or returned primary addresses coincide. Multiple
returned PIDs are flagged; a single returned PID has `candidate_ambiguity = "unknown"`
because retrieval and result limits may hide alternatives. `acceptance_status`
is `review`, `not_assessed`, or `unmatched`; **none means automatic acceptance**.
Even a complete address needs a separately validated acceptance policy. These
categories are descriptive, not Queensland confidence scores or probabilities.
See [the Queensland comparison](reports/QUEENSLAND_GEOCODER_REVIEW.md) for the
design rationale and evaluation needed before changing retrieval or acceptance.

### Saved geographies

Register an existing enrichment table once, then request it directly in matches:

```r
gnaf_register_geography(con, "sa2_2021", "gnaf_sa2_2021", points_crs = 7844)
gnaf_list_geographies(con)
gnaf_geography_coverage(con, "sa2_2021")
results <- gnaf_match(addresses, con, geographies = "sa2_2021")
```

Use `gnaf_add_geography()` to calculate a new layer from polygons, or
`gnaf_join_geographies()` to enrich existing results. `gnaf_remove_geography()`
removes a layer and its registration. See [example_usage.MD](reports/example_usage.MD)
for the complete SA2 add, match, coverage and removal demo.

### Shiny geocoder

Launch an interactive geocoding app against the same DuckDB database:

```r
gnaf_app(db_path = "C:/temp/gnafx23.duckdb")
# or reuse an existing connection:
gnaf_app(con = con)
```

The app has seven pages:

- **Home**: open a database and see what it holds.
- **Single search**: type one address and see every step: the verdict, how
  the confidence was worked out point by point, each part of the address
  beside the match, every candidate, the checks, and a map with each source's
  point. Example addresses are one click away, and the same search is shown as
  R code.
- **Batch**: paste addresses or use a CSV of any size. Large files run in the
  background with progress and a cancel button. You get a summary (how many to
  accept, how many to check, why some found nothing), filters, a map, and
  downloads of every row, the best match only, or only the rows that need a
  check.
- **Database**: build the lookup from G-NAF and the Queensland PLI, add your
  own addresses, remove sources, and rebuild indexes or clear the match cache.
- **Settings**: every `gnaf_match()` option, with presets, and the same call
  as R code.
- **R script**: everything you do in the app, written as R code. Each search,
  batch, download and database change is a step; remove steps or add notes,
  then download the script and run it with `source()` to repeat the session.
- **Help**: every label, code and output column explained in plain words.

The gear in the top bar opens **Options**, grouped into sections: table
spacing and text size, which Batch columns show and in what order, default
rows per page and order, the map background, how batches run, and what the R
script records. **Save as my defaults** keeps your options and match settings
for next time.

Every coloured label in the app shows a short meaning on hover and opens its
full explanation in Help when clicked. Each control has a tooltip, and the
small "i" icons open longer notes. Tooltips can be turned off from the top bar.

Uploads are limited to 100 MiB by default (`options(shiny.maxRequestSize = ...)`
in bytes); a file path on the computer running R works for larger files.
Batches run in a separate R process when the app opened the database itself.
With a connection you supply, smaller chunks run inside the app instead.

### Threshold filter (find false positives)

`gnaf_threshold_filter()` opens a smaller app over an existing `gnaf_match()`
result. Drag a range on any score - the component scores, plus the
Jaro-Winkler, Jaccard and Levenshtein text similarities - to split the rows
into in-scope and out-of-scope tables (each showing the input/matched diff),
flag individual inputs as false positives, and copy the equivalent
`data.table` or `dplyr` filter. Pressing "Done" (or closing the window) prints
that filter to the console so you can paste it straight into your script:

```r
results <- gnaf_match(addresses, con)
gnaf_threshold_filter(results)
#> ## data.table
#> # in scope
#> results[matched == TRUE & total_score >= 80 & score_street_name >= 30]
#> ...
```

The text similarity columns come from `gnaf_text_scores()`; when a threshold on
one of them is active the printed code wraps the result in that call
(`gnaf_text_scores(results)[... & jarowinkler_score >= 85]`) so it runs as-is.
The default compares **raw input after basic text normalisation** with the
matched label; it does not expand `RD` to `ROAD`. Use
`gnaf_text_scores(results, input = "standardised")` for reconstructed parsed
input. Whole-address text scores are diagnostics calculated after matching and
do not affect the current ranking.

For large results (hundreds of thousands of rows), the window opens immediately
and a progress bar shows while `gnaf_text_scores()` runs in the background,
threshold sliders are debounced so dragging one only recomputes once you pause,
and the score-distribution histogram is drawn from a sample. Pass
`text_scores = FALSE` to skip the text-score computation entirely if you only
need the component scores, and lower `max_rows` (default `200`, applies to the
two tables only - counts and the generated filter always cover every row) for
snappier redraws on a slow machine.

---

## Custom addresses

Addresses not (yet) in G-NAF — new developments, PO boxes, corrections — can be
added and matched alongside G-NAF transparently:

```r
gnaf_add(con, data.table(
  number_first = 1L, street_name = "EXAMPLE", street_type = "STREET",
  locality_name = "SAMPLETON", state = "QLD", postcode = 4999L
))

gnaf_remove_custom(con, "CUSTOM_1")
```

### Bulk custom import

```r
custom_bulk <- fread("C:/temp/my_custom_addresses.csv")

# Ensure required columns exist and types are correct
custom_bulk[, number_first := as.integer(number_first)]
custom_bulk[, postcode     := as.integer(postcode)]

gnaf_add(con, custom_bulk)
#> Inserted 4,832 custom address(es). Total custom: 4,832.
```

Custom addresses are stored in the same DuckDB file as GNAF data and persist across sessions.

---

## Working with results

### Extracting the best match per input

```r
best <- results[match_rank == 1]
```

### Opening results in a data viewer

`View()` uses whichever viewer the session provides (VS Code, RStudio, Rgui) and
says so instead of erroring when there is nothing to show:

```r
View(best)
View(best[matched == FALSE])   # "best[matched == FALSE] is empty" if all matched
options(suppress = TRUE)       # stop opening the viewer on re-runs
```

### Reviewing agreement and conflicts

```r
# Inspect structural conflicts and ties, even when total_score is high.
evidence <- gnaf_match_features(results)
review <- evidence[has_identifier_conflict == TRUE | tied_best == TRUE]
```

This review filter is not an automatic acceptance rule. Determine acceptance
thresholds from independently verified data, with a held-out test set.

### Identifying unmatched inputs

```r
matched_ids   <- unique(results[matched == TRUE, input_id])
unmatched_ids <- setdiff(seq_along(addresses), matched_ids)

cat(sprintf("%d of %d inputs had no match above min_score\n",
            length(unmatched_ids), length(addresses)))
```

### Joining coordinates back to your data

```r
dt_in[, input_id := .I]

geo <- results[match_rank == 1, .(input_id, total_score, longitude, latitude,
                                   address_label, address_detail_pid)]

dt_out <- geo[dt_in, on = "input_id"]
```

### Inspecting score breakdown for diagnostics

```r
# Addresses where postcode matched but street name didn't
suspect <- results[score_postcode == 20 & score_street_name < 20]

# All components for a specific input
results[input_id == 42, .(match_rank, total_score, score_postcode, score_suburb,
                           score_street_name, score_street_type, score_number,
                           score_flat, address_label)]
```

---

## Performance notes

### Typical throughput

| Input size | Estimated time |
|------------|---------------|
| 1,000 | < 1 second |
| 10,000 | 2–5 seconds |
| 100,000 | 15–45 seconds |
| 500,000 | 2–5 minutes (chunk recommended) |

Times assume a laptop with SSD and ~3M GNAF records for QLD. Results vary with CPU, postcode spread, and proportion of addresses without postcodes.

### What drives performance

**Parsing** — parsing is vectorised and repeated normalised inputs are parsed once. Keep repeated values in the same call so they share this work.

`address_parse()` preserves `input_raw` while repairing malformed encoding,
pasted whitespace, and spacing around ranges and slash numbers. For example,
`Unit 3 40/B Smith St` retains unit `3` and street number `40B`. These structural
repairs also run with `normalize = FALSE`; that option controls abbreviation
expansion. Commas between street and suburb help resolve ambiguous names and
directions. Locality spelling corrections such as `Rocky View` to `Rockyview`
are left to matching against reference addresses.

It needs no database, so it is also the quickest way to see how an input was
understood:

```r
address_parse("U 5 12 smith st, keperra qld 4054")
# in_postcode in_state in_locality in_street_name in_street_type
#        4054      QLD     KEPERRA          SMITH         STREET
# in_number_first in_flat_type in_flat_number
#              12         UNIT              5
```

(One row per input, with every component column; the columns above are a
selection.)

**Postcode spread** — if 100k addresses all share one postcode, the broad fallback join can be large (100k × 2000 GNAF records = 200M pairs). Prefer the tight join path by ensuring street numbers parse correctly.

**DB I/O** — exact number, range, lot, and missing-number branches reduce candidate cardinality before fuzzy scoring. Keep DuckDB statistics current with `ANALYZE` after out-of-band bulk loads.

### Keeping the connection open

Re-using a single connection across multiple `gnaf_match` calls is faster than reconnecting each time. For Shiny apps or API services, keep `con` in a global or module-level variable.

### If `gnaf_load()` / `gnaf_load_psv()` crashes the R session

A hard crash of R (RStudio's "R Session Aborted" bomb, not an R error) during a
bulk load is almost always DuckDB running out of memory — a DuckDB
out-of-memory abort takes the whole R process down rather than raising a
catchable error.

`gnaf_connect()` caps DuckDB's memory to suit the computer: half the memory free
when you connect, at most 40% of the total, and at least 4 GB (a Queensland
build needs about that). DuckDB's own default, 80% of *all* memory, runs a
32 GB computer out of memory because other software already holds part of it.
Set your own cap for the session with `options(gnafr.memory_limit = "6GB")`,
and likewise `gnafr.threads` and `gnafr.temp_directory`.

If a load still fails, lower the cap and the threads, and give DuckDB somewhere
to spill:

```r
con <- gnaf_connect(
  "C:/temp/gnaf.duckdb",
  memory_limit   = "4GB",      # well under the machine's *free* RAM
  threads        = 4,
  temp_directory = "C:/temp/duckdb_spill"  # local, unsynced, unscanned disk
)
```

The loaders also disable DuckDB's `preserve_insertion_order` for the duration
of the load, which removes the largest single memory spike of
`INSERT ... SELECT FROM read_csv(...)`.

Other things worth ruling out on a machine that crashes:

- **Stale crash artifacts** — after a crash, delete any leftover
  `gnaf.duckdb.wal` / `gnaf.duckdb.tmp` next to the database (or start from a
  fresh database file). Replaying a large WAL on the next open can itself
  re-trigger the crash.
- **Antivirus / sync tooling** — ensure the database, its `.wal`, and the temp
  directory are on a local disk excluded from real-time scanning and not under
  OneDrive/DFS folder redirection.
- **Package version skew** — compare `packageVersion("duckdb")` (and R itself)
  between the working and crashing machines; upgrade the crashing machine to
  match. Several older duckdb builds had Windows-specific OOM/crash bugs.

---

## Function reference

| Task | Functions |
|---|---|
| Connect & setup | `gnaf_connect()`, `gnaf_disconnect()`, `gnaf_init()`, `gnaf_status()`, `sample_gnaf()` |
| Load G-NAF | `gnaf_build_db()`, `gnaf_load_psv()` (Standard), `gnaf_load()` (Core CSV), `gnaf_load_pli()` (Queensland PLI, see [Adding PLI.md](Adding%20PLI.md)) |
| Match | `gnaf_match()`, `gnaf_text_scores()`, `gnaf_match_features()` |
| Parse | `address_parse()` |
| Custom addresses | `gnaf_add()`, `gnaf_remove_custom()` |
| Maintenance | `gnaf_canonicalize_street_types()`, `gnaf_build_street_aliases()`, `gnaf_rebuild_locality_index()`, `gnaf_rebuild_street_type_index()`, `gnaf_rebuild_exact_index()` |
| Match cache | `gnaf_cache_status()`, `gnaf_cache_history()`, `gnaf_cache_sample()`, `gnaf_cache_rollback()`, `gnaf_cache_clear()` |
| Geographies | `gnaf_add_geography()`, `gnaf_register_geography()`, `gnaf_list_geographies()`, `gnaf_join_geographies()`, `gnaf_geography_coverage()`, `gnaf_remove_geography()` |
| Spatial & app | `gnaf_app()`, `gnaf_threshold_filter()`, `gnaf_add_spatial()`, `spatial_lookup()`, `plot_boundaries_heatmap()`, `read_shapefile()`, `subset_shapefile()` |
| Viewing data | `View()`, `View2()` |
| Testing | `address_perturb_sample()` |

---

## Documentation

The full manual — how scoring works, the matching paths, a detailed database
build walkthrough, and troubleshooting — is at <https://kylehaynes.github.io/gnafr>.
