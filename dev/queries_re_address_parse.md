# Does `gnaf_build_db()` use `address_parse()`?

Short answers, then the detail.

**Q1. No.** `gnaf_build_db()` never calls `address_parse()`. The `gnaf_addresses`
table is built entirely in SQL from the raw G-NAF PSV columns.

**Q2. Mostly, but not exactly.** Feeding a stored `address_label` back through
`address_parse()` reproduces the stored components for the great majority of
rows, but there are a handful of deliberate, documented divergences (listed
below). gnafr does not rely on that round-trip anyway — it has separate
machinery to keep the two sides comparable.

---

## 1. How the table is actually built

`gnaf_build_db()` ([R/db.R:488](../R/db.R#L488)) is a four-step orchestrator:

1. `gnaf_init()` — create/migrate the schema
2. `gnaf_load_psv()` — load the PSV extract
3. `gnaf_build_street_aliases()` — derive number-free street-only rows
4. `gnaf_status()` — print row counts

All component columns (`flat_type`, `number_first`, `street_name`, …) are taken
straight from `ADDRESS_DETAIL` / `STREET_LOCALITY` / `LOCALITY` inside DuckDB
([`.psv_detail_cols_sql()`](../R/gnaf_load_psv.R#L259)). G-NAF already ships the
address pre-decomposed, so there is nothing to parse — parsing it would only add
a chance to get it wrong.

`address_label` is *composed* from those same columns by
[`.psv_label_sql()`](../R/gnaf_load_psv.R#L207) — it is output of the loader, not
input to it. The data flow is one-directional:

```
PSV columns ──► gnaf_addresses components ──► address_label
```

`address_parse()` ([R/parse.R:177](../R/parse.R#L177)) runs only on *user input*,
in `gnaf_match()` ([R/gnaf_match.R:418](../R/gnaf_match.R#L418)) and the Shiny app.

## 2. Round-tripping a label through `address_parse()`

Verified by running the parser over GNAF-shaped labels (R 4.6.1, `pkgload::load_all`).
These all round-trip cleanly to the stored columns:

| Label | Parsed |
|---|---|
| `12 SMITH STREET, KEPERRA QLD 4054` | 12 / SMITH / STREET / KEPERRA / QLD / 4054 |
| `UNIT 5 12 SMITH STREET, …` | flat UNIT 5, number 12 |
| `SE 3 12 SMITH STREET, …` | flat **SUITE** 3 |
| `APT 210 100 EDWARD STREET, …` | flat **APARTMENT** 210 |
| `L 3 100 EDWARD STREET, …` | level **LEVEL** 3 |
| `LG 1 100 EDWARD STREET, …` | level **LOWER GROUND FLOOR** 1 |
| `12-14 SMITH STREET, …` | number_first 12, number_last 14 |
| `THE CORSO 12 SMITH STREET, …` | building_name THE CORSO |
| `LOT 7 SMITH STREET, …` | lot_number 7 |

The `SE` / `APT` / `L` / `LG` rows above are labels as databases built before
0.0.6 hold them; they still parse correctly, because the parser accepts G-NAF's
codes as well as the words. From 0.0.6 the loader writes the word into the
label, so the same addresses read `SUITE 3 …`, `APARTMENT 210 …`, `LEVEL 3 …`.

Street types align by construction: the loader canonicalises
`STREET_TYPE_CODE` with [`.street_type_case_sql()`](../R/utils.R#L26), which
reads the *same* `.get_street_type_map()` (`inst/extdata/street_types.csv`) the
parser uses. `RD` becomes `ROAD` on both sides, so they cannot drift.

### Where it does *not* align

Six cases, all real:

1. **Abbreviation expansion (`normalize = TRUE`, the default).**
   `3 ST PAULS TERRACE, SPRING HILL QLD 4000` parses to street name
   `SAINT PAULS`, while the table stores `ST PAULS`. Same for `MT`→`MOUNT`,
   `CK`→`CREEK`, and ordinals (`1ST`→`FIRST`). `normalize = FALSE` suppresses
   this and round-trips the raw text.
2. **Flat / level type vocabulary.** *(Fixed in 0.0.6 for newly built
   databases.)* The DB stores G-NAF's raw code in the `flat_type` /
   `level_type` **columns** (`APT`, `SE`, `HSE`, `TNHS`, `L`, `LG`, …), while
   the parser canonicalises to the full English word (`APARTMENT`, `SUITE`, …).
   Those columns still differ textually — they are deliberately a faithful copy
   of the source. What changed is `address_label`: it is now built from the
   canonical word, so a label round-trips to the same `in_flat_type` /
   `in_level_type` the parser produces. A database built before 0.0.6 keeps its
   old labels, so for those this divergence still applies to the label too.
3. **Number suffixes have no column.** `number_first` is `INTEGER`, so
   `12A SMITH STREET` stores `number_first = 12` and the `A` survives *only* in
   `address_label`. The parser returns `in_number_suffix = "A"` — a field with
   no stored counterpart.
4. **Lot numbers.** The label includes `LOT n` only when `NUMBER_FIRST IS NULL`.
   A row with both a lot number and a street number has a non-null
   `lot_number` that is unrecoverable from its own label.
5. **Blank `STREET_TYPE_CODE` rows.** Some real G-NAF records leave the type
   word inside `street_name` (`street_name = "THE POINT CIRCUIT"`,
   `street_type = NULL`). Parsing that label splits it to
   `THE POINT` + `CIRCUIT` — correct behaviour, but it does not equal the
   stored pair.
6. **Street-only alias rows** (`alias_type = 'street_only'`) have no number at
   all, which parses fine but yields `in_number_first = NA`.

## 3. Why none of this breaks matching

gnafr closes each gap explicitly rather than assuming a clean round-trip:

- **`gnaf_street_type_index`** ([R/db.R:301](../R/db.R#L301)) stores a
  best-effort `(effective_name, effective_type)` split for null-type
  `street_name` values, derived with *the same boundary logic* the parser
  applies to input — so scoring compares like with like without mutating the
  stored columns. Case 5 handled.
- **The scorer maps both sides** through `.get_score_flat_type_map()` /
  `.get_score_level_type_map()` ([R/score_components.R:36](../R/score_components.R#L36)),
  reusing the parser's own dictionaries. Without this, input "Apartment 210"
  against a GNAF row coded `APT 210` scored as a *type conflict*. Case 2 handled.
- **`gnaf_exact_index`** ([R/exact_index.R](../R/exact_index.R)) means inputs that
  already *are* GNAF labels skip the parser and the scorer entirely — a hash
  lookup on a normalised key (upper-cased, commas/full stops stripped,
  whitespace collapsed) built by the same SQL expression on both the index and
  the lookup side, so they cannot drift. Where a parse is still needed for
  reporting, `.exact_hit_parsed()` ([R/exact_index.R:257](../R/exact_index.R#L257))
  synthesises the parse-shaped row from the address's *own* components — and its
  code is the clearest inventory of these divergences: it canonicalises
  `flat_type`/`level_type` through the parser maps, re-derives `number_suffix`
  by regex from the label, and nulls `lot_number` unless the label contains the
  word `LOT`. Cases 2, 3, 4 handled.

## 4. Practical guidance

- **Don't re-parse labels to populate or validate components.** Read the
  columns; they are authoritative and free.
- **If you do round-trip** (e.g. to test the parser against real addresses),
  pass `normalize = FALSE` and exclude the six cases above, or you will log
  false failures. The parser's job is to make messy input *comparable* to G-NAF,
  not to be a bijection with it.
- **To benchmark the parser on real data**, `address_label` is a reasonable
  corpus but a flattering one — it is already in canonical form and has no
  typos. `dev/bench_parse.R` and `simulate.R` exist for the harder case.
- **`collapse_same_coordinates = FALSE`** is the default on `gnaf_build_db()`
  and preserves unit-level records; flipping it on drops secondaries whose
  primary has identical coordinates, which changes match coverage.
