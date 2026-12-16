# 2026-12-12 latest usage

What's new, in short:

- **Confidence and a next step.** Every match gets a 0–100 `confidence` and an
  `action`: accept it, or check it. A `status` says whether it was one clear
  answer or a tie.
- **Addresses with parts missing.** Addresses written without a street type
  ("37 Little Main"), a suburb, a postcode or commas now match far more often.
- **Small slips.** "12 A Smith St" is read as 12A, initials such as "L.J." are
  no longer mistaken for a level, and "XXX" placeholders are ignored.
- **Clean addresses go straight through.** Addresses with no slip, or just one,
  are matched without guesswork (`match_basis = "deterministic"`).
- **G-NAF plus the Queensland PLI in one lookup.** The PLI only adds the
  addresses G-NAF lacks. Where both have one, both map points are kept and the
  distance between them is reported.

```r
# ---- 1. Load the package -----------------------------------------------------
devtools::load_all()
library(data.table)

# ---- 2. Paths: edit these ----------------------------------------------------
db_path  <- "C:/temp/2026_12_12c_test.duckdb"
gnaf_dir <- "C:/temp/G-NAF/G-NAF NOVEMBER 2026/Standard"   # G-NAF Standard folder
pli_zip  <- "C:/temp/DP_PROP_LOCATION_INDEX_QLD.zip"       # Queensland PLI extract

# ---- 3. Build the database once; later runs skip straight to matching --------
con <- gnaf_connect(db_path)

# Load G-NAF only if the database has no addresses yet
has_gnaf <- DBI::dbExistsTable(con, "gnaf_addresses") &&
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_addresses")$n > 0
if (!has_gnaf) {
  if (!dir.exists(gnaf_dir)) stop("G-NAF folder not found: check gnaf_dir")
  gnaf_build_db(con, gnaf_dir, states = "QLD")
}

# Add the PLI if it isn't loaded yet (it only adds what G-NAF lacks)
pli_loaded <- DBI::dbExistsTable(con, "address_sources") &&
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM address_sources WHERE source = 'pli'")$n > 0
if (!pli_loaded) {
  if (file.exists(pli_zip)) gnaf_load_pli(con, pli_zip)
  else message("PLI zip not found: skipping the PLI step")
}

# ---- 4. A few statistics -----------------------------------------------------
# Addresses by source
DBI::dbGetQuery(con, "SELECT source, count(*) AS addresses
                      FROM gnaf_addresses GROUP BY source ORDER BY addresses DESC")

# What each extra source added, linked, and how far apart shared points are
if (DBI::dbExistsTable(con, "address_sources")) {
  DBI::dbGetQuery(con, "SELECT source, n_read, n_added, n_linked,
                               round(median_distance_m, 1) AS median_gap_m,
                               n_far AS gaps_over_50m
                        FROM address_sources")
}

# ---- 5. Edge cases fixed today: edit freely ----------------------------------
addresses <- c(
  # No street type
  "37 Little Main, Palmwoods QLD 4555",
  "79 South Station, Silkstone QLD 4304",
  "14 Central Park, Paget QLD 4740",
  "4 Rum Point, Runaway Bay QLD 4216",
  "79 Golden Valley, Tallebudgera Valley QLD 4228",
  "385 Bracken Ridge, Bracken Ridge QLD 4017",
  # No street type and no commas: known suburbs mark where the street ends
  "22 Charlies Crossing N Upper Coomera QLD 4209",
  "5 Louisa Creek Hay Point QLD 4740",
  "98 Moreton Downs Deception Bay 4508",
  "7 Mount Leyshon Queenton QLD 4820",
  "9 Primrose North Ward QLD 4810",
  "3 Saint Georges Carrara QLD 4211",
  "31 Webb Ellis Pelican Waters QLD 4551",
  "18 North Point Pelican Waters QLD 4551",
  # No street type and no suburb
  "654 Devereux Creek, QLD 4753",
  "497 Reedy Creek, QLD 4610",
  "17 Silky Oak, QLD 4207",
  "8 Lloyd George, QLD 4305",
  "292 San Fernando, QLD 4213",
  "247 Mons School, QLD 4556",
  # No street type and no postcode
  "84 Snowy River, Forest Lake QLD",
  "585 Redland Bay, Capalaba QLD",
  "62 Pebble Beach, Runaway Bay",
  "217 Courtney Gap, Sarina QLD",
  # Letter written apart from the house number
  "16 A Robert Street, Clontarf QLD 4019",
  "5 A Victory St, Newtown QLD 4350",
  "6 C Michel Street, Lowood 4311",
  "50 A Seashore St Marcoola QLD 4564",
  # Placeholders and care-of lines with initials
  "XXX, 13 Nicol Street, Proserpine QLD 4800",
  "c/o L.J. Brown, 18 B Sheoak Drive, Bentley Park QLD 4869"
)

# ---- 6. Match ----------------------------------------------------------------
results <- gnaf_match(addresses, con)

# The key columns: what was typed, what it matched, and what to do with it
cols <- intersect(c("input_raw", "address_label", "confidence", "status", "action",
                    "match_basis", "source", "n_sources", "source_distance_m"),
                  names(results))
results[, ..cols]

# Quick summary
results[, .N, by = action]
results[, .N, by = match_basis]

# Every source's point for each match (G-NAF and PLI side by side)
gnaf_join_sources(results, con)

# The old scoring is still there, for comparison
legacy <- gnaf_match(addresses, con, scoring = "legacy")

gnaf_disconnect(con)
```
