# 2026-12-12: 500,000 addresses that cannot take the quick route
#
# Checks the claim from the benchmarks: matching costs about 7 seconds per
# call plus about 0.5 ms per address, so 500,000 should take about 4.5 minutes.
#
# Each input is a different real Queensland address with one typo in the
# street name (two letters swapped, or one dropped). The quick route never
# corrects a street name, so these all go through full scoring.
#
# Run it with Rscript or in R's own console (Rterm or Rgui). In arf, and
# probably RStudio, DuckDB runs several times slower on Windows.
# https://github.com/KyleHaynes/gnafr/issues/32

devtools::load_all()
library(data.table)

db_path  <- "C:/temp/2026_12_12b_test.duckdb"
gnaf_dir <- "C:/temp/G-NAF/G-NAF NOVEMBER 2026/Standard"
n_total  <- 500000

con <- gnaf_connect(db_path)
has_gnaf <- DBI::dbExistsTable(con, "gnaf_addresses") &&
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_addresses")$n > 0
if (!has_gnaf) gnaf_build_db(con, gnaf_dir, states = "QLD")
if (!.det_keys_usable(con)) stop("Old database: delete it and run this again to rebuild it")

# ---- 1. Pick distinct real addresses -----------------------------------------
# Principal addresses with a house number and a street name of 5+ letters
pick <- setDT(DBI::dbGetQuery(con, sprintf("
  SELECT * FROM (
  SELECT address_detail_pid, address_label, street_name
  FROM gnaf_addresses
  WHERE source = 'gnaf' AND alias_principal = 'PRINCIPAL'
    AND COALESCE(alias_type, '') <> 'street_only'
    AND number_first IS NOT NULL
    AND length(street_name) >= 5 AND street_name NOT LIKE '%% %%'
  ) USING SAMPLE %d ROWS (reservoir, 20261212)", round(n_total * 1.1))))

# ---- 2. Put one typo in each street name -------------------------------------
set.seed(20261212)
typo <- function(s) {
  n <- nchar(s)
  i <- vapply(n, function(k) sample(2:(k - 2), 1), integer(1))  # not the first or last letter
  a <- substr(s, i, i); b <- substr(s, i + 1, i + 1)
  swapped <- paste0(substr(s, 1, i - 1), b, a, substr(s, i + 2, n))
  dropped <- paste0(substr(s, 1, i - 1), substr(s, i + 1, n))
  ifelse(a != b & runif(length(s)) < 0.5, swapped, dropped)
}
pick[, street_typo := typo(street_name)]
pick[, input := mapply(function(lab, from, to) sub(paste0(" ", from, " "), paste0(" ", to, " "),
                                                   lab, fixed = TRUE),
                       address_label, street_name, street_typo, USE.NAMES = FALSE)]
pick <- pick[input != address_label]          # the street name really changed
pick <- unique(pick, by = "input")[1:n_total] # every input different
pick[1:10, .(address_label, input)]
cat(sprintf("%s distinct inputs\n", format(uniqueN(pick$input), big.mark = ",")))

# ---- 3. Time it: 100,000 first, then all 500,000 -----------------------------
run <- function(n) {
  x <- pick[1:n]
  secs <- system.time(
    r <- gnaf_match(x$input, con, cache = FALSE, verbose = FALSE)
  )[["elapsed"]]
  r <- r[order(input_id)]
  data.table(
    n         = n,
    seconds   = round(secs, 1),
    predicted = round(7 + 0.0005 * n),      # 7 s per call + 0.5 ms each
    per_sec   = round(n / secs),
    quick_pct = round(100 * mean(r$match_basis %chin% "deterministic"), 2),
    matched   = round(100 * mean(r$matched), 1),
    correct   = round(100 * sum(r$address_detail_pid == x$address_detail_pid, na.rm = TRUE) / n, 1)
  )
}

invisible(gnaf_match(pick$input[1:30], con, cache = FALSE, verbose = FALSE))  # warm up
res <- rbind(run(100000), run(n_total))
res

gnaf_disconnect(con)
