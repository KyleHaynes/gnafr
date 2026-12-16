# 2026-12-15: how long do 70,000 addresses take to match?
# -----------------------------------------------------------------------------
# Times gnaf_match() with the cache off on three sets of 70,000 addresses:
#   1. all misspelled, with one or two writing slips each;
#   2. most written correctly, so about 85% match quickly;
#   3. the same as 2, but the misspelled ones have no postcode.
# Set my_file to time a file of your own as well.
#
# Only totals are printed, never addresses. The three sets are saved as CSV
# files in out_dir, so the same addresses can be matched in the app.
# Close the app before running. Takes about 6 minutes, or more on some computers.

library(gnafr)
library(data.table)
options(width = 150)

# ---- Settings: edit these ----------------------------------------------------
db_path <- "C:/temp/gnafx.duckdb"
out_dir <- "C:/temp"
n       <- 70000
my_file <- NULL                # e.g. "C:/temp/my_addresses.csv" (CSV or RDS)
my_col  <- "address"           # the column of addresses in my_file

# ---- Make the addresses ------------------------------------------------------
con <- gnaf_connect(db_path, read_only = TRUE)
pool <- setDT(DBI::dbGetQuery(con, "
  SELECT address_detail_pid, min(address_label) AS address_label FROM gnaf_addresses
  WHERE source = 'gnaf' AND alias_type IS NULL AND state = 'QLD' AND address_label IS NOT NULL
  GROUP BY 1 ORDER BY 1"))
set.seed(20261215)
x <- address_perturb_sample(pool[sample(.N, n)], n, seed = 20261215)
rm(pool)

# Drops a postcode at the end or just before the state, and keeps the state.
drop_postcode <- function(a)
  trimws(sub("[ ,]*\\b[0-9]{4}\\b([ ,]*(QLD|QUEENSLAND))?[ .]*$", "\\1", a, ignore.case = TRUE, perl = TRUE))
# About half the misspelled addresses still match quickly, so 30% misspelled
# leaves about 85% quick.
bad  <- sample(n, 0.30 * n)
sets <- list("1. All misspelled"                    = x$simulated_address,
             "2. About 85% quick, all postcodes"    = replace(x$address_label, bad, x$simulated_address[bad]),
             "3. About 85% quick, rest no postcode" = replace(x$address_label, bad, drop_postcode(x$simulated_address[bad])))
for (i in seq_along(sets))
  fwrite(data.table(id = seq_len(n), address = sets[[i]]), file.path(out_dir, sprintf("speed_test_set%d.csv", i)))
if (!is.null(my_file)) {
  mine <- as.data.frame(gnafr:::.app_read_table(my_file))   # read as the app reads it
  if (!my_col %in% names(mine)) stop("my_file has no column called '", my_col, "'. Set my_col.")
  sets[["My file"]] <- as.character(mine[[my_col]])
}

# ---- Time them ---------------------------------------------------------------
quick <- c("exact_label", "exact_index", "exact_components", "deterministic", "address_detail_pid")
invisible(gnaf_match(x$simulated_address[1:1000], con, cache = FALSE, verbose = FALSE))   # warm-up
results <- rbindlist(lapply(names(sets), function(k) {
  cat("Matching:", k, "\n")
  secs <- system.time(r <- gnaf_match(sets[[k]], con, cache = FALSE, verbose = FALSE))[["elapsed"]]
  r <- r[!duplicated(input_id)]
  data.table(set = k, addresses = nrow(r), seconds = round(secs, 1),
             quick_pct = round(100 * mean(r$match_basis %in% quick), 1),
             no_postcode_pct = round(100 * mean(is.na(r$in_postcode)), 1),
             # The slow ones: not matched quickly, and no postcode to narrow the search.
             slow_no_postcode = sum(!r$match_basis %in% quick & is.na(r$in_postcode)))
}))
gnaf_disconnect(con)
print(results)
