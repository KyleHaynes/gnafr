# 2026-12-12 Claude benchmarks
#
# The speed checks behind issue #32, written so you can run them on your
# own machine and compare.
# https://github.com/KyleHaynes/gnafr/issues/32
#
# My numbers (Queensland G-NAF, November 2026, database rebuilt with the new
# loader, `cache = FALSE`, warm session):
#
#   batch                         before    after
#   your 30 addresses              6.9 s    4.8 s
#   20,000 simulated              20.6 s   14.6 s
#   100,000 simulated             69.5 s   36.4 s   (about 2,700 a second)
#   100,000, scoring = "legacy"   33.8 s   26.7 s
#   50,000 street typos                     34.4 s   (section 6b)
#   100,000 street typos                    58.9 s   (about 1,700 a second)
#
# Of the 100,000, about 90,800 matched the address they were made from, both
# before and after.
#
# Tip: start from a fresh R session. Old connections left open slow
# everything down.

# ---- 1. Load the package -----------------------------------------------------
devtools::load_all()
library(data.table)

# ---- 2. Paths: edit these ----------------------------------------------------
db_path  <- "C:/temp/2026_12_12b_test.duckdb"
gnaf_dir <- "C:/temp/G-NAF/G-NAF NOVEMBER 2026/Standard"

# ---- 3. Connect, and build the database if it is empty -----------------------
con <- gnaf_connect(db_path)

has_gnaf <- DBI::dbExistsTable(con, "gnaf_addresses") &&
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_addresses")$n > 0
if (!has_gnaf) {
  build_secs <- system.time(gnaf_build_db(con, gnaf_dir, states = "QLD"))[["elapsed"]]
  cat(sprintf("Build: %.0f s\n", build_secs))   # mine: about 90 s
}

# Keys from before today point at the wrong rows. If this says FALSE, run
# gnaf_rebuild_det_keys(con) once. Better: delete the database file and run
# this script again, so the addresses are also stored in the new order.
.det_keys_usable(con)

# ---- 4. One helper: time a batch, and score it when the answer is known -----
time_batch <- function(x, truth = NULL, label = "", ...) {
  secs <- system.time(
    r <- gnaf_match(x, con, cache = FALSE, verbose = FALSE, ...)
  )[["elapsed"]]
  r <- r[order(input_id)]
  out <- data.table(
    batch     = label,
    n         = length(x),
    seconds   = round(secs, 1),
    per_sec   = round(length(x) / secs),
    matched   = mean(r$matched),
    quick     = mean(r$match_basis %chin% "deterministic"),
    correct   = if (is.null(truth)) NA_real_ else
                  sum(r$address_detail_pid == truth, na.rm = TRUE) / length(x)
  )
  out[, c("matched", "quick", "correct") := lapply(.SD, function(v) round(100 * v, 1)),
      .SDcols = c("matched", "quick", "correct")]
  attr(out, "results") <- r
  out
}

# ---- 5. Your 30 addresses ----------------------------------------------------
addresses <- c(
  "37 Little Main, Palmwoods QLD 4555",
  "79 South Station, Silkstone QLD 4304",
  "14 Central Park, Paget QLD 4740",
  "4 Rum Point, Runaway Bay QLD 4216",
  "79 Golden Valley, Tallebudgera Valley QLD 4228",
  "385 Bracken Ridge, Bracken Ridge QLD 4017",
  "22 Charlies Crossing N Upper Coomera QLD 4209",
  "5 Louisa Creek Hay Point QLD 4740",
  "98 Moreton Downs Deception Bay 4508",
  "7 Mount Leyshon Queenton QLD 4820",
  "9 Primrose North Ward QLD 4810",
  "3 Saint Georges Carrara QLD 4211",
  "31 Webb Ellis Pelican Waters QLD 4551",
  "18 North Point Pelican Waters QLD 4551",
  "654 Devereux Creek, QLD 4753",
  "497 Reedy Creek, QLD 4610",
  "17 Silky Oak, QLD 4207",
  "8 Lloyd George, QLD 4305",
  "292 San Fernando, QLD 4213",
  "247 Mons School, QLD 4556",
  "84 Snowy River, Forest Lake QLD",
  "585 Redland Bay, Capalaba QLD",
  "62 Pebble Beach, Runaway Bay",
  "217 Courtney Gap, Sarina QLD",
  "16 A Robert Street, Clontarf QLD 4019",
  "5 A Victory St, Newtown QLD 4350",
  "6 C Michel Street, Lowood 4311",
  "50 A Seashore St Marcoola QLD 4564",
  "XXX, 13 Nicol Street, Proserpine QLD 4800",
  "c/o L.J. Brown, 18 B Sheoak Drive, Bentley Park QLD 4869"
)

# The first match in a session pays one-off start-up costs, so warm up first
invisible(gnaf_match(addresses, con, cache = FALSE, verbose = FALSE))

small <- time_batch(addresses, label = "your 30")
small                                   # mine: about 5 s

# Want to see where the time goes? This prints each step's time
# invisible(gnaf_match(addresses, con, cache = FALSE, verbose = TRUE))

# ---- 6. Simulated Queensland addresses, with known right answers -------------
# simulated_inputs.rds is in the repository. Each row is a real G-NAF address
# written with typical slips, so we know which address it should match.
sim <- readRDS("simulated_inputs.rds")
setDT(sim)
sim <- sim[STATE == "QLD"]
rows <- function(n) 200001:(200000 + n)   # the same rows I used

sizes <- c(1000, 20000, 100000)         # add 500000 if you have the time
runs <- lapply(sizes, function(n) {
  time_batch(sim$simulated_address[rows(n)],
             truth = sim$ADDRESS_DETAIL_PID[rows(n)],
             label = format(n, big.mark = ","))
})
big <- rbindlist(c(list(small), runs))
big
# Columns:
#   per_sec  addresses matched each second
#   matched  % given an address
#   quick    % that took the quick route for clean addresses
#   correct  % that matched the address they were made from

# ---- 6b. 50,000 with a typo in the street name: the slow route ---------------
# The quick route fixes at most one postcode, suburb or street type, never the
# street name, so most go through full scoring, the worst case for speed.
# About 18% still take the quick route: the simulated "street typo" sometimes
# lands on another word (the suburb, "UNIT", a building name), which the quick
# route can handle.
# Most have a second small slip as well (suburb typo, no commas, odd case).
typo <- sim[perturbations %like% "street_typo"]
set.seed(20261212)
typo <- typo[sample(.N, 50000)]
typo[1:10, .(simulated_address, ADDRESS_LABEL, perturbations)]   # what they look like

slow <- time_batch(typo$simulated_address, truth = typo$ADDRESS_DETAIL_PID,
                   label = "50,000 street typos")
slow                                    # mine: 34.4 s, about 18% still quick

# Which kinds of slip did worst?
r_typo <- attr(slow, "results")
typo[, `:=`(got = r_typo$address_detail_pid, confidence = r_typo$confidence,
            action = r_typo$action, got_label = r_typo$address_label)]
typo[, .(n = .N,
         correct = round(100 * mean(!is.na(got) & got == ADDRESS_DETAIL_PID), 1),
         unmatched = round(100 * mean(is.na(got)), 1),
         median_confidence = median(confidence, na.rm = TRUE)),
     by = perturbations][order(-n)]

# The wrong ones, to look through
typo[!is.na(got) & got != ADDRESS_DETAIL_PID,
     .(simulated_address, ADDRESS_LABEL, got_label, confidence, action)][1:20]

# ---- 7. The old scoring, for comparison --------------------------------------
legacy <- time_batch(sim$simulated_address[rows(100000)],
                     truth = sim$ADDRESS_DETAIL_PID[rows(100000)],
                     label = "100,000 legacy", scoring = "legacy")
legacy                                  # mine: about 27 s

# ---- 8. What a big job would take at this speed ------------------------------
rate <- big[n == max(n), per_sec]
data.table(addresses = c(1e5, 3e5, 7e5),
           minutes   = round(c(1e5, 3e5, 7e5) / rate / 60, 1))
# mine: 700,000 in about 4 to 5 minutes

# ---- 9. Where the answers land -----------------------------------------------
r100k <- attr(runs[[length(runs)]], "results")
r100k[, .N, by = action][order(-N)]
r100k[, .N, by = match_basis][order(-N)]

gnaf_disconnect(con)
