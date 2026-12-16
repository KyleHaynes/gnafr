# Run from the repository root:
# source("dev/benchmark_no_postcode.R")
# run_no_postcode_benchmark("C:/temp/gnafx.duckdb", "b89ac1e", save = "scratch/no-postcode")
pkgload::load_all(".", quiet = TRUE)
library(data.table)

run_no_postcode_benchmark <- function(db, baseline, n = 3000L, seed = 20261216L,
                                      threads = 2L, save = NULL) {
  stopifnot(n >= 100L, grepl("^[a-f0-9]{7,40}$", baseline))
  old <- new.env(parent = asNamespace("gnafr"))
  functions <- c(".street_pruning_sql", ".repair_locality_short_word", ".repair_address_layout",
    ".apply_accept_safety")
  for (file in c("gnaf_match.R", "parse_repair.R", "parse.R", "match_safety.R")) {
    contents <- system2("git", c("show", paste0(baseline, ":R/", file)), stdout = TRUE)
    if (!is.null(attr(contents, "status"))) stop("Cannot read baseline file: ", file)
    eval(parse(text = contents), envir = old)
  }
  bindings <- mget(functions, envir = old, inherits = FALSE)

  con <- gnaf_connect(db, read_only = TRUE, threads = threads)
  on.exit(gnaf_disconnect(con), add = TRUE)
  old_dt_threads <- data.table::getDTthreads()
  data.table::setDTthreads(1L)
  on.exit(data.table::setDTthreads(old_dt_threads), add = TRUE)
  pick <- function(filter, k) setDT(DBI::dbGetQuery(con, sprintf("
    SELECT * FROM gnaf_addresses WHERE source = 'gnaf' AND alias_type IS NULL
      AND number_first IS NOT NULL AND street_type IS NOT NULL AND postcode IS NOT NULL
      AND state = 'QLD' AND %s
    ORDER BY hash(address_detail_pid || '%d'), address_detail_pid LIMIT %d", filter, seed, k)))
  rows <- function(s, case, value = s$address_label) data.table(
    input = value, truth = s$address_detail_pid, case = case)
  drop_pc <- function(x) sub(" [0-9]{4}$", "", x)
  basic <- pick("flat_number IS NULL AND length(street_name) >= 5 AND contains(address_label, street_name)", n)
  unit <- pick("flat_type = 'UNIT' AND regexp_matches(address_label, '^UNIT [0-9]+[A-Z]? [0-9]')", n)
  level <- pick("flat_number IS NOT NULL AND level_number IS NOT NULL", n %/% 4L)
  directions <- pick(paste("flat_number IS NULL AND regexp_matches(locality_name,",
    "' (NORTH|SOUTH|EAST|WEST)$')"), 100L)
  stopifnot(nrow(basic) == n, nrow(unit) == n, nrow(directions) > 0L)

  typo <- mapply(function(label, street) sub(street, substr(street, 1L, nchar(street) - 1L),
    label, fixed = TRUE), basic$address_label, basic$street_name, USE.NAMES = FALSE)
  slash <- sub("^UNIT ([0-9]+[A-Z]?) ([0-9])", "\\1\uFF0F\\2", unit$address_label[1:100])
  initial <- sub(" ([NSEW])(?:ORTH|OUTH|AST|EST)( QLD)$", " \\1\\2", drop_pc(directions$address_label))
  clean <- rows(basic, "clean")
  no_postcode <- rows(basic, "street_typo", drop_pc(typo))
  controls <- seq_len(n %/% 4L)
  mixed <- rbindlist(list(clean[controls], rows(basic, "street_typo_postcode", typo)[controls],
    no_postcode[controls], rows(basic, "clean_no_postcode", drop_pc(basic$address_label))[controls],
    rows(unit[1:100], "fullwidth_slash", drop_pc(slash)), rows(directions, "locality_initial", initial),
    data.table(input = c(NA_character_, "", "987654 No Such Place Street, Keperra QLD", "QLD"),
      truth = NA_character_, case = "negative")))
  workloads <- list(clean = clean, unit_level = rbind(rows(unit[seq_len(n - nrow(level))], "unit"), rows(level, "level")),
    duplicate = clean[rep(seq_len(n %/% 10L), length.out = n)], mixed = mixed, no_postcode = no_postcode)

  evaluate <- function(input) gnaf_match(input, con, cache = FALSE, verbose = FALSE, max_results = 1L)
  before <- function(input) do.call(testthat::with_mocked_bindings,
    c(list(quote(evaluate(input))), bindings, list(.package = "gnafr")), envir = environment())
  measure <- function(run, input) {
    gc(reset = TRUE)
    seconds <- system.time(out <- run(input), gcFirst = FALSE)[["elapsed"]]
    list(out = out, seconds = seconds, heap_mb = gc()[, 6L])
  }
  timing <- list()
  quality <- list()
  for (workload in names(workloads)) {
    data <- workloads[[workload]]
    message("Timing ", workload, " (", nrow(data), " inputs)")
    invisible(before(data$input))
    invisible(evaluate(data$input))
    for (pair in 1:3) {
      runs <- list(baseline = before, changed = evaluate)
      if (pair == 2L) runs <- rev(runs)
      result <- lapply(runs, measure, input = data$input)
      controls <- which(!data$case %in% c("fullwidth_slash", "locality_initial"))
      stopifnot(identical(as.data.frame(result$baseline$out[input_id %in% controls]),
                          as.data.frame(result$changed$out[input_id %in% controls])))
      for (version in names(result)) {
        run <- result[[version]]
        timing[[length(timing) + 1L]] <- data.table(workload, pair, version, inputs = nrow(data),
          seconds = run$seconds, peak_ncells_mb = run$heap_mb[1L], peak_vcells_mb = run$heap_mb[2L])
        if (pair != 1L) next
        top <- run$out[match(seq_len(nrow(data)), input_id)]
        top[, `:=`(truth = data$truth, case = data$case)]
        quality[[length(quality) + 1L]] <- top[, .(workload, version, inputs = .N,
          exact_pid = sum(address_detail_pid == truth, na.rm = TRUE),
          alias_of_truth = sum(address_detail_pid != truth & principal_pid == truth, na.rm = TRUE),
          different_accepted = sum(action %in% c("accept", "accept_with_changes") &
            (is.na(truth) | (address_detail_pid != truth & (is.na(principal_pid) | principal_pid != truth))), na.rm = TRUE),
          review = sum(action %in% "review"), unmatched = sum(is.na(address_detail_pid))), by = case]
      }
    }
  }
  timing <- rbindlist(timing)
  quality <- rbindlist(quality)
  print(timing[, .(inputs = inputs[1L], median_s = median(seconds),
    inputs_per_s = round(inputs[1L] / median(seconds)), peak_ncells_mb = max(peak_ncells_mb),
    peak_vcells_mb = max(peak_vcells_mb)), by = .(workload, version)])
  print(quality, nrows = nrow(quality))
  if (!is.null(save)) {
    fwrite(timing, paste0(save, "-timing.csv"))
    fwrite(quality, paste0(save, "-quality.csv"))
  }
  invisible(list(timing = timing, quality = quality))
}
