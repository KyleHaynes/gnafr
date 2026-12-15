# EC-003/EC-004 acceptance-check overhead, with unchanged PID/rank controls.
# This compares the current code with only these new evidence checks disabled;
# it is not a comparison against a released package. Run from the repo root:
# source("dev/benchmark_identity_checks.R")
# b <- run_identity_check_benchmark("C:/data/gnaf.duckdb", save = "timing.csv")
source("dev/benchmark_edge_cases.R")

run_identity_check_benchmark <- function(db, n = 1000L, seed = 29L,
                                         repetitions = 3L, threads = 2L, save = NULL) {
  stopifnot(length(db) == 1L, nzchar(db), n >= 3L, repetitions >= 3L)
  con <- gnaf_connect(db, read_only = TRUE, threads = threads)
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- edge_case_sample(con, n = n, seed = seed)
  if (!nrow(s)) stop("No reference records available for the benchmark")
  z <- edge_case_inputs(s)[case %in% c("full", "street_type_dotted", "unit_slash")]
  inputs <- list(clean = s$address_label, mixed = z$input)
  truth <- list(clean = s$address_detail_pid, mixed = z$truth)
  evaluate <- function(values) gnaf_match(values, con, cache = FALSE, verbose = FALSE)
  baseline <- function(values) testthat::with_mocked_bindings(evaluate(values),
    .written_unit_evidence = function(raw) data.table(row = integer(), id = character()),
    .written_parcel_evidence = function(raw, ...) data.table(row = integer(), lot = character(), plan = character()),
    .package = "gnafr")
  rows <- list()
  for (kind in names(inputs)) {
    values <- inputs[[kind]]
    invisible(evaluate(utils::head(values, 20L)))
    for (i in seq_len(repetitions)) {
      if (i %% 2L) {
        a <- system.time(old <- baseline(values))[["elapsed"]]
        b <- system.time(now <- evaluate(values))[["elapsed"]]
      } else {
        b <- system.time(now <- evaluate(values))[["elapsed"]]
        a <- system.time(old <- baseline(values))[["elapsed"]]
      }
      stopifnot(identical(now$input_id, old$input_id),
        identical(now$address_detail_pid, old$address_detail_pid),
        identical(now$match_rank, old$match_rank))
      rows[[length(rows) + 1L]] <- data.table(workload = kind, pair = i,
        inputs = length(values), baseline_seconds = a, changed_seconds = b,
        matched = sum(now$matched),
        exact_source_pid = sum(now$address_detail_pid == truth[[kind]], na.rm = TRUE),
        accepted_before = sum(old$action == "accept", na.rm = TRUE),
        accepted_after = sum(now$action == "accept", na.rm = TRUE),
        seed = seed, threads = threads, cache = FALSE)
    }
  }
  timings <- rbindlist(rows)
  summary <- timings[, .(inputs = inputs[1L], baseline_median = median(baseline_seconds),
    changed_median = median(changed_seconds),
    slowdown_pct = 100 * (median(changed_seconds) / median(baseline_seconds) - 1)), by = workload]
  if (!is.null(save)) fwrite(timings, save)
  print(summary)
  invisible(list(summary = summary, timings = timings, reference = normalizePath(db),
    package_version = as.character(utils::packageVersion("gnafr")),
    identity_target = "exact source PID; no distance-based equivalence"))
}
