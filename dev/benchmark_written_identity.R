# Match EC-018/EC-019 and controls on one read-only database, alternating the
# working tree with the changed functions as they were at a baseline commit.
# From the repo root, source this file and run:
# run_written_identity_benchmark("C:/temp/gnafx.duckdb", "4d64495", save = "scratch/written.csv")
source("dev/benchmark_edge_cases.R")

run_written_identity_benchmark <- function(db, baseline, n = 3000L, seed = 20261215L,
                                          repetitions = 3L, threads = 2L, save = NULL) {
  stopifnot(n >= 300L, repetitions >= 3L, grepl("^[a-f0-9]{7,40}$", baseline))
  old <- new.env(parent = asNamespace("gnafr"))
  for (file in c("parse_repair.R", "parse_written_forms.R", "identifier_evidence.R", "match_safety.R")) {
    contents <- system2("git", c("show", paste0(baseline, ":R/", file)), stdout = TRUE)
    if (!is.null(attr(contents, "status"))) stop("Cannot read baseline file: ", file)
    eval(parse(text = contents), envir = old)
  }
  bindings <- mget(c(".repair_locality_short_word", ".repair_compound_address_forms",
    ".compound_form_rows", ".written_parcel_evidence", ".accept_safety_reasons",
    ".apply_accept_safety"), envir = old, inherits = FALSE)

  con <- gnaf_connect(db, read_only = TRUE, threads = threads)
  on.exit(gnaf_disconnect(con), add = TRUE)
  sample <- edge_case_sample(con, n = 3L * n, seed = seed)
  pick <- function(filter, k) setDT(DBI::dbGetQuery(con, sprintf("
    SELECT * FROM gnaf_addresses WHERE source = 'gnaf' AND alias_type IS NULL
      AND number_first IS NOT NULL AND street_type IS NOT NULL
      AND postcode IS NOT NULL AND %s
    ORDER BY hash(address_detail_pid || '%d'), address_detail_pid LIMIT %d", filter, seed, k)))
  rows <- function(s, case, value = s$address_label) data.table(
    input = value, truth = s$address_detail_pid, case = case)
  directions <- pick("regexp_matches(locality_name, ' (NORTH|SOUTH|EAST|WEST)$') AND flat_number IS NULL", 100L)
  direction_input <- sub(" ([NSEW])(?:ORTH|OUTH|AST|EST)( [A-Z]+ [0-9]{4})$",
    " \\1\\2", directions$address_label)
  parcels <- pick(paste("regexp_full_match(legal_parcel_id, '[0-9]+/(SP|RP)[0-9]+')",
    "AND regexp_matches(address_label, '^[0-9]+[A-Z]? [A-Z]') AND flat_number IS NULL"), 100L)
  levels <- pick("flat_number IS NOT NULL AND level_number IS NOT NULL", 300L)
  stopifnot(nrow(directions) > 0L, nrow(parcels) > 0L, nrow(levels) > 0L)

  clean <- rows(sample[is.na(flat_number)][seq_len(n)], "clean")
  unit_level <- rbind(rows(levels, "level"),
    rows(sample[!is.na(flat_number)][seq_len(n - nrow(levels))], "unit"))
  noisy <- edge_case_inputs(rbind(sample[!is.na(flat_number)][seq_len(n %/% 2L)],
    sample[is.na(flat_number)][seq_len(n - n %/% 2L)]))
  noisy <- noisy[case %in% c("street_type_dotted", "unit_slash", "no_commas")]
  set.seed(seed)
  mixed <- rbindlist(list(noisy[sample.int(nrow(noisy), n), .(input, truth, case)],
    rows(directions, "trailing_initial", direction_input),
    rows(parcels, "slash_parcel", paste("Lot", parcels$legal_parcel_id, parcels$address_label)),
    data.table(input = c(NA_character_, "", "987654 No Such Place Street, Keperra QLD 4054"),
      truth = NA_character_, case = "negative")))
  duplicate <- clean[rep(seq_len(n %/% 10L), length.out = n)]
  workloads <- list(clean = clean, unit_level = unit_level, duplicate = duplicate, mixed = mixed)

  evaluate <- function(input) gnaf_match(input, con, cache = FALSE, verbose = FALSE, max_results = 1L)
  baseline_match <- function(input) do.call(testthat::with_mocked_bindings,
    c(list(quote(evaluate(input))), bindings, list(.package = "gnafr")), envir = environment())
  measure <- function(run, input) {
    gc(reset = TRUE)
    seconds <- system.time(out <- run(input), gcFirst = FALSE)[["elapsed"]]
    peak <- gc()[, 6L]
    list(seconds = seconds, out = out, peak_ncells_mb = peak[1L], peak_vcells_mb = peak[2L])
  }
  summarise <- function(result, workload, data, pair, version) {
    top <- result$out[match(seq_len(nrow(data)), input_id)]
    top[, `:=`(case = data$case, truth = data$truth)]
    total <- top[, .(inputs = .N, exact_pid = sum(address_detail_pid == truth, na.rm = TRUE),
      alias_of_truth = sum(address_detail_pid != truth & principal_pid == truth, na.rm = TRUE),
      different_accepted = sum(action %in% c("accept", "accept_with_changes") &
        (is.na(truth) | (address_detail_pid != truth & (is.na(principal_pid) | principal_pid != truth))), na.rm = TRUE),
      review = sum(action %in% "review"), unmatched = sum(is.na(address_detail_pid))), by = case]
    list(timing = data.table(workload, pair, version, inputs = nrow(data), seconds = result$seconds,
      peak_ncells_mb = result$peak_ncells_mb, peak_vcells_mb = result$peak_vcells_mb), quality = total)
  }
  timed <- list()
  quality <- list()
  for (workload in names(workloads)) {
    data <- workloads[[workload]]
    message("Timing ", workload, " (", nrow(data), " inputs)")
    invisible(baseline_match(data$input))
    invisible(evaluate(data$input))
    for (pair in seq_len(repetitions)) {
      runs <- list(baseline = baseline_match, changed = evaluate)
      if (pair %% 2L == 0L) runs <- rev(runs)
      for (version in names(runs)) {
        result <- measure(runs[[version]], data$input)
        report <- summarise(result, workload, data, pair, version)
        timed[[length(timed) + 1L]] <- report$timing
        if (pair == 1L) quality[[length(quality) + 1L]] <- cbind(report$timing[, .(workload, version)], report$quality)
      }
    }
  }
  timed <- rbindlist(timed)
  quality <- rbindlist(quality)
  report <- timed[, .(inputs = inputs[1L], median_s = median(seconds),
    per_second = round(inputs[1L] / median(seconds)), peak_ncells_mb = max(peak_ncells_mb),
    peak_vcells_mb = max(peak_vcells_mb)), by = .(workload, version)]
  print(report)
  print(quality, nrows = nrow(quality))
  if (!is.null(save)) {
    fwrite(timed, save)
    fwrite(quality, paste0(tools::file_path_sans_ext(save), "-quality.csv"))
  }
  invisible(list(timing = timed, quality = quality, summary = report))
}
