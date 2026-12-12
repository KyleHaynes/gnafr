# Accuracy and score-separation benchmark against simulated_inputs.rds.
#
# Each simulated input carries the PID of the address it was perturbed from,
# so top-1 correctness can be measured, along with how well the score
# separates right answers from wrong ones.
#
# Splits are fixed and disjoint by PID: the inputs are shuffled once (seed 1)
# and the first 20,000 distinct PIDs form "tune", the next 20,000 "test".
# Tune scoring constants on "tune" only; report "test" once per change.
#
# Run from the repository root:
#
#   source("dev/benchmark_accuracy.R")
#   acc <- run_accuracy_benchmark("tune", db = "C:/temp/test3d.duckdb")
#   acc <- run_accuracy_benchmark("test", n = 5000, match_args = list(scoring = "legacy"))
#
# Or non-interactively, using environment variables:
#
#   GNAFR_ACC_SPLIT=tune GNAFR_ACC_N=5000 GNAFR_ACC_DB=... Rscript dev/benchmark_accuracy.R
#
# (GNAFR_ACC_SCORING=legacy compares against the weighted scoring.)
#
# `recall = TRUE` runs a second pass with max_results = 5 and min_score = 0
# to measure candidate recall@5 (is the right PID anywhere in the top five?).
#
# Two caveats about the simulated truth, handled here:
#   * The street_typo perturbation also scrambles digits ("10 WOLLEMI ST"
#     becomes "01 WOLLEMI ST"), so roughly 1 in 12 inputs names a different,
#     real address and no matcher should return the original. `recoverable`
#     marks inputs whose numbers survive (same multiset of integer tokens as
#     the original label); headline metrics use those.
#   * Some distinct PIDs carry an identical label. A match whose label equals
#     the truth's database label counts as `correct_equiv`.
pkgload::load_all(".", quiet = TRUE)
library(data.table)

.ACC_SPLIT_SIZE <- 20000L

accuracy_split <- function(split = c("tune", "test"), n = NULL,
                           path = "simulated_inputs.rds") {
  split <- match.arg(split)
  sim <- readRDS(path)
  set.seed(1L)
  sim <- sim[sample(.N)]
  sim <- sim[!duplicated(ADDRESS_DETAIL_PID)]
  idx <- if (split == "tune") seq_len(.ACC_SPLIT_SIZE) else
    .ACC_SPLIT_SIZE + seq_len(.ACC_SPLIT_SIZE)
  sim <- sim[idx]
  if (!is.null(n) && n < nrow(sim)) sim <- sim[seq_len(n)]
  sim
}

.acc_auc <- function(score, label) {
  ok <- !is.na(score)
  score <- score[ok]; label <- label[ok]
  r <- rank(score)
  n1 <- sum(label); n0 <- sum(!label)
  if (!n1 || !n0) return(NA_real_)
  (sum(r[label]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# Sorted integer tokens, so "01" and "1" agree but "10" and "01" do not.
.acc_digits <- function(x) vapply(regmatches(x, gregexpr("[0-9]+", x)),
  function(v) paste(sort(as.character(as.integer(v))), collapse = " "), "")

.acc_db_labels <- function(con, pids) {
  duckdb::duckdb_register(con, "__acc_pids__", data.frame(pid = pids))
  on.exit(duckdb::duckdb_unregister(con, "__acc_pids__"), add = TRUE)
  setDT(DBI::dbGetQuery(con, "SELECT g.address_detail_pid AS pid, g.address_label AS label,
           CASE WHEN g.alias_type IS NOT NULL THEN NULLIF(g.principal_pid, '') END AS principal
    FROM gnaf_addresses g JOIN __acc_pids__ p ON g.address_detail_pid = p.pid"))
}

.acc_correct <- function(res, truth) {
  ok <- res$matched & (res$address_detail_pid == truth |
    (!is.na(res$principal_pid) & res$principal_pid == truth))
  ok[is.na(ok)] <- FALSE
  ok
}

run_accuracy_benchmark <- function(split = "tune", n = NULL,
                                   db = "C:/temp/test3d.duckdb",
                                   match_args = list(), recall = FALSE,
                                   save = NULL, sim = NULL) {
  if (is.null(sim)) sim <- accuracy_split(split, n)
  con <- gnaf_connect(db, read_only = TRUE)
  on.exit(gnaf_disconnect(con), add = TRUE)

  args <- utils::modifyList(list(cache = FALSE, verbose = FALSE), match_args)
  elapsed <- system.time(res <- do.call(gnaf_match,
    c(list(sim$simulated_address, con), args)))[["elapsed"]]
  top <- res[match_rank %in% 1L | !matched]
  top <- top[!duplicated(input_id)]
  top[, truth := sim$ADDRESS_DETAIL_PID[input_id]]
  top[, perturbations := sim$perturbations[input_id]]
  top[, correct := .acc_correct(top, truth)]
  top[, recoverable := .acc_digits(sim$simulated_address[input_id]) ==
        .acc_digits(sim$ADDRESS_LABEL[input_id])]
  truth_labels <- .acc_db_labels(con, unique(top$truth))
  top[, truth_db_label := truth_labels[match(truth, truth_labels$pid), label]]
  top[, truth_principal := truth_labels[match(truth, truth_labels$pid), principal]]
  # Same label, or the same address through its principal record.
  top[, correct_equiv := correct | (matched & !is.na(address_label) &
        address_label == truth_db_label) |
        (matched & !is.na(truth_principal) & (address_detail_pid == truth_principal |
          (!is.na(principal_pid) & principal_pid == truth_principal)))]
  top[is.na(correct_equiv), correct_equiv := FALSE]

  score_col <- if ("confidence" %in% names(top)) "confidence" else "total_score"
  top[, score := as.numeric(get(score_col))]
  rec <- top[recoverable == TRUE]
  m <- rec[matched == TRUE]
  summary <- data.table(
    split = split, inputs = nrow(top), recoverable = nrow(rec), score = score_col,
    seconds = round(elapsed, 1),
    sec_per_10k = round(elapsed / nrow(top) * 1e4, 1),
    top1_all = round(mean(top$correct), 4),
    matched = round(mean(rec$matched), 4),
    top1 = round(mean(rec$correct_equiv), 4),
    wrong_matches = sum(!m$correct_equiv),
    auc = round(.acc_auc(m$score, m$correct_equiv), 4),
    mean_score_correct = round(mean(m[correct_equiv == TRUE, score]), 1),
    mean_score_wrong = round(mean(m[correct_equiv == FALSE, score]), 1))

  # Thresholds on recoverable inputs: what acceptance at each score buys.
  at <- function(t) m[score >= t, .(
    threshold = t, accepted = .N, coverage = round(.N / nrow(rec), 4),
    precision = round(mean(correct_equiv), 4), wrong = sum(!correct_equiv))]
  thresholds <- rbindlist(lapply(c(60, 70, 80, 85, 90, 95, 98, 100), at))

  by_perturbation <- rec[, .(perturbation = trimws(unlist(strsplit(perturbations, ",")))),
    by = .(input_id, correct_equiv, matched)][, .(n = .N,
    matched = round(mean(matched), 4), correct = round(mean(correct_equiv), 4)),
    by = perturbation][order(correct)]

  basis_col <- intersect(c("match_basis"), names(rec))
  by_basis <- if (length(basis_col)) rec[, .(n = .N, share = round(.N / nrow(rec), 4),
    correct = round(mean(correct_equiv), 4)), by = match_basis][order(-n)] else NULL
  status_col <- intersect(c("status"), names(rec))
  by_status <- if (length(status_col)) rec[, .(n = .N, share = round(.N / nrow(rec), 4),
    correct = round(mean(correct_equiv), 4)), by = status][order(-n)] else NULL

  recall5 <- NA_real_
  if (isTRUE(recall)) {
    rargs <- utils::modifyList(args, list(max_results = 5L, min_score = 0L))
    r5 <- do.call(gnaf_match, c(list(sim$simulated_address, con), rargs))
    r5[, truth := sim$ADDRESS_DETAIL_PID[input_id]]
    r5[, correct := .acc_correct(r5, truth) |
         (matched & address_label == truth_labels[match(truth, truth_labels$pid), label])]
    r5[is.na(correct), correct := FALSE]
    hit <- r5[, .(hit = any(correct)), by = input_id]
    recall5 <- round(mean(hit$hit[match(rec$input_id, hit$input_id)] %in% TRUE), 4)
  }
  summary[, recall_at_5 := recall5]

  print(summary)
  print(thresholds)
  print(by_perturbation)
  if (!is.null(by_basis)) print(by_basis)
  if (!is.null(by_status)) print(by_status)
  out <- list(summary = summary, thresholds = thresholds,
              by_perturbation = by_perturbation, by_basis = by_basis,
              by_status = by_status, rows = top)
  if (!is.null(save)) saveRDS(out, save)
  invisible(out)
}

if (!interactive() && sys.nframe() == 0L) {
  if (nzchar(Sys.getenv("GNAFR_ACC_NODET", ""))) options(gnafr.det_keys = FALSE)
  n <- Sys.getenv("GNAFR_ACC_N", "")
  scoring <- Sys.getenv("GNAFR_ACC_SCORING", "")
  acc <- run_accuracy_benchmark(
    split = Sys.getenv("GNAFR_ACC_SPLIT", "tune"),
    n = if (nzchar(n)) as.integer(n) else NULL,
    db = Sys.getenv("GNAFR_ACC_DB", "C:/temp/test3d.duckdb"),
    match_args = if (nzchar(scoring)) list(scoring = scoring) else list(),
    recall = nzchar(Sys.getenv("GNAFR_ACC_RECALL", "")),
    save = if (nzchar(Sys.getenv("GNAFR_ACC_SAVE", ""))) Sys.getenv("GNAFR_ACC_SAVE") else NULL)
}
