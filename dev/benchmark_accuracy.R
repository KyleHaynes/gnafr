# Accuracy and score-separation benchmark against simulated_inputs.rds.
#
# Each simulated input carries the PID of the address it was perturbed from,
# so top-1 correctness can be measured, along with how well total_score
# separates right answers from wrong ones. Run from the repository root:
#
#   Sys.setenv(GNAFR_ACC_N = "10000", GNAFR_ACC_DB = "C:/temp/test3d.duckdb")
#   source("dev/benchmark_accuracy.R")
#
# GNAFR_ACC_SAVE writes the scored rows to an RDS for later comparison.
# The sample is fixed (seed 1), so runs on different versions are comparable.
pkgload::load_all(".", quiet = TRUE)
library(data.table)

run_accuracy_benchmark <- function() {
  n <- as.integer(Sys.getenv("GNAFR_ACC_N", "10000"))
  path <- Sys.getenv("GNAFR_ACC_DB", "C:/temp/test3d.duckdb")
  save_path <- Sys.getenv("GNAFR_ACC_SAVE", "")
  sim <- readRDS("simulated_inputs.rds")
  set.seed(1L)
  sim <- sim[sample(.N, n)]
  con <- gnaf_connect(path, read_only = TRUE)
  on.exit(gnaf_disconnect(con), add = TRUE)

  elapsed <- system.time(res <- gnaf_match(sim$simulated_address, con,
    cache = FALSE, verbose = FALSE))[["elapsed"]]
  top <- res[match_rank %in% 1L | !matched]
  top[, truth := sim$ADDRESS_DETAIL_PID[input_id]]
  top[, perturbations := sim$perturbations[input_id]]
  top[, correct := matched & (address_detail_pid == truth |
                                (!is.na(principal_pid) & principal_pid == truth))]
  top[is.na(correct), correct := FALSE]

  # AUC of total_score for correct vs wrong among matched rows (Mann-Whitney).
  auc <- function(score, label) {
    r <- rank(score)
    n1 <- sum(label); n0 <- sum(!label)
    if (!n1 || !n0) return(NA_real_)
    (sum(r[label]) - n1 * (n1 + 1) / 2) / (n1 * n0)
  }
  m <- top[matched == TRUE]
  at <- function(t) m[total_score >= t, .(
    threshold = t, coverage = .N / nrow(top), precision = mean(correct))]
  summary <- data.table(
    inputs = nrow(top), seconds = round(elapsed, 1),
    matched = mean(top$matched), top1_correct = mean(top$correct),
    wrong_matches = sum(m$correct == FALSE),
    auc = round(auc(m$total_score, m$correct), 4),
    mean_score_correct = round(mean(m[correct == TRUE, total_score]), 1),
    mean_score_wrong = round(mean(m[correct == FALSE, total_score]), 1))
  print(summary)
  print(rbindlist(lapply(c(60, 70, 80, 90, 95, 100), at)))
  by_perturbation <- top[, .(perturbation = trimws(unlist(strsplit(perturbations, ","))),
    correct, matched), by = input_id][, .(n = .N, matched = round(mean(matched), 4),
    correct = round(mean(correct), 4)), by = perturbation][order(correct)]
  print(by_perturbation)
  if (nzchar(save_path)) saveRDS(list(rows = top, summary = summary, sim = sim), save_path)
  invisible(list(summary = summary, rows = top))
}

acc <- run_accuracy_benchmark()
