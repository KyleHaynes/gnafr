library(data.table); options(width = 200)
inputs <- fread("C:/temp/claude_pli/bench19/inputs_700k.csv")[, input_id := .I]
quick <- c("exact_label", "exact_index", "exact_components", "deterministic", "address_detail_pid")
rows <- list(); routes <- list(); pert <- list()
for (tag in c("old", "dev")) {
  res <- readRDS(sprintf("C:/temp/claude_pli/bench19/res_%s.rds", tag))
  for (r in res) {
    t <- inputs[seq_len(r$n), .(input_id, truth_pid, truth_label, perturbations)][r$top, on = "input_id"]
    pp <- if ("principal_pid" %in% names(t)) t$principal_pid else NA_character_
    t[, right := matched %in% TRUE & ((address_detail_pid == truth_pid) %in% TRUE |
                                      (pp == truth_pid) %in% TRUE | (address_label == truth_label) %in% TRUE)]
    t[, route := fifelse(match_basis %in% quick, "quick", fifelse(matched %in% TRUE, "scored", "none"))]
    rows[[length(rows) + 1]] <- data.table(version = tag, n = r$n, seconds = round(r$seconds, 1),
      per_second = round(r$n / r$seconds), matched = round(100 * mean(t$matched %in% TRUE), 2),
      right = round(100 * mean(t$right), 2),
      accepted = if ("action" %in% names(t)) round(100 * mean(t$action %in% "accept"), 2) else NA_real_,
      accepted_wrong = if ("action" %in% names(t)) sum(t$action %in% "accept" & !t$right) else NA_integer_)
    if (r$n == 100000L) {
      routes[[tag]] <- t[, .(share = round(100 * .N / nrow(t), 1), right = round(100 * mean(right), 2)), by = route][, version := tag]
      pert[[tag]] <- t[, .(n = .N, right = round(100 * mean(right), 2)), by = perturbations][, version := tag]
    }
  }
}
s <- rbindlist(rows); print(s)
print(rbindlist(routes))
p <- dcast(rbindlist(pert), perturbations ~ version, value.var = c("n", "right"))
p[, gain := right_dev - right_old]
print(p[n_dev >= 300][order(gain)][, .(perturbations, n = n_dev, old = right_old, dev = right_dev, gain)])
saveRDS(list(summary = s, routes = rbindlist(routes), perturbations = p), "C:/temp/claude_pli/bench19/analysis.rds")
