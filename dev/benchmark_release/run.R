# One version at batch sizes 1k, 20k, 100k and 700k, cache off.
args <- commandArgs(TRUE); lib <- args[1]; tag <- args[2]
library(gnafr, lib.loc = lib)
library(data.table)
inputs <- fread("C:/temp/claude_pli/bench19/inputs_700k.csv")
con <- gnaf_connect("C:/temp/claude_pli/gnaf_only.duckdb", read_only = TRUE)
invisible(gnaf_match(inputs$address[1:50], con, cache = FALSE, verbose = FALSE))  # warm up
res <- list()
for (n in c(1000L, 20000L, 100000L)) {
  gc()
  t0 <- proc.time()[["elapsed"]]
  r <- gnaf_match(inputs$address[seq_len(n)], con, cache = FALSE, verbose = FALSE)
  secs <- proc.time()[["elapsed"]] - t0
  top <- r[order(input_id, match_rank)][!duplicated(input_id)]
  keep <- intersect(c("input_id", "matched", "address_detail_pid", "principal_pid", "address_label",
                      "match_basis", "action", "confidence", "total_score"), names(top))
  res[[as.character(n)]] <- list(n = n, seconds = secs, top = top[, ..keep])
  cat(sprintf("%s n=%d %.1f s\n", tag, n, secs))
  saveRDS(res, sprintf("C:/temp/claude_pli/bench19/res_%s.rds", tag))
}
gnaf_disconnect(con)
