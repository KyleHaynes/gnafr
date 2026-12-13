# Perturb pieces a..b of the 700k sample, each with its own seed.
args <- as.integer(commandArgs(TRUE))
library(gnafr, lib.loc = "C:/temp/claude_pli/lib_dev"); library(data.table)
x <- readRDS("C:/temp/claude_pli/bench19/sample_700k.rds")
for (k in args[1]:args[2]) {
  xs <- x[piece == k]
  p <- address_perturb_sample(xs, nrow(xs), seed = 20261213L + k)
  fwrite(p[, .(address = simulated_address, truth_pid = address_detail_pid,
               truth_label = address_label, perturbations, piece = k)],
         sprintf("C:/temp/claude_pli/bench19/piece_%02d.csv", k))
}
