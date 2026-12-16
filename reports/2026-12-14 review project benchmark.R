# Review projects (#57): what a project costs over plain matching, and how
# quickly the Review tab moves between records.
#
# 1. Pass 1 against plain gnaf_match(): the same inputs, max_results = 1,
#    cache off, same lookup and threads. A warm-up, then three alternating
#    runs of each; medians reported.
# 2. Pass 2 (candidates for rows that need a review) is timed from the runs
#    table, with how many rows it covered.
# 3. Moving between records: the queries the Review tab runs for one record,
#    the queue page and the next row, on the geocoded project, 200 times each.
#
# Run with: Rscript "reports/2026-12-14 review project benchmark.R" <lookup.duckdb> <inputs.rds> [n]
# The lookup is opened read-only, so nothing in it changes.

args <- commandArgs(TRUE)
lookup <- args[1]
inputs <- readRDS(args[2])
n <- if (length(args) >= 3) as.integer(args[3]) else 20000L
pkgload::load_all(".", quiet = TRUE)
options(gnafr.verbose = FALSE)

set.seed(20261214)
addresses <- if (is.character(inputs)) sample(inputs, n) else sample(inputs[[1]], n)
rows <- data.frame(client = sprintf("C%06d", seq_len(n)), address = addresses)
con <- gnaf_connect(lookup, read_only = TRUE)
dir <- tempfile("bench57-")
dir.create(dir)

plain <- function() system.time(gnaf_match(rows$address, con, max_results = 1L, cache = FALSE, verbose = FALSE))[["elapsed"]]
project_pass1 <- function(i) {
  p <- gnaf_project_create(file.path(dir, sprintf("p%d.duckdb", i)), rows, "address", "")
  on.exit(gnaf_project_close(p))
  system.time(gnaf_project_geocode(p, con, candidates = 1L, cache = FALSE))[["elapsed"]]
}

invisible(plain())          # warm-up
invisible(project_pass1(0))
times <- data.frame(run = 1:3, plain = NA_real_, project = NA_real_)
for (i in 1:3) {
  times$plain[i] <- plain()
  times$project[i] <- project_pass1(i)
}
print(times)
cat(sprintf("Pass 1, %s inputs: plain median %.1f s, project median %.1f s (%+.1f%%)\n",
            format(n, big.mark = ","), median(times$plain), median(times$project),
            100 * (median(times$project) / median(times$plain) - 1)))

# Pass 2 on the last project, then the Review tab's queries.
p <- gnaf_project_open(file.path(dir, "p3.duckdb"))
gnaf_project_geocode(p, con, candidates = 5L, cache = FALSE)
runs <- DBI::dbGetQuery(p$con, "SELECT pass, rows_total, seconds FROM runs ORDER BY run_id")
print(runs)
pr <- gnaf_project_progress(p)
cat(sprintf("Queue: %s of %s rows (%.1f%%)\n", pr$queue, pr$rows, 100 * pr$queue / pr$rows))

ms <- function(f, k = 200L) {
  t <- vapply(seq_len(k), function(i) { s <- proc.time()[["elapsed"]]; f(i); proc.time()[["elapsed"]] - s }, 0)
  sprintf("median %.1f ms, 95th %.1f ms", 1000 * stats::median(t), 1000 * stats::quantile(t, .95))
}
queue_rows <- DBI::dbGetQuery(p$con, "SELECT gnafr_row FROM best WHERE in_queue")$gnafr_row
pick <- sample(queue_rows, 200, replace = TRUE)
where <- .app_review_where("todo")
cat("Open a record:   ", ms(function(i) .app_review_record(p$con, pick[i])), "\n")
cat("Queue page:      ", ms(function(i) .app_review_queue(p$con, where, 1L)), "\n")
cat("Next to review:  ", ms(function(i) .app_review_step(p$con, where, pick[i], TRUE, TRUE)), "\n")
cat("Decide + progress:", ms(function(i) { gnaf_project_decide(p, pick[i], "flag"); gnaf_project_progress(p) }, 100L), "\n")
gnaf_project_close(p)
gnaf_disconnect(con)
cat("Project file size:", round(file.size(file.path(dir, "p3.duckdb")) / 1e6, 1), "MB\n")
unlink(dir, recursive = TRUE)
