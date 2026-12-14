# Review projects (#57): a dataset geocoded, reviewed and exported from its
# own DuckDB file.

.project_test_rows <- function() data.frame(
  id = 1:5,
  addr = c("10 TEST RD, BRISBANE QLD 4000",     # 1 accept: no review needed
           "11 TEST ROAD, BRISBANE QLD 4000",   # 2 review: 10 and 12 tie on the street
           "zzz nowhere",                       # 3 no match
           "TEST ROAD, BRISBANE QLD 4000",      # 4 review: no number
           "12 TEST ROAD, BRISBANE QLD 4000"),  # 5 accept
  stringsAsFactors = FALSE)

.project_test_setup <- function(env = parent.frame()) {
  lookup <- tempfile(fileext = ".duckdb")
  path <- tempfile(fileext = ".duckdb")
  .app_test_db(lookup)
  con <- gnaf_connect(lookup)
  project <- gnaf_project_create(path, .project_test_rows())
  withr::defer({
    try(gnaf_project_close(project), silent = TRUE)
    gnaf_disconnect(con, shutdown = TRUE)
    unlink(c(lookup, path, paste0(path, ".open")))
  }, envir = env)
  list(con = con, project = project, path = path)
}

test_that("a project keeps the rows as given and guesses the address column", {
  s <- .project_test_setup()
  p <- s$project
  expect_identical(.project_meta(p, "address_col"), "addr")
  expect_identical(.project_meta(p, "pid_col"), "")
  input <- DBI::dbReadTable(p$con, "input")
  expect_identical(input$addr, .project_test_rows()$addr)
  expect_identical(input$gnafr_row, 1:5)
  expect_error(gnaf_project_create(s$path, .project_test_rows()), "already exists")
  expect_error(gnaf_project_create(tempfile(fileext = ".duckdb"), data.frame(gnafr_row = 1, a = "x"), "a"),
               "already has a column called gnafr_row")
  expect_error(gnaf_project_create(tempfile(fileext = ".duckdb"), .project_test_rows(), "nope", ""),
               "no column called \"nope\"")
})

test_that("geocoding finds the best match for all, then candidates for the queue only", {
  s <- .project_test_setup()
  p <- s$project
  seen <- character()
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE,
                       progress = function(done, total, pass) seen <<- c(seen, sprintf("%s %d/%d", pass, done, total)))
  expect_identical(seen, c("best 5/5", "candidates 3/3"))
  best <- data.table::as.data.table(DBI::dbGetQuery(p$con, "SELECT * FROM best ORDER BY gnafr_row"))
  expect_identical(best$in_queue, c(FALSE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(best$n_candidates, c(1L, 2L, 0L, 2L, 1L))
  runs <- DBI::dbGetQuery(p$con, "SELECT * FROM runs ORDER BY run_id")
  expect_identical(runs$pass, c("best", "candidates"))
  expect_identical(runs$max_results, c(1L, 5L))
  expect_identical(runs$status, c("done", "done"))
  expect_match(runs$options[1], "\"min_score\":40")
  pr <- gnaf_project_progress(p)
  expect_equal(unlist(pr[c("rows", "geocoded", "queue", "reviewed", "to_geocode", "to_fetch")]),
               c(rows = 5, geocoded = 5, queue = 3, reviewed = 0, to_geocode = 0, to_fetch = 0))
  # Nothing is left to do, so a second call matches nothing.
  n_runs <- nrow(runs)
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  expect_equal(DBI::dbGetQuery(p$con, "SELECT count(*) AS n FROM runs")$n, n_runs)
})

test_that("an interrupted run carries on where it stopped", {
  s <- .project_test_setup()
  p <- s$project
  stop_after_two <- function(done, total, pass) if (done >= 2L) stop("power cut")
  expect_error(gnaf_project_geocode(p, s$con, chunk = 2L, min_score = 40L, cache = FALSE, progress = stop_after_two),
               "power cut")
  expect_identical(DBI::dbGetQuery(p$con, "SELECT status FROM runs")$status, "failed")
  expect_equal(gnaf_project_progress(p)$geocoded, 2)
  gnaf_project_geocode(p, s$con, chunk = 2L, min_score = 40L, cache = FALSE)
  runs <- DBI::dbGetQuery(p$con, "SELECT pass, rows_total, status FROM runs ORDER BY run_id")
  expect_identical(runs$rows_total, c(5L, 3L, 3L))   # the second run did only the three left
  expect_equal(gnaf_project_progress(p)$geocoded, 5)
  expect_equal(DBI::dbGetQuery(p$con, "SELECT count(DISTINCT gnafr_row) AS n FROM candidates WHERE run_id <= 2")$n, 5)
})

test_that("decisions are logged, the latest counts, and undo goes back one step at a time", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  gnaf_project_decide(p, 2, "accept", rank = 2, note = "the shop", who = "kyle")
  gnaf_project_decide(p, 3, "cant_geocode", reason = "not an address", who = "kyle")
  gnaf_project_decide(p, 4, "flag", who = "kyle")
  gnaf_project_decide(p, 4, "accept", who = "kyle")
  gnaf_project_decide(p, 5, "exclude", who = "kyle")
  expect_error(gnaf_project_decide(p, 3, "accept"), "Row 3 has no candidate 1")
  expect_error(gnaf_project_decide(p, 99, "flag"), "No such row: 99")
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision, c("automatic", "chosen", "cant_geocode", "accepted", "automatic"))
  expect_identical(r$gnafr_address_detail_pid, c("G1", "G2", NA, "G1", "G2"))
  expect_identical(r$gnafr_note[2], "the shop")
  expect_identical(r$gnafr_reason[3], "not an address")
  expect_identical(r$gnafr_flagged, c(FALSE, FALSE, FALSE, TRUE, FALSE))   # the accept kept the flag
  expect_identical(r$gnafr_include, c(TRUE, TRUE, TRUE, TRUE, FALSE))
  expect_identical(r$gnafr_decided_by[2], "kyle")
  expect_identical(gnaf_project_result(p, excluded = FALSE)$gnafr_row, 1:4)
  expect_equal(gnaf_project_progress(p)$reviewed, 3)

  # Undo takes back the latest decision first, whichever row it was on.
  expect_identical(gnaf_project_undo(p), 5L)
  expect_identical(gnaf_project_undo(p), 4L)   # back to flagged, not accepted
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision[4:5], c("not_reviewed", "automatic"))
  expect_identical(r$gnafr_flagged[4], TRUE)
  expect_identical(r$gnafr_include[5], TRUE)
  gnaf_project_decide(p, 2, "clear")
  expect_identical(gnaf_project_result(p)$gnafr_decision[2], "not_reviewed")
  expect_identical(gnaf_project_result(p)$gnafr_note[2], "the shop")   # clearing keeps the note
  expect_identical(gnaf_project_undo(p), 2L)   # the clear
  expect_identical(gnaf_project_result(p)$gnafr_decision[2], "chosen")
  for (i in 1:3) gnaf_project_undo(p)   # flag on 4, cant_geocode on 3, accept on 2
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision, c("automatic", "not_reviewed", "not_reviewed", "not_reviewed", "automatic"))
  expect_identical(r$gnafr_flagged, rep(FALSE, 5))
  expect_identical(gnaf_project_undo(p), integer())   # nothing left
  log <- gnaf_project_decisions(p)
  expect_identical(sum(log$step == "undo"), 6L)
  expect_identical(nrow(gnaf_project_decisions(p, 4)), 4L)
})

test_that("projects export in each format, and reopen where they were", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  gnaf_project_decide(p, 2, "accept", rank = 2)
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  files <- gnaf_project_export(p, file.path(dir, "out.csv"), log = TRUE, cols = c("address_detail_pid", "action"))
  expect_identical(basename(files), c("out.csv", "out-decisions.csv"))
  csv <- data.table::fread(files[1])
  expect_identical(names(csv), c("id", "addr", "gnafr_row", "gnafr_address_detail_pid", "gnafr_action",
                                 "gnafr_decision", "gnafr_reason", "gnafr_note", "gnafr_flagged", "gnafr_include",
                                 "gnafr_decided_by", "gnafr_decided_at"))
  expect_identical(csv$gnafr_action[3], "unmatched")
  rds <- readRDS(gnaf_project_export(p, file.path(dir, "out.rds")))
  expect_identical(rds$gnafr_address_detail_pid[2], "G2")
  gnaf_project_export(p, file.path(dir, "out.parquet"))
  expect_true(file.exists(file.path(dir, "out.parquet")))
  expect_error(gnaf_project_export(p, file.path(dir, "out.xlsx")), "must be csv, rds or parquet")

  gnaf_project_close(p)
  expect_false(file.exists(paste0(s$path, ".open")))
  again <- gnaf_project_open(s$path)
  expect_identical(gnaf_project_result(again)$gnafr_decision[2], "chosen")
  gnaf_project_close(again)
  ro <- gnaf_project_open(s$path, read_only = TRUE)
  expect_error(gnaf_project_decide(ro, 2, "flag"), "read-only")
  expect_identical(gnaf_project_progress(ro)$reviewed, 1)
  gnaf_project_close(ro)
  expect_error(gnaf_project_open(tempfile()), "There is no project")
  other <- tempfile(fileext = ".duckdb")
  on.exit(unlink(other), add = TRUE)
  .app_test_db(other)
  expect_error(gnaf_project_open(other), "is not a gnafr review project")
})

test_that("a run still marked as running when the project opens is marked stopped", {
  s <- .project_test_setup()
  p <- s$project
  DBI::dbExecute(p$con, "INSERT INTO runs (run_id, pass, status) VALUES (1, 'best', 'running')")
  gnaf_project_close(p)
  p2 <- gnaf_project_open(s$path)
  on.exit(gnaf_project_close(p2), add = TRUE)
  expect_identical(DBI::dbGetQuery(p2$con, "SELECT status FROM runs")$status, "stopped")
})
