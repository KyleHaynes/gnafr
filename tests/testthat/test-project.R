# Review projects (#57): a dataset geocoded, reviewed and exported from its
# own DuckDB file.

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
                                 "gnafr_decision", "gnafr_reason", "gnafr_searched_for", "gnafr_note", "gnafr_flagged", "gnafr_include",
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

# ---- Groups and bulk decisions (#57, step 3) ----------------------------------

.project_group_setup <- function(env = parent.frame()) {
  lookup <- tempfile(fileext = ".duckdb")
  path <- tempfile(fileext = ".duckdb")
  .app_test_db(lookup)
  con <- gnaf_connect(lookup)
  rows <- data.frame(id = 1:6, addr = c(
    "11 TEST ROAD, BRISBANE QLD 4000",   # 1 tie: 10 or 12
    "11 test road brisbane qld 4000",    # 2 the same written address
    "TEST ROAD, BRISBANE QLD 4000",      # 3 tie of the same kind
    "10 TEST RD, BRISBANE QLD 4000",     # 4 accept
    "zzz nowhere",                       # 5 no match
    "11 TEST ROAD BRISBANE 4000"),       # 6 the same again, without QLD: another text
    stringsAsFactors = FALSE)
  project <- gnaf_project_create(path, rows, "addr", "")
  gnaf_project_geocode(project, con, min_score = 40L, cache = FALSE)
  withr::defer({
    try(gnaf_project_close(project), silent = TRUE)
    gnaf_disconnect(con, shutdown = TRUE)
    unlink(c(lookup, path, paste0(path, ".open")))
  }, envir = env)
  list(con = con, project = project)
}

test_that("rows are grouped by written address, kind of tie, and street", {
  p <- .project_group_setup()$project
  text <- gnaf_project_groups(p, "text")
  expect_identical(text$key, "11 TEST ROAD BRISBANE QLD 4000")
  expect_identical(text$rows, 2)
  tie <- gnaf_project_groups(p, "tie")
  expect_identical(nrow(tie), 1L)
  expect_identical(tie$label, "TEST ROAD, BRISBANE: house number")
  expect_identical(tie$rows, 4)        # rows 1, 2, 3 and 6
  street <- gnaf_project_groups(p, "street", todo = FALSE)
  expect_true(any(grepl("^TEST ROAD, BRISBANE", street$label)))
  # Decided rows leave the to-review count.
  gnaf_project_decide(p, 1:2, "accept", rank = 2L)
  expect_identical(nrow(gnaf_project_groups(p, "text")), 0L)
  expect_identical(gnaf_project_groups(p, "tie")$to_review, 2)
})

test_that("a decision on several rows is undone in one step", {
  p <- .project_group_setup()$project
  gnaf_project_decide(p, c(1L, 3L), "flag")
  gnaf_project_decide(p, c(1L, 2L, 6L), "accept", rank = 2L)
  expect_true(all(gnaf_project_result(p)[c(1, 2, 6)]$gnafr_decision == "chosen"))
  expect_setequal(gnaf_project_undo(p), c(1L, 2L, 6L))
  res <- gnaf_project_result(p)
  expect_true(all(res[c(1, 2, 6)]$gnafr_decision == "not_reviewed"))
  expect_true(all(res[c(1, 3)]$gnafr_flagged))
})

test_that("a bulk step copies the same address, previews first, and leaves hand decisions alone", {
  p <- .project_group_setup()$project
  expect_error(gnaf_project_bulk(p, 1, "tie"), "no decision to copy")
  gnaf_project_decide(p, 1, "accept", rank = 2L)                # 12 TEST ROAD
  chosen <- gnaf_project_result(p)[1]$gnafr_address_detail_pid
  gnaf_project_decide(p, 3, "cant_geocode", reason = "Too vague")
  pv <- gnaf_project_bulk(p, 1, "tie")
  expect_setequal(pv$gnafr_row, c(2L, 3L, 6L))
  expect_identical(pv[gnafr_row == 2]$how, "same address")
  expect_true(pv[gnafr_row == 2]$change)
  expect_false(pv[gnafr_row == 3]$change)                        # decided by hand
  expect_match(pv[gnafr_row == 3]$how, "decided by hand")
  # A preview changes nothing.
  expect_identical(gnaf_project_result(p)[2]$gnafr_decision, "not_reviewed")
  out <- gnaf_project_bulk(p, 1, "tie", apply = TRUE)
  res <- gnaf_project_result(p)
  expect_identical(res[c(2, 6)]$gnafr_address_detail_pid, rep(chosen, 2))
  expect_identical(res[3]$gnafr_decision, "cant_geocode")
  expect_identical(length(unique(gnaf_project_decisions(p, c(2, 6))$bulk_id)), 1L)
  # Again, nothing is left to change.
  expect_false(any(gnaf_project_bulk(p, 1, "tie")$change))
  # One undo takes the bulk step back.
  expect_setequal(gnaf_project_undo(p), c(2L, 6L))
  expect_true(all(gnaf_project_result(p)[c(2, 6)]$gnafr_decision == "not_reviewed"))
  # Asked to, it does change a hand decision.
  gnaf_project_bulk(p, 1, "tie", overwrite = TRUE, apply = TRUE)
  expect_identical(gnaf_project_result(p)[3]$gnafr_decision, "chosen")
})

test_that("can't geocode is copied with its reason", {
  p <- .project_group_setup()$project
  gnaf_project_decide(p, 1, "cant_geocode", reason = "Not an address")
  gnaf_project_bulk(p, 1, "text", apply = TRUE)
  res <- gnaf_project_result(p)
  expect_identical(res[2]$gnafr_decision, "cant_geocode")
  expect_identical(res[2]$gnafr_reason, "Not an address")
  expect_identical(res[6]$gnafr_decision, "not_reviewed")        # a different text
})

test_that("the rivals of a tie say what separates them", {
  p <- .project_group_setup()$project
  rec <- .app_review_record(p$con, 1L)
  t <- .project_rivals(rec$cands)
  expect_true(t$tied)
  expect_identical(t$differs, "house number")
  expect_identical(t$metres, 0)
  expect_null(.project_rivals(.app_review_record(p$con, 4L)$cands))
})

test_that("searching again keeps a new run, and accepting from it is an edit", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  # Row 3 ("zzz nowhere") found nothing. Search it again as edited text.
  found <- gnaf_project_search(p, s$con, 3, "12 TEST ROAD BRISBANE 4000", min_score = 40L, cache = FALSE)
  expect_identical(found$address_detail_pid[1], "G2")
  runs <- DBI::dbGetQuery(p$con, "SELECT run_id, pass, options FROM runs ORDER BY run_id")
  expect_identical(utils::tail(runs$pass, 1L), "search")
  expect_match(utils::tail(runs$options, 1L), "12 TEST ROAD BRISBANE 4000", fixed = TRUE)
  best <- DBI::dbGetQuery(p$con, "SELECT * FROM best WHERE gnafr_row = 3")
  expect_identical(best$run_id, utils::tail(runs$run_id, 1L))
  expect_true(best$in_queue)                      # still a row to review
  # The row's own text is never changed.
  expect_identical(DBI::dbGetQuery(p$con, "SELECT addr FROM input WHERE gnafr_row = 3")$addr, "zzz nowhere")
  gnaf_project_decide(p, 3, "accept")
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision[3], "edited")
  expect_identical(r$gnafr_searched_for[3], "12 TEST ROAD BRISBANE 4000")
  expect_identical(r$gnafr_address_detail_pid[3], "G2")

  # Nothing found: nothing changes.
  n <- nrow(DBI::dbGetQuery(p$con, "SELECT * FROM runs"))
  expect_identical(nrow(gnaf_project_search(p, s$con, 2, "still nowhere at all", cache = FALSE)), 0L)
  expect_identical(nrow(DBI::dbGetQuery(p$con, "SELECT * FROM runs")), n)

  # By ID, the same street, and going back to the first candidates.
  expect_identical(gnaf_project_search(p, s$con, 2, "G1", how = "pid", cache = FALSE)$address_detail_pid, "G1")
  # Another record of 10 TEST ROAD, under another suburb name, is shown once.
  DBI::dbAppendTable(s$con, "gnaf_addresses", data.frame(
    address_detail_pid = "G1A", address_label = "10 TEST ROAD, CITY QLD 4000", number_first = 10L,
    street_name = "TEST", street_type = "ROAD", locality_name = "CITY", state = "QLD", postcode = 4000L,
    longitude = 153, latitude = -27, source = "gnaf", alias_type = "LOCALITY:SYN", principal_pid = "G1"))
  near <- gnaf_project_search(p, s$con, 2, how = "street")    # the row's own text: 11 TEST ROAD
  expect_setequal(near$address_detail_pid, c("G1", "G2"))
  expect_identical(near$match_level[1], "STREET")
  # Written under the other name, that record is the one shown.
  expect_setequal(gnaf_project_search(p, s$con, 2, "11 TEST ROAD CITY 4000", how = "street")$address_detail_pid,
                  c("G1A", "G2"))
  expect_identical(gnaf_project_search(p, s$con, 2, "10 TEST ROAD QLD", how = "suburbs")$address_detail_pid, "G1")
  # Row 2 was not decided, so the export keeps the geocoding's best match,
  # not the search's first result.
  expect_identical(gnaf_project_result(p)$gnafr_decision[2], "not_reviewed")
  expect_identical(gnaf_project_result(p)$gnafr_address_detail_pid[2], "G1")
  row_runs <- .project_row_runs(p$con, 2)
  expect_identical(row_runs$pass[1:2], c("search", "search"))
  .project_use_run(p, 2, min(row_runs$run_id))
  expect_identical(DBI::dbGetQuery(p$con, "SELECT run_id FROM best WHERE gnafr_row = 2")$run_id, min(row_runs$run_id))
  expect_error(.project_use_run(p, 2, 999L), "no candidates from run 999")
  expect_error(gnaf_project_search(p, s$con, 99, "x"), "one gnafr_row")
})

test_that("a point placed by hand is exported with its label and no G-NAF match", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  expect_error(gnaf_project_decide(p, 3, "manual"), "longitude and latitude")
  expect_error(gnaf_project_decide(p, 3, "manual", point = c(-27, 200)), "longitude and latitude")
  gnaf_project_decide(p, 3, "manual", point = c(153.01, -27.02), label = "Shed behind the hall")
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision[3], "manual")
  expect_equal(c(r$gnafr_longitude[3], r$gnafr_latitude[3]), c(153.01, -27.02))
  expect_identical(r$gnafr_address_label[3], "Shed behind the hall")
  expect_true(is.na(r$gnafr_address_detail_pid[3]))
  expect_true(is.na(r$gnafr_action[3]))
  gnaf_project_undo(p)
  expect_identical(gnaf_project_result(p)$gnafr_decision[3], "not_reviewed")
})

test_that("geocoding again re-runs the rows nobody decided and keeps decisions", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  gnaf_project_decide(p, 2, "accept", rank = 2)
  gnaf_project_decide(p, 4, "flag")                        # a flag is not a decision on the match
  seen <- character()
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE, again = TRUE,
                       progress = function(done, total, pass) seen <<- c(seen, sprintf("%s %d/%d", pass, done, total)))
  expect_identical(seen, c("best 4/4", "candidates 2/2"))  # all but row 2; then 3 and 4 still need a look
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_decision[2], "chosen")
  expect_identical(r$gnafr_address_detail_pid[2], "G2")
  expect_identical(r$gnafr_flagged[4], TRUE)
  pr <- gnaf_project_progress(p)
  expect_equal(pr$queue, 3)
})

test_that("the queue keeps a row's own text after a search", {
  s <- .project_test_setup()
  p <- s$project
  gnaf_project_geocode(p, s$con, min_score = 40L, cache = FALSE)
  gnaf_project_search(p, s$con, 3, "12 TEST ROAD BRISBANE 4000", min_score = 40L, cache = FALSE)
  expect_identical(DBI::dbGetQuery(p$con, "SELECT input_raw FROM best WHERE gnafr_row = 3")$input_raw, "zzz nowhere")
})
