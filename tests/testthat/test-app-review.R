# The Review tab (#57): a project opened, geocoded, reviewed and exported in
# the app.
options(gnafr.app_import_file = file.path(tempdir(), "gnafr-test-import-columns.rds"),
        gnafr.app_options_file = file.path(tempdir(), "gnafr-test-app-options.rds"),
        gnafr.app_projects_file = file.path(tempdir(), "gnafr-test-projects.rds"))

test_that("the queue filter reads the page's controls", {
  expect_identical(.app_review_where(), "s.in_queue AND s.outcome IS NULL")
  expect_identical(.app_review_where("all"), "TRUE")
  w <- .app_review_where("queue", c("review", "unmatched"), "Test Rd")
  expect_match(w, "(s.matched AND s.action IN ('review')) OR NOT s.matched", fixed = TRUE)
  expect_match(w, "contains(lower(coalesce(s.input_raw, '')), 'test rd')", fixed = TRUE)
  expect_match(.app_review_where("flagged", search = "it's"), "'it''s'", fixed = TRUE)
})

test_that("map links carry the point's coordinates and nothing else", {
  html <- as.character(.app_map_links(-27.4705, 153.0260))
  expect_match(html, "map_action=pano&amp;viewpoint=-27.470500,153.026000", fixed = TRUE)
  expect_match(html, "openstreetmap.org/?mlat=-27.470500&amp;mlon=153.026000", fixed = TRUE)
  expect_match(html, "noopener noreferrer", fixed = TRUE)
  expect_null(.app_map_links(NA_real_, 153))
  expect_match(.app_suggest_project_path(NULL, "clients.csv"), "clients-review\\.duckdb$")
})

test_that("a whole job runs in the app: create, geocode, review, undo, export and reopen", {
  lookup <- tempfile(fileext = ".duckdb")
  csv <- tempfile(fileext = ".csv")
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(c(lookup, csv, path, paste0(path, ".open"), getOption("gnafr.app_projects_file"))), add = TRUE)
  .app_test_db(lookup)
  data.table::fwrite(.project_test_rows(), csv)
  exported <- code <- NULL
  shiny::testServer(gnaf_app(db_path = lookup, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(review_file = list(datapath = csv, name = "clients.csv"), review_new_path = path)
    expect_match(paste(as.character(output$review_file_preview$html), collapse = ""), "addr (address)", fixed = TRUE)
    session$setInputs(review_create = 1L)
    expect_false(is.null(review$project()))
    expect_equal(review$progress()$geocoded, 0)
    expect_identical(.project_meta(review$project(), "source_file"), "clients.csv")

    session$setInputs(review_candidates = 5L, review_geocode = 1L)
    session$flushReact()   # starts once the browser has seen "busy"
    session$flushReact()
    expect_equal(review$progress()$geocoded, 5)
    expect_equal(review$progress()$queue, 3)
    expect_identical(review$current(), 2L)          # the first row to review
    expect_identical(review$queue()$data$gnafr_row, c(2L, 3L, 4L))
    expect_match(output$review_record$html, "Candidates (2)", fixed = TRUE)

    # Choose the second candidate with its key, accept, and move on.
    session$setInputs(review_key = list(key = "pick", rank = 2, nonce = 1))
    expect_identical(review$pick(), 2L)
    session$setInputs(review_note = "the shop", review_accept = 1L)
    expect_identical(review$current(), 3L)
    session$setInputs(review_reason = "Not an address", review_key = list(key = "cant", nonce = 2))
    expect_identical(review$current(), 4L)
    expect_equal(review$progress()$reviewed, 2)
    session$setInputs(review_key = list(key = "undo", nonce = 3))
    expect_identical(review$current(), 3L)
    expect_equal(review$progress()$reviewed, 1)
    session$setInputs(review_flag = 1L)
    expect_true(review$rec()$state$flagged)
    session$setInputs(review_show = "flagged")
    expect_identical(review$queue()$data$gnafr_row, 3L)
    session$setInputs(review_show = "todo", review_search = "TEST ROAD")
    session$elapse(500)
    expect_identical(review$queue()$data$gnafr_row, 4L)
    session$setInputs(review_search = "")
    session$elapse(500)
    session$setInputs(review_go = "2")
    expect_identical(review$pick(), 2L)   # opens on the candidate chosen

    session$setInputs(review_format = "rds", review_cols = c("address_detail_pid", "action"))
    exported <<- readRDS(output$review_export)
    code <<- script$text()
    session$setInputs(review_close = 1L)
    expect_null(review$project())

    # Reopening puts the reviewer back on the row they were on.
    session$setInputs(review_path = path, review_open_btn = 1L)
    expect_identical(review$current(), 2L)
    expect_identical(.app_recent_projects()$path, normalizePath(path, winslash = "/"))
  })
  expect_identical(exported$gnafr_decision, c("automatic", "chosen", "not_reviewed", "not_reviewed", "automatic"))
  expect_identical(exported$gnafr_address_detail_pid[2], "G2")
  expect_identical(exported$gnafr_note[2], "the shop")
  expect_true(exported$gnafr_flagged[3])
  expect_match(code, "project <- gnaf_project_create(", fixed = TRUE)
  expect_match(code, "gnaf_project_geocode\\(\\s*project,\\s*con,\\s*candidates = 5L")
  expect_match(code, "gnaf_project_export(", fixed = TRUE)
})

test_that("a project geocodes in a background R process and reports progress", {
  lookup <- tempfile(fileext = ".duckdb")
  path <- tempfile(fileext = ".duckdb")
  progress <- tempfile()
  on.exit(unlink(c(lookup, path, paste0(path, ".open"), progress)), add = TRUE)
  .app_test_db(lookup)
  gnaf_project_close(gnaf_project_create(path, .project_test_rows()))
  worker <- .app_start_project_worker(path, lookup, TRUE, list(min_score = 40L, cache = FALSE), 5L, 2L, progress)
  on.exit(if (worker$is_alive()) worker$kill(), add = TRUE)
  worker$wait(120000)
  expect_true(worker$get_result())
  expect_identical(readLines(progress), "candidates 3 3")
  p <- gnaf_project_open(path)
  on.exit(gnaf_project_close(p), add = TRUE)
  pr <- gnaf_project_progress(p)
  expect_equal(c(pr$geocoded, pr$queue, pr$to_fetch), c(5, 3, 0))
  expect_identical(DBI::dbGetQuery(p$con, "SELECT rows_total FROM runs ORDER BY run_id")$rows_total, c(5L, 3L))
})
