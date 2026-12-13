# Real work or testing in the app (issue #47).
options(gnafr.app_options_file = file.path(tempdir(), "gnafr-test-app-options.rds"))

test_that("testing mode turns off the cache and carries the lookup switches", {
  opts <- list(cache = TRUE, max_results = 1L)
  expect_identical(.app_mode_options(opts, "work"), opts)
  expect_identical(.app_mode_options(opts, "ask"), opts)
  test <- .app_mode_options(opts, "test")
  expect_false(test$cache)
  expect_true(.app_testing(test))
  expect_length(attr(test, "gnafr_options"), 0L)
  off <- .app_mode_options(opts, "test", exact_index = FALSE, det_keys = FALSE)
  expect_identical(attr(off, "gnafr_options"), list(gnafr.exact_index = FALSE, gnafr.det_keys = FALSE))
  # The switches never reach gnaf_match() as arguments.
  expect_identical(names(c(list(addresses = "x"), off)), c("addresses", "cache", "max_results"))
  # They are set around the call and put back after it.
  old <- options(gnafr.exact_index = TRUE)
  on.exit(options(old), add = TRUE)
  expect_false(.app_with_lookups(off, getOption("gnafr.exact_index")))
  expect_true(getOption("gnafr.exact_index"))
  expect_match(.app_r_lookups(off), "options(gnafr.exact_index = FALSE, gnafr.det_keys = FALSE)", fixed = TRUE)
  expect_length(.app_r_lookups(opts), 0L)
  # The checks before an accept cannot be switched off in testing.
  options(gnafr.accept_checks = FALSE)
  on.exit(options(gnafr.accept_checks = NULL), add = TRUE)
  expect_true(attr(.app_mode_options(opts, "test"), "gnafr_options")$gnafr.accept_checks)
})

.app_mode_db <- function(path) {
  con <- gnaf_connect(path)
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = c("G1", "G2"), address_label = c("10 TEST ROAD, BRISBANE QLD 4000", "12 TEST ROAD, BRISBANE QLD 4000"),
    number_first = c(10L, 12L), street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  gnaf_disconnect(con)
}

.app_mode_cache_rows <- function(path) {
  con <- gnaf_connect(path, read_only = TRUE)
  on.exit(gnaf_disconnect(con))
  DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_match_cache")$n
}

.app_mode_settings <- function(session) {
  session$setInputs(opt_background = FALSE, max_results = 1L, min_score = 60L, w_postcode = 12,
    w_suburb = 12, w_street_name = 16, w_street_type = 10, w_number = 30, w_flat = 20, normalize = TRUE,
    fallback_threshold = 90L, cache_threshold = 95L, locality_fallback = TRUE, street_number_fallback = TRUE,
    include_custom = TRUE, include_aliases = TRUE, scoring = "ladder", cache = TRUE)
}

.app_mode_session <- function(path, mode, exact = TRUE) {
  code <- NULL
  shiny::testServer(gnaf_app(db_path = path, mode = mode, run = FALSE), {
    .app_mode_settings(session)
    if (!exact) session$setInputs(test_exact_index = FALSE)
    session$setInputs(inspect_address = "10 TEST RD, BRISBANE QLD 4000", inspect = 1L)
    session$setInputs(batch_mode = "paste", addresses = "10 Test Road Brisbane QLD 4000\n12 TEST RD, BRISBANE QLD 4000",
                      run_match = 1L)
    session$flushReact()
    expect_equal(output$batch_status, "Finished matching 2 inputs.")
    code <<- script$text()
  })
  code
}

test_that("a testing session leaves the match cache unchanged; real work fills it", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  .app_mode_db(path)
  code <- .app_mode_session(path, "test", exact = FALSE)
  expect_identical(.app_mode_cache_rows(path), 0)
  # The R script re-runs the test the same way outside the app.
  expect_match(code, "options(gnafr.exact_index = FALSE)", fixed = TRUE)
  expect_match(code, "cache = FALSE", fixed = TRUE)
  .app_mode_session(path, "work")
  expect_gt(.app_mode_cache_rows(path), 0)
})

test_that("the Database page removes only the answers this session remembered", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  .app_mode_db(path)
  con <- gnaf_connect(path)
  gnaf_match("12 TEST ROAD, BRISBANE QLD 4000", con, verbose = FALSE)
  # An answer from an earlier session, an hour ago.
  DBI::dbExecute(con, "UPDATE gnaf_match_cache SET cached_at = cached_at - INTERVAL 1 HOUR")
  gnaf_disconnect(con)
  shiny::testServer(gnaf_app(db_path = path, mode = "work", run = FALSE), {
    expect_match(output$cache_session$html, "Nothing has been added")
    .app_mode_settings(session)
    session$setInputs(batch_mode = "paste",
                      addresses = "10 TEST RD, BRISBANE QLD 4000", run_match = 1L)
    session$flushReact()
    session$setInputs(nav = "database")
    expect_match(output$cache_session$html, "1 answer was added")
    session$setInputs(cache_session_rollback = 1L)
    expect_match(output$cache_session$html, "Nothing has been added")
  })
  expect_identical(.app_mode_cache_rows(path), 1)
})

test_that("the app asks at the start, and testing shows in the header and the summary", {
  shiny::testServer(gnaf_app(run = FALSE), {
    expect_identical(app_mode(), "ask")
    expect_null(output$mode_pill)
    session$setInputs(mode_test = 1L)
    expect_identical(app_mode(), "test")
    expect_match(output$mode_pill$html, "Testing")
    session$setInputs(w_postcode = 12, w_suburb = 12, w_street_name = 16, w_street_type = 10,
                      w_number = 30, w_flat = 20)
    expect_false(safe_options()$cache)
    expect_match(as.character(.app_settings_summary(safe_options())), "Testing mode")
    session$setInputs(app_mode = "work")
    expect_identical(app_mode(), "work")
  })
  expect_error(gnaf_app(mode = "sometimes", run = FALSE))
  # Testing choices are not among the inputs saved as defaults.
  expect_false(any(c("app_mode", "test_exact_index", "test_det_keys") %in% names(.app_input_kinds())))
})
