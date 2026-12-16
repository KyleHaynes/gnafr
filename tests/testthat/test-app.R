# Never read or write the real saved options while testing.
options(gnafr.app_options_file = file.path(tempdir(), "gnafr-test-app-options.rds"))

test_that("app connections react to reconnects and release owned connections", {
  path <- tempfile(fileext = ".duckdb")
  con <- gnaf_connect(path)
  gnaf_init(con)
  gnaf_disconnect(con)
  on.exit(unlink(path), add = TRUE)
  app <- gnaf_app(run = FALSE)
  owned <- NULL
  shiny::testServer(app, {
    expect_null(current_con())
    session$setInputs(db_path = path)
    session$setInputs(connect = 1L)
    expect_true(connection_info()$connected)
    expect_true(DBI::dbIsValid(current_con()))
    owned <<- current_con()
  })
  expect_false(DBI::dbIsValid(owned))
})

test_that("gnaf_app(db_path = ) opens the database as a session starts", {
  path <- tempfile(fileext = ".duckdb")
  con <- gnaf_connect(path)
  gnaf_init(con)
  gnaf_disconnect(con)
  on.exit(unlink(path), add = TRUE)
  opened <- FALSE
  testthat::local_mocked_bindings(gnaf_status = function(con) {
    opened <<- DBI::dbIsValid(con)
    NULL
  })
  # Not testServer(): it lets the server read reactive values that a running
  # app refuses to (#62).
  server <- gnaf_app(db_path = path, mode = "work", run = FALSE)$serverFuncSource()
  session <- shiny::MockShinySession$new()
  on.exit(session$close(), add = TRUE)
  shiny::withReactiveDomain(session, server(session$input, session$output, session))
  expect_true(opened)
})

test_that("app sessions leave caller-owned connections open", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  app <- gnaf_app(con = con, run = FALSE)
  for (i in 1:2) {
    shiny::testServer(app, {
      expect_true(DBI::dbIsValid(current_con()))
    })
    expect_true(DBI::dbIsValid(con))
  }
})

test_that("the app uses match settings for inspection, paging and CSV export", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  label <- "10 TEST ROAD, BRISBANE QLD 4000"
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = "G1", address_label = label, number_first = 10L,
    street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  shiny::testServer(gnaf_app(con = con, run = FALSE), {
    session$setInputs(max_results = 3L, min_score = 40L, w_postcode = 12, w_suburb = 12,
      w_street_name = 16, w_street_type = 10, w_number = 30, w_flat = 20, normalize = TRUE,
      fallback_threshold = 90L, cache_threshold = 95L, locality_fallback = TRUE,
      street_number_fallback = TRUE, include_custom = TRUE, include_aliases = TRUE,
      scoring = "ladder", sources = TRUE)
    expect_setequal(c(names(match_options()), "con", "addresses", "address_detail_pid"),
                    names(formals(gnaf_match)))
    session$setInputs(alias_types = c("__core__", "street_only"), geographies = c("area1", "area2"))
    expect_identical(match_options()$alias_types, c(NA_character_, "street_only"))
    expect_identical(match_options()$geographies, c("area1", "area2"))
    session$setInputs(alias_types = character(), geographies = character())
    session$setInputs(add_kind = "source", add_mode = "one", source_name = "council",
      source_pid = "001", number_first = "10", street_name = "Test", street_type = "ROAD",
      locality_name = "Brisbane", state = "QLD", postcode = "4000",
      longitude = "153.001", latitude = "-27", add_rows = 1L)
    expect_match(output$sources_table, "council")
    session$setInputs(inspect_address = label, inspect = 1L)
    expect_match(output$winner_reason, "Rank 1 scored 100")
    expect_match(as.character(output$inspect_map), "council")
    session$setInputs(address_detail_pid = paste(rep("G1", 15), collapse = "\n"), run_match = 1L)
    session$flushReact()  # the batch starts once the browser has seen "busy"
    expect_equal(output$batch_status, "Finished matching 15 inputs.")
    expect_equal(batch$matches()$data$input_id, 1:12)
    session$setInputs(matches_page = 2, parsed_page = 2, compare_page = 2)
    expect_equal(batch$matches()$data$input_id, 13:15)
    expect_equal(batch$parsed()$data$input_id, 13:15)
    expect_equal(batch$compare()$data$input_id, 13:15)
    session$setInputs(matches_page = 1, matches_sort = "input_id", matches_descending = TRUE)
    expect_equal(batch$matches()$data$input_id, 15:4)
    session$setInputs(matches_field = "input_id", matches_search = "14")
    expect_equal(batch$matches()$data$input_id, 14L)
    expect_true(nzchar(as.character(output$results_table)))
    expect_equal(data.table::fread(output$download_results)$input_id, 1:15)
    session$setInputs(matches_search = "", matches_descending = FALSE, matches_action = "review")
    expect_equal(nrow(batch$matches()$data), 0L)
    session$setInputs(matches_action = character())
    expect_equal(batch$matches()$data$input_id, 1:12)
    expect_match(paste(as.character(output$batch_summary), collapse = ""), "15")
    session$setInputs(remove_source = "council", remove = 1L, cancel_remove = 1L)
    expect_equal(DBI::dbGetQuery(con, "SELECT source FROM address_sources")$source, "council")
    session$setInputs(remove = 2L)
    session$setInputs(confirm_remove = 1L)
    expect_equal(nrow(DBI::dbReadTable(con, "address_sources")), 0L)
  })
})

test_that("a background file job retains global row IDs and releases the lookup", {
  path <- tempfile(fileext = ".duckdb")
  parts <- tempfile()
  dir.create(parts)
  on.exit(unlink(c(path, parts), recursive = TRUE))
  con <- gnaf_connect(path)
  gnaf_init(con)
  gnaf_disconnect(con)
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(csv), add = TRUE)
  writeLines(c("address_detail_pid", "001", "002", "003"), csv)
  rows <- .app_batch_input("csv", NULL, NULL, csv)
  expect_identical(rows$pid, c("001", "002", "003"))
  worker <- .app_start_worker(path, rows, list(normalize = TRUE, verbose = FALSE), parts, read_only = TRUE)
  on.exit(if (worker$is_alive()) worker$kill(), add = TRUE)
  worker$wait(60000)
  expect_equal(worker$get_result(), 0L)
  expect_length(list.files(parts, "^matches-.*\\.parquet$"), 1L)
  expect_length(list.files(parts, "^parsed-.*\\.parquet$"), 1L)
  expect_identical(list.files(parts, "^done-"), "done-000000003")
  con <- gnaf_connect(path)
  on.exit(gnaf_disconnect(con), add = TRUE, after = FALSE)
  expect_equal(.app_page(con, parts, "matches", 2L, 2L)$data$input_id, 3L)
  expect_equal(.app_page(con, parts, "parsed", 1L, 2L)$pages, 2L)

  # In pieces, each piece leaves a mark for the progress bar and IDs run on.
  # (Opened as con is: one process cannot open a file two ways.)
  pieces <- tempfile()
  dir.create(pieces)
  on.exit(unlink(pieces, recursive = TRUE), add = TRUE)
  expect_equal(.app_batch_worker(path, rows, list(normalize = TRUE, verbose = FALSE), pieces,
                                 chunk = 2L), 0L)
  expect_length(list.files(pieces, "^matches-.*\\.parquet$"), 2L)
  expect_identical(list.files(pieces, "^done-"), c("done-000000002", "done-000000003"))
  expect_equal(.app_page(con, pieces, "matches", 2L, 2L)$data$input_id, 3L)

  # The piece size reaches the background process, and changes no answer.
  sized <- tempfile()
  dir.create(sized)
  on.exit(unlink(sized, recursive = TRUE), add = TRUE)
  gnaf_disconnect(con)
  worker2 <- .app_start_worker(path, rows, list(normalize = TRUE, verbose = FALSE), sized,
                               read_only = TRUE, chunk = 1L)
  on.exit(if (worker2$is_alive()) worker2$kill(), add = TRUE)
  worker2$wait(60000)
  expect_equal(worker2$get_result(), 0L)
  expect_length(list.files(sized, "^matches-.*\\.parquet$"), 3L)
  con <- gnaf_connect(path)
  all_rows <- function(d) .app_page(con, d, "matches", 1L, 10L)$data[, .(input_id, address_detail_pid, match_status)]
  expect_equal(all_rows(sized), all_rows(parts))
})

test_that("background running and piece size are set on the Settings page", {
  settings <- as.character(.app_settings_ui())
  options_panel <- as.character(htmltools::as.tags(.app_options_ui()))
  for (id in c("opt_background", "opt_chunk_size")) {
    expect_match(settings, id, fixed = TRUE)
    expect_false(grepl(id, options_panel, fixed = TRUE))
  }
  expect_identical(.app_prefs(list())$chunk_size, 100000L)
  expect_identical(.app_prefs(list(opt_chunk_size = 5))$chunk_size, 1000L)
  expect_identical(.app_prefs(list(opt_chunk_size = NA))$chunk_size, 100000L)
  expect_identical(.app_prefs(list(opt_chunk_size = 25000))$chunk_size, 25000L)
  expect_identical(.app_input_kinds()[["opt_chunk_size"]], "numeric")
  expect_match(as.character(.app_chunk_hint(1e5)), "1 piece", fixed = TRUE)
  expect_match(as.character(.app_chunk_hint(10000)), "10 pieces", fixed = TRUE)
})

test_that("a borrowed connection matches more than 64 inputs in one call", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = "G1", address_label = "10 TEST ROAD, BRISBANE QLD 4000",
    number_first = 10L, street_name = "TEST", street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L, source = "gnaf"))
  calls <- integer()
  match <- gnaf_match
  testthat::local_mocked_bindings(gnaf_match = function(addresses, ...) {
    calls <<- c(calls, length(addresses))
    match(addresses, ...)
  })
  shiny::testServer(gnaf_app(con = con, run = FALSE), {
    session$setInputs(w_postcode = 12, w_suburb = 12, w_street_name = 16,
      w_street_type = 10, w_number = 30, w_flat = 20, scoring = "ladder")
    session$setInputs(address_detail_pid = paste(rep("G1", 130L), collapse = "\n"),
      matches_size = 200L, run_match = 1L)
    expect_match(output$batch_status, "busy until they are done")
    session$flushReact()
    expect_identical(output$batch_status, "Finished matching 130 inputs.")
    expect_identical(batch$matches()$data$input_id, seq_len(130L))
    expect_true(all(batch$matches()$data$matched))
    directory <- batch$completed()$directory
    expect_length(list.files(directory, "^matches-.*\\.parquet$"), 1L)
    expect_length(list.files(directory, "^parsed-.*\\.parquet$"), 1L)
    expect_length(list.files(directory, "^done-"), 0L)
    # A batch on this process cannot be stopped part way, so no Cancel.
    expect_null(output$batch_cancel)
  })
  expect_identical(calls, 130L)
  expect_true(DBI::dbIsValid(con))
})

test_that("the confidence breakdown adds up to the confidence it explains", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = c("G1", "G2"), address_label = c("10 TEST ROAD, BRISBANE QLD 4000", "12 TEST ROAD, BRISBANE QLD 4000"),
    number_first = c(10L, 12L), street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  res <- as.data.frame(gnaf_match(c("10 TEST ROAD BRISBANE", "10 TEST ROAD, BRISBANE QLD 4000", "11 TEST ROAD BRISBANE QLD 4000"),
                                  con, max_results = 3L, min_score = 0, verbose = FALSE, cache = FALSE))
  res <- res[res$matched, , drop = FALSE]
  expect_gt(nrow(res), 2L)
  for (i in seq_len(nrow(res))) {
    steps <- .app_confidence_steps(res[i, , drop = FALSE])
    expect_true(steps$matches, info = res$address_label[i])
    expect_equal(steps$confidence, res$confidence[i])
  }
  # Each candidate's notes and part table render.
  expect_true(nzchar(as.character(.app_parts_table(res[1, , drop = FALSE], show_candidate = TRUE))))
  expect_true(length(.app_verdict_notes(res[1, , drop = FALSE])) > 0L)
})

test_that("the R code box writes only the options that differ from the defaults", {
  opts <- .app_match_options(.app_defaults())
  code <- .app_r_code(opts, "1 Test St")
  expect_match(code, 'gnaf_match("1 Test St", con)', fixed = TRUE)
  opts$min_score <- 40
  opts$max_results <- 5L
  code <- .app_r_code(opts, "1 Test St", db_path = "C:/x.duckdb")
  expect_match(code, "min_score = 40", fixed = TRUE)
  expect_match(code, "max_results = 5L", fixed = TRUE)
  expect_match(code, 'gnaf_connect("C:/x.duckdb")', fixed = TRUE)
})

test_that("every label the matcher returns has a plain explanation", {
  g <- .APP_GLOSSARY
  expect_true(all(c("accept", "accept_with_changes", "review") %in% names(g$action)))
  expect_true(all(c("SUBADDRESS", "ADDRESS", "RANGE", "PRIMARY", "UNIT_MISMATCH", "STREET", "LOCALITY") %in%
                  names(g$match_level)))
  for (kind in names(g)) for (value in names(g[[kind]])) {
    term <- g[[kind]][[value]]
    expect_true(nzchar(term$label) && nzchar(term$short), info = paste(kind, value))
  }
  expect_true(all(names(.APP_CODE_MEANING) %in% names(.APP_CODE_TONE)))
  # Help anchors match what the badges link to.
  help <- as.character(.app_glossary_ui())
  expect_match(help, paste0('id="', .app_anchor("action", "review"), '"'), fixed = TRUE)
  expect_match(as.character(.app_term_badge("action", "review")), paste0("#", .app_anchor("action", "review")), fixed = TRUE)
})


test_that("the R script repeats what was done in the app", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  .app_test_db(path)
  code <- NULL
  app_rows <- NULL
  view_rows <- NULL
  shiny::testServer(gnaf_app(db_path = path, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(inspect_address = "10 TEST ROAD BRISBANE", inspect = 1L)
    session$setInputs(batch_mode = "paste", addresses = "10 TEST ROAD BRISBANE\n12 TEST RD, BRISBANE QLD 4000\nzzz nowhere",
                      run_match = 1L)
    session$flushReact()
    expect_equal(output$batch_status, "Finished matching 3 inputs.")
    app_rows <<- data.table::fread(output$download_results)
    session$setInputs(matches_action = "accept")
    view_rows <<- data.table::fread(output$download_view)
    session$setInputs(script_note = "Checking the test road", script_add_note = 1L)
    code <<- script$text()
    titles <- vapply(script$steps(), `[[`, "", "title")
    expect_identical(titles[1:3], c("Open the lookup", "Single search: 10 TEST ROAD BRISBANE", "Batch of 3 addresses"))
    # Removing a step takes it out of the script.
    session$setInputs(script_remove = as.character(script$steps()[[length(titles)]]$id))
    expect_length(script$steps(), length(titles) - 1L)
  })
  expect_match(code, .app_r_value(gsub("\\\\", "/", path)), fixed = TRUE)
  expect_match(code, "search_1 <- gnaf_match\\(\\s*\"10 TEST ROAD BRISBANE\",\\s*con,\\s*max_results = 5L")
  expect_match(code, "batch_1 <- gnaf_match(", fixed = TRUE)
  expect_match(code, "min_score = 40", fixed = TRUE)
  expect_match(code, "batch_1_view <- batch_1[(matched & action %in% \"accept\")]", fixed = TRUE)
  expect_match(code, "# Checking the test road", fixed = TRUE)

  # Run the script on its own: it gives the same rows the app downloaded.
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  env <- new.env()
  utils::capture.output(eval(parse(text = code), envir = env))
  expect_equal(env$batch_1$input_id, app_rows$input_id)
  expect_equal(.app_na(env$batch_1$address_detail_pid, ""), .app_na(app_rows$address_detail_pid, ""))
  expect_equal(env$batch_1$confidence, app_rows$confidence)
  expect_equal(env$batch_1_view$input_id, view_rows$input_id)
  expect_true(length(list.files(dir, "^gnafr-.*\\.csv$")) >= 2L)
})

test_that("the R script writes each kind of step", {
  expect_identical(.app_script_connect("C:/a.duckdb"), 'con <- gnaf_connect("C:/a.duckdb")')
  expect_match(.app_script_connect("C:/a.duckdb", TRUE, again = TRUE),
               'gnaf_disconnect(con)\ncon <- gnaf_connect("C:/a.duckdb", read_only = TRUE)', fixed = TRUE)
  expect_match(.app_script_connect(NULL), "put its database file here", fixed = TRUE)
  opts <- .app_match_options(.app_defaults())
  rows <- data.table::data.table(address = c("1 A St", NA), pid = c(NA, "G1"))
  code <- .app_script_batch("batch_1", list(mode = "paste", rows = rows), opts, extras = FALSE)
  expect_match(code, 'address_detail_pid = c(NA_character_, "G1")', fixed = TRUE)
  csv <- .app_script_batch("batch_2", list(mode = "csv", rows = rows, upload = "mine.csv"), opts)
  expect_match(csv, "Uploaded to the app as mine.csv", fixed = TRUE)
  expect_match(csv, "batch_2_checks <- gnaf_match_diagnostics(batch_2)", fixed = TRUE)
  expect_identical(.app_script_download("batch_1", "top", "x.csv"),
                   'fwrite(batch_1[match_rank %in% 1L | is.na(match_rank) | !matched], "x.csv")')
  expect_match(.app_script_download("batch_1", "review", "x.csv", ladder = FALSE), "& !matched]", fixed = TRUE)
  text <- .app_script_text(list(list(title = "T", page = "P", time = Sys.time(), code = "1 + 1", kind = "step")))
  expect_match(text, "library(gnafr)", fixed = TRUE)
  expect_match(text, "# ---- 1. T (P,", fixed = TRUE)
  expect_false(grepl("# ----", .app_script_text(list(list(title = "T", page = "P", time = Sys.time(), code = "1"))
                                                , comments = FALSE), fixed = TRUE))
})

test_that("options change the tables and can be saved and put back", {
  file <- getOption("gnafr.app_options_file")
  unlink(file)
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  shiny::testServer(gnaf_app(con = con, run = FALSE), {
    session$setInputs(opt_font = 15, opt_batch_cols = c("input_id", "address_label"), min_score = 70L,
                      opt_record = FALSE)
    expect_equal(prefs()$font, 15)
    session$setInputs(inspect_address = "1 NOWHERE ST", inspect = 1L)
    expect_length(script$steps(), 1L)  # only the connection: recording is off
    session$setInputs(options_save = 1L)
    expect_true(file.exists(file))
    saved <- readRDS(file)$values
    expect_equal(saved$opt_font, 15)
    expect_equal(saved$min_score, 70L)
    expect_match(paste(as.character(output$options_saved), collapse = ""), "Saved")
  })
  table <- .app_results_table(.gnaf_empty_app_results(), NULL, list(batch_cols = c("input_id", "address_label")))
  ids <- setdiff(vapply(table$x$tag$attribs$columns, `[[`, "", "id"), ".details")
  expect_identical(ids[1:3], c("inspect", "input_id", "address_label"))
  expect_false("confidence" %in% ids)
  unlink(file)
})

test_that("the results table sends plain values and builds row details on request", {
  terms <- jsonlite::fromJSON(.app_client_terms(), simplifyVector = FALSE)
  expect_identical(terms$terms$action$review$label, .APP_GLOSSARY$action$review$label)
  expect_identical(terms$codeMeaning$Y, unname(.APP_CODE_MEANING["Y"]))
  expect_equal(terms$ladder$accept, .LADDER$accept)

  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = "G1", address_label = "10 TEST ROAD, BRISBANE QLD 4000", number_first = 10L,
    street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  res <- .gnaf_prepare_app_results(gnaf_match(c("10 TEST ROAD BRISBANE", "zzz"), con, verbose = FALSE, cache = FALSE))
  json <- as.character(htmlwidgets:::toJSON(.app_results_table(res, NULL, list(), run = "run-1")$x))
  # Cells are drawn in the browser: no badge markup is sent with the rows.
  expect_false(grepl("g-badge", json, fixed = TRUE))
  expect_match(json, "gnafrCells.badge", fixed = TRUE)
  expect_match(json, "gnafrCells.details('run-1'", fixed = TRUE)
  html <- as.character(.app_row_details(as.data.frame(res)[1, , drop = FALSE]))
  expect_match(html, "g-details", fixed = TRUE)
})

test_that("Batch tables show the raw input as a column, and it can be moved or dropped", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con))
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = "G1", address_label = "10 TEST ROAD, BRISBANE QLD 4000", number_first = 10L,
    street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  res <- .gnaf_prepare_app_results(gnaf_match(c("10 Test Rd Brisbane", "zzz"), con, verbose = FALSE, cache = FALSE))
  shown <- function(table) {
    cols <- table$x$tag$attribs$columns
    vapply(Filter(function(k) !isFALSE(k$show), cols), `[[`, "", "id")
  }
  address_cell <- function(table) {
    cols <- table$x$tag$attribs$columns
    as.character(Filter(function(k) k$id == "address_label", cols)[[1L]]$cell)
  }

  table <- .app_results_table(res, NULL, list())
  ids <- shown(table)
  expect_identical(ids[match("match_rank", ids) + 1:2], c("input_raw", "address_label"))
  expect_match(address_cell(table), "address(cell, false)", fixed = TRUE)

  # Dropped under Options: the input goes back beneath the match, and can
  # still be added from More columns.
  without <- list(batch_cols = c("input_id", "address_label"))
  table <- .app_results_table(res, NULL, without)
  expect_false("input_raw" %in% shown(table))
  expect_match(address_cell(table), "address(cell, true)", fixed = TRUE)
  table <- .app_results_table(res, "input_raw", without)
  expect_true("input_raw" %in% shown(table))
  expect_match(address_cell(table), "address(cell, false)", fixed = TRUE)

  diff <- function(pair, extra) shown(.app_diff_table(res, list(diff_pair = pair, diff_extra_cols = extra)))
  ids <- diff("std_match", c("input_raw", "confidence"))
  expect_identical(ids[match("input_raw", ids) + 0:3], c("input_raw", "confidence", "left", "right"))
  expect_false("input_raw" %in% diff("raw_match", "input_raw"))   # already the left side

  choices <- .gnaf_diff_extra_choices(names(res), c("confidence", "input_raw"))
  expect_identical(choices[1:2], c(Confidence = "confidence", "Raw input" = "input_raw"))
})
