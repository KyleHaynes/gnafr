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
  worker <- .app_start_worker(path, rows, list(normalize = TRUE, verbose = FALSE), parts, 2L, read_only = TRUE)
  on.exit(if (worker$is_alive()) worker$kill(), add = TRUE)
  worker$wait(60000)
  expect_equal(worker$get_result(), 0L)
  con <- gnaf_connect(path)
  on.exit(gnaf_disconnect(con), add = TRUE, after = FALSE)
  expect_equal(.app_page(con, parts, "matches", 2L, 2L)$data$input_id, 3L)
  expect_equal(.app_page(con, parts, "parsed", 1L, 2L)$pages, 2L)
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
