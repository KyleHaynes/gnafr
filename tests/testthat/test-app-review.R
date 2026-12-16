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

test_that("problem filters, groups, a bulk step, the map of what is left and saved filters work in the app", {
  lookup <- tempfile(fileext = ".duckdb")
  csv <- tempfile(fileext = ".csv")
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(c(lookup, csv, path, paste0(path, ".open"), getOption("gnafr.app_projects_file"))), add = TRUE)
  .app_test_db(lookup)
  data.table::fwrite(.project_test_rows(), csv)
  shiny::testServer(gnaf_app(db_path = lookup, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(review_file = list(datapath = csv, name = "clients.csv"), review_new_path = path)
    session$setInputs(review_create = 1L)
    session$setInputs(review_candidates = 5L, review_geocode = 1L)
    session$flushReact()
    session$flushReact()
    # Rows 2 and 4 tie between 10 and 12 TEST ROAD; row 3 matches nothing.
    expect_equal(review$quick()$tied, 2)
    expect_equal(review$quick()$unmatched, 1)
    session$setInputs(review_status = "tied")
    expect_identical(review$queue()$data$gnafr_row, c(2L, 4L))
    expect_match(output$review_record$html, "Tied: 2 addresses score", fixed = TRUE)
    expect_match(output$review_record$html, "house number", fixed = TRUE)
    session$setInputs(review_status = character(), review_sort = "confidence")
    expect_identical(review$queue()$data$gnafr_row[1], 3L)      # no match first
    session$setInputs(review_sort = "row")

    # Group by kind of tie, open the group, decide one and apply it to the other.
    session$setInputs(review_group_by = "tie")
    expect_identical(review$groups()$label, "TEST ROAD, BRISBANE: house number")
    expect_match(output$review_queue$html, "TEST ROAD, BRISBANE: house number", fixed = TRUE)
    session$setInputs(review_group_pick = list(key = review$groups()$key, nonce = 1))
    expect_identical(review$queue()$data$gnafr_row, c(2L, 4L))
    expect_identical(review$current(), 2L)
    session$setInputs(review_key = list(key = "pick", rank = 2, nonce = 1), review_advance = FALSE, review_accept = 1L)
    session$setInputs(review_bulk = 1L, review_bulk_by = "tie", review_bulk_overwrite = FALSE)
    expect_identical(review$bulk_preview()$gnafr_row, 4L)
    expect_true(review$bulk_preview()$change)
    session$setInputs(review_bulk_ok = 1L)
    res <- gnaf_project_result(review$project())
    expect_identical(res$gnafr_decision[c(2, 4)], c("chosen", "chosen"))
    expect_identical(res$gnafr_address_detail_pid[2], res$gnafr_address_detail_pid[4])
    expect_match(script$text(), "gnaf_project_bulk(project, 2, by = \"tie\", apply = TRUE)", fixed = TRUE)
    session$setInputs(review_undo = 1L)
    expect_identical(gnaf_project_result(review$project())$gnafr_decision[4], "not_reviewed")

    # Every row the filter shows, on the map.
    session$setInputs(review_group_by = "", review_show = "all", review_map_mode = "all")
    expect_identical(review$all_points()$gnafr_row, c(1L, 2L, 4L, 5L))

    # A saved filter is kept in the project and comes back with it.
    session$setInputs(review_show = "todo", review_status = "tied", review_save_filter = 1L)
    session$setInputs(review_filter_name = "Ties", review_filter_name_ok = 1L)
    expect_identical(names(review$saved_filters()), "Ties")
    expect_identical(review$saved_filters()$Ties$status, "tied")
    saved <- .app_review_saved_read(.project_meta(review$project(), "review_saved"))
    expect_identical(saved$Ties$status, "tied")
    expect_identical(.app_review_filter_read(.project_meta(review$project(), "review_filter"))$status, "tied")
  })
})

test_that("filters survive a trip through the project file", {
  f <- .app_review_filter(list(show = "queue", status = "tied", levels = c("STREET", "nope"), conf = c(90, 20),
                               suburbs = c("BRISBANE"), sort = "ties", group_by = "tie", group = "k"))
  back <- .app_review_filter_read(.app_review_filter_json(f))
  expect_identical(back, f)
  expect_identical(f$levels, "STREET")
  expect_identical(f$conf, c(20, 90))
  expect_identical(.app_review_filter(list(show = "bad"))$show, "todo")
  w <- .app_review_where("todo", status = "tied", levels = "STREET", conf = c(50, 90), suburbs = "BRISBANE")
  expect_match(w, "s.status IN ('tied')", fixed = TRUE)
  expect_match(w, "s.match_level IN ('STREET')", fixed = TRUE)
  expect_match(w, "BETWEEN 50 AND 90", fixed = TRUE)
  expect_match(w, "s.locality_name IN ('BRISBANE')", fixed = TRUE)
  expect_false(grepl("BETWEEN", .app_review_where("todo", conf = c(0, 100))))
})

test_that("a custom address is filled in from the text of a row placed by hand", {
  p <- .app_review_custom_parts("Unit 3 / 5 George Street, Brisbane QLD 4000")
  expect_identical(unlist(p), c(flat_type = "UNIT", flat_number = "3", number_first = "5", street_name = "GEORGE",
                                street_type = "STREET", locality_name = "BRISBANE", state = "QLD", postcode = "4000"))
  expect_identical(names(p), names(.APP_REVIEW_CUSTOM_PARTS))
  expect_true(all(unlist(.app_review_custom_parts(NA)) == ""))
  expect_true(all(unlist(.app_review_custom_parts("")) == ""))
})

test_that("searching again, placing by hand and geocoding again work in the app", {
  lookup <- tempfile(fileext = ".duckdb")
  csv <- tempfile(fileext = ".csv")
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(c(lookup, csv, path, paste0(path, ".open"), getOption("gnafr.app_projects_file"))), add = TRUE)
  .app_test_db(lookup)
  data.table::fwrite(.project_test_rows(), csv)
  code <- NULL
  shiny::testServer(gnaf_app(db_path = lookup, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(review_file = list(datapath = csv, name = "clients.csv"), review_new_path = path)
    session$setInputs(review_create = 1L)
    session$setInputs(review_candidates = 5L, review_geocode = 1L)
    session$flushReact()
    session$flushReact()

    # Row 3 found nothing: the search box is open, with the row's text.
    session$setInputs(review_go = "3")
    html <- output$review_record$html
    expect_match(html, "Search again or place it by hand", fixed = TRUE)
    expect_match(html, "zzz nowhere", fixed = TRUE)
    session$setInputs(review_search_text = "12 TEST ROAD BRISBANE 4000", review_search_how = "text", review_search_go = 1L)
    expect_identical(review$rec()$cands$address_detail_pid[1], "G2")
    expect_identical(review$rec()$runs$pass, c("search", "candidates", "best"))
    expect_match(output$review_record$html, "Candidates from", fixed = TRUE)
    session$setInputs(review_advance = FALSE, review_accept = 1L)
    expect_identical(review$rec()$state$outcome, "edited")
    expect_match(output$review_record$html, "Edited and accepted", fixed = TRUE)
    # Back to the geocoding's candidates (none), and the search's again.
    runs <- review$rec()$runs
    session$setInputs(review_run = as.character(min(runs$run_id)))
    expect_false(any(review$rec()$cands$matched %in% TRUE))
    session$setInputs(review_run = as.character(max(runs$run_id)))
    expect_identical(review$rec()$cands$address_detail_pid[1], "G2")

    # Row 4: place it by hand.
    session$setInputs(review_go = "4", review_manual = 1L)
    session$setInputs(review_map_click = list(lng = 153.001, lat = -27.002))
    session$setInputs(review_manual_label = "Back shed", review_manual_ok = 1L)
    expect_identical(review$rec()$state$outcome, "manual")
    expect_equal(c(review$rec()$state$longitude, review$rec()$state$latitude), c(153.001, -27.002))
    expect_match(output$review_record$html, "Placed by hand", fixed = TRUE)
    # A click on the map when not placing does nothing.
    session$setInputs(review_map_click = list(lng = 150, lat = -30))
    expect_equal(review$rec()$state$longitude, 153.001)
    # Add it to the lookup as a custom address, once its parts are filled in.
    expect_match(output$review_record$html, "Add as a custom address", fixed = TRUE)
    n_custom <- function() as.numeric(DBI::dbGetQuery(current_con(), "SELECT count(*) AS n FROM custom_addresses")$n)
    session$setInputs(review_add_custom = 1L)
    session$setInputs(review_cust_flat_type = "", review_cust_flat_number = "", review_cust_number_first = "",
                      review_cust_street_name = "test", review_cust_street_type = "ROAD", review_cust_locality_name = "BRISBANE",
                      review_cust_state = "QLD", review_cust_postcode = "4000", review_cust_ok = 1L)
    expect_equal(n_custom(), 0)                       # no street number: nothing added
    session$setInputs(review_cust_number_first = "97", review_cust_ok = 2L)
    cust <- DBI::dbGetQuery(current_con(), "SELECT * FROM custom_addresses")
    expect_equal(nrow(cust), 1L)
    expect_identical(cust$street_name, "TEST")
    expect_identical(cust$address_label, "97 TEST ROAD, BRISBANE QLD 4000")
    expect_equal(c(cust$longitude, cust$latitude), c(153.001, -27.002))
    m <- gnaf_match("97 TEST ROAD BRISBANE QLD 4000", current_con(), cache = FALSE)
    expect_identical(m$address_detail_pid[1L], cust$address_detail_pid)

    # Geocode again: only row 2 has no decision.
    session$setInputs(review_geocode_again = 1L)
    session$setInputs(review_geocode_again_ok = 1L)
    session$flushReact()
    session$flushReact()
    runs <- DBI::dbGetQuery(review$project()$con, "SELECT pass, rows_total FROM runs ORDER BY run_id")
    expect_identical(utils::tail(runs$pass, 2L), c("best", "candidates"))
    expect_identical(utils::tail(runs$rows_total, 2L), c(3L, 1L))   # rows 1, 2 and 5; then row 2
    expect_identical(review$rec()$state$outcome, "manual")
    code <<- script$text()
  })
  expect_match(code, "gnaf_project_search(", fixed = TRUE)
  expect_match(code, "\"manual\"", fixed = TRUE)
  expect_match(code, "again = TRUE", fixed = TRUE)
  expect_match(code, "gnaf_add\\(\\s*con,\\s*data.table\\(")
})
