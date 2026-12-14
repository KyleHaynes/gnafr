# Never read or write the real remembered columns while testing.
options(gnafr.app_import_file = file.path(tempdir(), "gnafr-test-import-columns.rds"),
        gnafr.app_options_file = file.path(tempdir(), "gnafr-test-app-options.rds"))

test_that("RDS files are read as tables, and other objects are refused", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(data.frame(id = 1:2, where = c("10 TEST ROAD BRISBANE", "1 A ST"), when = as.Date("2026-01-01") + 0:1,
                     kind = factor(c("a", "b"))), path)
  x <- .app_read_table(path)
  expect_s3_class(x, "data.table")
  expect_identical(x$kind, c("a", "b"))
  expect_s3_class(x$when, "Date")
  # An upload keeps its own name only in `name`; the temporary path has none.
  plain <- tempfile()
  file.copy(path, plain)
  on.exit(unlink(plain), add = TRUE)
  expect_identical(nrow(.app_read_table(plain, "mine.RDS")), 2L)
  saveRDS(letters, path)
  expect_error(.app_read_table(path), "holds a character vector, not a table")
  expect_error(.app_read_table(tempfile()), "Choose a CSV or RDS file first")
  odd <- .app_plain_table(data.frame(a = I(list(1:2, "x")), check.names = FALSE))
  expect_identical(odd$a, c("1, 2", "x"))
})

test_that("the address and ID columns are guessed from names and values", {
  expect_identical(.app_guess_columns(data.table::data.table(Address = "x", b = 1))$address, "Address")
  x <- data.table::data.table(
    id = as.character(1:30), notes = rep("call first", 30),
    `Full Addr` = rep("10 SMITH ST, KEPERRA QLD 4054", 30),
    gnaf = rep("GAQLD155009319", 30))
  expect_identical(.app_guess_columns(x), list(address = "Full Addr", pid = "gnaf"))
  # No name hint: the column whose values look like addresses.
  y <- data.table::data.table(a = rep("hello", 30), b = rep("3/77 BROADWATER RD, MT GRAVATT 4122", 30))
  expect_identical(.app_guess_columns(y)$address, "b")
  expect_identical(.app_guess_columns(data.table::data.table(a = 1:3))$address, "")
})

test_that("column choices are remembered for files with the same columns", {
  file <- tempfile(fileext = ".rds")
  on.exit(unlink(file), add = TRUE)
  expect_null(.app_recall_columns(c("a", "b"), file))
  .app_remember_columns(c("B", "a"), "a", "", file)
  expect_identical(.app_recall_columns(c("a", "b"), file), list(address = "a", pid = ""))
  # A remembered column that is no longer there is not used.
  .app_remember_columns(c("a", "c"), "c", "", file)
  expect_null(.app_recall_columns(c("a", "d"), file))
})

test_that("a batch reads the chosen columns of a CSV or RDS file", {
  path <- tempfile(fileext = ".rds")
  on.exit(unlink(path), add = TRUE)
  saveRDS(data.frame(n = 1:3, where = c("10 TEST ROAD BRISBANE", "12 TEST RD BRISBANE", " "),
                     id = c(NA, NA, "G1")), path)
  rows <- .app_batch_input("csv", NULL, NULL, path, address_col = "where", pid_col = "id")
  expect_identical(rows$address, c("10 TEST ROAD BRISBANE", "12 TEST RD BRISBANE", NA))
  expect_identical(rows$pid, c(NA, NA, "G1"))
  expect_identical(attr(rows, "columns"), list(address = "where", pid = "id"))
  expect_identical(names(attr(rows, "data")), c("n", "where", "id"))
  expect_error(.app_batch_input("csv", NULL, NULL, path, address_col = "nope", pid_col = ""),
               "no column called \"nope\"")
  expect_error(.app_batch_input("csv", NULL, NULL, path, address_col = "", pid_col = ""),
               "No column of addresses was found")
})

test_that("Batch previews a file, uses the picked column and joins the matches to the rows", {
  path <- tempfile(fileext = ".duckdb")
  csv <- tempfile(fileext = ".csv")
  on.exit(unlink(c(path, csv)), add = TRUE)
  .app_test_db(path)
  data.table::fwrite(data.table::data.table(
    ref = c("r1", "r2", "r3"), `Street address` = c("12 TEST RD, BRISBANE QLD 4000", "zzz nowhere", "10 TEST RD, BRISBANE QLD 4000"),
    gnafr_note = "kept"), csv)
  joined <- rds <- code <- NULL
  shiny::testServer(gnaf_app(db_path = path, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(batch_mode = "csv", batch_file = list(datapath = csv, name = "mine.csv"))
    preview <- paste(as.character(output$batch_file_preview$html), collapse = "")
    expect_match(preview, "3 rows and 3 columns read")
    expect_match(preview, "Street address (address)", fixed = TRUE)
    session$setInputs(batch_address_col = "Street address", batch_pid_col = "", run_match = 1L)
    session$flushReact()
    expect_equal(output$batch_status, "Finished matching 3 inputs.")
    joined <<- data.table::fread(output$download_joined)
    session$setInputs(joined_format = "rds", joined_cols = c("address_detail_pid", "action", "latitude"))
    rds <<- readRDS(output$download_joined)
    code <<- script$text()
  })
  expect_identical(joined$ref, c("r1", "r2", "r3"))
  expect_identical(names(joined)[1:3], c("ref", "Street address", "gnafr_note"))
  expect_identical(joined$gnafr_address_detail_pid, c("G2", "", "G1"))
  expect_identical(joined$gnafr_action[2], "unmatched")
  expect_true(all(c("gnafr_address_label", "gnafr_latitude", "gnafr_confidence", "gnafr_match_status") %in% names(joined)))
  expect_identical(names(rds), c("ref", "Street address", "gnafr_note", "gnafr_address_detail_pid", "gnafr_action",
                                 "gnafr_latitude"))
  expect_identical(.app_recall_columns(c("ref", "Street address", "gnafr_note"))$address, "Street address")

  # The R script reads the same column and builds the same joined table.
  code <- sub("\"mine.csv\"", .app_r_value(gsub("\\\\", "/", csv)), code, fixed = TRUE)
  expect_match(code, "as.character(batch_1_input[[\"Street address\"]])", fixed = TRUE)
  expect_match(code, "batch_1_joined <- cbind(batch_1_input, batch_1_best[, .(gnafr_address_detail_pid = address_detail_pid",
               fixed = TRUE)
  dir <- tempfile()
  dir.create(dir)
  old <- setwd(dir)
  on.exit(setwd(old), add = TRUE)
  env <- new.env()
  utils::capture.output(eval(parse(text = code), envir = env))
  expect_identical(env$batch_1_joined$ref, rds$ref)
  expect_identical(env$batch_1_joined$gnafr_action, rds$gnafr_action)
  expect_identical(env$batch_1_joined$gnafr_address_detail_pid, rds$gnafr_address_detail_pid)
})
