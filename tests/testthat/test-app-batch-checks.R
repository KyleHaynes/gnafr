test_that("a CSV whose address column holds no addresses is stopped with the reason", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  # As written by a script that saved the list of changes, not the addresses.
  writeLines(c("address", rep(c("\"state_postcode_swap, remove_commas\"",
                                "\"street_type_abbrev, case_noise\""), 30)), path)
  err <- tryCatch(gnafr:::.app_batch_input("csv", NULL, NULL, path), error = conditionMessage)
  expect_match(err, "The address column does not hold addresses: only 0 of the first 60 values")
  expect_match(err, "For example: \"state_postcode_swap, remove_commas\"")
  # The file is read as written, so there is nothing about quoting to report.
  expect_no_match(err, "quote marks")
})

test_that("a better column is pointed out", {
  csv <- data.table::data.table(
    address = rep("case_noise", 30),
    simulated_address = rep("10 SMITH ST, KEPERRA QLD 4054", 30))
  err <- tryCatch(gnafr:::.app_check_batch_addresses(csv$address, csv), error = conditionMessage)
  expect_match(err, "The column \"simulated_address\" looks like addresses")
})

test_that("real addresses, short lists and ID-only batches pass the check", {
  path <- tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  data.table::fwrite(data.table::data.table(
    address = rep(c("10 SMITH STREET, KEPERRA QLD 4054", "LOT 3 RIDGE ROAD, KILCOY QLD"), 15)), path)
  rows <- gnafr:::.app_batch_input("csv", NULL, NULL, path)
  expect_equal(nrow(rows), 30L)
  expect_length(attr(rows, "notes"), 0L)
  # fread alone splits these at the comma; each address must stay whole.
  expect_identical(rows$address[1:2], c("10 SMITH STREET, KEPERRA QLD 4054",
                                        "LOT 3 RIDGE ROAD, KILCOY QLD"))
  # A few words without numbers, as pasted for a suburb search.
  expect_silent(gnafr:::.app_check_batch_addresses(c("KEPERRA QLD", "RED HILL")))
  expect_equal(nrow(gnafr:::.app_batch_input("paste", "", paste0("GAQLD", 1:30, collapse = "\n"))), 30L)
})

test_that("a batch where nothing matched says what the parser could not find", {
  reader <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(reader), add = TRUE)
  dir <- tempfile("run-")
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  parsed <- address_parse(rep(c("case_noise, suburb_typo", "street_typo"), 10))
  duckdb::duckdb_register(reader, "p", as.data.frame(parsed))
  DBI::dbExecute(reader, sprintf("COPY p TO '%s' (FORMAT PARQUET)",
                                 file.path(dir, "parsed-000000020.parquet")))
  note <- gnafr:::.app_batch_match_note(reader, dir, total = 20L, matched = 0L)
  expect_match(note, "^None of the 20 inputs matched\\.")
  expect_match(note, "100% have no house or lot number")
  expect_null(gnafr:::.app_batch_match_note(reader, dir, total = 20L, matched = 19L))
  expect_match(gnafr:::.app_batch_match_note(reader, dir, total = 100L, matched = 2L),
               "^Only 2 of 100 inputs matched\\.")
  expect_null(gnafr:::.app_batch_notes_ui(character()))
  expect_s3_class(gnafr:::.app_batch_notes_ui("x"), "shiny.tag")
})
