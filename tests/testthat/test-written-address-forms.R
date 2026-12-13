test_that("units written after the street retain both locating identifiers", {
  x <- c("25 Smith St, Unit 3, Keperra QLD 4054",
    "25 Smith St Unit 3, Keperra QLD 4054",
    "25 Smith St, Keperra QLD 4054, Unit 3",
    "25 Smith St, Shop 3, Keperra QLD 4054",
    "25 Smith St, Suite 3A, Keperra QLD 4054",
    "Unit 3 @ 25 Smith St, Keperra QLD 4054",
    "Unit 3 of 25 Smith St, Keperra QLD 4054",
    "Unit 3 at 25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$input_raw, x)
  expect_identical(p$in_number_first, rep(25L, length(x)))
  expect_identical(p$in_street_name, rep("SMITH", length(x)))
  expect_identical(p$in_locality, rep("KEPERRA", length(x)))
  expect_identical(p$in_flat_number, c(rep("3", 4L), "3A", rep("3", 3L)))
  expect_identical(p$in_flat_type, c(rep("UNIT", 3L), "SHOP", "SUITE", rep("UNIT", 3L)))
})

test_that("explicit floor descriptions do not consume units or house numbers", {
  x <- c("2nd Floor, Unit 3, 25 Smith St, Keperra QLD 4054",
    "Unit 3, 2nd Floor, 25 Smith St, Keperra QLD 4054",
    "21st Floor Unit 3 25 Smith St, Keperra QLD 4054",
    "Ground Floor, Unit 3, 25 Smith St, Keperra QLD 4054",
    "Lower Ground, Unit 3, 25 Smith St, Keperra QLD 4054",
    "Basement, Unit 3, 25 Smith St, Keperra QLD 4054",
    "Level No. 2 Unit 3 25 Smith St, Keperra QLD 4054",
    "Level: 2 Unit 3 25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_number_first, rep(25L, length(x)))
  expect_identical(p$in_street_name, rep("SMITH", length(x)))
  expect_identical(p$in_flat_number, rep("3", length(x)))
  expect_identical(p$in_level_number, c("2", "2", "21", "G", "LG", "B", "2", "2"))
  expect_identical(p$in_level_type,
    c(rep("FLOOR", 3L), "GROUND FLOOR", "LOWER GROUND FLOOR", "BASEMENT", "LEVEL", "LEVEL"))
})

test_that("lot number labels retain lot identity without becoming house numbers", {
  x <- c("Lot No. 7 Smith Rd, Keperra QLD 4054", "Lot: 7 Smith Rd, Keperra QLD 4054",
    "Lot #7 Smith Rd, Keperra QLD 4054", "Lot number 7 Smith Rd, Keperra QLD 4054",
    "Lot No.7 Smith Rd, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_lot_number, rep("7", length(x)))
  expect_true(all(is.na(p$in_number_first)))
  expect_identical(p$in_street_name, rep("SMITH", length(x)))
})

test_that("all published unit types and intervening floors use the same repairs", {
  x <- c("319 Bradman Avenue, Villa 41, Maroochydore QLD 4558",
    "Level 1 1151 Creek Road, Kiosk 22, Carindale QLD 4152",
    "Level 3 269 Wickham Street, Fortitude Valley QLD 4006, Office 4",
    "Kiosk 22 @ Level 1 1151 Creek Road, Carindale QLD 4152",
    "Unit 3 of Level 2 25 Smith Street, Keperra QLD 4054",
    "Second Floor Unit 3 25 Smith Street, Keperra QLD 4054",
    "Unit 3, First Floor, 25 Smith Street, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_flat_number, c("41", "22", "4", "22", "3", "3", "3"))
  expect_identical(p$in_number_first, c(319L, 1151L, 269L, 1151L, 25L, 25L, 25L))
  expect_identical(p$in_street_name, c("BRADMAN", "CREEK", "WICKHAM", "CREEK", rep("SMITH", 3L)))
  expect_identical(p$in_level_number, c(NA, "1", "3", "1", "2", "2", "1"))
})

test_that("written formats retrieve the right unit, floor and lot among competitors", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("UNIT3", "UNIT4", "FLOOR2", "FLOOR3", "LOT7", "LOT8"),
    address_label = c("UNIT 3 25 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 4 25 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 3 LEVEL 2 25 JONES STREET, KEPERRA QLD 4054",
      "UNIT 3 LEVEL 3 25 JONES STREET, KEPERRA QLD 4054",
      "LOT 7 BROWN ROAD, KEPERRA QLD 4054", "LOT 8 BROWN ROAD, KEPERRA QLD 4054"),
    flat_type = c(rep("UNIT", 4L), NA, NA),
    flat_number = c("3", "4", "3", "3", NA, NA),
    level_type = c(NA, NA, "LEVEL", "LEVEL", NA, NA),
    level_number = c(NA, NA, "2", "3", NA, NA),
    number_first = c(rep(25L, 4L), NA_integer_, NA_integer_),
    lot_number = c(rep(NA_character_, 4L), "7", "8"),
    street_name = c("SMITH", "SMITH", "JONES", "JONES", "BROWN", "BROWN"),
    street_type = c(rep("STREET", 4L), "ROAD", "ROAD"),
    locality_name = "KEPERRA", state = "QLD", postcode = 4054L, source = "gnaf")
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  x <- c("25 Smith St, Unit 3, Keperra QLD 4054",
    "25 Smith St, Keperra QLD 4054, Unit 3",
    "Unit 3 at 25 Smith St, Keperra QLD 4054",
    "2nd Floor, Unit 3, 25 Jones St, Keperra QLD 4054",
    "Lot No. 7 Brown Rd, Keperra QLD 4054")
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c(rep("UNIT3", 3L), "FLOOR2", "LOT7"))
  expect_true(all(out$matched))
  expect_false(any(gnaf_match_features(out)$has_identifier_conflict))
})

test_that("repairs preserve ordinary names, ranges, missing rows and row identity", {
  x <- c("25 Ground Floor Road, Keperra QLD 4054",
    "25 2nd Floor Road, Keperra QLD 4054", "3-25 Smith St, Keperra QLD 4054",
    "25 At Home Road, Keperra QLD 4054", "Unit 2 25 Smith St, Keperra QLD 4054",
    NA_character_, "", "25 Smith St, Unit 3, Keperra QLD 4054",
    "25 Smith St, Unit 3, Keperra QLD 4054")
  # Exact preservation is checked before the rest of parsing; street words
  # such as FLOOR already have their own legacy interpretation.
  structural <- toupper(x)
  structural <- gsub(", ", ",", structural, fixed = TRUE)
  expect_identical(.repair_written_address_forms(structural)[1:7], structural[1:7])
  p <- address_parse(x)
  expect_identical(p$input_id, seq_along(x))
  expect_identical(p$input_raw, x)
  expect_true(all(is.na(p$in_level_number[1:5])))
  expect_identical(p$in_number_first[3L], 3L)
  expect_identical(p$in_number_last[3L], 25L)
  expect_identical(p$in_flat_number[8:9], c("3", "3"))
})
