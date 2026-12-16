# EC-003 and EC-004: identity evidence must survive digit overlap.
systematic_identifier_connection <- function() {
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("BASE", "NUMERIC02", "PREFIXLG02", "PREFIXU3", "UNIT3", "UNIT3A"),
    flat_number = c(NA, "02", "LG02", "U3", "3", "3A"),
    flat_type = c(NA, rep("UNIT", 5L)), number_first = 25L,
    street_name = "SMITH", street_type = "STREET", locality_name = "KEPERRA",
    state = "QLD", postcode = 4054L, lot_number = "7", legal_parcel_id = "7/SP25",
    longitude = 153, latitude = -27, source = "gnaf")
  rows[, address_label := paste0(ifelse(is.na(flat_number), "", paste0("UNIT ", flat_number, " ")),
    "25 SMITH STREET, KEPERRA QLD 4054")]
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_exact_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

test_that("EC-003 preserves multi-letter slash identifiers and explicit U prefixes", {
  x <- c("LG02/25 Smith St, Keperra QLD 4054", "Unit LG02/25 Smith St, Keperra QLD 4054",
    "AB12 25 Smith St, Keperra QLD 4054", "Unit U3/25 Smith St, Keperra QLD 4054",
    "U3/25 Smith St, Keperra QLD 4054", "Shop3/25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_flat_number, c("LG02", "LG02", "AB12", "U3", "3", "3"))
  expect_identical(p$in_number_first, rep(25L, length(x)))
  expect_identical(p$in_street_name, rep("SMITH", length(x)))
  resources <- .get_parser_resources()
  scalar <- .parse_before("UNIT LG02/25 SMITH", resources$ft_re, resources$ft_map, resources$ft_alt)
  expect_identical(scalar$flat_number, "LG02")
  expect_identical(scalar$number_first, 25L)
  con <- systematic_identifier_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match(x[c(1L, 2L, 4L)], con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c("PREFIXLG02", "PREFIXLG02", "PREFIXU3"))
  expect_true(all(out$action == "accept"))
})

test_that("EC-003 raw evidence catches lost unit letters even with equal digits", {
  m <- data.table::data.table(
    input_raw = c("UNIT LG02/25 SMITH STREET QLD 4054", "UNIT 3A 25 SMITH STREET QLD 4054",
      "UNIT 003 25 SMITH STREET QLD 4054", "BUILDING 2 UNIT 3 25 SMITH STREET QLD 4054", NA,
      "UNIT 25 25 SMITH STREET QLD 4054", "UNIT NO. 003 25 SMITH STREET QLD 4054"),
    flat_number = c("02", "3", "3", "3", "3", NA, "3"),
    number_first = 25L, postcode = 4054L,
    address_label = c("UNIT 02 25 SMITH STREET QLD 4054", rep("UNIT 3 25 SMITH STREET QLD 4054", 4L),
      "25 SMITH STREET QLD 4054", "UNIT 3 25 SMITH STREET QLD 4054"))
  why <- .accept_safety_reasons(m)
  expect_match(why[1L], "unit identifier you wrote, LG02")
  expect_match(why[2L], "unit identifier you wrote, 3A")
  expect_true(is.na(why[3L]))
  expect_false(grepl("unit identifier", why[4L], fixed = TRUE))
  expect_true(is.na(why[5L]))
  expect_match(why[6L], "unit identifier you wrote, 25")
  expect_true(is.na(why[7L]))
})

test_that("EC-020 reads copied unit separators without accepting a competing unit", {
  con <- systematic_identifier_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- c("3\uFF0F25 Smith St, Keperra QLD 4054", "3\\25 Smith St, Keperra QLD",
    "Unit 3A \\ 25 Smith St, Keperra QLD", "LG02\uFF0F25 Smith St, Keperra QLD",
    "3/25 Smith St, Keperra QLD", "25 Smith St, Keperra QLD", NA_character_)
  p <- address_parse(x)
  expect_identical(p$input_raw, x)
  expect_identical(p$in_flat_number, c("3", "3", "3A", "LG02", "3", NA, NA))
  expect_identical(p$in_number_first, c(rep(25L, 6L), NA_integer_))
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)[match(seq_along(x), input_id)]
  expect_identical(out$address_detail_pid, c("UNIT3", "UNIT3", "UNIT3A", "PREFIXLG02", "UNIT3", "BASE", NA))
  expect_true(all(out$action[1:6] == "accept"))

  DBI::dbExecute(con, "DELETE FROM gnaf_addresses WHERE address_detail_pid IN ('UNIT3A', 'PREFIXLG02')")
  gnaf_rebuild_exact_index(con)
  gnaf_rebuild_det_keys(con)
  held <- gnaf_match(x[3:4], con, cache = FALSE, verbose = FALSE)
  expect_false(any(held$action %in% c("accept", "accept_with_changes")))

  expect_identical(.normalize_written_slashes(c("LOT 7\\RP25", "SMITH\\JONES RD")),
    c("LOT 7\\RP25", "SMITH\\JONES RD"))
  parcel <- gnaf_match(c("Lot 7\uFF0FSP25, 25 Smith St, Keperra QLD",
    "Lot 7\uFF0FRP25, 25 Smith St, Keperra QLD"), con, cache = FALSE, verbose = FALSE)
  expect_identical(parcel$address_detail_pid, c("BASE", "BASE"))
  expect_identical(parcel$action, c("accept", "review"))
  expect_match(parcel$action_reason[2L], "7/RP25, differs from 7/SP25", fixed = TRUE)
})

test_that("EC-004 compares plan prefixes and lots independently of house digits", {
  con <- systematic_identifier_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- c("Lot 7 on RP25, 25 Smith St, Keperra QLD 4054",
    "Lot 7 on SP25, 25 Smith St, Keperra QLD 4054")
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c("BASE", "BASE"))
  expect_identical(out$action[1L], "accept_with_changes")
  expect_match(out$action_reason[1L], "7/RP25, differs from 7/SP25")
  expect_identical(out$action[2L], "accept")
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET legal_parcel_id = NULL")
  unverified <- gnaf_match(x[2L], con, cache = FALSE, verbose = FALSE)
  expect_false(unverified$action %in% "accept")
  expect_match(unverified$action_reason, "could not be verified")
})

test_that("EC-004 recognises ordinary references, formatting and unknown metadata", {
  m <- data.table::data.table(
    input_raw = c("LOT 7 ON SP12345 25 SMITH STREET QLD 4054",
      "LOT 8 ON SP12345 25 SMITH STREET QLD 4054",
      "LOT 7 ON SP12345 25 SMITH STREET QLD 4054",
      "25 SMITH STREET QLD 4054"),
    number_first = 25L, lot_number = "7", postcode = 4054L,
    legal_parcel_id = c("7//SP12345", "7/SP12345", NA, NA),
    address_label = "25 SMITH STREET QLD 4054")
  why <- .accept_safety_reasons(m)
  expect_true(is.na(why[1L]))
  expect_match(why[2L], "8/SP12345, differs from 7/SP12345")
  expect_match(why[3L], "could not be verified")
  expect_true(is.na(why[4L]))
})

test_that("EC-019 preserves slash-separated lot and plan evidence", {
  x <- c("Lot 7 / SP 25, 25 Smith St, Keperra QLD 4054",
    "Lot 7/RP25, 25 Smith St, Keperra QLD 4054",
    "Lot 8/SP25, 25 Smith St, Keperra QLD 4054",
    "Lot 7/SP12345 Smith Rd, Keperra QLD 4054",
    "Lot No. 7A / SP12345 Smith Rd, Keperra QLD 4054",
    "Unit LG02/25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_number_first, c(25L, 25L, 25L, NA, NA, 25L))
  expect_identical(p$in_lot_number, c("7", "7", "8", "7", "7A", NA))
  expect_identical(p$in_street_name, rep("SMITH", length(x)))
  expect_identical(p$in_flat_number[6L], "LG02")
  expect_identical(.written_parcel_evidence(x)$plan, c("SP25", "RP25", "SP25", "SP12345", "SP12345"))

  con <- systematic_identifier_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match(x[1:3], con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, rep("BASE", 3L))
  expect_identical(out$action, c("accept", "review", "review"))
  expect_match(out$action_reason[2L], "7/RP25, differs from 7/SP25", fixed = TRUE)
  expect_match(out$action_reason[3L], "8/SP25, differs from 7/SP25", fixed = TRUE)
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET lot_number = NULL WHERE address_detail_pid = 'BASE'")
  parcel_only <- gnaf_match(x[1L], con, cache = FALSE, verbose = FALSE)
  expect_identical(parcel_only$address_detail_pid, "BASE")
  expect_identical(parcel_only$action, "accept")
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET legal_parcel_id = NULL")
  unverified <- gnaf_match(x[1L], con, cache = FALSE, verbose = FALSE)
  expect_identical(unverified$action, "review")
  expect_match(unverified$action_reason, "could not be verified")
})

test_that("EC-019 never accepts a repeated lot number on the wrong plan", {
  con <- systematic_identifier_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  lots <- data.table::data.table(address_detail_pid = c("LOT-RP", "LOT-SP", "LOT-8"),
    address_label = c("LOT 7 WATTLE ROAD, KEPERRA QLD 4054", "LOT 7 WATTLE ROAD, KEPERRA QLD 4054",
      "LOT 8 WATTLE ROAD, KEPERRA QLD 4054"),
    lot_number = c("7", "7", "8"), legal_parcel_id = c("7/RP12345", "7/SP12345", "8/SP12345"),
    street_name = "WATTLE", street_type = "ROAD", locality_name = "KEPERRA", state = "QLD",
    postcode = 4054L, longitude = c(153, 153.01, 153.02), latitude = -27, source = "gnaf")
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(lots))
  gnaf_rebuild_exact_index(con)
  gnaf_rebuild_det_keys(con)
  out <- gnaf_match("Lot 7/SP12345 Wattle Rd, Keperra QLD 4054", con,
    cache = FALSE, verbose = FALSE, max_results = 3L)
  expect_true(all(c("LOT-SP", "LOT-RP") %in% out$address_detail_pid))
  expect_false(any(out$address_detail_pid != "LOT-SP" & out$action %in% c("accept", "accept_with_changes")))
})
