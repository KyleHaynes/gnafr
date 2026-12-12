library(data.table)

det_rows <- function() {
  data.table(
    address_detail_pid = c("P1", "P2", "U8", "S8", "DUPA", "DUPB", "LA1", "T1", "T2"),
    address_label = c(
      "10 SMITH STREET, KEPERRA QLD 4054",
      "12 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 8 20 JONES ROAD, KEPERRA QLD 4054",
      "SHOP 9 20 JONES ROAD, KEPERRA QLD 4054",
      # The same street address in two postcodes of one locality.
      "5 TWIN LANE, ASHGROVE QLD 4060",
      "5 TWIN LANE, ASHGROVE QLD 4061",
      # A locality alias row of P1.
      "10 SMITH STREET, GROVELY QLD 4054",
      "7 ROSE STREET, KEPERRA QLD 4054",
      "7 ROSE ROAD, KEPERRA QLD 4054"),
    flat_type = c(NA, NA, "UNIT", "SHOP", NA, NA, NA, NA, NA),
    flat_number = c(NA, NA, "8", "9", NA, NA, NA, NA, NA),
    number_first = c(10L, 12L, 20L, 20L, 5L, 5L, 10L, 7L, 7L),
    street_name = c("SMITH", "SMITH", "JONES", "JONES", "TWIN", "TWIN", "SMITH", "ROSE", "ROSE"),
    street_type = c("STREET", "STREET", "ROAD", "ROAD", "LANE", "LANE", "STREET", "STREET", "ROAD"),
    locality_name = c("KEPERRA", "KEPERRA", "KEPERRA", "KEPERRA", "ASHGROVE", "ASHGROVE",
                      "GROVELY", "KEPERRA", "KEPERRA"),
    state = "QLD",
    postcode = c(4054L, 4054L, 4054L, 4054L, 4060L, 4061L, 4054L, 4054L, 4054L),
    alias_type = c(NA, NA, NA, NA, NA, NA, "LOCALITY:SYN", NA, NA),
    principal_pid = c(NA, NA, NA, NA, NA, NA, "P1", NA, NA),
    source = "gnaf"
  )
}

det_connection <- function() {
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(det_rows()))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

det_match <- function(x, con, ...) {
  gnaf_match(x, con, cache = FALSE, verbose = FALSE, locality_fallback = FALSE, ...)
}

test_that("deterministic keys build and report ambiguity", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_true(gnafr:::.det_keys_usable(con))
  keys <- setDT(DBI::dbGetQuery(con, "SELECT * FROM gnaf_det_keys"))
  expect_setequal(unique(keys$kind), 1:4)
  # Without its postcode, 5 TWIN LANE ASHGROVE names two addresses.
  expect_true(any(keys$kind == 2L & keys$n_principal == 2L))
  # The alias row folds into its principal.
  expect_false("LA1" %in% keys$principal_pid)
})

test_that("an exact input is answered deterministically", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- det_match("12 SMITH ST, KEPERRA QLD 4054", con)
  expect_identical(out$address_detail_pid, "P2")
  expect_identical(out$match_basis, "exact_components")
})

test_that("keys built in the loading transaction still work after it commits", {
  # The loaders insert the rows and build the keys in one transaction; row
  # numbers given to uncommitted rows change at commit.
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbBegin(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(det_rows()))
  gnafr:::.rebuild_locality_index(con)
  gnafr:::.rebuild_det_keys(con)
  DBI::dbCommit(con)
  out <- det_match(c("12 SMITH ST, KEPERRA QLD 4000", "10 SMITH STREET, GROVELY QLD"), con)
  expect_identical(out$address_detail_pid, c("P2", "LA1"))
  expect_identical(out$match_basis, rep("deterministic", 2L))
})

test_that("out-of-date keys say how to rebuild them", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  DBI::dbExecute(con, "UPDATE gnaf_det_keys_meta SET version = version - 1")
  expect_message(gnaf_match("12 SMITH ST, KEPERRA QLD 4054", con, cache = FALSE),
                 "gnaf_rebuild_det_keys")
})

test_that("one slip on postcode, locality or street type is corrected", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- det_match(c(
    "12 SMITH STREET, KEPERRA QLD 4000",   # wrong postcode
    "12 SMITH STREET, KEPERRA QLD",        # missing postcode
    "12 SMITH STREET, MITCHELTON QLD 4054",# wrong locality
    "12 SMITH, KEPERRA QLD 4054"           # missing street type
  ), con)
  expect_identical(out$address_detail_pid, rep("P2", 4L))
  expect_identical(out$match_basis[1:3], rep("deterministic", 3L))
})

test_that("a unit type may change only when the unit number is unique at the site", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # FLAT and UNIT are one bucket, so that is simply exact.
  out <- det_match("FLAT 8 20 JONES ROAD, KEPERRA QLD 4054", con)
  expect_identical(out$address_detail_pid, "U8")
  expect_identical(out$match_basis, "exact_components")
  # SHOP 8 is not UNIT 8, but unit number 8 is unique at 20 Jones Road.
  out <- det_match("SHOP 8 20 JONES ROAD, KEPERRA QLD 4054", con)
  expect_identical(out$address_detail_pid, "U8")
  expect_identical(out$match_basis, "deterministic")
})

test_that("ambiguous or doubly corrected inputs are left to the scorer", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  ambiguous <- data.table(input_id = 1L, in_number_first = 5L, in_number_last = NA_integer_,
    in_number_suffix = NA_character_, in_flat_number = NA_character_,
    in_level_number = NA_character_, in_lot_number = NA_character_,
    in_street_name = "TWIN", in_street_type = "LANE", in_street_suffix = NA_character_,
    in_locality = "ASHGROVE", in_postcode = NA_integer_, in_state = "QLD")
  expect_null(gnafr:::.det_key_match(con, ambiguous, gnafr:::.WEIGHTS, 0L))
  # Wrong locality AND wrong postcode is two corrections.
  two <- copy(ambiguous)[, `:=`(in_street_name = "SMITH", in_street_type = "STREET",
    in_number_first = 12L, in_locality = "MITCHELTON", in_postcode = 4000L)]
  expect_null(gnafr:::.det_key_match(con, two, gnafr:::.WEIGHTS, 0L))
  # A missing street type where two types exist at that number.
  rose <- copy(ambiguous)[, `:=`(in_street_name = "ROSE", in_street_type = NA_character_,
    in_number_first = 7L, in_locality = "KEPERRA", in_postcode = 4054L)]
  expect_null(gnafr:::.det_key_match(con, rose, gnafr:::.WEIGHTS, 0L))
})

test_that("a supplied state may not be changed", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  p <- data.table(input_id = 1L, in_number_first = 12L, in_number_last = NA_integer_,
    in_number_suffix = NA_character_, in_flat_number = NA_character_,
    in_level_number = NA_character_, in_lot_number = NA_character_,
    in_street_name = "SMITH", in_street_type = "STREET", in_street_suffix = NA_character_,
    in_locality = "KEPERRA", in_postcode = 4054L, in_state = "NSW")
  expect_null(gnafr:::.det_key_match(con, p, gnafr:::.WEIGHTS, 0L))
})

test_that("stale or absent keys are not used", {
  con <- det_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses (address_detail_pid, number_first,
    street_name, street_type, locality_name, state, postcode, source)
    VALUES ('NEW', 14, 'SMITH', 'STREET', 'KEPERRA', 'QLD', 4054, 'gnaf')")
  expect_false(gnafr:::.det_keys_usable(con))
  out <- det_match("12 SMITH STREET, KEPERRA QLD 4000", con)
  expect_false(identical(out$match_basis, "deterministic"))
})
