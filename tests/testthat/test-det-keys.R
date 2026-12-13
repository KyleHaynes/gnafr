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
  expect_identical(out$match_basis[1:2], rep("deterministic", 2L))
  # MITCHELTON has no SMITH STREET: whether the locality is wrong or the
  # address is missing from G-NAF is a judgement, so the scorer makes it.
  expect_identical(out$match_basis[3], "weighted")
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

test_that("a supplied state settles only interstate ambiguity", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- det_rows()[address_detail_pid %in% c("DUPA", "DUPB")]
  rows[2L, `:=`(state = "NSW", postcode = 2460L,
              address_label = "5 TWIN LANE, ASHGROVE NSW 2460")]
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)

  in_state <- c("5 TWIN LANE, ASHGROVE QLD", "5 TWIN LANE, ASHGROVE NSW")
  out <- det_match(in_state, con)
  expect_identical(out$address_detail_pid, c("DUPA", "DUPB"))
  expect_identical(out$match_basis, rep("deterministic", 2L))
  lookup <- function(x) gnafr:::.det_key_match(
    con, address_parse(x), gnafr:::.WEIGHTS, 0L)
  expect_null(lookup(c("5 TWIN LANE, ASHGROVE", "5 TWIN LANE, ASHGROVE VIC")))

  # A second Queensland address still ties within Queensland.
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(
    rows[1L][, `:=`(address_detail_pid = "DUPQ", postcode = 4061L)]))
  gnaf_rebuild_det_keys(con)
  expect_null(lookup(in_state[1L]))
  expect_identical(lookup(in_state[2L])$address_detail_pid, "DUPB")

  # A record with unknown state could also belong to New South Wales.
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(
    rows[1L][, `:=`(address_detail_pid = "DUPU", state = NA_character_)]))
  gnaf_rebuild_det_keys(con)
  expect_null(lookup(in_state[2L]))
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

# ---- Corrections that could name another address --------------------------
#
# An input that names a real street in its own locality may be an address
# G-NAF does not have yet (a new house, a new estate). Correcting its locality
# or street type then answers it with a different property. These cases come
# from matching Queensland's own address list (the PLI) against G-NAF; see
# dev/benchmark_pli.R.

guard_rows <- function() {
  # Two suburbs meeting on BORDER ROAD; LONG ROAD runs through both but the
  # two 46s are 10 km apart; a new estate in NEWTOWN has GIBBINGS COURT only;
  # OLDTOWN has HERALD STREET.
  pt <- function(km_east) 153 + km_east / 98.5
  data.table(
    address_detail_pid = c("B1", "B2", "L46", "L10", "G74", "H5", "H9"),
    address_label = c("100 BORDER ROAD, EASTVILLE QLD 4300",
                      "98 BORDER ROAD, WESTVILLE QLD 4300",
                      "46 LONG ROAD, EASTVILLE QLD 4300",
                      "10 LONG ROAD, WESTVILLE QLD 4300",
                      "74 GIBBINGS COURT, NEWTOWN QLD 4300",
                      "5 HERALD CLOSE, OLDTOWN QLD 4300",
                      "9 HERALD STREET, OLDTOWN QLD 4300"),
    number_first = c(100L, 98L, 46L, 10L, 74L, 5L, 9L),
    street_name = c("BORDER", "BORDER", "LONG", "LONG", "GIBBINGS", "HERALD", "HERALD"),
    street_type = c("ROAD", "ROAD", "ROAD", "ROAD", "COURT", "CLOSE", "STREET"),
    locality_name = c("EASTVILLE", "WESTVILLE", "EASTVILLE", "WESTVILLE", "NEWTOWN",
                      "OLDTOWN", "OLDTOWN"),
    state = "QLD", postcode = 4300L,
    longitude = c(pt(0.2), pt(0), pt(10), pt(0), pt(20), pt(30), pt(30)),
    latitude = -27.5, source = "gnaf")
}

guard_connection <- function() {
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(guard_rows()))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

test_that("a locality is corrected across a boundary the address sits on", {
  con <- guard_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # WESTVILLE has BORDER ROAD, 200 m from EASTVILLE's 100 BORDER ROAD.
  out <- det_match("100 BORDER ROAD, WESTVILLE QLD 4300", con)
  expect_identical(out$address_detail_pid, "B1")
  expect_identical(out$match_basis, "deterministic")
})

test_that("a locality is not corrected to the same number kilometres away", {
  con <- guard_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # WESTVILLE has LONG ROAD, but EASTVILLE's 46 LONG ROAD is 10 km from it:
  # 46 LONG ROAD, WESTVILLE is most likely a house G-NAF does not have.
  out <- det_match("46 LONG ROAD, WESTVILLE QLD 4300", con)
  expect_false(identical(out$match_basis, "deterministic"))
  expect_false(identical(out$action, "accept"))
})

test_that("a given street type is changed only when that street exists", {
  con <- guard_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # NEWTOWN has no GIBBINGS AVENUE: a new street, not a slip for the court.
  out <- det_match("74 GIBBINGS AVENUE, NEWTOWN QLD 4300", con)
  expect_false(identical(out$match_basis, "deterministic"))
  # OLDTOWN has HERALD STREET, and 5 is only on HERALD CLOSE: a slip.
  out <- det_match("5 HERALD STREET, OLDTOWN QLD 4300", con)
  expect_identical(out$address_detail_pid, "H5")
  expect_identical(out$match_basis, "deterministic")
  # A missing type is still filled in.
  out <- det_match("74 GIBBINGS, NEWTOWN QLD 4300", con)
  expect_identical(out$address_detail_pid, "G74")
  expect_true(out$match_basis %in% c("exact_components", "deterministic"))
})
