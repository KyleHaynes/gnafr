ladder_db <- function() {
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("P10", "U2", "SKY", "GYM", "B4000", "B4001"),
    address_label = c("10 SMITH STREET, BRISBANE QLD 4000",
                      "UNIT 2 10 SMITH STREET, BRISBANE QLD 4000",
                      "12 SKYLINE CIRCUIT, BAHRS SCRUB QLD 4207",
                      "54 CRESCENT ROAD, GYMPIE QLD 4570",
                      "7 TWIN STREET, NORMAN PARK QLD 4170",
                      "7 TWIN STREET, NORMAN PARK QLD 4171"),
    flat_type = c(NA, "UNIT", NA, NA, NA, NA),
    flat_number = c(NA, "2", NA, NA, NA, NA),
    number_first = c(10L, 10L, 12L, 54L, 7L, 7L),
    street_name = c("SMITH", "SMITH", "SKYLINE", "CRESCENT", "TWIN", "TWIN"),
    street_type = c("STREET", "STREET", "CIRCUIT", "ROAD", "STREET", "STREET"),
    locality_name = c("BRISBANE", "BRISBANE", "BAHRS SCRUB", "GYMPIE",
                      "NORMAN PARK", "NORMAN PARK"),
    state = "QLD",
    postcode = c(4000L, 4000L, 4207L, 4570L, 4170L, 4171L)
  )
  suppressMessages(gnaf_add(con, rows))
  con
}

ladder_match <- function(con, x, ...) {
  gnaf_match(x, con, cache = FALSE, verbose = FALSE, ...)
}

test_that("an exact address is a full-confidence match to accept", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- ladder_match(con, "10 Smith St, Brisbane QLD 4000")
  expect_identical(out$address_detail_pid, "P10")
  expect_identical(out$confidence, 100L)
  expect_identical(out$match_level, "ADDRESS")
  expect_identical(out$status, "matched")
  expect_identical(out$action, "accept")
  expect_match(out$match_codes, "NR:Y;.*SN:Y;ST:Y;.*LN:Y;SA:Y;PC:Y")
})

test_that("levels say how deep the match reaches", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  unit <- ladder_match(con, "2/10 Smith St, Brisbane QLD 4000")
  expect_identical(unit$address_detail_pid, "U2")
  expect_identical(unit$match_level, "SUBADDRESS")
  expect_identical(unit$confidence, 100L)
  # A unit G-NAF does not know falls back to the building's own address.
  missing_unit <- ladder_match(con, "Unit 9 10 Smith St, Brisbane QLD 4000")
  expect_identical(missing_unit$address_detail_pid, "P10")
  expect_identical(missing_unit$match_level, "PRIMARY")
  expect_lte(missing_unit$confidence, .LADDER$ceiling[["PRIMARY"]])
  expect_identical(missing_unit$action, "review")
})

test_that("a wrong state caps confidence", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- ladder_match(con, "10 Smith St, Brisbane NSW 4000")
  expect_true(!out$matched || out$confidence <= .LADDER$cap_state_conflict)
})

test_that("two equally good addresses are reported as tied", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- ladder_match(con, "7 Twin St, Norman Park QLD")
  expect_true(out$matched)
  expect_identical(out$status, "tied")
  expect_identical(out$action, "review")
})

test_that("shortened street words are read as the same street", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- ladder_match(con, "12 SKLN CCT, BAHRS SCRUB QLD 4207")
  expect_identical(out$address_detail_pid, "SKY")
  expect_gte(out$confidence, .LADDER$accept)
  expect_match(out$match_codes, "SN:E")
})

test_that("the second search finds streets the weighted score undervalues", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  input <- "54 CR RD, GYMPIE 4570 QLD"
  legacy <- ladder_match(con, input, scoring = "legacy")
  expect_false(legacy$matched)
  out <- ladder_match(con, input)
  expect_identical(out$address_detail_pid, "GYM")
  expect_gte(out$confidence, 60L)
})

test_that("legacy scoring returns no ladder columns", {
  con <- ladder_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- ladder_match(con, "10 Smith St, Brisbane QLD 4000", scoring = "legacy")
  expect_false(any(c("confidence", "match_level", "status", "action", "match_codes") %in%
                     names(out)))
  expect_identical(out$total_score, 100L)
})

test_that("word-by-word street comparison accepts rewordings and rejects other streets", {
  p <- data.table::data.table(
    in_street_name = c("SKLN", "MOUNT MEE", "OAKYE-COOYAR", "CASTLES RD", "PARK", "SMITH",
                       "SIPY DWNS"),
    in_street_type = c("CIRCUIT", "ROAD", "ROAD", "SOUTH", "STREET", "STREET", "DRIVE"),
    street_name = c("SKYLINE", "MT MEE", "OAKEY - COOYAR", "CASTLES", "PARKER", "JONES",
                    "SIPPY DOWNS"),
    street_type = c("CIRCUIT", "ROAD", "ROAD", "ROAD", "STREET", "STREET", "DRIVE"),
    street_suffix = c(NA, NA, NA, "S", NA, NA, NA))
  e <- .ladder_street_equiv(p)
  # DWNS is a street-type word (DOWNS), so only SIPY is a slip.
  expect_equal(e$lad_eq_cost, c(1, 1, 1 + .LADDER$street_word, 1, NA, NA,
                                1 + .LADDER$street_word))
  expect_identical(e$lad_eq_full, c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE))
})

test_that("a wrong level costs more than a missing one", {
  pairs <- data.table::data.table(
    in_number_first = 5L, number_first = 5L, in_street_name = "KING", street_name = "KING",
    in_street_type = "STREET", street_type = "STREET", in_locality = "MILTON",
    locality_name = "MILTON", in_postcode = 4064L, postcode = 4064L, in_state = "QLD",
    state = "QLD", in_flat_type = "UNIT", flat_type = "UNIT", in_flat_number = "3",
    flat_number = "3", in_level_type = "LEVEL", in_level_number = "2",
    level_type = c("LEVEL", NA, "LEVEL"), level_number = c("2", NA, "7"))
  .ladder_pairs(pairs)
  expect_identical(pairs$code_level, c("exact", "unused", "conflict"))
  expect_true(pairs$confidence[1L] > pairs$confidence[2L])
  expect_true(pairs$confidence[2L] > pairs$confidence[3L])
})
