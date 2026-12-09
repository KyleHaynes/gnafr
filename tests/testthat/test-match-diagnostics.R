diagnostic_fixture <- function(n = 1L) {
  x <- address_parse(rep("42 Main Road, Brisbane QLD 4000", n))
  x[, `:=`(input_standardised = .standardise_input(x),
    address_detail_pid = paste0("PID", seq_len(n)),
    address_label = "42 MAIN ROAD, BRISBANE QLD 4000",
    matched = TRUE, match_rank = 1L, number_first = 42L,
    number_last = NA_integer_, lot_number = NA_character_,
    flat_number = NA_character_, flat_type = NA_character_,
    level_number = NA_character_, level_type = NA_character_,
    street_name = "MAIN", street_type = "ROAD", street_suffix = NA_character_,
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L,
    geocode_type = "PC")]
  .score_pairs(x)
}

test_that("diagnostics preserve scores, ranking, input and optional evidence", {
  x <- diagnostic_fixture(3L)
  x[, `:=`(in_postcode = NA_integer_, in_state = NA_character_, lot_number = "7")]
  before <- data.table::copy(x)
  out <- gnaf_match_diagnostics(x)
  expect_identical(x, before)
  expect_identical(out[, names(x), with = FALSE], before)
  expect_identical(out$match_completeness, rep("complete_address", 3L))
  expect_identical(out$returned_candidate_count, rep(1L, 3L))
  expect_identical(out$candidate_ambiguity, rep("unknown", 3L))
  expect_identical(out$acceptance_status, rep("not_assessed", 3L))
  expect_true(all(vapply(out$review_reasons,
    function(x) "candidate_search_unverified" %in% x, logical(1L))))
})

test_that("structural conflicts cannot be hidden by a high total score", {
  x <- diagnostic_fixture(7L)
  x[, total_score := 100L]
  x[1L, in_state := "NSW"]
  x[2L, in_street_type := "STREET"]
  x[3L, `:=`(in_flat_number = "99999", flat_number = "2")]
  x[4L, in_number_first := 99999L]
  x[5L, `:=`(in_level_number = "2", level_number = "3")]
  x[6L, `:=`(in_lot_number = "7", lot_number = "8")]
  x[7L, `:=`(in_street_suffix = "N", street_suffix = "S")]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness, rep("conflicting_address", 7L))
  expect_identical(out$acceptance_status, rep("review", 7L))
  expect_true(all(vapply(out$review_reasons,
    function(x) "identifier_conflict" %in% x, logical(1L))))
  expect_identical(out$total_score, rep(100L, 7L))
})

test_that("completeness separates missing subaddresses, ranges and street matches", {
  x <- diagnostic_fixture(8L)
  x[1L, in_flat_number := "99999"]
  x[2L, flat_number := "2"]
  x[3L, in_level_number := "3"]
  x[4L, `:=`(in_number_first = 43L, number_last = 44L)]
  x[5L, `:=`(in_number_first = NA_integer_, number_first = NA_integer_)]
  x[6L, locality_name := NA_character_]
  x[7L, `:=`(in_number_first = NA_integer_, number_first = NA_integer_,
    in_lot_number = "007", lot_number = "7", address_label = "LOT 7 MAIN ROAD")]
  x[8L, `:=`(in_number_first = 44L, in_number_last = 42L)]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness, c(rep("incomplete_subaddress", 3L),
    "number_range", "street_only", "incomplete_address", "complete_address",
    "conflicting_address"))
  expect_true("compatible_number_range" %in% out$review_reasons[[4L]])
  # Missing evidence remains distinct from a supplied conflicting value.
  expect_false(out$has_identifier_conflict[1L])
})

test_that("text corrections and supplied missing components remain visible", {
  x <- diagnostic_fixture(6L)
  x[1L, in_street_name := "MIAN"]
  x[2L, in_locality := "BRISBANE CITY"]
  x[3L, in_postcode := 4001L]
  x[4L, postcode := NA_integer_]
  x[5L, in_number_suffix := "A"]
  x[6L, state := NA_character_]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness,
    c(rep("approximate_address", 3L), rep("incomplete_address", 3L)))
  expect_true(all(out$acceptance_status == "review"))
})

test_that("unit or level types alone do not establish complete subaddresses", {
  x <- diagnostic_fixture(3L)
  x[1L, `:=`(in_flat_type = "UNIT", flat_type = "UNIT")]
  x[2L, `:=`(in_level_type = "LEVEL", level_type = "LEVEL")]
  x[3L, `:=`(in_street_name = NA_character_, street_name = NA_character_,
    in_number_first = NA_integer_, number_first = NA_integer_)]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness,
    c("incomplete_subaddress", "incomplete_subaddress", "incomplete_address"))
  expect_true(all(out$acceptance_status == "review"))
})

test_that("candidate identity counts preserve units and collapse duplicate PIDs", {
  x <- diagnostic_fixture(3L)
  x[, `:=`(input_id = 1L, longitude = 153, latitude = -27,
    primary_pid = "BUILDING", principal_pid = "PRINCIPAL")]
  x[3L, address_detail_pid := "PID1"]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$returned_candidate_count, rep(2L, 3L))
  expect_true(all(out$candidate_ambiguity == "multiple_returned"))
  expect_true(all(out$acceptance_status == "review"))
  single <- gnaf_match_diagnostics(x[1L])
  expect_identical(single$candidate_ambiguity, "unknown")
  expect_identical(single$acceptance_status, "not_assessed")
})

test_that("linked returns describe the original candidates and geocodes", {
  x <- diagnostic_fixture(2L)
  x[, input_id := 1L]
  expected <- gnaf_match_diagnostics(x)
  fields <- c("address_detail_pid", "address_label", "number_first", "geocode_type")
  for (field in fields) data.table::set(x, j = paste0("matched_", field), value = x[[field]])
  x[, `:=`(address_detail_pid = "PRIMARY", number_first = 99L,
    address_label = "OTHER", geocode_type = "BC")]
  out <- gnaf_match_diagnostics(x)
  columns <- c("match_completeness", "returned_candidate_count", "candidate_ambiguity",
    "acceptance_status", "review_reasons", "geocode_description")
  expect_identical(out[, ..columns], expected[, ..columns])
})

test_that("empty and unmatched results have stable diagnostic schemas", {
  x <- diagnostic_fixture(2L)
  x[2L, `:=`(matched = FALSE, address_detail_pid = NA_character_)]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness[2L], "unmatched")
  expect_identical(out$returned_candidate_count[2L], 0L)
  expect_identical(out$candidate_ambiguity[2L], "unmatched")
  expect_identical(out$acceptance_status[2L], "unmatched")
  expect_identical(out$review_reasons[[2L]], "unmatched")
  expect_true(is.na(out$geocode_description[2L]))
  empty <- gnaf_match_diagnostics(x[0L])
  expect_identical(names(empty), names(out))
  expect_identical(vapply(empty, typeof, ""), vapply(out, typeof, ""))
  expect_identical(gnaf_match_diagnostics(x[2L])$returned_candidate_count, 0L)
})

test_that("geocode descriptions distinguish purpose from address agreement", {
  x <- diagnostic_fixture(4L)
  x[, geocode_type := c("PC", "PAP", "TGP", "OTHER")]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$geocode_description, c("Property centroid",
    "Property access point", "Temporary geocode point", "Unknown geocode type"))
  expect_true(all(out$match_completeness == "complete_address"))
})

test_that("range evidence uses label-recovered numbers and normalised unit types", {
  x <- diagnostic_fixture(2L)
  x[1L, `:=`(number_first = NA_integer_, number_last = 44L,
    address_label = "42-44 MAIN ROAD, BRISBANE QLD 4000")]
  x[2L, `:=`(in_flat_number = "002", flat_number = "2",
    in_flat_type = "APARTMENT", flat_type = "APT")]
  out <- gnaf_match_diagnostics(x)
  expect_identical(out$match_completeness, c("number_range", "complete_address"))
  expect_false(any(out$has_identifier_conflict))
  x[, geocode_type := NULL]
  expect_identical(gnaf_match_diagnostics(x)$geocode_description,
    rep("Unknown geocode type", 2L))
})

test_that("diagnostics work on actual matching results without a second search", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = c("U1", "U2"),
    address_label = c("UNIT 1 42 MAIN ROAD, BRISBANE QLD 4000",
      "UNIT 2 42 MAIN ROAD, BRISBANE QLD 4000"),
    number_first = 42L, street_name = "MAIN", street_type = "ROAD",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L,
    flat_number = c("1", "2"), flat_type = "UNIT", geocode_type = "PC",
    longitude = 153, latitude = -27
  )))
  x <- gnaf_match(c("42 Main Rd, Brisbane QLD 4000", "nowhere"), con,
    max_results = 5L, min_score = 0L, cache = FALSE, verbose = FALSE)
  before <- data.table::copy(x)
  out <- gnaf_match_diagnostics(x)
  expect_identical(x, before)
  expect_identical(out[, names(x), with = FALSE], before)
  expect_true(all(out[matched == TRUE, returned_candidate_count] == 2L))
  expect_true(all(out[matched == TRUE, match_completeness] == "incomplete_subaddress"))
  expect_true(all(out[matched == TRUE, acceptance_status] == "review"))
  expect_true(all(out[matched == FALSE, acceptance_status] == "unmatched"))
})
