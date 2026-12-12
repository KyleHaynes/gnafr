library(data.table)

fixture_rows <- function() {
  data.table(
    address_detail_pid = c("A", "A2", "LOT", "RANGE", "NSW", "QLD", "ALIAS"),
    address_label = c(
      "UNIT 2 LEVEL 3 10 SMITH STREET, ST LUCIA QLD 4067",
      "10 SMITH STREET, ST LUCIA QLD 4067",
      "LOT 7 KREIS ROAD, WESTBROOK QLD 4350",
      "10-20 RANGE ROAD, BRISBANE QLD 4000",
      "10 MAIN ROAD, SPRINGFIELD NSW 2000",
      "10 MAIN ROAD, SPRINGFIELD QLD 4000",
      "10 OLD ROAD, BRISBANE QLD 4000"
    ),
    address_site_name = c("SMITH CENTRE", rep(NA_character_, 6L)),
    number_first = c(10L, 10L, NA_integer_, 10L, 10L, 10L, 10L),
    number_last = c(NA_integer_, NA_integer_, NA_integer_, 20L,
                    NA_integer_, NA_integer_, NA_integer_),
    lot_number = c(NA, NA, "7", NA, NA, NA, NA),
    flat_type = c("UNIT", rep(NA_character_, 6L)),
    flat_number = c("2", rep(NA_character_, 6L)),
    level_type = c("LEVEL", rep(NA_character_, 6L)),
    level_number = c("3", rep(NA_character_, 6L)),
    street_name = c("SMITH", "SMITH", "KREIS", "RANGE", "MAIN", "MAIN", "OLD"),
    street_type = c("STREET", "STREET", rep("ROAD", 5L)),
    locality_name = c("ST LUCIA", "ST LUCIA", "WESTBROOK", "BRISBANE",
                      "SPRINGFIELD", "SPRINGFIELD", "BRISBANE"),
    state = c("QLD", "QLD", "QLD", "QLD", "NSW", "QLD", "QLD"),
    postcode = c(4067L, 4067L, 4350L, 4000L, 2000L, 4000L, 4000L),
    alias_type = c(rep(NA_character_, 6L), "STREET:SYN")
  )
}

new_fixture_connection <- function(path = ":memory:") {
  con <- gnaf_connect(path)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, fixture_rows()))
  con
}

make_parsed <- function(in_number_first = 25L,
                        in_number_last = NA_integer_,
                        in_flat_type = NA_character_,
                        in_flat_number = NA_character_,
                        in_level_type = NA_character_,
                        in_level_number = NA_character_,
                        in_lot_number = NA_character_,
                        in_building_name = NA_character_,
                        in_street_name = "SAINT JAMES",
                        in_street_type = "COURT",
                        in_street_suffix = NA_character_,
                        in_locality = "TAMBORINE MOUNTAIN",
                        in_state = "QLD",
                        in_postcode = 4272L) {
  data.table(
    in_number_first, in_number_last, in_number_suffix = NA_character_,
    in_flat_type, in_flat_number, in_level_type, in_level_number,
    in_lot_number, in_building_name, in_street_name, in_street_type,
    in_street_suffix, in_locality, in_state, in_postcode
  )
}

test_that("gnaf_match validates addresses and numeric controls", {
  expect_error(gnaf_match(123L, NULL), "character vector")
  expect_error(gnaf_match(character(), NULL), "non-empty")
  expect_error(gnaf_match("x", NULL, max_results = 0L), "positive integer")
  expect_error(gnaf_match("x", NULL, min_score = 101), "between 0 and 100")
})

test_that("standardised input includes flat, level, lot, and ranges", {
  p <- make_parsed(
    in_number_first = 10L, in_number_last = 20L,
    in_flat_type = "UNIT", in_flat_number = "2",
    in_level_type = "LEVEL", in_level_number = "3",
    in_lot_number = "7"
  )
  out <- gnafr:::.standardise_input(p)
  expect_match(out, "UNIT 2 LEVEL 3 LOT 7 10-20")
})

test_that("exact and fuzzy component paths return the expected wide fields", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  out <- gnaf_match(
    "Unit 2 Level 3 10 Smyth St, St Lucia QLD 4067",
    con, weights = legacy_weights, cache = FALSE, verbose = FALSE
  )
  expect_equal(out$address_detail_pid, "A")
  expect_equal(out$address_site_name, "SMITH CENTRE")
  expect_equal(out$level_number, "3")
  # The unit matches, but "Smyth" is not "Smith": unit credit is scaled by how
  # well the street agrees, so it is real but short of the full weight.
  expect_gt(out$score_flat, 0L)
  expect_lt(out$score_flat, legacy_weights$flat)
})

test_that("range and explicit lot blocking use the number score", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  out <- gnaf_match(c(
    "15 Range Rd, Brisbane QLD 4000",
    "Lot 7 Kreis Rd, Westbrook QLD 4350"
  ), con, weights = legacy_weights, cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid, c("RANGE", "LOT"))
  expect_equal(out$score_number, c(7L, 10L))
})

test_that("a GNAF row with a blank street_type scores against its backfilled name/type split", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table(
    address_detail_pid = c("CIRCUIT", "AVENUE"),
    address_label = c(
      "8807 THE POINT CIRCUIT, HOPE ISLAND QLD 4212",
      "UNIT 3 221 THE AVENUE, PEREGIAN SPRINGS QLD 4573"
    ),
    number_first = c(8807L, 221L),
    flat_type = c(NA_character_, "UNIT"),
    flat_number = c(NA_character_, "3"),
    street_name = c("THE POINT CIRCUIT", "THE AVENUE"),
    street_type = NA_character_,
    locality_name = c("HOPE ISLAND", "PEREGIAN SPRINGS"),
    state = "QLD",
    postcode = c(4212L, 4573L)
  )
  suppressMessages(gnaf_add(con, rows))
  expect_equal(DBI::dbGetQuery(con,
    "SELECT COUNT(*) AS n FROM gnaf_street_type_index")$n, 2)

  out <- gnaf_match(c(
    "8807 The Point Circuit, Hope Islad Qld 4212",
    "UNIT 3 221 The Avene, Peregian Spings Qld 4573"
  ), con, weights = legacy_weights, cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid, c("CIRCUIT", "AVENUE"))
  # CIRCUIT has no typo in its street text, so it now scores an exact
  # street-name/type match; AVENUE keeps one genuine typo ("Avene" for
  # "Avenue") even after the fix, so it improves a lot (was 9/40) without
  # reaching full marks - both are correctly matched either way.
  expect_equal(out$score_street_name, c(40L, 34L))
  expect_true(all(out$total_score >= 85L))
  # Untouched: displayed street fields still reflect the raw stored data.
  expect_equal(out$street_name, c("THE POINT CIRCUIT", "THE AVENUE"))
  expect_true(all(is.na(out$street_type)))
})

test_that("matching signatures are deduplicated then fanned out", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- rep("15 Range Rd, Brisbane QLD 4000", 100L)
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)
  expect_equal(out$input_id, seq_along(x))
  expect_true(all(out$address_detail_pid == "RANGE"))
})

test_that("locality candidates retain state and aliases remain filterable", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  state_match <- gnaf_match(
    "10 Main Rd, Springfield NSW", con, cache = FALSE, verbose = FALSE
  )
  expect_equal(state_match$address_detail_pid, "NSW")

  alias_match <- gnaf_match(
    "10 Old Rd, Brisbane QLD 4000", con,
    alias_types = "STREET:SYN", cache = FALSE, verbose = FALSE
  )
  expect_equal(alias_match$address_detail_pid, "ALIAS")

  default_alias_match <- gnaf_match(
    "10 Old Rd, Brisbane QLD 4000", con,
    cache = FALSE, verbose = FALSE
  )
  expect_equal(default_alias_match$address_detail_pid, "ALIAS")
})

test_that("max_results greater than one bypasses the one-result cache", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match(
    "10 Smith St, St Lucia QLD 4067", con,
    max_results = 2L, cache = TRUE, verbose = FALSE
  )
  expect_equal(nrow(out), 2L)
  expect_setequal(out$address_detail_pid, c("A", "A2"))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM gnaf_match_cache")$n, 0)
})

test_that("legacy cache rows are ignored and replaced with the current version", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  input <- "15 Range Rd, Brisbane QLD 4000"
  key <- gnafr:::.standardise_input(address_parse(input))
  DBI::dbExecute(con, sprintf(
    "INSERT INTO gnaf_match_cache
       (input_standardised, address_detail_pid, total_score, algorithm_version)
     VALUES ('%s', 'A2', 80, 1)", key
  ))

  out <- gnaf_match(input, con, min_score = 90L, cache_threshold = 90L, verbose = FALSE)
  expect_equal(out$address_detail_pid, "RANGE")
  cached <- DBI::dbGetQuery(con, "
    SELECT algorithm_version, total_score FROM gnaf_match_cache
  ")
  expect_equal(cached$algorithm_version, gnafr:::.CACHE_ALGORITHM_VERSION)
  expect_gte(cached$total_score, 90L)
})

test_that("address mutations invalidate cached matches", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  invisible(gnaf_match(
    "15 Range Rd, Brisbane QLD 4000", con, cache_threshold = 0L, verbose = FALSE
  ))
  expect_gt(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM gnaf_match_cache")$n, 0)

  extra <- fixture_rows()[1L]
  extra[, `:=`(
    address_detail_pid = "NEW", address_label = "1 NEW ROAD, BRISBANE QLD 4000",
    number_first = 1L, flat_type = NA_character_, flat_number = NA_character_,
    level_type = NA_character_, level_number = NA_character_, street_name = "NEW",
    street_type = "ROAD", locality_name = "BRISBANE", postcode = 4000L
  )]
  suppressMessages(gnaf_add(con, extra))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM gnaf_match_cache")$n, 0)
})

test_that("read-only connections silently skip cache writes", {
  path <- tempfile(fileext = ".duckdb")
  con <- new_fixture_connection(path)
  gnaf_disconnect(con)
  on.exit(unlink(path), add = TRUE)

  read_only <- gnaf_connect(path, read_only = TRUE)
  on.exit(gnaf_disconnect(read_only), add = TRUE)
  expect_no_error(gnaf_match(
    "15 Range Rd, Brisbane QLD 4000", read_only,
    cache = TRUE, verbose = FALSE
  ))
})

test_that("con-first compatibility order warns for one cycle", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_warning(
    out <- gnaf_match(con, "15 Range Rd, Brisbane QLD 4000",
                      cache = FALSE, verbose = FALSE),
    "deprecated"
  )
  expect_equal(out$address_detail_pid, "RANGE")
})

test_that("exact labels still return requested alternative matches", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match("10 SMITH STREET, ST LUCIA QLD 4067", con,
                    max_results = 2L, cache = FALSE, verbose = FALSE)
  expect_equal(nrow(out), 2L)
  expect_equal(out$address_detail_pid, c("A2", "A"))
})

test_that("custom-excluded matches do not populate the shared default cache", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses SELECT * FROM custom_addresses WHERE address_detail_pid = 'A'")
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET source = 'gnaf'")
  input <- "10 Smith St, St Lucia QLD 4067"
  out <- gnaf_match(input, con, include_custom = FALSE,
                    cache_threshold = 0, verbose = FALSE)
  expect_equal(out$address_detail_pid, "A")
  expect_equal(gnaf_cache_status(con)$rows, 0)
  cached <- gnaf_match(input, con, verbose = FALSE)
  uncached <- gnaf_match(input, con, cache = FALSE, verbose = FALSE)
  expect_equal(cached$address_detail_pid, uncached$address_detail_pid)
  expect_equal(cached$address_detail_pid, "A2")
})

test_that("street-only fallback respects alias exclusions", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses
    (address_detail_pid, street_name, street_type, locality_name, state, postcode, source, alias_type)
    VALUES ('SO', 'SMITH', 'ROAD', 'BRISBANE', 'QLD', 4000, 'gnaf', 'street_only')")
  included <- gnaf_match("Smith Rd, Brisbane QLD 4000", con,
    street_only_fallback = TRUE, cache = FALSE, verbose = FALSE)
  excluded <- gnaf_match("Smith Rd, Brisbane QLD 4000", con,
    include_aliases = FALSE, street_only_fallback = TRUE, cache = FALSE, verbose = FALSE)
  expect_true(included$matched)
  expect_false(excluded$matched)
})

test_that("street-number-relaxed fallback finds the real street when its number isn't in GNAF", {
  # Reported bug: the correct street exists in GNAF, just not at the input's
  # exact number. Every path before this fallback blocks candidates by number
  # before street name is ever scored, so a coincidentally-numbered but wrong
  # street (sharing only one word) used to win instead.
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = c("WILLIAM_REAL", "HICKEY_DECOY"),
    address_label = c("23 WILLIAM STREET, PORTSMITH QLD 4870",
                      "61 WILLIAM HICKEY STREET, REDLYNCH QLD 4870"),
    number_first = c(23L, 61L),
    street_name = c("WILLIAM", "WILLIAM HICKEY"), street_type = "STREET",
    locality_name = c("PORTSMITH", "REDLYNCH"), state = "QLD", postcode = 4870L
  )))
  input <- "61 William Street, Portsmith QLD 4870"

  fixed <- gnaf_match(input, con, cache = FALSE, verbose = FALSE)
  expect_identical(fixed$address_detail_pid, "WILLIAM_REAL")
  expect_identical(fixed$score_street_name,
                   as.integer(round(gnafr:::.default_match_weights()$street_name)))
  expect_identical(fixed$score_number, 0L)

  # The flag must actually gate the new behaviour, not just be inert. Without
  # it the decoy is still the only candidate retrieved; its number and unit
  # credit is now scaled down by the street mismatch, so it falls below the
  # default min_score and is only visible with the cutoff lowered.
  old_behaviour <- gnaf_match(input, con, street_number_fallback = FALSE,
                              min_score = 0L, cache = FALSE, verbose = FALSE)
  expect_identical(old_behaviour$address_detail_pid, "HICKEY_DECOY")
  expect_lt(old_behaviour$total_score, fixed$total_score)

  # An exact-number match must resolve without the new path changing anything.
  exact <- gnaf_match("23 William Street, Portsmith QLD 4870", con,
                      cache = FALSE, verbose = FALSE)
  expect_identical(exact$address_detail_pid, "WILLIAM_REAL")
  expect_identical(exact$total_score, 100L)
})

test_that("street-number-relaxed fallback respects alias exclusions", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses
    (address_detail_pid, number_first, street_name, street_type, locality_name, state, postcode, source, alias_type)
    VALUES ('SNR', 12, 'SMITH', 'ROAD', 'BRISBANE', 'QLD', 4000, 'gnaf', 'street_only')")
  included <- gnaf_match("99 Smith Rd, Brisbane QLD 4000", con, cache = FALSE, verbose = FALSE)
  excluded <- gnaf_match("99 Smith Rd, Brisbane QLD 4000", con,
    include_aliases = FALSE, cache = FALSE, verbose = FALSE)
  expect_true(included$matched)
  expect_false(excluded$matched)
})

test_that("street-number-relaxed fallback resolves inputs street-only fallback needs a prerequisite build for", {
  # The correct street exists only at a distant number, and no decoy exists
  # anywhere - previously this needed street_only_fallback = TRUE *and* a
  # separate gnaf_build_street_aliases() run; now it resolves by default.
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = "FAR", address_label = "300 QUEEN STREET, BRISBANE QLD 4000",
    number_first = 300L, street_name = "QUEEN", street_type = "STREET",
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L
  )))
  out <- gnaf_match("12 Queen Street, Brisbane QLD 4000", con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, "FAR")
  expect_true(out$matched)
})

test_that("input ranges retrieve interior numbers in postcode, state and locality paths", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  rows <- fixture_rows()[4L][rep(1L, 3L)]
  rows[, `:=`(address_detail_pid = c("INTERIOR", "OVERLAP", "OUTSIDE"),
              address_label = c("12 RANGE ROAD, BRISBANE QLD 4000",
                                "18-25 RANGE ROAD, BRISBANE QLD 4000",
                                "30 RANGE ROAD, BRISBANE QLD 4000"),
              number_first = c(12L, 18L, 30L), number_last = c(NA_integer_, 25L, NA_integer_))]
  suppressMessages(gnaf_add(con, rows))
  # With no postcode and no number agreement, the real street can earn at most
  # suburb + street + type + flat, which is under the default cutoff of 60.
  out <- gnaf_match(c("10-20 Range Rd, Brisbane QLD 4000",
                      "10-20 Range Rd, Brisbane QLD",
                      "10-20 Range Rd, Brisbane QLD 4999"),
                    con, max_results = 5L, min_score = 50L, cache = FALSE, verbose = FALSE)
  for (id in 1:3) {
    matched <- out[input_id == id]
    # "QLD" (a same-postcode fixture row with an unrelated street and
    # suburb - MAIN/SPRINGFIELD vs the input's RANGE/BRISBANE) used to
    # squeak past min_score as a spare-slot filler; the reshaped
    # score_street_name/score_suburb (see .component_similarity_factor())
    # now correctly keeps a merely-coincidental postcode match out.
    #
    # id 2 (no postcode at all) additionally surfaces "OUTSIDE" (30 Range
    # Road - the same real street, just outside the requested 10-20 range):
    # with no postcode to anchor on, the street-number-relaxed fallback
    # (see .match_street_number_relaxed_duckdb()) searches the whole state
    # for that street name, and with max_results = 5 there's room for it.
    # It's a genuine address on the correct street, correctly ranked last
    # via its honest score_number = 0.
    expected_pids <- c("RANGE", "INTERIOR", "OVERLAP", if (id == 2L) "OUTSIDE")
    expected_numbers <- as.integer(round(
      gnafr:::.default_match_weights()$number * c(1, 0.5, 0.3, if (id == 2L) 0)
    ))
    expect_equal(matched$address_detail_pid, expected_pids)
    expect_equal(matched$score_number, expected_numbers)
  }
})

test_that("direction and suffixed unit numbers determine the winning candidate", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table(
    address_detail_pid = c("A_WRONG_SUFFIX", "B_WRONG_DIRECTION", "Z_CORRECT"),
    address_label = c("UNIT 2 10B MAIN ROAD NORTH, BRISBANE QLD 4000",
                      "UNIT 2 10A MAIN ROAD SOUTH, BRISBANE QLD 4000",
                      "UNIT 2 10A MAIN ROAD NORTH, BRISBANE QLD 4000"),
    number_first = 10L, flat_type = "UNIT", flat_number = "2",
    street_name = "MAIN", street_type = "ROAD", street_suffix = c("N", "S", "N"),
    locality_name = "BRISBANE", state = "QLD", postcode = 4000L
  )
  suppressMessages(gnaf_add(con, rows))
  out <- gnaf_match(c("Unit 2 10A Main Rd North, Brisbane QLD 4000",
                      rows$address_label[3L], "Unit 2 10A Main Rd N, Brisbane QLD 4000"),
                    con, cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid, rep("Z_CORRECT", 3L))
  expect_equal(out$total_score, rep(100L, 3L))

  DBI::dbExecute(con, "UPDATE custom_addresses SET number_first = NULL WHERE address_detail_pid = 'Z_CORRECT'")
  out <- gnaf_match("Unit 2 10A Main Rd North, Brisbane QLD", con,
                    cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid, "Z_CORRECT")
  expect_equal(out$score_number, as.integer(round(gnafr:::.default_match_weights()$number)))
})

test_that("matching units retain credit when level information is incomplete", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  rows <- fixture_rows()[1L][rep(1L, 3L)]
  rows[, `:=`(address_detail_pid = c("Z_MISSING_LEVEL", "B_WRONG_LEVEL", "C_WRONG_UNIT"),
              address_label = c("UNIT 2 10 SMITH STREET, ST LUCIA QLD 4067",
                                "UNIT 2 LEVEL 4 10 SMITH STREET, ST LUCIA QLD 4067",
                                "UNIT 9 LEVEL 3 10 SMITH STREET, ST LUCIA QLD 4067"),
              flat_number = c("2", "2", "9"), level_number = c(NA, "4", "3"))]
  suppressMessages(gnaf_add(con, rows))
  out <- gnaf_match("Apartment 2 Level 3 10 Smith St, St Lucia QLD 4067",
                    con, max_results = 5L, cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid,
               c("A", "Z_MISSING_LEVEL", "B_WRONG_LEVEL", "A2", "C_WRONG_UNIT"))
  expect_equal(out$score_flat, as.integer(round(
    gnafr:::.default_match_weights()$flat * c(1, 0.8, 0.6, 0.5, 0.4)
  )))
})

test_that("locality fallback respects custom component weights", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table(address_detail_pid = c("WRONG", "CORRECT"),
                     number_first = 10L, street_name = "MAIN", street_type = "ROAD",
                     locality_name = c("BUNDABERG", "BRISBANE"), state = "QLD",
                     postcode = c(4000L, 4001L))
  suppressMessages(gnaf_add(con, rows))
  out <- gnaf_match("10 Main Rd, Brisbane QLD 4000", con,
                    weights = list(postcode = 20, suburb = 40, street_name = 15,
                                   street_type = 10, number = 10, flat = 5),
                    cache = FALSE, verbose = FALSE)
  expect_equal(out$address_detail_pid, "CORRECT")
  expect_equal(out$total_score, 94L)
})

# ---- Wrong street sharing the number/unit vs the right street at another number ----

lag_street_row <- function(pid, number, street, flat = NA_character_) {
  data.table(
    address_detail_pid = pid,
    address_label = sprintf("%s%d %s STREET, WEST END QLD 4101",
                            if (is.na(flat)) "" else sprintf("UNIT %s ", flat), number, street),
    number_first = as.integer(number),
    flat_type = if (is.na(flat)) NA_character_ else "UNIT", flat_number = flat,
    street_name = street, street_type = "STREET",
    locality_name = "WEST END", state = "QLD", postcode = 4101L
  )
}

test_that("a wrong street sharing the number and unit does not beat the right street at another number", {
  # GNAF lag: 12 Smith Street isn't in GNAF yet, but Smith Street is, while
  # Jones Street in the same suburb has a 12 (and a unit 5).
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  suppressMessages(gnaf_add(con, rbindlist(list(
    lag_street_row("SMITH_2", 2L, "SMITH"), lag_street_row("SMITH_8", 8L, "SMITH"),
    lag_street_row("SMITH_30", 30L, "SMITH"),
    lag_street_row("JONES_12", 12L, "JONES"),
    lag_street_row("JONES_12_5", 12L, "JONES", flat = "5")
  ))))

  out <- gnaf_match(c("12 Smith Street, West End QLD 4101",
                      "Unit 5, 12 Smith Street, West End QLD 4101"),
                    con, min_score = 50L, cache = FALSE, verbose = FALSE)
  # The right street wins, at the nearest real house number (8, not 2 or 30).
  expect_identical(out$address_detail_pid, c("SMITH_8", "SMITH_8"))
  expect_identical(out$score_number, c(0L, 0L))

  # The decoys are still candidates, but far behind: their number and unit
  # credit is scaled by the street mismatch.
  all <- gnaf_match("Unit 5, 12 Smith Street, West End QLD 4101", con,
                    max_results = 10L, min_score = 0L, cache = FALSE, verbose = FALSE)
  expect_identical(all$street_name[1:3], rep("SMITH", 3L))
  jones <- all[street_name == "JONES"]
  expect_gt(nrow(jones), 0L)
  expect_true(all(jones$score_number <= 3L))
  expect_true(all(jones$total_score < min(all[street_name == "SMITH", total_score])))

  # Candidates on the right street are ordered by nearness to the number asked for.
  ordered <- gnaf_match("12 Smith Street, West End QLD 4101", con,
                        max_results = 3L, min_score = 50L, cache = FALSE, verbose = FALSE)
  expect_identical(ordered$address_detail_pid, c("SMITH_8", "SMITH_2", "SMITH_30"))

  # A number that does exist is unaffected.
  exact <- gnaf_match("8 Smith Street, West End QLD 4101", con, cache = FALSE, verbose = FALSE)
  expect_identical(exact$address_detail_pid, "SMITH_8")
  expect_identical(exact$total_score, 100L)
  expect_identical(exact$match_basis, "exact_components")
})

test_that("equally scored candidates are ordered by nearest house number, not by PID", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  # The far house has the lower PID, so a PID tie-break would return it first.
  suppressMessages(gnaf_add(con, rbindlist(list(
    lag_street_row("A_FAR", 300L, "SMITH"), lag_street_row("B_NEAR", 10L, "SMITH")
  ))))
  input <- "12 Smith Street, West End QLD 4101"
  both <- gnaf_match(input, con, max_results = 2L, cache = FALSE, verbose = FALSE)
  expect_identical(both$address_detail_pid, c("B_NEAR", "A_FAR"))
  expect_identical(both$total_score[1L], both$total_score[2L])
  one <- gnaf_match(input, con, max_results = 1L, cache = FALSE, verbose = FALSE)
  expect_identical(one$address_detail_pid, "B_NEAR")
  expect_false("number_distance" %in% names(both))
})

# ---------------------------------------------------------------------------
# address_detail_pid: deterministic lookup
# ---------------------------------------------------------------------------

test_that("a supplied address_detail_pid is resolved deterministically", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  out <- gnaf_match(address_detail_pid = c("A", "LOT"), con = con,
                    cache = FALSE, verbose = FALSE)
  expect_identical(nrow(out), 2L)
  expect_identical(out$address_detail_pid, c("A", "LOT"))
  expect_true(all(out$matched))
  expect_identical(unique(out$match_basis), "address_detail_pid")
  expect_identical(unique(out$match_status), "matched")
  expect_identical(out$total_score, c(100L, 100L))
  expect_identical(out$match_rank, c(1L, 1L))
  # The row returned is the named row, in full.
  expect_identical(out$address_label[[1L]],
                   "UNIT 2 LEVEL 3 10 SMITH STREET, ST LUCIA QLD 4067")
  expect_identical(out$locality_name[[2L]], "WESTBROOK")
  # With no address text, input_raw echoes what the caller supplied.
  expect_identical(out$input_raw, c("A", "LOT"))
})

test_that("address_detail_pid and addresses are row-parallel", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  out <- gnaf_match(
    c("10 Smith Street, St Lucia QLD 4067", NA, "10 Main Road, Springfield QLD 4000"),
    con, address_detail_pid = c(NA, "LOT", NA), cache = FALSE, verbose = FALSE
  )
  expect_identical(nrow(out), 3L)
  expect_identical(out[input_id == 2L]$match_basis, "address_detail_pid")
  expect_identical(out[input_id == 2L]$address_detail_pid, "LOT")
  # That row had no address text, so input_raw echoes the PID instead.
  expect_identical(out[input_id == 2L]$input_raw, "LOT")
  # Its neighbours still go through the ordinary pipeline.
  expect_true(all(out[input_id != 2L]$match_basis != "address_detail_pid"))
  expect_true(all(out[input_id != 2L]$matched))
  expect_identical(out[input_id == 3L]$address_detail_pid, "QLD")
})

test_that("an explicit address_detail_pid outranks the address text", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # The text names A2; the PID names an entirely different address.
  out <- gnaf_match("10 Smith Street, St Lucia QLD 4067", con,
                    address_detail_pid = "LOT", cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, "LOT")
  expect_identical(out$match_basis, "address_detail_pid")
  expect_identical(out$input_raw, "10 Smith Street, St Lucia QLD 4067")
})

test_that("an unknown address_detail_pid reports pid_not_found", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # Nothing else to go on: unmatched, with the PID named as the reason.
  alone <- gnaf_match(address_detail_pid = "NO_SUCH_PID", con = con,
                      cache = FALSE, verbose = FALSE)
  expect_identical(nrow(alone), 1L)
  expect_false(alone$matched)
  expect_identical(alone$match_status, "pid_not_found")
  expect_true(is.na(alone$address_detail_pid))

  # With address text to fall back on, the ordinary pipeline still answers.
  fell_through <- gnaf_match("10 Smith Street, St Lucia QLD 4067", con,
                             address_detail_pid = "NO_SUCH_PID",
                             cache = FALSE, verbose = FALSE)
  expect_true(fell_through$matched)
  expect_false(identical(fell_through$match_basis, "address_detail_pid"))
  expect_identical(fell_through$match_status, "matched")
})

test_that("address_detail_pid resolves alias rows and ignores alias filters", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  out <- gnaf_match(address_detail_pid = "ALIAS", con = con,
                    include_aliases = FALSE, cache = FALSE, verbose = FALSE)
  expect_true(out$matched)
  expect_identical(out$address_detail_pid, "ALIAS")
  expect_identical(out$alias_type, "STREET:SYN")
})

test_that("address_detail_pid validates its length and type", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # Length 1 recycles across every input.
  recycled <- gnaf_match(c(NA, NA), con, address_detail_pid = "A",
                         cache = FALSE, verbose = FALSE)
  expect_identical(nrow(recycled), 2L)
  expect_identical(recycled$address_detail_pid, c("A", "A"))

  expect_error(
    gnaf_match(c("a", "b", "c"), con, address_detail_pid = c("A", "LOT"),
               verbose = FALSE),
    "must be length 1 or the same length", fixed = TRUE
  )
  expect_error(gnaf_match(address_detail_pid = 123, con = con, verbose = FALSE),
               "must be a non-empty character vector", fixed = TRUE)
  expect_error(gnaf_match(con = con, verbose = FALSE),
               "'address_detail_pid' must be supplied", fixed = TRUE)
})

test_that("a PID match skips parsing, scoring and the cache", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # Deliberately unparseable text alongside a PID: the PID still answers, which
  # it could not do if the row had to be parsed first.
  out <- gnaf_match("!!! not an address !!!", con, address_detail_pid = "A",
                    cache = TRUE, verbose = FALSE)
  expect_identical(out$address_detail_pid, "A")
  expect_identical(out$match_basis, "address_detail_pid")
  # Nothing about a deterministic lookup belongs in the score cache.
  cached <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_match_cache")$n
  expect_identical(as.integer(cached), 0L)
})

test_that("the deprecated gnaf_match(con, addresses) order still works", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # `addresses` now defaults to NULL for PID-only calls, so the argument-order
  # shim has to keep working off the connection check rather than a missing arg.
  expect_warning(
    out <- gnaf_match(con, "10 Smith Street, St Lucia QLD 4067",
                      cache = FALSE, verbose = FALSE),
    "deprecated"
  )
  expect_true(out$matched)
  expect_identical(out$address_detail_pid, "A2")
})

test_that("a blank-street_type street is found when GNAF has no such number", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  # GNAF leaves the type word inside street_name on these rows, so the
  # backfill index splits them into THE POINT + CIRCUIT for scoring. The
  # retrieval joins have to compare against that split too: joining on the raw
  # street_name tests "THE POINT CIRCUIT" against parsed "THE POINT", which can
  # never be equal, leaving the street unreachable by the street-name paths.
  rows <- data.table(
    address_detail_pid = c("CIRCUIT_8807", "OTHER_15"),
    address_label = c("8807 THE POINT CIRCUIT, HOPE ISLAND QLD 4212",
                      "15 BOTANICA DRIVE, HOPE ISLAND QLD 4212"),
    number_first = c(8807L, 15L),
    street_name = c("THE POINT CIRCUIT", "BOTANICA"),
    street_type = c(NA_character_, "DRIVE"),
    locality_name = "HOPE ISLAND",
    state = "QLD",
    postcode = 4212L
  )
  suppressMessages(gnaf_add(con, rows))

  # Number 15 is not on The Point Circuit in this database, so only the
  # street-number-relaxed path can answer it. It must still name that street
  # rather than the unrelated address that happens to be at number 15.
  out <- gnaf_match("15 The Point Circuit, Hope Island QLD 4212", con,
                    cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, "CIRCUIT_8807")
  # The backfilled split is used for retrieval and scoring only: the row is
  # reported with the components GNAF actually stores, as documented on
  # gnaf_rebuild_street_type_index().
  expect_identical(out$street_name, "THE POINT CIRCUIT")
  expect_true(is.na(out$street_type))
  # The street name agreed exactly once compared like with like, so this is a
  # real match rather than a weak fuzzy one.
  expect_gt(out$score_street_name, 0L)
})

test_that("a custom address is still matched when an exact-label index exists", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(data.table(
    address_detail_pid = "G1",
    address_label = "5 MAIN STREET, KEPERRA QLD 4054",
    number_first = 5L, street_name = "MAIN", street_type = "STREET",
    locality_name = "KEPERRA", state = "QLD", postcode = 4054L,
    source = "gnaf")))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_exact_index(con)

  # No address_label, which gnaf_add() allows - so nothing about this row can
  # be compared against the index's keys.
  suppressMessages(gnaf_add(con, data.table(
    address_detail_pid = "C1", number_first = 5L, street_name = "MAIN",
    street_type = "STREET", locality_name = "KEPERRA", state = "QLD",
    postcode = 4054L)))

  # Answering from the index would hand back G1 at a perfect score and retire
  # the input, so the custom row would never be retrieved by any later path.
  out <- gnaf_match("5 MAIN STREET, KEPERRA QLD 4054", con,
                    max_results = 2L, cache = FALSE, verbose = FALSE)
  expect_true("C1" %in% out$address_detail_pid)

  # Excluding custom addresses puts the fast path back in play.
  out_gnaf <- gnaf_match("5 MAIN STREET, KEPERRA QLD 4054", con,
                         include_custom = FALSE, cache = FALSE, verbose = FALSE)
  expect_identical(out_gnaf$address_detail_pid, "G1")
})

test_that("an input whose candidates all score under min_score reports below_min_score", {
  con <- new_fixture_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)

  # SMITH STREET exists in 4067, but not number 99: candidates are scored and
  # all fall short of 95.
  short <- gnaf_match("99 SMITH STREET, ST LUCIA QLD 4067", con,
                      min_score = 95L, cache = FALSE, verbose = FALSE)
  expect_false(short$matched)
  expect_identical(short$match_status, "below_min_score")

  # Nothing at all in that postcode.
  none <- gnaf_match("99 SMITH STREET, NOWHERE QLD 4999", con,
                     min_score = 95L, locality_fallback = FALSE,
                     cache = FALSE, verbose = FALSE)
  expect_false(none$matched)
  expect_identical(none$match_status, "no_candidate")

  # Results that pass are unchanged by the extra diagnostic row.
  ok <- gnaf_match("10 SMITH STREET, ST LUCIA QLD 4067", con,
                   cache = FALSE, verbose = FALSE)
  expect_identical(ok$match_status, "matched")
  expect_identical(ok$address_detail_pid, "A2")
})
