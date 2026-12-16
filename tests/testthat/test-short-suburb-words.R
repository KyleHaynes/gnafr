# A short word in a suburb that stands for several words: EST is ESTATE, or
# EAST, WEST or NEST with a letter missing (EC-017, #66). Without a comma the
# parser used to read EST as the street type ESTATE (no G-NAF street has it),
# and nothing matched.

short_word_db <- function() {
  row <- function(pid, label, number, street, type, locality, postcode, lon, lat) {
    data.table::data.table(address_detail_pid = pid, address_label = label, number_first = number,
      street_name = street, street_type = type, locality_name = locality, state = "QLD",
      postcode = postcode, longitude = lon, latitude = lat, source = "gnaf")
  }
  rows <- data.table::rbindlist(list(
    row("BE", "57 GOVERNMENT STREET, BURPENGARY EAST QLD 4508", 57L, "GOVERNMENT", "STREET", "BURPENGARY EAST", 4508L, 153.0, -27.1),
    row("RE", "52 BROOKS STREET, RAILWAY ESTATE QLD 4810", 52L, "BROOKS", "STREET", "RAILWAY ESTATE", 4810L, 146.8, -19.3),
    row("CN", "12 CHURCH STREET, CROWS NEST QLD 4355", 12L, "CHURCH", "STREET", "CROWS NEST", 4355L, 152.1, -27.3),
    # The same number and street in an EAST and a WEST suburb, apart: EST
    # cannot say which.
    row("QE", "38 QUAY STREET, TOWNA EAST QLD 4670", 38L, "QUAY", "STREET", "TOWNA EAST", 4670L, 152.30, -24.80),
    row("QW", "38 QUAY STREET, TOWNA WEST QLD 4670", 38L, "QUAY", "STREET", "TOWNA WEST", 4670L, 152.20, -24.90),
    # Only the WEST suburb has this street.
    row("HW", "4 HILL STREET, TOWNA WEST QLD 4670", 4L, "HILL", "STREET", "TOWNA WEST", 4670L, 152.21, -24.91),
    row("TN", "12 OAK ROAD, TOWNB NORTH QLD 4670", 12L, "OAK", "ROAD", "TOWNB NORTH", 4670L, 152.30, -24.80),
    row("TS", "12 OAK ROAD, TOWNB SOUTH QLD 4670", 12L, "OAK", "ROAD", "TOWNB SOUTH", 4670L, 152.20, -24.90),
    row("LN", "25 KING STREET, TOWNC N QLD 4670", 25L, "KING", "STREET", "TOWNC N", 4670L, 152.21, -24.91),
    row("LF", "25 KING STREET, TOWNC NORTH QLD 4670", 25L, "KING", "STREET", "TOWNC NORTH", 4670L, 152.29, -24.99)))
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

short_word_match <- function(con, x) {
  gnaf_match(x, con, max_results = 1L, cache = FALSE, verbose = FALSE)[match(seq_along(x), input_id)]
}

test_that("EST is read as the one suburb word that fits: EAST, ESTATE or NEST", {
  con <- short_word_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- short_word_match(con, c("57 GOVERNMENT STREET BURPENGARY EST QLD 4508",
                                 "57 GOVERNMENT ST BURPENGARY EST 4508",
                                 "57 GOVERNMENT STREET, BURPENGARY EST QLD 4508",
                                 "52 BROOKS STREET RAILWAY EST QLD 4810",
                                 "12 CHURCH STREET CROWS EST QLD 4355",
                                 "4 HILL STREET TOWNA EST QLD 4670"))
  expect_identical(out$address_detail_pid, c("BE", "BE", "BE", "RE", "CN", "HW"))
  expect_identical(out$in_locality, c("BURPENGARY EAST", "BURPENGARY EAST", "BURPENGARY EAST", "RAILWAY ESTATE",
                                      "CROWS NEST", "TOWNA WEST"))
  expect_true(all(out$action %in% c("accept", "accept_with_changes")))
})

test_that("EST that fits two suburbs is not accepted as either", {
  con <- short_word_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match("38 QUAY STREET TOWNA EST QLD 4670", con, max_results = 3L, cache = FALSE, verbose = FALSE)
  expect_setequal(out$address_detail_pid[1:2], c("QE", "QW"))
  expect_true(all(out$action == "review"))
})

test_that("a suburb written in full, and the controls, are unchanged", {
  con <- short_word_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- short_word_match(con, c("57 GOVERNMENT STREET BURPENGARY EAST QLD 4508",
                                 "38 QUAY STREET, TOWNA WEST QLD 4670",
                                 "52 BROOKS STREET, RAILWAY ESTATE QLD 4810"))
  expect_identical(out$address_detail_pid, c("BE", "QW", "RE"))
  expect_true(all(out$action == "accept"))
})

test_that("a trailing compass initial is expanded with address evidence (EC-018)", {
  con <- short_word_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- c("57 Government Street Burpengary E QLD 4508",
    "38 Quay St, Towna E. QLD 4670", "38 Quay St, Towna W QLD 4670",
    "12 Oak Rd Townb N 4670", "12 Oak Rd Townb S QLD 4670",
    "25 King St, Townc N QLD 4670", "38 Quay St, Towna East QLD 4670")
  out <- short_word_match(con, x)
  expect_identical(out$address_detail_pid, c("BE", "QE", "QW", "TN", "TS", "LN", "QE"))
  expect_identical(out$in_locality,
    c("BURPENGARY EAST", "TOWNA EAST", "TOWNA WEST", "TOWNB NORTH", "TOWNB SOUTH", "TOWNC N", "TOWNA EAST"))
  expect_true(all(out$action == "accept"))

  x <- c("12 Oak Rd Townb E QLD 4670", "39 Quay St Towna E QLD 4670",
    "38 Quay St Towna E QLD 4000", "38A Quay St Towna E QLD 4670")
  p <- address_parse(x)
  .repair_locality_short_word(con, p)
  expect_identical(p$in_locality, c("TOWNB E", "TOWNA E", "TOWNA E", "TOWNA E"))
  held <- short_word_match(con, x)
  expect_false(any(held$action %in% "accept"))
})

test_that("a written state can support a suburb initial without a postcode (EC-018)", {
  con <- short_word_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- c("57 Government St Burpengary E QLD", "38 Quay St, Towna E. QLD",
    "38 Quay St, Towna W QLD", "12 Oak Rd Townb S QLD", "25 King St, Townc N QLD")
  out <- short_word_match(con, x)
  expect_identical(out$address_detail_pid, c("BE", "QE", "QW", "TS", "LN"))
  expect_identical(out$in_locality, c("BURPENGARY EAST", "TOWNA EAST", "TOWNA WEST", "TOWNB SOUTH", "TOWNC N"))
  expect_true(all(is.na(out$in_postcode)))
  expect_true(all(out$action == "accept"))

  negatives <- c("39 Quay St Towna E QLD", "38 Quay St Towna E NSW", "38A Quay St Towna E QLD")
  p <- address_parse(c(negatives, "38 Quay St, Towna E"))
  .repair_locality_short_word(con, p)
  expect_identical(p$in_locality, rep("TOWNA E", 4L))
  held <- short_word_match(con, negatives)
  expect_false(any(held$action %in% c("accept", "accept_with_changes")))

  # The same expanded locality and address can occur in two postcodes.
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses
    SELECT * REPLACE ('QE2' AS address_detail_pid, 4699 AS postcode,
      '38 QUAY STREET, TOWNA EAST QLD 4699' AS address_label, 153.2 AS longitude)
    FROM gnaf_addresses WHERE address_detail_pid = 'QE'")
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  tied <- gnaf_match(x[2L], con, max_results = 3L, cache = FALSE, verbose = FALSE)
  expect_true(all(c("QE", "QE2") %in% tied$address_detail_pid))
  expect_false(any(tied$action %in% c("accept", "accept_with_changes")))
})
