library(data.table)

# Addresses built to show each way a confident answer can be wrong.
safety_rows <- function() {
  base <- data.table(
    address_detail_pid = c("P1", "B6", "F72", "SB1", "SB2", "D1", "D2", "D2A",
                           "BU4", "BA8", "H1", "H2"),
    address_label = c(
      "10 SMITH STREET, KEPERRA QLD 4054",
      "6 BRANCH ROAD, SOUTH JOHNSTONE QLD 4859",
      "72 FIG STREET, MORAYFIELD QLD 4506",
      # One address recorded twice, 41 km apart.
      "1 SAINT BEES STREET, ISISFORD QLD 4731",
      "1 ST BEES STREET, ISISFORD QLD 4731",
      # D2's alternative name is D1's label, 10 km away.
      "87 DROVER CRESCENT, FLAGSTONE QLD 4280",
      "87 DROVER CRESCENT, YARRABILBA QLD 4207",
      "87 DROVER CRESCENT, FLAGSTONE QLD 4280",
      # Burton Street has no number 8; Barton Street does.
      "4 BURTON STREET, HARRISTOWN QLD 4350",
      "8 BARTON STREET, HARRISTOWN QLD 4350",
      # One label twice, 2 km apart.
      "52 HINRICHSON ROAD, CLIFTON QLD 4361",
      "52 HINRICHSON ROAD, CLIFTON QLD 4361"),
    number_first = c(10L, 6L, 72L, 1L, 1L, 87L, 87L, 87L, 4L, 8L, 52L, 52L),
    street_name = c("SMITH", "BRANCH", "FIG", "SAINT BEES", "ST BEES", "DROVER", "DROVER",
                    "DROVER", "BURTON", "BARTON", "HINRICHSON", "HINRICHSON"),
    street_type = c("STREET", "ROAD", "STREET", "STREET", "STREET", "CRESCENT", "CRESCENT",
                    "CRESCENT", "STREET", "STREET", "ROAD", "ROAD"),
    locality_name = c("KEPERRA", "SOUTH JOHNSTONE", "MORAYFIELD", "ISISFORD", "ISISFORD",
                      "FLAGSTONE", "YARRABILBA", "FLAGSTONE", "HARRISTOWN", "HARRISTOWN",
                      "CLIFTON", "CLIFTON"),
    state = "QLD",
    postcode = c(4054L, 4859L, 4506L, 4731L, 4731L, 4280L, 4207L, 4280L, 4350L, 4350L,
                 4361L, 4361L),
    longitude = c(152.95, 146.0, 152.95, 144.44, 144.80, 152.95, 153.05, 153.05, 151.93,
                  151.94, 151.90, 151.92),
    latitude = c(-27.41, -17.6, -27.10, -24.26, -24.30, -27.79, -27.80, -27.80, -27.58,
                 -27.58, -27.93, -27.93),
    alias_type = c(NA, NA, NA, NA, NA, NA, NA, "LOCALITY:SYN", NA, NA, NA, NA),
    principal_pid = c(NA, NA, NA, NA, NA, NA, NA, "D2", NA, NA, NA, NA),
    source = "gnaf"
  )
  more <- data.table(
    address_detail_pid = c("AJ1", "AJ2", "MD1", "MD1B", "MD2", "MD2B", "LM1", "LM2"),
    address_label = c(
      # One address written with & and with AND, 2 km apart.
      "172 AUTON & JOHNSON ROAD, THE CAVES QLD 4702",
      "172 AUTON AND JOHNSON ROAD, THE CAVES QLD 4702",
      # Two addresses in different suburbs, written alike only in BOWEN, their
      # shared alternative suburb: MOUNT and MT, 6 km apart.
      "8491 COLLINSVILLE MOUNT DOUGLAS ROAD, COLLINSVILLE QLD 4804",
      "8491 COLLINSVILLE MOUNT DOUGLAS ROAD, BOWEN QLD 4804",
      "8491 COLLINSVILLE MT DOUGLAS ROAD, SPRINGLANDS QLD 4804",
      "8491 COLLINSVILLE MT DOUGLAS ROAD, BOWEN QLD 4804",
      # Lot 48 has no street number; number 48 is lot 17.
      "LOT 48 MAY STREET, WALLUMBILLA QLD 4428",
      "48 MAY STREET, WALLUMBILLA QLD 4428"),
    number_first = c(172L, 172L, 8491L, 8491L, 8491L, 8491L, NA, 48L),
    lot_number = c(NA, NA, NA, NA, "19", "19", "48", "17"),
    street_name = c("AUTON & JOHNSON", "AUTON AND JOHNSON", "COLLINSVILLE MOUNT DOUGLAS",
                    "COLLINSVILLE MOUNT DOUGLAS", "COLLINSVILLE MT DOUGLAS",
                    "COLLINSVILLE MT DOUGLAS", "MAY", "MAY"),
    street_type = c("ROAD", "ROAD", "ROAD", "ROAD", "ROAD", "ROAD", "STREET", "STREET"),
    locality_name = c("THE CAVES", "THE CAVES", "COLLINSVILLE", "BOWEN", "SPRINGLANDS", "BOWEN",
                      "WALLUMBILLA", "WALLUMBILLA"),
    state = "QLD",
    postcode = c(4702L, 4702L, 4804L, 4804L, 4804L, 4804L, 4428L, 4428L),
    longitude = c(150.464, 150.449, 147.826, 147.826, 147.768, 147.768, 149.1915, 149.1830),
    latitude = c(-23.176, -23.186, -20.552, -20.552, -20.561, -20.561, -26.5880, -26.5901),
    alias_type = c(NA, NA, NA, "LOCALITY:SYN", NA, "LOCALITY:SYN", NA, NA),
    principal_pid = c(NA, NA, NA, "MD1", NA, "MD2", NA, NA),
    source = "gnaf"
  )
  rbindlist(list(base, more), fill = TRUE)
}

safety_connection <- function(rows = safety_rows()) {
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_exact_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

safety_match <- function(x, con, ...) {
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE, locality_fallback = FALSE, ...)
  out[match_rank %in% 1L | !matched][!duplicated(input_id)]
}

test_that("written numbers are read as digit groups", {
  x <- gnafr:::.safety_numbers(c("UNIT H47A 356 BLUNDER RD, QLD4077", NA, "007/12-14 MAIN ST"))
  expect_identical(x[row == 1L, n], c("47", "356", "4077"))
  expect_identical(x[row == 3L, n], c("7", "12", "14"))
  expect_false(2L %in% x$row)
})

test_that("an address taken as written is still accepted", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match("10 SMITH STREET, KEPERRA QLD 4054", con)
  expect_identical(out$address_detail_pid, "P1")
  expect_identical(out$action, "accept")
  expect_true(is.na(out$action_reason))
})

test_that("a number the answer does not explain holds the match back", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match("LOT 1 6 BRANCH ROAD, SOUTH JOHNSTONE QLD 4859", con)
  expect_identical(out$address_detail_pid, "B6")
  expect_false(out$action %in% "accept")
  expect_match(out$action_reason, "You wrote 1, which is not part of this address")
})

test_that("a unit read as a level is not accepted unseen", {
  # The building has unit 4 and a level 9, but no unit 9.
  label <- "71-89 ADELAIDE STREET, BRISBANE CITY QLD 4000"
  rows <- data.table(
    address_detail_pid = c("A0", "AU4", "AL9"),
    address_label = c(label, paste("UNIT 4", label), paste("LEVEL 9", label)),
    number_first = 71L, number_last = 89L, street_name = "ADELAIDE", street_type = "STREET",
    locality_name = "BRISBANE CITY", state = "QLD", postcode = 4000L,
    flat_type = c(NA, "UNIT", NA), flat_number = c(NA, "4", NA),
    level_type = c(NA, NA, "LEVEL"), level_number = c(NA, NA, "9"),
    longitude = 153.03, latitude = -27.47, source = "gnaf")
  con <- safety_connection(rows)
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match(paste("UNIT 9", label), con)
  if (!identical(out$address_detail_pid, "AL9")) skip("not answered by the level here")
  expect_false(out$action %in% "accept")
  expect_match(out$action_reason, "You wrote unit 9; this address is level 9, not a unit")
  # The unit that exists is still accepted.
  expect_identical(safety_match(paste("UNIT 4", label), con)$action, "accept")
})

test_that("a postcode that was changed is not accepted unseen", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match("10 SMITH STREET, KEPERRA QLD 4000", con)
  expect_identical(out$address_detail_pid, "P1")
  expect_identical(out$action, "accept_with_changes")
  expect_match(out$action_reason, "postcode you wrote, 4000, was changed to 4054")
  # The checks can be turned off.
  old <- options(gnafr.accept_checks = FALSE)
  on.exit(options(old), add = TRUE)
  expect_identical(safety_match("10 SMITH STREET, KEPERRA QLD 4000", con)$action, "accept")
})

test_that("a street type read from another word is not accepted unseen", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  parsed <- address_parse("72 FIG TREE, MORAYFIELD QLD 4506")
  skip_if_not(identical(parsed$in_street_type, "STREET"), "the parser does not respell TREE")
  out <- safety_match("72 FIG TREE, MORAYFIELD QLD 4506", con)
  expect_false(out$action %in% "accept")
  expect_match(out$action_reason, "street type STREET is not written")
})

test_that("a one-letter fix to a real street is not accepted unseen", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match("8 BURTON STREET, HARRISTOWN QLD 4350", con)
  skip_if_not(identical(out$address_detail_pid, "BA8"), "no one-letter candidate came back")
  expect_identical(out$action, "review")
  expect_match(out$action_reason, "BURTON, is a real street in HARRISTOWN")
})

test_that("a real street is held back even after another note (#46)", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # The misspelt type adds its own note first; the real street must still count.
  out <- safety_match("8 BURTON STRET, HARRISTOWN QLD 4350", con)
  skip_if_not(identical(out$address_detail_pid, "BA8"), "no one-letter candidate came back")
  expect_identical(out$action, "review")
  expect_match(out$action_reason, "BURTON, is a real street in HARRISTOWN")
})

test_that("an address recorded twice far apart goes to review", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_true(gnafr:::.twins_usable(con))
  twins <- setDT(DBI::dbGetQuery(con, "SELECT * FROM gnaf_address_twins"))
  expect_setequal(twins[twin_kind == "record", address_detail_pid],
                  c("SB1", "SB2", "H1", "H2", "AJ1", "AJ2"))
  expect_setequal(twins[twin_kind == "alias", address_detail_pid], c("D1", "D2", "MD1", "MD2"))
  # Written alike only in the alternative suburbs.
  expect_identical(unique(twins[address_detail_pid %in% c("D1", "D2"), locality_name]), "FLAGSTONE")
  expect_identical(unique(twins[address_detail_pid %in% c("MD1", "MD2"), locality_name]), "BOWEN")

  out <- safety_match(c("1 ST BEES STREET, ISISFORD QLD 4731",
                        "87 DROVER CRESCENT, FLAGSTONE QLD 4280",
                        "52 HINRICHSON ROAD, CLIFTON QLD 4361"), con)
  expect_identical(out$action, rep("review", 3L))
  expect_match(out$action_reason[1], "G-NAF also has this address [0-9.]+ km away")
  expect_match(out$action_reason[2], "also written this way")
  # In its own suburb the address is not in doubt.
  expect_identical(safety_match("87 DROVER CRESCENT, YARRABILBA QLD 4207", con)$action, "accept")
  # Without the table the same answer is worked out for these addresses alone.
  DBI::dbExecute(con, "DROP TABLE gnaf_address_twins_meta")
  expect_false(gnafr:::.twins_usable(con))
  expect_identical(safety_match("1 ST BEES STREET, ISISFORD QLD 4731", con)$action, "review")
})

test_that("& and AND, MOUNT and MT in another suburb, are one address written twice", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match(c("172 Auton & Johnson Road, The Caves Qld 4702",
                        "172 AUTON AND JOHNSON RD, THE CAVES QLD 4702",
                        "8491 COLLINSVILLE MT DOUGLAS ROAD, BOWEN 4804 QLD",
                        "8491 COLLINSVILLE MOUNT DOUGLAS ROAD, BOWEN QLD 4804",
                        "8491 COLLINSVILLE MOUNT DOUGLAS ROAD, COLLINSVILLE QLD 4804"), con)
  expect_identical(out$action[1:4], rep("review", 4L))
  expect_match(out$action_reason[1:2], "G-NAF also has this address [0-9.]+ km away")
  expect_match(out$action_reason[3:4], "also written this way")
  # Only BOWEN is shared: in COLLINSVILLE there is one such address.
  expect_identical(out$address_detail_pid[5], "MD1")
  expect_identical(out$action[5], "accept")
  # Without the table the same answer is worked out for these addresses alone.
  DBI::dbExecute(con, "DROP TABLE gnaf_address_twins_meta")
  again <- safety_match(c("172 AUTON AND JOHNSON ROAD, THE CAVES QLD 4702",
                          "8491 COLLINSVILLE MT DOUGLAS ROAD, BOWEN QLD 4804",
                          "8491 COLLINSVILLE MT DOUGLAS ROAD, SPRINGLANDS QLD 4804"), con)
  expect_identical(again$action, c("review", "review", "accept"))
})

test_that("street names are compared without punctuation, & or long forms", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  x <- DBI::dbGetQuery(con, sprintf(
    "SELECT %s AS x FROM (VALUES ('MT. OSSA - SEAFORTH'), ('Mount Ossa-Seaforth'), ('AUTON&JOHNSON'),
       ('AUTON AND JOHNSON'), ('SAINT BEES'), ('O''REILLY'), ('MOUNTAIN')) t(n)",
    gnafr:::.twins_name_sql("n")))$x
  expect_identical(x, c("MT OSSA SEAFORTH", "MT OSSA SEAFORTH", "AUTON AND JOHNSON",
                        "AUTON AND JOHNSON", "ST BEES", "OREILLY", "MOUNTAIN"))
})

test_that("another building than the one written is not accepted unseen", {
  x <- data.table(input_raw = c("STUART CT 8 NICOL WAY", "MARSHALL COURT 8 NICOL WAY"),
                  number_first = 8L, in_building_name = c("STUART CT", "MARSHALL COURT"),
                  building_name = "MARSHALL COURT", code_building = c("conflict", "exact"))
  why <- gnafr:::.accept_safety_reasons(x)
  expect_match(why[1], "building name you wrote, STUART CT, was changed to MARSHALL COURT")
  expect_true(is.na(why[2]))
})

test_that("a lot read as a street number is not accepted unseen", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- safety_match(c("Lt 48 may Street, Wallumbilla Qld 4428",
                        "OLT 48 MAY ST, WALLUMBILLA QLD 4428",
                        "48 MAY STREET, WALLUMBILLA QLD 4428"), con)
  wrong <- out[address_detail_pid %in% "LM2" & input_id %in% 1:2]
  expect_false(any(wrong$action %in% "accept"))
  expect_match(wrong$action_reason, "looks like a lot number; in this address 48 is not the lot")
  expect_identical(out$address_detail_pid[3], "LM2")
  expect_identical(out$action[3], "accept")

  x <- data.table(input_raw = c("LTO 19 FIR ST", "LOT 19 FIR ST", "LOT 5 19 FIR ST", "19 FIR ST"),
                  number_first = 19L, lot_number = c(NA, "19", "5", NA))
  why <- gnafr:::.accept_safety_reasons(x)
  expect_match(why[1], "You wrote LTO 19")
  expect_true(is.na(why[2]))
  expect_false(grepl("lot number", why[3]))
  expect_true(is.na(why[4]))
})

test_that("every match row has an action_reason column", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match(c("10 SMITH STREET, KEPERRA QLD 4054", "NOWHERE AT ALL"), con,
                    cache = FALSE, verbose = FALSE)
  expect_true("action_reason" %in% names(out))
  expect_true(all(is.na(out[matched == FALSE, action_reason])))
})

test_that("the lookup check passes on a sound database", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  chk <- gnaf_check_lookups(con, n = 12L, verbose = FALSE)
  expect_s3_class(chk, "gnaf_lookup_check")
  expect_true(chk$ok)
  expect_setequal(chk$summary$id, c("exact_current", "exact_one_address", "exact_known_address",
                                    "exact_own_label", "exact_labels_unchanged", "det_current",
                                    "det_unique_now", "sti_current", "twins", "round_trip",
                                    "made_up"))
  expect_identical(chk$summary[id == "twins", problems], 10)
  expect_gt(chk$summary[id == "made_up", tested], 0)
  expect_message(print(chk), "Nothing found that would be accepted wrongly")
})

test_that("the lookup check finds tables that no longer fit the data", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # Same number of rows, so the tables still look current; but now two
  # addresses share 10 SMITH STREET's key and BRANCH ROAD's label changed.
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET street_name = 'SMITH', locality_name = 'KEPERRA',
                         postcode = 4054, number_first = 10 WHERE address_detail_pid = 'F72'")
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET address_label = '6 BRANCH RD, SOUTH JOHNSTONE QLD 4859'
                       WHERE address_detail_pid = 'B6'")
  chk <- gnaf_check_lookups(con, n = 0L, verbose = FALSE)
  expect_false(chk$ok)
  res <- stats::setNames(chk$summary$result, chk$summary$id)
  expect_identical(unname(res[c("exact_current", "det_current")]), c("pass", "pass"))
  expect_identical(unname(res["det_unique_now"]), "fail")
  expect_identical(unname(res["exact_labels_unchanged"]), "fail")
  expect_true("P1" %in% chk$problems$det_unique_now$principal_pid)
})

test_that("the lookup check finds a street-type index built by an older parser", {
  con <- safety_connection()
  on.exit(gnaf_disconnect(con), add = TRUE)
  DBI::dbExecute(con, "INSERT INTO gnaf_street_type_index VALUES ('VIA ROMA', 'VIA', 'ROAD')")
  chk <- gnaf_check_lookups(con, n = 0L, verbose = FALSE)
  expect_identical(chk$summary[id == "sti_current", result], "fail")
  expect_identical(chk$problems$sti_current$now_name, "VIA ROMA")
  expect_true(is.na(chk$problems$sti_current$now_type))
})
