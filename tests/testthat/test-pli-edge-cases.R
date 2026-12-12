# Ways of writing an address that Queensland's property index (PLI) showed to
# go wrong at scale (dev/benchmark_pli.R). Each case is a pattern that recurs
# across many suburbs, not a one-off: the fixture keeps one example of each.

pli_edge_db <- function() {
  row <- function(pid, label, number, street, type, locality, postcode, ...) {
    data.table::data.table(address_detail_pid = pid, address_label = label,
      number_first = number, street_name = street, street_type = type,
      locality_name = locality, state = "QLD", postcode = postcode,
      longitude = 150.5, latitude = -23.6, source = "gnaf", ...)
  }
  rows <- data.table::rbindlist(list(
    # A street direction (HALL STREET SOUTH) written before a suburb.
    row("HS", "18 HALL STREET S, MOUNT MORGAN QLD 4714", 18L, "HALL", "STREET",
        "MOUNT MORGAN", 4714L, street_suffix = "S"),
    row("HN", "18 HALL STREET N, MOUNT MORGAN QLD 4714", 18L, "HALL", "STREET",
        "MOUNT MORGAN", 4714L, street_suffix = "N"),
    # A suburb that starts with a direction word is left alone.
    row("SB", "5 GREY STREET, SOUTH BRISBANE QLD 4101", 5L, "GREY", "STREET",
        "SOUTH BRISBANE", 4101L),
    row("VE", "20 VULTURE STREET E, EAST BRISBANE QLD 4169", 20L, "VULTURE", "STREET",
        "EAST BRISBANE", 4169L, street_suffix = "E"),
    # A range: 10-14 holds 12, but 12 is not necessarily the same property.
    row("RG", "10-14 MILL ROAD, GRACEMERE QLD 4702", 10L, "MILL", "ROAD", "GRACEMERE",
        4702L, number_last = 14L),
    # Only the street of another type exists.
    row("KS", "7 KELLY STREET, GRACEMERE QLD 4702", 7L, "KELLY", "STREET", "GRACEMERE",
        4702L),
    # Only the lettered number exists.
    row("CA", "146A CORNWALL STREET, GRACEMERE QLD 4702", 146L, "CORNWALL", "STREET",
        "GRACEMERE", 4702L),
    # A numbered address that also carries its lot number.
    row("RV", "12 RIVER ROAD, GRACEMERE QLD 4702", 12L, "RIVER", "ROAD", "GRACEMERE",
        4702L, lot_number = "12", legal_parcel_id = "12/RP900"),
    # A lot with no street number: one plan in G-NAF ...
    row("LR", "LOT 3 RIDGE ROAD, GRACEMERE QLD 4702", NA_integer_, "RIDGE", "ROAD",
        "GRACEMERE", 4702L, lot_number = "3", legal_parcel_id = "3/RP1"),
    # ... and two plans under one label.
    row("LV1", "LOT 7 VALE ROAD, GRACEMERE QLD 4702", NA_integer_, "VALE", "ROAD",
        "GRACEMERE", 4702L, lot_number = "7", legal_parcel_id = "7/RP1"),
    row("LV2", "LOT 7 VALE ROAD, GRACEMERE QLD 4702", NA_integer_, "VALE", "ROAD",
        "GRACEMERE", 4702L, lot_number = "7", legal_parcel_id = "7/SP2"),
    # A plain address, as a control.
    row("PL", "9 PEAK STREET, GRACEMERE QLD 4702", 9L, "PEAK", "STREET", "GRACEMERE", 4702L)
  ), fill = TRUE)
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

pli_edge_match <- function(con, x) gnaf_match(x, con, cache = FALSE, verbose = FALSE)

test_that("a street direction written before the suburb is read as the street's", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, c("18 HALL ST SOUTH MOUNT MORGAN 4714",
                               "18 HALL STREET NORTH, MOUNT MORGAN QLD 4714",
                               "20 VULTURE ST EAST EAST BRISBANE 4169"))
  expect_identical(out$address_detail_pid, c("HS", "HN", "VE"))
  expect_identical(out$in_locality, c("MOUNT MORGAN", "MOUNT MORGAN", "EAST BRISBANE"))
  expect_true(all(out$action == "accept"))
})

test_that("a suburb that starts with a direction word keeps it", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, c("5 GREY ST SOUTH BRISBANE 4101",
                               "5 GREY STREET, SOUTH BRISBANE QLD 4101"))
  expect_identical(out$address_detail_pid, c("SB", "SB"))
  expect_identical(out$in_locality, c("SOUTH BRISBANE", "SOUTH BRISBANE"))
  expect_true(all(is.na(out$in_street_suffix)))
})

test_that("a direction is not moved into the street when that street has none", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # PEAK STREET has no SOUTH, so SOUTH GRACEMERE stays the suburb as written.
  out <- pli_edge_match(con, "9 PEAK ST SOUTH GRACEMERE 4702")
  expect_true(is.na(out$in_street_suffix))
})

test_that("a number inside a range is offered, not accepted unseen", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, "12 MILL ROAD, GRACEMERE QLD 4702")
  expect_identical(out$address_detail_pid, "RG")
  expect_match(out$match_codes, "NR:R")
  expect_false(out$action == "accept")
})

test_that("a street of another type is offered, not accepted unseen", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, "7 KELLY ROAD, GRACEMERE QLD 4702")
  expect_identical(out$address_detail_pid, "KS")
  expect_match(out$match_codes, "ST:N")
  expect_false(out$match_basis %in% c("exact_components", "deterministic"))
  expect_false(out$action == "accept")
})

test_that("a number with its letter left off is offered, not accepted unseen", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, "146 CORNWALL STREET, GRACEMERE QLD 4702")
  expect_identical(out$address_detail_pid, "CA")
  expect_match(out$match_codes, "NS:O")
  expect_false(out$action == "accept")
})

test_that("a lot matched to a numbered address that carries it is offered only", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, "LOT 12 RIVER ROAD, GRACEMERE QLD 4702")
  expect_identical(out$address_detail_pid, "RV")
  expect_match(out$match_codes, "NR:E")
  expect_false(out$action == "accept")
})

test_that("a lot with no street number is never accepted unseen", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  # Its exact label, written several ways: found, but left for a look,
  # because the same lot number recurs on other plans along a road.
  out <- pli_edge_match(con, c("LOT 3 RIDGE ROAD, GRACEMERE QLD 4702",
                               "LOT 3 RIDGE RD GRACEMERE 4702",
                               "LOT 3 RIDGE ROAD, GRACEMERE QLD"))
  expect_identical(out$address_detail_pid, rep("LR", 3))
  expect_true(all(out$status == "matched"))
  expect_true(all(out$action == "accept_with_changes"))
  # Two plans under one label: a tie, whatever the input looks like.
  out <- pli_edge_match(con, c("LOT 7 VALE ROAD, GRACEMERE QLD 4702", "LOT 7 VALE RD GRACEMERE"))
  expect_true(all(out$status %in% c("tied", "ambiguous")))
  expect_true(all(out$action == "review"))
})

test_that("an address written as G-NAF holds it is still accepted", {
  con <- pli_edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- pli_edge_match(con, c("9 PEAK STREET, GRACEMERE QLD 4702", "9 PEAK ST GRACEMERE 4702",
                               "12 RIVER ROAD, GRACEMERE QLD 4702",
                               "10-14 MILL ROAD, GRACEMERE QLD 4702",
                               "146A CORNWALL STREET, GRACEMERE QLD 4702"))
  expect_identical(out$address_detail_pid, c("PL", "PL", "RV", "RG", "CA"))
  expect_true(all(out$action == "accept"))
})
