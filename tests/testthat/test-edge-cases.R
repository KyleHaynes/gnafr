# Addresses written with parts missing or in unexpected ways (issue #17).

edge_db <- function() {
  row <- function(pid, label, number, street, type, locality, postcode, ...) {
    data.table::data.table(address_detail_pid = pid, address_label = label,
      number_first = number, street_name = street, street_type = type,
      locality_name = locality, state = "QLD", postcode = postcode,
      longitude = 153, latitude = -27, source = "gnaf", ...)
  }
  rows <- data.table::rbindlist(list(
    row("HH", "52 HOME HILL ROAD, AYR QLD 4807", 52L, "HOME HILL", "ROAD", "AYR", 4807L),
    row("HO", "52 HOEY STREET, AYR QLD 4807", 52L, "HOEY", "STREET", "AYR", 4807L),
    row("PR", "8 PARK RISE LANE, BLI BLI QLD 4560", 8L, "PARK RISE", "LANE", "BLI BLI", 4560L),
    row("PK", "8 PARK ROAD, BLI BLI QLD 4560", 8L, "PARK", "ROAD", "BLI BLI", 4560L),
    row("GF", "5 GOLDEN FOUR DRIVE, TUGUN QLD 4224", 5L, "GOLDEN FOUR", "DRIVE", "TUGUN", 4224L),
    row("BA", "102A BAWDEN STREET, BERSERKER QLD 4701", 102L, "BAWDEN", "STREET",
        "BERSERKER", 4701L),
    row("JH", "15 J HICKEY AVENUE, CLONTARF QLD 4019", 15L, "J HICKEY", "AVENUE",
        "CLONTARF", 4019L),
    row("MC", "122 MOUNT COTTON ROAD, CAPALABA QLD 4157", 122L, "MOUNT COTTON", "ROAD",
        "CAPALABA", 4157L),
    row("NL", "5 SMITH STREET, NORTH LAKES QLD 4509", 5L, "SMITH", "STREET",
        "NORTH LAKES", 4509L),
    row("TE", "88 THE ESPLANADE, SURFERS PARADISE QLD 4217", 88L, "THE ESPLANADE", NA,
        "SURFERS PARADISE", 4217L),
    # One address in two suburbs that share a postcode, the first with two
    # suburb aliases of its own.
    row("FB", "43 FREDERICK STREET, BELLS CREEK QLD 4551", 43L, "FREDERICK", "STREET",
        "BELLS CREEK", 4551L),
    row("FB_A1", "43 FREDERICK STREET, CALOUNDRA QLD 4551", 43L, "FREDERICK", "STREET",
        "CALOUNDRA", 4551L, alias_type = "LOCALITY:SYN", principal_pid = "FB"),
    row("FB_A2", "43 FREDERICK STREET, AROONA QLD 4551", 43L, "FREDERICK", "STREET",
        "AROONA", 4551L, alias_type = "LOCALITY:SYN", principal_pid = "FB"),
    row("FN", "43 FREDERICK STREET, NIRIMBA QLD 4551", 43L, "FREDERICK", "STREET",
        "NIRIMBA", 4551L)
  ), fill = TRUE)
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  con
}

edge_match <- function(con, x, ...) gnaf_match(x, con, cache = FALSE, verbose = FALSE, ...)

test_that("a street name's last word is not mistaken for the street type", {
  con <- edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- edge_match(con, c("52 HOME HILL, AYR QLD 4807", "8 PARK RISE, BLI BLI QLD 4560",
                           "5 GOLDEN FOUR, TUGUN QLD 4224"))
  expect_identical(out$address_detail_pid, c("HH", "PR", "GF"))
  expect_true(all(out$action == "accept"))
  # The street type was left out, which the codes show.
  expect_match(out$match_codes, "ST:O")
  # The ordinary reading still wins when the address exists as written.
  expect_identical(edge_match(con, "8 PARK ROAD, BLI BLI QLD 4560")$address_detail_pid, "PK")
})

test_that("a letter typed apart from its number is read as the number's suffix", {
  con <- edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- edge_match(con, "102 A BAWDEN STREET, BERSERKER QLD 4701")
  expect_identical(out$address_detail_pid, "BA")
  expect_identical(out$in_number_suffix, "A")
  # An initial that belongs to the street name stays in it.
  out <- edge_match(con, "15 J HICKEY AVENUE, CLONTARF QLD 4019")
  expect_identical(out$address_detail_pid, "JH")
  expect_identical(out$in_street_name, "J HICKEY")
})

test_that("with no street type or commas, the known suburbs set the boundary", {
  con <- edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- edge_match(con, c("122 MOUNT COTTON CAPALABA QLD 4157",
                           "122 MOUNT COTTON, QLD 4157",
                           "5 SMITH NORTH LAKES QLD 4509"))
  expect_identical(out$address_detail_pid, c("MC", "MC", "NL"))
  expect_identical(out$in_street_name, c("MOUNT COTTON", "MOUNT COTTON", "SMITH"))
  expect_identical(out$in_locality, c("CAPALABA", NA, "NORTH LAKES"))
})

test_that("a comma keeps a misspelt suburb a suburb", {
  con <- edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- edge_match(con, "88 THE ESPLANADE, SURFERS PRSD QLD 4217")
  expect_identical(out$in_street_name, "THE ESPLANADE")
  expect_identical(out$address_detail_pid, "TE")
})

test_that("with no suburb, the same address in two suburbs is a tie, not a guess", {
  con <- edge_db()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- edge_match(con, "43 FREDERICK STREET, QLD 4551")
  expect_true(out$matched)
  expect_identical(out$status, "tied")
  expect_identical(out$action, "review")
})

test_that("initials are not read as a level, and XXX placeholders are dropped", {
  p <- address_parse(c("12 L.G. SMITH CRESCENT, UPPER COOMERA QLD 4209",
                       "LEVEL G, 12 SMITH CRESCENT, UPPER COOMERA QLD 4209",
                       "XXX, 5 SMITH ST, NERANG QLD 4211"))
  expect_identical(p$in_level_number, c(NA, "G", NA))
  expect_identical(p$in_street_name, c("L G SMITH", "SMITH", "SMITH"))
  expect_identical(p$in_building_name, c(NA_character_, NA_character_, NA_character_))
})

test_that("the type guess ignores words before the house number", {
  p <- address_parse("VLLA 37 3 TOWNSHIP, BURLEIGH HEADS QLD 4220")
  expect_identical(p$in_number_first, 3L)
  expect_identical(p$in_street_name, "TOWNSHIP")
  expect_identical(p$in_flat_number, "37")
})
