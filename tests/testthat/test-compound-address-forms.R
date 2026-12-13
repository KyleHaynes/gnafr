# EC-005 to EC-011 in reports/EDGE_CASE_REGISTER.md (issue #49).

test_that("a unit in brackets keeps the street and house number (EC-005)", {
  x <- c("25 Smith Street (Unit 3), Keperra QLD 4054",
    "Unit 3 (25 Smith Street), Keperra QLD 4054",
    "25 Smith St (Unit 3) Keperra QLD 4054",
    "Riverside Apartments (Unit 3), 25 Smith St, Keperra QLD 4054",
    "25 Smith St (Riverside Apartments), Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_flat_number, c("3", "3", "3", "3", NA))
  expect_identical(p$in_number_first, rep(25L, 5L))
  expect_identical(p$in_street_name, rep("SMITH", 5L))
  expect_identical(p$in_street_type, rep("STREET", 5L))
  expect_identical(p$in_locality, rep("KEPERRA", 5L))
  expect_identical(p$in_building_name, c(NA, NA, NA, "RIVERSIDE APARTMENTS", "RIVERSIDE APARTMENTS"))
})

test_that("a spaced unit letter and a building section stay with the unit (EC-006, EC-007)", {
  x <- c("Unit 3 A, 25 Smith St, Keperra QLD 4054", "Unit 3 A 25 Smith St, Keperra QLD 4054",
    "Suite 3, Building A, 25 Smith St, Keperra QLD 4054",
    "Suite 3 Building A 25 Smith St Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_flat_number, c("3A", "3A", "3", "3"))
  expect_identical(p$in_number_first, rep(25L, 4L))
  expect_identical(p$in_street_name, rep("SMITH", 4L))
  expect_identical(p$in_building_name, c(NA, NA, "BUILDING A", "BUILDING A"))
  # The unit check reads the letter from what was written, too.
  expect_identical(.written_unit_evidence(x[1:2])$id, c("3A", "3A"))
})

test_that("copied HTML and an Australia line are removed (EC-008)", {
  x <- c("25 Smith St<br>Keperra QLD 4054", "25 Smith St<br/>Keperra QLD 4054",
    "<p>25 Smith St</p><p>Keperra QLD 4054</p>",
    "25 Smith St, Keperra QLD 4054 (Australia)", "25 Smith St, Keperra Qld. 4054 AU",
    "25 Smith St, Keperra, Queensland, Australia, 4054")
  p <- address_parse(x)
  expect_identical(p$in_number_first, rep(25L, 6L))
  expect_identical(p$in_street_name, rep("SMITH", 6L))
  expect_identical(p$in_locality, rep("KEPERRA", 6L))
  expect_identical(p$in_state, rep("QLD", 6L))
  expect_identical(p$in_postcode, rep(4054L, 6L))
  # Another country stays, so the address does not look Australian.
  nz <- address_parse("10 Queen St, Auckland (New Zealand)")
  expect_true(is.na(nz$in_state))
  expect_match(nz$in_locality, "NEW ZEALAND")
})

test_that("a second street or number, a corner and REAR read the first address (EC-009)", {
  x <- c("1-3 Smith St & 2 Jones St, Keperra QLD 4054", "25 Smith St & Jones Rd, Keperra QLD 4054",
    "25 & 27 Smith St, Keperra QLD 4054", "Cnr Smith St and Jones Rd, Keperra QLD 4054",
    "Rear 25 Smith St, Keperra QLD 4054", "25 Smith St (rear), Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_number_first, c(1L, 25L, 25L, NA, 25L, 25L))
  expect_identical(p$in_street_name, rep("SMITH", 6L))
  expect_identical(p$in_street_type, rep("STREET", 6L))
  expect_true(all(is.na(p$in_flat_type)))
})

test_that("compact levels and a plan after a lot are read apart (EC-010, EC-011)", {
  x <- c("L2 U3 25 Smith St, Keperra QLD 4054", "U3 L2 25 Smith St, Keperra QLD 4054",
    "L2 U3/25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_level_number, rep("2", 3L))
  expect_identical(p$in_flat_number, rep("3", 3L))
  expect_identical(p$in_number_first, rep(25L, 3L))
  expect_true(all(is.na(p$in_building_name)))
  x <- c("Lot 7 RP12345 Smith Rd, Keperra QLD 4054", "Lot 7 on RP12345 Smith Rd, Keperra QLD 4054",
    "Lot 7 SP12345, 25 Smith St, Keperra QLD 4054")
  p <- address_parse(x)
  expect_identical(p$in_lot_number, rep("7", 3L))
  expect_identical(p$in_street_name, rep("SMITH", 3L))
  expect_identical(p$in_number_first, c(NA, NA, 25L))
  expect_true(all(is.na(p$in_flat_number)))
  # The written plan is still compared with the answer's parcel.
  expect_identical(.written_parcel_evidence(x)$plan, c("RP12345", "RP12345", "SP12345"))
})

test_that("official names with brackets, corners and two streets are unchanged", {
  x <- c("VORES ROAD/WHITESIDE ROAD LINK LOT 1 VORES ROAD, KURWONGBAH QLD 4503",
    "CRUICE STREET/RODERICK STREET PATHWAY 3 RODERICK STREET, ARMSTRONG CREEK QLD 4521",
    "BERTH 4, 5, 6 & 7 DP WORLD CONTAINER TERMINAL 51 PORT DRIVE, FISHERMAN ISLANDS QLD 4178",
    "KALLANGUR VILLAGE & HUTCHISON'S EARLY LEARNING CENTRE LOT 2 DOHLES ROCKS ROAD, KALLANGUR QLD 4503",
    "CNR FLORENCE STREET & LOT 872 HOSPITAL ROAD, NAMBOUR QLD 4560",
    "LOT 4 RECREATION DRIVE, GORDONBROOK (LGA KINGAROY) QLD 4610",
    "REAR 1 12 JOHNSTON STREET, SOUTHPORT QLD 4215",
    "79-83 AUTON AND JOHNSONS ROAD, THE CAVES QLD 4702",
    "CORNER OF CLARK 11 FULLAGER DRIVE, EUMUNDI QLD 4562",
    "308 CORNWALL STREET, STONES CORNER QLD 4120")
  structural <- gsub(", ", ",", x, fixed = TRUE)
  expect_identical(.repair_compound_address_forms(structural), structural)
  p <- address_parse(x)
  expect_identical(p$in_locality[6:7], c("GORDONBROOK (LGA KINGAROY)", "SOUTHPORT"))
  expect_identical(p$in_flat_type[7], "REAR")
  expect_identical(p$in_flat_number[7], "1")
  expect_identical(p$in_street_name[8], "AUTON AND JOHNSONS")
})

test_that("compound forms match the right record, and places that are not one address go to review", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("U3", "U3A", "U4", "H25", "H27", "L2U3", "L3U3", "REAR1", "H12J",
      "LOT7", "LOT8", "S3A", "JONES1"),
    address_label = c("UNIT 3 25 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 3A 25 SMITH STREET, KEPERRA QLD 4054", "UNIT 4 25 SMITH STREET, KEPERRA QLD 4054",
      "25 SMITH STREET, KEPERRA QLD 4054", "27 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 3 LEVEL 2 25 JONES STREET, KEPERRA QLD 4054",
      "UNIT 3 LEVEL 3 25 JONES STREET, KEPERRA QLD 4054",
      "REAR 1 12 JOHNSTON STREET, KEPERRA QLD 4054", "12 JOHNSTON STREET, KEPERRA QLD 4054",
      "LOT 7 BROWN ROAD, KEPERRA QLD 4054", "LOT 8 BROWN ROAD, KEPERRA QLD 4054",
      "BUILDING A SUITE 3 40 KING STREET, KEPERRA QLD 4054", "1 JONES ROAD, KEPERRA QLD 4054"),
    building_name = c(rep(NA, 11L), "BUILDING A", NA),
    flat_type = c("UNIT", "UNIT", "UNIT", NA, NA, "UNIT", "UNIT", "REAR", NA, NA, NA, "SUITE", NA),
    flat_number = c("3", "3A", "4", NA, NA, "3", "3", "1", NA, NA, NA, "3", NA),
    level_type = c(rep(NA, 5L), "LEVEL", "LEVEL", rep(NA, 6L)),
    level_number = c(rep(NA, 5L), "2", "3", rep(NA, 6L)),
    number_first = c(25L, 25L, 25L, 25L, 27L, 25L, 25L, 12L, 12L, NA, NA, 40L, 1L),
    lot_number = c(rep(NA, 9L), "7", "8", NA, NA),
    legal_parcel_id = c(rep(NA, 9L), "7/RP12345", "8/RP12345", NA, NA),
    street_name = c(rep("SMITH", 5L), "JONES", "JONES", "JOHNSTON", "JOHNSTON", "BROWN", "BROWN",
      "KING", "JONES"),
    street_type = c(rep("STREET", 9L), "ROAD", "ROAD", "STREET", "ROAD"),
    locality_name = "KEPERRA", state = "QLD", postcode = 4054L, source = "gnaf")
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)

  x <- c("25 Smith Street (Unit 3), Keperra QLD 4054", "Unit 3 (25 Smith Street), Keperra QLD 4054",
    "Unit 3 A, 25 Smith St, Keperra QLD 4054", "Suite 3, Building A, 40 King St, Keperra QLD 4054",
    "25 Smith St<br>Keperra QLD 4054", "25 Smith St, Keperra Qld. 4054 AU",
    "L2 U3 25 Jones St, Keperra QLD 4054", "U3 L2 25 Jones St, Keperra QLD 4054",
    "REAR 1 12 JOHNSTON STREET, KEPERRA QLD 4054")
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c("U3", "U3", "U3A", "S3A", "H25", "H25", "L2U3", "L2U3", "REAR1"))
  expect_identical(out$action, rep("accept", length(x)))

  lot <- gnaf_match("Lot 7 RP12345 Brown Rd, Keperra QLD 4054", con, cache = FALSE, verbose = FALSE)
  expect_identical(lot$address_detail_pid, "LOT7")

  y <- c("25 & 27 Smith St, Keperra QLD 4054", "Rear 25 Smith St, Keperra QLD 4054",
    "25 Smith St (rear), Keperra QLD 4054", "25 Smith St & Jones Rd, Keperra QLD 4054",
    "Cnr Smith St and Jones Rd, Keperra QLD 4054", "Behind 12 Johnston St, Keperra QLD 4054")
  held <- gnaf_match(y, con, cache = FALSE, verbose = FALSE)
  expect_false(any(held$action %in% c("accept", "accept_with_changes")))
  expect_match(held$action_reason[c(1, 2, 4, 6)],
    "more than one address|near an address|more than one street")
})

test_that("place words the answer's own label has are not a reason to hold it", {
  why <- .safety_place_notes(
    c("REAR 1 12 JOHNSTON STREET, SOUTHPORT QLD 4215", "308 Cornwall St, Stones Corner QLD 4120",
      "Rear 12 Johnston St, Southport QLD 4215", "Smith & Sons, 25 Smith St, Keperra QLD 4054",
      "Unit 3, 25 Smith St, Keperra QLD 4054"),
    c("REAR 1 12 JOHNSTON STREET, SOUTHPORT QLD 4215", "308 CORNWALL STREET, STONES CORNER QLD 4120",
      "12 JOHNSTON STREET, SOUTHPORT QLD 4215", "25 SMITH STREET, KEPERRA QLD 4054",
      "UNIT 3 25 SMITH STREET, KEPERRA QLD 4054"))
  expect_identical(is.na(why), c(TRUE, TRUE, FALSE, TRUE, TRUE))
})

test_that("a suburb alias with an old council area in brackets never wins (#50)", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  rows <- data.table::data.table(
    address_detail_pid = c("P11", "P11_LA1", "P13"),
    address_label = c("11 WELLINGTON PLACE, NARANGBA QLD 4504",
      "11 WELLINGTON PLACE, NARANGBA (LGA CABOOLTURE) QLD 4504", "13 WELLINGTON PLACE, NARANGBA QLD 4504"),
    number_first = c(11L, 11L, 13L), street_name = "WELLINGTON", street_type = "PLACE",
    locality_name = c("NARANGBA", "NARANGBA (LGA CABOOLTURE)", "NARANGBA"), state = "QLD", postcode = 4504L,
    alias_type = c(NA, "LOCALITY:SYN", NA), principal_pid = c(NA, "P11", NA),
    alias_principal = c("PRINCIPAL", "ALIAS", "PRINCIPAL"), source = "gnaf")
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_det_keys(con)
  x <- c("11 Wellington Pl, Narangba QLD 4504", "11 Wellington Pl, Narangba QLD", "11 Wellington Pl, Narangb QLD 4504",
    "11 Wellington Pl, QLD 4504", "11 WELLINGTON PLACE, NARANGBA (LGA CABOOLTURE) QLD 4504")
  out <- gnaf_match(x, con, cache = FALSE, verbose = FALSE)
  expect_true(all(out$address_detail_pid %in% "P11" | out$principal_pid %in% "P11"))
  expect_false(any(grepl("(LGA", out$address_label[1:4], fixed = TRUE)))
  expect_false(any(out$action[1:4] %in% "review"))
  expect_identical(address_parse(x[5])$in_locality, "NARANGBA (LGA CABOOLTURE)")
})
