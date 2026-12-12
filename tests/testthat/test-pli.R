pli_row <- function(...) {
  base <- list(
    ADDRESS_PID = "1", PLAN = "RP1", LOT = "1", LOTPLAN_STATUS = "C",
    ADDRESS_STATUS = "P", ADDRESS_STANDARD = "UK", UNIT_TYPE = "", UNIT_NUMBER = "",
    UNIT_SUFFIX = "", PROPERTY_NAME = "", STREET_NO_1 = "", STREET_NO_1_SUFFIX = "",
    STREET_NO_2 = "", STREET_NO_2_SUFFIX = "", STREET_NAME = "", STREET_TYPE = "",
    STREET_SUFFIX = "", LOCALITY = "KEPERRA", LOCAL_AUTHORITY = "BRISBANE CITY",
    LGA_CODE = "1000", LATITUDE = "-27.400000", LONGITUDE = "153.000000",
    GEOCODE_TYPE = "PC", DATUM = "GDA94")
  utils::modifyList(base, list(...))
}

# Writes rows as the QSpatial extract is written: pipe-delimited, a UTF-8 BOM,
# CRLF line endings.
pli_file <- function(rows, zip = FALSE, header = gnafr:::.PLI_COLUMNS) {
  lines <- c(paste(header, collapse = "|"),
             vapply(rows, function(r) paste(unlist(r), collapse = "|"), character(1L)))
  txt <- tempfile("DP_PROP_LOCATION_INDEX_QLD_", fileext = ".txt")
  writeBin(c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw(paste0(paste(lines, collapse = "\r\n"), "\r\n"))), txt)
  if (!zip) return(txt)
  z <- tempfile("DP_PROP_LOCATION_INDEX_QLD_", fileext = ".zip")
  old <- setwd(dirname(txt))
  on.exit(setwd(old), add = TRUE)
  utils::zip(z, basename(txt), flags = "-q")
  z
}

gnaf_fixture <- function(...) {
  # PLI point for the address G-NAF also has, in G-NAF's own datum.
  g1 <- gnafr:::.pli_to_gda2020(data.table::data.table(lon = 153, lat = -27.4, datum = "GDA94"))
  row <- function(pid, label, ..., street_name, street_type = "STREET", locality = "KEPERRA",
                  postcode = 4054L, lon = g1$lon2020, lat = g1$lat2020, alias_type = NA_character_) {
    data.table::data.table(
      address_detail_pid = pid, address_label = label, street_name = street_name,
      street_type = street_type, locality_name = locality, state = "QLD",
      postcode = postcode, longitude = lon, latitude = lat, source = "gnaf",
      alias_type = alias_type, ...)
  }
  rows <- data.table::rbindlist(list(
    row("G1", "11 ROLLESTON STREET, KEPERRA QLD 4054", number_first = 11L,
        street_name = "ROLLESTON"),
    row("G2", "UNIT 5 12 MAIN STREET, KEPERRA QLD 4054", number_first = 12L,
        flat_type = "UNIT", flat_number = "5", street_name = "MAIN"),
    row("G3", "SHOP 1 20 MAIN STREET, KEPERRA QLD 4054", number_first = 20L,
        flat_type = "SHOP", flat_number = "1", street_name = "MAIN"),
    row("G4", "SPHERE UNIT 7 30 MAIN STREET, KEPERRA QLD 4054", number_first = 30L,
        flat_type = "UNIT", flat_number = "7", building_name = "SPHERE", street_name = "MAIN"),
    row("G1_ALIAS", "3 OLD LANE, KEPERRA QLD 4054", number_first = 3L, street_name = "OLD",
        street_type = "LANE", alias_type = "LOCALITY:SYN", principal_pid = "G1"),
    row("AL1", "1 ZED STREET, ALIASVILLE QLD 4200", number_first = 1L, street_name = "ZED",
        locality = "ALIASVILLE", postcode = 4200L, alias_type = "LOCALITY:SYN",
        principal_pid = "G1"),
    row("S1", "1 ALPHA STREET, SPLITVILLE QLD 4100", number_first = 1L, street_name = "ALPHA",
        locality = "SPLITVILLE", postcode = 4100L, lon = 153.0, lat = -27.0),
    row("S2", "1 BETA STREET, SPLITVILLE QLD 4101", number_first = 1L, street_name = "BETA",
        locality = "SPLITVILLE", postcode = 4101L, lon = 153.1, lat = -27.1)
  ), fill = TRUE)
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  con
}

pli_rows <- function() {
  r <- function(pid, ...) pli_row(ADDRESS_PID = pid, ...)
  list(
    # already in G-NAF: exact label, exact label despite a property name, an alias label
    r("1001", STREET_NO_1 = "11", STREET_NAME = "ROLLESTON", STREET_TYPE = "STREET"),
    r("1002", UNIT_TYPE = "U", UNIT_NUMBER = "5", STREET_NO_1 = "12", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET", PROPERTY_NAME = "MAIN TOWERS"),
    r("1003", STREET_NO_1 = "3", STREET_NAME = "OLD", STREET_TYPE = "LANE"),
    # already in G-NAF once the building name / flat type is set aside
    r("1004", UNIT_TYPE = "U", UNIT_NUMBER = "7", STREET_NO_1 = "30", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET"),
    r("1014", UNIT_TYPE = "U", UNIT_NUMBER = "1", STREET_NO_1 = "20", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET"),
    # new: number suffix and range, unit number/suffix, lot-only, lot ignored, XXX type,
    # street direction, "(LGA)" locality suffix
    r("1005", STREET_NO_1 = "15", STREET_NO_1_SUFFIX = "A", STREET_NO_2 = "17",
      STREET_NAME = "NEWTON", STREET_TYPE = "STREET", PROPERTY_NAME = "THE  HOMESTEAD"),
    r("1006", UNIT_TYPE = "U", UNIT_NUMBER = "2C", STREET_NO_1 = "9", STREET_NAME = "NEWTON",
      STREET_TYPE = "STREET"),
    r("1007", UNIT_TYPE = "APT", UNIT_NUMBER = "3", UNIT_SUFFIX = "B", STREET_NO_1 = "9",
      STREET_NAME = "NEWTON", STREET_TYPE = "STREET"),
    r("1008", LOT = "24", PLAN = "RP99", STREET_NAME = "RURAL", STREET_TYPE = "ROAD"),
    r("1009", LOT = "5", PLAN = "SP7", STREET_NO_1 = "10", STREET_NAME = "OAK", STREET_TYPE = "STREET"),
    r("1010", STREET_NO_1 = "9", STREET_NAME = "THE ESPLANADE", STREET_TYPE = "XXX"),
    r("1011", STREET_NO_1 = "4", STREET_NAME = "SUFFIX", STREET_TYPE = "ROAD", STREET_SUFFIX = "EAST"),
    r("1012", STREET_NO_1 = "6", STREET_NAME = "PAREN", STREET_TYPE = "STREET",
      LOCALITY = "KEPERRA (BRISBANE CITY)"),
    # one address, two geocodes: the property centroid wins
    r("2000", STREET_NO_1 = "8", STREET_NAME = "GEO", STREET_TYPE = "STREET",
      GEOCODE_TYPE = "BC", LATITUDE = "-27.410000", LONGITUDE = "153.010000"),
    r("2000", STREET_NO_1 = "8", STREET_NAME = "GEO", STREET_TYPE = "STREET",
      GEOCODE_TYPE = "PC", LATITUDE = "-27.420000", LONGITUDE = "153.020000"),
    # two PIDs, one label: added once
    r("3001", STREET_NO_1 = "12", STREET_NAME = "TWIN", STREET_TYPE = "STREET"),
    r("3002", STREET_NO_1 = "12", STREET_NAME = "TWIN", STREET_TYPE = "STREET"),
    # a locality with two postcodes: the street settles one, the nearest address the other
    r("1015", STREET_NO_1 = "5", STREET_NAME = "ALPHA", STREET_TYPE = "STREET",
      LOCALITY = "SPLITVILLE", LATITUDE = "-27.5", LONGITUDE = "153.5"),
    r("1016", STREET_NO_1 = "5", STREET_NAME = "GAMMA", STREET_TYPE = "STREET",
      LOCALITY = "SPLITVILLE", LATITUDE = "-27.090000", LONGITUDE = "153.090000"),
    # alternate address (kept by default) and a deleted lot on plan (dropped by default)
    r("1017", ADDRESS_STATUS = "A", STREET_NO_1 = "20", STREET_NAME = "ALT", STREET_TYPE = "STREET"),
    r("1018", LOTPLAN_STATUS = "D", STREET_NO_1 = "21", STREET_NAME = "DEL", STREET_TYPE = "STREET"),
    # unusable: no number and a placeholder lot, unit text, a locality G-NAF lacks
    r("1019", LOT = "9999", STREET_NAME = "NONUM", STREET_TYPE = "ROAD"),
    r("1020", UNIT_TYPE = "U", UNIT_NUMBER = "SP", STREET_NO_1 = "2", STREET_NAME = "BADUNIT",
      STREET_TYPE = "STREET"),
    r("1021", STREET_NO_1 = "2", STREET_NAME = "LOST", STREET_TYPE = "STREET", LOCALITY = "NOWHERE"),
    # a locality G-NAF only knows as an alias name still yields its postcode
    r("1022", STREET_NO_1 = "7", STREET_NAME = "ZED", STREET_TYPE = "STREET", LOCALITY = "ALIASVILLE")
  )
}

pli_load <- function(con, rows = pli_rows(), ..., zip = FALSE) {
  suppressMessages(gnaf_load_pli(con, pli_file(rows, zip = zip), verbose = FALSE, ...))
}

pli_loaded <- function(con) {
  data.table::setDT(DBI::dbGetQuery(con,
    "SELECT * FROM gnaf_addresses WHERE source = 'pli' ORDER BY address_detail_pid"))
}

stat <- function(summary, stage) summary$n[summary$stage == stage]

test_that("the load reports what G-NAF already had and what was added", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- pli_load(con)
  expect_identical(stat(s, "PLI records read"), 25)
  expect_identical(stat(s, "Records considered (status filters)"), 24)
  expect_identical(stat(s, "Unique addresses"), 23)
  expect_identical(stat(s, "Unusable: unit number not understood"), 1)
  expect_identical(stat(s, "Unusable: no street number or lot"), 1)
  expect_identical(stat(s, "Unusable: no postcode found in G-NAF"), 1)
  expect_identical(stat(s, "Usable addresses"), 20)
  expect_identical(stat(s, "Already in G-NAF (same label)"), 3)
  expect_identical(
    stat(s, "Already in G-NAF (same address written differently)"), 2)
  expect_identical(stat(s, "Duplicate label within the PLI"), 1)
  expect_identical(stat(s, "Added"), 14)
  # the stages account for every usable address
  expect_identical(sum(s$n[s$stage %in% c("Already in G-NAF (same label)",
    "Already in G-NAF (same address written differently)",
    "In G-NAF as more than one address (not linked)",
    "Already loaded from a previous PLI file", "Duplicate label within the PLI",
    "Added")]), stat(s, "Usable addresses"))
  expect_equal(s$pct[s$stage == "Added"], round(100 * 14 / 20, 2))
  expect_equal(nrow(pli_loaded(con)), 14L)
})

test_that("labels and components are wrangled as G-NAF's are", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  pli_load(con)
  d <- pli_loaded(con)
  get <- function(pid) d[address_detail_pid == paste0("PLI", pid)]
  # number suffix and range stay in the label; the number is stored without the suffix
  expect_identical(get("1005")$address_label, "15A-17 NEWTON STREET, KEPERRA QLD 4054")
  expect_identical(c(get("1005")$number_first, get("1005")$number_last), c(15L, 17L))
  # the property name is a site name: kept as such, out of the label
  expect_identical(get("1005")$address_site_name, "THE HOMESTEAD")
  expect_true(is.na(get("1005")$building_name))
  # U is UNIT; a lettered unit number and a unit suffix are both kept
  expect_identical(get("1006")$address_label, "UNIT 2C 9 NEWTON STREET, KEPERRA QLD 4054")
  expect_identical(get("1006")[, .(flat_type, flat_number)], data.table::data.table(flat_type = "UNIT", flat_number = "2C"))
  # Every dwelling designator reaches the label as its canonical word, so APT
  # reads APARTMENT just as U reads UNIT above.
  expect_identical(get("1007")$address_label,
                   "APARTMENT 3B 9 NEWTON STREET, KEPERRA QLD 4054")
  expect_identical(get("1007")$flat_number, "3B")
  # a lot is used only when there is no street number
  expect_identical(get("1008")$address_label, "LOT 24 RURAL ROAD, KEPERRA QLD 4054")
  expect_identical(get("1008")$lot_number, "24")
  expect_identical(get("1009")$address_label, "10 OAK STREET, KEPERRA QLD 4054")
  expect_true(is.na(get("1009")$lot_number))
  # ... but the lot on plan is always kept, as G-NAF keeps it
  expect_identical(c(get("1008")$legal_parcel_id, get("1009")$legal_parcel_id), c("24/RP99", "5/SP7"))
  # the XXX street-type placeholder is no type; directions become codes
  expect_identical(get("1010")$address_label, "9 THE ESPLANADE, KEPERRA QLD 4054")
  expect_true(is.na(get("1010")$street_type))
  expect_identical(get("1011")$address_label, "4 SUFFIX ROAD E, KEPERRA QLD 4054")
  expect_identical(get("1011")$street_suffix, "E")
  # the PLI's "(LGA)" locality qualifier is dropped
  expect_identical(get("1012")$locality_name, "KEPERRA")
  # state, source, principal-ness and identifiers
  expect_true(all(d$state == "QLD"))
  expect_true(all(d$source == "pli"))
  expect_true(all(is.na(d$alias_type) & is.na(d$principal_pid)))
  expect_true(all(d$alias_principal == "PRINCIPAL"))
  expect_true(all(startsWith(d$address_detail_pid, "PLI")))
  expect_false(any(d$address_detail_pid %in% DBI::dbGetQuery(con,
    "SELECT address_detail_pid FROM gnaf_addresses WHERE source = 'gnaf'")$address_detail_pid))
})

test_that("postcodes come from G-NAF's locality, then the street, then the nearest address", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  pli_load(con)
  d <- pli_loaded(con)
  expect_true(all(d[locality_name == "KEPERRA", postcode] == 4054L))
  expect_identical(d[address_detail_pid == "PLI1015", postcode], 4100L)   # ALPHA STREET
  expect_identical(d[address_detail_pid == "PLI1016", postcode], 4101L)   # nearest is BETA
  expect_identical(d[address_detail_pid == "PLI1016", address_label],
                   "5 GAMMA STREET, SPLITVILLE QLD 4101")
  # a locality that G-NAF only has as an alias name still resolves ...
  expect_identical(d[address_detail_pid == "PLI1022", postcode], 4200L)
  # ... and loading the same file again cannot change any postcode (so add nothing)
  expect_identical(stat(pli_load(con), "Added"), 0)
})

test_that("one geocode per address is kept, the property centroid, converted to GDA2020", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- pli_load(con)
  d <- pli_loaded(con)[address_detail_pid == "PLI2000"]
  expect_identical(d$geocode_type, "PC")
  supplied <- data.table::data.table(lon = 153.02, lat = -27.42, datum = "GDA94")
  converted <- gnafr:::.pli_to_gda2020(data.table::copy(supplied))
  expect_equal(c(d$longitude, d$latitude), c(converted$lon2020, converted$lat2020), tolerance = 1e-9)
  moved <- gnafr:::.pli_metres(153.02, -27.42, d$longitude, d$latitude)
  expect_gt(moved, 1)
  expect_lt(moved, 2.5)
  expect_gt(d$latitude, -27.42)   # GDA2020 sits north-east of GDA94 in Queensland
  # the check against G-NAF: shared addresses sit ~1.5 m apart as supplied, on top of
  # each other once converted
  check <- attr(s, "coordinate_check")
  expect_gt(check$median_m_supplied, 1)
  expect_lt(check$median_m_gda2020, 0.01)
  expect_identical(attr(s, "datum")$datum, "GDA94")
  # a file already in GDA2020 is left alone
  expect_equal(gnafr:::.pli_to_gda2020(data.table::data.table(lon = 153, lat = -27.4,
    datum = "GDA2020"))$lat2020, -27.4)
})

test_that("status filters and the unusable reasons behave", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- pli_load(con, address_status = "P")
  expect_identical(stat(s, "Added"), 13)
  expect_false("PLI1017" %in% pli_loaded(con)$address_detail_pid)
  s <- pli_load(con, overwrite = TRUE, include_deleted_lotplans = TRUE)
  expect_true("PLI1018" %in% pli_loaded(con)$address_detail_pid)
  expect_identical(stat(s, "Added"), 15)
  expect_error(gnaf_load_pli(con, pli_file(pli_rows()), address_status = character()),
               "address_status")
  expect_error(gnaf_load_pli(con, pli_file(pli_rows()), overwrite = NA), "overwrite")
})

test_that("reloading adds nothing twice; overwrite replaces the earlier PLI rows", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  pli_load(con)
  first <- pli_loaded(con)
  again <- pli_load(con)
  expect_identical(stat(again, "Added"), 0)
  # the duplicate-label row now finds its label already loaded
  expect_identical(stat(again, "Already loaded from a previous PLI file"), 15)
  expect_identical(pli_loaded(con), first)
  replaced <- pli_load(con, overwrite = TRUE)
  expect_identical(stat(replaced, "Added"), 14)
  expect_identical(pli_loaded(con), first)
  # G-NAF's own rows are never touched
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM gnaf_addresses WHERE source = 'gnaf'")$n, 8)
})

test_that("a zipped extract loads the same as the text file", {
  skip_if(Sys.which("zip") == "", "no zip utility")
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- pli_load(con, zip = TRUE)
  expect_identical(stat(s, "Added"), 14)
})

test_that("added addresses are matched like any G-NAF address", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  pli_load(con)
  out <- gnaf_match(c("Unit 2C, 9 Newton St, Keperra QLD 4054", "15a-17 newton street keperra",
                      "11 Rolleston Street, Keperra QLD 4054"),
                    con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c("PLI1006", "PLI1005", "G1"))
  expect_identical(out$source, c("pli", "pli", "gnaf"))
})

test_that("the exact-label index is refreshed, keeping its settings", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_rebuild_exact_index(con, variants = FALSE)
  expect_false(is.null(gnafr:::.exact_index_state(con)))
  pli_load(con)
  state <- gnafr:::.exact_index_state(con)
  expect_false(is.null(state))          # rebuilt, not left stale
  expect_false(state$variants)
  expect_true("PLI1006" %in% DBI::dbGetQuery(con,
    "SELECT address_detail_pid FROM gnaf_exact_index")$address_detail_pid)
  # a database without the index does not gain one
  con2 <- gnaf_fixture()
  on.exit(gnaf_disconnect(con2), add = TRUE)
  pli_load(con2)
  expect_false(DBI::dbExistsTable(con2, "gnaf_exact_index"))
})

test_that("the match cache is cleared and locality/street-type indexes refreshed", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  DBI::dbExecute(con, "INSERT INTO gnaf_match_cache
    (input_standardised, address_detail_pid, total_score, algorithm_version) VALUES ('X', 'G1', 100, 1)")
  pli_load(con)
  expect_equal(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_match_cache")$n, 0)
  expect_true("THE ESPLANADE" %in% DBI::dbGetQuery(con,
    "SELECT street_name FROM gnaf_street_type_index")$street_name)
})

test_that("a PID that would collide with an existing address stops the load", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  suppressMessages(gnaf_add(con, data.table::data.table(
    address_detail_pid = "PLI1006", address_label = "1 CUSTOM STREET, KEPERRA QLD 4054",
    number_first = 1L, street_name = "CUSTOM", street_type = "STREET",
    locality_name = "KEPERRA", state = "QLD", postcode = 4054L)))
  expect_error(pli_load(con), "reuse the PID")
  expect_equal(nrow(pli_loaded(con)), 0L)
})

test_that("bad input is refused with a clear message", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_error(gnaf_load_pli(con, tempfile(fileext = ".txt")), "existing PLI")
  expect_error(gnaf_load_pli(con, pli_file(pli_rows(), header = rev(gnafr:::.PLI_COLUMNS))),
               "Unexpected PLI columns")
  expect_error(gnaf_load_pli(con, pli_file(pli_rows(), header = gnafr:::.PLI_COLUMNS[-1L])),
               "24 pipe-delimited columns")
  odd <- pli_rows()
  odd[[1L]]$DATUM <- "AGD66"
  expect_error(pli_load(con, odd), "Unsupported DATUM")
  empty <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(empty), add = TRUE)
  gnaf_init(empty)
  expect_error(gnaf_load_pli(empty, pli_file(pli_rows())), "load G-NAF first")
  nonqld <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(nonqld), add = TRUE)
  gnaf_init(nonqld)
  DBI::dbExecute(nonqld, "INSERT INTO gnaf_addresses (address_detail_pid, address_label, state, postcode, source)
    VALUES ('N1', '1 A STREET, SYDNEY NSW 2000', 'NSW', 2000, 'gnaf')")
  expect_error(gnaf_load_pli(nonqld, pli_file(pli_rows())), "no Queensland")
})

test_that("the CLI-style summary prints without error", {
  con <- gnaf_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_message(gnaf_load_pli(con, pli_file(pli_rows()), verbose = TRUE), "PLI load summary")
})

# ---- Same address, written differently (found by checking the real PLI) ----
#
# Against the December 2026 PLI, most "new" addresses were G-NAF's own written
# another way: flat codes G-NAF stores as TNHS but prints as TOWNHOUSE, ST for
# SAINT, a range 454-454, a postcode we had to guess. Adding them twice makes
# one address look like two, so the indexes stop answering it. And lot-only
# labels are not unique: LOT 3 on two plans along one road are two properties.

written_differently_fixture <- function() {
  con <- gnaf_fixture()
  far <- gnafr:::.pli_to_gda2020(data.table::data.table(lon = 153.1, lat = -27.1, datum = "GDA94"))
  near <- gnafr:::.pli_to_gda2020(data.table::data.table(lon = 153.0, lat = -27.0, datum = "GDA94"))
  row <- function(pid, label, ..., street_name, street_type = "STREET", locality = "KEPERRA",
                  postcode = 4054L, lon = 153, lat = -27.4) {
    data.table::data.table(address_detail_pid = pid, address_label = label,
      street_name = street_name, street_type = street_type, locality_name = locality,
      state = "QLD", postcode = postcode, longitude = lon, latitude = lat, source = "gnaf", ...)
  }
  rows <- data.table::rbindlist(list(
    # G-NAF keeps the flat code; the label prints its word.
    row("T1", "TOWNHOUSE 3 40 MAIN STREET, KEPERRA QLD 4054", number_first = 40L,
        flat_type = "TNHS", flat_number = "3", street_name = "MAIN"),
    row("T2", "RIVERSIDE DUPLEX 1 42 MAIN STREET, KEPERRA QLD 4054", number_first = 42L,
        flat_type = "DUPL", flat_number = "1", building_name = "RIVERSIDE", street_name = "MAIN"),
    row("K1", "7 SAINT KILDA PLACE, KEPERRA QLD 4054", number_first = 7L,
        street_name = "SAINT KILDA", street_type = "PLACE"),
    row("R1", "454 TALL ROAD, KEPERRA QLD 4054", number_first = 454L, street_name = "TALL",
        street_type = "ROAD"),
    row("H1", "9 CHINCHILLA - WONDAI ROAD, KEPERRA QLD 4054", number_first = 9L,
        street_name = "CHINCHILLA - WONDAI", street_type = "ROAD"),
    # Two G-NAF units that a generic flat word cannot tell apart.
    row("A1", "SHOP 4 50 MAIN STREET, KEPERRA QLD 4054", number_first = 50L,
        flat_type = "SHOP", flat_number = "4", street_name = "MAIN"),
    row("A2", "SUITE 4 50 MAIN STREET, KEPERRA QLD 4054", number_first = 50L,
        flat_type = "SE", flat_number = "4", street_name = "MAIN"),
    # G-NAF holds 2 HERALD CLOSE as an address and as a street alias of 2
    # HERALD STREET.
    row("HS", "2 HERALD STREET, KEPERRA QLD 4054", number_first = 2L, street_name = "HERALD"),
    row("HC", "2 HERALD CLOSE, KEPERRA QLD 4054", number_first = 2L, street_name = "HERALD",
        street_type = "CLOSE"),
    row("HCA", "2 HERALD CLOSE, KEPERRA QLD 4054", number_first = 2L, street_name = "HERALD",
        street_type = "CLOSE", alias_type = "STREET:SYN", principal_pid = "HS"),
    # A lot-only address on one plan.
    row("L1", "LOT 3 RIDGE ROAD, KEPERRA QLD 4054", lot_number = "3",
        legal_parcel_id = "3/RP1", street_name = "RIDGE", street_type = "ROAD"),
    # A street over two postcodes of one locality: our postcode for a PLI
    # address on it can be wrong, so the points decide.
    row("E1", "2 EPS ROAD, SPLITVILLE QLD 4100", number_first = 2L, street_name = "EPS",
        street_type = "ROAD", locality = "SPLITVILLE", postcode = 4100L,
        lon = near$lon2020, lat = near$lat2020),
    row("E2", "8 EPS ROAD, SPLITVILLE QLD 4100", number_first = 8L, street_name = "EPS",
        street_type = "ROAD", locality = "SPLITVILLE", postcode = 4100L,
        lon = near$lon2020, lat = near$lat2020),
    row("E3", "4 EPS ROAD, SPLITVILLE QLD 4101", number_first = 4L, street_name = "EPS",
        street_type = "ROAD", locality = "SPLITVILLE", postcode = 4101L,
        lon = far$lon2020, lat = far$lat2020),
    row("E4", "6 EPS ROAD, SPLITVILLE QLD 4101", number_first = 6L, street_name = "EPS",
        street_type = "ROAD", locality = "SPLITVILLE", postcode = 4101L,
        lon = far$lon2020, lat = far$lat2020),
    row("E5", "10 EPS ROAD, SPLITVILLE QLD 4101", number_first = 10L, street_name = "EPS",
        street_type = "ROAD", locality = "SPLITVILLE", postcode = 4101L,
        lon = far$lon2020, lat = far$lat2020)
  ), fill = TRUE)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  con
}

written_differently_rows <- function() {
  r <- function(pid, ...) pli_row(ADDRESS_PID = pid, ...)
  list(
    r("5001", UNIT_TYPE = "U", UNIT_NUMBER = "3", STREET_NO_1 = "40", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET"),
    r("5002", UNIT_TYPE = "U", UNIT_NUMBER = "1", STREET_NO_1 = "42", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET"),
    r("5003", STREET_NO_1 = "7", STREET_NAME = "ST KILDA", STREET_TYPE = "PLACE"),
    r("5004", STREET_NO_1 = "454", STREET_NO_2 = "454", STREET_NAME = "TALL", STREET_TYPE = "ROAD"),
    r("5005", STREET_NO_1 = "9", STREET_NAME = "CHINCHILLA WONDAI", STREET_TYPE = "ROAD"),
    r("5006", UNIT_TYPE = "U", UNIT_NUMBER = "4", STREET_NO_1 = "50", STREET_NAME = "MAIN",
      STREET_TYPE = "STREET"),
    r("5007", LOT = "3", PLAN = "RP1", STREET_NAME = "RIDGE", STREET_TYPE = "ROAD"),
    r("5008", LOT = "3", PLAN = "RP2", STREET_NAME = "RIDGE", STREET_TYPE = "ROAD"),
    r("5009", LOT = "7", PLAN = "RP5", STREET_NAME = "VALE", STREET_TYPE = "ROAD"),
    r("5010", LOT = "7", PLAN = "RP6", STREET_NAME = "VALE", STREET_TYPE = "ROAD"),
    r("5013", STREET_NO_1 = "2", STREET_NAME = "HERALD", STREET_TYPE = "CLOSE"),
    # On EPS ROAD next to G-NAF's 2 EPS ROAD, and far from G-NAF's 8 EPS ROAD.
    r("5011", STREET_NO_1 = "2", STREET_NAME = "EPS", STREET_TYPE = "ROAD",
      LOCALITY = "SPLITVILLE", LATITUDE = "-27.0001", LONGITUDE = "153.0001"),
    r("5012", STREET_NO_1 = "8", STREET_NAME = "EPS", STREET_TYPE = "ROAD",
      LOCALITY = "SPLITVILLE", LATITUDE = "-27.1", LONGITUDE = "153.1")
  )
}

source_links <- function(con) data.table::setDT(DBI::dbGetQuery(con,
  "SELECT source_pid, address_detail_pid, link_kind FROM address_source_links
   WHERE source = 'pli' ORDER BY source_pid"))

test_that("one address written differently is linked, not added again", {
  con <- written_differently_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  pli_load(con, written_differently_rows())
  links <- source_links(con)
  linked_to <- function(pid) links[source_pid == pid, address_detail_pid]
  # U for G-NAF's TNHS / DUPL (and past a building name), ST for SAINT, a
  # hyphen for a space, 454-454 for 454.
  expect_identical(linked_to("5001"), "T1")
  expect_identical(linked_to("5002"), "T2")
  expect_identical(linked_to("5003"), "K1")
  expect_identical(linked_to("5004"), "R1")
  expect_identical(links[source_pid == "5004", link_kind], "exact")
  expect_identical(linked_to("5005"), "H1")
  # The same lot on the same plan is the same address.
  expect_identical(linked_to("5007"), "L1")
  # The address itself, not the address it is also an alias of.
  expect_identical(linked_to("5013"), "HC")
  expect_identical(links[source_pid == "5013", link_kind], "exact")
  # A guessed postcode is set aside when the points agree.
  expect_identical(linked_to("5011"), "E1")
  added <- pli_loaded(con)$address_detail_pid
  expect_false(any(paste0("PLI", c("5001", "5002", "5003", "5004", "5005", "5007", "5011"))
                   %in% added))
})

test_that("nothing is linked to the wrong address", {
  con <- written_differently_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- pli_load(con, written_differently_rows())
  links <- source_links(con)
  added <- pli_loaded(con)$address_detail_pid
  # UNIT 4 could be SHOP 4 or SUITE 4: in G-NAF, but not linked to either, and
  # not added as a third address.
  expect_false("5006" %in% links$source_pid)
  expect_false("PLI5006" %in% added)
  expect_identical(stat(s, "In G-NAF as more than one address (not linked)"), 1)
  # LOT 3 on another plan is another property: added, not linked to L1.
  expect_identical(links[source_pid == "5008", link_kind], "added")
  expect_true("PLI5008" %in% added)
  # Two lots 7 on different plans are both added, not one dropped as a repeat.
  expect_true(all(c("PLI5009", "PLI5010") %in% added))
  # 8 EPS ROAD far from G-NAF's 8 EPS ROAD (other postcode) is not linked to it.
  expect_identical(links[source_pid == "5012", link_kind], "added")
})

test_that("a lot-only label on two plans is not answered as one address", {
  con <- written_differently_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_rebuild_exact_index(con)
  gnaf_rebuild_det_keys(con)
  pli_load(con, written_differently_rows())
  out <- gnaf_match("LOT 3 RIDGE ROAD, KEPERRA QLD 4054", con, cache = FALSE, verbose = FALSE)
  expect_false(out$match_basis %in% c("exact_components", "deterministic"))
  expect_false(identical(out$action, "accept"))
  # with the plan's lot named alone, it still is not one address
  out <- gnaf_match("LOT 7 VALE ROAD, KEPERRA QLD 4054", con, cache = FALSE, verbose = FALSE)
  expect_false(identical(out$action, "accept"))
})
