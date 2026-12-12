sources_fixture <- function() {
  row <- function(pid, label, number, street, ..., type = "STREET", locality = "KEPERRA",
                  postcode = 4054L, lon = 152.95, lat = -27.41) {
    data.table::data.table(address_detail_pid = pid, address_label = label,
      number_first = number, street_name = street, street_type = type,
      locality_name = locality, state = "QLD", postcode = postcode, longitude = lon,
      latitude = lat, source = "gnaf", ...)
  }
  rows <- data.table::rbindlist(list(
    row("G1", "11 ROLLESTON STREET, KEPERRA QLD 4054", 11L, "ROLLESTON"),
    row("G2", "SHOP 1 20 MAIN STREET, KEPERRA QLD 4054", 20L, "MAIN",
        flat_type = "SHOP", flat_number = "1"),
    row("G3", "5 HILL ROAD, KEPERRA QLD 4054", 5L, "HILL", type = "ROAD")
  ), fill = TRUE)
  con <- gnaf_connect(":memory:")
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(rows))
  gnaf_rebuild_locality_index(con)
  con
}

# 120 m north of G-NAF's point for the shared address.
north_120 <- -27.41 + 120 / 111320

council <- function() {
  data.frame(
    source_pid = c("C1", "C2", "C3", "C4"),
    number_first = c(11L, 20L, 7L, 9L),
    flat_type = c(NA, "UNIT", NA, NA),
    flat_number = c(NA, "1", NA, "2C"),
    street_name = c("Rolleston", "Main", "Oak", "Oak"),
    street_type = c("St", "Street", "Street", "Street"),
    locality_name = "Keperra", state = "QLD",
    postcode = c(4054L, 4054L, NA, 4054L),
    longitude = c(152.95, 152.951, 152.96, 152.96),
    latitude = c(north_120, -27.41, -27.42, -27.42),
    legal_parcel_id = c("1/RP1", "2/RP2", "3/RP3", "4/RP4"),
    stringsAsFactors = FALSE)
}

add_council <- function(con, x = council(), ...) {
  suppressMessages(gnaf_add_source(con, x, source = "council", verbose = FALSE, ...))
}

stat <- function(summary, stage) summary$n[summary$stage == stage]

test_that("only missing addresses are added; the rest are linked with the distance", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  s <- add_council(con)
  expect_identical(stat(s, "Added"), 2)
  expect_identical(stat(s, "Already in the lookup (same label)"), 1)
  expect_identical(
    stat(s, "Already in the lookup (same label ignoring building name / flat type)"), 1)
  added <- data.table::setDT(DBI::dbGetQuery(con,
    "SELECT * FROM gnaf_addresses WHERE source = 'council' ORDER BY address_detail_pid"))
  expect_identical(added$address_detail_pid, c("COUNCILC3", "COUNCILC4"))
  expect_identical(added$address_label,
                   c("7 OAK STREET, KEPERRA QLD 4054", "UNIT 2C 9 OAK STREET, KEPERRA QLD 4054"))
  expect_identical(added$flat_number, c(NA, "2C"))
  # The missing postcode came from G-NAF's locality.
  expect_identical(added$postcode, c(4054L, 4054L))

  links <- data.table::setDT(DBI::dbGetQuery(con,
    "SELECT * FROM address_source_links ORDER BY source_pid"))
  expect_identical(links$source_pid, c("C1", "C2", "C3", "C4"))
  expect_identical(links$link_kind, c("exact", "relaxed", "added", "added"))
  expect_identical(links$address_detail_pid, c("G1", "G2", "COUNCILC3", "COUNCILC4"))
  expect_equal(links$distance_m[1L], 120, tolerance = 0.5)
  expect_identical(links$legal_parcel_id[1L], "1/RP1")
  expect_equal(attr(s, "distances")$n, 2)
  log <- DBI::dbGetQuery(con, "SELECT * FROM address_sources")
  expect_identical(log$source, "council")
  expect_equal(log$n_added, 2)
  expect_equal(log$n_linked, 2)
})

test_that("matches report how many sources agree and how far apart they are", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  add_council(con)
  out <- gnaf_match(c("11 Rolleston St, Keperra QLD 4054", "5 Hill Rd, Keperra QLD 4054",
                      "7 Oak St, Keperra QLD 4054"), con, cache = FALSE, verbose = FALSE)
  expect_identical(out$address_detail_pid, c("G1", "G3", "COUNCILC3"))
  expect_identical(out$n_sources, c(2L, 1L, 1L))
  expect_equal(out$source_distance_m[1L], 120, tolerance = 0.5)
  expect_true(all(is.na(out$source_distance_m[2:3])))
  quiet <- gnaf_match("11 Rolleston St, Keperra QLD 4054", con, cache = FALSE,
                      verbose = FALSE, sources = FALSE)
  expect_false("n_sources" %in% names(quiet))

  long <- gnaf_join_sources(out, con)
  g1 <- long[input_id == 1L]
  expect_identical(g1$link_kind, c("lookup", "exact"))
  expect_identical(g1$source, c("gnaf", "council"))
  expect_identical(g1$source_pid, c("G1", "C1"))
  expect_equal(g1$latitude[2L], north_120)
  expect_identical(nrow(long[input_id == 2L]), 1L)
})

test_that("a database without sources returns no source columns", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  out <- gnaf_match("11 Rolleston St, Keperra QLD 4054", con, cache = FALSE, verbose = FALSE)
  expect_false(any(c("n_sources", "source_distance_m") %in% names(out)))
})

test_that("a later source does not re-add what an earlier one added", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  add_council(con)
  other <- data.frame(source_pid = c("X1", "X2"), number_first = c(7L, 3L),
                      street_name = "Oak", street_type = "St", locality_name = "Keperra",
                      state = "QLD", postcode = 4054L, longitude = 152.96,
                      latitude = c(-27.4201, -27.42))
  s <- suppressMessages(gnaf_add_source(con, other, "agency", verbose = FALSE))
  expect_identical(stat(s, "Added"), 1)
  link <- DBI::dbGetQuery(con, "SELECT * FROM address_source_links WHERE source_pid = 'X1'")
  expect_identical(link$address_detail_pid, "COUNCILC3")
  expect_identical(link$link_kind, "exact")
  out <- gnaf_match("7 Oak St, Keperra QLD 4054", con, cache = FALSE, verbose = FALSE)
  expect_identical(out$n_sources, 2L)

  # Removing the first source takes its addresses and the links to them.
  expect_warning(n <- gnaf_remove_source(con, "council"), "agency")
  expect_identical(n, 2)
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM gnaf_addresses WHERE source = 'council'")$n, 0)
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM address_source_links WHERE address_detail_pid = 'COUNCILC3'")$n, 0)
  expect_identical(DBI::dbGetQuery(con, "SELECT source FROM address_sources")$source, "agency")
})

test_that("loading again adds nothing twice; overwrite starts over", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  add_council(con)
  again <- add_council(con)
  expect_identical(stat(again, "Added"), 0)
  expect_identical(stat(again, "Already loaded from the source"), 2)
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM address_source_links WHERE source = 'council'")$n, 4)
  replaced <- add_council(con, overwrite = TRUE)
  expect_identical(stat(replaced, "Added"), 2)
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM gnaf_addresses WHERE source = 'council'")$n, 2)
})

test_that("GDA94 points are converted to GDA2020", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  x <- council()[3L, ]
  add_council(con, x, datum = "GDA94")
  d <- DBI::dbGetQuery(con, "SELECT longitude, latitude FROM gnaf_addresses
                             WHERE address_detail_pid = 'COUNCILC3'")
  moved <- gnafr:::.pli_metres(x$longitude, x$latitude, d$longitude, d$latitude)
  expect_gt(moved, 1)
  expect_lt(moved, 2.5)
})

test_that("bad input is refused before anything changes", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_error(gnaf_add_source(con, council(), "gnaf"), "cannot be")
  expect_error(gnaf_add_source(con, council(), "Council"), "lower-case")
  dup <- council()
  dup$source_pid[2L] <- "C1"
  expect_error(gnaf_add_source(con, dup, "council"), "unique")
  expect_error(gnaf_add_source(con, council()[, -1L], "council"), "source_pid")
  expect_error(gnaf_add_source(con, council(), "council", pid_prefix = "GA"), "pid_prefix")
  expect_error(gnaf_add_source(con, council(), "council", datum = "WGS84"), "datum")
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM gnaf_addresses WHERE source = 'council'")$n, 0)
  expect_error(gnaf_build_db(con, tempdir(), sources = list(council())), "named list")
  expect_error(gnaf_build_db(con, tempdir(), sources = list(pli = "no-such-file.zip")),
               "PLI extract")
})

test_that("reloading G-NAF under sources warns and drops links to removed rows", {
  con <- sources_fixture()
  on.exit(gnaf_disconnect(con), add = TRUE)
  add_council(con)
  DBI::dbExecute(con, "DELETE FROM gnaf_addresses WHERE address_detail_pid = 'G1'")
  expect_warning(gnafr:::.sources_after_gnaf_reload(con), "council")
  expect_identical(DBI::dbGetQuery(con,
    "SELECT count(*) AS n FROM address_source_links WHERE address_detail_pid = 'G1'")$n, 0)
})
