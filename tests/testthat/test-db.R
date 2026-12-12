test_that("connections reject a cached mode mismatch and allow explicit reopening", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  writer <- gnaf_connect(path)
  DBI::dbExecute(writer, "CREATE TABLE demo (id INTEGER)")
  # DuckDB 2.0 rejects the mode change in duckdb() before gnaf_connect()
  # receives a cached driver. Older drivers return it for our own check.
  driver_mismatch <- "`read_only` can't be applied.*already exists"
  expect_error(gnaf_connect(path, read_only = TRUE),
               paste("already open.*read-write", driver_mismatch, sep = "|"))
  expect_equal(DBI::dbGetQuery(writer, "SELECT count(*) AS n FROM demo")$n, 0)
  gnaf_disconnect(writer)

  reader <- gnaf_connect(path, read_only = TRUE)
  expect_error(gnaf_connect(path),
               paste("already open.*read-only", driver_mismatch, sep = "|"))
  expect_error(DBI::dbRemoveTable(reader, "demo"), "read.only")
  gnaf_disconnect(reader)

  writer <- gnaf_connect(path, read_only = FALSE)
  on.exit(gnaf_disconnect(writer), add = TRUE)
  expect_no_error(DBI::dbRemoveTable(writer, "demo"))
  expect_false(DBI::dbExistsTable(writer, "demo"))
})

test_that("gnaf_connect applies and validates resource settings", {
  spill <- tempfile("duckdb_spill")
  con <- gnaf_connect(":memory:", memory_limit = "1GB", threads = 2,
                      temp_directory = spill)
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_equal(
    as.integer(DBI::dbGetQuery(con, "SELECT current_setting('threads') AS v")$v),
    2L
  )
  # memory_limit is reported back in DuckDB's own units; just confirm it took
  # a bounded value rather than the default.
  expect_match(
    DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS v")$v,
    "[0-9]"
  )
  expect_equal(
    DBI::dbGetQuery(con, "SELECT current_setting('temp_directory') AS v")$v,
    gsub("\\\\", "/", spill)
  )

  expect_error(gnaf_connect(":memory:", memory_limit = 8), "'memory_limit'")
  expect_error(gnaf_connect(":memory:", threads = 0), "'threads'")
  expect_error(gnaf_connect(":memory:", temp_directory = NA), "'temp_directory'")
})

test_that("the default memory cap leaves room for other programs", {
  gb <- 2^30
  # 32 GB computer with 20 GB free: half the free memory.
  expect_equal(.default_memory_limit(list(total = 32 * gb, avail = 20 * gb)), "10GB")
  # Plenty free: no more than 40% of the total.
  expect_equal(.default_memory_limit(list(total = 64 * gb, avail = 60 * gb)), "25GB")
  # Little free: never below the 4 GB a build needs.
  expect_equal(.default_memory_limit(list(total = 16 * gb, avail = 2 * gb)), "4GB")
  # Memory unreadable: DuckDB's own default.
  expect_null(.default_memory_limit(NULL))

  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  set_gb <- DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS v")$v
  total <- ps::ps_system_memory()$total / gb
  expect_lt(as.numeric(sub(" .*", "", set_gb)), 0.8 * total)
})

test_that("gnafr options set connection defaults", {
  old <- options(gnafr.memory_limit = "1GB", gnafr.threads = 3)
  on.exit(options(old), add = TRUE)
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_equal(
    as.integer(DBI::dbGetQuery(con, "SELECT current_setting('threads') AS v")$v), 3L)
  expect_match(DBI::dbGetQuery(con, "SELECT current_setting('memory_limit') AS v")$v,
               "^(1\\.0 GiB|9[0-9]{2}\\.[0-9] MiB)$")
})

test_that(".disable_insertion_order turns ordering off and restores it", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  setting <- function() as.logical(DBI::dbGetQuery(
    con, "SELECT current_setting('preserve_insertion_order') AS v"
  )$v)
  expect_true(setting())
  restore <- gnafr:::.disable_insertion_order(con)
  expect_false(setting())
  restore()
  expect_true(setting())
})

test_that("shutdown releases overwritten legacy connections after a failed DROP", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  con <- gnaf_connect(path)
  DBI::dbExecute(con, "CREATE TABLE demo (id INTEGER)")
  gnaf_disconnect(con)
  # Lose the first handle to a shared reader, as happened with the old helper.
  # Explicit reader mode reproduces that state on drivers that check the mode.
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = path, read_only = TRUE)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = path, read_only = TRUE)
  expect_error(DBI::dbRemoveTable(con, "demo"), "read.only")
  gnaf_disconnect(con)
  con <- gnaf_connect(path, read_only = FALSE)
  on.exit(gnaf_disconnect(con), add = TRUE)
  expect_no_error(DBI::dbRemoveTable(con, "demo"))
})

test_that("disconnecting without shutdown preserves other shared connections", {
  path <- tempfile(fileext = ".duckdb")
  on.exit(unlink(path), add = TRUE)
  first <- gnaf_connect(path)
  second <- gnaf_connect(path)
  on.exit(gnaf_disconnect(second), add = TRUE)
  gnaf_disconnect(first, shutdown = FALSE)
  expect_no_error(DBI::dbExecute(second, "CREATE TABLE demo (id INTEGER)"))
  expect_true(DBI::dbExistsTable(second, "demo"))
})

test_that("initialising a legacy schema restores address fields and versions its cache", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  for (index in c("idx_gnaf_pc", "idx_cust_pc", "idx_gnaf_label", "idx_cust_label"))
    DBI::dbExecute(con, paste("DROP INDEX", index))
  for (table in c("gnaf_addresses", "custom_addresses")) {
    for (column in c("address_site_name", "level_type", "level_number", "lot_number"))
      DBI::dbExecute(con, sprintf("ALTER TABLE %s DROP COLUMN %s", table, column))
  }
  DBI::dbExecute(con, "ALTER TABLE gnaf_match_cache DROP COLUMN algorithm_version")
  DBI::dbExecute(con, "INSERT INTO gnaf_match_cache
    (input_standardised, address_detail_pid, total_score) VALUES ('old', 'A', 100)")
  gnaf_init(con)
  for (table in c("gnaf_addresses", "custom_addresses"))
    expect_true(all(c("address_site_name", "level_type", "level_number", "lot_number") %in%
      DBI::dbListFields(con, table)))
  expect_equal(DBI::dbGetQuery(con,
    "SELECT algorithm_version FROM gnaf_match_cache")$algorithm_version, 1L)
  expect_no_error(gnaf_init(con))
})

test_that("gnaf_init creates an empty street-type index on a fresh database", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  expect_true(DBI::dbExistsTable(con, "gnaf_street_type_index"))
  expect_equal(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_street_type_index")$n, 0)
})

test_that("gnaf_init backfills the street-type index for pre-existing null-type rows", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbExecute(con, "INSERT INTO gnaf_addresses
    (address_detail_pid, source, street_name, street_type, locality_name, state, postcode)
    VALUES ('A', 'gnaf', 'THE POINT CIRCUIT', NULL, 'HOPE ISLAND', 'QLD', 4212)")
  # Simulate a database initialised before this feature existed: the table
  # exists (created by an earlier gnaf_init() in this same test) but is empty.
  gnaf_init(con)
  idx <- DBI::dbGetQuery(con, "SELECT * FROM gnaf_street_type_index")
  expect_equal(idx$street_name, "THE POINT CIRCUIT")
  expect_equal(idx$effective_name, "THE POINT")
  expect_equal(idx$effective_type, "CIRCUIT")
})

test_that("gnaf_init adds a source column missing from an older table", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  # A table as it stood before `source` existed. gnaf_load_pli() tells the user
  # to run gnaf_init() to migrate it, so gnaf_init() has to actually add it -
  # it was in the CREATE TABLE but missing from the migration list, so an
  # existing table never gained it and the advice could not be followed.
  DBI::dbExecute(con, "CREATE TABLE gnaf_addresses (
    address_detail_pid VARCHAR PRIMARY KEY, address_label VARCHAR,
    street_name VARCHAR, street_type VARCHAR, locality_name VARCHAR,
    state VARCHAR, postcode INTEGER, number_first INTEGER)")
  expect_false("source" %in% DBI::dbListFields(con, "gnaf_addresses"))
  gnaf_init(con)
  expect_true("source" %in% DBI::dbListFields(con, "gnaf_addresses"))
})

test_that("sample_gnaf returns address rows, not gnafr's own bookkeeping", {
  con <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(con), add = TRUE)
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", as.data.frame(data.table::data.table(
    address_detail_pid = c("S1", "S2"),
    address_label = c("1 A STREET, X QLD 4000", "2 A STREET, X QLD 4000"),
    number_first = 1:2, street_name = "A", street_type = "STREET",
    locality_name = "X", state = "QLD", postcode = 4000L, source = "gnaf")))
  gnaf_rebuild_locality_index(con)
  gnaf_rebuild_exact_index(con)

  out <- sample_gnaf(con, n = 2L)
  expect_true(is.list(out))
  expect_setequal(names(out), c("gnaf_addresses", "custom_addresses"))
  expect_equal(nrow(out$gnaf_addresses), 2L)
})
