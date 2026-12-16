#' Connect to a gnafr DuckDB database
#'
#' @param path Path to the DuckDB file. Pass ":memory:" for an in-memory DB.
#' @param read_only Open in read-only mode.
#' @param memory_limit DuckDB memory cap, e.g. \code{"8GB"} or \code{"75\%"}.
#'   By default gnafr picks one from the memory free when you connect: half of
#'   it, at most 40\% of the computer's total and at least 4 GB, so other
#'   programs keep room and DuckDB spills to disk instead of running out. On a
#'   32 GB computer with 20 GB free that is 10 GB. DuckDB's own default, 80\%
#'   of all memory, runs a 32 GB computer out of memory while building a
#'   database. Set a value once per session with
#'   \code{options(gnafr.memory_limit = "16GB")}.
#' @param threads Number of DuckDB worker threads. Defaults to
#'   \code{getOption("gnafr.threads")}, or DuckDB's own default of every
#'   logical core when that is unset.
#' @param temp_directory Directory DuckDB uses to spill data that exceeds
#'   \code{memory_limit}. Defaults to \code{getOption("gnafr.temp_directory")},
#'   or for file-backed databases \file{<path>.tmp} next to the database file;
#'   set this if that drive is small, quota-limited, or synced/scanned
#'   (OneDrive, DFS, aggressive antivirus).
#' @details DuckDB shares file-backed database instances within an R session.
#'   A connection cannot change the mode of an existing instance. Close its
#'   connections and release the instance with [gnaf_disconnect()] before
#'   reopening it in a different mode.
#'
#'   The resource settings are applied with \code{SET} on the returned
#'   connection, so they take effect even when an existing shared database
#'   instance is reused.
#' @return A DBI connection object.
#' @export
gnaf_connect <- function(path, read_only = FALSE,
                         memory_limit = getOption("gnafr.memory_limit"),
                         threads = getOption("gnafr.threads"),
                         temp_directory = getOption("gnafr.temp_directory")) {
  if (!is.logical(read_only) || length(read_only) != 1L || is.na(read_only))
    stop("'read_only' must be TRUE or FALSE", call. = FALSE)
  if (is.null(memory_limit)) memory_limit <- .default_memory_limit()
  if (!is.null(memory_limit) &&
      (!is.character(memory_limit) || length(memory_limit) != 1L ||
       is.na(memory_limit) || !nzchar(memory_limit)))
    stop("'memory_limit' must be a single string like \"8GB\"", call. = FALSE)
  if (!is.null(threads)) threads <- .as_positive_integer(threads, "threads")
  if (!is.null(temp_directory) &&
      (!is.character(temp_directory) || length(temp_directory) != 1L ||
       is.na(temp_directory) || !nzchar(temp_directory)))
    stop("'temp_directory' must be a single directory path", call. = FALSE)

  drv <- duckdb::duckdb(dbdir = path, read_only = read_only)
  if (!identical(drv@read_only, read_only))
    stop("Database is already open in ",
         if (drv@read_only) "read-only" else "read-write", " mode: ", path,
         ". Close its connections and call gnaf_disconnect(con, shutdown = TRUE) ",
         "to release the instance before changing modes.", call. = FALSE)
  con <- DBI::dbConnect(drv)

  if (!is.null(memory_limit))
    DBI::dbExecute(con, sprintf(
      "SET memory_limit = '%s'", gsub("'", "''", memory_limit)
    ))
  if (!is.null(threads))
    DBI::dbExecute(con, sprintf("SET threads = %d", threads))
  if (!is.null(temp_directory))
    DBI::dbExecute(con, sprintf(
      "SET temp_directory = '%s'",
      gsub("'", "''", gsub("\\\\", "/", temp_directory))
    ))

  con
}

# The memory cap gnaf_connect() uses when none is given: half the memory free
# now, at most 40% of the total, and never below 4 GB (a QLD build fails at 3).
# NULL, leaving DuckDB's own default, when memory can't be read.
.default_memory_limit <- function(mem = .system_memory()) {
  if (is.null(mem)) return(NULL)
  gb <- min(0.5 * mem$avail, 0.4 * mem$total) / 2^30
  sprintf("%dGB", max(4L, as.integer(floor(gb))))
}

.system_memory <- function() {
  tryCatch({
    m <- ps::ps_system_memory()
    if (!is.finite(m$avail) || !is.finite(m$total) || m$total <= 0) NULL
    else list(total = m$total, avail = m$avail)
  }, error = function(e) NULL)
}

#' Disconnect from a gnafr database
#'
#' @param con DBI connection returned by \code{gnaf_connect}.
#' @param shutdown Release the shared DuckDB database instance as well as the
#'   connection. Default `TRUE`, allowing the file to be reopened in a different
#'   mode. Close other connections to this database first. Use `FALSE` when
#'   other connections must continue using the shared instance.
#' @export
gnaf_disconnect <- function(con, shutdown = TRUE) {
  if (!is.logical(shutdown) || length(shutdown) != 1L || is.na(shutdown))
    stop("'shutdown' must be TRUE or FALSE", call. = FALSE)
  drv <- con@driver
  result <- DBI::dbDisconnect(con, shutdown = FALSE)
  # Recent DuckDB releases ignore dbDisconnect's shutdown argument and retain
  # the cached driver. Explicitly release it so the next open can change mode.
  if (shutdown) {
    if (DBI::dbIsValid(drv)) duckdb::duckdb_shutdown(drv)
    # Failed statements can leave unreachable result objects holding the file
    # open on Windows until their finalizers run.
    invisible(gc())
  }
  invisible(result)
}

#' Initialise the gnafr schema
#'
#' Creates the \code{gnaf_addresses} and \code{custom_addresses} tables and
#' their indexes. Safe to call on an existing database — uses
#' \code{CREATE TABLE IF NOT EXISTS}.
#'
#' @param con DBI connection.
#' @export
gnaf_init <- function(con) {
  col_ddl <- "
    address_detail_pid VARCHAR PRIMARY KEY,
    address_label      VARCHAR,
    address_site_name  VARCHAR,
    building_name      VARCHAR,
    flat_type          VARCHAR,
    flat_number        VARCHAR,
    level_type         VARCHAR,
    level_number       VARCHAR,
    number_first       INTEGER,
    number_last        INTEGER,
    lot_number         VARCHAR,
    street_name        VARCHAR,
    street_type        VARCHAR,
    street_suffix      VARCHAR,
    locality_name      VARCHAR,
    state              VARCHAR,
    postcode           INTEGER,
    longitude          DOUBLE,
    latitude           DOUBLE,
    source             VARCHAR,
    alias_type         VARCHAR,
    date_created       DATE,
    legal_parcel_id    VARCHAR,
    mb_code            VARCHAR,
    alias_principal    VARCHAR,
    principal_pid      VARCHAR,
    primary_secondary  VARCHAR,
    primary_pid        VARCHAR,
    geocode_type       VARCHAR
  "

  DBI::dbExecute(con, sprintf("CREATE TABLE IF NOT EXISTS gnaf_addresses (%s)", col_ddl))
  DBI::dbExecute(con, sprintf("CREATE TABLE IF NOT EXISTS custom_addresses (%s)", col_ddl))

  # Migration: add columns to tables created before they existed
  migration_cols <- c(
    # `source` is in the DDL above but was missing here, so a table created
    # before it existed never gained it - and gnaf_load_pli() tells the user to
    # "run gnaf_init(con) to migrate it", which left them repeating a call that
    # could not help.
    source            = "VARCHAR",
    address_site_name = "VARCHAR",
    level_type        = "VARCHAR",
    level_number      = "VARCHAR",
    lot_number        = "VARCHAR",
    alias_type        = "VARCHAR",
    date_created      = "DATE",
    legal_parcel_id   = "VARCHAR",
    mb_code           = "VARCHAR",
    alias_principal   = "VARCHAR",
    principal_pid     = "VARCHAR",
    primary_secondary = "VARCHAR",
    primary_pid       = "VARCHAR",
    geocode_type      = "VARCHAR"
  )
  for (tbl in c("gnaf_addresses", "custom_addresses")) {
    for (col in setdiff(names(migration_cols), DBI::dbListFields(con, tbl))) {
      DBI::dbExecute(con, sprintf(
        "ALTER TABLE %s ADD COLUMN %s %s", tbl, col, migration_cols[[col]]
      ))
    }
  }

  DBI::dbExecute(con,
    "CREATE INDEX IF NOT EXISTS idx_gnaf_pc    ON gnaf_addresses(postcode)")
  DBI::dbExecute(con,
    "CREATE INDEX IF NOT EXISTS idx_cust_pc    ON custom_addresses(postcode)")

  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS gnaf_locality_index (
      locality_name VARCHAR,
      postcode      INTEGER,
      state         VARCHAR,
      UNIQUE (locality_name, postcode, state)
    )
  ")

  # Migration: rebuild locality index if address data exists but the index is empty
  # (databases initialised before this feature was added)
  n_addr <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_addresses")$n
  n_idx  <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_locality_index")$n
  if (n_addr > 0L && n_idx == 0L) gnaf_rebuild_locality_index(con)

  # Some real GNAF records have a blank STREET_TYPE_CODE, so the type word
  # (if any) sits inside street_name instead (e.g. "THE POINT CIRCUIT" with
  # street_type NULL). This index backfills a best-effort (name, type) split
  # for those rows only, reusing the same boundary logic address_parse()
  # applies to user input, so scoring compares like with like.
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS gnaf_street_type_index (
      street_name    VARCHAR PRIMARY KEY,
      effective_name VARCHAR NOT NULL,
      effective_type VARCHAR
    )
  ")

  # Migration: backfill the street-type index if null-type street names exist
  # but the index is empty (databases loaded, or initialised, before this
  # feature was added).
  n_null_types <- DBI::dbGetQuery(con,
    "SELECT COUNT(*) AS n FROM gnaf_addresses WHERE street_type IS NULL")$n
  n_sti <- DBI::dbGetQuery(con,
    "SELECT COUNT(*) AS n FROM gnaf_street_type_index")$n
  if (n_null_types > 0L && n_sti == 0L) gnaf_rebuild_street_type_index(con)

  # Match cache
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS gnaf_match_cache (
      input_standardised VARCHAR PRIMARY KEY,
      address_detail_pid VARCHAR NOT NULL,
      total_score        INTEGER NOT NULL,
      score_postcode     INTEGER,
      score_suburb       INTEGER,
      score_street_name  INTEGER,
      score_street_type  INTEGER,
      score_number       INTEGER,
      score_flat         INTEGER,
      algorithm_version  INTEGER NOT NULL DEFAULT 1,
      cached_at          TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  if (!"algorithm_version" %in% DBI::dbListFields(con, "gnaf_match_cache")) {
    DBI::dbExecute(con, "
      ALTER TABLE gnaf_match_cache
      ADD COLUMN algorithm_version INTEGER DEFAULT 1
    ")
  }

  # Address label indexes — used by the exact-label first-pass in gnaf_match()
  DBI::dbExecute(con,
    "CREATE INDEX IF NOT EXISTS idx_gnaf_label ON gnaf_addresses(address_label)")
  DBI::dbExecute(con,
    "CREATE INDEX IF NOT EXISTS idx_cust_label ON custom_addresses(address_label)")

  # Address sources added on top of G-NAF and their links (R/sources.R).
  .ensure_source_tables(con)

  invisible(con)
}

#' Rebuild the locality search index
#'
#' Rebuilds \code{gnaf_locality_index} from the current contents of
#' \code{gnaf_addresses} and \code{custom_addresses}.  The index is a compact
#' table of distinct \code{(locality_name, postcode, state)} tuples (~3 000 rows
#' for QLD) used by \code{gnaf_match}'s locality-fallback path to run
#' Jaro-Winkler suburb searches without scanning the full address table.
#'
#' The index is rebuilt automatically by \code{gnaf_load}, \code{gnaf_load_psv},
#' and \code{gnaf_add}.  Call this manually after bulk deletions or after
#' migrating a database created before this feature existed.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @return Invisibly, the number of unique locality rows now in the index.
#' @export
gnaf_rebuild_locality_index <- function(con) {
  # Emptying the index and refilling it is one unit of work: a half-done
  # rebuild leaves an index that quietly under-reports localities rather than
  # raising, and this function is documented for manual use. The loaders call
  # .rebuild_locality_index() directly because they already hold a transaction
  # and DuckDB has no nested ones.
  .in_transaction(con, .rebuild_locality_index(con))
}

.rebuild_locality_index <- function(con) {
  DBI::dbExecute(con, "DELETE FROM gnaf_locality_index")
  DBI::dbExecute(con, "
    INSERT INTO gnaf_locality_index
    SELECT DISTINCT locality_name, postcode, state
    FROM gnaf_addresses
    WHERE locality_name IS NOT NULL
    ON CONFLICT DO NOTHING
  ")
  if (DBI::dbExistsTable(con, "custom_addresses")) {
    n_cust <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM custom_addresses")$n
    if (n_cust > 0L)
      DBI::dbExecute(con, "
        INSERT INTO gnaf_locality_index
        SELECT DISTINCT locality_name, postcode, state
        FROM custom_addresses
        WHERE locality_name IS NOT NULL
        ON CONFLICT DO NOTHING
      ")
  }
  n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_locality_index")$n
  invisible(n)
}

# Given distinct raw street_name values (from rows whose street_type is
# NULL), derive a best-effort (effective_name, effective_type) split using
# the same boundary logic address_parse() applies to user input. Names with
# no confident split keep their raw text as effective_name and a NA type.
.backfill_street_type_rows <- function(names) {
  resources <- .get_parser_resources()
  resolved <- .resolve_boundary_street_types(names, rep(TRUE, length(names)), resources)
  effective_name <- ifelse(
    is.na(resolved$start), names,
    fast.string::ftrimws(fast.string::fsubstr(names, 1L, resolved$start - 1L))
  )
  data.table::data.table(
    street_name = names, effective_name = effective_name,
    effective_type = resolved$canonical
  )
}

#' Rebuild the street-type backfill index
#'
#' Rebuilds \code{gnaf_street_type_index} from the current contents of
#' \code{gnaf_addresses} and \code{custom_addresses}. Some real GNAF records
#' have a blank \code{STREET_TYPE_CODE}, leaving any type word inside
#' \code{street_name} instead (e.g. \code{street_name = "THE POINT CIRCUIT"},
#' \code{street_type = NA}). The index is a compact table of a best-effort
#' \code{(effective_name, effective_type)} split for those \code{street_name}
#' values only, so scoring can compare against the same name/type boundary
#' \code{address_parse()} uses for input — without altering the stored
#' \code{street_name}/\code{street_type} columns or displayed results.
#'
#' The index is rebuilt automatically by \code{gnaf_load}, \code{gnaf_load_psv},
#' and \code{gnaf_add}. Call this manually after bulk deletions or after
#' migrating a database created before this feature existed.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @return Invisibly, the number of rows now in the index.
#' @export
gnaf_rebuild_street_type_index <- function(con) {
  .in_transaction(con, .rebuild_street_type_index(con))
}

.rebuild_street_type_index <- function(con) {
  tables <- "gnaf_addresses"
  if (DBI::dbExistsTable(con, "custom_addresses")) tables <- c(tables, "custom_addresses")
  names <- unique(unlist(lapply(tables, function(tbl) {
    DBI::dbGetQuery(con, sprintf(
      "SELECT DISTINCT street_name FROM %s WHERE street_type IS NULL AND street_name IS NOT NULL",
      tbl
    ))$street_name
  })))

  # The replacement rows are derived BEFORE anything is deleted. This step runs
  # the address parser over every distinct name, which is ordinary R code that
  # can raise; doing it after the DELETE would leave the index empty on a
  # failure, and an empty index is silent - gnaf_match() would go back to
  # scoring blank-street_type rows against their type-inclusive street_name,
  # which is the regression cache version 15 exists to prevent.
  idx <- if (length(names) > 0L) .backfill_street_type_rows(names) else NULL

  DBI::dbExecute(con, "DELETE FROM gnaf_street_type_index")
  if (!is.null(idx)) {
    duckdb::duckdb_register(con, "__gnafr_sti__", idx, overwrite = TRUE)
    on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_sti__"), silent = TRUE),
            add = TRUE)
    DBI::dbExecute(con, "
      INSERT INTO gnaf_street_type_index
      SELECT street_name, effective_name, effective_type FROM __gnafr_sti__
      ON CONFLICT DO NOTHING
    ")
  }
  n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_street_type_index")$n
  invisible(n)
}

#' Build street-level aliases in the GNAF database
#'
#' Extracts every unique combination of \code{(street_name, street_type,
#' street_suffix, locality_name, state, postcode)} from the G-NAF address table,
#' constructs a number-free address label for each, and inserts the results
#' back into \code{gnaf_addresses} with \code{alias_type = "street_only"}.
#'
#' Street aliases allow \code{gnaf_match} to return a match for inputs that
#' carry no street number, or whose number is absent from GNAF.  Numbered
#' inputs are never matched against street-only records (the pre-filter in
#' each match path requires \code{number_first} to be NULL on the input side).
#'
#' The function is idempotent: PIDs are derived from an MD5 of the key fields,
#' so re-running without \code{overwrite = TRUE} silently skips existing rows.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param overwrite If \code{TRUE}, removes all existing \code{street_only}
#'   aliases before rebuilding.  Default \code{FALSE}.
#' @return Invisibly, the number of street-only aliases now in the database.
#' @export
gnaf_build_street_aliases <- function(con, overwrite = FALSE) {
  restore_order <- .disable_insertion_order(con)

  # The DELETE and the INSERT that replaces it have to be one unit of work.
  # Uncommitted, a failure between them (a bulk INSERT this size is the most
  # likely place to exhaust memory) leaves the database with no street-only
  # rows at all, so every number-free input silently stops matching - and
  # nothing says so, since gnaf_status() does not count these rows separately.
  DBI::dbBegin(con)
  committed <- FALSE
  on.exit(if (!committed) try(DBI::dbRollback(con), silent = TRUE), add = TRUE)
  # Registered after the rollback handler so the SET runs outside the
  # transaction on the error path.
  on.exit(restore_order(), add = TRUE)

  if (isTRUE(overwrite)) {
    DBI::dbExecute(con,
      "DELETE FROM gnaf_addresses WHERE alias_type = 'street_only'"
    )
    message("Removed existing street_only aliases.")
  }

  DBI::dbExecute(con, "
    INSERT INTO gnaf_addresses (
      address_detail_pid,
      address_label,
      address_site_name, building_name,
      flat_type, flat_number,
      level_type, level_number,
      number_first, number_last,
      lot_number,
      street_name, street_type, street_suffix,
      locality_name, state, postcode,
      longitude, latitude,
      source, alias_type
    )
    SELECT
      'SO_' || md5(
        COALESCE(street_name,  '')  || '|' ||
        COALESCE(street_type,  '')  || '|' ||
        COALESCE(street_suffix,'')  || '|' ||
        COALESCE(locality_name,'')  || '|' ||
        COALESCE(state,        '')  || '|' ||
        COALESCE(CAST(postcode AS VARCHAR), '')
      )                                                                AS address_detail_pid,
      CONCAT_WS(' ', street_name, street_type, street_suffix) || ', ' ||
      CONCAT_WS(' ', locality_name, state, CAST(postcode AS VARCHAR)) AS address_label,
      NULL, NULL,
      NULL, NULL,
      NULL, NULL,
      NULL, NULL,
      NULL,
      street_name, street_type, street_suffix,
      locality_name, state, postcode,
      NULL, NULL,
      'gnaf', 'street_only'
    FROM (
      SELECT DISTINCT
        street_name, street_type, street_suffix,
        locality_name, state, postcode
      FROM gnaf_addresses
      WHERE source       = 'gnaf'
        AND alias_type  IS NULL
        AND street_name  IS NOT NULL
        AND locality_name IS NOT NULL
        AND postcode     IS NOT NULL
        AND state        IS NOT NULL
    ) u
    ON CONFLICT DO NOTHING
  ")

  n <- DBI::dbGetQuery(con,
    "SELECT COUNT(*) AS n FROM gnaf_addresses WHERE alias_type = 'street_only'"
  )$n
  .invalidate_match_cache(con)
  DBI::dbCommit(con)
  committed <- TRUE

  DBI::dbExecute(con, "ANALYZE gnaf_addresses")
  message(sprintf("Street-only aliases in database: %s", format(n, big.mark = ",")))
  invisible(n)
}

#' Canonicalize street types in an existing gnafr database
#'
#' Updates the \code{street_type} column in \code{gnaf_addresses} and
#' \code{custom_addresses} so that abbreviated forms (e.g. "RD", "AV") are
#' replaced with their canonical equivalents ("ROAD", "AVENUE").
#'
#' Call this once on databases loaded before this fix was applied.  Newly
#' loaded databases are canonicalized automatically at insert time.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @return Invisibly, the total number of rows updated across both tables.
#' @export
gnaf_canonicalize_street_types <- function(con) {
  case_sql <- .street_type_case_sql("street_type")
  n <- 0L
  for (tbl in c("gnaf_addresses", "custom_addresses")) {
    if (DBI::dbExistsTable(con, tbl)) {
      result <- DBI::dbExecute(con, sprintf(
        "UPDATE %s SET street_type = (%s) WHERE street_type IS NOT NULL",
        tbl, case_sql
      ))
      n <- n + result
    }
  }
  if (n > 0L) {
    .invalidate_match_cache(con)
    # The exact-label index derives its street-type variant keys from
    # street_type, and its staleness guard is a row count - which this UPDATE
    # leaves untouched. Without an explicit rebuild the index would keep
    # serving keys built from the old abbreviations and still look current.
    if (!is.null(.exact_index_state_any(con))) {
      gnaf_rebuild_exact_index(con, variants = .exact_index_state_any(con)$variants)
    }
    # The deterministic keys hold canonical street types too.
    if (DBI::dbExistsTable(con, "gnaf_det_keys")) gnaf_rebuild_det_keys(con)
  }
  message(sprintf("Updated %s rows.", format(n, big.mark = ",")))
  invisible(n)
}

#' Build a complete gnafr database from a raw G-NAF extract
#'
#' One-call orchestrator that takes a fresh (or existing) DuckDB database from
#' zero to match-ready against the raw G-NAF \strong{Standard} PSV product:
#' \enumerate{
#'   \item \code{\link{gnaf_init}} — create/migrate the schema.
#'   \item \code{\link{gnaf_load_psv}} — load every requested state's
#'     standard, locality-alias and street-alias address records, capturing
#'     every column the raw extract provides (see \code{\link{gnaf_load_psv}}).
#'     This also builds the locality, street-type and exact-label lookup
#'     indexes, so no separate call to
#'     \code{\link{gnaf_rebuild_exact_index}} is needed.
#'   \item \code{\link{gnaf_build_street_aliases}} — derive number-free
#'     street-only fallback rows.
#'   \item \code{\link{gnaf_status}} — print a final row-count summary.
#' }
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param gnaf_dir Path to the G-NAF \strong{Standard} directory (e.g.
#'   \file{G-NAF MAY 2026/Standard}) containing the \code{<STATE>_*_psv.psv}
#'   files.
#' @param states One or more G-NAF state codes (e.g. \code{"QLD"} or
#'   \code{c("QLD", "NSW")}), or \code{"all"} to load every state present in
#'   \code{gnaf_dir} (detected by scanning for \code{*_ADDRESS_DETAIL_psv.psv}
#'   files — whichever states you've actually downloaded). Defaults to
#'   \code{"QLD"}.
#' @param overwrite Passed to \code{gnaf_load_psv}; clears existing rows for
#'   the state(s) being (re)loaded before loading. Default \code{FALSE}.
#' @param load_aliases Passed to \code{gnaf_load_psv}; load locality/street
#'   alias variants. Default \code{TRUE}.
#' @param build_street_aliases If \code{TRUE} (default), also runs
#'   \code{gnaf_build_street_aliases} after loading.
#' @param collapse_same_coordinates Passed to \code{gnaf_load_psv}; remove
#'   secondaries and their aliases when the linked GNAF primary has exactly
#'   the same finite coordinates. Default \code{FALSE} preserves unit detail.
#' @param sources Optional named list of address sources to add on top of
#'   G-NAF, in order, each adding only what the lookup lacks. An element named
#'   \code{pli} is the path to the Queensland PLI extract
#'   (\code{\link{gnaf_load_pli}}); any other element is a data.frame for
#'   \code{\link{gnaf_add_source}}, with its name as the source name. Sources
#'   are added again from scratch (\code{overwrite = TRUE}), so they stay in
#'   step with the G-NAF just loaded. For example
#'   \code{sources = list(pli = "DP_PROP_LOCATION_INDEX_QLD.zip")}.
#' @return Invisibly, the result of \code{gnaf_status(con)}.
#' @export
gnaf_build_db <- function(con, gnaf_dir, states = "QLD", overwrite = FALSE,
                          load_aliases = TRUE, build_street_aliases = TRUE,
                          collapse_same_coordinates = FALSE, sources = NULL) {
  .validate_collapse_same_coordinates(collapse_same_coordinates)
  if (!is.null(sources)) {
    if (!is.list(sources) || is.data.frame(sources) || is.null(names(sources)) ||
        any(!nzchar(names(sources))))
      stop("'sources' must be a named list, e.g. list(pli = path)", call. = FALSE)
    for (nm in names(sources)) {
      ok <- if (nm == "pli") is.character(sources[[nm]]) && length(sources[[nm]]) == 1L &&
        file.exists(sources[[nm]]) else is.data.frame(sources[[nm]])
      if (!ok) stop("sources$", nm, " must be ",
                    if (nm == "pli") "the path to the PLI extract" else "a data.frame",
                    call. = FALSE)
      if (nm != "pli") .validate_source_name(nm)
    }
  }
  gnaf_dir <- normalizePath(gnaf_dir, mustWork = TRUE)

  if (identical(toupper(states), "ALL")) {
    detail_files <- list.files(gnaf_dir, pattern = "^[A-Z]{2,3}_ADDRESS_DETAIL_psv\\.psv$")
    states <- sub("_ADDRESS_DETAIL_psv\\.psv$", "", detail_files)
    if (length(states) == 0L)
      stop("No '<STATE>_ADDRESS_DETAIL_psv.psv' files found in '", gnaf_dir, "'")
    message("Detected states in '", gnaf_dir, "': ", paste(states, collapse = ", "))
  }

  gnaf_init(con)
  withCallingHandlers(
    gnaf_load_psv(con, gnaf_dir, state = states, overwrite = overwrite,
                  load_aliases = load_aliases,
                  collapse_same_coordinates = collapse_same_coordinates),
    # The sources named here are re-applied below.
    warning = function(w) {
      if (length(sources) && startsWith(conditionMessage(w), "G-NAF was reloaded under"))
        invokeRestart("muffleWarning")
    })

  if (isTRUE(build_street_aliases)) gnaf_build_street_aliases(con)

  # Each source is re-applied in full, so the reload warning does not apply.
  for (nm in names(sources)) {
    if (nm == "pli") {
      gnaf_load_pli(con, sources[[nm]], overwrite = TRUE)
    } else {
      gnaf_add_source(con, sources[[nm]], source = nm, overwrite = TRUE)
    }
  }

  status <- gnaf_status(con)
  print(status)
  invisible(status)
}

#' Report row counts for gnafr tables
#'
#' @param con DBI connection.
#' @return A data.table with table name and row count.
#' @export
gnaf_status <- function(con) {
  tbls <- c("gnaf_addresses", "custom_addresses")
  rbindlist(lapply(tbls, function(t) {
    if (DBI::dbExistsTable(con, t)) {
      n <- DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", t))$n
    } else {
      n <- NA_integer_
    }
    data.table(table = t, rows = n)
  }))
}

#' Sample rows from gnafr database tables
#'
#' Returns a random sample of rows from each user table in the connected DuckDB
#' database. If the database has a single table, a single `data.table` is
#' returned. If it has multiple tables, the result is a named list of
#' `data.table`s keyed by table name.
#'
#' @param con DBI connection.
#' @param n Number of rows to sample per table.
#' @return A `data.table` for a single table database, or a named list of
#'   `data.table`s when multiple tables are present.
#' @export
sample_gnaf <- function(con, n = 10L) {
  n <- .as_positive_integer(n, "n")

  table_info <- setDT(DBI::dbGetQuery(
    con,
    paste(
      "SELECT table_name",
      "FROM information_schema.tables",
      "WHERE table_schema = 'main' AND table_type = 'BASE TABLE'",
      "ORDER BY table_name"
    )
  ))

  # The derived indexes and the match cache are gnafr's own bookkeeping, not
  # address data anybody asked to see.
  table_info <- table_info[!table_name %in% .GNAFR_INTERNAL_TABLES]

  if (nrow(table_info) == 0L) {
    stop("No user tables found in the connected database")
  }

  sampled_tables <- lapply(table_info$table_name, function(table_name) {
    table_sql <- as.character(DBI::dbQuoteIdentifier(con, table_name))
    # USING SAMPLE reads a reservoir of n rows. ORDER BY random() LIMIT n has
    # to assign a random value to all ~14M rows and sort them to return 10.
    setDT(DBI::dbGetQuery(
      con,
      sprintf("SELECT * FROM %s USING SAMPLE %d ROWS", table_sql, n)
    ))
  })
  names(sampled_tables) <- table_info$table_name

  if (length(sampled_tables) == 1L) {
    return(sampled_tables[[1L]])
  }

  sampled_tables
}
