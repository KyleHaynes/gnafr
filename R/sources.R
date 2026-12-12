# Address sources
#
# G-NAF is the base of the lookup. Other address lists (the Queensland PLI,
# council or agency data) add only the addresses the lookup does not already
# hold, so users never load two full copies of the same addresses. Where a
# source and the lookup describe the same address, nothing is added: the
# source's point, PID and parcel are kept in address_source_links, with the
# distance between the two points, so gaps between sources stay visible.
#
# The engine works on a staging table, __gnafr_src_d__, with G-NAF PSV-style
# component columns (so labels come from the same builder as G-NAF's own):
#   source_pid, BUILDING_NAME, property_name, FLAT_TYPE_CODE,
#   FLAT_NUMBER_PREFIX, FLAT_NUMBER, FLAT_NUMBER_SUFFIX, LEVEL_TYPE_CODE,
#   LEVEL_NUMBER_PREFIX, LEVEL_NUMBER, LEVEL_NUMBER_SUFFIX, NUMBER_FIRST,
#   NUMBER_FIRST_PREFIX, NUMBER_FIRST_SUFFIX, NUMBER_LAST, NUMBER_LAST_PREFIX,
#   NUMBER_LAST_SUFFIX, LOT_NUMBER, LOT_NUMBER_PREFIX, LOT_NUMBER_SUFFIX,
#   STREET_NAME, STREET_TYPE_CODE, STREET_SUFFIX_CODE, LOCALITY_NAME, STATE,
#   POSTCODE, postcode_method, legal_parcel_id, lat, lon, geocode_type,
#   datum, reason (a source-specific reason the row cannot be used, or NULL).
# gnaf_load_pli() fills it from the PLI file; gnaf_add_source() from a table.

# Coordinate reference systems a source can be supplied in; G-NAF uses GDA2020.
.SOURCE_DATUMS <- c(GDA94 = "EPSG:4283", GDA2020 = "EPSG:7844")

# Street directions written out, as G-NAF codes them.
.SOURCE_SUFFIX_CODES <- c(EAST = "E", WEST = "W", NORTH = "N", SOUTH = "S",
                          CENTRAL = "CN", "NORTH EAST" = "NE", "NORTH WEST" = "NW",
                          "SOUTH EAST" = "SE", "SOUTH WEST" = "SW")

# A source point further than this from the lookup's is counted as far.
.SOURCE_FAR_M <- 50

.SOURCE_TABLES_DDL <- c(
  "CREATE TABLE IF NOT EXISTS address_sources (
     source VARCHAR, pid_prefix VARCHAR, loaded_at TIMESTAMP, n_read BIGINT,
     n_added BIGINT, n_linked BIGINT, median_distance_m DOUBLE, n_far BIGINT)",
  "CREATE TABLE IF NOT EXISTS address_source_links (
     address_detail_pid VARCHAR, source VARCHAR, source_pid VARCHAR,
     link_kind VARCHAR, longitude DOUBLE, latitude DOUBLE, distance_m DOUBLE,
     legal_parcel_id VARCHAR, geocode_type VARCHAR, loaded_at TIMESTAMP)"
)

.ensure_source_tables <- function(con) {
  for (sql in .SOURCE_TABLES_DDL) DBI::dbExecute(con, sql)
  invisible(NULL)
}

.sql_string <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

# Distance in metres between two lon/lat points (small distances), in SQL.
.source_metres_sql <- function(lon1, lat1, lon2, lat2) {
  sprintf(paste0("sqrt(power((%2$s - %4$s) * 111320, 2) + ",
                 "power((%1$s - %3$s) * 111320 * cos(radians(%2$s)), 2))"),
          lon1, lat1, lon2, lat2)
}

#' Add addresses from another source to the lookup
#'
#' Adds the addresses in \code{addresses} that the lookup (G-NAF and any
#' source added before) does not already hold. An address the lookup already
#' has is not added again; instead the source's record is linked to it in
#' \code{address_source_links}, keeping the source's point and the distance
#' between the two points. \code{gnaf_match()} then reports how many sources
#' hold each matched address and how far apart their points are, and
#' \code{\link{gnaf_join_sources}} returns every source's point.
#'
#' Labels are built by the same code as G-NAF's own, and compared with case,
#' commas, full stops and spacing ignored, and again with the building name
#' and flat type set aside (a source often calls a \code{UNIT} a \code{SHOP},
#' or names the building differently). G-NAF comes first, then sources in the
#' order they were added.
#'
#' @param con DBI connection from \code{gnaf_connect}, opened for writing, to a
#'   database that already holds G-NAF.
#' @param addresses A data.frame with one row per address, using the column
#'   names of \code{\link{gnaf_add}}: required \code{source_pid} (the source's
#'   own unique ID), \code{street_name}, \code{locality_name}, \code{state}, and
#'   \code{number_first} or \code{lot_number}. Optional: \code{postcode},
#'   \code{street_type}, \code{street_suffix}, \code{number_first_suffix},
#'   \code{number_last}, \code{number_last_suffix}, \code{flat_type},
#'   \code{flat_number}, \code{level_type}, \code{level_number},
#'   \code{building_name}, \code{address_site_name}, \code{legal_parcel_id},
#'   \code{geocode_type}, \code{longitude}, \code{latitude}, and \code{datum}
#'   (per row, overriding the argument). A flat number with no flat type is
#'   read as a \code{UNIT}, as G-NAF always gives one.
#' @param source Short lower-case name for the source, e.g. \code{"council"};
#'   stored in the \code{source} column. Not \code{"gnaf"} or \code{"custom"}.
#' @param pid_prefix Prefix for the PIDs of added addresses, which are
#'   \code{<pid_prefix><source_pid>}. Defaults to \code{toupper(source)}.
#' @param datum Datum of \code{longitude}/\code{latitude}: \code{"GDA2020"}
#'   (default, G-NAF's) or \code{"GDA94"}, which is converted.
#' @param fill_postcodes If \code{TRUE} (default), a missing postcode is taken
#'   from G-NAF: the locality's only postcode, else the street's, else the
#'   nearest address's in the locality.
#' @param overwrite If \code{TRUE}, removes this source's earlier rows and links
#'   first. Otherwise addresses loaded before count as already present.
#' @param verbose If \code{TRUE} (default), prints the summary.
#' @return Invisibly, a \code{data.table} with one row per stage (\code{stage},
#'   \code{n}, \code{pct}, \code{pct_of}). Attribute \code{distances} describes
#'   how far the source's points lie from the lookup's where both have an
#'   address.
#' @seealso \code{\link{gnaf_load_pli}}, which uses this for the Queensland
#'   PLI; \code{\link{gnaf_remove_source}}; \code{\link{gnaf_join_sources}}.
#' @export
gnaf_add_source <- function(con, addresses, source, pid_prefix = toupper(source),
                            datum = "GDA2020", fill_postcodes = TRUE,
                            overwrite = FALSE, verbose = TRUE) {
  .validate_source_name(source)
  if (!is.character(pid_prefix) || length(pid_prefix) != 1L || is.na(pid_prefix) ||
      !grepl("^[A-Z][A-Z0-9_]*$", pid_prefix) || startsWith(pid_prefix, "GA") ||
      startsWith(pid_prefix, "CUSTOM"))
    stop("'pid_prefix' must be upper-case letters, digits or '_', not starting ",
         "GA (G-NAF) or CUSTOM", call. = FALSE)
  for (arg in c("fill_postcodes", "overwrite", "verbose")) {
    value <- get(arg)
    if (!is.logical(value) || length(value) != 1L || is.na(value))
      stop("'", arg, "' must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.character(datum) || length(datum) != 1L || !toupper(datum) %in% names(.SOURCE_DATUMS))
    stop("'datum' must be one of ", paste(names(.SOURCE_DATUMS), collapse = ", "),
         call. = FALSE)
  .require_lookup(con)
  if (!is.data.frame(addresses))
    stop("'addresses' must be a data.frame or data.table", call. = FALSE)
  dt <- as.data.table(copy(addresses))
  missing <- setdiff(c("source_pid", "street_name", "locality_name", "state"), names(dt))
  if (length(missing))
    stop("Missing required columns: ", paste(missing, collapse = ", "), call. = FALSE)
  if (!any(c("number_first", "lot_number") %in% names(dt)))
    stop("'addresses' needs number_first or lot_number", call. = FALSE)
  if (nrow(dt) == 0L) stop("'addresses' has no rows", call. = FALSE)
  dt[, source_pid := trimws(as.character(source_pid))]
  if (anyNA(dt$source_pid) || any(!nzchar(dt$source_pid)) || anyDuplicated(dt$source_pid))
    stop("'source_pid' must be present, non-empty and unique", call. = FALSE)

  timer <- proc.time()[["elapsed"]]
  .ensure_source_tables(con)
  tables <- c("__gnafr_src_d__", "__gnafr_src_pc__", "__gnafr_src_gk__",
              "__gnafr_src_prev__", "__gnafr_src_new__")
  on.exit(.drop_source_staging(con, tables), add = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_src_in__"), silent = TRUE), add = TRUE)

  .source_stage_table(con, dt, toupper(datum))
  if (isTRUE(fill_postcodes)) {
    .source_fill_postcodes(con, "__gnafr_src_d__", id = "source_pid", state = "STATE",
                           locality = "LOCALITY_NAME", street_name = "STREET_NAME",
                           street_type = "STREET_TYPE_CODE", lat = "lat", lon = "lon",
                           exclude_source = source, only_missing = "POSTCODE")
    DBI::dbExecute(con, "
      UPDATE __gnafr_src_d__ SET POSTCODE = p.postcode, postcode_method = p.method
      FROM __gnafr_src_pc__ p
      WHERE __gnafr_src_d__.source_pid = p.id AND __gnafr_src_d__.POSTCODE IS NULL
        AND p.postcode IS NOT NULL")
  }
  stages <- .source_classify(con, source, pid_prefix, overwrite)
  result <- .source_commit(con, source, pid_prefix, overwrite, n_read = nrow(dt),
                           n_added = stages$added)
  summary <- .source_summary(nrow(dt), stages, label = "the source")
  attr(summary, "distances") <- result$distances
  if (isTRUE(verbose)) .source_report(summary, result$distances, source,
                                      proc.time()[["elapsed"]] - timer)
  invisible(summary)
}

.validate_source_name <- function(source) {
  if (!is.character(source) || length(source) != 1L || is.na(source) ||
      !grepl("^[a-z][a-z0-9_]*$", source))
    stop("'source' must be a short lower-case name (letters, digits, '_')", call. = FALSE)
  if (source %in% c("gnaf", "custom"))
    stop("'source' cannot be \"gnaf\" or \"custom\"", call. = FALSE)
  invisible(TRUE)
}

.require_lookup <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_addresses") || !.table_has_rows(con, "gnaf_addresses"))
    stop("gnaf_addresses is empty: load G-NAF first (gnaf_build_db() or ",
         "gnaf_load_psv()), then add other sources.", call. = FALSE)
  if (!"source" %in% DBI::dbListFields(con, "gnaf_addresses"))
    stop("gnaf_addresses has no 'source' column; run gnaf_init(con) to migrate it.",
         call. = FALSE)
  invisible(TRUE)
}

.drop_source_staging <- function(con, tables) {
  for (t in tables) try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", t)), silent = TRUE)
  try(duckdb::duckdb_unregister(con, "__gnafr_src_xy__"), silent = TRUE)
  invisible(NULL)
}

# A number written with letters around it ("2C", "B12") as prefix, digits and
# suffix; NA digits when it is not of that shape.
.split_identifier <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x[!is.na(x) & !nzchar(x)] <- NA_character_
  m <- regmatches(x, regexec("^([A-Z]*)([0-9]+)([A-Z]*)$", x))
  part <- function(k) vapply(m, function(v) if (length(v)) v[[k]] else NA_character_,
                             character(1L))
  nz <- function(v) { v[!is.na(v) & !nzchar(v)] <- NA_character_; v }
  list(prefix = nz(part(2L)), digits = part(3L), suffix = nz(part(4L)),
       bad = !is.na(x) & is.na(part(3L)))
}

# Turn a gnaf_add-style table into __gnafr_src_d__.
.source_stage_table <- function(con, dt, datum) {
  opt <- c("postcode", "street_type", "street_suffix", "number_first",
           "number_first_suffix", "number_last", "number_last_suffix", "flat_type",
           "flat_number", "level_type", "level_number", "lot_number", "building_name",
           "address_site_name", "legal_parcel_id", "geocode_type", "longitude",
           "latitude", "datum")
  for (col in setdiff(opt, names(dt))) set(dt, j = col, value = NA)
  up <- function(x) {
    x <- gsub("[[:space:]]+", " ", toupper(trimws(as.character(x))))
    x[!is.na(x) & !nzchar(x)] <- NA_character_
    x
  }
  for (col in c("street_name", "street_type", "street_suffix", "locality_name", "state",
                "number_first_suffix", "number_last_suffix", "flat_type", "level_type",
                "lot_number", "building_name", "address_site_name", "legal_parcel_id",
                "geocode_type", "datum"))
    set(dt, j = col, value = up(dt[[col]]))
  hit <- dt$street_suffix %in% names(.SOURCE_SUFFIX_CODES)
  set(dt, which(hit), "street_suffix", unname(.SOURCE_SUFFIX_CODES[dt$street_suffix[hit]]))
  flat <- .split_identifier(dt$flat_number)
  level <- .split_identifier(dt$level_number)
  dt[is.na(datum), datum := ..datum]
  bad_datum <- setdiff(unique(dt$datum), names(.SOURCE_DATUMS))
  if (length(bad_datum))
    stop("Unsupported datum: ", paste(bad_datum, collapse = ", "), call. = FALSE)
  stage <- data.table(
    source_pid = dt$source_pid,
    BUILDING_NAME = dt$building_name, property_name = dt$address_site_name,
    # G-NAF always types its flats; an untyped flat number is read as a UNIT.
    FLAT_TYPE_CODE = fifelse(is.na(flat$digits), NA_character_,
                             fifelse(is.na(dt$flat_type), "UNIT", dt$flat_type)),
    FLAT_NUMBER_PREFIX = flat$prefix, FLAT_NUMBER = flat$digits,
    FLAT_NUMBER_SUFFIX = flat$suffix,
    LEVEL_TYPE_CODE = fifelse(is.na(level$digits), NA_character_, dt$level_type),
    LEVEL_NUMBER_PREFIX = level$prefix, LEVEL_NUMBER = level$digits,
    LEVEL_NUMBER_SUFFIX = level$suffix,
    NUMBER_FIRST = suppressWarnings(as.integer(dt$number_first)),
    NUMBER_FIRST_SUFFIX = dt$number_first_suffix,
    NUMBER_LAST = suppressWarnings(as.integer(dt$number_last)),
    NUMBER_LAST_SUFFIX = dt$number_last_suffix,
    LOT_NUMBER = dt$lot_number,
    STREET_NAME = dt$street_name, STREET_TYPE_CODE = dt$street_type,
    STREET_SUFFIX_CODE = dt$street_suffix, LOCALITY_NAME = dt$locality_name,
    STATE = dt$state, POSTCODE = suppressWarnings(as.integer(dt$postcode)),
    legal_parcel_id = dt$legal_parcel_id,
    lat = suppressWarnings(as.numeric(dt$latitude)),
    lon = suppressWarnings(as.numeric(dt$longitude)),
    geocode_type = dt$geocode_type, datum = dt$datum,
    reason = fifelse(flat$bad, "unparseable_unit",
                     fifelse(level$bad, "unparseable_level",
                             fifelse(is.na(dt$street_name), "no_street", NA_character_))))
  # A range needs its first number; the lot is only used without a number.
  stage[is.na(NUMBER_FIRST), `:=`(NUMBER_LAST = NA_integer_, NUMBER_LAST_SUFFIX = NA_character_)]
  stage[!is.na(NUMBER_FIRST), LOT_NUMBER := NA_character_]
  duckdb::duckdb_register(con, "__gnafr_src_in__", stage, overwrite = TRUE)
  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE __gnafr_src_d__ AS
    SELECT source_pid, BUILDING_NAME, property_name, FLAT_TYPE_CODE,
           FLAT_NUMBER_PREFIX, FLAT_NUMBER, FLAT_NUMBER_SUFFIX, LEVEL_TYPE_CODE,
           LEVEL_NUMBER_PREFIX, LEVEL_NUMBER, LEVEL_NUMBER_SUFFIX, NUMBER_FIRST,
           CAST(NULL AS VARCHAR) AS NUMBER_FIRST_PREFIX, NUMBER_FIRST_SUFFIX,
           NUMBER_LAST, CAST(NULL AS VARCHAR) AS NUMBER_LAST_PREFIX, NUMBER_LAST_SUFFIX,
           LOT_NUMBER, CAST(NULL AS VARCHAR) AS LOT_NUMBER_PREFIX,
           CAST(NULL AS VARCHAR) AS LOT_NUMBER_SUFFIX, STREET_NAME, STREET_TYPE_CODE,
           STREET_SUFFIX_CODE, LOCALITY_NAME, STATE, POSTCODE,
           CASE WHEN POSTCODE IS NOT NULL THEN 'supplied' END AS postcode_method,
           legal_parcel_id, lat, lon, geocode_type, datum, reason
    FROM __gnafr_src_in__")
  duckdb::duckdb_unregister(con, "__gnafr_src_in__")
  invisible(NULL)
}

# A postcode for addresses that lack one, from the lookup's own rows (other
# than `exclude_source`'s): the locality's only postcode, else the street's,
# else the nearest address's in the locality. Writes __gnafr_src_pc__
# (id, postcode, method). Column arguments are SQL over the input table;
# `only_missing`, if given, restricts the work to rows where it is NULL.
.source_fill_postcodes <- function(con, input, id, state, locality, street_name,
                                   street_type, lat, lon, exclude_source,
                                   only_missing = NULL) {
  excl <- .sql_string(exclude_source)
  where_missing <- if (is.null(only_missing)) "TRUE" else sprintf("%s IS NULL", only_missing)
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_in_pc__ AS
    SELECT %s AS id, %s AS state, %s AS locality_name, %s AS lat, %s AS lon,
           trim(%s || ' ' || coalesce(%s, '')) AS full_street
    FROM %s WHERE %s",
    id, state, locality, lat, lon, street_name, .street_type_case_sql(street_type),
    input, where_missing))
  on.exit(for (t in c("__gnafr_src_in_pc__", "__gnafr_src_donor__", "__gnafr_src_todo__",
                      "__gnafr_src_near__"))
    try(DBI::dbExecute(con, paste("DROP TABLE IF EXISTS", t)), silent = TRUE), add = TRUE)
  # The lookup's principal rows are authoritative for a locality's postcodes;
  # alias (synonym) rows only speak for names no principal row uses.
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_donor__ AS
    WITH g AS (
      SELECT state, locality_name, street_name, street_type, postcode, latitude,
             longitude, alias_type
      FROM gnaf_addresses
      WHERE state IN (SELECT DISTINCT state FROM __gnafr_src_in_pc__)
        AND locality_name IS NOT NULL AND coalesce(source, '') <> %1$s
    ),
    principal_loc AS (SELECT DISTINCT state, locality_name FROM g WHERE alias_type IS NULL)
    SELECT g.* FROM g
    WHERE g.postcode IS NOT NULL AND (g.alias_type IS NULL OR NOT EXISTS (
      SELECT 1 FROM principal_loc p
      WHERE p.state = g.state AND p.locality_name = g.locality_name))", excl))
  # Stage 1: a locality with one postcode needs no more; a street that lies in
  # one postcode settles the rest of the several-postcode localities.
  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE __gnafr_src_pc__ AS
    WITH loc AS (
      SELECT state, locality_name, count(DISTINCT postcode) AS npc, min(postcode) AS only_pc
      FROM __gnafr_src_donor__ GROUP BY 1, 2
    ),
    st AS (
      SELECT state, locality_name,
             trim(street_name || ' ' || coalesce(street_type, '')) AS full_street,
             min(postcode) AS only_pc
      FROM __gnafr_src_donor__ d
      WHERE EXISTS (SELECT 1 FROM loc WHERE loc.npc > 1 AND loc.state = d.state
                      AND loc.locality_name = d.locality_name)
      GROUP BY 1, 2, 3 HAVING count(DISTINCT postcode) = 1
    )
    SELECT c.id, c.state, c.locality_name, c.lat, c.lon,
           CAST(coalesce(loc.only_pc, st.only_pc) AS INTEGER) AS postcode,
           CASE WHEN loc.only_pc IS NOT NULL THEN 'locality'
                WHEN st.only_pc IS NOT NULL THEN 'street' END AS method
    FROM __gnafr_src_in_pc__ c
    LEFT JOIN loc ON loc.state = c.state AND loc.locality_name = c.locality_name
      AND loc.npc = 1
    LEFT JOIN st ON st.state = c.state AND st.locality_name = c.locality_name
      AND st.full_street = c.full_street")
  # Stage 2: whatever is left in a several-postcode locality takes the postcode
  # of the nearest principal address in it (materialised first, so the
  # distance join only ever sees the unresolved addresses).
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_todo__ AS
    SELECT id, state, locality_name, lat, lon FROM __gnafr_src_pc__ t
    WHERE postcode IS NULL AND lat IS NOT NULL AND lon IS NOT NULL
      AND EXISTS (SELECT 1 FROM gnaf_addresses g
                  WHERE g.state = t.state AND g.locality_name = t.locality_name
                    AND g.alias_type IS NULL AND coalesce(g.source, '') <> %s)", excl))
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_near__ AS
    SELECT t.id,
           arg_min(g.postcode, (g.latitude - t.lat) * (g.latitude - t.lat) +
             ((g.longitude - t.lon) * cos(radians(t.lat))) *
             ((g.longitude - t.lon) * cos(radians(t.lat)))) AS postcode
    FROM __gnafr_src_todo__ t
    JOIN gnaf_addresses g ON g.state = t.state AND g.locality_name = t.locality_name
      AND g.alias_type IS NULL AND g.latitude IS NOT NULL AND g.postcode IS NOT NULL
      AND coalesce(g.source, '') <> %s
    GROUP BY 1", excl))
  DBI::dbExecute(con, "
    UPDATE __gnafr_src_pc__ SET postcode = n.postcode, method = 'nearest'
    FROM __gnafr_src_near__ n
    WHERE __gnafr_src_pc__.id = n.id AND __gnafr_src_pc__.postcode IS NULL")
  invisible(NULL)
}

# A label (already an .exact_key_sql() key) compared loosely: the building
# name set aside, the leading flat word made generic (UNIT), and the spellings
# that differ between sources folded together (SAINT/ST, MOUNT/MT, a hyphen or
# apostrophe in a name, MC CUTCHEON/MCCUTCHEON). Two sources often call one
# unit a SHOP and a UNIT, or write ST KILDA for SAINT KILDA.
#
# `flat_type` is a code (G-NAF stores TNHS, DUPL, SE ...) while the label
# prints its word (TOWNHOUSE, DUPLEX, SUITE), so the word is looked up; a
# database built by an older loader may print the code, so that is tried too.
.source_core_sql <- function(key, flat_type, building_name = "NULL") {
  word <- .flat_type_case_sql(flat_type)
  bkey <- .exact_key_sql(building_name)
  nob <- sprintf("CASE WHEN %2$s IS NOT NULL AND starts_with(%1$s, %3$s || ' ')
                       THEN substr(%1$s, length(%3$s) + 2) ELSE %1$s END",
                 key, building_name, bkey)
  generic <- sprintf("CASE WHEN %2$s IS NULL THEN %1$s
         WHEN starts_with(%1$s, (%3$s) || ' ') THEN 'UNIT ' || substr(%1$s, length(%3$s) + 2)
         WHEN starts_with(%1$s, upper(%2$s) || ' ') THEN 'UNIT ' || substr(%1$s, length(%2$s) + 2)
         ELSE %1$s END", paste0("(", nob, ")"), flat_type, word)
  .source_spelling_sql(generic)
}

.source_spelling_sql <- function(x) {
  x <- sprintf("regexp_replace(%s, '''', '', 'g')", x)
  x <- sprintf("regexp_replace(%s, '([A-Z])-([A-Z])', '\\1 \\2', 'g')", x)
  x <- sprintf("regexp_replace(%s, '\\bSAINT\\b', 'ST', 'g')", x)
  x <- sprintf("regexp_replace(%s, '\\bMOUNT\\b', 'MT', 'g')", x)
  sprintf("regexp_replace(%s, '\\bMC ([A-Z])', 'MC\\1', 'g')", x)
}

# The source's postcode was worked out, not supplied: the address may still be
# the lookup's under another postcode of the locality, if the points agree.
.SOURCE_NO_POSTCODE_M <- 1000

# Label every staged address and sort it into: a reason it cannot be used, in
# the lookup already (same label; or the same written differently, naming one
# address), in the lookup but as several addresses (not linked), loaded from
# this source before, a duplicate within the source, or new. Writes
# __gnafr_src_new__ (with `status`, and the lookup address it links to), and
# the lookup keys __gnafr_src_gk__ / __gnafr_src_prev__.
#
# A lot without a street number names a parcel, and the same lot number turns
# up on several plans along one road (LOT 3 on RP1 and on RP2). Such an
# address is the lookup's only when the two agree on the lot/plan, or one of
# them does not give it; otherwise it is a different address.
.source_classify <- function(con, source, pid_prefix, overwrite) {
  label <- .psv_label_sql(
    NULL, street_name = "d.STREET_NAME", street_type = "d.STREET_TYPE_CODE",
    street_suffix = "d.STREET_SUFFIX_CODE", locality_name = "d.LOCALITY_NAME",
    postcode = "CAST(d.POSTCODE AS VARCHAR)", state_sql = "d.STATE")
  key <- .exact_key_sql
  src <- .sql_string(source)
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_lab__ AS
    WITH lab AS (
      SELECT d.*,
        coalesce(d.reason, CASE
          WHEN d.NUMBER_FIRST IS NULL AND d.LOT_NUMBER IS NULL THEN 'no_number_or_lot'
          WHEN d.POSTCODE IS NULL THEN 'no_postcode' END) AS why,
        %s AS address_label
      FROM __gnafr_src_d__ d
    ),
    keyed AS (SELECT *, %s AS k0 FROM lab)
    SELECT keyed.* EXCLUDE (reason, why, k0), why AS reason,
      CASE WHEN why IS NULL THEN k0 END AS lookup_key,
      CASE WHEN why IS NULL THEN %s END AS core_key,
      NUMBER_FIRST IS NULL AND LOT_NUMBER IS NOT NULL AS lot_only
    FROM keyed",
    label, key("address_label"),
    .source_core_sql("k0", "FLAT_TYPE_CODE", "BUILDING_NAME")))
  on.exit(try(DBI::dbExecute(con, "DROP TABLE IF EXISTS __gnafr_src_lab__"), silent = TRUE),
          add = TRUE)

  # The lookup's labels, exactly and written loosely.
  lookup_keys <- function(where) sprintf("
    WITH g AS (
      SELECT address_detail_pid, %s AS k, flat_type, building_name, postcode,
             longitude, latitude, legal_parcel_id,
             number_first IS NULL AND lot_number IS NOT NULL AS lot_only,
             alias_type IS NULL OR alias_type = 'street_only' AS principal,
             CASE WHEN alias_type IS NOT NULL AND alias_type <> 'street_only'
                  THEN NULLIF(principal_pid, '') END AS principal_pid
      FROM gnaf_addresses
      WHERE %s AND address_label IS NOT NULL
        AND state IN (SELECT DISTINCT STATE FROM __gnafr_src_d__)
    )
    SELECT *, regexp_replace(core, ' [0-9]{4}$', '') AS core_np FROM (
      SELECT address_detail_pid, k, %s AS core, postcode, longitude, latitude,
             legal_parcel_id, lot_only, principal, principal_pid
      FROM g)", key("address_label"), where,
    .source_core_sql("k", "flat_type", "building_name"))
  DBI::dbExecute(con, paste("CREATE OR REPLACE TEMP TABLE __gnafr_src_gk__ AS",
    lookup_keys(sprintf("coalesce(source, '') <> %s", src))))
  DBI::dbExecute(con, paste("CREATE OR REPLACE TEMP TABLE __gnafr_src_prev__ AS",
    lookup_keys(if (isTRUE(overwrite)) "FALSE" else sprintf("source = %s", src))))

  # Every lookup address each source address could be, by tier: 1 the same
  # label, 2 the same written loosely, 3 that without the postcode when the
  # source's postcode was worked out (and the points are close). The best tier
  # decides; it must name one address (aliases fold to their principal).
  parcel_ok <- "NOT (s.lot_only AND g.lot_only AND s.legal_parcel_id IS NOT NULL AND
                     g.legal_parcel_id IS NOT NULL AND s.legal_parcel_id <> g.legal_parcel_id)"
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_hit__ AS
    WITH s AS (
      SELECT source_pid, lookup_key, core_key, lot_only, legal_parcel_id, lat, lon,
             coalesce(postcode_method, 'supplied') <> 'supplied' AS pc_worked_out,
             regexp_replace(core_key, ' [0-9]{4}$', '') AS core_np
      FROM __gnafr_src_lab__ WHERE reason IS NULL
    ),
    hits AS (
      SELECT s.source_pid, 1 AS tier, g.* FROM s JOIN __gnafr_src_gk__ g
        ON g.k = s.lookup_key WHERE %1$s
      UNION ALL
      SELECT s.source_pid, 2, g.* FROM s JOIN __gnafr_src_gk__ g
        ON g.core = s.core_key WHERE %1$s
      UNION ALL
      SELECT s.source_pid, 3, g.* FROM s JOIN __gnafr_src_gk__ g
        ON g.core_np = s.core_np
      WHERE s.pc_worked_out AND %1$s AND g.longitude IS NOT NULL AND s.lon IS NOT NULL
        AND %2$s <= %3$g
    ),
    -- A principal row with the label is the address; an alias row (another
    -- name for some address) only counts when no principal has the label.
    -- G-NAF holds 2 HERALD CLOSE both as an address and as a street alias of
    -- 2 HERALD STREET, and the address itself is the one meant.
    best AS (
      SELECT source_pid, arg_min([tier, CAST(NOT principal AS INTEGER)],
                                 [tier, CAST(NOT principal AS INTEGER)]) AS b
      FROM hits GROUP BY 1
    )
    SELECT h.source_pid, h.tier,
           count(DISTINCT coalesce(h.principal_pid, h.address_detail_pid)) AS n_targets,
           arg_min(coalesce(h.principal_pid, h.address_detail_pid), h.address_detail_pid) AS pid,
           arg_min(h.longitude, h.address_detail_pid) AS glon,
           arg_min(h.latitude, h.address_detail_pid) AS glat
    FROM hits h JOIN best b ON b.source_pid = h.source_pid AND b.b[1] = h.tier
     AND b.b[2] = CAST(NOT h.principal AS INTEGER)
    GROUP BY h.source_pid, h.tier",
    gsub("\n\\s*", " ", parcel_ok),
    .source_metres_sql("s.lon", "s.lat", "g.longitude", "g.latitude"),
    .SOURCE_NO_POSTCODE_M))
  on.exit(try(DBI::dbExecute(con, "DROP TABLE IF EXISTS __gnafr_src_hit__"), silent = TRUE),
          add = TRUE)

  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_src_new__ AS
    WITH s AS (
      SELECT l.*, h.tier, h.n_targets, h.pid AS link_pid, h.glon, h.glat,
        CASE WHEN l.reason IS NOT NULL THEN l.reason
             WHEN h.tier IS NOT NULL AND h.n_targets > 1 THEN 'in_lookup_ambiguous'
             WHEN h.tier = 1 THEN 'in_lookup'
             WHEN h.tier IS NOT NULL THEN 'in_lookup_relaxed'
             WHEN l.core_key IN (SELECT core FROM __gnafr_src_prev__)
               OR (%s || l.source_pid) IN
                  (SELECT address_detail_pid FROM __gnafr_src_prev__)
               THEN 'already_loaded'
        END AS st0
      FROM __gnafr_src_lab__ l LEFT JOIN __gnafr_src_hit__ h USING (source_pid)
    ),
    cand AS (
      -- Lots on different plans are different addresses, even with one label.
      SELECT source_pid, row_number() OVER (
               PARTITION BY core_key, CASE WHEN lot_only THEN legal_parcel_id END
               ORDER BY source_pid) AS rn
      FROM s WHERE st0 IS NULL
    )
    SELECT s.* EXCLUDE (st0),
           coalesce(s.st0, CASE WHEN cand.rn > 1 THEN 'duplicate_label' ELSE 'added' END)
             AS status
    FROM s LEFT JOIN cand USING (source_pid)", .sql_string(pid_prefix)))

  st <- DBI::dbGetQuery(con, "SELECT status, count(*) AS n FROM __gnafr_src_new__ GROUP BY 1")
  get <- function(s) if (s %in% st$status) as.numeric(st$n[st$status == s]) else 0
  methods <- DBI::dbGetQuery(con, "
    SELECT postcode_method AS how, count(*) AS n FROM __gnafr_src_new__
    WHERE postcode_method IS NOT NULL AND postcode_method <> 'supplied'
    GROUP BY 1 ORDER BY 2 DESC")
  list(unparseable_unit = get("unparseable_unit"), unparseable_level = get("unparseable_level"),
       no_street = get("no_street"), no_number_or_lot = get("no_number_or_lot"),
       no_postcode = get("no_postcode"), in_lookup = get("in_lookup"),
       in_lookup_relaxed = get("in_lookup_relaxed"),
       in_lookup_ambiguous = get("in_lookup_ambiguous"),
       already_loaded = get("already_loaded"),
       duplicate_label = get("duplicate_label"), added = get("added"),
       postcode_methods = methods)
}

# Transform lon/lat to GDA2020 with PROJ, by each row's declared datum.
.source_to_gda2020 <- function(pts) {
  pts[, `:=`(lon2020 = lon, lat2020 = lat)]
  for (datum in setdiff(unique(pts$datum), "GDA2020")) {
    rows <- which(pts$datum == datum & !is.na(pts$lon) & !is.na(pts$lat))
    if (!length(rows)) next
    out <- sf::sf_project(.SOURCE_DATUMS[[datum]], .SOURCE_DATUMS[["GDA2020"]],
                          cbind(pts$lon[rows], pts$lat[rows]))
    data.table::set(pts, rows, "lon2020", out[, 1L])
    data.table::set(pts, rows, "lat2020", out[, 2L])
  }
  pts
}

# Convert, insert, link, record and refresh, in one transaction.
.source_commit <- function(con, source, pid_prefix, overwrite, n_read, n_added) {
  src <- .sql_string(source)
  prefix <- .sql_string(pid_prefix)
  pts <- data.table::setDT(DBI::dbGetQuery(con, "
    SELECT source_pid, lon, lat, datum FROM __gnafr_src_new__
    WHERE status IN ('added', 'in_lookup', 'in_lookup_relaxed', 'already_loaded')"))
  pts <- .source_to_gda2020(pts)
  duckdb::duckdb_register(con, "__gnafr_src_xy__", pts[, .(source_pid, lon2020, lat2020)],
                          overwrite = TRUE)
  clash <- DBI::dbGetQuery(con, sprintf("
    SELECT count(*) AS n FROM __gnafr_src_new__ n
    WHERE n.status = 'added' AND (
      (%1$s || n.source_pid) IN (SELECT address_detail_pid FROM gnaf_addresses
                                 WHERE coalesce(source, '') <> %2$s)
      OR (%1$s || n.source_pid) IN (SELECT address_detail_pid FROM custom_addresses))",
    prefix, src))$n
  if (clash > 0L)
    stop(clash, " address(es) would reuse the PID of an existing address; ",
         "nothing was added.", call. = FALSE)

  DBI::dbBegin(con)
  committed <- FALSE
  on.exit(if (!committed) try(DBI::dbRollback(con), silent = TRUE), add = TRUE)
  if (isTRUE(overwrite))
    DBI::dbExecute(con, sprintf("DELETE FROM gnaf_addresses WHERE source = %s", src))
  if (n_added > 0) .source_insert(con, source, pid_prefix)
  .source_write_links(con, source, pid_prefix)
  pruned <- .prune_source_links(con)
  distances <- .source_distances(con, source)
  DBI::dbExecute(con, sprintf("DELETE FROM address_sources WHERE source = %s", src))
  DBI::dbExecute(con, sprintf("
    INSERT INTO address_sources
    SELECT %s, %s, now(), %s, %s,
           (SELECT count(*) FROM address_source_links
            WHERE source = %s AND link_kind <> 'added'), %s, %s",
    src, prefix, n_read, n_added, src,
    if (is.na(distances$median_m)) "NULL" else distances$median_m, distances$n_far))
  .refresh_after_load(con)
  DBI::dbCommit(con)
  committed <- TRUE
  if (nrow(pruned))
    warning("Links from other sources to addresses that no longer exist were removed (",
            paste(sprintf("%s: %d", pruned$source, pruned$n), collapse = ", "),
            "); add those sources again to place their addresses.", call. = FALSE)
  list(distances = distances)
}

.source_insert <- function(con, source, pid_prefix) {
  type_sql <- .street_type_case_sql("n.STREET_TYPE_CODE")
  number <- function(prefix, digits, suffix) sprintf(
    "CASE WHEN %2$s IS NOT NULL THEN coalesce(%1$s, '') || CAST(TRY_CAST(%2$s AS INTEGER) AS VARCHAR) || coalesce(%3$s, '') END",
    prefix, digits, suffix)
  DBI::dbExecute(con, sprintf("
    INSERT INTO gnaf_addresses (
      address_detail_pid, address_label, address_site_name, building_name,
      flat_type, flat_number, level_type, level_number, number_first, number_last,
      lot_number, street_name, street_type, street_suffix, locality_name, state,
      postcode, longitude, latitude, source, alias_type, date_created,
      legal_parcel_id, mb_code, alias_principal, principal_pid,
      primary_secondary, primary_pid, geocode_type)
    SELECT
      %1$s || n.source_pid, n.address_label, n.property_name, n.BUILDING_NAME,
      n.FLAT_TYPE_CODE, %2$s, n.LEVEL_TYPE_CODE, %3$s, n.NUMBER_FIRST, n.NUMBER_LAST,
      n.LOT_NUMBER, n.STREET_NAME, (%4$s), n.STREET_SUFFIX_CODE, n.LOCALITY_NAME, n.STATE,
      n.POSTCODE, x.lon2020, x.lat2020, %5$s, NULL, NULL, n.legal_parcel_id,
      NULL, 'PRINCIPAL', NULL, NULL, NULL, n.geocode_type
    FROM __gnafr_src_new__ n
    JOIN __gnafr_src_xy__ x USING (source_pid)
    WHERE n.status = 'added'",
    .sql_string(pid_prefix),
    number("n.FLAT_NUMBER_PREFIX", "n.FLAT_NUMBER", "n.FLAT_NUMBER_SUFFIX"),
    number("n.LEVEL_NUMBER_PREFIX", "n.LEVEL_NUMBER", "n.LEVEL_NUMBER_SUFFIX"),
    type_sql, .sql_string(source)))
  invisible(NULL)
}

# One link per source record that is in the lookup: to the lookup address it
# agrees with (an alias row stands for its principal), with the source's
# point and the distance between the two. Records this source added, now or
# before, link to their own row.
.source_write_links <- function(con, source, pid_prefix) {
  src <- .sql_string(source)
  DBI::dbExecute(con, sprintf("DELETE FROM address_source_links WHERE source = %s", src))
  # Already loaded from this source before: its own row.
  prev <- sprintf("
    SELECT n.source_pid, 'added' AS link_kind,
           arg_min(coalesce(g.principal_pid, g.address_detail_pid),
                   [CAST(NOT g.principal AS INTEGER)::VARCHAR, g.address_detail_pid]) AS pid,
           arg_min(g.longitude, [CAST(NOT g.principal AS INTEGER)::VARCHAR, g.address_detail_pid]) AS glon,
           arg_min(g.latitude, [CAST(NOT g.principal AS INTEGER)::VARCHAR, g.address_detail_pid]) AS glat
    FROM __gnafr_src_new__ n JOIN __gnafr_src_prev__ g
      ON g.core = n.core_key OR g.address_detail_pid = %s || n.source_pid
    WHERE n.status = 'already_loaded'
    GROUP BY n.source_pid", .sql_string(pid_prefix))
  # In the lookup: the one address .source_classify() settled on.
  found <- "
    SELECT source_pid,
           CASE status WHEN 'in_lookup' THEN 'exact' ELSE 'relaxed' END AS link_kind,
           link_pid AS pid, glon, glat
    FROM __gnafr_src_new__ WHERE status IN ('in_lookup', 'in_lookup_relaxed')"
  DBI::dbExecute(con, sprintf("
    INSERT INTO address_source_links
    WITH t AS (
      %1$s
      UNION ALL %2$s
      UNION ALL
      SELECT source_pid, 'added', %3$s || source_pid, NULL, NULL
      FROM __gnafr_src_new__ WHERE status = 'added'
    )
    SELECT t.pid, %4$s, t.source_pid, t.link_kind, x.lon2020, x.lat2020,
           CASE WHEN t.link_kind = 'added' THEN 0 ELSE %5$s END,
           n.legal_parcel_id, n.geocode_type, now()
    FROM t
    JOIN __gnafr_src_new__ n USING (source_pid)
    LEFT JOIN __gnafr_src_xy__ x USING (source_pid)",
    found, prev,
    .sql_string(pid_prefix), src,
    .source_metres_sql("x.lon2020", "x.lat2020", "t.glon", "t.glat")))
  invisible(NULL)
}

# Links to addresses that are gone (a source removed or reloaded, or G-NAF
# reloaded) are dropped. Returns counts of dropped links by source.
.prune_source_links <- function(con) {
  if (!DBI::dbExistsTable(con, "address_source_links")) return(data.table(source = character(), n = integer()))
  gone <- setDT(DBI::dbGetQuery(con, "
    SELECT source, count(*) AS n FROM address_source_links l
    WHERE NOT EXISTS (SELECT 1 FROM gnaf_addresses g
                      WHERE g.address_detail_pid = l.address_detail_pid)
    GROUP BY 1 ORDER BY 1"))
  if (nrow(gone))
    DBI::dbExecute(con, "
      DELETE FROM address_source_links
      WHERE address_detail_pid NOT IN (SELECT address_detail_pid FROM gnaf_addresses)")
  gone
}

.source_distances <- function(con, source) {
  d <- DBI::dbGetQuery(con, sprintf("
    SELECT count(distance_m) AS n, median(distance_m) AS median_m,
           quantile_cont(distance_m, 0.9) AS p90_m,
           count(*) FILTER (WHERE distance_m > %2$g) AS n_far,
           count(*) FILTER (WHERE distance_m > 250) AS n_far_250
    FROM address_source_links
    WHERE source = %1$s AND link_kind <> 'added'", .sql_string(source), .SOURCE_FAR_M))
  as.list(d)
}

# Rebuild everything that depends on gnaf_addresses after rows were added or
# removed: locality and street-type indexes, exact-label index, deterministic
# keys, planner statistics, and the match cache.
.refresh_after_load <- function(con) {
  .rebuild_locality_index(con)
  if (DBI::dbExistsTable(con, "gnaf_street_type_index"))
    .rebuild_street_type_index(con)
  state <- tryCatch(.exact_index_state_any(con), error = function(e) NULL)
  if (!is.null(state)) .rebuild_exact_index(con, variants = state$variants)
  if (DBI::dbExistsTable(con, "gnaf_det_keys")) .rebuild_det_keys(con)
  DBI::dbExecute(con, "ANALYZE gnaf_addresses")
  DBI::dbExecute(con, "ANALYZE gnaf_locality_index")
  if (DBI::dbExistsTable(con, "gnaf_street_type_index"))
    DBI::dbExecute(con, "ANALYZE gnaf_street_type_index")
  .invalidate_match_cache(con)
  invisible(NULL)
}

.source_summary <- function(n_read, stages, label = "the source",
                            lookup = "the lookup") {
  usable <- n_read - stages$unparseable_unit - stages$unparseable_level -
    stages$no_street - stages$no_number_or_lot - stages$no_postcode
  out <- data.table(
    stage = c("Records supplied", "Unusable: unit number not understood",
              "Unusable: level number not understood", "Unusable: no street name",
              "Unusable: no street number or lot", "Unusable: no postcode",
              "Usable addresses", sprintf("Already in %s (same label)", lookup),
              sprintf("Already in %s (same address written differently)", lookup),
              sprintf("In %s as more than one address (not linked)", lookup),
              sprintf("Already loaded from %s", label),
              sprintf("Duplicate label within %s", label), "Added"),
    n = as.numeric(c(n_read, stages$unparseable_unit, stages$unparseable_level,
                     stages$no_street, stages$no_number_or_lot, stages$no_postcode, usable,
                     stages$in_lookup, stages$in_lookup_relaxed, stages$in_lookup_ambiguous,
                     stages$already_loaded, stages$duplicate_label, stages$added)),
    pct_of = c("records supplied", rep("records supplied", 6L),
               rep("usable addresses", 6L)))
  base <- c(rep(n_read, 7L), rep(usable, 6L))
  out[, pct := round(100 * n / pmax(base, 1), 2)]
  setcolorder(out, c("stage", "n", "pct", "pct_of"))
  out[]
}

.source_report <- function(summary, distances, source, elapsed) {
  fmt <- function(n) format(n, big.mark = ",", scientific = FALSE)
  lines <- sprintf("  %-66s %11s  %6.2f%% of %s", summary$stage, fmt(summary$n),
                   summary$pct, summary$pct_of)
  message(sprintf("\n%s load summary\n", source), paste(lines, collapse = "\n"))
  .source_distance_message(distances)
  message(sprintf("Done in %.0f s.", elapsed))
}

.source_distance_message <- function(d) {
  if (is.null(d) || !isTRUE(d$n > 0)) return(invisible(NULL))
  fmt <- function(n) format(n, big.mark = ",", scientific = FALSE)
  message(sprintf(paste0("\nPoints: for %s addresses also in the lookup, the source's ",
                         "point is a median %.1f m from the lookup's (90%% within %.0f m); ",
                         "%s are more than %g m apart and %s more than 250 m."),
                  fmt(d$n), d$median_m, d$p90_m, fmt(d$n_far), .SOURCE_FAR_M,
                  fmt(d$n_far_250)))
}

#' Remove an address source
#'
#' Deletes the addresses a source added and its links to the lookup, then
#' rebuilds the indexes. Links other sources made to the removed addresses are
#' dropped too, with a warning: add those sources again to place them.
#'
#' @param con DBI connection, opened for writing.
#' @param source The source's name, as given to \code{\link{gnaf_add_source}}
#'   (\code{"pli"} for \code{\link{gnaf_load_pli}}).
#' @return Invisibly, the number of addresses removed.
#' @export
gnaf_remove_source <- function(con, source) {
  .validate_source_name(source)
  .ensure_source_tables(con)
  src <- .sql_string(source)
  DBI::dbBegin(con)
  committed <- FALSE
  on.exit(if (!committed) try(DBI::dbRollback(con), silent = TRUE), add = TRUE)
  n <- DBI::dbExecute(con, sprintf("DELETE FROM gnaf_addresses WHERE source = %s", src))
  DBI::dbExecute(con, sprintf("DELETE FROM address_source_links WHERE source = %s", src))
  DBI::dbExecute(con, sprintf("DELETE FROM address_sources WHERE source = %s", src))
  pruned <- .prune_source_links(con)
  .refresh_after_load(con)
  DBI::dbCommit(con)
  committed <- TRUE
  if (nrow(pruned))
    warning("Links from other sources to the removed addresses were dropped (",
            paste(sprintf("%s: %d", pruned$source, pruned$n), collapse = ", "),
            "); add those sources again to place their addresses.", call. = FALSE)
  invisible(n)
}

# After G-NAF is reloaded: drop links to addresses that are gone, and say
# which sources were added on top of the old G-NAF.
.sources_after_gnaf_reload <- function(con) {
  if (!DBI::dbExistsTable(con, "address_sources")) return(invisible(NULL))
  pruned <- .prune_source_links(con)
  loaded <- DBI::dbGetQuery(con, "SELECT source FROM address_sources ORDER BY loaded_at")$source
  if (length(loaded))
    warning("G-NAF was reloaded under address sources added earlier (",
            paste(loaded, collapse = ", "), "). Add them again with overwrite = TRUE ",
            "so addresses G-NAF now has are not held twice.",
            if (nrow(pruned)) sprintf(" %d link(s) to removed addresses were dropped.",
                                      sum(pruned$n)) else "",
            call. = FALSE)
  invisible(NULL)
}

#' Points from every source for matched addresses
#'
#' For each matched row of a \code{\link{gnaf_match}} result, returns one row
#' for the lookup address itself and one for each other source that holds the
#' same address, with that source's point, its own ID and parcel, and the
#' distance from the lookup's point.
#'
#' @param results A data.table from \code{gnaf_match()}.
#' @param con The connection the results came from.
#' @return A data.table with \code{input_id}, \code{match_rank},
#'   \code{address_detail_pid}, then \code{source}, \code{source_pid},
#'   \code{link_kind} (\code{lookup} for the address itself, \code{exact} or
#'   \code{relaxed} for another source's record), \code{longitude},
#'   \code{latitude}, \code{distance_m}, \code{legal_parcel_id} and
#'   \code{geocode_type}.
#' @export
gnaf_join_sources <- function(results, con) {
  if (!is.data.frame(results) || !"address_detail_pid" %in% names(results))
    stop("'results' must be a gnaf_match() result", call. = FALSE)
  m <- copy(as.data.table(results))
  if ("matched" %in% names(m)) m <- m[matched %in% TRUE]
  for (col in setdiff(c("input_id", "match_rank", "source", "longitude", "latitude",
                        "legal_parcel_id", "geocode_type"), names(m)))
    set(m, j = col, value = NA)
  own <- m[, .(input_id, match_rank, address_detail_pid, source, source_pid = address_detail_pid,
               link_kind = "lookup", longitude, latitude, distance_m = 0,
               legal_parcel_id, geocode_type)]
  key <- .source_link_key(m)
  linked <- if (length(key) && DBI::dbExistsTable(con, "address_source_links")) {
    duckdb::duckdb_register(con, "__gnafr_link_keys__",
                            data.frame(address_key = unique(key)), overwrite = TRUE)
    on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_link_keys__"), silent = TRUE),
            add = TRUE)
    setDT(DBI::dbGetQuery(con, "
      SELECT l.address_detail_pid AS address_key, l.source, l.source_pid, l.link_kind,
             l.longitude, l.latitude, l.distance_m, l.legal_parcel_id, l.geocode_type
      FROM address_source_links l JOIN __gnafr_link_keys__ k
        ON k.address_key = l.address_detail_pid
      WHERE l.link_kind <> 'added'"))
  } else NULL
  if (is.null(linked) || !nrow(linked)) {
    setorderv(own, c("input_id", "match_rank"))
    return(own[])
  }
  m[, address_key := key]
  other <- m[, .(input_id, match_rank, address_detail_pid, address_key)][
    linked, on = "address_key", nomatch = 0L, allow.cartesian = TRUE]
  other[, address_key := NULL]
  out <- rbindlist(list(own, other), use.names = TRUE, fill = TRUE)
  out[, .ord := fifelse(link_kind == "lookup", 0L, 1L)]
  setorderv(out, c("input_id", "match_rank", ".ord", "source"))
  out[, .ord := NULL]
  out[]
}

# The lookup address a link would name: an alias stands for its principal.
.source_link_key <- function(m) {
  col <- function(x) if (x %in% names(m)) as.character(m[[x]]) else rep(NA_character_, nrow(m))
  alias_type <- col("alias_type")
  principal <- col("principal_pid")
  alias <- !is.na(alias_type) & alias_type != "street_only" &
    !is.na(principal) & nzchar(principal)
  fifelse(alias, principal, col("address_detail_pid"))
}

# n_sources and source_distance_m for matched rows, when any links exist.
.append_source_agreement <- function(out, con) {
  if (!DBI::dbExistsTable(con, "address_source_links") ||
      !.table_has_rows(con, "address_source_links") || !nrow(out))
    return(out)
  if (!all(c("address_detail_pid", "matched") %in% names(out))) return(out)
  key <- .source_link_key(out)
  keys <- unique(key[!is.na(key) & out$matched %in% TRUE])
  set(out, j = "n_sources", value = fifelse(out$matched %in% TRUE, 1L, NA_integer_))
  set(out, j = "source_distance_m", value = NA_real_)
  if (!length(keys)) return(out)
  duckdb::duckdb_register(con, "__gnafr_link_keys__", data.frame(address_key = keys),
                          overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_link_keys__"), silent = TRUE), add = TRUE)
  agg <- setDT(DBI::dbGetQuery(con, "
    SELECT l.address_detail_pid AS address_key, count(DISTINCT l.source) AS n_other,
           max(l.distance_m) AS max_m
    FROM address_source_links l JOIN __gnafr_link_keys__ k
      ON k.address_key = l.address_detail_pid
    WHERE l.link_kind <> 'added'
    GROUP BY 1"))
  if (!nrow(agg)) return(out)
  i <- match(key, agg$address_key)
  hit <- which(!is.na(i) & out$matched %in% TRUE)
  set(out, hit, "n_sources", as.integer(1L + agg$n_other[i[hit]]))
  set(out, hit, "source_distance_m", agg$max_m[i[hit]])
  out
}
