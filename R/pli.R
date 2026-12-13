# Queensland Property Location Index (PLI)
#
# The PLI is the State of Queensland's own address dataset (Lands Address
# Location Framework). It overlaps heavily with G-NAF but carries addresses
# that G-NAF has not yet picked up. gnaf_load_pli() adds the ones G-NAF does
# not already have to gnaf_addresses, wrangled as the G-NAF loaders wrangle
# their own data so that they match, rank and index like any other address.

# Columns of the pipe-delimited text file, in file order.
.PLI_COLUMNS <- c(
  "ADDRESS_PID", "PLAN", "LOT", "LOTPLAN_STATUS", "ADDRESS_STATUS",
  "ADDRESS_STANDARD", "UNIT_TYPE", "UNIT_NUMBER", "UNIT_SUFFIX",
  "PROPERTY_NAME", "STREET_NO_1", "STREET_NO_1_SUFFIX", "STREET_NO_2",
  "STREET_NO_2_SUFFIX", "STREET_NAME", "STREET_TYPE", "STREET_SUFFIX",
  "LOCALITY", "LOCAL_AUTHORITY", "LGA_CODE", "LATITUDE", "LONGITUDE",
  "GEOCODE_TYPE", "DATUM"
)

# Coordinate reference systems the PLI can be supplied in, and G-NAF's own.
.PLI_DATUMS <- c(GDA94 = "EPSG:4283", GDA2020 = "EPSG:7844")

# Lots that stand for "no lot": a lot-only address is only usable with a real one.
.PLI_NULL_LOTS <- c("0", "9999")

# The PLI spells street directions out; G-NAF stores (and prints) their codes.
.PLI_SUFFIX_CODES <- c(EAST = "E", WEST = "W", NORTH = "N", SOUTH = "S",
                       CENTRAL = "CN")

#' Add Queensland Property Location Index addresses to the database
#'
#' Adds the addresses in the Queensland Property Location Index (PLI) that
#' G-NAF does not already contain. Run it after the database is built (see
#' \code{\link{gnaf_build_db}}). The walkthrough is \file{Adding PLI.md} at the
#' top level of the source repository; it is not part of the installed package.
#'
#' The PLI ("Property address Queensland - Text data package") can be
#' downloaded from the Queensland Spatial Catalogue
#' (\url{https://qldspatial.information.qld.gov.au/catalogue/custom/detail.page?fid=\{F878C43D-3087-4102-8F28-1CFEA49B34F1\}}).
#' Pass either the downloaded \file{.zip} or the \file{.txt} inside it.
#'
#' Each PLI address is wrangled the way the G-NAF loaders wrangle theirs:
#' \itemize{
#'   \item The label is built by the same code as G-NAF's, so it reads the
#'     same: flat, number, street, then \code{LOCALITY QLD POSTCODE}. Flat,
#'     street-number and range suffixes are kept in the label as G-NAF keeps
#'     them, street directions become G-NAF's codes (\code{EAST} as \code{E}),
#'     street types are canonicalised, and the PLI's \code{UNIT_TYPE} \code{U}
#'     is G-NAF's \code{UNIT}. The PLI's property name is a site name, not a
#'     building name: as with G-NAF's own \code{address_site_name} it is stored
#'     in that column and left out of the label.
#'   \item A lot is used only when there is no street number:
#'     \code{LOT 24 SMITH ROAD, ...}, with \code{lot_number} set. The lot and
#'     plan are always kept in \code{legal_parcel_id} (\code{lot/plan}).
#'   \item The PLI has no state or postcode. The state is \code{QLD}; the
#'     postcode is taken from G-NAF: the locality's only postcode, else the
#'     postcode G-NAF gives that street in the locality, else the postcode of
#'     the nearest G-NAF address in the locality. The PLI's own \code{(LGA)}
#'     suffix on ambiguous locality names is dropped.
#'   \item Coordinates are converted to GDA2020, the datum G-NAF uses, when
#'     the file declares GDA94 (it does), using PROJ's standard GDA94 to GDA2020
#'     transformation.
#'   \item An address that appears on several parcels or with several geocodes
#'     is one address; its property-centroid geocode is kept.
#' }
#'
#' Only addresses whose label G-NAF does not already have (in any of its
#' principal or alias rows, compared with case, commas, full stops and spacing
#' ignored) are added, as principal rows with \code{source = "pli"} and PIDs
#' \code{PLI<address_pid>} (G-NAF PIDs begin \code{GA}, so they cannot collide;
#' this is checked, as is any clash with a custom address). Two sources often
#' describe one address with a different building name (or none), or call a
#' unit a \code{SHOP} or \code{SUITE} where the other says \code{UNIT}; such an
#' address is not added, and the summary counts it separately from an exact
#' label match. Addresses already loaded from an earlier PLI file count as
#' already present, and a label that occurs twice in the PLI is added once.
#'
#' A PLI address G-NAF already has is not added, but it is not thrown away
#' either: it is linked to the G-NAF address in \code{address_source_links},
#' with the PLI's point (converted to GDA2020), its PID, its lot/plan and the
#' distance from G-NAF's point. \code{\link{gnaf_match}} then reports
#' \code{n_sources} and \code{source_distance_m} for each match, and
#' \code{\link{gnaf_join_sources}} returns both points.
#'
#' A summary of what was in G-NAF already and what was added is printed and
#' returned, with how far apart the two sources' points are.
#'
#' This is \code{\link{gnaf_add_source}} with the PLI's own reading and
#' cleaning in front. After loading, the street-type and locality indexes, the
#' exact-label index (when the database has one), the deterministic keys and
#' the match cache are refreshed. Reloading G-NAF does not remove PLI rows (it
#' warns); run this again with \code{overwrite = TRUE} afterwards, so PLI
#' addresses G-NAF now has are not added twice. \code{gnaf_build_db(sources =
#' list(pli = path))} does both steps in one call, and
#' \code{gnaf_remove_source(con, "pli")} takes the PLI out again.
#'
#' @param con DBI connection from \code{gnaf_connect}, opened for writing, to a
#'   database that already holds G-NAF.
#' @param path Path to \file{DP_PROP_LOCATION_INDEX_QLD.zip} or the
#'   \file{.txt} file inside it.
#' @param overwrite If \code{TRUE}, removes PLI rows loaded earlier
#'   (\code{source = "pli"}) before adding. Default \code{FALSE}.
#' @param address_status PLI address statuses to consider: \code{"P"} (primary)
#'   and \code{"A"} (alternate) by default.
#' @param include_deleted_lotplans If \code{TRUE}, also consider addresses whose
#'   lot on plan is flagged \code{D}. Default \code{FALSE}.
#' @param verbose If \code{TRUE} (default), print progress and the summary.
#' @return Invisibly, a \code{data.table} with one row per stage
#'   (\code{stage}, \code{n}, \code{pct}) describing what happened to the PLI
#'   records, with \code{pct} taken over \code{n} of the unique addresses
#'   considered. Attributes \code{datum} and \code{coordinate_check} describe
#'   the coordinate conversion and its check against G-NAF, \code{distances}
#'   how far the PLI's points lie from G-NAF's for addresses in both, and
#'   \code{postcode_methods} counts the addresses given a postcode from the
#'   locality, the street or the nearest address.
#' @export
gnaf_load_pli <- function(con, path, overwrite = FALSE,
                          address_status = c("P", "A"),
                          include_deleted_lotplans = FALSE, verbose = TRUE) {
  for (arg in c("overwrite", "include_deleted_lotplans", "verbose")) {
    value <- get(arg)
    if (!is.logical(value) || length(value) != 1L || is.na(value))
      stop("'", arg, "' must be TRUE or FALSE", call. = FALSE)
  }
  if (!is.character(address_status) || length(address_status) == 0L ||
      anyNA(address_status))
    stop("'address_status' must be a character vector of PLI address status codes",
         call. = FALSE)
  address_status <- toupper(address_status)
  if (!DBI::dbExistsTable(con, "gnaf_addresses") ||
      !.table_has_rows(con, "gnaf_addresses"))
    stop("gnaf_addresses is empty: load G-NAF first (gnaf_build_db() or ",
         "gnaf_load_psv()), then add the PLI.", call. = FALSE)
  if (!"source" %in% DBI::dbListFields(con, "gnaf_addresses"))
    stop("gnaf_addresses has no 'source' column; run gnaf_init(con) to migrate it.",
         call. = FALSE)
  if (DBI::dbGetQuery(con, "
        SELECT count(*) AS n FROM gnaf_addresses
        WHERE state = 'QLD' AND coalesce(source, '') <> 'pli' AND postcode IS NOT NULL
      ")$n == 0L)
    stop("gnaf_addresses holds no Queensland G-NAF addresses to take postcodes ",
         "from: load QLD first (gnaf_build_db(states = \"QLD\")).", call. = FALSE)

  say <- function(...) if (isTRUE(verbose)) message(...)
  timer <- proc.time()[["elapsed"]]
  file <- .pli_resolve_path(path)
  on.exit(if (!is.null(file$cleanup)) unlink(file$cleanup, recursive = TRUE), add = TRUE)
  .pli_check_header(file$path)

  .ensure_source_tables(con)
  # The staging tables, and the registered __gnafr_src_xy__ data frame (which
  # DROP TABLE cannot remove), go when the load returns.
  on.exit(.drop_source_staging(con, c(
    "__gnafr_pli_raw__", "__gnafr_pli_clean__", "__gnafr_src_d__", "__gnafr_src_pc__",
    "__gnafr_src_gk__", "__gnafr_src_prev__", "__gnafr_src_new__")), add = TRUE)

  say("Reading ", basename(file$path), " ...")
  .pli_read_raw(con, file$path)
  n_read <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM __gnafr_pli_raw__")$n
  say("  ", format(n_read, big.mark = ","), " PLI records.")
  datums <- DBI::dbGetQuery(con, "
    SELECT upper(trim(datum)) AS datum, count(*) AS n
    FROM __gnafr_pli_raw__ GROUP BY 1")
  unknown <- setdiff(datums$datum, names(.PLI_DATUMS))
  if (length(unknown))
    stop("Unsupported DATUM in the PLI file: ", paste(unknown, collapse = ", "),
         ". Supported: ", paste(names(.PLI_DATUMS), collapse = ", "), ".",
         call. = FALSE)

  say("Cleaning and de-duplicating addresses ...")
  counts <- .pli_stage_clean(con, address_status, include_deleted_lotplans)
  say("Resolving postcodes from G-NAF ...")
  .source_fill_postcodes(con, "__gnafr_pli_clean__", id = "address_pid", state = "'QLD'",
                         locality = "locality_name", street_name = "street_name",
                         street_type = "street_type", lat = "lat", lon = "lon",
                         exclude_source = "pli")
  .pli_stage_d(con)
  say("Building G-NAF style labels and comparing them with G-NAF ...")
  stages <- .source_classify(con, "pli", "PLI", overwrite)
  say("Converting coordinates to GDA2020, adding new addresses and linking the rest ...")
  result <- .source_commit(con, "pli", "PLI", overwrite, n_read = n_read,
                           n_added = stages$added)
  check <- .pli_coordinate_check(con)

  summary <- .pli_summary(n_read, counts, stages)
  attr(summary, "datum") <- datums
  attr(summary, "postcode_methods") <- stages$postcode_methods
  attr(summary, "coordinate_check") <- check
  attr(summary, "distances") <- result$distances
  if (isTRUE(verbose))
    .pli_report(summary, check, result$distances, proc.time()[["elapsed"]] - timer)
  invisible(summary)
}

# A .zip is unpacked to a temporary directory; the .txt inside is returned.
.pli_resolve_path <- function(path) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !file.exists(path))
    stop("'path' must be an existing PLI .zip or .txt file", call. = FALSE)
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  if (!grepl("\\.zip$", path, ignore.case = TRUE))
    return(list(path = path, cleanup = NULL))
  members <- utils::unzip(path, list = TRUE)$Name
  txt <- members[grepl("\\.txt$", members, ignore.case = TRUE)]
  if (length(txt) != 1L)
    stop("Expected exactly one .txt file in the PLI zip; found ", length(txt),
         call. = FALSE)
  dir <- tempfile("gnafr_pli_")
  dir.create(dir)
  utils::unzip(path, files = txt, exdir = dir)
  list(path = normalizePath(file.path(dir, txt), winslash = "/", mustWork = TRUE),
       cleanup = dir)
}

# The file must be the 24-column PLI extract, in the documented order.
.pli_check_header <- function(file) {
  bytes <- readBin(file, "raw", 8192L)
  if (length(bytes) >= 3L && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf))))
    bytes <- bytes[-(1:3)]
  end <- which(bytes %in% as.raw(c(0x0a, 0x0d)))[1L]
  if (is.na(end))
    stop("This does not look like the PLI text file: no header line.", call. = FALSE)
  first <- rawToChar(bytes[seq_len(end - 1L)])
  cols <- toupper(trimws(strsplit(first, "|", fixed = TRUE)[[1L]]))
  if (length(cols) != length(.PLI_COLUMNS))
    stop("This does not look like the PLI text file: expected ",
         length(.PLI_COLUMNS), " pipe-delimited columns, found ", length(cols),
         ".", call. = FALSE)
  if (!identical(cols, .PLI_COLUMNS))
    stop("Unexpected PLI columns. Expected, in order: ",
         paste(.PLI_COLUMNS, collapse = ", "), ".", call. = FALSE)
  invisible(TRUE)
}

.pli_read_raw <- function(con, file) {
  names <- paste0("'", tolower(.PLI_COLUMNS), "'", collapse = ", ")
  DBI::dbExecute(con, sprintf(
    "CREATE OR REPLACE TEMP TABLE __gnafr_pli_raw__ AS
     SELECT * FROM read_csv('%s', delim = '|', header = true, all_varchar = true,
                            quote = '', escape = '', names = [%s])",
    gsub("'", "''", file, fixed = TRUE), names))
  invisible(NULL)
}

# One clean, G-NAF-shaped row per PLI address (PID).
.pli_stage_clean <- function(con, address_status, include_deleted_lotplans) {
  statuses <- paste0("'", gsub("'", "''", address_status), "'", collapse = ", ")
  suffix_case <- paste(sprintf("WHEN '%s' THEN '%s'", names(.PLI_SUFFIX_CODES),
                               .PLI_SUFFIX_CODES), collapse = " ")
  null_lots <- paste0("'", .PLI_NULL_LOTS, "'", collapse = ", ")
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_pli_clean__ AS
    WITH r AS (
      SELECT
        trim(address_pid) AS address_pid,
        NULLIF(trim(plan), '') AS plan,
        NULLIF(upper(trim(lot)), '') AS lot,
        coalesce(upper(NULLIF(trim(lotplan_status), '')), '') AS lotplan_status,
        upper(trim(address_status)) AS address_status,
        upper(NULLIF(trim(unit_type), '')) AS unit_type,
        upper(NULLIF(trim(unit_number), '')) AS unit_number,
        upper(NULLIF(trim(unit_suffix), '')) AS unit_suffix,
        NULLIF(regexp_replace(upper(trim(property_name)), '\\s+', ' ', 'g'), '')
          AS property_name,
        TRY_CAST(NULLIF(trim(street_no_1), '') AS INTEGER) AS number_first,
        upper(NULLIF(trim(street_no_1_suffix), '')) AS number_first_suffix,
        TRY_CAST(NULLIF(trim(street_no_2), '') AS INTEGER) AS number_last_raw,
        upper(NULLIF(trim(street_no_2_suffix), '')) AS number_last_suffix_raw,
        regexp_replace(upper(trim(street_name)), '\\s+', ' ', 'g') AS street_name,
        upper(NULLIF(NULLIF(trim(street_type), ''), 'XXX')) AS street_type,
        CASE upper(trim(street_suffix)) %s
             ELSE NULLIF(upper(trim(street_suffix)), '') END AS street_suffix,
        regexp_replace(regexp_replace(upper(trim(locality)),
                       '\\s*\\([^)]*\\)\\s*$', ''), '\\s+', ' ', 'g') AS locality_name,
        TRY_CAST(latitude AS DOUBLE) AS lat,
        TRY_CAST(longitude AS DOUBLE) AS lon,
        upper(NULLIF(trim(geocode_type), '')) AS geocode_type,
        upper(trim(datum)) AS datum
      FROM __gnafr_pli_raw__
    ),
    kept AS (
      SELECT * FROM r
      WHERE address_status IN (%s) AND street_name <> ''
        AND (%s OR lotplan_status <> 'D')
    ),
    one AS (
      SELECT *, row_number() OVER (
        PARTITION BY address_pid
        ORDER BY (geocode_type = 'PC') DESC NULLS LAST, (lotplan_status = 'C') DESC,
                 plan, lot, lat, lon) AS rn
      FROM kept
    )
    SELECT * EXCLUDE (rn),
           -- A range from a number to itself (12-12) is just that number.
           CASE WHEN number_first IS NOT NULL AND NOT (number_last_raw = number_first AND
                     coalesce(number_last_suffix_raw, '') = coalesce(number_first_suffix, ''))
                THEN number_last_raw END AS number_last,
           CASE WHEN number_first IS NOT NULL AND number_last_raw IS NOT NULL AND
                     NOT (number_last_raw = number_first AND
                          coalesce(number_last_suffix_raw, '') = coalesce(number_first_suffix, ''))
                THEN number_last_suffix_raw END AS number_last_suffix,
           regexp_extract(unit_number, '^([A-Z]*)([0-9]+)([A-Z]*)$', 1) AS flat_prefix,
           regexp_extract(unit_number, '^([A-Z]*)([0-9]+)([A-Z]*)$', 2) AS flat_digits,
           regexp_extract(unit_number, '^([A-Z]*)([0-9]+)([A-Z]*)$', 3) AS flat_suffix_a,
           CASE WHEN number_first IS NULL AND lot IS NOT NULL
                     AND lot NOT IN (%s) THEN lot END AS lot_only
    FROM one WHERE rn = 1",
    suffix_case, statuses, if (isTRUE(include_deleted_lotplans)) "TRUE" else "FALSE",
    null_lots))
  one <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM __gnafr_pli_clean__")$n
  filtered <- DBI::dbGetQuery(con, sprintf("
    SELECT count(*) AS n FROM __gnafr_pli_raw__
    WHERE upper(trim(address_status)) IN (%s)
      AND (%s OR coalesce(upper(trim(lotplan_status)), '') <> 'D')",
    statuses, if (isTRUE(include_deleted_lotplans)) "TRUE" else "FALSE"))$n
  list(considered_rows = filtered, addresses = one)
}

# The cleaned PLI rows in the engine's staging shape (R/sources.R): G-NAF
# PSV-style components, the resolved postcode, and the PLI's own reason a row
# cannot be used (a unit number that is not a number).
.pli_stage_d <- function(con) {
  DBI::dbExecute(con, "
    CREATE OR REPLACE TEMP TABLE __gnafr_src_d__ AS
    SELECT
      c.address_pid AS source_pid,
      CAST(NULL AS VARCHAR) AS BUILDING_NAME, c.property_name,
      CASE WHEN c.flat_digits <> '' THEN
        CASE c.unit_type WHEN 'U' THEN 'UNIT' ELSE c.unit_type END END AS FLAT_TYPE_CODE,
      NULLIF(c.flat_prefix, '') AS FLAT_NUMBER_PREFIX,
      CASE WHEN c.flat_digits <> '' THEN c.flat_digits END AS FLAT_NUMBER,
      CASE WHEN c.flat_digits <> '' THEN
        NULLIF(coalesce(c.flat_suffix_a, '') || coalesce(c.unit_suffix, ''), '') END
        AS FLAT_NUMBER_SUFFIX,
      CAST(NULL AS VARCHAR) AS LEVEL_TYPE_CODE, CAST(NULL AS VARCHAR) AS LEVEL_NUMBER_PREFIX,
      CAST(NULL AS VARCHAR) AS LEVEL_NUMBER, CAST(NULL AS VARCHAR) AS LEVEL_NUMBER_SUFFIX,
      c.number_first AS NUMBER_FIRST, CAST(NULL AS VARCHAR) AS NUMBER_FIRST_PREFIX,
      c.number_first_suffix AS NUMBER_FIRST_SUFFIX,
      c.number_last AS NUMBER_LAST, CAST(NULL AS VARCHAR) AS NUMBER_LAST_PREFIX,
      c.number_last_suffix AS NUMBER_LAST_SUFFIX,
      c.lot_only AS LOT_NUMBER, CAST(NULL AS VARCHAR) AS LOT_NUMBER_PREFIX,
      CAST(NULL AS VARCHAR) AS LOT_NUMBER_SUFFIX,
      c.street_name AS STREET_NAME, c.street_type AS STREET_TYPE_CODE,
      c.street_suffix AS STREET_SUFFIX_CODE, c.locality_name AS LOCALITY_NAME,
      'QLD' AS STATE, pc.postcode AS POSTCODE, pc.method AS postcode_method,
      CASE WHEN c.lot IS NOT NULL AND c.plan IS NOT NULL THEN c.lot || '/' || c.plan END
        AS legal_parcel_id,
      c.lat, c.lon, c.geocode_type, c.datum,
      CASE WHEN c.unit_number IS NOT NULL AND c.flat_digits = '' THEN 'unparseable_unit' END
        AS reason
    FROM __gnafr_pli_clean__ c
    LEFT JOIN __gnafr_src_pc__ pc ON pc.id = c.address_pid")
  invisible(NULL)
}

.pli_to_gda2020 <- function(pts) .source_to_gda2020(pts)

# Distance in metres between two lon/lat pairs (small distances).
.pli_metres <- function(lon1, lat1, lon2, lat2) {
  k <- 111320
  sqrt(((lat1 - lat2) * k)^2 + ((lon1 - lon2) * k * cos(lat1 * pi / 180))^2)
}

# How far the PLI's points sit from G-NAF's for addresses both have (same
# label), as supplied and after conversion: the conversion is right when the
# second is the smaller.
.pli_coordinate_check <- function(con) {
  d <- data.table::setDT(DBI::dbGetQuery(con, "
    SELECT n.lon, n.lat, l.longitude AS lon2020, l.latitude AS lat2020,
           g.longitude AS glon, g.latitude AS glat
    FROM address_source_links l
    JOIN __gnafr_src_new__ n ON n.source_pid = l.source_pid
    JOIN gnaf_addresses g ON g.address_detail_pid = l.address_detail_pid
    WHERE l.source = 'pli' AND l.link_kind = 'exact'
      AND g.longitude IS NOT NULL AND n.lon IS NOT NULL"))
  if (nrow(d) == 0L)
    return(list(n = 0L, median_m_supplied = NA_real_, median_m_gda2020 = NA_real_))
  list(n = nrow(d),
       median_m_supplied = stats::median(.pli_metres(d$lon, d$lat, d$glon, d$glat)),
       median_m_gda2020 = stats::median(.pli_metres(d$lon2020, d$lat2020, d$glon, d$glat)))
}

.pli_summary <- function(n_read, counts, stages) {
  n_addr <- counts$addresses
  usable <- n_addr - stages$unparseable_unit - stages$no_number_or_lot -
    stages$no_postcode
  out <- data.table::data.table(
    stage = c("PLI records read", "Records considered (status filters)",
              "Unique addresses", "Unusable: unit number not understood",
              "Unusable: no street number or lot", "Unusable: no postcode found in G-NAF",
              "Usable addresses", "Already in G-NAF (same label)",
              "Already in G-NAF (same address written differently)",
              "In G-NAF as more than one address (not linked)",
              "Already loaded from a previous PLI file",
              "Duplicate label within the PLI", "Added"),
    n = as.numeric(c(n_read, counts$considered_rows, n_addr, stages$unparseable_unit,
                     stages$no_number_or_lot, stages$no_postcode, usable, stages$in_lookup,
                     stages$in_lookup_relaxed, stages$in_lookup_ambiguous,
                     stages$already_loaded, stages$duplicate_label, stages$added)),
    pct_of = c("records read", "records read", "records considered", "unique addresses",
               "unique addresses", "unique addresses", "unique addresses",
               rep("usable addresses", 6L)))
  base <- c(n_read, n_read, counts$considered_rows, n_addr, n_addr, n_addr, n_addr,
            rep(usable, 6L))
  out[, pct := round(100 * n / base, 2)]
  data.table::setcolorder(out, c("stage", "n", "pct", "pct_of"))
  out[]
}

.pli_report <- function(summary, check, distances, elapsed) {
  fmt <- function(n) format(n, big.mark = ",", scientific = FALSE)
  lines <- sprintf("  %-66s %11s  %6.2f%% of %s", summary$stage, fmt(summary$n),
                   summary$pct, summary$pct_of)
  message("\nPLI load summary\n", paste(lines, collapse = "\n"))
  if (!is.na(check$median_m_supplied))
    message(sprintf(paste0("\nCoordinates: for %s addresses in both, the PLI point was ",
                           "%.2f m from G-NAF's as supplied and %.2f m after conversion ",
                           "to GDA2020."),
                    fmt(check$n), check$median_m_supplied, check$median_m_gda2020))
  .source_distance_message(distances)
  message(sprintf("Done in %.0f s.", elapsed))
}
