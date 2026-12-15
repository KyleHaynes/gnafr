# ---------------------------------------------------------------------------
# Match cache: fast lookup for previously-matched high-confidence addresses
# ---------------------------------------------------------------------------

# Invalidate scores from older candidate-pruning and locality-ranking rules.
# v7: score_street_name/score_suburb are reshaped so unrelated words near
# Jaro-Winkler's ~0.5-0.6 noise floor no longer bank meaningful partial
# credit, and the .score_street_type() both-missing bug is fixed - old
# cached scores no longer reflect the current formula.
# v8: repair contextual dwelling-marker typos and reserve full name credit
# for exact agreement. Old matches and scores must be recomputed.
# v9: building-prefixed implicit unit/street-number pairs use the same rule
# in vectorized and scalar parsing; previous wrong-house matches are stale.
# v10: added the street-number-relaxed fallback path (drops the number
# candidate filter when the parsed street exists but not at that number) -
# previously-cached wrong-street matches for these inputs are stale.
# v11: flat/level type scoring now recognises GNAF's own short FLAT_TYPE_CODE/
# LEVEL_TYPE_CODE values (APT, HSE, L, FL, ...) as synonyms for the full
# English words address_parse() produces, instead of treating them as a type
# conflict - previously-cached scores for any unit/level address are stale.
# v12: blended name metrics, direction conflicts, postcode transpositions and
# canonical street types / numeric identifiers change component scores.
# v13: locality boundaries and unit/slash-suffix parsing change components even
# when the standardised cache key is unchanged (UNIT 3 40/B becomes UNIT 3 40B).
# v14: explicit street numbers take precedence over lots in retrieval/scoring.
# v15: GNAF rows whose street_type is blank now score against a backfilled
# name/type split (gnaf_street_type_index) instead of the raw, type-inclusive
# street_name; a typo inside a flat/unit/building prefix no longer forces an
# inconsistent street-name/type split that the correctly-spelled address
# wouldn't get - previously-cached scores for these rows are stale.
# v16: recover RIVER locality boundaries and unique misspelt locality tails
# using the reference postcode/state, retaining the spelling penalty.
# v17: locality recovery accepts adjacent letter swaps and ST remains the
# street type after a name ending in a compass word, such as LITTLE WEST.
# v18: exact component identity outranks weighted agreement; a unique address
# can be recovered across postcodes independently of the locality score.
# v19: number and flat credit is scaled by street-name agreement, and ties in
# score go to the nearest house number - cached scores and winners are stale.
# v20: the parser keeps a street-type word inside a suburb name (Paradise Point,
# Surfers Paradise, Palm Cove) out of the street type, so parsed components and
# scores change for those inputs.
# v21: GNAF rows whose street_type is blank are now reachable by the paths that
# match on street name (the exact-component and street-number-relaxed searches
# joined on the raw, type-inclusive street_name, which parsed input could never
# equal), so inputs on those streets find candidates they previously missed
# entirely. A label-shaped key that two addresses can claim is also no longer
# answered from the exact-label index, and flat/level designators in
# address_label are canonicalised - previously-cached winners are stale.
# v22: number/flat factors changed (same unit with another type 0.75, lot and
# number-as-lot credit, inverted input ranges) without a version bump; cached
# scores from v21 used the old formulas.
# v23: ladder scoring re-ranks candidates, so the stored winner can differ.
# v24: parse repairs (missing street type, spaced number suffix), alias-aware
#      shortlists and the name-plus-type key change which address wins.
# v25: copied address layouts and state-specific deterministic keys can
#      change which address wins.
# v26: explicit floor/lot labels and reordered units change parsed identifiers.
# v27: units that start with a letter (B407), a lot inside a building name and
#      words such as ROMA no longer read as a street type change parsed parts.
# v28: multi-letter slash units and independently checked unit/parcel evidence.
# v29: brackets, copied HTML, country names, compact levels, plans after a lot
#      and corners or several addresses change parsed parts and actions.
# v30: trailing suburb initials and slash-separated parcel references.
.CACHE_ALGORITHM_VERSION <- 30L

#' Show the current state of the match cache
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @return A \code{data.table} with row count and oldest/newest cache timestamps.
#' @export
gnaf_cache_status <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache"))
    return(data.table(rows = 0L, oldest_cached = NA, newest_cached = NA))
  setDT(DBI::dbGetQuery(con, "
    SELECT COUNT(*)   AS rows,
           MIN(cached_at) AS oldest_cached,
           MAX(cached_at) AS newest_cached
    FROM gnaf_match_cache
  "))
}

#' Clear all entries from the match cache
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param ask If \code{TRUE} (default), prompts for confirmation before
#'   deleting.  Pass \code{FALSE} for non-interactive / scripted use.
#' @return Invisibly, the number of rows removed.
#' @export
gnaf_cache_clear <- function(con, ask = TRUE) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache")) return(invisible(0L))
  n <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM gnaf_match_cache")$n
  if (n == 0L) {
    message("Match cache is already empty.")
    return(invisible(0L))
  }
  if (isTRUE(ask)) {
    if (!interactive())
      stop("Cannot prompt in a non-interactive session. Pass ask = FALSE to proceed.")
    ans <- readline(sprintf(
      "Remove all %s cached address(es)? [y/N] ", format(n, big.mark = ",")
    ))
    if (!tolower(trimws(ans)) %in% c("y", "yes")) {
      message("Aborted.")
      return(invisible(0L))
    }
  }
  DBI::dbExecute(con, "DELETE FROM gnaf_match_cache")
  message(sprintf("Removed %s cached address(es).", format(n, big.mark = ",")))
  invisible(n)
}

#' Roll back cache entries added after a given timestamp
#'
#' Removes cache entries whose \code{cached_at} is on or after \code{after}.
#' Useful when a batch of addresses was matched poorly and you want to force
#' re-matching without clearing the entire cache.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param after A \code{POSIXct}, \code{Date}, or ISO-8601 character string
#'   (e.g. \code{"2024-06-01 12:00:00"}).  Entries cached at or after this
#'   time are removed.
#' @param ask If \code{TRUE} (default), prompts for confirmation before
#'   deleting.
#' @return Invisibly, the number of rows removed.
#' @export
gnaf_cache_rollback <- function(con, after, ask = TRUE) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache"))
    stop("gnaf_match_cache table not found; run gnaf_init() first.")

  after_str <- .cache_timestamp_string(after, arg = "after")

  n <- DBI::dbGetQuery(con, sprintf(
    "SELECT COUNT(*) AS n FROM gnaf_match_cache WHERE cached_at >= '%s'",
    after_str
  ))$n

  if (n == 0L) {
    message("No cache entries found at or after ", after_str, ".")
    return(invisible(0L))
  }
  if (isTRUE(ask)) {
    if (!interactive())
      stop("Cannot prompt in a non-interactive session. Pass ask = FALSE to proceed.")
    ans <- readline(sprintf(
      "Remove %s cached address(es) added on or after %s? [y/N] ",
      format(n, big.mark = ","), after_str
    ))
    if (!tolower(trimws(ans)) %in% c("y", "yes")) {
      message("Aborted.")
      return(invisible(0L))
    }
  }
  DBI::dbExecute(con, sprintf(
    "DELETE FROM gnaf_match_cache WHERE cached_at >= '%s'", after_str
  ))
  message(sprintf("Removed %s cached address(es).", format(n, big.mark = ",")))
  invisible(n)
}

#' Summarise cache entries over time
#'
#' Returns cache counts grouped by day or hour so you can inspect cache growth
#' and identify when entries were added.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param by Time grain for the summary. One of \code{"day"} or \code{"hour"}.
#' @return A \code{data.table} with one row per time bucket.
#' @export
gnaf_cache_history <- function(con, by = c("day", "hour")) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache")) {
    return(data.table(bucket = as.POSIXct(character()), rows = integer()))
  }

  by <- match.arg(by)
  bucket_expr <- if (identical(by, "hour")) {
    "date_trunc('hour', cached_at)"
  } else {
    "CAST(cached_at AS DATE)"
  }

  setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT %s AS bucket,
            COUNT(*) AS rows,
            MIN(total_score) AS min_score,
            AVG(total_score) AS avg_score,
            MAX(total_score) AS max_score
     FROM gnaf_match_cache
     GROUP BY 1
     ORDER BY 1",
    bucket_expr
  )))
}

#' Sample rows from the match cache
#'
#' Returns a random sample of cache rows, optionally filtered to a single date
#' or a datetime window. Joined address columns are included so you can inspect
#' the matched record without doing a second lookup.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param n Number of rows to sample.
#' @param cached_on Optional single \code{Date} or \code{YYYY-MM-DD} string.
#'   When supplied, only cache rows from that calendar date are sampled.
#' @param from Optional inclusive lower bound for \code{cached_at}. Accepts a
#'   \code{POSIXct}, \code{Date}, or ISO-8601 character string.
#' @param to Optional inclusive upper bound for \code{cached_at}. Accepts a
#'   \code{POSIXct}, \code{Date}, or ISO-8601 character string.
#' @param include_custom If \code{TRUE} (default), joined address details may
#'   come from either \code{gnaf_addresses} or \code{custom_addresses}.
#' @return A \code{data.table} containing sampled cache rows and matched
#'   address columns.
#' @export
gnaf_cache_sample <- function(con, n = 10L, cached_on = NULL,
                              from = NULL, to = NULL,
                              include_custom = TRUE) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache")) {
    return(data.table())
  }

  n <- .as_positive_integer(n, "n")
  if (!is.null(cached_on) && (!is.null(from) || !is.null(to))) {
    stop("Use either 'cached_on' or 'from'/'to', not both")
  }

  filter_sql <- .cache_filter_sql(cached_on = cached_on, from = from, to = to)
  addr_src <- .cache_address_source_sql(con, include_custom = include_custom)

  setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT c.input_standardised,
            c.address_detail_pid,
            c.total_score,
            c.score_postcode,
            c.score_suburb,
            c.score_street_name,
            c.score_street_type,
            c.score_number,
            c.score_flat,
            c.cached_at,
            g.address_label,
            g.address_site_name,
            g.building_name,
            g.flat_type,
            g.flat_number,
            g.level_type,
            g.level_number,
            g.lot_number,
            g.number_first,
            g.number_last,
            g.street_name,
            g.street_type,
            g.street_suffix,
            g.locality_name,
            g.state,
            g.postcode,
            g.longitude,
            g.latitude,
            g.source,
            g.alias_type,
            g.alias_principal,
            g.principal_pid,
            g.primary_secondary,
            g.primary_pid,
            g.geocode_type,
            g.date_created,
            g.legal_parcel_id,
            g.mb_code
     FROM gnaf_match_cache c
     JOIN %s g ON g.address_detail_pid = c.address_detail_pid
     %s
     ORDER BY random()
     LIMIT %d",
    addr_src,
    filter_sql,
    n
  )))
}

# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

.cache_address_source_sql <- function(con, include_custom) {
  addr_sel <- "address_detail_pid, address_label, address_site_name, building_name,
               flat_type, flat_number, level_type, level_number,
               number_first, number_last, lot_number,
               street_name, street_type, street_suffix, locality_name,
               state, postcode, longitude, latitude, source, alias_type,
               alias_principal, principal_pid, primary_secondary, primary_pid,
               geocode_type, date_created, legal_parcel_id, mb_code"

  if (include_custom && DBI::dbExistsTable(con, "custom_addresses")) {
    sprintf("(SELECT %s FROM gnaf_addresses UNION ALL SELECT %s FROM custom_addresses)",
            addr_sel, addr_sel)
  } else {
    sprintf("(SELECT %s FROM gnaf_addresses)", addr_sel)
  }
}

.cache_filter_sql <- function(cached_on = NULL, from = NULL, to = NULL) {
  clauses <- character()

  if (!is.null(cached_on)) {
    if (length(cached_on) != 1L)
      stop("'cached_on' must be a single value coercible to Date", call. = FALSE)
    cached_on_date <- tryCatch(
      as.Date(cached_on),
      error = function(e) stop("'cached_on' must be coercible to Date: ", conditionMessage(e))
    )
    if (is.na(cached_on_date)) stop("'cached_on' must be coercible to Date")
    clauses <- c(clauses, sprintf("CAST(c.cached_at AS DATE) = '%s'", format(cached_on_date, "%Y-%m-%d")))
  }

  if (!is.null(from)) {
    from_str <- .cache_timestamp_string(from, arg = "from")
    clauses <- c(clauses, sprintf("c.cached_at >= '%s'", from_str))
  }

  if (!is.null(to)) {
    to_str <- .cache_timestamp_string(to, arg = "to")
    clauses <- c(clauses, sprintf("c.cached_at <= '%s'", to_str))
  }
  if (!is.null(from) && !is.null(to) && from_str > to_str)
    stop("'from' must be on or before 'to'", call. = FALSE)

  if (length(clauses) == 0L) {
    return("")
  }

  paste("WHERE", paste(clauses, collapse = " AND "))
}

# Render a user-supplied bound as a literal to compare against cached_at.
#
# UTC on both sides, deliberately. cached_at is a naive TIMESTAMP defaulted
# from CURRENT_TIMESTAMP, and DuckDB resolves that to UTC rather than to the
# machine's wall clock - verified by inserting a defaulted row on a UTC+10
# machine and reading back the UTC time. So a POSIXct bound is converted to
# UTC to match, and a Date is taken as the start of that UTC day.
.cache_timestamp_string <- function(x, arg) {
  if (length(x) != 1L) {
    stop("'", arg, "' must be a single value coercible to POSIXct",
         call. = FALSE)
  }
  ts <- tryCatch(
    as.POSIXct(x, tz = "UTC"),
    error = function(e) {
      stop("'", arg, "' must be coercible to POSIXct: ",
           conditionMessage(e), call. = FALSE)
    }
  )
  if (!is.finite(as.numeric(ts))) {
    stop("'", arg, "' must be coercible to POSIXct", call. = FALSE)
  }
  format(ts, "%Y-%m-%d %H:%M:%S", tz = "UTC")
}

.cache_lookup <- function(con, standardised_vec, include_custom, alias_types = NULL,
                          min_score = 0L) {
  standardised_vec <- standardised_vec[!is.na(standardised_vec) & nzchar(standardised_vec)]
  if (length(standardised_vec) == 0L) return(data.table())

  lkp <- data.table(input_standardised = standardised_vec)
  duckdb::duckdb_register(con, "__gnafr_cache_lkp__", lkp, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_cache_lkp__"), silent = TRUE))

  addr_src    <- .cache_address_source_sql(con, include_custom = include_custom)
  alias_sql   <- .alias_type_sql(alias_types)
  alias_where <- if (!is.null(alias_sql)) sprintf("\n      AND %s", alias_sql) else ""

  setDT(DBI::dbGetQuery(con, sprintf("
    SELECT c.input_standardised,
           c.total_score,
           c.score_postcode, c.score_suburb, c.score_street_name,
           c.score_street_type, c.score_number, c.score_flat,
           g.*
    FROM __gnafr_cache_lkp__ l
    JOIN gnaf_match_cache c ON c.input_standardised = l.input_standardised
    JOIN %s g ON g.address_detail_pid = c.address_detail_pid
    WHERE c.algorithm_version = %d
      AND c.total_score >= %d%s
  ", addr_src, .CACHE_ALGORITHM_VERSION, as.integer(min_score), alias_where)))
}

.cache_store <- function(con, result_dt, threshold) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache")) return(invisible(NULL))
  if (is.null(result_dt) || nrow(result_dt) == 0L) return(invisible(NULL))

  score_cols <- c("score_postcode", "score_suburb", "score_street_name",
                  "score_street_type", "score_number", "score_flat")

  need <- c("match_rank", "total_score", "input_standardised",
            "address_detail_pid", score_cols)
  if (!all(need %in% names(result_dt))) return(invisible(NULL))

  # Uniqueness must be established by a fresh cross-postcode search, rather
  # than reconstructed from the single cached winner.
  if ("match_basis" %in% names(result_dt))
    result_dt <- result_dt[is.na(match_basis) | match_basis != "postcode_only"]

  to_cache <- result_dt[
    match_rank == 1L &
      !is.na(total_score) & total_score >= threshold &
      !is.na(input_standardised) & nzchar(input_standardised) & !is.na(address_detail_pid),
    c("input_standardised", "address_detail_pid", "total_score", score_cols),
    with = FALSE
  ]
  if (nrow(to_cache) == 0L) return(invisible(NULL))
  to_cache <- unique(to_cache, by = "input_standardised")

  duckdb::duckdb_register(con, "__gnafr_cache_ins__", to_cache, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_cache_ins__"), silent = TRUE))

  tryCatch(
    DBI::dbExecute(con, sprintf("
      INSERT INTO gnaf_match_cache
        (input_standardised, address_detail_pid, total_score,
         score_postcode, score_suburb, score_street_name,
         score_street_type, score_number, score_flat, algorithm_version)
      SELECT input_standardised, address_detail_pid, total_score,
             score_postcode, score_suburb, score_street_name,
             score_street_type, score_number, score_flat, %d
      FROM __gnafr_cache_ins__
      ON CONFLICT (input_standardised) DO UPDATE SET
        address_detail_pid = EXCLUDED.address_detail_pid,
        total_score = EXCLUDED.total_score,
        score_postcode = EXCLUDED.score_postcode,
        score_suburb = EXCLUDED.score_suburb,
        score_street_name = EXCLUDED.score_street_name,
        score_street_type = EXCLUDED.score_street_type,
        score_number = EXCLUDED.score_number,
        score_flat = EXCLUDED.score_flat,
        algorithm_version = EXCLUDED.algorithm_version,
        cached_at = now()
    ", .CACHE_ALGORITHM_VERSION)),
    error = function(e) {
      if (grepl("read.only|read-only|readonly", conditionMessage(e), ignore.case = TRUE)) {
        return(NULL)
      }
      warning("Unable to update the match cache: ", conditionMessage(e),
              call. = FALSE)
      NULL
    }
  )
  invisible(NULL)
}

.invalidate_match_cache <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_match_cache")) return(invisible(NULL))
  DBI::dbExecute(con, "DELETE FROM gnaf_match_cache")
  invisible(NULL)
}
