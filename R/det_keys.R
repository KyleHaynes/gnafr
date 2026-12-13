# Deterministic match keys.
#
# Most inputs name one real address exactly, or with a single small slip on the
# locality line (wrong or missing postcode, wrong or missing locality) or a
# missing street type. Those should not need fuzzy scoring at all. This module
# precomputes a hashed key per address for each allowed slip ("kind") and
# records how many distinct addresses share it. At match time a parsed input
# computes the same keys; a key naming exactly one address answers the input.
#
# The acceptance rules follow Australia Post's AMAS guidance, whose principle
# is that a wrong match is worse than no match:
#   * at most one correction, and only one of postcode / locality / street type;
#   * the key must resolve to exactly one address, using the supplied state
#     to settle interstate ties (aliases fold to their principal);
#   * unit and flat types are interchangeable when the unit number is unique
#     at the site (UNIT 8 for SHOP 8), and a supplied state may not differ;
#   * if two allowed corrections point at different addresses, nothing is
#     accepted and the full matcher decides.
#
# Kinds, in order of preference (a postcode is corrected before a locality):
#   1 every field;  2 without postcode;  3 without locality;  4 without street type.

# 4: store state-specific entries for otherwise ambiguous keys.
.DET_KEYS_VERSION <- 4L
.DET_KINDS <- c(full = 1L, postcode = 2L, locality = 3L, street_type = 4L)

# The normalised comparison fields, as SQL over a candidate row `g` whose
# street_name / street_type are the effective (type-index backfilled) values.
# Missing values become '' so every field is a non-NULL string.
.det_candidate_fields <- function(g = "g") {
  col <- function(x) paste0(g, ".", x)
  token <- .candidate_number_token_sql(g)
  list(
    num1 = sprintf("COALESCE(CAST(%s AS VARCHAR), '')", col("number_first")),
    num2 = sprintf("COALESCE(CAST(%s AS VARCHAR), '')", col("number_last")),
    nsuf = sprintf(paste0("CASE WHEN %1$s IS NOT NULL AND REGEXP_MATCHES(UPPER(%2$s), '[0-9][A-Z]') ",
      "THEN COALESCE(REGEXP_EXTRACT(%3$s, '^[0-9]+([A-Z]?)', 1), '') ELSE '' END"),
      col("number_first"), col("address_label"), token),
    flat = .score_identifier_value_sql(col("flat_number")),
    level = .score_identifier_value_sql(col("level_number")),
    # A lot only identifies an address that has no street number.
    lot = sprintf("CASE WHEN %s IS NULL THEN %s ELSE '' END", col("number_first"),
      .score_identifier_value_sql(col("lot_number"))),
    street = .score_name_value_sql(col("street_name")),
    stype = .score_mapped_value_sql(col("street_type"), .get_street_type_map()),
    ssuf = .score_mapped_value_sql(col("street_suffix"), .SCORE_DIRECTIONS),
    loc = .score_name_value_sql(col("locality_name")),
    pc = sprintf("COALESCE(CAST(%s AS VARCHAR), '')", col("postcode"))
  )
}

# The same fields for parsed input rows `i` (address_parse() columns).
.det_input_fields <- function(i = "i") {
  col <- function(x) paste0(i, ".", x)
  list(
    num1 = sprintf("COALESCE(CAST(%s AS VARCHAR), '')", col("in_number_first")),
    # An end before the start (a truncated "192-19") carries no range; an end
    # equal to it does ("3A-3B").
    num2 = sprintf("CASE WHEN %1$s >= %2$s THEN CAST(%1$s AS VARCHAR) ELSE '' END",
      col("in_number_last"), col("in_number_first")),
    nsuf = .score_value_sql(col("in_number_suffix")),
    flat = .score_identifier_value_sql(col("in_flat_number")),
    level = .score_identifier_value_sql(col("in_level_number")),
    lot = sprintf("CASE WHEN %s IS NULL THEN %s ELSE '' END", col("in_number_first"),
      .score_identifier_value_sql(col("in_lot_number"))),
    street = .score_name_value_sql(col("in_street_name")),
    stype = .score_mapped_value_sql(col("in_street_type"), .get_street_type_map()),
    ssuf = .score_mapped_value_sql(col("in_street_suffix"), .SCORE_DIRECTIONS),
    loc = .score_name_value_sql(col("in_locality")),
    pc = sprintf("COALESCE(CAST(%s AS VARCHAR), '')", col("in_postcode"))
  )
}

# The key string for one kind: the fields it keeps, '|'-separated.
.det_key_string_sql <- function(fields, kind) {
  drop <- switch(names(.DET_KINDS)[match(kind, .DET_KINDS)],
    full = character(), postcode = "pc", locality = "loc", street_type = "stype")
  keep <- fields[setdiff(names(fields), drop)]
  paste0("(", paste(unlist(keep), collapse = " || '|' || "), ")")
}

#' Rebuild the deterministic match keys
#'
#' \code{gnaf_match()} answers an input straight away, without fuzzy scoring,
#' when its parsed components name exactly one address. That includes inputs
#' with a single slip: a wrong or missing postcode, a wrong or missing
#' locality, or a missing street type. A supplied state can settle a tie
#' between addresses in different states. This builds the lookup table that makes
#' it possible. It is rebuilt automatically by the loaders; call it yourself
#' after modifying \code{gnaf_addresses}, or to add it to an older database.
#'
#' @param con DBI connection from \code{gnaf_connect}, opened for writing.
#' @return Invisibly, the number of keys built.
#' @export
gnaf_rebuild_det_keys <- function(con) {
  .in_transaction(con, .rebuild_det_keys(con))
}

.rebuild_det_keys <- function(con) {
  has_sti <- DBI::dbExistsTable(con, "gnaf_street_type_index")
  sti_join <- if (has_sti)
    "LEFT JOIN gnaf_street_type_index sti ON a.street_type IS NULL AND sti.street_name = a.street_name" else ""
  eff_name <- if (has_sti) "COALESCE(sti.effective_name, a.street_name)" else "a.street_name"
  eff_type <- if (has_sti) "COALESCE(sti.effective_type, a.street_type)" else "a.street_type"
  fields <- .det_candidate_fields("g")
  # Every key kind is built from one pass over the address rows. Aliases fold
  # to their principal; street-only fallback rows carry no number to key.
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TEMP TABLE __gnafr_det_src__ AS
    SELECT g.address_detail_pid AS src_pid,
           CASE WHEN g.alias_type IS NOT NULL AND NULLIF(TRIM(g.principal_pid), '') IS NOT NULL
                THEN g.principal_pid ELSE g.address_detail_pid END AS principal,
           g.alias_type IS NOT NULL AS via_alias,
           UPPER(TRIM(COALESCE(g.state, ''))) AS state,
           %s
    FROM (
      SELECT a.address_detail_pid, a.alias_type, a.principal_pid, a.address_label,
             a.number_first, a.number_last, a.lot_number, a.flat_number, a.level_number,
             %s AS street_name, %s AS street_type, a.street_suffix,
             a.locality_name, a.postcode, a.state
      FROM gnaf_addresses a %s
      WHERE COALESCE(a.alias_type, '') <> 'street_only'
        AND a.street_name IS NOT NULL
        AND (a.number_first IS NOT NULL OR a.lot_number IS NOT NULL)
    ) g",
    paste(sprintf("%s AS f_%s", unlist(fields), names(fields)), collapse = ",\n           "),
    eff_name, eff_type, sti_join))

  src_fields <- stats::setNames(paste0("s.f_", names(fields)), names(fields))
  interstate <- DBI::dbGetQuery(con, "SELECT count(DISTINCT NULLIF(state, '')) > 1 AS interstate
    FROM __gnafr_det_src__")$interstate
  DBI::dbExecute(con, "
    CREATE OR REPLACE TABLE gnaf_det_keys (
      kind UTINYINT, key UBIGINT, principal_pid VARCHAR, src_pid VARCHAR,
      n_principal INTEGER, via_alias BOOLEAN, state_scope VARCHAR)")
  # One kind at a time keeps the aggregation's memory to one key set.
  for (kind in .DET_KINDS) {
    key <- .det_key_string_sql(src_fields, kind)
    DBI::dbExecute(con, sprintf("
      INSERT INTO gnaf_det_keys
      SELECT %d, key,
             CASE WHEN count(DISTINCT principal) = 1 THEN min(principal) END,
             -- The row the input describes: NULL for the principal's own
             -- record (preferred when it shares the key with its aliases),
             -- otherwise the alias row. Row numbers would be cheaper but are
             -- not stable: they change when the loading transaction commits.
             CASE WHEN count(DISTINCT principal) = 1 AND bool_and(via_alias)
                  THEN min(src_pid) END,
             count(DISTINCT principal),
             bool_and(via_alias), NULL
      FROM (SELECT hash(%s) AS key, principal, src_pid, via_alias
            FROM __gnafr_det_src__ s) k
      GROUP BY key
      -- Sorted keys let a small batch skip most of the table.
      ORDER BY key",
      kind, key))
    if (interstate) {
      # Store a scoped entry only if it turns a global tie into a unique
      # answer. A row with unknown state still competes in every state.
      DBI::dbExecute(con, sprintf("
        INSERT INTO gnaf_det_keys
        WITH src AS (SELECT hash(%s) AS key, state, principal, src_pid, via_alias
                       FROM __gnafr_det_src__ s),
        scoped AS (
          SELECT s.key, s.state, min(s.principal) AS principal,
                 CASE WHEN bool_and(s.via_alias) THEN min(s.src_pid) END AS src_pid,
                 bool_and(s.via_alias) AS via_alias,
                 count(DISTINCT s.principal) AS n_principal
          FROM src s JOIN gnaf_det_keys d ON d.kind = %d AND d.key = s.key
          WHERE d.state_scope IS NULL AND d.n_principal > 1
          GROUP BY s.key, s.state
        )
        SELECT %d, key, principal, src_pid, n_principal, via_alias, state
        FROM scoped
        QUALIFY state <> '' AND n_principal = 1
          AND count(*) FILTER (WHERE state = '') OVER (PARTITION BY key) = 0
        ORDER BY key", key, kind, kind))
    }
  }
  DBI::dbExecute(con, "DROP TABLE IF EXISTS __gnafr_det_src__")
  # hash() is DuckDB's own; record the engine version so keys built by another
  # release are rebuilt rather than silently never matching.
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TABLE gnaf_det_keys_meta AS
    SELECT (SELECT count(*) FROM gnaf_addresses
                   WHERE COALESCE(alias_type, '') <> 'street_only') AS n_rows,
           (SELECT count(*) FROM gnaf_det_keys) AS n_keys,
           %d AS version, (SELECT library_version FROM pragma_version()) AS engine,
           now() AS built_at", .DET_KEYS_VERSION))
  DBI::dbExecute(con, "ANALYZE gnaf_det_keys")
  # Addresses recorded twice in different places (R/match_safety.R).
  .rebuild_address_twins(con)
  invisible(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_det_keys")$n)
}

# How far (metres) a locality correction may move an address from the input
# locality's own stretch of the street. See .det_correction_guard().
.DET_LOCALITY_REACH_M <- 1000

# A correction is only safe when the input could not be right as written. An
# input that names a real street in its locality may be an address G-NAF does
# not have yet, and a key that "corrects" it finds another address. Checked
# against Queensland's own address list (dev/benchmark_pli.R):
#   * locality: the same number on the same road in a neighbouring suburb is
#     usually the same property when the two suburbs meet there (one source
#     draws the boundary differently), and usually another property when it is
#     kilometres away. A locality is corrected only when the input locality
#     holds the input street and the address lies within
#     .DET_LOCALITY_REACH_M of it; that kept 875 right and 46 wrong of
#     1,365 right and 408 wrong corrections.
#   * street type: a type the input gave is changed only when the input's
#     street, with that type, is in the locality. A street that is not (82
#     GIBBINGS AVENUE in a new estate that has GIBBINGS COURT) is usually a
#     new street: 69 right and 116 wrong were refused, 126 right and 6 wrong
#     kept. A missing type is filled in as before.
# Inputs refused here go on to the scorer, which reports what it had to change.
.det_correction_guard <- function(con, joined) {
  loc <- joined$det_kind == .DET_KINDS[["locality"]]
  typ <- joined$det_kind == .DET_KINDS[["street_type"]] & !is.na(joined$in_street_type) &
    !(joined$det_named %in% TRUE)
  check <- which(loc | typ)
  if (length(check) == 0L) return(joined)
  q <- joined[check, .(row = check, in_locality, in_street_name, in_street_type,
                       lon = longitude, lat = latitude)]
  duckdb::duckdb_register(con, "__gnafr_det_guard__", q, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_det_guard__"), silent = TRUE), add = TRUE)
  near <- setDT(DBI::dbGetQuery(con, sprintf("
    SELECT q.row, min(%s) AS near_m
    FROM __gnafr_det_guard__ q
    JOIN gnaf_addresses a ON a.locality_name = upper(q.in_locality)
     AND a.street_name = upper(q.in_street_name)
     AND (q.in_street_type IS NULL OR a.street_type = upper(q.in_street_type))
    GROUP BY q.row", .source_metres_sql("q.lon", "q.lat", "a.longitude", "a.latitude"))))
  q <- near[q, on = "row"]
  has_street <- q$row %in% near$row
  ok <- fifelse(q$row %in% which(loc),
                has_street & !is.na(q$near_m) & q$near_m <= .DET_LOCALITY_REACH_M,
                has_street)
  drop <- q$row[!ok]
  if (length(drop)) joined <- joined[-drop]
  joined
}

# TRUE when the keys exist, are this version, and were built for the rows
# gnaf_addresses holds now. A stale table could name the wrong address.
.det_keys_usable <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_det_keys") ||
      !DBI::dbExistsTable(con, "gnaf_det_keys_meta")) return(FALSE)
  meta <- tryCatch(DBI::dbGetQuery(con, "SELECT n_rows, version, engine,
      (SELECT library_version FROM pragma_version()) AS engine_now FROM gnaf_det_keys_meta"),
    error = function(e) NULL)
  if (is.null(meta) || nrow(meta) != 1L ||
      !identical(as.integer(meta$version), .DET_KEYS_VERSION) ||
      !identical(meta$engine, meta$engine_now)) return(FALSE)
  n <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_addresses
    WHERE COALESCE(alias_type, '') <> 'street_only'")$n
  identical(as.numeric(n), as.numeric(meta$n_rows))
}

# Look parsed inputs up in the deterministic keys. Returns NULL or scored match
# rows (one per answered input) in the shape .exact_label_match() returns.
#
# A hit is verified against the row that produced the key: its key string is
# recomputed and compared with the input's, so a hash collision can never
# answer an input. A supplied state must also agree.
.det_key_match <- function(con, parsed, weights, min_score, keep_named = FALSE) {
  cols <- c("input_id", "in_number_first", "in_number_last", "in_number_suffix",
            "in_flat_number", "in_level_number", "in_lot_number", "in_street_name",
            "in_street_type", "in_street_suffix", "in_locality", "in_postcode", "in_state")
  inputs <- parsed[!is.na(in_street_name) & (!is.na(in_number_first) | !is.na(in_lot_number)),
                   intersect(cols, names(parsed)), with = FALSE]
  if (nrow(inputs) == 0L) return(NULL)
  for (col in setdiff(cols, names(inputs))) set(inputs, j = col, value = NA_character_)
  duckdb::duckdb_register(con, "__gnafr_det_in__", inputs, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_det_in__"), silent = TRUE), add = TRUE)

  in_fields <- .det_input_fields("i")
  # Which kinds an input may use: a kind skips one field, so every other field
  # it keeps that matters for locating the address has to be present.
  kind_ok <- c(
    full = "i.in_postcode IS NOT NULL AND i.in_locality IS NOT NULL",
    postcode = "i.in_locality IS NOT NULL",
    locality = "i.in_postcode IS NOT NULL",
    street_type = "i.in_postcode IS NOT NULL AND i.in_locality IS NOT NULL"
  )
  input_keys <- paste(vapply(names(.DET_KINDS), function(k) sprintf(
    "SELECT i.input_id, upper(trim(i.in_state)) AS state, %d AS kind, %d AS tag,
     %s AS key_string FROM __gnafr_det_in__ i WHERE %s",
    .DET_KINDS[[k]], .DET_KINDS[[k]], .det_key_string_sql(in_fields, .DET_KINDS[[k]]),
    kind_ok[[k]]), character(1L)), collapse = "\nUNION ALL\n")
  # A second reading of an input with a street type: the "type" is the last
  # word of the name and the real type was left out ("8 PARK RISE" for PARK
  # RISE LANE). It is looked up among the keys without a street type (tag 5).
  in_fields_named <- in_fields
  in_fields_named$street <- .score_name_value_sql(
    "(i.in_street_name || ' ' || i.in_street_type)")
  input_keys <- paste0(input_keys, sprintf("
    UNION ALL
    SELECT i.input_id, upper(trim(i.in_state)) AS state, %d AS kind, 5 AS tag,
           %s AS key_string FROM __gnafr_det_in__ i
    WHERE i.in_street_type IS NOT NULL AND %s",
    .DET_KINDS[["street_type"]], .det_key_string_sql(in_fields_named, .DET_KINDS[["street_type"]]),
    kind_ok[["street_type"]]))

  has_sti <- DBI::dbExistsTable(con, "gnaf_street_type_index")
  sti_join <- if (has_sti)
    "LEFT JOIN gnaf_street_type_index sti ON a.street_type IS NULL AND sti.street_name = a.street_name" else ""
  eff_name <- if (has_sti) "COALESCE(sti.effective_name, a.street_name)" else "a.street_name"
  eff_type <- if (has_sti) "COALESCE(sti.effective_type, a.street_type)" else "a.street_type"
  src_fields <- .det_candidate_fields("g")

  # Source rows are fetched by address ID; a row that has changed since the
  # keys were built fails the verification below.
  # Accept only when every allowed correction agrees on one address and none
  # of them is ambiguous (or failed verification); otherwise the full matcher
  # decides. An ambiguous postcode-free key, for instance, means the input's
  # locality also holds this address in another postcode. The record returned
  # is the one the input matched (an alias when it was the alias that
  # matched); resolve_principal / return_principal still apply afterwards.
  joined <- setDT(DBI::dbGetQuery(con, sprintf("
    WITH ik AS (%s),
    hit AS MATERIALIZED (
      SELECT ik.input_id, ik.kind, ik.tag, ik.key_string,
             COALESCE(scoped.principal_pid, d.principal_pid) AS principal_pid,
             COALESCE(scoped.src_pid, scoped.principal_pid, d.src_pid, d.principal_pid) AS src_pid,
             COALESCE(scoped.via_alias, d.via_alias) AS via_alias,
             COALESCE(scoped.n_principal, d.n_principal) AS n_principal
      FROM ik JOIN gnaf_det_keys d ON d.kind = ik.kind AND d.key = hash(ik.key_string)
                                  AND d.state_scope IS NULL
      LEFT JOIN gnaf_det_keys scoped ON d.n_principal > 1 AND scoped.kind = d.kind
                  AND scoped.key = d.key AND scoped.state_scope = ik.state
    ),
    src AS (
      SELECT a.address_detail_pid, a.address_label, a.number_first, a.number_last,
             a.lot_number, a.flat_number, a.level_number,
             %s AS street_name, %s AS street_type, a.street_suffix,
             a.locality_name, a.postcode
      FROM gnaf_addresses a %s
      WHERE a.address_detail_pid IN (SELECT src_pid FROM hit WHERE n_principal = 1)
    ),
    verified AS (
      SELECT h.*, h.n_principal = 1 AND COALESCE(h.key_string = CASE h.kind %s END, FALSE) AS ok
      FROM hit h LEFT JOIN src g ON g.address_detail_pid = h.src_pid
    ),
    -- Reading the type word as part of the name uses every word the input
    -- gave; it outranks the ordinary reading that needs the type changed.
    checked AS (
      SELECT * FROM (
        SELECT v.*, bool_or(v.tag = 5 AND v.ok) OVER (PARTITION BY v.input_id) AS named_hit
        FROM verified v
      ) WHERE NOT (named_hit AND tag = %d)
    ),
    picked AS (
      SELECT input_id, min(kind) FILTER (WHERE ok) AS det_kind,
             arg_min(src_pid, kind) FILTER (WHERE ok) AS src_pid,
             count(DISTINCT principal_pid) FILTER (WHERE ok) AS n_targets,
             count(*) FILTER (WHERE NOT ok) AS n_doubtful,
             arg_min(via_alias, kind) FILTER (WHERE ok) AS via_alias,
             bool_or(tag = 5) FILTER (WHERE ok) AS det_named
      FROM checked GROUP BY input_id
    )
    SELECT p.input_id, p.det_kind, p.via_alias, p.det_named, %s
    FROM picked p JOIN gnaf_addresses g ON g.address_detail_pid = p.src_pid
    WHERE p.n_targets = 1 AND p.n_doubtful = 0",
    input_keys, eff_name, eff_type, sti_join,
    paste(vapply(.DET_KINDS, function(k) sprintf("WHEN %d THEN %s", k,
      .det_key_string_sql(src_fields, k)), character(1L)), collapse = " "),
    .DET_KINDS[["street_type"]], .GNAF_SELECT_COLS)))
  if (nrow(joined) == 0L) return(NULL)
  joined <- parsed[joined, on = "input_id", nomatch = 0L]
  # A state may be added, never changed.
  joined <- joined[is.na(in_state) | toupper(in_state) == toupper(state)]
  if (nrow(joined) == 0L) return(NULL)
  joined <- .det_correction_guard(con, joined)
  if (nrow(joined) == 0L) return(NULL)

  if (anyNA(joined$street_type) && has_sti) {
    sti <- setDT(DBI::dbGetQuery(con,
      "SELECT street_name, effective_name, effective_type FROM gnaf_street_type_index"))
    if (nrow(sti) > 0L) {
      joined[sti, on = "street_name",
        `:=`(street_name = fifelse(is.na(street_type), i.effective_name, street_name),
             street_type = fifelse(is.na(street_type), i.effective_type, street_type))]
    }
  }
  joined <- .score_pairs(joined, weights = weights)
  .set_exact_match_basis(joined, con)
  joined[match_basis != "exact_components", match_basis := "deterministic"]
  # The weighted total undervalues the name-plus-type reading (PARK vs PARK
  # RISE); the ladder, which re-scores every hit, may keep it regardless.
  joined <- joined[total_score >= min_score | (keep_named & det_named %in% TRUE)]
  joined[, det_named := NULL]
  if (nrow(joined) == 0L) return(NULL)
  joined[, match_rank := 1L]
  joined
}
