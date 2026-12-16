# Component scoring.
#
# Every score is defined once, as a DuckDB SQL expression. The bulk matcher
# embeds these expressions in its candidate queries; .score_pairs() runs the
# same expressions over an in-memory table for the R-side callers (exact-label
# matches, gnaf_match_features()). There is no second R implementation to keep
# in step.

# Weights must sum to 100.
.WEIGHTS <- list(postcode = 12L, suburb = 12L, street_name = 16L, street_type = 10L, number = 30L, flat = 20L)

.default_match_weights <- function() {
  as.list(.WEIGHTS)
}

.validate_match_weights <- function(weights) {
  required_names <- names(.WEIGHTS)
  if (!is.list(weights) || is.null(names(weights))) {
    stop("'weights' must be a named list")
  }
  if (anyDuplicated(names(weights)) || !setequal(names(weights), required_names)) {
    stop(
      "'weights' must be a named list with exactly these entries: ",
      paste(required_names, collapse = ", ")
    )
  }
  weights <- weights[required_names]
  if (!all(vapply(weights, function(x) {
    is.numeric(x) && length(x) == 1L && is.finite(x)
  }, logical(1L)))) {
    stop("'weights' values must each be one finite number", call. = FALSE)
  }
  weight_values <- unlist(weights, use.names = TRUE)
  if (any(weight_values < 0)) {
    stop("'weights' values must be non-negative")
  }
  if (!isTRUE(all.equal(sum(weight_values), 100, tolerance = 1e-8))) {
    stop("'weights' must sum to 100")
  }
  lapply(weights, as.numeric)
}

# ---------------------------------------------------------------------------
# Running the SQL scorer from R
# ---------------------------------------------------------------------------

# Columns the score and identity expressions read, by type. Missing columns
# are supplied as NA so callers can pass partial pair tables.
.PAIR_INTEGER_COLUMNS <- c("in_postcode", "postcode", "in_number_first",
  "in_number_last", "number_first", "number_last")
.PAIR_CHARACTER_COLUMNS <- c("address_label", "in_state", "state",
  "in_locality", "locality_name", "in_street_name", "street_name",
  "in_street_type", "street_type", "in_street_suffix", "street_suffix",
  "in_number_suffix", "in_lot_number", "lot_number", "in_flat_type",
  "flat_type", "in_flat_number", "flat_number", "in_level_type", "level_type",
  "in_level_number", "level_number", "in_building_name", "building_name",
  "alias_type")

# A private in-memory database for scoring pairs held in R.
.scoring_con <- function() {
  con <- .gnafr_env$scoring_con
  if (is.null(con) || !DBI::dbIsValid(con)) {
    con <- DBI::dbConnect(duckdb::duckdb())
    .gnafr_env$scoring_con <- con
  }
  con
}

# Evaluate `select` (SQL over alias p) for every row of `pairs`, in row order.
# Each of `stages` adds columns computed from the ones before it. `extra` is a
# named list of further columns (one value per row) the SQL may read.
.query_pairs <- function(pairs, select, stages = character(), extra = list()) {
  n <- nrow(pairs)
  column <- function(name, cast, missing) {
    if (name %in% names(pairs)) suppressWarnings(cast(pairs[[name]])) else rep(missing, n)
  }
  frame <- c(
    lapply(stats::setNames(nm = .PAIR_INTEGER_COLUMNS), column, as.integer, NA_integer_),
    lapply(stats::setNames(nm = .PAIR_CHARACTER_COLUMNS), column, as.character, NA_character_),
    extra
  )
  frame$pair_row <- seq_len(n)
  con <- .scoring_con()
  duckdb::duckdb_register(con, "__gnafr_pairs__", data.table::setDT(frame), overwrite = TRUE)
  on.exit(duckdb::duckdb_unregister(con, "__gnafr_pairs__"), add = TRUE)
  from <- sprintf("(SELECT p.*, %s FROM __gnafr_pairs__ p) p", .pair_columns_sql("p", "p"))
  for (stage in stages) from <- sprintf("(SELECT p.*, %s FROM %s) p", stage, from)
  data.table::setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT %s FROM %s ORDER BY p.pair_row", select, from)))
}

#' Score candidate pairs
#'
#' Adds \code{score_*} columns and \code{total_score} to a table of parsed
#' inputs (\code{in_*} columns) joined to candidates, in place.
#'
#' @param pairs data.table of candidate pairs (modified in place).
#' @param weights Named list of scoring weights.
#' @param street_gate If \code{TRUE} (default), number and flat credit is scaled
#'   by street-name agreement, as in matching. \code{FALSE} returns the raw
#'   agreement on each component, for features that must not depend on it.
#' @noRd
.score_pairs <- function(pairs, weights = .WEIGHTS, street_gate = TRUE) {
  exprs <- .score_sql_exprs(weights, "p", "p",
                            street_gate = if (!isTRUE(street_gate)) "1.0")
  scores <- if (nrow(pairs) > 0L) {
    .query_pairs(pairs, paste(sprintf("%s AS %s", exprs, names(exprs)), collapse = ", "))
  } else {
    data.table::as.data.table(lapply(exprs, function(x) integer()))
  }
  for (name in names(exprs)) data.table::set(pairs, j = name, value = as.integer(scores[[name]]))
  data.table::set(pairs, j = "total_score",
                  value = as.integer(Reduce(`+`, scores[, names(exprs), with = FALSE])))
  pairs
}

# The score every component earns when the input is the address itself.
.perfect_scores <- function(weights) {
  scores <- lapply(weights, function(w) as.integer(round(w)))
  names(scores) <- paste0("score_", names(weights))
  scores <- scores[paste0("score_", names(.WEIGHTS))]
  c(scores, list(total_score = sum(unlist(scores))))
}

# ---------------------------------------------------------------------------
# Score expressions
# ---------------------------------------------------------------------------

# i / g are the table aliases for inputs and candidates respectively.
# street_gate is a SQL expression scaling the number and flat scores by street
# agreement (see .street_gate_sql()). Bulk queries pass a column computed once
# per candidate; otherwise it is derived from the street names.
.score_sql_exprs <- function(weights, i = "i", g = "g",
                             suburb_similarity = NULL,
                             street_similarity = NULL,
                             street_gate = NULL) {
  if (is.null(street_gate)) {
    if (is.null(street_similarity))
      street_similarity <- .name_similarity_sql(
        paste0(i, ".in_street_name"), paste0(g, ".street_name")
      )
    street_gate <- .street_gate_sql(street_similarity)
  }
  list(
    score_postcode = .score_postcode_sql(
      paste0(i, ".in_postcode"), paste0(g, ".postcode"), weights$postcode
    ),
    score_suburb = .score_name_sql(
      paste0(i, ".in_locality"), paste0(g, ".locality_name"), weights$suburb, suburb_similarity
    ),
    score_street_name = .score_name_sql(
      paste0(i, ".in_street_name"), paste0(g, ".street_name"), weights$street_name, street_similarity
    ),
    score_street_type = .score_street_type_sql(weights$street_type, i, g),
    score_number = .score_number_sql(weights$number, i, g, street_gate),
    score_flat = .score_flat_sql(weights$flat, i, g, street_gate)
  )
}

# ---- Value normalisation ---------------------------------------------------
# The R forms are used by features, diagnostics and the exact-label index.

.score_value <- function(x) {
  x <- toupper(trimws(as.character(x)))
  x[is.na(x)] <- ""
  x
}

.score_value_sql <- function(x) {
  sprintf("UPPER(TRIM(COALESCE(CAST(%s AS VARCHAR), '')))", x)
}

.score_name_value <- function(x) {
  trimws(gsub("[[:space:]]+", " ", .score_value(x)))
}

.score_name_value_sql <- function(x) {
  sprintf("TRIM(REGEXP_REPLACE(%s, '[[:space:]]+', ' ', 'g'))", .score_value_sql(x))
}

# Ignore zero padding on numeric identifiers, preserving alphabetic suffixes
# and compound identifiers. Similar-looking but different numbers stay distinct.
.score_identifier_value <- function(x) {
  sub("^0+([0-9]+[A-Z]?)$", "\\1", .score_value(x))
}

.score_identifier_value_sql <- function(x) {
  x <- .score_value_sql(x)
  # Zero-padding is uncommon; blank and ordinary identifiers need no regex.
  sprintf(paste0("CASE WHEN LEFT(%1$s, 1) = '0' THEN ",
    "REGEXP_REPLACE(%1$s, '^0+([0-9]+[A-Z]?)$', '\\1') ELSE %1$s END"), x)
}

.SCORE_DIRECTIONS <- c(N = "NORTH", NTH = "NORTH", S = "SOUTH", STH = "SOUTH",
                       E = "EAST", W = "WEST", NE = "NORTH EAST", NW = "NORTH WEST",
                       SE = "SOUTH EAST", SW = "SOUTH WEST")

# Input types arrive as full words from address_parse(); G-NAF stores its own
# codes (APT, SE, HSE, ...). Both sides go through the parser's dictionary so
# "APARTMENT 210" and "APT 210" agree. APARTMENT, FLAT and UNIT share one
# bucket, as they are used interchangeably for residential sub-addresses.
.get_score_flat_type_map <- function() {
  if (is.null(.gnafr_env$score_flat_type_map)) {
    m <- .get_flat_type_map()
    m[m %in% c("APARTMENT", "FLAT", "UNIT")] <- "UNIT"
    .gnafr_env$score_flat_type_map <- m
  }
  .gnafr_env$score_flat_type_map
}

# LEVEL and FLOOR share a bucket. "B" (basement) is accepted here only: G-NAF's
# level_type is structured, whereas a bare B in free text is too ambiguous to parse.
.get_score_level_type_map <- function() {
  if (is.null(.gnafr_env$score_level_type_map)) {
    m <- .get_level_type_map()
    m[m %in% c("LEVEL", "FLOOR")] <- "LEVEL"
    m["B"] <- "BASEMENT"
    .gnafr_env$score_level_type_map <- m
  }
  .gnafr_env$score_level_type_map
}

.score_mapped_value <- function(x, map) {
  x <- .score_value(x)
  matched <- x %in% names(map)
  x[matched] <- unname(map[x[matched]])
  x
}

# A constant MAP compiles several times faster than a CASE with hundreds of
# arms, which matters because every score query embeds several of these.
.score_mapped_value_sql <- function(x, map) {
  value <- .score_value_sql(x)
  # Identity entries fall through to the COALESCE.
  map <- map[!duplicated(names(map)) & names(map) != unname(map)]
  if (!length(map)) return(value)
  literal <- function(x) paste0("[", paste0("'", gsub("'", "''", x), "'", collapse = ","), "]")
  sprintf("COALESCE(MAP(%s, %s)[%s], %s)", literal(names(map)), literal(unname(map)),
          value, value)
}

.pair_column <- function(pairs, name, default = NA_character_) {
  if (name %in% names(pairs)) pairs[[name]] else rep(default, nrow(pairs))
}

# ---- Postcode --------------------------------------------------------------

# Exact 1, off by one 0.7, two or one adjacent-digit swap 0.4, three 0.2.
.score_postcode_sql <- function(input, candidate, weight) {
  input <- sprintf("TRY_CAST(%s AS INTEGER)", input)
  candidate <- sprintf("TRY_CAST(%s AS INTEGER)", candidate)
  left <- sprintf("LPAD(CAST(%s AS VARCHAR), 4, '0')", input)
  right <- sprintf("LPAD(CAST(%s AS VARCHAR), 4, '0')", candidate)
  sprintf(paste0(
    "CASE WHEN %1$s IS NULL OR %2$s IS NULL OR %1$s NOT BETWEEN 0 AND 9999 ",
    "OR %2$s NOT BETWEEN 0 AND 9999 THEN 0 ",
    "WHEN %1$s = %2$s THEN %3$d WHEN ABS(%1$s - %2$s) = 1 THEN %4$d ",
    "WHEN ABS(%1$s - %2$s) = 2 THEN %5$d WHEN ABS(%1$s - %2$s) = 3 THEN %6$d ",
    "WHEN FLOOR(%1$s / 1000.0) = FLOOR(%2$s / 1000.0) ",
    "AND damerau_levenshtein(%7$s, %8$s) = 1 AND levenshtein(%7$s, %8$s) = 2 ",
    "THEN %5$d ELSE 0 END"), input, candidate,
    as.integer(round(weight)), as.integer(round(weight * 0.7)),
    as.integer(round(weight * 0.4)), as.integer(round(weight * 0.2)), left, right)
}

# ---- Names (suburb and street) ---------------------------------------------

# A common prefix is evidence (Jaro-Winkler), but edit distance also accounts
# for the rest of the name. Squaring the edit similarity rewards small edits
# without giving unrelated names the Jaro-Winkler noise floor as credit.
.NAME_JW_SHARE <- 0.5
.NAME_DIRECTION_CONFLICT <- 0.5
.NAME_AXES <- list(ns = c("NORTH", "SOUTH"), ew = c("EAST", "WEST"))

# Jaro-Winkler of unrelated names of similar length lands at 0.48-0.60;
# genuine near-matches at 0.84-1.00. Credit ramps up quadratically between.
.COMPONENT_SIM_LOW <- 0.60
.COMPONENT_SIM_HIGH <- 1.0
.COMPONENT_SIM_FLOOR <- 0.05

.component_similarity_sql <- function(sim_expr) {
  ramp <- sprintf("GREATEST(0.0, LEAST(1.0, (%s - %g) / %g))", sim_expr,
                  .COMPONENT_SIM_LOW, .COMPONENT_SIM_HIGH - .COMPONENT_SIM_LOW)
  sprintf("(%g + %g * POWER(%s, 2))", .COMPONENT_SIM_FLOOR, 1 - .COMPONENT_SIM_FLOOR, ramp)
}

# Edit similarity over UTF-8 bytes, matching DuckDB's string functions.
.score_edit_similarity_sql <- function(input, candidate) {
  sprintf(paste0("(1.0 - damerau_levenshtein(%1$s, %2$s) / ",
    "GREATEST(1, OCTET_LENGTH(ENCODE(%1$s)), OCTET_LENGTH(ENCODE(%2$s))))"),
    input, candidate)
}

# +1, -1 or 0 according to which end of a compass axis a normalised name names.
.name_direction_sql <- function(x, axis) {
  sprintf(paste0(
    "(CAST(REGEXP_MATCHES(%1$s, '(^| )%2$s( |$)') AS INTEGER) - ",
    "CAST(REGEXP_MATCHES(%1$s, '(^| )%3$s( |$)') AS INTEGER))"), x, axis[1L], axis[2L])
}

.name_similarity_sql <- function(input, candidate) {
  input <- .score_name_value_sql(input)
  candidate <- .score_name_value_sql(candidate)
  directions <- function(x) vapply(.NAME_AXES, function(axis)
    .name_direction_sql(x, axis), character(1L))
  .name_similarity_core_sql(input, candidate, directions(input), directions(candidate))
}

# The similarity of two names already passed through .score_name_value_sql(),
# given their direction signs for each of .NAME_AXES. Bulk queries compute
# both once per name and pass columns here, instead of once per comparison.
# Exactly 0 only when a name is missing; opposing directions halve the credit.
.name_similarity_core_sql <- function(input, candidate, input_directions,
                                      candidate_directions) {
  jw <- sprintf("jaro_winkler_similarity(%s, %s)", input, candidate)
  conflicts <- sprintf("%s * %s < 0", input_directions, candidate_directions)
  sprintf(paste0(
    "CASE WHEN %1$s = '' OR %2$s = '' THEN 0.0 WHEN %1$s = %2$s THEN 1.0 ELSE ",
    "GREATEST(%3$g, %4$g * %5$s + %6$g * POWER(%7$s, 2)) * ",
    "CASE WHEN %8$s THEN %9$g ELSE 1.0 END END"),
    input, candidate, .COMPONENT_SIM_FLOOR, .NAME_JW_SHARE,
    .component_similarity_sql(jw), 1 - .NAME_JW_SHARE,
    .score_edit_similarity_sql(input, candidate),
    paste(conflicts, collapse = " OR "), .NAME_DIRECTION_CONFLICT)
}

# The letters A-Z a name contains, as bits of a BIGINT.
.name_letter_mask_sql <- function(x) {
  paste0("(", paste(sprintf("(CAST(CONTAINS(%s, '%s') AS BIGINT) << %d)", x, LETTERS, 0:25),
                    collapse = " | "), ")")
}

# An upper bound on .name_similarity_core_sql() that skips the edit distance,
# which costs some thirty times Jaro-Winkler. Edits number at least the
# difference in length, and at least the letters either name has that the other
# lacks (masks from .name_letter_mask_sql()); direction conflicts only lower
# the score. Bulk queries use it to discard hopeless names before computing the
# real thing.
.name_similarity_bound_sql <- function(input, candidate, input_mask, candidate_mask) {
  octets <- function(x) sprintf("OCTET_LENGTH(ENCODE(%s))", x)
  min_edits <- sprintf("GREATEST(ABS(%s - %s), BIT_COUNT(%s & ~%s), BIT_COUNT(%s & ~%s))",
    octets(input), octets(candidate), input_mask, candidate_mask, candidate_mask, input_mask)
  edit_bound <- sprintf("(1.0 - %s / GREATEST(1, %s, %s))", min_edits, octets(input), octets(candidate))
  sprintf(paste0(
    "CASE WHEN %1$s = '' OR %2$s = '' THEN 0.0 WHEN %1$s = %2$s THEN 1.0 ELSE ",
    "GREATEST(%3$g, %4$g * %5$s + %6$g * POWER(%7$s, 2)) END"),
    input, candidate, .COMPONENT_SIM_FLOOR, .NAME_JW_SHARE,
    .component_similarity_sql(sprintf("jaro_winkler_similarity(%s, %s)", input, candidate)),
    1 - .NAME_JW_SHARE, edit_bound)
}

# How many different letters two names can differ by (letters only one of them
# has) and still reach `similarity`, for an input name of each length from 1 to
# .LETTER_LIMIT_LENGTH. Counting letters is far cheaper than Jaro-Winkler, so
# state-wide searches use it to discard most streets first.
#
# A letter only one name has cannot be matched, which limits the matching
# characters and so Jaro; a shared prefix adds at most 0.4 of the rest; and each
# is an edit. NULL at 0.5 or less, where a Jaro-Winkler of 1 could be enough by
# itself and the lengths are no longer bounded.
.LETTER_LIMIT_LENGTH <- 60L

.name_letter_limits <- function(similarity) {
  if (similarity <= 0.5) return(NULL)
  similarity <- min(similarity, 1)
  key <- sprintf("letter_limits_%.6f", similarity)
  if (!is.null(.gnafr_env[[key]])) return(.gnafr_env[[key]])
  limits <- vapply(seq_len(.LETTER_LIMIT_LENGTH), function(n) {
    # Beyond these lengths the edits alone rule a candidate out.
    edit_floor <- sqrt((similarity - .NAME_JW_SHARE) / (1 - .NAME_JW_SHARE))
    g <- data.table::CJ(m = seq_len(ceiling(n / edit_floor)), only_i = 0:min(n, 26L), only_k = 0:26)
    g <- g[only_k <= m]
    common <- pmax(0, pmin(n - g$only_i, g$m - g$only_k))
    jaro <- (common / n + common / g$m + 1) / 3
    jw <- jaro + 0.4 * (1 - jaro)
    ramp <- pmax(0, pmin(1, (jw - .COMPONENT_SIM_LOW) / (.COMPONENT_SIM_HIGH - .COMPONENT_SIM_LOW)))
    component <- .COMPONENT_SIM_FLOOR + (1 - .COMPONENT_SIM_FLOOR) * ramp^2
    edits <- pmax(abs(n - g$m), g$only_i, g$only_k)
    best <- .NAME_JW_SHARE * component + (1 - .NAME_JW_SHARE) * (1 - edits / pmax(n, g$m))^2
    # A little slack, so rounding cannot discard a name that just qualifies.
    max(0L, (g$only_i + g$only_k)[best >= similarity - 1e-6])
  }, numeric(1L))
  .gnafr_env[[key]] <- as.integer(limits)
  .gnafr_env[[key]]
}

# The limit for a normalised input name. Blank, very long and non-ASCII names
# (DuckDB compares characters, not bytes) get one that discards nothing.
.name_letter_limit_sql <- function(x, limits) {
  sprintf(paste0("CASE WHEN LENGTH(%1$s) BETWEEN 1 AND %2$d AND OCTET_LENGTH(ENCODE(%1$s)) = LENGTH(%1$s) ",
                 "THEN [%3$s][LENGTH(%1$s)] ELSE 64 END"), x, length(limits), paste(limits, collapse = ", "))
}

# Optional similarity is an already-computed credit factor, shared with the
# pruning bound in the bulk query.
.score_name_sql <- function(input, candidate, weight, similarity = NULL) {
  if (is.null(similarity)) similarity <- .name_similarity_sql(input, candidate)
  .score_normalised_name_sql(.score_name_value_sql(input),
                             .score_name_value_sql(candidate), weight, similarity)
}

# Rounding must not promote an imperfect name to full agreement.
.score_normalised_name_sql <- function(input, candidate, weight, similarity) {
  sprintf(paste0(
    "CASE WHEN %1$s IS NULL OR %2$s IS NULL OR %1$s = '' OR %2$s = '' THEN 0",
    " WHEN %1$s = %2$s THEN %3$d",
    " ELSE CAST(LEAST(%4$d, ROUND_EVEN(%5$g * %6$s, 0)) AS INTEGER) END"
  ), input, candidate, as.integer(round(weight)),
  as.integer(max(0, round(weight) - 1)), weight,
  similarity)
}

# A house number or unit only locates an address within a street, so their
# credit is scaled by street-name agreement: 1 for the same street or when
# either name is missing, falling with name similarity otherwise. Without this,
# a wrong street sharing the number and unit outranks the right street whose
# number is simply absent from G-NAF.
.street_gate_sql <- function(similarity) {
  sprintf("(CASE WHEN %1$s = 0.0 THEN 1.0 ELSE %1$s END)", similarity)
}

# The gate multiplies inside the component's single rounding; nesting a second
# ROUND_EVEN around these CASE trees makes DuckDB's optimiser very slow.
.gate_factor_sql <- function(gate) {
  if (is.null(gate)) "" else paste0(" * ", gate)
}

# ---- Street type and direction ---------------------------------------------

# Missing type: half. Different type: 0.4. A direction qualifies the type:
# missing halves it, a conflicting direction zeroes it.
.score_street_type_sql <- function(weight, i, g) {
  i_type <- paste0(i, ".mt_in_street_type")
  g_type <- paste0(g, ".mt_street_type")
  i_suffix <- paste0(i, ".mt_in_street_suffix")
  g_suffix <- paste0(g, ".mt_street_suffix")
  # Check "missing" before "equal", so two absent types are not an agreement.
  raw_input <- .score_value_sql(paste0(i, ".in_street_type"))
  raw_candidate <- .score_value_sql(paste0(g, ".street_type"))
  type <- sprintf(paste0("CASE WHEN %1$s = '' OR %2$s = '' THEN 0.5 ",
    "WHEN %1$s = %2$s THEN 1.0 WHEN %3$s = %4$s THEN 1.0 ELSE 0.4 END"),
    raw_input, raw_candidate, i_type, g_type)
  suffix <- sprintf("CASE WHEN %1$s = %2$s THEN 1.0 WHEN %1$s = '' OR %2$s = '' THEN 0.5 ELSE 0.0 END", i_suffix, g_suffix)
  sprintf("CAST(ROUND_EVEN(%g * (%s) * (%s), 0) AS INTEGER)", weight, type, suffix)
}

# ---- Street number and lot -------------------------------------------------

# The number immediately before the candidate's street in its label, so a
# unit, level or building prefix cannot be mistaken for the house number. The
# databases do not store number suffixes separately.
.candidate_number_token_sql <- function(g = "g") {
  label <- sprintf("UPPER(%s.address_label)", g)
  # A lot-only label must never supply a fallback house number.
  label <- sprintf(paste0("CASE WHEN STRPOS(%1$s, 'LOT ') > 0 THEN ",
    "REGEXP_REPLACE(%1$s, '\\bLOT +[0-9]+[A-Z]?(-[0-9]+[A-Z]?)?\\b', '', 'g') ",
    "ELSE %1$s END"), label)
  fallback <- sprintf(paste0(
    "REGEXP_EXTRACT(%s, ",
    "'(^|[ /])([0-9]+[A-Z]?(-[0-9]+[A-Z]?)?) +' || ",
    "REGEXP_ESCAPE(UPPER(TRIM(%s.street_name))) || '( |,|$)', 2)"
  ), label, g)
  # Compiling a per-row regex is expensive. Locate the street literally, then
  # extract the preceding number with a constant pattern; unusual layouts
  # still use the street-specific search.
  street <- sprintf("UPPER(TRIM(%s.street_name))", g)
  position <- sprintf("STRPOS(%s, ' ' || %s)", label, street)
  token <- sprintf(paste0(
    "REGEXP_EXTRACT(SUBSTR(%s, 1, %s - 1), ",
    "'(^|[ /])([0-9]+[A-Z]?(-[0-9]+[A-Z]?)?) *$', 2)"
  ), label, position)
  boundary <- sprintf("SUBSTR(%s, %s + 1 + LENGTH(%s), 1)",
                      label, position, street)
  extracted <- sprintf(paste0(
    "CASE WHEN %s > 0 AND %s IN ('', ' ', ',') AND %s != '' ",
    "THEN %s ELSE %s END"
  ), position, boundary, token, token, fallback)
  # A label with no digit cannot have a number token. Nor is one needed for a
  # stored number with no suffix letter in the label (most rows), which skips
  # the costly extraction.
  sprintf(paste0("CASE WHEN %1$s.street_name IS NOT NULL AND ",
    "NOT REGEXP_MATCHES(%1$s.address_label, '[0-9]') THEN '' ",
    "WHEN %1$s.number_first IS NOT NULL AND ",
    "NOT REGEXP_MATCHES(UPPER(%1$s.address_label), '[0-9][A-Z]') THEN '' ELSE %2$s END"),
    g, extracted)
}

# Values the score and identity expressions read more than once, computed
# once per pair: the candidate's house number and suffix (recovered from its
# label when G-NAF leaves them out), the normalised unit, level and lot
# identifiers, and the canonical street, unit and level types and street
# direction on both sides (mt_*). Every query adds these columns before scoring;
# inlining them instead multiplies the size of the SQL and its compile time.
.pair_columns_sql <- function(i = "i", g = "g") {
  token <- .candidate_number_token_sql(g)
  ident <- function(alias, column, name)
    sprintf("%s AS %s", .score_identifier_value_sql(paste0(alias, ".", column)), name)
  mapped <- function(column, map) sprintf("%s AS mt_in_%s, %s AS mt_%s",
    .score_mapped_value_sql(paste0(i, ".in_", column), map), column,
    .score_mapped_value_sql(paste0(g, ".", column), map), column)
  paste(c(
    sprintf(paste0("COALESCE(%1$s.number_first, TRY_CAST(REGEXP_EXTRACT(%2$s, '^[0-9]+') ",
      "AS INTEGER)) AS cand_number_first"), g, token),
    # No digit followed by a letter in the label means no suffix to extract.
    sprintf(paste0("CASE WHEN REGEXP_MATCHES(UPPER(%1$s.address_label), '[0-9][A-Z]') ",
      "THEN COALESCE(REGEXP_EXTRACT(%2$s, '^[0-9]+([A-Z]?)', 1), '') ELSE '' END ",
      "AS cand_number_suffix"), g, token),
    ident(i, "in_flat_number", "id_in_flat"), ident(g, "flat_number", "id_flat"),
    ident(i, "in_level_number", "id_in_level"), ident(g, "level_number", "id_level"),
    ident(i, "in_lot_number", "id_in_lot"), ident(g, "lot_number", "id_lot"),
    mapped("street_type", .get_street_type_map()),
    mapped("street_suffix", .SCORE_DIRECTIONS),
    mapped("flat_type", .get_score_flat_type_map()),
    mapped("level_type", .get_score_level_type_map())
  ), collapse = ", ")
}

# R form of the token, for features and the exact-label index.
.candidate_number_token <- function(pairs) {
  street <- .pair_column(pairs, "street_name")
  label <- toupper(.pair_column(pairs, "address_label"))
  lot <- which(grepl("LOT ", label, fixed = TRUE))
  label[lot] <- gsub("\\bLOT +[0-9]+[A-Z]?(-[0-9]+[A-Z]?)?\\b", "", label[lot], perl = TRUE)
  pattern <- paste0(
    "(^|[ /])([0-9]+[A-Z]?(-[0-9]+[A-Z]?)?) +\\Q",
    toupper(trimws(street)), "\\E( |,|$)"
  )
  found <- stringi::stri_match_first_regex(label, pattern)[, 3L]
  found[is.na(street) | !nzchar(trimws(street))] <- NA_character_
  found
}

# Street numbers compare as inclusive intervals: exact 1, candidate contains
# input 0.7, input contains candidate 0.5, partial overlap 0.3. A number suffix
# multiplies: agreement 1, missing on either side 0.5, conflict 0.
#
# Lots: an explicit street number takes precedence. A lot-only input compares
# lots, preferring a lot-only candidate (1) over a numbered address on that
# lot (0.9). A street number that equals a lot-only candidate's lot earns 0.8:
# rural lots are often written without the word LOT.
.score_number_sql <- function(weight, i, g, gate = NULL) {
  g_first <- paste0(g, ".cand_number_first")
  i_first <- paste0(i, ".in_number_first")
  # An end before the start (a truncated "192-19") carries no range.
  i_end <- sprintf("CASE WHEN %1$s.in_number_last >= %2$s THEN %1$s.in_number_last ELSE %2$s END",
                   i, i_first)
  g_end <- sprintf("COALESCE(%s.number_last, %s)", g, g_first)
  i_suffix <- .score_value_sql(paste0(i, ".in_number_suffix"))
  g_suffix <- paste0(g, ".cand_number_suffix")
  i_lot <- paste0(i, ".id_in_lot")
  g_lot <- paste0(g, ".id_lot")
  interval <- sprintf(paste0(
    "CASE WHEN %1$s IS NULL OR %2$s IS NULL OR %4$s < %2$s THEN 0.0",
    " WHEN %1$s = %2$s AND %3$s = %4$s THEN 1.0",
    " WHEN %2$s <= %1$s AND %3$s <= %4$s THEN 0.7",
    " WHEN %1$s <= %2$s AND %4$s <= %3$s THEN 0.5",
    " WHEN %1$s <= %4$s AND %2$s <= %3$s THEN 0.3 ELSE 0.0 END"
  ), i_first, g_first, i_end, g_end)
  suffix <- sprintf(paste0(
    "CASE WHEN %1$s = %2$s THEN 1.0",
    " WHEN %1$s = '' OR %2$s = '' THEN 0.5 ELSE 0.0 END"
  ), i_suffix, g_suffix)
  sprintf(paste0(
    "CAST(ROUND_EVEN(%1$g%2$s * (CASE",
    " WHEN %3$s IS NULL AND %4$s != '' THEN",
    " CASE WHEN %4$s != %5$s THEN 0.0 WHEN %6$s IS NULL THEN 1.0 ELSE 0.9 END",
    " WHEN %3$s IS NOT NULL AND %10$s.in_number_last IS NULL AND %6$s IS NULL",
    " AND %4$s = '' AND %5$s != '' AND %5$s = CAST(%3$s AS VARCHAR) || %7$s THEN 0.8",
    " ELSE (%8$s) * (%9$s) END), 0) AS INTEGER)"
  ), weight, .gate_factor_sql(gate), i_first, i_lot, g_lot, g_first, i_suffix,
  interval, suffix, i)
}

# ---- Unit and level --------------------------------------------------------

# Each identifier: agreement 1; the same number under a different type 0.75
# (SHOP 2 for UNIT 2 is far likelier a mislabel than a different premises);
# missing on either side 0.5; a different number 0. Units and levels share the
# flat weight 60/40 when both carry evidence. An untyped "2 78 QUEEN ST" parses
# as a unit; it earns 0.7 against level 2 of a building with no units, just
# below a unit 2 of another type.
.score_flat_sql <- function(weight, i, g, gate = NULL) {
  i_flat <- paste0(i, ".id_in_flat")
  g_flat <- paste0(g, ".id_flat")
  i_level <- paste0(i, ".id_in_level")
  g_level <- paste0(g, ".id_level")
  identifier <- function(input, candidate, input_type, candidate_type) {
    sprintf(paste0(
      "CASE WHEN %1$s = %2$s AND NOT (%3$s != '' AND %4$s != '' AND %3$s != %4$s) THEN 1.0",
      " WHEN %1$s = %2$s AND %1$s != '' THEN 0.75",
      " WHEN %1$s = %2$s OR %1$s = '' OR %2$s = '' THEN 0.5 ELSE 0.0 END"
    ), input, candidate, input_type, candidate_type)
  }
  flat <- identifier(i_flat, g_flat, paste0(i, ".mt_in_flat_type"), paste0(g, ".mt_flat_type"))
  level <- identifier(i_level, g_level, paste0(i, ".mt_in_level_type"), paste0(g, ".mt_level_type"))
  flat_present <- sprintf("(%s != '' OR %s != '')", i_flat, g_flat)
  level_present <- sprintf("(%s != '' OR %s != '')", i_level, g_level)
  unit_as_level <- sprintf("(%1$s != '' AND %2$s = '' AND %3$s = '' AND %1$s = %4$s)",
                           i_flat, i_level, g_flat, g_level)
  sprintf(paste0(
    "CAST(ROUND_EVEN(%g%s * (CASE WHEN %s THEN 0.7",
    " WHEN %s AND %s THEN 0.6 * (%s) + 0.4 * (%s)",
    " WHEN %s THEN (%s) WHEN %s THEN (%s) ELSE 1.0 END), 0) AS INTEGER)"
  ), weight, .gate_factor_sql(gate), unit_as_level, flat_present, level_present,
  flat, level, flat_present, flat, level_present, level)
}
