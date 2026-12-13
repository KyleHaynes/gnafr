# Ladder scoring.
#
# The weighted total (R/score.R) adds six partial credits, so a number of 92
# can mean a typo in the suburb or a guess at which unit was meant. The ladder
# score instead says how far down the address the match reaches, then takes
# off fixed, visible amounts for each thing that had to be changed or assumed.
# It borrows from the Queensland geocoder (PLSplus: deepest level confirmed,
# exact vs fuzzy, -3 for an alias locality), NSW Point / Geoscape
# (ceiling-minus-deductions, per-component match codes) and Australia Post
# AMAS (a wrong match is worse than none; at most one regional correction).
#
# Each candidate gets:
#   * a code per component: exact, fuzzy1 (one edit), fuzzy, range, partial,
#     omitted (the address has it, the input left it out), unused (the input
#     has it, the address does not), type_differs, conflict, missing, absent;
#   * match_level: SUBADDRESS, ADDRESS, RANGE, PRIMARY (a unit was given but
#     the base address is returned), UNIT_MISMATCH, STREET, LOCALITY;
#   * confidence: the level's ceiling minus deductions, with caps when both
#     the suburb and postcode are doubtful or the state disagrees.
#
# The SQL search still retrieves and pre-ranks candidates with the weighted
# score; the ladder re-scores the few it keeps per input, re-ranks them and
# reports status (matched, tied, ambiguous) and a suggested action.

.LADDER <- list(
  # PRIMARY (a unit was given but only the building's address was found) sits
  # just under the accept_with_changes band: it always wants a look.
  ceiling = c(SUBADDRESS = 100, ADDRESS = 100, RANGE = 94, PRIMARY = 88,
              UNIT_MISMATCH = 84, STREET = 70, LOCALITY = 40),
  # A street whose name is less similar than this is a different street.
  street_match_sim = 0.75,
  street_fuzzy1 = 3, street_fuzzy_per = 40, street_fuzzy_min = 4, street_fuzzy_max = 20,
  # Per contracted or mistyped word when names are compared word by word.
  street_word = 3,
  locality_missing = 2, locality_fuzzy1 = 2, locality_fuzzy_per = 30,
  locality_fuzzy_min = 3, locality_fuzzy_max = 15, locality_conflict = 15,
  locality_match_sim = 0.80,
  postcode_omitted = 1, postcode_conflict = 4, postcode_conflict_weak_locality = 8,
  # Checked against Queensland's property index (dev/benchmark_pli.R): a range
  # (12 for 10-14), another street type (ROAD for STREET), a number read as a
  # lot, or 12 matched to 12A were each wrong more often than right when
  # accepted unseen, so each one now wants a look (accept_with_changes).
  type_omitted = 1, type_unused = 1, type_conflict = 6,
  suffix_omitted = 2, suffix_unused = 3, suffix_conflict = 9,
  number_suffix_omitted = 6, number_suffix_unused = 6, number_as_lot = 6,
  # A lot with no street number (LOT 3 SMITH ROAD) is not unique: the same lot
  # number recurs on other plans along a road, and G-NAF may hold only one of
  # them. It is never accepted unseen, not even on its exact label.
  lot_only = 6,
  unit_type_differs = 2, unit_omitted = 15, unit_as_level = 5,
  level_omitted = 2, level_unused = 3, level_type_differs = 2, level_conflict = 9,
  # alias: the match needed another name for the locality or street (as QLD's
  # geocoder deducts); an ADDRESS:* alias is the same address, so costs nothing.
  building_conflict = 4, building_fuzzy = 1, building_unused = 2, alias = 1,
  cap_weak_region = 69, cap_state_conflict = 75,
  # Status: a runner-up this close is a tie or an ambiguity.
  ambiguous_gap = 3,
  # Two records of one address further apart than this (metres) are two places.
  same_place_m = 100,
  # Action bands.
  accept = 95, accept_with_changes = 90,
  # The SQL search keeps this many candidates per input for re-ranking, above
  # this weighted-score floor (or the caller's min_score, if lower). Inputs
  # left unmatched are searched again on the lower rescue floor: the weighted
  # score undervalues some streets the ladder accepts (SKLN for SKYLINE), and
  # a low floor for every input would double the search time.
  rerank_k = 3L, retrieval_floor = 60L, rescue_floor = 40L
)

# The weighted-score floor for the candidate search; lowered while rescuing.
.ladder_retrieval_floor <- function() {
  getOption("gnafr.ladder_floor", .LADDER$retrieval_floor)
}

.LADDER_LEVELS <- names(.LADDER$ceiling)

# SQL CASE mapping a code column to a deduction.
.ladder_case <- function(x, values, otherwise = "0") {
  arms <- paste(sprintf("WHEN %s = '%s' THEN %s", x, names(values), values), collapse = " ")
  sprintf("(CASE %s ELSE %s END)", arms, otherwise)
}

# Stage 1: similarities and per-component codes over pair alias p (which
# already carries the .pair_columns_sql() columns).
.ladder_codes_sql <- function(p = "p") {
  col <- function(x) paste0(p, ".", x)
  nm <- function(x) .score_name_value_sql(col(x))
  presence <- function(i, g) sprintf(paste0(
    "CASE WHEN %1$s = '' AND %2$s = '' THEN 'absent' WHEN %1$s = '' THEN 'omitted' ",
    "WHEN %2$s = '' THEN 'unused' WHEN %1$s = %2$s THEN 'exact' ELSE 'conflict' END"), i, g)
  name_code <- function(i, g, sim, threshold) sprintf(paste0(
    "CASE WHEN %1$s = '' THEN 'missing' WHEN %2$s = '' THEN 'conflict' ",
    "WHEN %1$s = %2$s THEN 'exact' WHEN damerau_levenshtein(%1$s, %2$s) = 1 THEN 'fuzzy1' ",
    "WHEN %3$s >= %4$g THEN 'fuzzy' ELSE 'conflict' END"), i, g, sim, threshold)
  i1 <- col("in_number_first")
  g1 <- col("cand_number_first")
  i_end <- sprintf("CASE WHEN %1$s >= %2$s THEN %1$s ELSE %2$s END", col("in_number_last"), i1)
  g_end <- sprintf("COALESCE(%s, %s)", col("number_last"), g1)
  i_suffix <- .score_value_sql(col("in_number_suffix"))
  number <- sprintf(paste0(
    # A lot named without a street number agrees exactly with a lot-only
    # address; a numbered address that carries the lot is only a reading of it.
    "CASE WHEN %1$s IS NULL AND %5$s != '' THEN ",
    "CASE WHEN %5$s = %6$s THEN CASE WHEN %2$s IS NULL THEN 'exact' ELSE 'equivalent' END ",
    "ELSE 'conflict' END ",
    "WHEN %1$s IS NULL THEN CASE WHEN %2$s IS NULL THEN 'absent' ELSE 'omitted' END ",
    "WHEN %2$s IS NULL THEN CASE WHEN %6$s != '' AND %6$s = CAST(%1$s AS VARCHAR) || %7$s ",
    "THEN 'equivalent' ELSE 'unused' END ",
    "WHEN %4$s < %2$s THEN 'conflict' ",
    "WHEN %1$s = %2$s AND %3$s = %4$s THEN 'exact' ",
    "WHEN %2$s <= %1$s AND %3$s <= %4$s THEN 'range' ",
    "WHEN %1$s <= %4$s AND %2$s <= %3$s THEN 'partial' ELSE 'conflict' END"),
    i1, g1, i_end, g_end, col("id_in_lot"), col("id_lot"), i_suffix)
  sub <- function(i, g, it, gt) sprintf(paste0(
    "CASE WHEN %1$s = '' AND %2$s = '' THEN 'absent' WHEN %1$s = '' THEN 'omitted' ",
    "WHEN %2$s = '' THEN 'unused' WHEN %1$s = %2$s THEN ",
    "CASE WHEN %3$s != '' AND %4$s != '' AND %3$s != %4$s THEN 'type_differs' ELSE 'exact' END ",
    "ELSE 'conflict' END"), i, g, it, gt)
  unit_as_level <- sprintf("(%1$s != '' AND %2$s = '' AND %3$s = '' AND %1$s = %4$s)",
    col("id_in_flat"), col("id_in_level"), col("id_flat"), col("id_level"))
  street_sim <- .name_similarity_sql(col("in_street_name"), col("street_name"))
  loc_sim <- .name_similarity_sql(col("in_locality"), col("locality_name"))
  in_building <- nm("in_building_name")
  building <- nm("building_name")
  # Word-by-word reading (.ladder_street_equiv()) rescues names the whole-name
  # similarity rejects, or grades them more kindly.
  street_code <- sprintf(paste0(
    "CASE WHEN %1$s IS NOT NULL AND (%2$s) IN ('conflict', 'fuzzy') THEN ",
    "CASE WHEN %1$s <= 1 THEN 'equivalent' ELSE 'fuzzy' END ELSE (%2$s) END"),
    col("lad_eq_cost"), name_code(nm("in_street_name"), nm("street_name"),
                                  street_sim, .LADDER$street_match_sim))
  whole <- function(code) sprintf("CASE WHEN %s THEN 'equivalent' ELSE %s END",
                                  col("lad_eq_full"), code)
  # The input's type word was part of the name: its real type was left out.
  type_code <- sprintf("CASE WHEN %s THEN 'omitted' ELSE %s END", col("lad_eq_notype"),
    whole(presence(col("mt_in_street_type"), col("mt_street_type"))))
  c(
    sprintf("%s AS lad_street_sim", street_sim),
    sprintf("%s AS lad_locality_sim", loc_sim),
    sprintf("%s AS code_street_name", street_code),
    sprintf("%s AS code_locality", name_code(nm("in_locality"), nm("locality_name"),
      loc_sim, .LADDER$locality_match_sim)),
    sprintf(paste0("CASE WHEN TRY_CAST(%1$s AS INTEGER) IS NULL THEN 'omitted' ",
      "WHEN TRY_CAST(%1$s AS INTEGER) = TRY_CAST(%2$s AS INTEGER) THEN 'exact' ",
      "ELSE 'conflict' END AS code_postcode"), col("in_postcode"), col("postcode")),
    sprintf(paste0("CASE WHEN %1$s = '' THEN 'omitted' WHEN %1$s = %2$s THEN 'exact' ",
      "ELSE 'conflict' END AS code_state"), .score_value_sql(col("in_state")),
      .score_value_sql(col("state"))),
    sprintf("%s AS code_street_type", type_code),
    sprintf("%s AS code_street_suffix",
            whole(presence(col("mt_in_street_suffix"), col("mt_street_suffix")))),
    sprintf("%s AS code_number", number),
    sprintf("%s AS code_number_suffix", presence(i_suffix, col("cand_number_suffix"))),
    sprintf("CASE WHEN %s THEN 'as_level' ELSE %s END AS code_unit", unit_as_level,
      sub(col("id_in_flat"), col("id_flat"), col("mt_in_flat_type"), col("mt_flat_type"))),
    sprintf("CASE WHEN %s THEN 'absent' ELSE %s END AS code_level", unit_as_level,
      sub(col("id_in_level"), col("id_level"), col("mt_in_level_type"), col("mt_level_type"))),
    sprintf(paste0("CASE WHEN %1$s = '' THEN 'absent' WHEN %2$s = '' THEN 'unused' ",
      "WHEN %1$s = %2$s THEN 'exact' WHEN jaro_winkler_similarity(%1$s, %2$s) >= 0.9 THEN 'fuzzy' ",
      "ELSE 'conflict' END AS code_building"), in_building, building),
    sprintf(paste0("COALESCE(%1$s IS NOT NULL AND %1$s <> 'street_only' AND ",
      "NOT starts_with(%1$s, 'ADDRESS'), FALSE) AS lad_alias"), col("alias_type"))
  )
}

# Stage 2: level from the codes.
.ladder_level_sql <- function(p = "p") {
  col <- function(x) paste0(p, ".", x)
  sprintf(paste0(
    "CASE WHEN %1$s IN ('conflict', 'missing') THEN 'LOCALITY' ",
    "WHEN %2$s IN ('conflict', 'omitted', 'unused') OR %3$s = 'conflict' THEN 'STREET' ",
    "WHEN %4$s = 'conflict' OR (%5$s = 'conflict' AND %4$s NOT IN ('exact', 'type_differs')) ",
    "THEN 'UNIT_MISMATCH' ",
    "WHEN %4$s = 'unused' OR (%5$s = 'unused' AND %4$s NOT IN ('exact', 'type_differs', 'as_level')) ",
    "THEN 'PRIMARY' ",
    "WHEN %2$s IN ('range', 'partial') THEN 'RANGE' ",
    "WHEN %4$s IN ('exact', 'type_differs', 'as_level') OR %5$s IN ('exact', 'type_differs') ",
    "THEN 'SUBADDRESS' ELSE 'ADDRESS' END AS match_level"),
    col("code_street_name"), col("code_number"), col("code_number_suffix"),
    col("code_unit"), col("code_level"))
}

# Stage 3: confidence = ceiling - deductions, capped.
.ladder_confidence_sql <- function(p = "p") {
  L <- .LADDER
  col <- function(x) paste0(p, ".", x)
  graded <- function(sim, per, lo, hi) sprintf(
    "LEAST(%g, GREATEST(%g, CEIL((1.0 - %s) * %g)))", hi, lo, sim, per)
  street_graded <- graded(col("lad_street_sim"), L$street_fuzzy_per, L$street_fuzzy_min,
                          L$street_fuzzy_max)
  deductions <- c(
    .ladder_case(col("code_street_name"), c(fuzzy1 = L$street_fuzzy1,
      equivalent = col("lad_eq_cost"),
      fuzzy = sprintf("CASE WHEN %1$s IS NULL THEN %2$s ELSE LEAST(%1$s, %2$s) END",
                      col("lad_eq_cost"), street_graded))),
    .ladder_case(col("code_locality"), c(missing = L$locality_missing, fuzzy1 = L$locality_fuzzy1,
      fuzzy = graded(col("lad_locality_sim"), L$locality_fuzzy_per, L$locality_fuzzy_min,
                     L$locality_fuzzy_max), conflict = L$locality_conflict)),
    .ladder_case(col("code_postcode"), c(omitted = L$postcode_omitted,
      conflict = sprintf("CASE WHEN %s = 'exact' THEN %g ELSE %g END", col("code_locality"),
                         L$postcode_conflict, L$postcode_conflict_weak_locality))),
    .ladder_case(col("code_street_type"), c(omitted = L$type_omitted, unused = L$type_unused,
                                            conflict = L$type_conflict)),
    .ladder_case(col("code_street_suffix"), c(omitted = L$suffix_omitted,
      unused = L$suffix_unused, conflict = L$suffix_conflict)),
    sprintf("CASE WHEN %s IN ('exact', 'range', 'partial') THEN %s ELSE 0 END",
      col("code_number"), .ladder_case(col("code_number_suffix"),
        c(omitted = L$number_suffix_omitted, unused = L$number_suffix_unused))),
    .ladder_case(col("code_number"), c(equivalent = L$number_as_lot)),
    sprintf("CASE WHEN %s IS NULL AND %s != '' THEN %g ELSE 0 END",
            col("cand_number_first"), col("id_lot"), L$lot_only),
    .ladder_case(col("code_unit"), c(type_differs = L$unit_type_differs,
      omitted = L$unit_omitted, as_level = L$unit_as_level)),
    .ladder_case(col("code_level"), c(type_differs = L$level_type_differs,
      omitted = L$level_omitted,
      # With no matching unit, a wrong level already sets UNIT_MISMATCH.
      conflict = sprintf("CASE WHEN %s IN ('exact', 'type_differs') THEN %g ELSE 0 END",
                         col("code_unit"), L$level_conflict),
      unused = sprintf("CASE WHEN %s IN ('exact', 'type_differs') THEN %g ELSE 0 END",
                       col("code_unit"), L$level_unused))),
    .ladder_case(col("code_building"), c(conflict = L$building_conflict,
      fuzzy = L$building_fuzzy, unused = L$building_unused)),
    sprintf("CASE WHEN %s THEN %g ELSE 0 END", col("lad_alias"), L$alias)
  )
  ceiling <- .ladder_case(col("match_level"), L$ceiling)
  raw <- sprintf("(%s - (%s))", ceiling, paste(deductions, collapse = " + "))
  weak_region <- sprintf("(%s NOT IN ('exact', 'fuzzy1') AND %s <> 'exact')",
                         col("code_locality"), col("code_postcode"))
  sprintf(paste0(
    "CAST(GREATEST(0, LEAST(%1$s, CASE WHEN %2$s THEN %3$g ELSE 100 END, ",
    "CASE WHEN %4$s = 'conflict' THEN %5$g ELSE 100 END)) AS INTEGER) AS confidence"),
    raw, weak_region, L$cap_weak_region, col("code_state"), L$cap_state_conflict)
}

# ---- Word-by-word street comparison -----------------------------------------
# Whole-name similarity calls "SKLN" and "SKYLINE" different streets, and so
# "54 FERN GLY PL" loses FERN GULLY PLACE. Comparing word by word, after
# expanding the street-type words people also use inside names (GLY, PKT,
# HRBR, BDGE) and the usual SAINT/ST and MOUNT/MT swaps, recognises these as
# the same name written differently. A word may also be a contraction of the
# other (CRSG, CTR) or one typing slip away from it, at a cost per word.

# AND is dropped, as & is, so AUTON & JOHNSON and AUTON AND JOHNSON compare equal.
.LADDER_WORD_CLASS <- c(STREET = "ST", SAINT = "ST", MOUNT = "MT", NORTH = "N",
  NTH = "N", SOUTH = "S", STH = "S", EAST = "E", WEST = "W")

.ladder_street_words <- function(x) {
  st <- .get_street_type_map()
  lapply(strsplit(.score_value(x), "[^A-Z0-9]+"), function(w) {
    w <- w[nzchar(w) & !grepl("^[0-9]+$", w) & w != "AND"]
    hit <- w %in% names(st)
    w[hit] <- unname(st[w[hit]])
    hit <- w %in% names(.LADDER_WORD_CLASS)
    w[hit] <- unname(.LADDER_WORD_CLASS[w[hit]])
    w
  })
}

# TRUE where words a and b (same length vectors) are one edit apart or one is
# a contraction of the other.
.ladder_word_close <- function(a, b) {
  vapply(seq_along(a), function(k) {
    x <- a[[k]]; y <- b[[k]]
    if (nchar(x) > nchar(y)) { t <- x; x <- y; y <- t }
    nx <- nchar(x); ny <- nchar(y)
    if (nx >= 4L && ny - nx <= 1L) {
      if (utils::adist(x, y)[1L] == 1L) return(TRUE)
      if (nx == ny) {
        d <- which(strsplit(x, "")[[1L]] != strsplit(y, "")[[1L]])
        if (length(d) == 2L && d[2L] == d[1L] + 1L &&
            substr(x, d[1L], d[1L]) == substr(y, d[2L], d[2L]) &&
            substr(x, d[2L], d[2L]) == substr(y, d[1L], d[1L])) return(TRUE)
      }
    }
    if (nx < 2L || substr(x, 1L, 1L) != substr(y, 1L, 1L)) return(FALSE)
    if (startsWith(y, x)) return(nx <= 0.6 * ny)
    nx <= 0.7 * ny && grepl(paste0("^", paste(strsplit(x, "")[[1L]], collapse = ".*")), y)
  }, logical(1L))
}

# Compare two word lists. NA when they are different names, else the cost:
# 1 when only the spelling of whole words differs, plus .LADDER$street_word
# per contracted or mistyped word (at most two) and per extra trailing word.
.ladder_words_cost <- function(iw, gw, allow_extra = FALSE) {
  extra <- length(iw) - length(gw)
  if (length(gw) == 0L || extra < 0L || extra > as.integer(allow_extra)) return(NA_real_)
  iw <- iw[seq_along(gw)]
  differ <- iw != gw
  if (!any(differ)) return(1 + extra * .LADDER$street_word)
  n_close <- sum(differ)
  if (n_close > 2L || !all(.ladder_word_close(iw[differ], gw[differ]))) return(NA_real_)
  1 + (n_close + extra) * .LADDER$street_word
}

# Per pair: lad_eq_cost, the cost of reading the input street as the
# candidate's (NA if it cannot be); lad_eq_full, TRUE when that needed the
# name, type and suffix read together (which catches a street type the parser
# left in the name, as in "CASTLES RD" + "SOUTH"); and lad_eq_notype, TRUE
# when the input's "type" is really the last word of the name and the real
# type was left out ("52 HOME HILL, AYR" read as HOME + HILL for HOME HILL
# ROAD; the parser may also have respelled that word, FOUR as FORD).
.ladder_street_equiv <- function(pairs) {
  n <- nrow(pairs)
  out <- rep(NA_real_, n)
  whole <- rep(FALSE, n)
  notype <- rep(FALSE, n)
  i_name <- .score_name_value(.pair_column(pairs, "in_street_name"))
  g_name <- .score_name_value(.pair_column(pairs, "street_name"))
  todo <- which(nzchar(i_name) & nzchar(g_name) & i_name != g_name)
  if (!length(todo)) return(list(lad_eq_cost = out, lad_eq_full = whole,
                                 lad_eq_notype = notype))
  i_name <- i_name[todo]
  g_name <- g_name[todo]
  i_type <- .score_value(.pair_column(pairs, "in_street_type"))[todo]
  g_type <- .score_value(.pair_column(pairs, "street_type"))[todo]
  i_suffix <- .score_value(.pair_column(pairs, "in_street_suffix"))[todo]
  g_suffix <- .score_value(.pair_column(pairs, "street_suffix"))[todo]
  # One input street meets the same candidate street at many numbers: compare
  # each distinct pair once (u), then spread the answers back (at).
  key <- paste(i_name, g_name, i_type, g_type, i_suffix, g_suffix, sep = "\r")
  u <- which(!duplicated(key))
  at <- match(key, key[u])
  costs <- function(a, b, ...) vapply(seq_along(a), function(k)
    .ladder_words_cost(a[[k]], b[[k]], ...), numeric(1L))
  gw <- .ladder_street_words(g_name[u])
  names_cost <- costs(.ladder_street_words(i_name[u]), gw)
  # Name, type and suffix read together, for pairs the names alone fail.
  retry <- which(is.na(names_cost))
  full_cost <- rep(NA_real_, length(u))
  if (length(retry)) {
    r <- u[retry]
    full_cost[retry] <- costs(
      .ladder_street_words(paste(i_name[r], i_type[r], i_suffix[r])),
      .ladder_street_words(paste(g_name[r], g_type[r], g_suffix[r])),
      allow_extra = TRUE)
  }
  # Name plus the input's type word against the candidate's name alone, when
  # the candidate has a type of its own that the input does not show.
  again <- retry[is.na(full_cost[retry]) & nzchar(i_type[u[retry]]) &
                   nzchar(g_type[u[retry]]) & i_type[u[retry]] != g_type[u[retry]]]
  notype_cost <- rep(NA_real_, length(u))
  if (length(again)) {
    a <- u[again]
    notype_cost[again] <- costs(.ladder_street_words(paste(i_name[a], i_type[a])),
                                gw[again])
  }
  names_cost <- names_cost[at]
  full_cost <- full_cost[at]
  notype_cost <- notype_cost[at]
  # The parser may have respelled the word as the nearest street type (FOUR
  # as FORD, PAULS as PALMS); compare the word as it was typed, too. This
  # reads each row's own text, so it runs per row.
  if (length(again) && "input_raw" %in% names(pairs)) {
    use <- which(at %in% again & is.na(notype_cost))
    typed <- .ladder_typed_word_after(pairs$input_raw[todo][use], i_name[use])
    keep <- !is.na(typed)
    use <- use[keep]
    if (length(use)) {
      notype_cost[use] <- costs(.ladder_street_words(paste(i_name[use], typed[keep])),
                                gw[at[use]])
    }
  }
  cost <- ifelse(is.na(names_cost), ifelse(is.na(full_cost), notype_cost, full_cost),
                 names_cost)
  out[todo] <- cost
  whole[todo] <- is.na(names_cost) & !is.na(full_cost)
  notype[todo] <- is.na(names_cost) & is.na(full_cost) & !is.na(notype_cost)
  list(lad_eq_cost = out, lad_eq_full = whole, lad_eq_notype = notype)
}

# The word typed straight after a street name's last word in the raw input
# (NA when it cannot be found). SAINT and MOUNT may have been typed ST and MT.
.ladder_typed_word_after <- function(raw, name) {
  raw <- toupper(raw)
  last <- sub("^.* ", "", name)
  last <- ifelse(last == "SAINT", "(?:SAINT|ST)", ifelse(last == "MOUNT", "(?:MOUNT|MT)",
                                                      gsub("([^A-Z0-9 ])", "\\\\\\1", last)))
  vapply(seq_along(raw), function(k) {
    if (is.na(raw[k]) || !nzchar(last[k])) return(NA_character_)
    m <- regmatches(raw[k], regexec(paste0("\\b", last[k], "\\s+([A-Z]+)\\b"), raw[k], perl = TRUE))[[1L]]
    if (length(m) == 2L) m[2L] else NA_character_
  }, character(1L))
}

# Ladder columns for pairs held in R (parsed in_* columns plus candidate
# columns), in row order. Adds them to `pairs` in place. With a connection,
# GNAF rows with a blank street_type are compared through their backfilled
# name/type split, as the scorer compares them.
.ladder_pairs <- function(pairs, con = NULL) {
  cols <- c("code_street_name", "code_locality", "code_postcode", "code_state",
            "code_street_type", "code_street_suffix", "code_number", "code_number_suffix",
            "code_unit", "code_level", "code_building", "match_level", "confidence")
  if (nrow(pairs) == 0L) {
    for (col in cols) set(pairs, j = col, value = if (col == "confidence") integer() else character())
    return(pairs)
  }
  effective <- pairs
  if (!is.null(con) && anyNA(pairs$street_type) &&
      DBI::dbExistsTable(con, "gnaf_street_type_index")) {
    effective <- copy(pairs)
    sti <- setDT(DBI::dbGetQuery(con,
      "SELECT street_name, effective_name, effective_type FROM gnaf_street_type_index"))
    effective[sti, on = "street_name",
      `:=`(street_name = fifelse(is.na(street_type), i.effective_name, street_name),
           street_type = fifelse(is.na(street_type), i.effective_type, street_type))]
  }
  out <- .query_pairs(effective, paste(cols, collapse = ", "), stages = c(
    paste(.ladder_codes_sql("p"), collapse = ", "),
    .ladder_level_sql("p"),
    .ladder_confidence_sql("p")), extra = .ladder_street_equiv(effective))
  for (col in cols) set(pairs, j = col, value = out[[col]])
  pairs
}

# NSW Point-style summary of the codes, e.g. "NR:Y;SN:1;LN:F;PC:N".
.LADDER_CODE_LETTERS <- c(exact = "Y", fuzzy1 = "1", fuzzy = "F", range = "R",
  partial = "P", omitted = "O", unused = "U", type_differs = "T", conflict = "N",
  missing = "M", absent = "-", equivalent = "E", as_level = "L")
.LADDER_CODE_FIELDS <- c(code_number = "NR", code_number_suffix = "NS", code_unit = "UN",
  code_level = "LV", code_street_name = "SN", code_street_type = "ST",
  code_street_suffix = "SS", code_locality = "LN", code_state = "SA",
  code_postcode = "PC", code_building = "BN")

.ladder_code_string <- function(dt) {
  parts <- lapply(names(.LADDER_CODE_FIELDS), function(f) {
    v <- .LADDER_CODE_LETTERS[dt[[f]]]
    v[is.na(v)] <- "?"
    paste0(.LADDER_CODE_FIELDS[[f]], ":", v)
  })
  out <- do.call(paste, c(parts, sep = ";"))
  out[is.na(dt$code_number)] <- NA_character_
  out
}

# Re-rank matched rows by the ladder and assign status and action.
# `out` is the merged result (parsed columns plus candidate columns, one or
# more rows per input). Returns it with at most max_results matched rows per
# input; inputs whose candidates all fall under min_score come back as one
# unmatched row flagged below_min_score.
.ladder_rerank <- function(out, max_results, min_score, con = NULL,
                           keep = c("input_id", "input_raw", "input_standardised")) {
  m <- out[matched == TRUE]
  if (nrow(m) == 0L) {
    # The same columns whether or not anything matched.
    for (col in c(names(.LADDER_CODE_FIELDS), "match_level", "status", "action",
                  "match_codes", "action_reason"))
      if (!col %in% names(out)) set(out, j = col, value = NA_character_)
    if (!"confidence" %in% names(out)) set(out, j = "confidence", value = NA_integer_)
    return(out)
  }
  .ladder_pairs(m, con)
  # Answers that were never in doubt: a supplied PID, or an input that is the
  # address's own label (not parsed, so its components are the address's).
  given <- m$match_basis %in% "address_detail_pid"
  if (any(given)) {
    set(m, which(given), "confidence", 100L)
  }
  m[, .level_rank := match(match_level, .LADDER_LEVELS)]
  m[, .basis_rank := fifelse(match_basis %in% c("address_detail_pid", "exact_components",
                                                 "deterministic"), 0L, 1L)]
  had_distance <- "number_distance" %in% names(m)
  if (!had_distance) m[, number_distance := NA_integer_]
  m[is.na(number_distance) & !is.na(number_first) & !is.na(in_number_first),
    number_distance := as.integer(abs(number_first - in_number_first))]
  setorder(m, input_id, -confidence, .basis_rank, .level_rank, -total_score,
           number_distance, address_detail_pid, na.last = TRUE)
  # Aliases of one principal are one address, not competitors: status compares
  # distinct addresses, though every row is still returned.
  m[, .address_key := fifelse(!is.na(alias_type) & alias_type != "street_only" &
                                !is.na(principal_pid) & nzchar(principal_pid),
                              principal_pid, address_detail_pid)]
  # Another record of the top address (its label, or its numbers on the same
  # street written another way, at the same place) is not a competitor. The
  # same label or street address somewhere else is: G-NAF holds such pairs
  # (52 HINRICHSON ROAD, CLIFTON twice, 2 km apart; ST ANDREWS and SAINT
  # ANDREWS STREET, JIMBOOMBA, 300 m apart), and the input cannot tell which.
  d <- unique(m, by = c("input_id", ".address_key"))
  twins <- .ladder_twins(d)
  d[, .twin := twins$twin]
  d <- d[!twins$same]
  d[, .runner_up := shift(confidence, type = "lead"), by = input_id]
  d[, .runner_level := shift(match_level, type = "lead"), by = input_id]
  d[, .runner_basis := shift(.basis_rank, type = "lead"), by = input_id]
  d[, .runner_twin := shift(.twin, type = "lead", fill = FALSE), by = input_id]
  top <- d[!duplicated(input_id)]
  # An identity match (the address itself, or its deterministic key) is not put
  # in doubt by a runner-up that is only a fuzzy candidate, unless that is the
  # same address recorded somewhere else.
  top[, status := fifelse(is.na(.runner_up) |
                            (.basis_rank == 0L & .runner_basis == 1L & !.runner_twin),
                          "matched",
    fifelse(.runner_up == confidence & .runner_level == match_level, "tied",
      fifelse(confidence - .runner_up < .LADDER$ambiguous_gap, "ambiguous", "matched")))]
  m[top, status := i.status, on = "input_id"]
  m <- m[confidence >= min_score]
  m[, match_rank := seq_len(.N), by = input_id]
  m <- m[match_rank <= max_results]
  if (!had_distance) m[, number_distance := NULL]
  lot_only <- is.na(m$number_first) & !is.na(m$lot_number)
  m[, action := fifelse(status == "matched" &
                          ((.basis_rank == 0L & !lot_only) | confidence >= .LADDER$accept),
    "accept", fifelse(status == "matched" & confidence >= .LADDER$accept_with_changes,
      "accept_with_changes", "review"))]
  # Check the answer against the text as written (R/match_safety.R).
  m <- .apply_accept_safety(m, con)
  m[, match_codes := .ladder_code_string(m)]
  m[, c(".level_rank", ".basis_rank", ".address_key") := NULL]

  # Inputs that lost every candidate to min_score keep one unmatched row.
  lost <- setdiff(out[matched == TRUE, unique(input_id)], m$input_id)
  unmatched <- out[matched == FALSE | input_id %in% lost]
  unmatched <- unmatched[!duplicated(input_id)]
  if (length(lost)) {
    cand_cols <- setdiff(names(out), c(keep, "matched"))
    lost_rows <- which(unmatched$input_id %in% lost)
    for (col in cand_cols) set(unmatched, lost_rows, col, unmatched[[col]][NA_integer_][1L])
    set(unmatched, lost_rows, "matched", FALSE)
    set(unmatched, lost_rows, ".ladder_below", TRUE)
  }
  res <- rbindlist(list(m, unmatched), use.names = TRUE, fill = TRUE)
  setorder(res, input_id, match_rank, na.last = TRUE)
  res
}
