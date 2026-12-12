# Exact identity is deliberately independent of score weights and rounding.
# Field rules for .address_identity_sql().
.identity_fields <- function() {
  list(
    street_name = list(candidate = "street_name", required = TRUE),
    locality = list(candidate = "locality_name", required = TRUE),
    state = list(candidate = "state", supplied = TRUE),
    street_type = list(candidate = "street_type", supplied = TRUE, derived = c("mt_in_street_type", "mt_street_type")),
    street_suffix = list(candidate = "street_suffix", derived = c("mt_in_street_suffix", "mt_street_suffix")),
    flat_number = list(candidate = "flat_number", derived = c("id_in_flat", "id_flat")),
    level_number = list(candidate = "level_number", derived = c("id_in_level", "id_level")),
    flat_type = list(candidate = "flat_type", derived = c("mt_in_flat_type", "mt_flat_type")),
    level_type = list(candidate = "level_type", derived = c("mt_in_level_type", "mt_level_type")),
    lot_number = list(candidate = "lot_number", supplied = TRUE, derived = c("id_in_lot", "id_lot")),
    building_name = list(candidate = "building_name", supplied = TRUE)
  )
}

.address_identity_sql <- function(i = "i", g = "g") {
  fields <- .identity_fields()
  comparisons <- vapply(names(fields), function(name) {
    rule <- fields[[name]]
    # Identifiers and types are already normalised by .pair_columns_sql().
    if (!is.null(rule$derived)) {
      left <- paste0(i, ".", rule$derived[[1L]])
      right <- paste0(g, ".", rule$derived[[2L]])
    } else {
      left <- .score_name_value_sql(paste0(i, ".in_", name))
      right <- .score_name_value_sql(paste0(g, ".", rule$candidate))
    }
    equal <- sprintf("%s = %s", left, right)
    if (isTRUE(rule$required)) equal <- sprintf("%s != '' AND (%s)", left, equal)
    if (isTRUE(rule$supplied)) equal <- sprintf("%s = '' OR (%s)", left, equal)
    paste0("(", equal, ")")
  }, character(1L))
  # Reads the derived pair columns; see .pair_columns_sql().
  first <- paste0(g, ".cand_number_first")
  suffix <- paste0(g, ".cand_number_suffix")
  number <- sprintf(paste0("%1$s.in_number_first IS NOT NULL AND ",
    "COALESCE(%1$s.in_number_last, %1$s.in_number_first) >= %1$s.in_number_first AND ",
    "%1$s.in_number_first = %2$s AND ",
    "COALESCE(%1$s.in_number_last, %1$s.in_number_first) = COALESCE(%3$s.number_last, %2$s) AND ",
    "%4$s = %5$s"), i, first, g, .score_value_sql(paste0(i, ".in_number_suffix")), suffix)
  paste(c(paste0("COALESCE((", number, "), FALSE)"), comparisons), collapse = " AND ")
}

.address_identity <- function(pairs) {
  if (nrow(pairs) == 0L) return(logical())
  .query_pairs(pairs, sprintf("COALESCE((%s), FALSE) AS exact",
                              .address_identity_sql("p", "p")))$exact
}

.set_exact_match_basis <- function(pairs, con) {
  effective <- data.table::copy(pairs)
  if (anyNA(effective$street_type) && DBI::dbExistsTable(con, "gnaf_street_type_index")) {
    sti <- data.table::as.data.table(DBI::dbGetQuery(con,
      "SELECT street_name, effective_name, effective_type FROM gnaf_street_type_index"))
    effective[sti, on = "street_name",
      `:=`(street_name = fifelse(is.na(street_type), i.effective_name, street_name),
           street_type = fifelse(is.na(street_type), i.effective_type, street_type))]
  }
  exact <- .address_identity(effective) & !is.na(pairs$in_postcode) &
    !is.na(pairs$postcode) & pairs$in_postcode == pairs$postcode
  pairs[, match_basis := fifelse(exact, "exact_components", "weighted")]
  pairs
}

# Ties in score fall to the address whose house number is closest to the one
# requested, then to the PID: when a number is missing from GNAF, the nearest
# real house on the street is the best available location, where the lowest PID
# is arbitrary. Rows from the SQL paths carry `number_distance`; exact-label and
# cache rows carry the parsed number instead, and lack it when neither exists.
# gnaf_match() drops the column once the final order is fixed.
.order_address_matches <- function(matches) {
  if (!"number_distance" %in% names(matches))
    matches[, number_distance := NA_integer_]
  if (all(c("in_number_first", "number_first") %in% names(matches)))
    matches[is.na(number_distance),
            number_distance := as.integer(abs(number_first - in_number_first))]
  matches[, .identity_rank := match(match_basis,
    c("exact_components", "deterministic", "postcode_only", "weighted"))]
  setorder(matches, input_id, .identity_rank, -total_score, number_distance,
           address_detail_pid, na.last = TRUE)
  matches[, .identity_rank := NULL]
  matches
}

# Search every exact locality postcode before applying score/top-N filters.
# Otherwise a hidden second address could make a correction appear unique.
.match_postcode_identity_duckdb <- function(con, inputs, max_results, min_score,
                                            weights, include_custom, verbose,
                                            alias_types = NULL) {
  inputs <- inputs[!is.na(in_postcode) & !is.na(in_number_first) &
                     !is.na(in_street_name) & nzchar(in_street_name) &
                     !is.na(in_locality) & nzchar(in_locality)]
  if (!nrow(inputs)) return(.empty_path_result())
  duckdb::duckdb_register(con, "__gnafr_identity_inputs__", inputs, overwrite = TRUE)
  on.exit(duckdb::duckdb_unregister(con, "__gnafr_identity_inputs__"), add = TRUE)
  mapping <- data.table::as.data.table(DBI::dbGetQuery(con, "
    SELECT DISTINCT i.input_id, l.postcode AS alt_postcode
    FROM __gnafr_identity_inputs__ i JOIN gnaf_locality_index l
      ON l.locality_name = i.in_locality
     AND (i.in_state IS NULL OR l.state = i.in_state)"))
  if (!nrow(mapping)) return(.empty_path_result())
  expanded <- inputs[mapping, on = "input_id", nomatch = 0L, allow.cartesian = TRUE]
  # A locality confined to the supplied postcode was already searched. When
  # an alternative exists, retain the supplied postcode too for uniqueness.
  search_ids <- expanded[alt_postcode != in_postcode, input_id]
  expanded <- expanded[input_id %in% search_ids]
  if (!nrow(expanded)) return(.empty_path_result())
  duckdb::duckdb_register(con, "__gnafr_identity_expanded__", expanded, overwrite = TRUE)
  on.exit(duckdb::duckdb_unregister(con, "__gnafr_identity_expanded__"), add = TRUE)
  alias_sql <- .alias_type_sql(alias_types)
  pre_filter <- paste(.number_prefilter_sql(),
    if (!is.null(alias_sql)) paste("AND", alias_sql) else "")
  tables <- c("gnaf_addresses", if (include_custom && .table_has_rows(con, "custom_addresses")) "custom_addresses")
  paths <- lapply(tables, function(table) .run_duckdb_score_query(
    con, "__gnafr_identity_expanded__", table,
    # Identity requires equal street names, so join on them rather than score
    # every street of every alternative postcode. Stored names are already
    # upper case and trimmed, as is parsed input: compare them raw, as a
    # normalising expression here would be evaluated for every address row.
    paste("g.postcode = i.alt_postcode AND g.locality_name = i.in_locality",
          "AND {eff_street_name} = i.in_street_name",
          "AND (i.in_state IS NULL OR g.state = i.in_state)"),
    pre_filter, weights, .Machine$integer.max, 0L, verbose,
    label = paste(table, "(exact identity across postcodes)"), identity_only = TRUE))
  rows <- rbindlist(lapply(paths, `[[`, "matches"), fill = TRUE)
  if (!nrow(rows)) return(.empty_path_result())
  # Principal aliases share an address; primary_pid is intentionally NOT used:
  # a secondary dwelling or unit remains a distinct address.
  rows[, .address_key := fifelse(!is.na(alias_type) & !is.na(principal_pid) & nzchar(principal_pid),
                               principal_pid, address_detail_pid)]
  rows[, .identity_count := uniqueN(.address_key), by = input_id]
  rows[match_basis != "exact_components" & .identity_count == 1L,
       match_basis := "postcode_only"]
  rows[, c(".address_key", ".identity_count") := NULL]
  diagnostics <- rows[, .(candidate_count = .N,
    retained_count = sum(total_score >= min_score), best_score = max(total_score)), by = input_id]
  rows <- rows[total_score >= min_score]
  .order_address_matches(rows)
  rows <- unique(rows, by = c("input_id", "address_detail_pid"))
  rows <- rows[rows[, .I[seq_len(min(.N, max_results))], by = input_id]$V1]
  rows[, match_rank := seq_len(.N), by = input_id]
  list(matches = rows, diagnostics = diagnostics)
}
