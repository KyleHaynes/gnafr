#' Check a database's fast lookups for wrong answers
#'
#' \code{gnaf_match()} answers many addresses straight away from two lookup
#' tables: the exact-label index (\code{\link{gnaf_rebuild_exact_index}}) and
#' the one-slip keys (\code{\link{gnaf_rebuild_det_keys}}). An answer from
#' them is accepted without a check, so a wrong one would be a silent false
#' positive. This function checks that this database's tables cannot give one,
#' and that the matcher as a whole does not accept addresses that do not exist.
#'
#' It runs three groups of checks:
#' \describe{
#'   \item{Tables (every row)}{Each table is current for the addresses held
#'     now; every exact-index key names one current address; no address's own
#'     label leads to another address; every one-slip key that names a single
#'     address still names that address alone when counted again from the data
#'     as it is now (a stale count could answer with the wrong address); every
#'     street with no type is split into name and type the way input is read now.}
#'   \item{Look-alike addresses}{Addresses recorded twice in different places,
#'     or whose label is also another address's alternative name. Matches to
#'     them are sent to review, because the input cannot say which is meant.}
#'   \item{Matching (a sample of \code{n} addresses)}{Each sampled address is
#'     written out as its label, without its postcode and without its street
#'     type; each must come back as itself or not be accepted. Then made-up
#'     addresses are written from the same sample: a house number, a letter
#'     after the number, a unit or a lot that does not exist, or the number on
#'     another street in the suburb that does not have it. None of these may be
#'     accepted.}
#' }
#'
#' The checks only read the database.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param n Number of addresses to sample for the matching checks; \code{0}
#'   checks the tables only.
#' @param seed Seed for the sample, so a run can be repeated.
#' @param verbose Show progress.
#' @return A \code{gnaf_lookup_check} object, printed as a summary. Its
#'   \code{summary} element has one row per check (\code{result} is
#'   \code{"pass"}, \code{"fail"}, \code{"note"} or \code{"skipped"}), and
#'   \code{problems} holds example rows for each check that found any.
#'   \code{ok} is \code{TRUE} when nothing failed.
#' @seealso \code{\link{gnaf_match}}, whose \code{action_reason} column says
#'   why a match was not accepted.
#' @examples
#' \dontrun{
#' con <- gnaf_connect("gnaf.duckdb", read_only = TRUE)
#' chk <- gnaf_check_lookups(con)
#' chk
#' chk$problems$made_up
#' }
#' @export
gnaf_check_lookups <- function(con, n = 2000L, seed = 1L, verbose = TRUE) {
  if (!DBI::dbExistsTable(con, "gnaf_addresses"))
    stop("No gnaf_addresses table: connect to a gnafr database.", call. = FALSE)
  n <- as.integer(n)
  rows <- list()
  problems <- list()
  say <- function(text) if (isTRUE(verbose)) cli::cli_alert_info(text)
  add <- function(id, check, result, tested, found, note, examples = NULL) {
    rows[[length(rows) + 1L]] <<- data.table(id = id, check = check, result = result,
      tested = as.numeric(tested), problems = as.numeric(found), note = note)
    if (!is.null(examples) && nrow(examples)) problems[[id]] <<- examples
  }
  count <- function(sql) as.numeric(DBI::dbGetQuery(con, sql)[[1L]])

  # ---- The exact-label index --------------------------------------------
  say("Checking the exact-label index.")
  if (!DBI::dbExistsTable(con, "gnaf_exact_index")) {
    add("exact_current", "Exact-label index is current", "skipped", 0, 0,
        "There is no exact-label index, so nothing is answered from it.")
  } else {
    current <- !is.null(.exact_index_state(con))
    keys <- count("SELECT count(*) FROM gnaf_exact_index")
    add("exact_current", "Exact-label index is current", if (current) "pass" else "fail",
        keys, if (current) 0 else keys,
        if (current) "Built for the addresses held now." else
          "Built for other addresses, so gnaf_match() does not use it. Run gnaf_rebuild_exact_index(con).")
    shared <- setDT(DBI::dbGetQuery(con, "
      SELECT lookup_key, count(DISTINCT address_detail_pid) AS addresses
      FROM gnaf_exact_index GROUP BY 1 HAVING count(DISTINCT address_detail_pid) > 1 LIMIT 1000"))
    add("exact_one_address", "Each exact key names one address", if (nrow(shared)) "fail" else "pass",
        keys, nrow(shared), "A key shared by two addresses would answer with one of them.", shared)
    unknown <- setDT(DBI::dbGetQuery(con, "
      SELECT x.lookup_key, x.address_detail_pid FROM gnaf_exact_index x
      WHERE NOT EXISTS (SELECT 1 FROM gnaf_addresses g
                        WHERE g.address_detail_pid = x.address_detail_pid AND g.alias_type IS NULL)
      LIMIT 1000"))
    add("exact_known_address", "Exact keys name addresses that exist", if (nrow(unknown)) "fail" else "pass",
        keys, nrow(unknown), "A key for an address that is gone or no longer principal.", unknown)
    other <- setDT(DBI::dbGetQuery(con, sprintf("
      SELECT p.address_detail_pid, p.address_label, x.address_detail_pid AS answered_with
      FROM gnaf_addresses p JOIN gnaf_exact_index x ON x.lookup_key = %s
      WHERE p.alias_type IS NULL AND x.address_detail_pid <> p.address_detail_pid LIMIT 1000",
      .exact_key_sql("p.address_label"))))
    principals <- count("SELECT count(*) FROM gnaf_addresses WHERE alias_type IS NULL")
    add("exact_own_label", "Every address's own label leads to itself", if (nrow(other)) "fail" else "pass",
        principals, nrow(other), "An address whose label is answered with a different address.", other)
    stale <- setDT(DBI::dbGetQuery(con, sprintf("
      SELECT x.lookup_key, g.address_detail_pid, g.address_label
      FROM gnaf_exact_index x JOIN gnaf_addresses g ON g.address_detail_pid = x.address_detail_pid
      WHERE x.kind = 0 AND %s <> x.lookup_key LIMIT 1000", .exact_key_sql("g.address_label"))))
    add("exact_labels_unchanged", "Labels have not changed since the index was built",
        if (nrow(stale)) "fail" else "pass", count("SELECT count(*) FROM gnaf_exact_index WHERE kind = 0"),
        nrow(stale), "A label edited after the build. Run gnaf_rebuild_exact_index(con).", stale)
  }

  # ---- The one-slip keys --------------------------------------------------
  say("Checking the one-slip keys against the addresses held now.")
  if (!DBI::dbExistsTable(con, "gnaf_det_keys")) {
    add("det_current", "One-slip keys are current", "skipped", 0, 0,
        "There are no one-slip keys, so nothing is answered from them.")
  } else {
    current <- .det_keys_usable(con)
    keys <- count("SELECT count(*) FROM gnaf_det_keys")
    add("det_current", "One-slip keys are current", if (current) "pass" else "fail",
        keys, if (current) 0 else keys,
        if (current) "Built for the addresses held now, by this DuckDB version." else
          "Built for other addresses or another DuckDB version, so gnaf_match() does not use them. Run gnaf_rebuild_det_keys(con).")
    if (current) {
      recount <- .check_det_recount(con)
      bad <- recount$wrong
      add("det_unique_now", "Keys naming one address still name it alone",
          if (nrow(bad)) "fail" else "pass", recount$tested, nrow(bad),
          "Counted again from the addresses as they are now. A key that now fits more than one address, or another one, would answer wrongly.",
          bad)
    }
  }

  # ---- The street-type index ----------------------------------------------
  say("Checking the street-type index.")
  if (!DBI::dbExistsTable(con, "gnaf_street_type_index")) {
    add("sti_current", "Street-type index is current", "skipped", 0, 0,
        "There is no street-type index, so streets with no type are compared as written.")
  } else {
    stored <- setDT(DBI::dbGetQuery(con,
      "SELECT street_name, effective_name, effective_type FROM gnaf_street_type_index"))
    now <- .backfill_street_type_rows(stored$street_name)
    stale <- stored[!(.check_same(effective_name, now$effective_name) &
                      .check_same(effective_type, now$effective_type))]
    stale[now, on = "street_name", `:=`(now_name = i.effective_name, now_type = i.effective_type)]
    add("sti_current", "Street-type index is current", if (nrow(stale)) "fail" else "pass",
        nrow(stored), nrow(stale),
        paste0("Streets with no type in G-NAF, split into name and type the way input is read now.",
               if (nrow(stale)) " Run gnaf_rebuild_street_type_index(con)." else ""),
        stale[seq_len(min(.N, 1000L))])
  }

  # ---- Look-alike addresses ---------------------------------------------
  say("Finding addresses recorded twice in different places.")
  twins <- tryCatch(setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT address_detail_pid, twin_pid, distance_m, twin_kind FROM (%s)", .twins_sql()))),
    error = function(e) NULL)
  if (is.null(twins)) {
    add("twins", "Addresses recorded twice in different places", "skipped", 0, 0,
        "Could not be worked out for this database.")
  } else {
    pids <- uniqueN(twins$address_detail_pid)
    table_ok <- .twins_usable(con)
    add("twins", "Addresses recorded twice in different places", "note",
        count("SELECT count(*) FROM gnaf_addresses WHERE alias_type IS NULL"), pids,
        sprintf(paste0("%s address(es) share their written form with another address over %g m away ",
                       "(%s by another record of the address, %s through an alternative name). ",
                       "Matches to them are sent to review.%s"),
                format(pids, big.mark = ","), .LADDER$same_place_m,
                format(uniqueN(twins[twin_kind == "record", address_detail_pid]), big.mark = ","),
                format(uniqueN(twins[twin_kind == "alias", address_detail_pid]), big.mark = ","),
                if (table_ok) "" else " Their table is missing or out of date, which makes matching slower; gnaf_rebuild_det_keys(con) builds it."),
        twins[order(-distance_m)][seq_len(min(.N, 1000L))])
  }

  # ---- Matching a sample ----------------------------------------------------
  samples <- NULL
  if (n > 0L) {
    say(sprintf("Matching %s sampled addresses, as written and made up.", format(n, big.mark = ",")))
    cases <- .check_cases(con, n, seed)
    if (is.null(cases) || !nrow(cases)) {
      add("round_trip", "Real addresses come back as themselves", "skipped", 0, 0, "No addresses to sample.")
    } else {
      res <- gnaf_match(cases$input, con, cache = FALSE, verbose = FALSE)
      top <- res[match_rank %in% 1L | !matched][!duplicated(input_id)]
      setorder(top, input_id)
      keep <- intersect(c("matched", "address_detail_pid", "principal_pid", "address_label",
                          "match_basis", "action", "action_reason", "confidence",
                          "number_first", "flat_number", "level_number", "longitude", "latitude"),
                        names(top))
      got <- top[, keep, with = FALSE]
      setnames(got, paste0("got_", names(got)))
      got[, input_id := top$input_id]
      cases[, input_id := .I]
      samples <- got[cases, on = "input_id"]
      samples[, same := got_matched %in% TRUE & (got_address_detail_pid == base_pid |
        got_principal_pid %in% base_pid |
        (.ladder_metres(base_lon, base_lat, got_longitude, got_latitude) <= .LADDER$same_place_m &
           got_number_first %in% base_number_first &
           .check_same(got_flat_number, base_flat_number) &
           .check_same(got_level_number, base_level_number)))]
      samples[, accepted := got_action %in% "accept"]
      shown <- c("case", "input", "base_label", "got_address_label", "got_match_basis",
                 "got_action", "got_confidence", "got_action_reason")
      pos <- samples[startsWith(case, "real")]
      wrong <- pos[accepted & !same]
      add("round_trip", "Real addresses come back as themselves",
          if (nrow(wrong)) "fail" else "pass", nrow(pos), nrow(wrong),
          sprintf("Written as the label, without the postcode and without the street type. %s%% accepted unseen.",
                  format(round(100 * mean(pos$accepted & pos$same), 1), nsmall = 1)),
          wrong[, intersect(shown, names(wrong)), with = FALSE])
      neg <- samples[startsWith(case, "made_up")]
      wrong <- neg[accepted == TRUE]
      fast <- neg[got_match_basis %in% c("exact_components", "deterministic")]
      add("made_up", "Made-up addresses are never accepted",
          if (nrow(wrong)) "fail" else "pass", nrow(neg), nrow(wrong),
          sprintf(paste0("A house number, letter, unit or lot that does not exist, or the number on a street ",
                         "without it. %s answered by a fast lookup, none of them accepted unseen when this passes."),
                  format(nrow(fast), big.mark = ",")),
          wrong[, intersect(shown, names(wrong)), with = FALSE])
    }
  }

  summary <- rbindlist(rows)
  structure(list(summary = summary, problems = problems, samples = samples,
                 ok = !any(summary$result == "fail")),
            class = "gnaf_lookup_check")
}

#' @export
print.gnaf_lookup_check <- function(x, ...) {
  cli::cli_h2("Fast lookup checks")
  for (i in seq_len(nrow(x$summary))) {
    r <- x$summary[i]
    head <- sprintf("%s: %s of %s", r$check, format(r$problems, big.mark = ","),
                    format(r$tested, big.mark = ","))
    switch(r$result,
      pass = cli::cli_alert_success(paste0(r$check, " (", format(r$tested, big.mark = ","), " checked)")),
      fail = cli::cli_alert_danger(head),
      note = cli::cli_alert_info(r$check),
      cli::cli_alert(paste0(r$check, " (skipped)")))
    if (r$result != "pass") cli::cli_text("{.emph {r$note}}")
  }
  bad <- names(x$problems)
  if (length(bad))
    cli::cli_text("Examples: {.code $problems${bad[1]}}",
                  if (length(bad) > 1L) " (also {.code {bad[-1]}})" else "")
  if (isTRUE(x$ok)) cli::cli_alert_success("Nothing found that would be accepted wrongly.") else
    cli::cli_alert_danger("Some checks failed; see above.")
  invisible(x)
}

.check_same <- function(a, b) (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b)

# Every one-slip key that names one address, counted again from the rows held
# now. Returns list(tested, wrong): keys that now name no, several or another
# address.
.check_det_recount <- function(con) {
  has_sti <- DBI::dbExistsTable(con, "gnaf_street_type_index")
  sti_join <- if (has_sti)
    "LEFT JOIN gnaf_street_type_index sti ON a.street_type IS NULL AND sti.street_name = a.street_name" else ""
  eff_name <- if (has_sti) "COALESCE(sti.effective_name, a.street_name)" else "a.street_name"
  eff_type <- if (has_sti) "COALESCE(sti.effective_type, a.street_type)" else "a.street_type"
  fields <- .det_candidate_fields("g")
  src <- sprintf("
    SELECT CASE WHEN g.alias_type IS NOT NULL AND NULLIF(TRIM(g.principal_pid), '') IS NOT NULL
                THEN g.principal_pid ELSE g.address_detail_pid END AS principal,
           %s
    FROM (
      SELECT a.address_detail_pid, a.alias_type, a.principal_pid, a.address_label,
             a.number_first, a.number_last, a.lot_number, a.flat_number, a.level_number,
             %s AS street_name, %s AS street_type, a.street_suffix,
             a.locality_name, a.postcode
      FROM gnaf_addresses a %s
      WHERE COALESCE(a.alias_type, '') <> 'street_only'
        AND a.street_name IS NOT NULL
        AND (a.number_first IS NOT NULL OR a.lot_number IS NOT NULL)
    ) g",
    paste(sprintf("%s AS f_%s", unlist(fields), names(fields)), collapse = ",\n           "),
    eff_name, eff_type, sti_join)
  s_fields <- stats::setNames(paste0("s.f_", names(fields)), names(fields))
  scoped <- if ("state_scope" %in% DBI::dbListFields(con, "gnaf_det_keys")) " AND state_scope IS NULL" else ""
  tested <- 0
  wrong <- list()
  for (kind in .DET_KINDS) {
    from <- sprintf("
      WITH s AS (%s),
      now AS (SELECT hash(%s) AS key, count(DISTINCT principal) AS n, min(principal) AS p
              FROM s GROUP BY 1),
      d AS (SELECT key, principal_pid FROM gnaf_det_keys WHERE kind = %d AND n_principal = 1%s),
      j AS (SELECT d.key, d.principal_pid, now.n AS addresses_now, now.p AS address_now,
                   now.key IS NULL OR now.n <> 1 OR now.p <> d.principal_pid AS bad
            FROM d LEFT JOIN now ON now.key = d.key)",
      src, .det_key_string_sql(s_fields, kind), kind, scoped)
    tally <- DBI::dbGetQuery(con, paste(from, "SELECT count(*) AS tested, count(*) FILTER (WHERE bad) AS bad FROM j"))
    tested <- tested + as.numeric(tally$tested)
    if (tally$bad > 0) wrong[[length(wrong) + 1L]] <- setDT(DBI::dbGetQuery(con, paste(from, sprintf(
      "SELECT %d AS kind, key AS det_key, principal_pid, addresses_now, address_now FROM j WHERE bad LIMIT 1000", kind))))
  }
  wrong <- if (length(wrong)) rbindlist(wrong) else
    data.table(kind = integer(), det_key = numeric(), principal_pid = character(),
               addresses_now = integer(), address_now = character())
  list(tested = tested, wrong = wrong)
}

# Inputs for the matching checks: sampled principal addresses written three
# ways (real_*), and addresses made up from them that do not exist (made_up_*).
.check_cases <- function(con, n, seed) {
  f <- .det_candidate_fields("a")
  s <- setDT(DBI::dbGetQuery(con, sprintf("
    SELECT a.address_detail_pid AS base_pid, a.address_label AS base_label, a.flat_type,
           a.flat_number AS base_flat_number, a.level_number AS base_level_number,
           a.number_first AS base_number_first, a.number_last, a.lot_number,
           a.street_name, a.street_type, a.street_suffix, a.locality_name, a.state, a.postcode,
           %s AS nsuf, a.longitude AS base_lon, a.latitude AS base_lat
    FROM gnaf_addresses a
    WHERE a.alias_type IS NULL AND a.street_name IS NOT NULL AND a.address_label IS NOT NULL
      AND (a.number_first IS NOT NULL OR a.lot_number IS NOT NULL)
    ORDER BY hash(a.address_detail_pid || '%d') LIMIT %d", f$nsuf, as.integer(seed), n)))
  if (!nrow(s)) return(NULL)
  duckdb::duckdb_register(con, "__gnafr_chk_streets__",
                          unique(s[, .(street_name, locality_name)]), overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_chk_streets__"), silent = TRUE), add = TRUE)
  # Everything on the sampled streets, aliases included, so that a made-up
  # address is one no record has.
  site <- setDT(DBI::dbGetQuery(con, sprintf("
    SELECT a.street_name, a.locality_name, a.number_first, a.number_last, %s AS nsuf,
           %s AS flat, %s AS lot
    FROM gnaf_addresses a JOIN __gnafr_chk_streets__ t USING (street_name, locality_name)
    WHERE COALESCE(a.alias_type, '') <> 'street_only'", f$nsuf, f$flat,
    .score_identifier_value_sql("a.lot_number"))))
  streets <- setDT(DBI::dbGetQuery(con, "
    SELECT DISTINCT a.locality_name, a.street_name AS other_street, a.street_type AS other_type
    FROM gnaf_addresses a
    WHERE a.locality_name IN (SELECT locality_name FROM __gnafr_chk_streets__)
      AND a.alias_type IS NULL AND a.street_name IS NOT NULL
    ORDER BY 1, 2, 3"))

  s[, `:=`(row = .I, number_first = base_number_first)]
  write <- function(d, flat = d$base_flat_number, num = d$base_number_first, suf = d$nsuf,
                    last = d$number_last, lot = d$lot_number, street = d$street_name,
                    type = d$street_type, pc = d$postcode) {
    unit <- ifelse(!is.na(flat) & nzchar(flat),
                   paste(ifelse(is.na(d$flat_type), "UNIT", d$flat_type), flat), NA_character_)
    level <- ifelse(!is.na(d$base_level_number), paste("LEVEL", d$base_level_number), NA_character_)
    number <- ifelse(!is.na(num), paste0(num, ifelse(is.na(suf), "", suf),
                                         ifelse(is.na(last), "", paste0("-", last))),
                     ifelse(!is.na(lot), paste("LOT", lot), NA_character_))
    parts <- list(unit, level, number, street, type, d$street_suffix)
    line <- do.call(paste, c(lapply(parts, function(p) ifelse(is.na(p), "", p)), sep = " "))
    line <- gsub("\\s+", " ", trimws(line))
    paste0(line, ", ", d$locality_name, " ", d$state, ifelse(is.na(pc), "", paste0(" ", pc)))
  }
  out <- list(
    s[, .(row, case = "real_label", input = base_label)],
    s[, .(row, case = "real_no_postcode", input = write(.SD, pc = NA))],
    s[!is.na(street_type), .(row, case = "real_no_street_type", input = write(.SD, type = NA))])

  numbered <- s[!is.na(base_number_first)]
  if (nrow(numbered)) {
    # A house number nothing on the street has, nor any range covers.
    try_n <- numbered[, .(cand = base_number_first + c(2L, 4L, 6L, 8L, 10L)),
                      by = .(row, street_name, locality_name)]
    have <- unique(site[!is.na(number_first), paste(street_name, locality_name, number_first)])
    try_n[, taken := paste(street_name, locality_name, cand) %in% have]
    ranges <- site[!is.na(number_first) & !is.na(number_last)]
    if (nrow(ranges)) {
      covered <- ranges[try_n, on = .(street_name, locality_name, number_first <= cand,
                                      number_last >= cand),
                        nomatch = 0L, .(row = i.row, cand = i.cand)]
      try_n[unique(covered), on = .(row, cand), taken := TRUE]
    }
    free <- try_n[taken == FALSE][order(row, cand)][!duplicated(row), .(row, cand)]
    d <- s[free, on = "row"]
    out[[length(out) + 1L]] <- d[, .(row, case = "made_up_number",
                                     input = write(.SD, num = cand, suf = "", last = NA, flat = NA))]
    # A letter after the number that no address there has.
    used <- site[!is.na(number_first), .(used = list(unique(nsuf))),
                 by = .(street_name, locality_name, number_first)]
    d <- used[numbered[is.na(number_last)], on = .(street_name, locality_name, number_first)]
    d[, letter := vapply(used, function(u) setdiff(c("A", "B", "C", "D"), u)[1L], "")]
    d <- d[!is.na(letter)]
    out[[length(out) + 1L]] <- d[, .(row, case = "made_up_letter", input = write(.SD, suf = letter))]
    # A unit that is not at the building.
    used <- site[!is.na(number_first), .(used = list(unique(flat))),
                 by = .(street_name, locality_name, number_first, nsuf)]
    d <- used[numbered, on = .(street_name, locality_name, number_first, nsuf)]
    d[, unit := vapply(used, function(u) setdiff(c("7", "9", "13", "21", "33"), u)[1L], "")]
    d <- d[!is.na(unit)]
    out[[length(out) + 1L]] <- d[, .(row, case = "made_up_unit", input = write(.SD, flat = unit))]
    # The number on another street in the suburb that does not have it.
    d <- streets[numbered, on = "locality_name", allow.cartesian = TRUE, nomatch = 0L][
      other_street != street_name]
    if (nrow(d)) {
      d[, k := seq_len(.N), by = row]
      d[, pick := (row * 7919) %% .N + 1, by = row]
      d <- d[k == pick]
      duckdb::duckdb_register(con, "__gnafr_chk_other__",
                              d[, .(row, street_name = other_street, locality_name, number_first)],
                              overwrite = TRUE)
      on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_chk_other__"), silent = TRUE), add = TRUE)
      has <- DBI::dbGetQuery(con, "
        SELECT DISTINCT o.row FROM __gnafr_chk_other__ o JOIN gnaf_addresses a
          ON a.street_name = o.street_name AND a.locality_name = o.locality_name
         AND (a.number_first = o.number_first OR
              (a.number_first <= o.number_first AND a.number_last >= o.number_first))")$row
      d <- d[!row %in% has]
      out[[length(out) + 1L]] <- d[, .(row, case = "made_up_street",
                                       input = write(.SD, street = other_street, type = other_type))]
    }
  }
  lots <- s[is.na(base_number_first) & !is.na(lot_number)]
  if (nrow(lots)) {
    used <- site[is.na(number_first), .(used = list(unique(lot))), by = .(street_name, locality_name)]
    d <- used[lots, on = .(street_name, locality_name)]
    d[, lot_new := vapply(used, function(u) setdiff(c("901", "902", "977"), u)[1L], "")]
    d <- d[!is.na(lot_new)]
    out[[length(out) + 1L]] <- d[, .(row, case = "made_up_lot", input = write(.SD, lot = lot_new))]
  }
  cases <- rbindlist(out)
  base <- s[, .(row, base_pid, base_label, base_number_first, base_flat_number,
                base_level_number, base_lon, base_lat)]
  cases <- base[cases, on = "row"]
  cases[, row := NULL]
  setcolorder(cases, c("case", "input"))
  cases[]
}
