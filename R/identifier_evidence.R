# Treat a fullwidth slash as punctuation. A backslash acts as a slash only
# between unit and house tokens at the start of an address or of a field.
.normalize_written_slashes <- function(x) {
  rows <- which(stringi::stri_detect_charclass(x, "[\uFF0F\\\\]"))
  if (!length(rows)) return(x)
  y <- stringi::stri_replace_all_fixed(x[rows], "\uFF0F", "/")
  flat <- .get_parser_resources()$ft_alt
  x[rows] <- stringi::stri_replace_all_regex(y, paste0(
    "(?i)(^|,)\\s*((?:(?:", flat, ")\\s+)?[A-Z]{0,2}[0-9]+[A-Z]?)",
    "\\s*\\\\\\s*(?=[0-9]+[A-Z]?(?:-[0-9]+[A-Z]?)? +[A-Z])"), "$1$2/")
  x
}

# Compare explicitly labelled unit identifiers with the answer independently
# of parsing. Digit groups alone cannot distinguish LG02 from 02, or 3A from 3.
.written_unit_evidence <- function(raw) {
  map <- .get_flat_type_map()
  # BUILDING is also a flat type in G-NAF, but "BUILDING 2 UNIT 3" gives two
  # different roles. Do not interpret the building number as another unit.
  words <- names(map)[map %in% c("UNIT", "APARTMENT", "FLAT", "SUITE", "SHOP",
    "ROOM", "VILLA", "TOWNHOUSE", "OFFICE", "TENANCY", "WAREHOUSE", "FACTORY")]
  words <- words[order(-nchar(words))]
  pattern <- paste0("(?<![A-Z0-9])(?:", paste(words, collapse = "|"), ")",
    "(?:\\s+|(?=[:#0-9])|(?=[A-Z]{1,2}[0-9]))(?:NO\\.?\\s*|NUMBER\\s*|[:#]\\s*)?",
    "([A-Z]*[0-9]+[A-Z]*(?:-[A-Z]*[0-9]+[A-Z]*)?)",
    # UNIT 3 A, 25 SMITH ST: a lone letter before the house number is part of it.
    "(?: ([A-Z])(?=[ ,]+[0-9]+[A-Z]?(?:-[0-9]+[A-Z]?)? +[A-Z]))?(?![A-Z0-9])")
  hits <- stringi::stri_match_all_regex(toupper(raw), pattern, omit_no_match = TRUE)
  data.table(row = rep(seq_along(raw), vapply(hits, nrow, 1L)),
    id = unlist(lapply(hits, function(x) paste0(x[, 2L],
      ifelse(is.na(x[, 3L]), "", x[, 3L]))), use.names = FALSE))
}

# Explicit lot-on-plan references. Keep the alphabetic plan prefix: RP25 and
# SP25 are different references even when 25 is also the house number.
.PARCEL_PLAN_PREFIXES <- "RP|SP|BUP|GTP|CP|AP|DP|PS|LP|FP"
.PARCEL_LOT_LABEL <- "\\bLOT(?:\\s+|(?=[:#]))(?:NO\\.?\\s*|NUMBER\\s*|[:#]\\s*)?"
.SLASH_PARCEL_PATTERN <- paste0("(", .PARCEL_LOT_LABEL, "([A-Z]?[0-9]+[A-Z]?))",
  "\\s*/+\\s*(", .PARCEL_PLAN_PREFIXES, ")\\s*([0-9]+)(?=[\\s,]|$)")

.written_parcel_evidence <- function(raw, slash_only = FALSE) {
  text <- toupper(raw)
  rows <- which(stringi::stri_detect_regex(text, "\\bLOT\\b"))
  empty <- data.table(row = integer(), lot = character(), plan = character())
  if (!length(rows)) return(empty)
  extract <- function(pattern, first = 2L) {
    hits <- stringi::stri_match_all_regex(text[rows], pattern, omit_no_match = TRUE)
    d <- data.table(row = rep(rows, vapply(hits, nrow, 1L)),
      lot = unlist(lapply(hits, function(x) x[, first]), use.names = FALSE),
      plan = unlist(lapply(hits, function(x) paste0(x[, first + 1L], x[, first + 2L])), use.names = FALSE))
    d[!is.na(lot)]
  }
  found <- list(empty)
  if (!slash_only) {
    lead <- paste0(.PARCEL_LOT_LABEL, "([A-Z]?[0-9]+[A-Z]?)\\s+")
    found[[2L]] <- extract(paste0(lead, "ON\\s+(?:PLAN\\s+)?([A-Z]{1,6}(?: +[A-Z]{1,6})?)\\s*([0-9]+)\\b"))
    found[[3L]] <- extract(paste0(lead, "(", .PARCEL_PLAN_PREFIXES, ")\\s*([0-9]+)\\b"))
  }
  rows <- rows[stringi::stri_detect_fixed(text[rows], "/")]
  if (length(rows)) found[[length(found) + 1L]] <- extract(.SLASH_PARCEL_PATTERN, first = 3L)
  unique(rbindlist(found))
}

.parcel_plan_value <- function(x) {
  x <- gsub("\\s+", "", toupper(x), perl = TRUE)
  # Crown-plan notation may add CP before the actual alphabetic prefix.
  sub("^CP(?=[A-Z])", "", x, perl = TRUE)
}

.candidate_parcel_evidence <- function(x) {
  x <- gsub("\\s+", "", toupper(x), perl = TRUE)
  m <- stringi::stri_match_first_regex(x, "^([A-Z]?[0-9]+[A-Z]?)/+([A-Z]{1,6}[0-9]+)$")
  list(lot = .score_identifier_value(m[, 2L]), plan = .parcel_plan_value(m[, 3L]))
}

.compare_written_parcels <- function(parcels, legal_parcel_id, lot_number) {
  ref_text <- legal_parcel_id[parcels$row]
  ref <- .candidate_parcel_evidence(ref_text)
  lot <- .score_identifier_value(lot_number[parcels$row])
  parcels[, `:=`(lot = .score_identifier_value(lot), plan = .parcel_plan_value(plan))]
  known <- !is.na(ref$plan) & nzchar(ref$lot) & (!nzchar(lot) | lot == ref$lot)
  parcels[, verified := known & lot == ref$lot & plan == ref$plan]
  parcels[, reason := fifelse(verified, NA_character_, fifelse(known,
    sprintf("The lot and plan you wrote, %s/%s, differs from %s.", lot, plan, ref_text),
    sprintf("The lot and plan you wrote, %s/%s, could not be verified for this address.", lot, plan)))]
  parcels
}
