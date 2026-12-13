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
.written_parcel_evidence <- function(raw) {
  text <- toupper(raw)
  rows <- which(stringi::stri_detect_regex(text, "\\bLOT\\b"))
  empty <- data.table(row = integer(), lot = character(), plan = character())
  if (!length(rows)) return(empty)
  lead <- "\\bLOT\\s+(?:NO\\.?\\s*|NUMBER\\s*|[:#]\\s*)?([A-Z]?[0-9]+[A-Z]?)\\s+"
  patterns <- c(
    paste0(lead, "ON\\s+(?:PLAN\\s+)?([A-Z]{1,6}(?: +[A-Z]{1,6})?)\\s*([0-9]+)\\b"),
    paste0(lead, "(RP|SP|BUP|GTP|CP|AP|DP|PS|LP|FP)\\s*([0-9]+)\\b"))
  found <- lapply(patterns, function(pattern) {
    hits <- stringi::stri_match_all_regex(text[rows], pattern, omit_no_match = TRUE)
    d <- data.table(row = rep(rows, vapply(hits, nrow, 1L)),
      lot = unlist(lapply(hits, function(x) x[, 2L]), use.names = FALSE),
      plan = unlist(lapply(hits, function(x) paste0(x[, 3L], x[, 4L])), use.names = FALSE))
    d[!is.na(lot)]
  })
  unique(rbindlist(c(list(empty), found)))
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
