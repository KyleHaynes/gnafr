# Cached lookup tables — loaded once per session
.gnafr_env <- new.env(parent = emptyenv())

.get_street_type_map <- function() {
  if (is.null(.gnafr_env$st_map)) {
    path <- system.file("extdata", "street_types.csv", package = "gnafr")
    dt <- fread(path)
    m <- dt$canonical
    names(m) <- dt$abbrev
    .gnafr_env$st_map <- m
  }
  .gnafr_env$st_map
}

.get_flat_type_map <- function() {
  if (is.null(.gnafr_env$ft_map)) {
    path <- system.file("extdata", "flat_types.csv", package = "gnafr")
    dt <- fread(path)
    m <- dt$canonical
    names(m) <- dt$abbrev
    .gnafr_env$ft_map <- m
  }
  .gnafr_env$ft_map
}

# Build a SQL CASE that maps an abbreviation column to its canonical word
# using one of the shared inst/extdata dictionaries. Literals are escaped so a
# future dictionary edit containing an apostrophe cannot break the generated
# SQL (no current value contains one).
.type_case_sql <- function(col_expr, m) {
  q <- function(x) gsub("'", "''", x, fixed = TRUE)
  when_clauses <- paste(
    sprintf("WHEN '%s' THEN '%s'", q(names(m)), q(unname(m))),
    collapse = " "
  )
  sprintf("CASE %s %s ELSE %s END", col_expr, when_clauses, col_expr)
}

.street_type_case_sql <- function(col_expr) {
  .type_case_sql(col_expr, .get_street_type_map())
}

# GNAF stores FLAT_TYPE_CODE / LEVEL_TYPE_CODE as its own short codes (APT,
# SE, HSE, L, LG, ...) while address_parse() emits the full English word. Both
# sides of a label comparison have to speak the same vocabulary, so labels are
# built from the canonical word - the same thing .street_type_case_sql() does
# for street types. Reuses the parser's own dictionaries so they cannot drift.
.flat_type_case_sql <- function(col_expr) {
  .type_case_sql(col_expr, .get_flat_type_map())
}

.level_type_case_sql <- function(col_expr) {
  .type_case_sql(col_expr, .get_level_type_map())
}

# Tables gnafr maintains for its own use: derived lookup indexes and the match
# cache, as opposed to the address tables a user loads and queries.
.GNAFR_INTERNAL_TABLES <- c(
  "gnaf_locality_index", "gnaf_street_type_index",
  "gnaf_exact_index", "gnaf_exact_index_meta",
  "gnaf_det_keys", "gnaf_det_keys_meta", "gnaf_address_twins", "gnaf_address_twins_meta",
  "gnaf_match_cache", "gnaf_geographies",
  "address_sources", "address_source_links"
)

# Run `expr` as one committed unit of work, rolling back if it raises.
#
# DuckDB has no nested transactions, and a BEGIN issued inside one does not
# merely fail - it aborts the transaction already in progress, so every
# following statement errors with "Current transaction is aborted". There is
# therefore no way to open a transaction defensively and no portable predicate
# for "am I already in one?". Each operation that needs a transaction is
# instead split in two: an internal worker that assumes a caller-managed
# transaction, and an exported wrapper that calls it through this function.
# A caller that already holds a transaction uses the worker.
.in_transaction <- function(con, expr) {
  DBI::dbBegin(con)
  committed <- FALSE
  on.exit(if (!committed) try(DBI::dbRollback(con), silent = TRUE), add = TRUE)
  out <- force(expr)
  DBI::dbCommit(con)
  committed <- TRUE
  invisible(out)
}

.build_street_type_regex <- function(st_map) {
  abbrevs <- names(st_map)
  # Longest first so regex engine doesn't short-circuit on a prefix
  abbrevs <- abbrevs[order(-nchar(abbrevs))]
  paste0("\\b(", paste(abbrevs, collapse = "|"), ")\\b")
}

# Disable DuckDB's preserve_insertion_order for the duration of a bulk load.
# With it on (the default), a large INSERT ... SELECT FROM read_csv(...) must
# buffer entire ordered result batches in memory before writing, which is a
# major driver of out-of-memory aborts on big loads — and a DuckDB OOM takes
# the whole R process down rather than raising a catchable error. Row order in
# gnaf_addresses is irrelevant, so switch it off and hand back a restorer for
# the caller's on.exit(). Must be called outside a transaction.
.disable_insertion_order <- function(con) {
  old <- tryCatch(
    DBI::dbGetQuery(
      con, "SELECT current_setting('preserve_insertion_order') AS v"
    )$v,
    error = function(e) NULL
  )
  set_ok <- tryCatch({
    DBI::dbExecute(con, "SET preserve_insertion_order = false")
    TRUE
  }, error = function(e) FALSE)
  if (!set_ok || is.null(old)) return(function() invisible(NULL))
  function() {
    try(DBI::dbExecute(con, sprintf(
      "SET preserve_insertion_order = %s",
      if (isTRUE(as.logical(old))) "true" else "false"
    )), silent = TRUE)
    invisible(NULL)
  }
}

# Fallback operator used across the package. Deliberately broader than the
# usual null-coalesce: length-0 vectors and empty strings also fall through.
`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0L || (is.character(x) && length(x) == 1L && !nzchar(x))) y else x
}

.get_level_type_map <- function() {
  if (is.null(.gnafr_env$level_map)) {
    path <- system.file("extdata", "level_types.csv", package = "gnafr")
    dt <- fread(path)
    m <- dt$canonical
    names(m) <- dt$abbrev
    .gnafr_env$level_map <- m
  }
  .gnafr_env$level_map
}

# Parser lookup maps and their derived regular expressions are immutable package
# data. Building them once per session matters for short, repeated parser calls
# and also keeps every parsing path on the same vocabulary.
.get_parser_resources <- function() {
  if (is.null(.gnafr_env$parser_resources)) {
    st_map <- .get_street_type_map()
    ft_map <- .get_flat_type_map()
    level_map <- .get_level_type_map()
    longest_first <- function(x) x[order(-nchar(x), x)]
    # G-NAF type tokens contain letters, spaces, and hyphens only; none of
    # those need escaping in the alternations below.
    regex_escape <- function(x) x
    st_keys <- longest_first(names(st_map))
    ft_keys <- longest_first(names(ft_map))
    level_keys <- longest_first(names(level_map))
    ft_alt <- paste(regex_escape(ft_keys), collapse = "|")
    level_alt <- paste(regex_escape(level_keys), collapse = "|")
    .gnafr_env$parser_resources <- list(
      st_map = st_map,
      st_regex = paste0("\\b(", paste(regex_escape(st_keys), collapse = "|"), ")\\b"),
      ft_map = ft_map,
      ft_alt = ft_alt,
      st_alt = paste(regex_escape(st_keys), collapse = "|"),
      ft_re = paste0("^(", ft_alt, ")\\s+([A-Z]{0,2}\\d+[A-Z]?(?:-\\d+[A-Z]?)?)\\s+"),
      # A lot written as a whole old address and used as a building name
      # ("LOT 16 PARK AVENUE 22 CRYSTAL REEF DRIVE"): a lot, one to three words
      # ending in a street type, then the street number (after a unit word).
      former_re = paste0("^(.*?\\bLOT\\s+\\d+[A-Z]?\\s+(?:[A-Z']+\\s+){1,3}?(?:",
        paste(regex_escape(st_keys), collapse = "|"),
        "))\\s+((?:(?:", ft_alt, ")\\s+)?[A-Z]?\\d.*)$"),
      level_map = level_map,
      level_alt = level_alt
    )
  }
  .gnafr_env$parser_resources
}

.as_positive_integer <- function(x, arg) {
  if (length(x) != 1L || !(is.numeric(x) || is.character(x))) {
    stop("'", arg, "' must be a single positive integer", call. = FALSE)
  }
  value <- suppressWarnings(as.numeric(x))
  if (!is.finite(value) || value < 1 || value > .Machine$integer.max ||
      value != trunc(value)) {
    stop("'", arg, "' must be a single positive integer", call. = FALSE)
  }
  as.integer(value)
}

#' Normalize a raw address string for parsing
#' @noRd
.normalize_addr <- function(x) {
  x <- .normalize_addr_keep_commas(x)
  x <- fast.string::fgsub(",", " ", x, fixed = TRUE)
  x <- fast.string::fgsub("\\s+", " ", x)
  fast.string::ftrimws(x)
}

# Respect declared encodings and discard invalid bytes before any regex or
# case conversion. Keep the original input separately for diagnostics.
.repair_address_encoding <- function(x) iconv(x, to = "UTF-8", sub = "")

# Preserve comma structure until the parser has identified the street/locality
# boundary. Other callers still receive the historical comma-free form through
# .normalize_addr().
.normalize_addr_keep_commas <- function(x) {
  .normalize_repaired_addr_keep_commas(.repair_address_encoding(x))
}

.normalize_repaired_addr_keep_commas <- function(x, repair_layout = FALSE) {
  x <- stringi::stri_trans_toupper(fast.string::ftrimws(x))
  x <- stringi::stri_replace_all_regex(
    x, "&(?:NBSP|#0*(?:32|160)|#X0*(?:20|A0));", " "
  )
  if (repair_layout) x <- stringi::stri_replace_all_regex(x, "\\R+", ",")
  x <- stringi::stri_replace_all_regex(x, "[\\p{Z}\\s]+", " ")
  if (repair_layout) x <- .repair_address_layout(x)
  # Placeholders some suppliers put in empty fields ("XXX, 5 SMITH ST").
  x <- stringi::stri_replace_all_regex(x, "\\bX{3,}\\b", " ")
  x <- stringi::stri_replace_all_regex(x, "^[\\s,]+|[\\s,]+$", "")
  x <- stringi::stri_replace_all_regex(x, ",(?:\\s*,)+", ",")
  x <- stringi::stri_replace_all_regex(x, "[\u2010-\u2015\u2212]", "-")
  x <- stringi::stri_replace_all_regex(
    x, "(?<=[A-Z0-9])\\s*([-/])\\s*(?=[A-Z0-9])", "$1"
  )
  # A letter-only slash suffix has the same structure as an attached suffix.
  # Normalize it before unit extraction so UNIT 3 40/B and 3/40/B agree.
  x <- stringi::stri_replace_all_regex(x, "(\\d+)/([A-Z])(?=\\s|,|$)", "$1$2")
  x <- fast.string::fgsub(".", " ", x, fixed = TRUE)
  x <- fast.string::fgsub("\\s*,\\s*", ",", x)
  x <- fast.string::fgsub("\\s+", " ", x)
  x <- .fix_glued_number_letters(x)
  fast.string::ftrimws(x)
}

# A number directly followed by 2+ letters with no space (e.g. "25ST JAMES
# CR") is virtually always a missing space rather than an intentional token —
# the only legitimate no-space numeric suffix in AU addresses is a single
# trailing letter (e.g. "190A"). The one ambiguous case is an ordinal numeral
# ("1ST", "3RD", "12TH" used as a street name, e.g. "5 1ST AVE"): we leave
# those glued whenever the letters are the grammatically correct ordinal
# suffix for that number, and only insert a space otherwise.
.fix_glued_number_letters <- function(x) {
  glue_re <- "(\\d+)([A-Z]{2,})"
  needs <- fast.string::fgrepl(glue_re, x, perl = TRUE)
  if (!any(needs, na.rm = TRUE)) return(x)
  idx <- which(needs)
  x[idx] <- vapply(x[idx], .fix_one_glued_number, character(1L), USE.NAMES = FALSE)
  x
}

.fix_one_glued_number <- function(s) {
  m <- gregexpr("(\\d+)([A-Z]{2,})", s, perl = TRUE)[[1L]]
  if (m[1L] < 0L) return(s)
  caps <- attr(m, "capture.start")
  lens <- attr(m, "capture.length")
  # Walk matches right-to-left so earlier insertions don't shift later positions.
  for (i in rev(seq_len(length(m)))) {
    l_start <- caps[i, 2L]
    l_len   <- lens[i, 2L]
    digits  <- substr(s, caps[i, 1L], caps[i, 1L] + lens[i, 1L] - 1L)
    letters <- substr(s, l_start, l_start + l_len - 1L)
    if (!.is_ordinal_suffix(digits, letters)) {
      s <- paste0(substr(s, 1L, l_start - 1L), " ", substr(s, l_start, nchar(s)))
    }
  }
  s
}

.is_ordinal_suffix <- function(digits, letters) {
  n <- suppressWarnings(as.integer(digits))
  if (is.na(n)) return(FALSE)
  last_two <- n %% 100L
  last_one <- n %% 10L
  expected <- if (last_two %in% c(11L, 12L, 13L)) "TH"
              else if (last_one == 1L) "ST"
              else if (last_one == 2L) "ND"
              else if (last_one == 3L) "RD"
              else "TH"
  identical(letters, expected)
}

#' Normalize a street name for scoring (remove leading/trailing whitespace,
#' collapse internal spaces)
#' @noRd
.normalize_str <- function(x) {
  fast.string::ftrimws(fast.string::fgsub("\\s+", " ", x))
}

# Convert an alias_types argument to a SQL WHERE fragment.
# NULL  → NULL (caller skips the filter entirely)
# NA    → g.alias_type IS NULL
# "foo" → g.alias_type IN ('foo')
# c(NA, "foo") → (g.alias_type IS NULL OR g.alias_type IN ('foo'))
# character(0) → 1 = 0  (match nothing — caller should guard against this)
.alias_type_sql <- function(alias_types, alias = "g") {
  if (is.null(alias_types)) return(NULL)

  if (identical(alias_types, "__GNAFR_EXACT_ALIASES__")) {
    return(sprintf(
      "%s.alias_type IS NOT NULL AND lower(%s.alias_type) <> 'street_only' AND NOT starts_with(upper(%s.alias_type), 'LOCALITY:')",
      alias, alias, alias
    ))
  }
  if (identical(alias_types, "__GNAFR_LOCALITY_ALIASES__")) {
    return(sprintf(
      "starts_with(upper(COALESCE(%s.alias_type, '')), 'LOCALITY:')",
      alias
    ))
  }

  has_na <- any(is.na(alias_types))
  non_na <- alias_types[!is.na(alias_types)]

  parts <- character(0L)
  if (has_na)
    parts <- c(parts, sprintf("%s.alias_type IS NULL", alias))
  if (length(non_na) > 0L) {
    quoted <- paste0("'", gsub("'", "''", non_na), "'", collapse = ", ")
    parts  <- c(parts, sprintf("%s.alias_type IN (%s)", alias, quoted))
  }

  if (length(parts) == 0L) return("1 = 0")
  if (length(parts) == 1L) return(parts)
  sprintf("(%s)", paste(parts, collapse = " OR "))
}
