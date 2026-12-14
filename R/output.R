# Your rows with their matches: the original table, in its own order, with
# the chosen match columns added under a gnafr_ prefix so that they never
# clash with the table's own columns. Shared by the Batch page's joined
# download and by review projects (gnaf_project_result()).

# The match columns added unless others are chosen.
.GNAF_OUTPUT_COLUMNS <- c("address_label", "address_detail_pid", "latitude", "longitude", "action",
                          "confidence", "status", "match_level", "match_status")

.GNAF_OUTPUT_FORMATS <- c("CSV" = "csv", "RDS" = "rds", "Parquet" = "parquet")

# SQL for the added columns, read from the row alias `m` (one row per input).
# `action` says "unmatched" for an input with no match, as the app does.
.gnaf_output_select <- function(cols, have, alias = "m") {
  cols <- intersect(cols, have)
  if (!length(cols)) return(character())
  q <- function(x) DBI::dbQuoteIdentifier(DBI::ANSI(), x)
  vapply(cols, function(k) {
    expr <- if (k == "action" && "matched" %in% have)
      sprintf("CASE WHEN %1$s.matched THEN %1$s.action WHEN %1$s.matched IS NOT NULL THEN 'unmatched' END", alias)
    else paste0(alias, ".", q(k))
    paste(expr, "AS", q(paste0("gnafr_", k)))
  }, "", USE.NAMES = FALSE)
}

# Write a query's rows to `file` as CSV, RDS or Parquet.
.gnaf_write_query <- function(con, sql, file, format = c("csv", "rds", "parquet")) {
  format <- match.arg(format)
  if (format == "rds") {
    saveRDS(data.table::as.data.table(DBI::dbGetQuery(con, sql)), file)
  } else {
    DBI::dbExecute(con, sprintf("COPY (%s) TO %s (%s)", sql, .sql_string(file),
                                if (format == "csv") "FORMAT CSV, HEADER TRUE" else "FORMAT PARQUET"))
  }
  invisible(file)
}

# One of the allowed values, or the default.
.app_choice <- function(x, allowed, default) {
  if (length(x) == 1L && !is.na(x) && x %in% allowed) x else default
}

# The same added columns in R, for the R script: `best` is one row per input
# in input order.
.gnaf_output_r <- function(cols, best) {
  parts <- vapply(cols, function(k) {
    expr <- if (k == "action") "fifelse(matched, action, \"unmatched\")" else k
    sprintf("gnafr_%s = %s", k, expr)
  }, "", USE.NAMES = FALSE)
  sprintf("%s[, .(%s)]", best, paste(parts, collapse = ", "))
}
