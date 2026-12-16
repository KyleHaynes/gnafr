# Checks on a batch before and after matching, so that a file without
# addresses in it, or a batch where nothing matched, says why instead of
# finishing quietly with no results.

# Read a batch CSV, keeping fread's warnings as plain notes. fread misreads a
# one-column file whose quoted values hold commas, as fwrite writes a column
# of addresses: it splits each row in two at the comma. utils::read.csv reads
# that file as written, so it is used when fread reports the mismatch.
.app_read_batch_csv <- function(path) {
  warnings <- character()
  rows <- withCallingHandlers(
    data.table::fread(file = path, colClasses = "character"),
    warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
  if (any(grepl("column names but the data has", warnings, fixed = TRUE))) {
    again <- tryCatch(utils::read.csv(path, colClasses = "character", check.names = FALSE,
                                      na.strings = "", strip.white = TRUE,
                                      fileEncoding = "UTF-8-BOM"),
                      warning = function(w) NULL, error = function(e) NULL)
    if (!is.null(again) && ncol(again) > 0L) {
      rows <- data.table::as.data.table(again)
      warnings <- character()
    }
  }
  attr(rows, "notes") <- unique(vapply(warnings, .app_fread_note, "", USE.NAMES = FALSE))
  rows
}

.app_fread_note <- function(msg) {
  if (grepl("improper quoting", msg, fixed = TRUE))
    return(paste("Some quote marks in the file are not paired, so some rows may have been split",
                 "or joined in the wrong places."))
  if (grepl("column names but the data has", msg, fixed = TRUE))
    return(paste("The header names fewer columns than the rows have, so the columns may be",
                 "shifted by one."))
  if (grepl("Stopped early", msg, fixed = TRUE))
    return(paste("Reading stopped early at a malformed line, so not every row was read.",
                 sub("^.*Stopped early on line ([0-9]+).*$", "(line \\1)", msg)))
  paste("While reading the file:", msg)
}

# An address almost always has a number (house, unit, lot or postcode) and
# letters. When few values do, the column holds something else.
.app_looks_like_address <- function(x) {
  grepl("[0-9]", x) & grepl("[A-Za-z]{2,}", x)
}

# Stop before matching when the address column cannot be addresses: at least
# 20 values, and under a fifth with a number and words. `csv` is the table
# read from the file, used to point at a column that does look right;
# `column` is the one used as the address.
.app_check_batch_addresses <- function(addresses, csv = NULL, notes = character(), column = "address") {
  x <- addresses[!is.na(addresses) & nzchar(addresses)]
  if (length(x) < 20L) return(invisible(NULL))
  s <- utils::head(x, 2000L)
  share <- mean(.app_looks_like_address(s))
  if (share >= 0.2) return(invisible(NULL))
  examples <- paste0("\"", utils::head(unique(gsub("^\"+|\"+$", "", s)), 3L), "\"", collapse = ", ")
  msg <- sprintf(paste(
    "The address column does not hold addresses: only %s of the first %s values have",
    "a number and words, as an address does. For example: %s."),
    format(sum(.app_looks_like_address(s)), big.mark = ","), format(length(s), big.mark = ","), examples)
  if (!is.null(csv)) {
    others <- setdiff(names(csv), column)
    better <- others[vapply(others, function(k) {
      v <- utils::head(csv[[k]][!is.na(csv[[k]]) & nzchar(csv[[k]])], 2000L)
      length(v) > 0L && mean(.app_looks_like_address(v)) >= 0.5
    }, logical(1))]
    msg <- paste(msg, if (length(better))
      sprintf("The column %s looks like addresses: choose it as the address column.",
              paste0("\"", better, "\"", collapse = " or "))
    else sprintf("The file's columns are %s. Check that the file was saved with its addresses.",
                 paste0("\"", names(csv), "\"", collapse = ", ")))
  }
  if (length(notes)) msg <- paste(msg, paste(notes, collapse = " "))
  stop(msg, call. = FALSE)
}

# After a batch: why few or none matched, from what the parser read. NULL when
# the batch matched well.
.app_batch_match_note <- function(reader, directory, total, matched) {
  if (is.null(matched) || !total || matched / total >= 0.05) return(NULL)
  files <- file.path(directory, "parsed-*.parquet")
  if (!length(Sys.glob(files))) return(NULL)
  q <- tryCatch(DBI::dbGetQuery(reader, sprintf("
    SELECT count(*) AS n,
           count(*) FILTER (WHERE in_postcode IS NULL AND in_state IS NULL
                              AND in_locality IS NULL) AS no_area,
           count(*) FILTER (WHERE in_street_name IS NULL) AS no_street,
           count(*) FILTER (WHERE in_number_first IS NULL AND in_lot_number IS NULL) AS no_number
    FROM read_parquet(%s, union_by_name = true)", .sql_string(files))), error = function(e) NULL)
  head <- if (matched == 0L) sprintf("None of the %s inputs matched.", format(total, big.mark = ","))
          else sprintf("Only %s of %s inputs matched.", format(matched, big.mark = ","),
                       format(total, big.mark = ","))
  if (is.null(q) || !q$n) return(head)
  pct <- function(k) round(100 * k / q$n)
  why <- c(
    if (pct(q$no_area) >= 20) sprintf("%s%% have no postcode, state or suburb that could be read.", pct(q$no_area)),
    if (pct(q$no_street) >= 20) sprintf("%s%% have no street name that could be read.", pct(q$no_street)),
    if (pct(q$no_number) >= 50) sprintf("%s%% have no house or lot number.", pct(q$no_number)))
  if (!length(why)) why <- paste(
    "The inputs were read as addresses, so these may be addresses this database does not hold,",
    "for example from another state.")
  paste(head, paste(why, collapse = " "),
        "The Parsed tab shows what was read from each input.")
}

.app_batch_notes_ui <- function(notes) {
  notes <- notes[!is.na(notes) & nzchar(notes)]
  if (!length(notes)) return(NULL)
  shiny::div(class = "alert alert-warning mt-2 mb-0 py-2", role = "alert",
             lapply(notes, function(x) shiny::div(x)))
}
