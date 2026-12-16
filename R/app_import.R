# Reading a table of addresses: a CSV or an RDS file, shown before matching
# so that the right columns are used. Shared by the Batch page and by review
# projects. The columns picked for a file are remembered for the next file
# with the same column names.

.APP_IMPORT_TYPES <- c(".csv", ".txt", ".tsv", ".rds")

# Read a CSV or RDS file into a data.table. `name` is the file's own name,
# which says its type when `path` is an upload's temporary file. Notes about
# the reading (from fread) travel as attr(, "notes").
.app_read_table <- function(path, name = basename(path)) {
  if (is.null(path) || !nzchar(path) || !file.exists(path)) stop("Choose a CSV or RDS file first.", call. = FALSE)
  ext <- tolower(tools::file_ext(name %||% path))
  if (identical(ext, "rds")) {
    x <- tryCatch(readRDS(path), error = function(e)
      stop("The RDS file could not be read: ", conditionMessage(e), call. = FALSE))
    if (!is.data.frame(x)) stop(sprintf(
      "The RDS file holds %s, not a table. Save a data frame with saveRDS().",
      if (is.atomic(x)) sprintf("a %s vector", class(x)[1L]) else sprintf("an object of class %s", class(x)[1L])),
      call. = FALSE)
    x <- .app_plain_table(x)
    attr(x, "notes") <- character()
    return(x)
  }
  .app_read_batch_csv(path)
}

# A table that DuckDB and CSV can hold: list columns become text, odd
# classes become their printed values, and names are unique and non-empty.
.app_plain_table <- function(x) {
  x <- data.table::as.data.table(x)
  for (k in names(x)) {
    v <- x[[k]]
    if (is.list(v)) {
      data.table::set(x, j = k, value = vapply(v, function(e) paste(format(e), collapse = ", "), ""))
    } else if (!is.atomic(v) || !(is.character(v) || is.numeric(v) || is.logical(v) || is.factor(v) ||
                                  inherits(v, c("Date", "POSIXct")))) {
      data.table::set(x, j = k, value = as.character(v))
    } else if (is.factor(v)) {
      data.table::set(x, j = k, value = as.character(v))
    }
  }
  nm <- names(x)
  nm[is.na(nm) | !nzchar(trimws(nm))] <- paste0("column_", which(is.na(nm) | !nzchar(trimws(nm))))
  data.table::setnames(x, make.unique(nm, sep = "_"))
  x
}

# Pick the likely address and address-ID columns. A column named address (any
# case) wins; otherwise one whose name says address, then the column whose
# values most look like addresses. The ID is a column named like
# address_detail_pid, or one whose values look like G-NAF IDs.
.app_guess_columns <- function(data) {
  nm <- names(data)
  low <- tolower(nm)
  text <- nm[vapply(data, function(v) is.character(v) || is.factor(v), logical(1))]
  sample_of <- function(k) {
    v <- as.character(data[[k]])
    utils::head(v[!is.na(v) & nzchar(v)], 500L)
  }
  share <- function(k, test) {
    v <- sample_of(k)
    if (length(v)) mean(test(v)) else 0
  }
  address <- nm[low == "address"][1L]
  if (is.na(address)) {
    named <- nm[grepl("address|addr", low) & !grepl("pid|_id$|^id$|email|ip_?addr", low) & nm %in% text]
    named <- named[vapply(named, share, 0, .app_looks_like_address) >= 0.5]
    address <- named[1L]
  }
  if (is.na(address) && length(text)) {
    s <- vapply(text, share, 0, .app_looks_like_address)
    if (max(s) >= 0.5) address <- text[which.max(s)]
  }
  pid <- nm[low == "address_detail_pid"][1L]
  if (is.na(pid)) {
    looks_pid <- function(v) grepl("^GA[A-Z]{2,3}[0-9]+$", toupper(trimws(v)))
    cand <- setdiff(nm, address)
    s <- vapply(cand, share, 0, looks_pid)
    if (length(s) && max(s) >= 0.8) pid <- cand[which.max(s)]
  }
  list(address = if (is.na(address)) "" else address, pid = if (is.na(pid)) "" else pid)
}

# ---- Remembered column choices -------------------------------------------------

.app_import_memory_file <- function() {
  getOption("gnafr.app_import_file",
            file.path(tools::R_user_dir("gnafr", "config"), "import-columns.rds"))
}

.app_columns_key <- function(names) paste(sort(tolower(names)), collapse = "\x1f")

.app_recall_columns <- function(names, file = .app_import_memory_file()) {
  memory <- if (file.exists(file)) tryCatch(readRDS(file), error = function(e) list()) else list()
  got <- memory[[.app_columns_key(names)]]
  if (is.null(got) || !all(c(got$address, got$pid)[nzchar(c(got$address, got$pid))] %in% names)) return(NULL)
  got
}

.app_remember_columns <- function(names, address, pid, file = .app_import_memory_file()) {
  memory <- if (file.exists(file)) tryCatch(readRDS(file), error = function(e) list()) else list()
  key <- .app_columns_key(names)
  memory[[key]] <- NULL
  memory <- c(stats::setNames(list(list(address = address %||% "", pid = pid %||% "")), key),
              utils::head(memory, 49L))
  try({
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(memory, file)
  }, silent = TRUE)
  invisible(memory)
}

# The columns to start with for a table: those picked last time for the same
# columns, or the best guess.
.app_start_columns <- function(data) {
  .app_recall_columns(names(data)) %||% .app_guess_columns(data)
}

# ---- Address and ID vectors from a table ---------------------------------------

# The addresses and IDs from the chosen columns, as text. `address` or `pid`
# may be "" (none), but not both.
.app_table_inputs <- function(data, address = "", pid = "") {
  address <- address %||% ""
  pid <- pid %||% ""
  for (k in c(address, pid)[nzchar(c(address, pid))])
    if (!k %in% names(data)) stop(sprintf("The file has no column called \"%s\".", k), call. = FALSE)
  if (!nzchar(address) && !nzchar(pid))
    stop("Choose the column that holds the addresses, the one that holds address IDs, or both.", call. = FALSE)
  text <- function(k) if (nzchar(k)) as.character(data[[k]]) else rep(NA_character_, nrow(data))
  list(address = text(address), pid = text(pid))
}

# ---- The preview -------------------------------------------------------------

# Rows, columns and the first few rows of a table read for matching.
.app_import_preview_ui <- function(data, prefix, chosen = .app_start_columns(data), rows = 5L) {
  if (is.null(data)) return(NULL)
  if (inherits(data, "error")) return(shiny::div(class = "alert alert-danger mt-2 mb-0 py-2", conditionMessage(data)))
  nm <- names(data)
  none <- c("(none)" = "")
  head <- as.data.frame(utils::head(data, rows))
  head[] <- lapply(head, function(v) { v <- as.character(v); ifelse(nchar(v) > 60, paste0(substr(v, 1, 57), "..."), v) })
  marks <- function(k) if (identical(k, chosen$address)) " (address)" else if (identical(k, chosen$pid)) " (ID)" else ""
  shiny::div(class = "g-import",
    shiny::div(class = "g-hint", sprintf("%s rows and %s columns read.", format(nrow(data), big.mark = ","),
                                         format(ncol(data), big.mark = ","))),
    .app_batch_notes_ui(attr(data, "notes")),
    shiny::div(class = "g-row", style = "margin-top:6px;",
      shiny::div(style = "min-width:220px;flex:1;", .app_input(shiny::selectInput, paste0(prefix, "_address_col"),
        "Address column", choices = c(none, stats::setNames(nm, nm)), selected = chosen$address)),
      shiny::div(style = "min-width:220px;flex:1;", .app_input(shiny::selectInput, paste0(prefix, "_pid_col"),
        "Address ID column (optional)", choices = c(none, stats::setNames(nm, nm)), selected = chosen$pid))),
    shiny::div(class = "g-import-head", reactable::reactable(head, compact = TRUE, sortable = FALSE, pagination = FALSE,
      wrap = FALSE, resizable = TRUE, theme = .app_table_theme(),
      columns = stats::setNames(lapply(nm, function(k) reactable::colDef(name = paste0(k, marks(k)), minWidth = 110,
        na = "—", style = if (nzchar(marks(k))) list(background = "#eef7f3"))), nm))))
}
