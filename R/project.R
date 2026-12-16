#' Review projects: geocode a dataset, review it and export it
#'
#' A review project keeps one job's work in its own DuckDB file, separate
#' from the address lookup (which gets rebuilt): your rows exactly as they
#' came in, every geocoding run and its candidates, and every review
#' decision. A job can run for weeks: open the file again and carry on where
#' you left off. Copy the file to move the job to another computer. The app's
#' Review tab is built on these functions.
#'
#' * `gnaf_project_create()` starts a project from a data frame, or a CSV or
#'   RDS file, and the column that holds the addresses (and optionally one of
#'   G-NAF address IDs). The rows are copied in untouched, each given a stable
#'   row number, `gnafr_row`.
#' * `gnaf_project_open()` opens one again, and `gnaf_project_close()` closes
#'   it. Only one R session can change a project at a time; others can open
#'   it with `read_only = TRUE`.
#' * `gnaf_project_geocode()` matches the rows in two passes. The first finds
#'   the best match for every row (fast, using the match cache). The second
#'   fetches runners-up (`candidates`) only for the rows that need a review:
#'   every row whose best match is not Accept. Rows already done are skipped,
#'   so an interrupted run carries on where it stopped. With `again = TRUE`
#'   every row nobody has decided is matched again (after a newer lookup or
#'   new settings); decisions are kept.
#' * `gnaf_project_search()` searches again for one row: edited text, a G-NAF
#'   address ID, nearby numbers on the street, or the street in other suburbs.
#' * `gnaf_project_groups()` puts rows with the same problem together, and
#'   `gnaf_project_bulk()` copies one row's decision to the rows like it.
#' * `gnaf_project_decide()` records a review decision; `gnaf_project_undo()`
#'   takes back the last one. Decisions are never overwritten: each is added
#'   to a log, and the latest for a row counts.
#' * `gnaf_project_result()` and `gnaf_project_export()` give your rows, in
#'   their order, with the match and the decision added in columns that start
#'   `gnafr_`.
#'
#' @section Decisions:
#' \describe{
#'   \item{`"accept"`}{Use candidate `rank` (1, the best, unless given). The
#'     output's `gnafr_decision` says `accepted` for rank 1 and `chosen` for
#'     another, and `edited` when the candidate came from
#'     `gnaf_project_search()`.}
#'   \item{`"manual"`}{A point placed by hand: `point = c(longitude,
#'     latitude)` and, optionally, a `label` describing it.}
#'   \item{`"cant_geocode"`}{The row cannot be geocoded, with a `reason`. Its
#'     match columns are left empty in the output.}
#'   \item{`"clear"`}{Take back the choice, so the row is not reviewed again.}
#'   \item{`"flag"`, `"unflag"`}{Mark a row to come back to.}
#'   \item{`"exclude"`, `"include"`}{Mark a row to leave out of the output.
#'     It stays in the result, with `gnafr_include = FALSE`, unless
#'     `excluded = FALSE`.}
#'   \item{`"note"`}{Set the row's note (`note = ""` removes it).}
#' }
#' A `note` can come with any decision.
#'
#' @section The output:
#' Your columns first, then `gnafr_row`, then the match columns chosen
#' (`cols`, each as `gnafr_` and its name; `gnafr_action` says `unmatched`
#' when nothing matched), then:
#' \describe{
#'   \item{`gnafr_decision`}{`automatic` (accepted without review),
#'     `accepted`, `chosen`, `edited` (found by searching again), `manual`
#'     (placed by hand: the point and label are given, the other match
#'     columns are empty), `cant_geocode`, `not_reviewed` (needs a review that
#'     has not happened) or `not_geocoded`.}
#'   \item{`gnafr_reason`, `gnafr_searched_for`, `gnafr_note`}{Why it can't be
#'     geocoded; the text searched for an `edited` row; the note.}
#'   \item{`gnafr_flagged`, `gnafr_include`}{The marks above.}
#'   \item{`gnafr_decided_by`, `gnafr_decided_at`}{Who made the latest
#'     decision, and when.}
#' }
#'
#' @section The project file:
#' Tables you can read with DBI: `input` (your rows and `gnafr_row`), `runs`
#' (each geocoding run: when, version, lookup, settings and timing),
#' `candidates` (every candidate of every run, by `gnafr_row`), `best` (each
#' row's current best candidate and whether it needs a review) and
#' `decisions` (the log). `gnafr_project` holds the project's settings.
#'
#' @param path The project's DuckDB file.
#' @param data A data frame, or the path of a CSV or RDS file holding one.
#' @param address_col,pid_col The columns holding the addresses and G-NAF
#'   address IDs. Either may be `""` (none), but not both. When both are
#'   `NULL`, they are guessed: a column called `address` (or `address_detail_pid`)
#'   wins, otherwise the column whose values look most like addresses.
#' @param name A name for the project. Defaults to the file's name.
#' @param overwrite For `gnaf_project_create()`, replace an existing file at
#'   `path`. For `gnaf_project_bulk()`, also change rows that already have a
#'   decision; by default they are left alone.
#' @param read_only Open the project without the right to change it.
#' @param project A project from `gnaf_project_create()` or `gnaf_project_open()`.
#' @param con A connection to the address lookup, from [gnaf_connect()].
#' @param candidates How many candidates to fetch for rows that need a review.
#'   1 skips the second pass.
#' @param chunk How many rows to match at a time. Each piece is saved as it
#'   finishes, so at most one piece's work is lost if the run is stopped.
#' @param ... Other [gnaf_match()] settings, used for both passes.
#'   `max_results` is set by the pass.
#' @param progress Optional function called after each piece with
#'   `done`, `total` and `pass` (`"best"` or `"candidates"`).
#' @param again Also match again every geocoded row that has no decision.
#' @param rows `gnafr_row` numbers.
#' @param decision What to record; see Decisions.
#' @param rank The candidate to accept.
#' @param reason Why a row can't be geocoded.
#' @param note A note to keep with the row.
#' @param who Who made the decision. Defaults to the computer's user name.
#' @param point For `"manual"`: the longitude and latitude.
#' @param label For `"manual"`: what is at the point, such as an address.
#' @param cols The match columns to add.
#' @param excluded Keep rows marked Exclude (with `gnafr_include = FALSE`).
#' @param file The file to write. Its extension (`.csv`, `.rds` or
#'   `.parquet`) sets the format unless `format` is given.
#' @param format `"csv"`, `"rds"` or `"parquet"`.
#' @param log Also write the decision log, as `file` with `-decisions` added
#'   to its name.
#' @return `gnaf_project_create()` and `gnaf_project_open()` return a
#'   `gnaf_project`. `gnaf_project_geocode()` returns the progress invisibly,
#'   `gnaf_project_decide()` the new decisions' IDs and `gnaf_project_undo()`
#'   the rows it changed. `gnaf_project_result()` and
#'   `gnaf_project_decisions()` return a `data.table`, `gnaf_project_progress()`
#'   a list of counts and `gnaf_project_export()` the files written.
#' @examples
#' \dontrun{
#' con <- gnaf_connect("C:/data/gnaf_qld.duckdb")
#' p <- gnaf_project_create("C:/jobs/clients.duckdb", "C:/jobs/clients.csv",
#'                          address_col = "Street address")
#' gnaf_project_geocode(p, con)
#' gnaf_project_progress(p)
#' gnaf_project_decide(p, 17, "accept", rank = 2, note = "Unit 3 is the shop")
#' gnaf_project_decide(p, 18, "cant_geocode", reason = "PO box")
#'
#' # Row 19 found nothing: fix the address and accept what it finds.
#' gnaf_project_search(p, con, 19, "12 SMITH STREET, TOOWOOMBA QLD 4350")
#' gnaf_project_decide(p, 19, "accept")
#' # Row 20 is a farm gate: put it on the map by hand.
#' gnaf_project_decide(p, 20, "manual", point = c(151.95, -27.56), label = "Farm gate")
#'
#' # Rows with the same written address as row 17 get the same answer.
#' gnaf_project_bulk(p, 17, by = "text")               # preview
#' gnaf_project_bulk(p, 17, by = "text", apply = TRUE)
#'
#' # After building a newer lookup: match again what nobody has decided.
#' gnaf_project_geocode(p, con, again = TRUE)
#' gnaf_project_export(p, "C:/jobs/clients-geocoded.csv")
#' gnaf_project_close(p)
#' }
#' @name gnaf_project
NULL

.PROJECT_SCHEMA <- 1L

# The state of a row before any decision.
.PROJECT_BLANK <- list(outcome = NA_character_, run_id = NA_integer_, match_rank = NA_integer_,
                       address_detail_pid = NA_character_, address_label = NA_character_,
                       longitude = NA_real_, latitude = NA_real_, action = NA_character_,
                       confidence = NA_real_, reason = NA_character_, included = TRUE,
                       flagged = FALSE, note = NA_character_, edited_text = NA_character_)

.PROJECT_DECISIONS <- c("accept", "cant_geocode", "manual", "clear", "flag", "unflag", "exclude", "include", "note")

.project_who <- function() {
  who <- Sys.info()[["user"]]
  if (is.null(who) || !nzchar(who)) who <- Sys.getenv("USERNAME", Sys.getenv("USER", "unknown"))
  who
}

.project_q <- function(x) DBI::dbQuoteIdentifier(DBI::ANSI(), x)

# ---- Opening and closing -----------------------------------------------------

#' @rdname gnaf_project
#' @export
gnaf_project_create <- function(path, data, address_col = NULL, pid_col = NULL, name = NULL,
                                overwrite = FALSE) {
  if (!is.character(path) || length(path) != 1L || !nzchar(path)) stop("'path' must be a file path.", call. = FALSE)
  if (file.exists(path)) {
    if (!isTRUE(overwrite)) stop(sprintf("%s already exists. Open it with gnaf_project_open(), or use overwrite = TRUE.",
                                         path), call. = FALSE)
    unlink(c(path, paste0(path, ".wal")))
  }
  source_file <- NA_character_
  if (is.character(data) && length(data) == 1L) {
    source_file <- basename(data)
    data <- .app_read_table(data)
  }
  if (!is.data.frame(data)) stop("'data' must be a data frame, or the path of a CSV or RDS file.", call. = FALSE)
  data <- .app_plain_table(data)
  if (!nrow(data)) stop("'data' has no rows.", call. = FALSE)
  if ("gnafr_row" %in% names(data)) stop("'data' already has a column called gnafr_row.", call. = FALSE)
  if (is.null(address_col) && is.null(pid_col)) {
    guess <- .app_guess_columns(data)
    address_col <- guess$address
    pid_col <- guess$pid
  }
  .app_table_inputs(data, address_col %||% "", pid_col %||% "")   # checks the columns
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  con <- gnaf_connect(path)
  ok <- FALSE
  on.exit(if (!ok) {
    gnaf_disconnect(con, shutdown = TRUE)
    unlink(c(path, paste0(path, ".wal")))
  })
  data.table::set(data, j = "gnafr_row", value = seq_len(nrow(data)))
  duckdb::duckdb_register(con, "project_input", as.data.frame(data))
  DBI::dbExecute(con, "CREATE TABLE input AS SELECT * FROM project_input")
  duckdb::duckdb_unregister(con, "project_input")
  .project_schema(con)
  meta <- list(schema = .PROJECT_SCHEMA, name = name %||% tools::file_path_sans_ext(basename(path)),
               created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"), created_by = .project_who(),
               gnafr_version = .project_version(), source_file = source_file,
               address_col = address_col %||% "", pid_col = pid_col %||% "", rows = nrow(data))
  .project_set_meta(con, meta)
  project <- .project_object(con, path, FALSE)
  .project_mark_open(project)
  ok <- TRUE
  project
}

.project_schema <- function(con) {
  DBI::dbExecute(con, "CREATE TABLE gnafr_project (key VARCHAR PRIMARY KEY, value VARCHAR)")
  DBI::dbExecute(con, paste(
    "CREATE TABLE runs (run_id INTEGER PRIMARY KEY, pass VARCHAR, status VARCHAR, started_at TIMESTAMP,",
    "finished_at TIMESTAMP, seconds DOUBLE, rows_total INTEGER, rows_done INTEGER, max_results INTEGER,",
    "gnafr_version VARCHAR, lookup_path VARCHAR, options VARCHAR, who VARCHAR, message VARCHAR)"))
  DBI::dbExecute(con, "CREATE TABLE candidates (run_id INTEGER, gnafr_row INTEGER, input_id INTEGER, match_rank INTEGER, matched BOOLEAN)")
  DBI::dbExecute(con, paste(
    "CREATE TABLE best (gnafr_row INTEGER PRIMARY KEY, run_id INTEGER, match_rank INTEGER, matched BOOLEAN,",
    "action VARCHAR, status VARCHAR, match_level VARCHAR, confidence DOUBLE, match_status VARCHAR,",
    "address_label VARCHAR, input_raw VARCHAR, locality_name VARCHAR, postcode VARCHAR, in_queue BOOLEAN,",
    "n_candidates INTEGER)"))
  DBI::dbExecute(con, paste(
    "CREATE TABLE decisions (decision_id INTEGER PRIMARY KEY, gnafr_row INTEGER, made_at TIMESTAMP, who VARCHAR,",
    "step VARCHAR, outcome VARCHAR, run_id INTEGER, match_rank INTEGER, address_detail_pid VARCHAR,",
    "address_label VARCHAR, longitude DOUBLE, latitude DOUBLE, action VARCHAR, confidence DOUBLE,",
    "reason VARCHAR, included BOOLEAN, flagged BOOLEAN, note VARCHAR, bulk_id INTEGER, undoes INTEGER,",
    "edited_text VARCHAR)"))
}

# Columns added since a project file was first made, added when it is opened.
.project_upgrade <- function(con) {
  have <- DBI::dbGetQuery(con, "SELECT column_name FROM information_schema.columns WHERE table_name = 'decisions'")$column_name
  if (!"edited_text" %in% have) DBI::dbExecute(con, "ALTER TABLE decisions ADD COLUMN edited_text VARCHAR")
  invisible(NULL)
}

.project_version <- function() tryCatch(as.character(utils::packageVersion("gnafr")), error = function(e) "dev")

.project_object <- function(con, path, read_only) {
  structure(list(con = con, path = normalizePath(path, winslash = "/", mustWork = FALSE), read_only = read_only),
            class = "gnaf_project")
}

# Who has a project open, in a small file beside it, so a second person is
# told who has it rather than only that it is locked.
.project_lock_file <- function(path) paste0(path, ".open")

.project_mark_open <- function(project) {
  if (project$read_only) return(invisible())
  try(writeLines(c(.project_who(), Sys.info()[["nodename"]] %||% "", format(Sys.time(), "%Y-%m-%d %H:%M")),
                 .project_lock_file(project$path)), silent = TRUE)
}

#' @rdname gnaf_project
#' @export
gnaf_project_open <- function(path, read_only = FALSE) {
  if (!is.character(path) || length(path) != 1L || !file.exists(path))
    stop(sprintf("There is no project at %s.", path), call. = FALSE)
  con <- tryCatch(gnaf_connect(path, read_only = read_only), error = function(e) {
    held <- tryCatch(readLines(.project_lock_file(path), warn = FALSE), error = function(e) character())
    stop(if (length(held) >= 3L)
      sprintf("The project is open somewhere else: by %s on %s since %s. Ask them to close it, or open it read-only.",
              held[1L], held[2L], held[3L])
      else paste("The project could not be opened:", conditionMessage(e)), call. = FALSE)
  })
  if (!DBI::dbExistsTable(con, "gnafr_project")) {
    gnaf_disconnect(con, shutdown = TRUE)
    stop(sprintf("%s is not a gnafr review project.", path), call. = FALSE)
  }
  project <- .project_object(con, path, read_only)
  schema <- as.integer(.project_meta(project, "schema"))
  if (is.na(schema) || schema > .PROJECT_SCHEMA) {
    gnaf_disconnect(con, shutdown = TRUE)
    stop("This project was made by a newer version of gnafr. Update gnafr to open it.", call. = FALSE)
  }
  if (!read_only) {
    # Nothing else can be writing, so a run still marked as running stopped.
    DBI::dbExecute(con, "UPDATE runs SET status = 'stopped' WHERE status = 'running'")
    .project_upgrade(con)
    .project_mark_open(project)
  }
  project
}

#' @rdname gnaf_project
#' @export
gnaf_project_close <- function(project) {
  .project_check(project)
  if (!project$read_only) unlink(.project_lock_file(project$path))
  if (DBI::dbIsValid(project$con)) gnaf_disconnect(project$con, shutdown = TRUE)
  invisible(NULL)
}

#' @export
print.gnaf_project <- function(x, ...) {
  if (!DBI::dbIsValid(x$con)) {
    cat("<gnaf_project, closed>", x$path, "\n")
    return(invisible(x))
  }
  p <- gnaf_project_progress(x)
  cat(sprintf("<gnaf_project> %s%s\n  %s\n", .project_meta(x, "name"), if (x$read_only) " (read-only)" else "", x$path))
  cat(sprintf("  %s rows, %s geocoded; %s of %s that need a review are done.\n",
              format(p$rows, big.mark = ","), format(p$geocoded, big.mark = ","),
              format(p$reviewed, big.mark = ","), format(p$queue, big.mark = ",")))
  invisible(x)
}

.project_check <- function(project) {
  if (!inherits(project, "gnaf_project")) stop("'project' must come from gnaf_project_create() or gnaf_project_open().",
                                               call. = FALSE)
  invisible(project)
}

.project_writable <- function(project) {
  .project_check(project)
  if (!DBI::dbIsValid(project$con)) stop("The project is closed. Open it with gnaf_project_open().", call. = FALSE)
  if (isTRUE(project$read_only)) stop("The project is open read-only, so it cannot be changed.", call. = FALSE)
  invisible(project)
}

.project_meta <- function(project, key = NULL) {
  con <- if (inherits(project, "gnaf_project")) project$con else project
  m <- DBI::dbGetQuery(con, "SELECT key, value FROM gnafr_project")
  out <- stats::setNames(as.list(m$value), m$key)
  if (is.null(key)) return(out)
  if (is.null(out[[key]])) NA_character_ else out[[key]]
}

.project_set_meta <- function(con, values) {
  if (inherits(con, "gnaf_project")) con <- con$con
  for (k in names(values)) {
    v <- values[[k]]
    if (is.null(v) || !length(v)) v <- NA
    DBI::dbExecute(con, "INSERT OR REPLACE INTO gnafr_project VALUES (?, ?)", params = list(k, as.character(v)[1L]))
  }
  invisible(NULL)
}

# ---- Geocoding ---------------------------------------------------------------

#' @rdname gnaf_project
#' @export
gnaf_project_geocode <- function(project, con, candidates = 5L, chunk = 100000L, ..., progress = NULL,
                                 again = FALSE) {
  .project_writable(project)
  candidates <- .as_positive_integer(candidates, "candidates")
  chunk <- .as_positive_integer(chunk, "chunk")
  opts <- list(...)
  bad <- setdiff(names(opts), setdiff(names(formals(gnaf_match)), c("addresses", "con", "address_detail_pid")))
  if (length(bad)) stop("Not a gnaf_match() setting: ", paste(bad, collapse = ", "), call. = FALSE)
  opts$max_results <- NULL
  if (is.null(opts$verbose)) opts$verbose <- FALSE
  lookup <- tryCatch(con@driver@dbdir, error = function(e) NA_character_)
  .project_set_meta(project, list(lookup_path = lookup))
  pcon <- project$con
  # Again: also every geocoded row nobody has decided, so a new lookup or new
  # settings can settle it. A decision made by hand is kept and not re-run.
  first <- DBI::dbGetQuery(pcon, paste(
    "SELECT gnafr_row FROM input ANTI JOIN best USING (gnafr_row)",
    if (isTRUE(again)) paste("UNION SELECT b.gnafr_row FROM best b ANTI JOIN (SELECT gnafr_row FROM decisions",
      "QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1 AND outcome IS NOT NULL) d",
      "USING (gnafr_row)"),
    "ORDER BY gnafr_row"))$gnafr_row
  .project_run(project, con, first, "best", 1L, opts, chunk, progress, lookup)
  if (candidates > 1L) {
    second <- DBI::dbGetQuery(pcon, paste(
      "SELECT gnafr_row FROM best WHERE in_queue AND run_id IN (SELECT run_id FROM runs WHERE pass = 'best')",
      "ORDER BY gnafr_row"))$gnafr_row
    .project_run(project, con, second, "candidates", candidates, opts, chunk, progress, lookup)
  }
  invisible(gnaf_project_progress(project))
}

.project_run <- function(project, con, rows, pass, max_results, opts, chunk, progress, lookup) {
  if (!length(rows)) return(invisible(NULL))
  pcon <- project$con
  run_id <- as.integer(DBI::dbGetQuery(pcon, "SELECT coalesce(max(run_id), 0) + 1 AS id FROM runs")$id)
  started <- Sys.time()
  json <- jsonlite::toJSON(lapply(opts, function(v) if (is.function(v)) NULL else v), auto_unbox = TRUE, null = "null")
  DBI::dbExecute(pcon, paste(
    "INSERT INTO runs (run_id, pass, status, started_at, rows_total, rows_done, max_results, gnafr_version,",
    "lookup_path, options, who) VALUES (?, ?, 'running', ?, ?, 0, ?, ?, ?, ?, ?)"),
    params = list(run_id, pass, started, length(rows), max_results, .project_version(), lookup %||% NA_character_,
                  as.character(json), .project_who()))
  meta <- .project_meta(project)
  address_col <- .app_na(meta$address_col %||% "", "")
  pid_col <- .app_na(meta$pid_col %||% "", "")
  pick <- function(k) if (nzchar(k)) sprintf("CAST(%s AS VARCHAR)", .project_q(k)) else "NULL"
  done <- 0L
  tryCatch({
    for (start in seq.int(1L, length(rows), by = chunk)) {
      these <- rows[start:min(start + chunk - 1L, length(rows))]
      duckdb::duckdb_register(pcon, "project_rows", data.frame(gnafr_row = these))
      inputs <- data.table::as.data.table(DBI::dbGetQuery(pcon, sprintf(
        "SELECT gnafr_row, %s AS address, %s AS pid FROM input SEMI JOIN project_rows USING (gnafr_row) ORDER BY gnafr_row",
        pick(address_col), pick(pid_col))))
      duckdb::duckdb_unregister(pcon, "project_rows")
      clean <- function(x) { x <- trimws(x); x[!nzchar(x)] <- NA_character_; x }
      args <- c(list(addresses = clean(inputs$address), con = con, max_results = max_results), opts)
      if (any(!is.na(inputs$pid))) args$address_detail_pid <- clean(inputs$pid)
      x <- .gnaf_prepare_app_results(do.call(gnaf_match, args))
      if ("comparison" %in% names(x)) x[, comparison := NULL]
      x[, gnafr_row := inputs$gnafr_row[input_id]]
      x[, run_id := run_id]
      DBI::dbWithTransaction(pcon, {
        .project_append(pcon, "candidates", x)
        .project_update_best(pcon, run_id, pass, inputs$gnafr_row)
        DBI::dbExecute(pcon, "UPDATE runs SET rows_done = ? WHERE run_id = ?", params = list(done + nrow(inputs), run_id))
      })
      done <- done + nrow(inputs)
      if (is.function(progress)) progress(done = done, total = length(rows), pass = pass)
    }
    DBI::dbExecute(pcon, "UPDATE runs SET status = 'done', finished_at = ?, seconds = ? WHERE run_id = ?",
                   params = list(Sys.time(), as.numeric(difftime(Sys.time(), started, units = "secs")), run_id))
  }, error = function(e) {
    try(DBI::dbExecute(pcon, "UPDATE runs SET status = 'failed', finished_at = ?, message = ? WHERE run_id = ?",
                       params = list(Sys.time(), conditionMessage(e), run_id)), silent = TRUE)
    stop(e)
  })
  invisible(run_id)
}

# Add rows to a table, adding any columns it does not have yet. Matching
# settings change the columns returned (geographies, sources), so the table
# grows to hold them all.
.project_append <- function(con, table, x) {
  duckdb::duckdb_register(con, "project_part", as.data.frame(x))
  on.exit(duckdb::duckdb_unregister(con, "project_part"))
  have <- DBI::dbGetQuery(con, sprintf("SELECT column_name FROM information_schema.columns WHERE table_name = '%s'",
                                       table))$column_name
  types <- DBI::dbGetQuery(con, "DESCRIBE project_part")
  for (i in which(!types$column_name %in% have))
    DBI::dbExecute(con, sprintf("ALTER TABLE %s ADD COLUMN %s %s", table, .project_q(types$column_name[i]),
                                types$column_type[i]))
  DBI::dbExecute(con, sprintf("INSERT INTO %s BY NAME SELECT * FROM project_part", table))
}

# Each row's best candidate from a run's newest piece. The first pass decides
# which rows need a review; later passes keep that, so the count of rows to
# review does not move under the reviewer.
.project_update_best <- function(con, run_id, pass, rows) {
  col <- function(k, type) .project_cand_col(con, k, type)
  duckdb::duckdb_register(con, "project_rows", data.frame(gnafr_row = rows))
  on.exit(duckdb::duckdb_unregister(con, "project_rows"))
  DBI::dbExecute(con, sprintf(paste(
    "INSERT OR REPLACE INTO best",
    "WITH c AS (SELECT * FROM candidates WHERE run_id = %d AND gnafr_row IN (SELECT gnafr_row FROM project_rows)),",
    "n AS (SELECT gnafr_row, count(*) FILTER (WHERE matched) AS n FROM c GROUP BY 1)",
    "SELECT c.gnafr_row, c.run_id, c.match_rank, c.matched, %s, %s, %s, %s, %s, %s, %s, %s, %s,",
    "  %s, n.n",
    "FROM c JOIN n USING (gnafr_row) LEFT JOIN best b ON b.gnafr_row = c.gnafr_row",
    "WHERE c.match_rank = 1 OR c.match_rank IS NULL OR NOT c.matched"),
    as.integer(run_id),
    col("action", "VARCHAR"), col("status", "VARCHAR"), col("match_level", "VARCHAR"), col("confidence", "DOUBLE"),
    # A search keeps the row's own text in the queue, not the text searched.
    col("match_status", "VARCHAR"), col("address_label", "VARCHAR"),
    if (identical(pass, "search")) sprintf("coalesce(b.input_raw, %s)", col("input_raw", "VARCHAR")) else col("input_raw", "VARCHAR"),
    col("locality_name", "VARCHAR"), col("postcode", "VARCHAR"),
    if (identical(pass, "best")) sprintf("NOT c.matched OR %s IS DISTINCT FROM 'accept'", col("action", "VARCHAR"))
    else "coalesce(b.in_queue, TRUE)"))
}

# ---- Searching again for one row ----------------------------------------------

.PROJECT_SEARCHES <- c("As written" = "text", "By G-NAF address ID" = "pid",
                       "Nearby numbers on the same street" = "street", "The same street in other suburbs" = "suburbs")

#' @rdname gnaf_project
#' @param text The address to search for, edited as needed; for `how = "pid"`,
#'   a G-NAF address ID. Defaults to the row's own address. The row's
#'   original text is never changed.
#' @param how `"text"` matches `text` as an address. `"pid"` fetches one
#'   address by its ID. `"street"` lists addresses on the same street, nearest
#'   house number first (in the suburb or postcode written). `"suburbs"` lists
#'   the same street (and number, when written) in every suburb of the state,
#'   those in the postcode written first.
#' @details `gnaf_project_search()` searches again for one row and keeps what
#'   it finds as a new run, which the row then shows; accepting one of them is
#'   recorded as `edited`, with the text searched. Nothing is changed when
#'   nothing is found.
#' @export
gnaf_project_search <- function(project, con, row, text = NULL, how = c("text", "pid", "street", "suburbs"),
                                candidates = 10L, ...) {
  .project_writable(project)
  how <- match.arg(how)
  row <- as.integer(row)
  candidates <- .as_positive_integer(candidates, "candidates")
  pcon <- project$con
  meta <- .project_meta(project)
  if (is.null(text)) {
    col <- .app_na(meta$address_col %||% "", "")
    text <- if (nzchar(col)) DBI::dbGetQuery(pcon, sprintf("SELECT CAST(%s AS VARCHAR) AS t FROM input WHERE gnafr_row = %d",
                                                           .project_q(col), row))$t else NA_character_
  }
  text <- trimws(as.character(text)[1L])
  if (length(row) != 1L || is.na(row) || !nrow(DBI::dbGetQuery(pcon, sprintf("SELECT 1 FROM input WHERE gnafr_row = %d", row))))
    stop("'row' must be one gnafr_row number.", call. = FALSE)
  if (is.na(text) || !nzchar(text)) stop("Give the text to search for.", call. = FALSE)
  opts <- list(...)
  opts$max_results <- NULL
  if (is.null(opts$verbose)) opts$verbose <- FALSE
  found <- switch(how,
    text = do.call(gnaf_match, c(list(addresses = text, con = con, max_results = candidates), opts)),
    pid = do.call(gnaf_match, c(list(addresses = NA_character_, con = con, address_detail_pid = text, max_results = 1L), opts)),
    .project_loose_search(con, text, how, candidates))
  found <- .gnaf_prepare_app_results(data.table::as.data.table(found))
  if ("comparison" %in% names(found)) found[, comparison := NULL]
  if (!nrow(found) || !any(found$matched %in% TRUE)) return(invisible(found[0L]))
  found <- found[matched %in% TRUE]
  found[, input_raw := text]
  run_id <- as.integer(DBI::dbGetQuery(pcon, "SELECT coalesce(max(run_id), 0) + 1 AS id FROM runs")$id)
  lookup <- tryCatch(con@driver@dbdir, error = function(e) NA_character_)
  json <- jsonlite::toJSON(list(how = how, text = text), auto_unbox = TRUE)
  found[, `:=`(gnafr_row = row, run_id = run_id, input_id = 1L)]
  DBI::dbWithTransaction(pcon, {
    DBI::dbExecute(pcon, paste(
      "INSERT INTO runs (run_id, pass, status, started_at, finished_at, seconds, rows_total, rows_done, max_results,",
      "gnafr_version, lookup_path, options, who) VALUES (?, 'search', 'done', ?, ?, 0, 1, 1, ?, ?, ?, ?, ?)"),
      params = list(run_id, Sys.time(), Sys.time(), candidates, .project_version(), lookup %||% NA_character_,
                    as.character(json), .project_who()))
    .project_append(pcon, "candidates", found)
    .project_update_best(pcon, run_id, "search", row)
  })
  invisible(found[])
}

# Looser searches straight on the lookup, shaped like match results: the same
# street near the number written, or the same street in other suburbs.
.project_loose_search <- function(con, text, how, candidates) {
  p <- address_parse(text)
  street <- p$in_street_name
  none <- data.table::data.table(matched = logical())
  if (is.na(street)) return(none)
  n <- p$in_number_first
  q <- function(x) DBI::dbQuoteString(con, x)
  # Another record of the same address (an alias, often under another suburb
  # name) is shown once: the record in the suburb written, else the principal.
  have <- DBI::dbListFields(con, "gnaf_addresses")
  alias <- if (all(c("alias_type", "principal_pid") %in% have))
    "(g.alias_type IS NOT NULL AND g.alias_type <> 'street_only' AND nullif(g.principal_pid, '') IS NOT NULL)" else "FALSE"
  key <- sprintf("CASE WHEN %s THEN g.principal_pid ELSE g.address_detail_pid END", alias)
  type <- if (!is.na(p$in_street_type)) sprintf("AND g.street_type = %s", q(p$in_street_type)) else ""
  loc <- if (!is.na(p$in_locality)) q(p$in_locality) else "NULL"
  pc <- if (!is.na(p$in_postcode)) as.integer(p$in_postcode) else NA_integer_
  if (how == "street") {
    where <- c(if (!is.na(p$in_locality)) sprintf("g.locality_name = %s", loc), if (!is.na(pc)) sprintf("g.postcode = %d", pc))
    if (!length(where)) return(none)
    filter <- sprintf("AND (%s)", paste(where, collapse = " OR "))
    pick <- ""
    order <- sprintf("k.in_suburb DESC, %s, k.flat_number IS NOT NULL, k.number_first, k.address_label",
                     if (!is.na(n)) sprintf("abs(coalesce(k.number_first, 99999) - %d)", as.integer(n)) else "k.number_first")
    basis <- "nearby_number"
    level <- "STREET"
  } else {
    filter <- paste(if (!is.na(n)) sprintf("AND g.number_first = %d", as.integer(n)),
                    if (!is.na(p$in_state)) sprintf("AND g.state = %s", q(p$in_state)))
    # One address per suburb: a plain one (no unit, level or lot) if it has one.
    pick <- paste("QUALIFY row_number() OVER (PARTITION BY k.locality_name ORDER BY k.flat_number IS NOT NULL,",
                  "k.level_number IS NOT NULL, k.number_first IS NULL, k.number_first, k.address_detail_pid) = 1")
    order <- sprintf("%s, k.locality_name", if (!is.na(pc)) sprintf("k.postcode IS DISTINCT FROM %d", pc) else "k.postcode")
    basis <- "other_suburb"
    level <- if (!is.na(n)) "ADDRESS" else "STREET"
  }
  sql <- sprintf(paste(
    "WITH g AS (SELECT g.*, %s AS akey, %s AS is_alias FROM gnaf_addresses g WHERE g.street_name = %s %s %s),",
    "k AS (SELECT * EXCLUDE (akey, is_alias), bool_or(locality_name = %s) OVER (PARTITION BY akey) AS in_suburb FROM g",
    "  QUALIFY row_number() OVER (PARTITION BY akey ORDER BY locality_name IS NOT DISTINCT FROM %s DESC, is_alias,",
    "  address_detail_pid) = 1)",
    "SELECT * EXCLUDE (in_suburb) FROM k %s ORDER BY %s LIMIT %d"),
    key, alias, q(street), type, filter, loc, loc, pick, order, as.integer(candidates))
  x <- data.table::as.data.table(DBI::dbGetQuery(con, sql))
  if (!nrow(x)) return(none)
  x[, `:=`(input_id = 1L, input_raw = text, match_rank = seq_len(.N), matched = TRUE, match_status = "matched",
           match_basis = basis, match_level = level, confidence = NA_integer_, status = NA_character_,
           action = "review")]
  x[]
}

# Show a row the candidates of another of its runs (an earlier search, or
# geocoding).
.project_use_run <- function(project, row, run_id) {
  .project_writable(project)
  ok <- DBI::dbGetQuery(project$con, sprintf("SELECT 1 FROM candidates WHERE gnafr_row = %d AND run_id = %d LIMIT 1",
                                            as.integer(row), as.integer(run_id)))
  if (!nrow(ok)) stop(sprintf("Row %d has no candidates from run %d.", row, run_id), call. = FALSE)
  .project_update_best(project$con, run_id, "search", as.integer(row))
  invisible(TRUE)
}

# The runs a row has candidates from, newest first.
.project_row_runs <- function(con, row) {
  DBI::dbGetQuery(con, sprintf(paste(
    "SELECT r.run_id, r.pass, r.options, r.started_at, count(*) FILTER (WHERE c.matched) AS n",
    "FROM candidates c JOIN runs r USING (run_id) WHERE c.gnafr_row = %d GROUP BY ALL ORDER BY r.run_id DESC"),
    as.integer(row)))
}

# ---- Decisions ---------------------------------------------------------------

#' @rdname gnaf_project
#' @export
gnaf_project_decide <- function(project, rows, decision = .PROJECT_DECISIONS, rank = 1L, reason = NULL,
                                note = NULL, who = .project_who(), point = NULL, label = NULL) {
  .project_writable(project)
  decision <- match.arg(decision)
  rows <- unique(as.integer(rows))
  if (!length(rows) || anyNA(rows)) stop("'rows' must be gnafr_row numbers.", call. = FALSE)
  # Several rows at once are one step, so one undo takes them all back.
  bulk_id <- if (length(rows) > 1L) .project_next_bulk(project$con) else NA_integer_
  .project_decide(project, rows, decision, rank, reason, note, who, bulk_id, point, label)
}

.project_next_bulk <- function(con) {
  as.integer(DBI::dbGetQuery(con, "SELECT coalesce(max(bulk_id), 0) + 1 AS id FROM decisions")$id)
}

.project_decide <- function(project, rows, decision, rank = 1L, reason = NULL, note = NULL, who = .project_who(),
                            bulk_id = NA_integer_, point = NULL, label = NULL) {
  con <- project$con
  duckdb::duckdb_register(con, "project_rows", data.frame(gnafr_row = rows))
  on.exit(duckdb::duckdb_unregister(con, "project_rows"))
  known <- DBI::dbGetQuery(con, "SELECT gnafr_row FROM input SEMI JOIN project_rows USING (gnafr_row)")$gnafr_row
  if (length(missing <- setdiff(rows, known))) stop("No such row: ", paste(utils::head(missing, 5L), collapse = ", "),
                                                    call. = FALSE)
  now <- .project_states(con, rows)
  new <- data.table::copy(now)
  if (decision == "accept") {
    rank <- .as_positive_integer(rank, "rank")
    pick <- data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste(
      "SELECT c.gnafr_row, c.run_id, c.match_rank, c.address_detail_pid, c.address_label, c.longitude, c.latitude, %s AS action,",
      "%s AS confidence, r.pass AS pick_pass, %s AS pick_searched",
      "FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row AND b.run_id = c.run_id JOIN runs r ON r.run_id = c.run_id",
      "SEMI JOIN project_rows p ON p.gnafr_row = c.gnafr_row WHERE c.matched AND c.match_rank = %d"),
      .project_cand_col(con, "action", "VARCHAR"), .project_cand_col(con, "confidence", "DOUBLE"),
      .project_cand_col(con, "input_raw", "VARCHAR"), rank)))
    if (length(lost <- setdiff(rows, pick$gnafr_row)))
      stop(sprintf("Row %s has no candidate %d to accept.", paste(utils::head(lost, 5L), collapse = ", "), rank),
           call. = FALSE)
    new <- merge(new[, setdiff(names(new), setdiff(names(pick), "gnafr_row")), with = FALSE], pick, by = "gnafr_row")
    # A candidate found by searching again is an edit: the text searched is kept.
    searched <- new$pick_pass %in% "search"
    data.table::set(new, j = "outcome", value = ifelse(searched, "edited", if (rank == 1L) "accepted" else "chosen"))
    data.table::set(new, j = "edited_text", value = ifelse(searched, new$pick_searched, NA_character_))
    new[, c("pick_pass", "pick_searched") := NULL]
    new[, reason := NA_character_]
  } else if (decision == "cant_geocode") {
    for (k in c("run_id", "match_rank", "address_detail_pid", "address_label", "longitude", "latitude", "action",
                "confidence")) data.table::set(new, j = k, value = .PROJECT_BLANK[[k]])
    new[, outcome := "cant_geocode"]
    new[, edited_text := NA_character_]
    data.table::set(new, j = "reason", value = if (length(reason) && nzchar(reason)) as.character(reason) else NA_character_)
  } else if (decision == "manual") {
    point <- suppressWarnings(as.numeric(point))
    if (length(point) != 2L || !all(is.finite(point)) || abs(point[1L]) > 180 || abs(point[2L]) > 90)
      stop("'point' must be the longitude and latitude, e.g. c(153.02, -27.47).", call. = FALSE)
    for (k in c("run_id", "match_rank", "address_detail_pid", "action", "confidence", "reason", "edited_text"))
      data.table::set(new, j = k, value = .PROJECT_BLANK[[k]])
    new[, `:=`(outcome = "manual", longitude = point[1L], latitude = point[2L])]
    data.table::set(new, j = "address_label", value = if (length(label) && !is.na(label) && nzchar(label))
      as.character(label) else NA_character_)
  } else if (decision == "clear") {
    for (k in c("outcome", "run_id", "match_rank", "address_detail_pid", "address_label", "longitude", "latitude",
                "action", "confidence", "reason", "edited_text")) data.table::set(new, j = k, value = .PROJECT_BLANK[[k]])
  } else if (decision %in% c("flag", "unflag")) {
    new[, flagged := decision == "flag"]
  } else if (decision %in% c("exclude", "include")) {
    new[, included := decision == "include"]
  }
  if (!is.null(note) || decision == "note")
    data.table::set(new, j = "note", value = if (length(note) && nzchar(note)) as.character(note) else NA_character_)
  .project_log(con, new, decision, who, bulk_id)
}

.project_cand_col <- function(con, k, type) {
  have <- DBI::dbGetQuery(con, "SELECT column_name FROM information_schema.columns WHERE table_name = 'candidates'")$column_name
  if (k %in% have) sprintf("CAST(c.%s AS %s)", .project_q(k), type) else sprintf("CAST(NULL AS %s)", type)
}

# Each row's state now: its latest decision, or the blank state.
.project_states <- function(con, rows) {
  cols <- names(.PROJECT_BLANK)
  got <- data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste(
    "SELECT gnafr_row, %s FROM decisions SEMI JOIN project_rows USING (gnafr_row)",
    "QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1"),
    paste(cols, collapse = ", "))))
  blank <- data.table::as.data.table(c(list(gnafr_row = setdiff(rows, got$gnafr_row)), .PROJECT_BLANK))
  if (!nrow(blank)) blank <- blank[0L]
  out <- data.table::rbindlist(list(got, blank), use.names = TRUE)
  out[match(rows, out$gnafr_row)]
}

.project_log <- function(con, states, step, who, bulk_id = NA_integer_, undoes = NA_integer_) {
  first <- as.integer(DBI::dbGetQuery(con, "SELECT coalesce(max(decision_id), 0) + 1 AS id FROM decisions")$id)
  ids <- seq.int(first, length.out = nrow(states))
  rows <- data.table::copy(states)
  rows[, `:=`(decision_id = ids, made_at = Sys.time(), who = who, step = step, bulk_id = as.integer(bulk_id),
              undoes = as.integer(undoes))]
  .project_append(con, "decisions", rows)
  invisible(ids)
}

#' @rdname gnaf_project
#' @export
gnaf_project_undo <- function(project, who = .project_who()) {
  .project_writable(project)
  con <- project$con
  target <- DBI::dbGetQuery(con, paste(
    "SELECT decision_id, bulk_id FROM decisions WHERE step <> 'undo'",
    "AND decision_id NOT IN (SELECT undoes FROM decisions WHERE undoes IS NOT NULL)",
    "ORDER BY decision_id DESC LIMIT 1"))
  if (!nrow(target)) return(invisible(integer()))
  group <- if (is.na(target$bulk_id)) target["decision_id"] else DBI::dbGetQuery(con, paste(
    "SELECT decision_id FROM decisions WHERE bulk_id = ? AND step <> 'undo'",
    "AND decision_id NOT IN (SELECT undoes FROM decisions WHERE undoes IS NOT NULL)"), params = list(target$bulk_id))
  # Each row goes back to its state just before the decision taken back: the
  # row's latest earlier entry, or the blank state when there is none.
  back <- data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste(
    "SELECT d.decision_id AS undone, d.gnafr_row, e.decision_id AS earlier, %s",
    "FROM (SELECT * FROM decisions WHERE decision_id IN (%s)) d",
    "ASOF LEFT JOIN decisions e ON e.gnafr_row = d.gnafr_row AND d.decision_id > e.decision_id",
    "ORDER BY d.decision_id"),
    paste(paste0("e.", names(.PROJECT_BLANK)), collapse = ", "), paste(group$decision_id, collapse = ", "))))
  fresh <- is.na(back$earlier)
  for (k in names(.PROJECT_BLANK)) if (any(fresh)) {
    v <- back[[k]]
    v[fresh] <- .PROJECT_BLANK[[k]]
    data.table::set(back, j = k, value = v)
  }
  .project_log(con, back[, c("gnafr_row", names(.PROJECT_BLANK)), with = FALSE], "undo", who, undoes = back$undone)
  invisible(back$gnafr_row)
}

#' @rdname gnaf_project
#' @export
gnaf_project_decisions <- function(project, rows = NULL) {
  .project_check(project)
  where <- if (length(rows)) sprintf("WHERE gnafr_row IN (%s)", paste(as.integer(rows), collapse = ", ")) else ""
  data.table::as.data.table(DBI::dbGetQuery(project$con, sprintf(
    "SELECT * FROM decisions %s ORDER BY decision_id", where)))
}

# ---- Groups and bulk decisions -------------------------------------------------

.PROJECT_GROUPS <- c("Same written address" = "text", "Same kind of tie" = "tie", "Same street and suburb" = "street")

# The address a candidate stands for: aliases of one principal are one address,
# as in the matcher's own tie check.
.project_address_key_sql <- function(con, alias = "c") {
  col <- function(k) .project_cand_col(con, k, "VARCHAR")
  if (!all(c("alias_type", "principal_pid") %in%
           DBI::dbGetQuery(con, "SELECT column_name FROM information_schema.columns WHERE table_name = 'candidates'")$column_name))
    return(sprintf("%s.address_detail_pid", alias))
  sprintf(paste("CASE WHEN %1$s.alias_type IS NOT NULL AND %1$s.alias_type <> 'street_only' AND",
                "nullif(%1$s.principal_pid, '') IS NOT NULL THEN %1$s.principal_pid ELSE %1$s.address_detail_pid END"), alias)
}

# Each row's group key and a label to show, for the rows that have one. `text`:
# the address as written, tidied. `tie`: what the tied or close candidates
# disagree on, and where. `street`: the best candidate's street, suburb and
# match level.
.project_group_sql <- function(con, by = .PROJECT_GROUPS) {
  by <- match.arg(by, .PROJECT_GROUPS)
  col <- function(k, type = "VARCHAR") .project_cand_col(con, k, type)
  street <- sprintf("trim(concat_ws(' ', %s, %s, %s))", col("street_name"), col("street_type"), col("street_suffix"))
  switch(by,
    text = paste(
      "SELECT gnafr_row, key, key AS label FROM (SELECT gnafr_row,",
      "  trim(regexp_replace(upper(coalesce(input_raw, '')), '[^A-Z0-9/]+', ' ', 'g')) AS key FROM best) WHERE key <> ''"),
    street = sprintf(paste(
      "SELECT b.gnafr_row, concat_ws(' | ', %1$s, %2$s, b.match_level) AS key,",
      "  concat(%1$s, ', ', %2$s, ' · ', coalesce(b.match_level, '')) AS label",
      "FROM best b JOIN candidates c ON c.gnafr_row = b.gnafr_row AND c.run_id = b.run_id AND c.match_rank = 1",
      "WHERE b.matched AND %1$s <> ''"), street, col("locality_name")),
    tie = sprintf(paste(
      "WITH r AS (SELECT c.gnafr_row, %1$s AS street, %2$s AS locality, %3$s AS addr,",
      "    concat_ws('-', %4$s, %5$s) AS number, %6$s AS unit",
      "  FROM best b JOIN candidates c ON c.gnafr_row = b.gnafr_row AND c.run_id = b.run_id",
      "  WHERE b.matched AND b.status IN ('tied', 'ambiguous') AND c.matched AND %7$s > b.confidence - %8$d),",
      "g AS (SELECT gnafr_row, count(DISTINCT addr) AS n,",
      "    count(DISTINCT street) AS n_street, count(DISTINCT locality) AS n_loc,",
      "    count(DISTINCT number) AS n_number, count(DISTINCT unit) AS n_unit,",
      "    string_agg(DISTINCT street, ' or ' ORDER BY street) AS streets,",
      "    string_agg(DISTINCT locality, ' or ' ORDER BY locality) AS localities FROM r GROUP BY 1)",
      "SELECT gnafr_row, label AS key, label FROM (SELECT gnafr_row, CASE",
      "  WHEN n_street > 1 THEN concat('Street: ', streets, ' (', localities, ')')",
      "  WHEN n_loc > 1 THEN concat(streets, ': ', localities)",
      "  WHEN n_number > 1 THEN concat(streets, ', ', localities, ': house number')",
      "  WHEN n_unit > 1 THEN concat(streets, ', ', localities, ': unit')",
      "  ELSE concat(streets, ', ', localities, ': same address twice') END AS label FROM g WHERE n > 1)"),
      street, col("locality_name"), .project_address_key_sql(con), col("number_first"), col("number_last"),
      col("flat_number"), col("confidence", "DOUBLE"), as.integer(.LADDER$ambiguous_gap)))
}

#' @rdname gnaf_project
#' @param by How rows are grouped: `"text"` (the same written address),
#'   `"tie"` (the same kind of tie: the tied candidates differ in the same way,
#'   on the same street) or `"street"` (the same street, suburb and match
#'   level).
#' @param todo Count only rows that need a review and have no decision yet.
#' @export
gnaf_project_groups <- function(project, by = c("text", "tie", "street"), todo = TRUE) {
  .project_check(project)
  by <- match.arg(by)
  con <- project$con
  data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste(
    "WITH g AS (%s), d AS (SELECT gnafr_row, outcome FROM decisions",
    "  QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1)",
    "SELECT g.key, any_value(g.label) AS label, count(*) AS rows,",
    "  count(*) FILTER (WHERE b.in_queue AND d.outcome IS NULL) AS to_review,",
    "  min(g.gnafr_row) AS first_row",
    "FROM g JOIN best b USING (gnafr_row) LEFT JOIN d USING (gnafr_row)",
    "GROUP BY g.key HAVING count(*) > 1 %s ORDER BY %s DESC, rows DESC, key"),
    .project_group_sql(con, by), if (isTRUE(todo)) "AND count(*) FILTER (WHERE b.in_queue AND d.outcome IS NULL) > 0" else "",
    if (isTRUE(todo)) "to_review" else "rows")))
}

#' @rdname gnaf_project
#' @param row One `gnafr_row`: the row to search for, or whose decision is
#'   copied.
#' @param apply `FALSE` (the default) only shows what would change; `TRUE`
#'   records it, as one step that [gnaf_project_undo()] takes back at once.
#' @details `gnaf_project_bulk()` copies one row's decision to the other rows
#'   in its group (`by`). For an accepted or chosen address, each row gets the
#'   candidate that is the same address (the same G-NAF ID, or another record
#'   of it); failing that, its only candidate in the same suburb. Rows with
#'   neither are left alone and say why. "Can't geocode" is copied with its
#'   reason.
#' @export
gnaf_project_bulk <- function(project, row, by = c("text", "tie", "street"), overwrite = FALSE, apply = FALSE,
                              who = .project_who()) {
  .project_check(project)
  by <- match.arg(by)
  con <- project$con
  row <- as.integer(row)
  if (length(row) != 1L || is.na(row)) stop("'row' must be one gnafr_row number.", call. = FALSE)
  duckdb::duckdb_register(con, "project_rows", data.frame(gnafr_row = row))
  src <- .project_states(con, row)
  duckdb::duckdb_unregister(con, "project_rows")
  outcome <- src$outcome
  if (!isTRUE(outcome %in% c("accepted", "chosen", "edited", "cant_geocode")))
    stop(sprintf("Row %d has no decision to copy: accept, choose or mark it can't geocode first.", row), call. = FALSE)
  groups <- .project_group_sql(con, by)
  key <- DBI::dbGetQuery(con, sprintf("SELECT key FROM (%s) WHERE gnafr_row = %d", groups, row))$key
  empty <- data.table::data.table(gnafr_row = integer(), input_raw = character(), now = character(),
                                  by_hand = logical(), rank = integer(), address_label = character(),
                                  how = character(), change = logical())
  if (!length(key)) return(empty)
  key_sql <- DBI::dbQuoteString(con, key)
  col <- function(k, type = "VARCHAR") .project_cand_col(con, k, type)
  akey <- .project_address_key_sql(con)
  targets <- sprintf(paste(
    "SELECT g.gnafr_row FROM (%s) g WHERE g.key = %s AND g.gnafr_row <> %d"), groups, key_sql, row)
  if (outcome == "cant_geocode") {
    pick <- DBI::dbGetQuery(con, sprintf(paste(
      "SELECT t.gnafr_row, b.input_raw, NULL::INTEGER AS rank, NULL::VARCHAR AS address_label,",
      "  NULL::VARCHAR AS pid, 'can''t geocode' AS how FROM (%s) t JOIN best b USING (gnafr_row)"), targets))
  } else {
    chosen <- DBI::dbGetQuery(con, sprintf(paste(
      "SELECT c.address_detail_pid, %s AS akey, %s AS locality FROM candidates c",
      "WHERE c.gnafr_row = %d AND c.run_id = %d AND c.match_rank = %d"),
      akey, col("locality_name"), row, as.integer(src$run_id), as.integer(src$match_rank)))
    if (!nrow(chosen)) stop(sprintf("Row %d's chosen candidate is no longer in the project.", row), call. = FALSE)
    pid <- DBI::dbQuoteString(con, chosen$address_detail_pid[1L])
    ak <- DBI::dbQuoteString(con, .app_na(chosen$akey[1L], chosen$address_detail_pid[1L]))
    loc <- .app_na(chosen$locality[1L], "")
    pick <- DBI::dbGetQuery(con, sprintf(paste(
      "WITH c AS (SELECT c.gnafr_row, c.match_rank, c.address_label, c.address_detail_pid, %1$s AS akey, %2$s AS locality",
      "  FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row AND b.run_id = c.run_id",
      "  WHERE c.matched AND c.gnafr_row IN (%3$s)),",
      "same AS (SELECT gnafr_row, min(match_rank) AS rank, arg_min(address_label, match_rank) AS label,",
      "  arg_min(address_detail_pid, match_rank) AS pid FROM c WHERE address_detail_pid = %4$s OR akey = %5$s GROUP BY 1),",
      "sub AS (SELECT gnafr_row, count(DISTINCT akey) AS n, min(match_rank) AS rank,",
      "  arg_min(address_label, match_rank) AS label, arg_min(address_detail_pid, match_rank) AS pid",
      "  FROM c WHERE locality = %6$s GROUP BY 1)",
      "SELECT t.gnafr_row, b.input_raw,",
      "  coalesce(same.rank, CASE WHEN sub.n = 1 THEN sub.rank END) AS rank,",
      "  coalesce(same.label, CASE WHEN sub.n = 1 THEN sub.label END) AS address_label,",
      "  coalesce(same.pid, CASE WHEN sub.n = 1 THEN sub.pid END) AS pid,",
      "  CASE WHEN same.rank IS NOT NULL THEN 'same address' WHEN sub.n = 1 THEN 'only candidate in the same suburb'",
      "       WHEN sub.n > 1 THEN concat('more than one candidate in ', %6$s)",
      "       ELSE concat('no candidate in ', %6$s) END AS how",
      "FROM (%3$s) t JOIN best b USING (gnafr_row) LEFT JOIN same USING (gnafr_row) LEFT JOIN sub USING (gnafr_row)"),
      akey, col("locality_name"), targets, pid, ak, DBI::dbQuoteString(con, loc)))
  }
  pick <- data.table::as.data.table(pick)
  if (!nrow(pick)) return(empty)
  duckdb::duckdb_register(con, "project_rows", data.frame(gnafr_row = pick$gnafr_row))
  st <- .project_states(con, pick$gnafr_row)
  queue <- DBI::dbGetQuery(con, "SELECT gnafr_row, in_queue FROM best SEMI JOIN project_rows USING (gnafr_row)")
  duckdb::duckdb_unregister(con, "project_rows")
  in_queue <- queue$in_queue[match(pick$gnafr_row, queue$gnafr_row)] %in% TRUE
  data.table::set(pick, j = "by_hand", value = !is.na(st$outcome))
  data.table::set(pick, j = "now", value = data.table::fifelse(!is.na(st$outcome), st$outcome,
                                                              data.table::fifelse(in_queue, "not_reviewed", "automatic")))
  same_already <- if (outcome == "cant_geocode") st$outcome %in% "cant_geocode"
                  else st$outcome %in% c("accepted", "chosen", "edited") & !is.na(pick$pid) & st$address_detail_pid %in% pick$pid &
                       st$address_detail_pid == pick$pid
  same_already[is.na(same_already)] <- FALSE
  can <- outcome == "cant_geocode" | !is.na(pick$rank)
  pick[, change := can & (overwrite | !by_hand) & !same_already]
  pick[!can, change := FALSE]
  pick[by_hand & !overwrite & can & !same_already, how := paste(how, "(decided by hand, left alone)")]
  pick[same_already, how := "already the same"]
  data.table::setcolorder(pick, names(empty))
  data.table::setorder(pick, -change, gnafr_row)
  if (!isTRUE(apply)) return(pick[])
  .project_writable(project)
  todo <- pick[change == TRUE]
  if (!nrow(todo)) return(invisible(pick[]))
  bulk_id <- .project_next_bulk(con)
  DBI::dbWithTransaction(con, {
    if (outcome == "cant_geocode") {
      .project_decide(project, todo$gnafr_row, "cant_geocode", reason = src$reason, who = who, bulk_id = bulk_id)
    } else for (k in unique(todo$rank)) {
      .project_decide(project, todo[rank == k]$gnafr_row, "accept", rank = k, who = who, bulk_id = bulk_id)
    }
  })
  data.table::setattr(pick, "bulk_id", bulk_id)
  invisible(pick[])
}

# The candidates close enough to the best to put it in doubt (other addresses
# within the matcher's gap), and what separates them, for the record panel.
.project_rivals <- function(cands) {
  m <- cands[matched %in% TRUE]
  if (nrow(m) < 2L || !"confidence" %in% names(m)) return(NULL)
  data.table::setorder(m, match_rank)
  akey <- m$address_detail_pid
  if (all(c("alias_type", "principal_pid") %in% names(m))) {
    alias <- !is.na(m$alias_type) & m$alias_type != "street_only" & !is.na(m$principal_pid) & nzchar(m$principal_pid)
    akey[alias] <- m$principal_pid[alias]
  }
  top <- suppressWarnings(as.numeric(m$confidence[1L]))
  if (!is.finite(top)) return(NULL)
  keep <- suppressWarnings(as.numeric(m$confidence)) > top - .LADDER$ambiguous_gap & !duplicated(akey)
  r <- m[keep]
  if (nrow(r) < 2L) return(NULL)
  v <- function(k) if (k %in% names(r)) as.character(r[[k]]) else rep(NA_character_, nrow(r))
  parts <- list(
    suburb = v("locality_name"),
    street = trimws(paste(.app_na(v("street_name"), ""), .app_na(v("street_type"), ""), .app_na(v("street_suffix"), ""))),
    "house number" = paste(.app_na(v("number_first"), ""), .app_na(v("number_last"), "")),
    unit = paste(.app_na(v("flat_type"), ""), .app_na(v("flat_number"), "")),
    level = .app_na(v("level_number"), ""),
    postcode = v("postcode"),
    building = .app_na(v("building_name"), ""),
    lot = .app_na(v("lot_number"), ""))
  # Boundary layers the candidates carry (geocoded with geographies): a tie
  # that crosses a boundary matters for that layer.
  layers <- sub("_certain$", "", grep("_certain$", names(r), value = TRUE))
  layers <- layers[paste0(layers, "_code") %in% names(r)]
  for (l in layers) parts[[l]] <- .app_na(v(paste0(l, "_code")), "")
  differs <- names(parts)[vapply(parts, function(x) length(unique(x)) > 1L, logical(1))]
  shown <- lapply(parts[differs], function(x) unique(trimws(x)))
  lng <- suppressWarnings(as.numeric(r$longitude))
  lat <- suppressWarnings(as.numeric(r$latitude))
  ok <- is.finite(lng) & is.finite(lat)
  metres <- if (sum(ok) >= 2L) {
    p <- cbind(lng[ok], lat[ok]) * pi / 180
    d <- outer(seq_len(nrow(p)), seq_len(nrow(p)), function(i, j) {
      a <- sin((p[j, 2] - p[i, 2]) / 2)^2 + cos(p[i, 2]) * cos(p[j, 2]) * sin((p[j, 1] - p[i, 1]) / 2)^2
      2 * 6371008.8 * asin(pmin(1, sqrt(a)))
    })
    max(d)
  } else NA_real_
  list(ranks = r$match_rank, tied = length(unique(r$confidence)) == 1L, confidence = top,
       differs = differs, values = shown, metres = metres, layers = intersect(differs, layers))
}

# ---- Progress and output -----------------------------------------------------

#' @rdname gnaf_project
#' @export
gnaf_project_progress <- function(project) {
  .project_check(project)
  q <- DBI::dbGetQuery(project$con, paste(
    "WITH d AS (SELECT * FROM decisions QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1)",
    "SELECT (SELECT count(*) FROM input) AS rows,",
    "  count(b.gnafr_row) AS geocoded,",
    "  count(*) FILTER (WHERE b.in_queue) AS queue,",
    "  count(*) FILTER (WHERE b.in_queue AND d.outcome IS NOT NULL) AS reviewed,",
    "  count(*) FILTER (WHERE d.outcome IS NOT NULL) AS decided,",
    "  count(*) FILTER (WHERE d.flagged) AS flagged,",
    "  count(*) FILTER (WHERE NOT d.included) AS excluded,",
    "  count(*) FILTER (WHERE b.in_queue AND b.run_id IN",
    "    (SELECT run_id FROM runs WHERE pass <> 'best')) AS with_candidates,",
    "  count(*) FILTER (WHERE b.gnafr_row IS NOT NULL AND d.outcome IS NULL) AS undecided",
    "FROM best b FULL JOIN d USING (gnafr_row)"))
  out <- lapply(as.list(q), as.numeric)
  out$to_geocode <- out$rows - out$geocoded
  out$to_fetch <- out$queue - out$with_candidates
  out
}

# Boundary layers the project's candidates carry (geocoded with geographies):
# those with code, name and certain columns.
.project_layers <- function(con) {
  have <- DBI::dbGetQuery(con, "SELECT column_name FROM information_schema.columns WHERE table_name = 'candidates'")$column_name
  geo <- sub("_certain$", "", grep("_certain$", have, value = TRUE))
  geo[paste0(geo, "_code") %in% have & paste0(geo, "_name") %in% have]
}

# Per row that needs a review: for each layer, whether its best match and the
# candidates close to it (within the close-call gap) fall in different areas
# (`<layer>_split`), and whether any layer does (`split`). A candidate in no
# area differs from one in an area. NULL when the project has no layers.
.project_split_sql <- function(con, layers = .project_layers(con)) {
  if (!length(layers)) return(NULL)
  qi <- function(k) as.character(DBI::dbQuoteIdentifier(con, k))
  each <- sprintf("count(DISTINCT coalesce(c.%s, '')) > 1", qi(paste0(layers, "_code")))
  paste0("SELECT c.gnafr_row, ", paste(sprintf("%s AS %s", each, qi(paste0(layers, "_split"))), collapse = ", "),
         ", ", paste(each, collapse = " OR "), " AS split",
         " FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row AND b.run_id = c.run_id",
         " WHERE c.matched AND b.in_queue AND c.confidence > b.confidence - ", .LADDER$ambiguous_gap, " GROUP BY 1")
}

# The SQL behind gnaf_project_result(): every input row, in order.
.project_result_sql <- function(con, cols = .GNAF_OUTPUT_COLUMNS, excluded = TRUE) {
  have <- DBI::dbGetQuery(con, "SELECT column_name FROM information_schema.columns WHERE table_name = 'candidates'")$column_name
  select <- .gnaf_output_select(cols, have)
  # A row that can't be geocoded keeps its row, with no match.
  select <- sub("^(.*) AS (\"[^\"]+\")$", "CASE WHEN p.blank THEN NULL ELSE \\1 END AS \\2", select)
  # A point placed by hand has its point and label, and no G-NAF match.
  for (k in c("address_label", "latitude", "longitude")) {
    i <- endsWith(select, sprintf("AS \"gnafr_%s\"", k))
    select[i] <- sub("CASE WHEN p.blank", sprintf("CASE WHEN d.outcome = 'manual' THEN d.%s WHEN p.blank", k), select[i],
                     fixed = TRUE)
  }
  # Boundary layers the project was geocoded with: each layer's code, name
  # and whether it is certain. A tie or close call nobody has decided whose
  # candidates fall in different areas is not certain for that layer.
  geo <- sub("_certain$", "", grep("_certain$", have, value = TRUE))
  geo <- geo[paste0(geo, "_code") %in% have & paste0(geo, "_name") %in% have]
  select <- select[!sub(".* AS \"gnafr_(.*)\"$", "\\1", select) %in% c(paste0(geo, "_code"), paste0(geo, "_name"),
                                                                       paste0(geo, "_certain"))]
  qi <- function(k) as.character(DBI::dbQuoteIdentifier(con, k))
  geo_select <- unlist(lapply(geo, function(g) c(
    sprintf("CASE WHEN p.blank THEN NULL ELSE m.%s END AS %s", qi(paste0(g, "_code")), qi(paste0("gnafr_", g, "_code"))),
    sprintf("CASE WHEN p.blank THEN NULL ELSE m.%s END AS %s", qi(paste0(g, "_name")), qi(paste0("gnafr_", g, "_name"))),
    sprintf("CASE WHEN p.blank THEN NULL WHEN d.outcome IS NULL AND coalesce(t.%s, FALSE) THEN FALSE ELSE m.%s END AS %s",
            qi(paste0(g, "_split")), qi(paste0(g, "_certain")), qi(paste0("gnafr_", g, "_certain"))))))
  select <- c(select, geo_select)
  ties <- if (length(geo)) paste0("t AS (", .project_split_sql(con, geo), "),")
  # A row shown a search's results but not decided keeps what the geocoding
  # found: a search result counts only once someone accepts it.
  searched <- nrow(DBI::dbGetQuery(con, "SELECT 1 FROM runs WHERE pass = 'search' LIMIT 1")) > 0L
  paste(
    "WITH d AS (SELECT * FROM decisions QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1),",
    ties,
    if (searched) paste(
      "g AS (SELECT gnafr_row, run_id, match_rank FROM candidates",
      "  WHERE run_id IN (SELECT run_id FROM runs WHERE pass <> 'search')",
      "  AND gnafr_row IN (SELECT gnafr_row FROM best WHERE run_id IN (SELECT run_id FROM runs WHERE pass = 'search'))",
      "  AND (match_rank = 1 OR match_rank IS NULL OR NOT matched)",
      "  QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY run_id DESC, matched DESC NULLS LAST, match_rank) = 1),"),
    "p AS (SELECT b.gnafr_row, b.in_queue,",
    "  CASE WHEN d.outcome IN ('accepted', 'chosen', 'edited') THEN d.run_id",
    if (searched) "  WHEN g.gnafr_row IS NOT NULL THEN g.run_id", "ELSE b.run_id END AS run_id,",
    "  CASE WHEN d.outcome IN ('accepted', 'chosen', 'edited') THEN d.match_rank",
    if (searched) "  WHEN g.gnafr_row IS NOT NULL THEN g.match_rank", "ELSE b.match_rank END AS match_rank,",
    "  coalesce(d.outcome IN ('cant_geocode', 'manual'), FALSE) AS blank",
    "  FROM best b LEFT JOIN d USING (gnafr_row)", if (searched) "LEFT JOIN g USING (gnafr_row)", ")",
    "SELECT i.* EXCLUDE (gnafr_row), i.gnafr_row", if (length(select)) paste0(", ", paste(select, collapse = ", ")), ",",
    "  CASE WHEN p.gnafr_row IS NULL THEN 'not_geocoded' WHEN d.outcome IS NOT NULL THEN d.outcome",
    "       WHEN p.in_queue THEN 'not_reviewed' ELSE 'automatic' END AS gnafr_decision,",
    "  d.reason AS gnafr_reason, d.edited_text AS gnafr_searched_for, d.note AS gnafr_note, coalesce(d.flagged, FALSE) AS gnafr_flagged,",
    "  coalesce(d.included, TRUE) AS gnafr_include, d.who AS gnafr_decided_by, d.made_at AS gnafr_decided_at",
    "FROM input i LEFT JOIN p USING (gnafr_row) LEFT JOIN d ON d.gnafr_row = i.gnafr_row",
    "LEFT JOIN candidates m ON m.gnafr_row = p.gnafr_row AND m.run_id = p.run_id",
    "  AND m.match_rank IS NOT DISTINCT FROM p.match_rank AND (m.matched OR p.match_rank IS NULL)",
    if (length(geo)) "LEFT JOIN t ON t.gnafr_row = i.gnafr_row",
    if (!isTRUE(excluded)) "WHERE coalesce(d.included, TRUE)",
    "ORDER BY i.gnafr_row")
}

#' @rdname gnaf_project
#' @export
gnaf_project_result <- function(project, cols = .GNAF_OUTPUT_COLUMNS, excluded = TRUE) {
  .project_check(project)
  data.table::as.data.table(DBI::dbGetQuery(project$con, .project_result_sql(project$con, cols, excluded)))
}

#' @rdname gnaf_project
#' @export
gnaf_project_export <- function(project, file, format = NULL, cols = .GNAF_OUTPUT_COLUMNS, excluded = TRUE,
                                log = FALSE) {
  .project_check(project)
  format <- format %||% tolower(tools::file_ext(file))
  if (!format %in% .GNAF_OUTPUT_FORMATS) stop("'format' must be csv, rds or parquet.", call. = FALSE)
  .gnaf_write_query(project$con, .project_result_sql(project$con, cols, excluded), file, format)
  out <- file
  if (isTRUE(log)) {
    log_file <- paste0(tools::file_path_sans_ext(file), "-decisions.", tools::file_ext(file) %||% format)
    .gnaf_write_query(project$con, "SELECT * FROM decisions ORDER BY decision_id", log_file, format)
    out <- c(out, log_file)
  }
  invisible(out)
}
