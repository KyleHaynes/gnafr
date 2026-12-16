# Batch matching. A batch on the app's own R process matches every input in one
# call. A background batch matches .APP_BATCH_CHUNK inputs at a time, so it can
# show progress, be cancelled between pieces, and keep memory in bounds. Each
# call writes one pair of Parquet files; only a finished job's directory is read
# by the tables, summary, map and downloads, so browsing the last batch is safe
# while the next one runs.

# Inputs per background piece, unless changed on the Settings page. Each call
# has a fixed cost of a few seconds, so pieces are large.
.APP_BATCH_CHUNK <- 100000L

# The inputs of a batch: one row per input, its address and its ID. A file
# (`mode = "csv"`, CSV or RDS) is read from `path` unless `data` holds it
# already; `address_col` and `pid_col` name its columns, and default to the
# ones picked last time for the same columns, or the best guess. The table
# read travels as attr(, "data"), for the download joined to the matches.
.app_batch_input <- function(mode, addresses, pids, path = NULL, address_col = NULL, pid_col = NULL,
                             data = NULL, name = NULL) {
  table <- NULL
  if (identical(mode, "csv")) {
    table <- data %||% .app_read_table(path, name %||% path)
    if (is.null(address_col) && is.null(pid_col)) {
      start <- .app_start_columns(table)
      address_col <- start$address
      pid_col <- start$pid
    }
    if (!nzchar(address_col %||% "") && !nzchar(pid_col %||% "")) stop(paste(
      "No column of addresses was found. Choose the address column (or an address ID column) under the file.",
      sprintf("The file's columns are %s.", paste0("\"", names(table), "\"", collapse = ", "))), call. = FALSE)
    inputs <- .app_table_inputs(table, address_col, pid_col)
    addresses <- inputs$address
    pids <- inputs$pid
  } else {
    lines <- function(x) strsplit(x %||% "", "\\r?\\n", perl = TRUE)[[1L]]
    addresses <- lines(addresses)
    pids <- lines(pids)
  }
  n <- max(length(addresses), length(pids))
  if (!n) stop("Enter an address or an address ID.")
  clean <- function(x) {
    x <- trimws(as.character(x))
    length(x) <- n
    x[!nzchar(x)] <- NA_character_
    x
  }
  rows <- data.table(address = clean(addresses), pid = clean(pids))
  if (all(is.na(rows$address) & is.na(rows$pid))) stop("Enter an address or an address ID.")
  .app_check_batch_addresses(rows$address, table, attr(table, "notes"),
                             if (nzchar(address_col %||% "")) address_col else "address")
  attr(rows, "notes") <- attr(table, "notes")
  attr(rows, "data") <- table
  if (!is.null(table)) attr(rows, "columns") <- list(address = address_col %||% "", pid = pid_col %||% "")
  rows
}

.app_match_batch <- function(con, writer, rows, options, directory, start = 1L) {
  end <- start + nrow(rows) - 1L
  args <- c(list(addresses = rows$address, con = con), options)
  if (any(!is.na(rows$pid))) args$address_detail_pid <- rows$pid
  result <- .gnaf_prepare_app_results(.app_with_lookups(options, do.call(gnaf_match, args)))
  parsed <- address_parse(rows$address, normalize = options$normalize %||% TRUE)
  write_part <- function(x, name) {
    if (start > 1L) x[, input_id := input_id + start - 1L]
    file <- file.path(directory, sprintf("%s-%09d.parquet", name, end))
    # A private connection, so a borrowed read-only lookup works too.
    duckdb::duckdb_register(writer, "part", as.data.frame(x), overwrite = TRUE)
    DBI::dbExecute(writer, sprintf("COPY part TO %s (FORMAT PARQUET)", .sql_string(file)))
  }
  on.exit(try(duckdb::duckdb_unregister(writer, "part"), silent = TRUE))
  file.create(file.path(directory, sprintf("stage-save-%09d", end)))
  write_part(parsed, "parsed")
  write_part(result, "matches")
  sum(result$matched %in% TRUE & result$match_rank %in% 1L)
}

.app_batch_worker <- function(path, rows, options, directory, read_only = FALSE,
                              chunk = .APP_BATCH_CHUNK) {
  con <- gnaf_connect(path, read_only = read_only)
  on.exit(gnaf_disconnect(con))
  writer <- gnaf_connect(":memory:")
  on.exit(gnaf_disconnect(writer, shutdown = FALSE), add = TRUE)
  matched <- 0L
  for (start in seq.int(1L, nrow(rows), by = chunk)) {
    end <- min(start + chunk - 1L, nrow(rows))
    file.create(file.path(directory, sprintf("stage-match-%09d", end)))
    matched <- matched + .app_match_batch(con, writer, rows[start:end], options, directory, start)
    # The app reads these marks for its progress bar.
    file.create(file.path(directory, sprintf("done-%09d", end)))
  }
  matched
}

# What a background batch is doing, for the status line: the worker leaves a
# mark as it starts matching a piece and as it starts saving it.
.app_stage_text <- function(directory, done, total) {
  marks <- list.files(directory, "^stage-")
  current <- marks[as.integer(sub("^stage-[a-z]+-", "", marks)) > done]
  so_far <- sprintf("%s of %s inputs done.", format(done, big.mark = ",", trim = TRUE),
                    format(total, big.mark = ",", trim = TRUE))
  if (any(startsWith(current, "stage-save"))) return(paste("Saving results.", so_far))
  if (length(current)) return(paste("Matching.", so_far))
  if (done == 0L) return(sprintf("Starting R in the background and opening the database, to match %s %s.",
                                 format(total, big.mark = ",", trim = TRUE), if (total == 1L) "input" else "inputs"))
  so_far
}

# Earlier DuckDB versions lack the connection-count table function. The
# process boundary is safe only when this is the last open connection.
.app_exclusive_connection <- function(con) {
  tryCatch(DBI::dbGetQuery(con, "SELECT * FROM duckdb_connection_count()")[[1L]] == 1,
           error = function(e) FALSE)
}

.app_start_worker <- function(path, rows, options, directory, read_only = FALSE,
                              chunk = .APP_BATCH_CHUNK) {
  # callr starts a clean R session. Resolve the same installed package (or
  # source checkout when launched through load_all) used by this Shiny app.
  pkg <- getNamespaceInfo(asNamespace("gnafr"), "path")
  callr::r_bg(function(pkg, path, rows, options, directory, read_only, chunk) {
    if (file.exists(file.path(pkg, "Meta", "package.rds"))) {
      loadNamespace("gnafr", lib.loc = dirname(pkg))
    } else {
      pkgload::load_all(pkg, quiet = TRUE)
    }
    worker <- utils::getFromNamespace(".app_batch_worker", "gnafr")
    worker(path, rows, options, directory, read_only, chunk)
  }, args = list(pkg, path, rows, options, directory, read_only, chunk),
  supervise = TRUE, stdout = if (isTRUE(options$verbose)) "" else NULL,
  stderr = if (isTRUE(options$verbose)) "" else NULL)
}

# The batch's own rows, saved beside its matches for the joined download. A
# pasted batch is its addresses and IDs. `.gnafr_row` is the input_id.
.app_save_batch_table <- function(writer, table, directory) {
  table <- data.table::copy(data.table::as.data.table(table))
  if (identical(names(table), c("address", "pid"))) {
    data.table::setnames(table, "pid", "address_detail_pid")
    keep <- names(table)[vapply(table, function(v) any(!is.na(v)), logical(1))]
    table <- table[, keep, with = FALSE]
  }
  data.table::set(table, j = ".gnafr_row", value = seq_len(nrow(table)))
  duckdb::duckdb_register(writer, "batch_input", as.data.frame(table), overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(writer, "batch_input"), silent = TRUE))
  DBI::dbExecute(writer, sprintf("COPY batch_input TO %s (FORMAT PARQUET)",
                                 .sql_string(file.path(directory, "input.parquet"))))
  invisible(TRUE)
}

# Every input row with the chosen match columns, in input order.
.app_joined_sql <- function(directory, cols, have) {
  select <- .gnaf_output_select(cols, have)
  sprintf("SELECT i.* EXCLUDE (\".gnafr_row\")%s FROM read_parquet(%s) i LEFT JOIN %s m ON m.input_id = i.\".gnafr_row\" ORDER BY i.\".gnafr_row\"",
          if (length(select)) paste0(", ", paste(select, collapse = ", ")) else "",
          .sql_string(file.path(directory, "input.parquet")), .app_best_sql(directory))
}

.app_records <- function(directory, table) {
  stopifnot(table %in% c("matches", "parsed"))
  sprintf("read_parquet(%s, union_by_name = true)",
          .sql_string(file.path(directory, paste0(table, "-*.parquet"))))
}

.app_page <- function(reader, directory, table, page, size, where = "", sort = NULL) {
  from <- paste(.app_records(directory, table), where)
  count <- as.numeric(DBI::dbGetQuery(reader, paste("SELECT count(*) AS n FROM", from))$n)
  pages <- max(1, ceiling(count / size))
  page <- min(max(1, page), pages)
  order <- if (table == "matches") "input_id, match_rank" else "input_id"
  if (!is.null(sort)) order <- paste(sort, order, sep = ", ")
  sql <- sprintf("SELECT * FROM %s ORDER BY %s LIMIT %d OFFSET %.0f",
                 from, order, size, (page - 1) * size)
  list(data = as.data.table(DBI::dbGetQuery(reader, sql)), page = page, pages = pages, rows = count)
}

# One row per input: its best candidate, or its unmatched row.
.app_best_sql <- function(directory) {
  sprintf("(SELECT * FROM %s WHERE match_rank = 1 OR match_rank IS NULL OR NOT matched)",
          .app_records(directory, "matches"))
}

# Counts for the summary: one entry per breakdown, each a named vector.
.app_batch_summary <- function(reader, directory) {
  best <- .app_best_sql(directory)
  fields <- names(DBI::dbGetQuery(reader, sprintf("SELECT * FROM %s LIMIT 0", .app_records(directory, "matches"))))
  q <- function(sql) DBI::dbGetQuery(reader, sql)
  count_by <- function(expr, where = "TRUE", order = NULL) {
    d <- q(sprintf("SELECT %s AS k, count(*) AS n FROM %s b WHERE %s GROUP BY 1 ORDER BY 2 DESC", expr, best, where))
    d <- d[!is.na(d$k), , drop = FALSE]
    v <- stats::setNames(as.numeric(d$n), d$k)
    if (!is.null(order)) v <- v[c(intersect(order, names(v)), setdiff(names(v), order))]
    v
  }
  totals <- q(sprintf("SELECT count(DISTINCT input_id) AS inputs, count(*) FILTER (WHERE matched) AS matched FROM %s b", best))
  out <- list(inputs = as.numeric(totals$inputs), matched = as.numeric(totals$matched), ladder = "action" %in% fields)
  out$match_status <- count_by("match_status", "NOT matched")
  out$match_basis <- count_by("match_basis", "matched", names(.APP_GLOSSARY$match_basis))
  if (out$ladder) {
    out$action <- count_by("CASE WHEN NOT matched THEN 'unmatched' ELSE action END", order = names(.APP_GLOSSARY$action))
    out$status <- count_by("status", "matched", names(.APP_GLOSSARY$status))
    out$match_level <- count_by("match_level", "matched", names(.LADDER$ceiling))
    out$band <- count_by(sprintf(paste0("CASE WHEN confidence >= %d THEN 'band95' WHEN confidence >= %d THEN 'band90' ",
                                        "WHEN confidence >= 70 THEN 'band70' ELSE 'band0' END"),
                                 .LADDER$accept, .LADDER$accept_with_changes), "matched",
                         c("band95", "band90", "band70", "band0"))
    out$median_confidence <- q(sprintf("SELECT median(confidence) AS m FROM %s b WHERE matched", best))$m
  }
  if ("n_sources" %in% fields) {
    s <- q(sprintf("SELECT count(*) FILTER (WHERE n_sources > 1) AS multi, count(*) FILTER (WHERE source_distance_m > 100) AS far FROM %s b WHERE matched", best))
    out$multi_source <- as.numeric(s$multi)
    out$far <- as.numeric(s$far)
  }
  # Boundary layers: how many best matches have a certain area, and how many
  # do not (two areas, near an edge, or a tie whose candidates are in
  # different areas).
  layers <- sub("_certain$", "", grep("_certain$", fields, value = TRUE))
  layers <- layers[paste0(layers, "_code") %in% fields]
  if (length(layers)) {
    matches <- .app_records(directory, "matches")
    gap <- .LADDER$ambiguous_gap
    out$areas <- data.table::rbindlist(lapply(layers, function(l) {
      code <- DBI::dbQuoteIdentifier(reader, paste0(l, "_code"))
      certain <- DBI::dbQuoteIdentifier(reader, paste0(l, "_certain"))
      split <- if ("confidence" %in% fields) sprintf(paste(
        "(SELECT count(*) FROM (SELECT m.input_id FROM %s m JOIN %s b USING (input_id)",
        "WHERE m.matched AND b.matched AND b.status IN ('tied', 'ambiguous') AND m.confidence > b.confidence - %d",
        "GROUP BY 1 HAVING count(DISTINCT m.%s) > 1))"), matches, best, gap, code) else "0"
      d <- q(sprintf(paste("SELECT count(*) FILTER (WHERE %s) AS certain, count(*) FILTER (WHERE NOT %s) AS unsure,",
                           "count(*) FILTER (WHERE %s IS NULL) AS none, %s AS tie FROM %s b WHERE matched"),
                     certain, certain, certain, split, best))
      data.table::data.table(layer = l, certain = as.numeric(d$certain), unsure = as.numeric(d$unsure),
                             none = as.numeric(d$none), tie = as.numeric(d$tie))
    }))
  }
  out
}

.app_batch_ui <- function() {
  ctl <- .app_input
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head", shiny::div(shiny::h2("Batch"),
      shiny::p("Match many addresses at once: paste them, upload a CSV, or name a CSV on the computer running R. Large files run in the background, so the app stays usable; results are paged from disk, never all loaded into the browser."))),
    bslib::layout_columns(col_widths = c(7, 5),
      bslib::card(.app_card_header("1. Your addresses", .app_info(title = "Input",
          shiny::tags$p("Paste one address per line, or use a CSV or RDS file (a data frame saved with ", shiny::tags$code("saveRDS()"),
                        "). The file's first rows are shown so you can check it was read correctly, and you pick the column that holds the addresses, an address ID column, or both. The rows keep their order."),
          shiny::tags$p("Your rows with their best match gives the whole file back with the match columns added, each starting ", shiny::tags$code("gnafr_"), "."),
          shiny::tags$p("Uploads are limited to 100 MiB (set ", shiny::tags$code("options(shiny.maxRequestSize = ...)"),
                        " to change it). A path on this computer has no limit."))),
        bslib::card_body(
          ctl(shiny::radioButtons, "batch_mode", NULL, c("Paste addresses" = "paste", "A file (CSV or RDS)" = "csv"),
              selected = "csv", inline = TRUE),
          shiny::conditionalPanel("input.batch_mode === 'csv'",
            ctl(shiny::fileInput, "batch_file", "Upload a CSV or RDS file", accept = .APP_IMPORT_TYPES, width = "100%"),
            ctl(shiny::textInput, "batch_path", "Or a file on this computer", placeholder = "C:/data/addresses.csv"),
            shiny::uiOutput("batch_file_preview")),
          shiny::conditionalPanel("input.batch_mode !== 'csv'",
            ctl(shiny::textAreaInput, "addresses", "Addresses, one per line", rows = 9, width = "100%",
                placeholder = paste(names(.APP_EXAMPLES)[1:4], collapse = "\n")),
            shiny::tags$details(shiny::tags$summary(class = "g-hint", "Also have G-NAF address IDs?"),
              ctl(shiny::textAreaInput, "address_detail_pid", "Address IDs, one per line", rows = 3, width = "100%"))))),
      bslib::card(.app_card_header("2. Match them"),
        bslib::card_body(
          shiny::uiOutput("batch_settings"),
          shiny::div(class = "g-row", style = "margin-top:6px;",
            .app_go("Starting\u2026", .app_locked(ctl(shiny::actionButton, "run_match", "Match addresses",
                                                icon = shiny::icon("play"), class = "btn-primary g-btn-go"))),
            shiny::uiOutput("batch_cancel", inline = TRUE)),
          # Filled by the browser the moment the button is pressed.
          shiny::div(id = "batch_now", class = "g-hint", role = "status"),
          shiny::uiOutput("batch_progress"),
          shiny::div(class = "g-hint", shiny::textOutput("batch_status")),
          shiny::uiOutput("batch_notes"),
          .app_label("Download the last finished batch"),
          shiny::div(class = "g-row",
            ctl(shiny::downloadButton, "download_results", "All rows", class = "btn-sm btn-outline-primary"),
            ctl(shiny::downloadButton, "download_top", "Best match only", class = "btn-sm btn-outline-primary"),
            ctl(shiny::downloadButton, "download_review", "Needs a check", class = "btn-sm btn-outline-primary")),
          shiny::div(class = "g-row", style = "margin-top:6px;align-items:flex-end;",
            ctl(shiny::downloadButton, "download_joined", "Your rows with their best match", class = "btn-sm btn-primary"),
            shiny::div(style = "width:110px;", ctl(shiny::selectInput, "joined_format", NULL, .GNAF_OUTPUT_FORMATS,
                                                   selected = "csv"))),
          shiny::tags$details(shiny::tags$summary(class = "g-hint", "Match columns to add"),
            ctl(shiny::selectizeInput, "joined_cols", NULL, choices = .app_batch_col_choices(.GNAF_OUTPUT_COLUMNS),
                selected = .GNAF_OUTPUT_COLUMNS, multiple = TRUE, width = "100%",
                options = list(plugins = list("remove_button", "drag_drop"))))))),
    shiny::uiOutput("batch_summary"),
    bslib::navset_card_underline(id = "batch_tabs", full_screen = TRUE,
      bslib::nav_panel("Results", value = "results",
        shiny::div(class = "g-filters",
          ctl(shiny::checkboxGroupInput, "matches_action", "Action", inline = TRUE,
              choices = stats::setNames(names(.APP_GLOSSARY$action), vapply(.APP_GLOSSARY$action, `[[`, "", "label"))),
          ctl(shiny::checkboxGroupInput, "matches_status", "Status", inline = TRUE,
              choices = stats::setNames(names(.APP_GLOSSARY$status), vapply(.APP_GLOSSARY$status, `[[`, "", "label"))),
          shiny::div(style = "padding-top:22px;", ctl(shiny::checkboxInput, "matches_top", "Best candidate only", FALSE)),
          shiny::div(style = "min-width:260px;", ctl(shiny::selectizeInput, "matches_cols", "More columns",
            choices = NULL, multiple = TRUE, options = list(placeholder = "Add columns")))),
        .app_page_controls("matches"),
        shiny::div(class = "g-row", style = "justify-content:space-between;margin-top:6px;",
          .app_hint("Click a row's arrow for how it was read, or Inspect to open it in Single search. Columns and row spacing are under Options."),
          .app_input(shiny::downloadButton, "download_view", "Download the rows shown", class = "btn-sm btn-outline-primary")),
        reactable::reactableOutput("results_table")),
      bslib::nav_panel("On the map", value = "map",
        leaflet::leafletOutput("batch_map", height = 560),
        shiny::div(class = "g-legend",
          lapply(names(.APP_GLOSSARY$action), function(a) shiny::tags$span(
            shiny::tags$i(style = paste0("background:", .app_action_colour(a))), .APP_GLOSSARY$action[[a]]$label))),
        shiny::div(class = "g-hint", shiny::textOutput("batch_map_status"))),
      bslib::nav_panel("How each was read", value = "parsed",
        .app_hint("What the parser read from each input, before any matching. A part in the wrong column (a suburb read as a street, say) explains many poor matches."),
        .app_page_controls("parsed"), reactable::reactableOutput("parsed_table")),
      bslib::nav_panel("Compare text", value = "compare",
        shiny::div(class = "g-filters",
          ctl(shiny::radioButtons, "diff_pair", "Compare", choices = c(
            "Input and tidied input" = "raw_std", "Input and matched address" = "raw_match",
            "Tidied input and matched address" = "std_match"), selected = "std_match"),
          ctl(shiny::radioButtons, "diff_granularity", "Highlight", choices = c("Words" = "diff_words", "Letters" = "diff_chars"),
              selected = "diff_chars", inline = TRUE),
          shiny::div(style = "padding-top:22px;", ctl(shiny::checkboxInput, "diff_changes_only", "Only rows that differ", FALSE)),
          shiny::div(style = "min-width:320px;", ctl(shiny::selectizeInput, "diff_extra_cols", "More columns",
            choices = .gnaf_diff_extra_choices(first = "input_raw"), selected = "input_raw", multiple = TRUE,
            options = list(placeholder = "Add columns", plugins = list("remove_button", "drag_drop"))))),
        .app_page_controls("compare"), reactable::reactableOutput("diff_table"))))
}

.app_action_colour <- function(action) {
  c(accept = "#0f8a5f", accept_with_changes = "#2563eb", review = "#d97706", unmatched = "#dc2626")[[action]]
}

.app_batch_summary_ui <- function(s) {
  if (is.null(s)) return(NULL)
  pct <- function(n) if (s$inputs) sprintf("%.1f%%", 100 * n / s$inputs) else "-"
  n <- function(v, k) if (k %in% names(v)) v[[k]] else 0
  tips <- function(kind) lapply(.APP_GLOSSARY[[kind]], `[[`, "short")
  hrefs <- function(kind) stats::setNames(as.list(paste0("#", .app_anchor(kind, names(.APP_GLOSSARY[[kind]])))),
                                          names(.APP_GLOSSARY[[kind]]))
  labels <- function(kind, v) vapply(names(v), function(k) .app_term(kind, k)$label %||% k, "")
  tones <- function(kind) lapply(.APP_GLOSSARY[[kind]], `[[`, "tone")
  tiles <- shiny::div(class = "g-tiles",
    .app_tile(format(s$inputs, big.mark = ","), "addresses", tip = "Input rows in the last finished batch."),
    .app_tile(pct(s$matched), "matched", "good", "The share of inputs with at least one candidate.",
              sub = sprintf("%s of %s", format(s$matched, big.mark = ","), format(s$inputs, big.mark = ","))),
    if (s$ladder) shiny::tagList(
      .app_tile(pct(n(s$action, "accept")), "accept", "good", .APP_GLOSSARY$action$accept$short,
                sub = format(n(s$action, "accept"), big.mark = ",")),
      .app_tile(pct(n(s$action, "accept_with_changes")), "accept with changes", "info",
                .APP_GLOSSARY$action$accept_with_changes$short, sub = format(n(s$action, "accept_with_changes"), big.mark = ",")),
      .app_tile(pct(n(s$action, "review")), "review", "warn", .APP_GLOSSARY$action$review$short,
                sub = format(n(s$action, "review"), big.mark = ",")),
      .app_tile(round(s$median_confidence %|NA|% NA), "median confidence", tip = .APP_COLUMNS[["confidence"]])),
    .app_tile(pct(s$inputs - s$matched), "no match", "bad", .APP_GLOSSARY$action$unmatched$short,
              sub = format(s$inputs - s$matched, big.mark = ",")),
    if (!is.null(s$multi_source)) .app_tile(format(s$multi_source, big.mark = ","), "held by 2+ sources", "violet",
      "Best matches that another loaded source (such as the PLI) also holds.",
      sub = sprintf("%s more than 100 m apart", format(s$far, big.mark = ","))))
  band_labels <- c(band95 = "95 to 100", band90 = "90 to 94", band70 = "70 to 89", band0 = "under 70")
  band_tones <- list(band95 = "good", band90 = "info", band70 = "warn", band0 = "bad")
  card <- function(title, info, body) bslib::card(.app_card_header(title, info), bslib::card_body(body))
  shiny::tagList(tiles,
    bslib::layout_column_wrap(width = "420px", heights_equal = "row",
      if (s$ladder) card("What to do with them", .app_info(title = "Actions",
          shiny::tags$p("The suggested action for each input's best candidate. Click an action for its full meaning, or tick it in the Action filter below to list those rows.")),
        .app_bars(s$action, labels("action", s$action), tones("action"), tips("action"), hrefs("action"))),
      if (!is.null(s$areas) && nrow(s$areas)) card("Areas", .app_info(title = "Boundary layers",
          shiny::tags$p("For each layer added in Settings: best matches with one area away from any edge (certain), those near an edge or in two overlapping areas (less certain: the address point itself is only so precise), those in no area, and ties or close calls whose candidates fall in different areas, where it matters which is picked.")),
        shiny::tags$table(class = "g-kv g-areas",
          shiny::tags$tr(shiny::tags$th("Layer"), shiny::tags$th("Certain"), shiny::tags$th("Near an edge or in two"),
                         shiny::tags$th("In none"), shiny::tags$th("Tie across a boundary")),
          lapply(seq_len(nrow(s$areas)), function(i) { a <- s$areas[i]; f <- function(v) format(v, big.mark = ",")
            shiny::tags$tr(shiny::tags$th(a$layer), shiny::tags$td(f(a$certain)), shiny::tags$td(f(a$unsure)),
                           shiny::tags$td(f(a$none)), shiny::tags$td(class = if (a$tie > 0) "unsure", f(a$tie))) }))),
      if (s$ladder) card("Confidence", .app_info(title = "Confidence bands",
          shiny::tags$p("How confident the best candidates are. 95 is where Accept starts and 90 where Accept with changes starts, but a tie or close call is always Review, whatever its confidence, so these counts need not match the actions.")),
        .app_bars(s$band, band_labels[names(s$band)], band_tones)),
      if (s$ladder) card("How far down the address", .app_info(title = "Match levels",
          shiny::tags$p("Street only and Building only mean the exact property was not confirmed.")),
        .app_bars(s$match_level, labels("match_level", s$match_level), tones("match_level"), tips("match_level"), hrefs("match_level"))),
      card("How they were found", .app_info(title = "Match basis",
          shiny::tags$p("Exact routes are the quickest and surest. Scored matches went through the full comparison.")),
        .app_bars(s$match_basis, labels("match_basis", s$match_basis), tones("match_basis"), tips("match_basis"), hrefs("match_basis"))),
      if (length(s$match_status)) card("Why some found nothing", NULL,
        .app_bars(s$match_status, labels("match_status", s$match_status), tones("match_status"), tips("match_status"),
                  hrefs("match_status")))))
}

.app_batch_server <- function(input, output, session, current_con, app_state,
                              connection_info, release_connection, match_options,
                              prefs = shiny::reactive(.app_option_defaults()), record = function(...) NULL,
                              busy_elsewhere = function() NULL) {
  active <- shiny::reactiveVal(NULL)
  completed <- shiny::reactiveVal(NULL)
  notes <- shiny::reactiveVal(NULL)
  output$batch_notes <- shiny::renderUI(.app_batch_notes_ui(notes()))
  status <- shiny::reactiveVal("")
  cancelled <- new.env(parent = emptyenv())
  reader <- gnaf_connect(":memory:")
  root <- tempfile("gnafr-batches-")
  dir.create(root)
  output$batch_status <- shiny::renderText(status())
  # Only a background batch can be stopped: a batch on this process holds it
  # until it finishes.
  output$batch_cancel <- shiny::renderUI({
    job <- active()
    if (is.null(job$worker)) return(NULL)
    .app_input(shiny::actionButton, "cancel_match", "Cancel", icon = shiny::icon("stop"),
               class = "btn-outline-danger")
  })
  counter <- shiny::reactiveVal(list())

  # The file named on the page, read once and shown, so its columns can be
  # picked before matching. An upload wins over a typed path.
  typed_path <- shiny::debounce(shiny::reactive(trimws(input$batch_path %||% "")), 600)
  file_source <- shiny::reactive({
    if (!is.null(input$batch_file)) return(list(path = input$batch_file$datapath, name = input$batch_file$name,
                                                upload = input$batch_file$name))
    p <- typed_path()
    if (nzchar(p) && file.exists(p) && !dir.exists(p)) list(path = p, name = p, upload = NULL)
  })
  file_table <- shiny::reactive({
    src <- file_source()
    if (is.null(src)) return(NULL)
    tryCatch(.app_read_table(src$path, src$name), error = function(e) e)
  })
  output$batch_file_preview <- shiny::renderUI(.app_import_preview_ui(file_table(), "batch"))

  clear <- function() {
    previous <- completed()
    completed(NULL)
    if (!is.null(previous)) unlink(previous$directory, recursive = TRUE)
    status("")
  }

  reopen <- function(job) {
    if (is.null(job$path)) return()
    tryCatch({
      app_state$con <- gnaf_connect(job$path, read_only = isTRUE(job$read_only))
      app_state$owns_connection <- TRUE
    }, error = function(e) {
      connection_info(list(connected = FALSE, path = job$path, status = conditionMessage(e)))
      shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
    })
  }

  finish <- function(job, matched = NULL, error = NULL) {
    force(matched)
    reopen(job)
    notes(c(job$notes, if (is.null(error))
      .app_batch_match_note(reader, job$directory, job$total, matched)))
    active(NULL)
    counter(list())
    if (!is.null(error)) {
      unlink(job$directory, recursive = TRUE)
      status(paste("Match failed.", conditionMessage(error)))
      return()
    }
    summary <- tryCatch(.app_batch_summary(reader, job$directory), error = function(e) NULL)
    name <- if (!is.null(job$script)) record(
      sprintf("Batch of %s %s", format(job$total, big.mark = ","), if (job$total == 1L) "address" else "addresses"),
      "Batch", function(name, extras) .app_script_batch(name, job$script, job$script$opts, extras), prefix = "batch",
      why = if (identical(job$script$mode, "csv")) "Reads the CSV and matches every row, with the settings used in the app."
            else "The pasted addresses, matched with the settings used in the app.")
    previous <- completed()
    p <- shiny::isolate(prefs())
    if (nzchar(p$sort %||% "") && !nzchar(shiny::isolate(input$matches_sort) %||% ""))
      shiny::updateCheckboxInput(session, "matches_descending", value = isTRUE(p$sort_desc))
    completed(list(directory = job$directory, total = job$total, matched = matched, summary = summary, script_name = name,
                   seconds = as.numeric(difftime(Sys.time(), job$started, units = "secs"))))
    if (!is.null(previous)) unlink(previous$directory, recursive = TRUE)
    for (view in c("matches", "parsed", "compare"))
      shiny::updateNumericInput(session, paste0(view, "_page"), value = 1)
    status(sprintf("Finished matching %s %s.", format(job$total, big.mark = ","),
                     if (job$total == 1L) "input" else "inputs"))
  }

  shiny::observeEvent(input$run_match, {
    if (!is.null(active())) return()
    if (!is.null(busy_elsewhere())) {
      shiny::showNotification("A review project is geocoding. Wait for it to finish.", type = "warning")
      return()
    }
    status("")   # the last run's message goes
    if (is.null(current_con())) {
      shiny::showNotification("Open a database first, on the Home tab.", type = "warning")
      return()
    }
    directory <- tempfile("run-", tmpdir = root)
    job <- list(directory = directory, path = NULL, id = basename(directory), started = Sys.time())
    tryCatch({
      options <- match_options()
      file <- src <- NULL
      if (identical(input$batch_mode, "csv")) {
        src <- file_source()
        file <- file_table()
        if (is.null(src)) stop(if (nzchar(trimws(input$batch_path %||% "")))
          sprintf("There is no file at %s.", trimws(input$batch_path)) else "Choose a CSV or RDS file first.", call. = FALSE)
        if (inherits(file, "error")) stop(file)
      }
      rows <- .app_batch_input(input$batch_mode, input$addresses, input$address_detail_pid,
                               src$path, input$batch_address_col, input$batch_pid_col, data = file, name = src$name)
      cols <- attr(rows, "columns")
      if (!is.null(cols)) .app_remember_columns(names(file), cols$address, cols$pid)
      dir.create(directory)
      .app_save_batch_table(reader, file %||% rows, directory)
      job$total <- nrow(rows)
      job$notes <- attr(rows, "notes")
      notes(NULL)
      job$script <- list(mode = input$batch_mode, rows = rows, opts = options, columns = cols,
                         path = if (is.null(input$batch_file)) trimws(input$batch_path %||% ""),
                         upload = input$batch_file$name)
      rows <- rows[, list(address, pid)]   # the worker needs only these
      info <- connection_info()
      path <- info$path
      if (isTRUE(prefs()$background) && app_state$owns_connection && !identical(path, ":memory:") &&
          .app_exclusive_connection(current_con())) {
        job$path <- path
        job$read_only <- isTRUE(info$read_only)
        release_connection()
        job$worker <- .app_start_worker(path, rows, options, directory, job$read_only,
                                        chunk = prefs()$chunk_size)
      } else {
        # External pointers and in-memory databases belong to this process.
        # Match the whole batch and leave the caller's connection open.
        job$rows <- rows
        job$options <- options
      }
      status(if (is.null(job$worker))
        sprintf("Matching %s inputs. The app is busy until they are done.", format(job$total, big.mark = ","))
        else .app_stage_text(directory, 0L, job$total))
      active(job)
    }, error = function(e) finish(job, error = e))
  })

  shiny::observeEvent(input$cancel_match, {
    job <- active()
    shiny::req(!is.null(job))
    assign(job$id, TRUE, envir = cancelled)
    if (!is.null(job$worker) && job$worker$is_alive()) job$worker$kill()
    reopen(job)
    active(NULL)
    counter(list())
    unlink(job$directory, recursive = TRUE)
    status("Cancelled. The last finished batch is still shown.")
  })

  shiny::observe({
    job <- active()
    shiny::req(!is.null(job))
    if (exists(job$id, envir = cancelled, inherits = FALSE)) return()
    tryCatch({
      if (!is.null(job$worker)) {
        if (!job$worker$is_alive()) {
          finish(job, matched = job$worker$get_result())
          return()
        }
        marks <- list.files(job$directory, "^done-")
        done <- if (length(marks)) max(as.integer(sub("done-", "", marks))) else 0L
        counter(list(done = done, total = job$total, started = job$started))
        status(.app_stage_text(job$directory, done, job$total))
        shiny::invalidateLater(500, session)
      } else if (!isTRUE(job$shown)) {
        # Let the browser show that the batch has started before this process
        # is busy with it.
        job$shown <- TRUE
        later::later(function() {
          if (!session$isClosed() && !exists(job$id, envir = cancelled, inherits = FALSE)) active(job)
        }, delay = 0)
      } else {
        n <- .app_match_batch(current_con(), reader, job$rows, job$options, job$directory)
        finish(job, matched = n)
      }
    }, error = function(e) finish(job, error = e))
  })

  output$batch_progress <- shiny::renderUI({
    k <- counter()
    if (length(k)) {
      shiny::invalidateLater(1000, session)   # keeps the time so far moving
      share <- if (k$total) 100 * k$done / k$total else 0
      secs <- as.numeric(difftime(Sys.time(), k$started, units = "secs"))
      rate <- if (secs > 0 && k$done) k$done / secs else NA
      left <- if (isTRUE(rate > 0)) (k$total - k$done) / rate else NA
      return(shiny::div(
        shiny::div(class = "g-progress run", shiny::tags$span(style = sprintf("width:%.1f%%;", max(share, 2)))),
        shiny::div(class = "g-hint", sprintf("%s of %s \u00b7 %s so far%s", format(k$done, big.mark = ","),
          format(k$total, big.mark = ","), .app_duration(secs),
          if (is.na(left)) "" else sprintf(" \u00b7 about %s left", .app_duration(left))))))
    }
    run <- completed()
    if (is.null(run)) return(NULL)
    shiny::div(class = "g-hint", sprintf("Last batch: %s inputs in %s.", format(run$total, big.mark = ","),
                                         .app_duration(run$seconds %||% NA)))
  })

  output$batch_summary <- shiny::renderUI({
    run <- completed()
    if (is.null(run)) return(.app_empty("No batch has been matched yet",
      shiny::tags$p("Choose a CSV above, or switch to Paste addresses, then press ", shiny::tags$b("Match addresses"),
                    ". You will get:"),
      shiny::tags$ul(shiny::tags$li("a summary of what to do with them: how many to accept, check or review;"),
        shiny::tags$li("a table of every result with its action, confidence, level and match codes, filterable and searchable across all pages;"),
        shiny::tags$li("a map of the results, coloured by action;"),
        shiny::tags$li("downloads of all rows, the best match per address, or only those needing a check."))))
    .app_batch_summary_ui(run$summary)
  })

  fields <- shiny::reactive({
    run <- shiny::req(completed())
    query <- sprintf("SELECT * FROM %s LIMIT 0", .app_records(run$directory, "matches"))
    setdiff(names(DBI::dbGetQuery(reader, query)), "comparison")
  })
  parsed_fields <- shiny::reactive({
    run <- shiny::req(completed())
    names(DBI::dbGetQuery(reader, sprintf("SELECT * FROM %s LIMIT 0", .app_records(run$directory, "parsed"))))
  })
  shiny::observe({
    # Anything not already in the table can be added, including a standard
    # column taken out under Options.
    choices <- setdiff(fields(), prefs()$batch_cols)
    shiny::updateSelectizeInput(session, "matches_cols", choices = choices,
                                selected = intersect(shiny::isolate(input$matches_cols), choices))
  })
  shiny::observe({
    chosen <- shiny::isolate(input$diff_extra_cols)
    choices <- .gnaf_diff_extra_choices(fields(), chosen)
    shiny::updateSelectizeInput(session, "diff_extra_cols", choices = choices,
                                selected = intersect(chosen, choices))
  })

  page <- function(view, table, empty) {
    cols <- if (table == "parsed") parsed_fields else fields
    shiny::observe({
      choices <- cols()
      shiny::updateSelectInput(session, paste0(view, "_field"), choices = c("Address text or ID" = "", choices),
                               selected = shiny::isolate(input[[paste0(view, "_field")]]))
      sel <- shiny::isolate(input[[paste0(view, "_sort")]]) %||% ""
      if (view == "matches" && !nzchar(sel)) sel <- shiny::isolate(prefs()$sort) %||% ""
      shiny::updateSelectInput(session, paste0(view, "_sort"), choices = c("Input order" = "", choices),
                               selected = if (sel %in% choices) sel else "")
    })
    shiny::reactive({
      run <- completed()
      if (is.null(run)) return(list(data = empty(), page = 1, pages = 1, rows = 0))
      idx <- input[[paste0(view, "_page")]] %||% 1L
      if (!is.finite(idx)) idx <- 1L
      size <- suppressWarnings(as.integer(input[[paste0(view, "_size")]] %||% 12L))
      if (is.na(size) || size < 1L) size <- 12L
      f <- .app_view_filter(input, view, cols())
      sort <- if (!is.null(f$sort))
        paste(DBI::dbQuoteIdentifier(reader, f$sort), if (f$descending) "DESC" else "ASC", "NULLS LAST")
      .app_page(reader, run$directory, table, floor(idx), size, f$where, sort)
    })
  }
  matches <- page("matches", "matches", .gnaf_empty_app_results)
  parsed <- page("parsed", "parsed", .gnaf_empty_parsed)
  compare <- page("compare", "matches", .gnaf_empty_app_results)
  for (view in c("matches", "parsed", "compare")) local({
    id <- view
    rows <- switch(id, matches = matches, parsed = parsed, compare = compare)
    output[[paste0(id, "_pages")]] <- shiny::renderText({
      r <- rows()
      sprintf("of %d \u00b7 %s rows", r$pages, format(r$rows %||% 0, big.mark = ","))
    })
  })

  output$results_table <- reactable::renderReactable(.app_results_table(
    matches()$data, input$matches_cols, prefs(), run = basename(completed()$directory %||% "none")))
  # A row opened in the results table: send its details.
  shiny::observeEvent(input$batch_details, {
    ask <- input$batch_details
    run <- completed()
    shiny::req(!is.null(run), identical(ask$run, basename(run$directory)))
    id <- suppressWarnings(as.integer(ask$input_id))
    rank <- suppressWarnings(as.integer(ask$match_rank))
    shiny::req(length(id) == 1L, !is.na(id))
    where <- sprintf("WHERE input_id = %d AND %s", id,
                     if (!length(rank) || is.na(rank)) "match_rank IS NULL" else sprintf("match_rank = %d", rank))
    r <- tryCatch(as.data.frame(DBI::dbGetQuery(reader, sprintf("SELECT * FROM %s %s LIMIT 1",
                                                                .app_records(run$directory, "matches"), where))),
                  error = function(e) data.frame())
    r[] <- lapply(r, unname)
    html <- if (nrow(r)) .app_row_details(r) else .app_hint("This row could not be read.")
    session$sendCustomMessage("gnafr-details", list(key = ask$key, html = as.character(html)))
  })
  output$parsed_table <- reactable::renderReactable({
    d <- parsed()$data
    p <- prefs()
    defs <- lapply(names(d), function(k) .app_col(k, .gnaf_pretty_colname(sub("^in_", "", k)), minWidth = if (k == "input_raw") 280 else 90))
    names(defs) <- names(d)
    reactable::reactable(as.data.frame(d), columns = defs, sortable = FALSE, pagination = FALSE, striped = isTRUE(p$striped),
                         wrap = isTRUE(p$wrap), resizable = TRUE, compact = !identical(p$density, "comfortable"),
                         theme = .app_table_theme(p), defaultColDef = reactable::colDef(na = "\u2014"))
  })
  output$diff_table <- reactable::renderReactable(.app_diff_table(compare()$data, input, prefs()))

  map_points <- shiny::reactive({
    run <- shiny::req(completed())
    have <- fields()
    action <- if ("action" %in% have) "action" else "'accept'"
    conf <- if ("confidence" %in% have) "confidence" else "total_score"
    DBI::dbGetQuery(reader, sprintf(paste(
      "SELECT input_id, address_label, input_raw, %s AS action, %s AS confidence, longitude, latitude FROM",
      "(SELECT * FROM %s WHERE matched AND match_rank = 1 AND longitude IS NOT NULL)",
      "USING SAMPLE reservoir(%d ROWS) REPEATABLE (42)"), action, conf, .app_records(run$directory, "matches"),
      prefs()$map_points))
  })
  output$batch_map <- leaflet::renderLeaflet({
    p <- map_points()
    map <- .app_base_map(prefs())
    if (!nrow(p)) return(leaflet::setView(map, 134, -27, 4))
    colour <- unname(vapply(.app_na(p$action, "review"), .app_action_colour, ""))
    leaflet::addCircleMarkers(map, lng = p$longitude, lat = p$latitude, radius = prefs()$point_size, weight = 1,
      color = "#fff", fillColor = colour, fillOpacity = .85,
      label = sprintf("#%s \u00b7 %s \u00b7 %s %s", p$input_id, p$address_label,
                      unname(vapply(.app_na(p$action, ""), function(a) .app_term("action", a)$label %||% a, "")), p$confidence))
  })
  output$batch_map_status <- shiny::renderText({
    run <- shiny::req(completed())
    p <- map_points()
    cap <- prefs()$map_points
    sprintf("%s best matches with a point%s. Hover over one for its address. The most points drawn is set under Options.",
            format(nrow(p), big.mark = ","),
            if (nrow(p) >= cap) sprintf(" (a random %s of them, to keep the map quick)", format(cap, big.mark = ",")) else "")
  })

  # Each download is also written into the R script, using the same file name.
  download <- function(name, kind) {
    file_name <- NULL
    shiny::downloadHandler(
      filename = function() {
        file_name <<- sprintf("gnafr-%s-%s.csv", name, format(Sys.time(), "%Y%m%d-%H%M%S"))
        file_name
      },
      content = function(file) {
        run <- shiny::req(completed())
        ladder <- "action" %in% fields()
        f <- if (kind == "view") .app_view_filter(input, "matches", fields())
        from <- if (kind %in% c("all", "view")) .app_records(run$directory, "matches") else .app_best_sql(run$directory)
        where <- switch(kind,
          review = if (ladder) "WHERE NOT matched OR action <> 'accept'" else "WHERE NOT matched",
          view = f$where, "")
        order <- "input_id, match_rank"
        if (!is.null(f$sort)) order <- paste(DBI::dbQuoteIdentifier(reader, f$sort),
                                             if (f$descending) "DESC" else "ASC", "NULLS LAST,", order)
        DBI::dbExecute(reader, sprintf(
          "COPY (SELECT * EXCLUDE (comparison) FROM %s %s ORDER BY %s) TO %s (FORMAT CSV, HEADER TRUE)",
          from, where, order, .sql_string(file)))
        if (!is.null(run$script_name)) {
          title <- switch(kind, all = "Download every row", top = "Download the best match for each address",
                          review = "Download the rows that need a check", view = "Download the rows shown")
          record(title, "Batch", .app_script_download(run$script_name, kind, file_name %||% basename(file), f, ladder),
                 why = if (kind == "view") "Uses the filters, search and order of the Batch table when it was downloaded.")
        }
      })
  }
  output$download_results <- download("all", "all")
  output$download_top <- download("best", "top")
  output$download_review <- download("needs-a-check", "review")
  output$download_view <- download("view", "view")
  joined_name <- NULL
  output$download_joined <- shiny::downloadHandler(
    filename = function() {
      joined_name <<- sprintf("gnafr-with-matches-%s.%s", format(Sys.time(), "%Y%m%d-%H%M%S"),
                              .app_choice(input$joined_format, .GNAF_OUTPUT_FORMATS, "csv"))
      joined_name
    },
    content = function(file) {
      run <- shiny::req(completed())
      cols <- intersect(if (length(input$joined_cols)) input$joined_cols else .GNAF_OUTPUT_COLUMNS, fields())
      format <- .app_choice(input$joined_format, .GNAF_OUTPUT_FORMATS, "csv")
      .gnaf_write_query(reader, .app_joined_sql(run$directory, cols, fields()), file, format)
      if (!is.null(run$script_name))
        record("Download your rows with their best match", "Batch",
               .app_script_joined(run$script_name, cols, joined_name %||% basename(file), format),
               why = "Your own rows in their own order, with the match columns added under a gnafr_ prefix.")
    })

  session$onSessionEnded(function() {
    job <- shiny::isolate(active())
    if (!is.null(job$worker) && job$worker$is_alive()) job$worker$kill()
    gnaf_disconnect(reader, shutdown = FALSE)
    unlink(root, recursive = TRUE)
  })
  list(active = active, completed = completed, matches = matches, parsed = parsed, compare = compare,
       clear = clear)
}

.app_duration <- function(secs) {
  if (is.na(secs)) return("-")
  if (secs < 60) return(sprintf("%.0f s", max(1, secs)))
  if (secs < 3600) return(sprintf("%.0f min", secs / 60))
  sprintf("%.1f h", secs / 3600)
}

# The panel under an opened results row: how the input was read, and notes
# on the match. Built on the server when the row is first opened.
.app_row_details <- function(r) {
  shiny::div(class = "g-details",
    .app_parts_table(r, show_candidate = isTRUE(r$matched)),
    if (isTRUE(r$matched)) shiny::div(class = "g-verdict-say", style = "margin-top:8px;", .app_verdict_notes(r)))
}

# The Batch results table. Cells arrive as plain values and are drawn in the
# browser (gnafrCells in gnafr-app.js), and a row's details are fetched only
# when it is opened, so a page costs the same however large the batch.
# `run` names the batch, so details from an earlier batch are never reused.
.app_results_table <- function(results, extra = NULL, prefs = NULL, run = "batch") {
  results <- as.data.frame(results)
  results[] <- lapply(results, unname)
  chosen <- if (length(prefs$batch_cols)) prefs$batch_cols else .APP_OPTIONS$batch_cols$default
  needed <- c("input_id", "match_rank", "input_raw", "matched", "match_status", "address_detail_pid")
  shown <- intersect(unique(c(chosen, extra, needed)), names(results))
  data <- results[, shown, drop = FALSE]
  data <- cbind(data.frame(inspect = rep("", nrow(data))), data)
  hidden <- setdiff(needed, c(chosen, extra))
  raw_beneath <- "input_raw" %in% hidden
  js <- function(body) reactable::JS(sprintf("function(cell) { return %s; }", body))
  badge <- function(kind) js(sprintf("gnafrCells.badge(%s, cell.value)", encodeString(kind, quote = "'")))
  hide_absent <- if (isTRUE(prefs$show_absent)) "false" else "true"
  defs <- list(
    input_id = .app_col("input_id", "#", maxWidth = 60, align = "center"),
    match_rank = .app_col("match_rank", "Rank", maxWidth = 60, align = "center"),
    input_raw = .app_col("input_raw", .gnaf_pretty_colname("input_raw"), minWidth = 240, na = "(address ID only)"),
    address_label = .app_col("address_label", if (raw_beneath) "Matched address / your input" else "Matched address",
                             minWidth = if (raw_beneath) 300 else 240, html = TRUE, na = "",
                             cell = js(sprintf("gnafrCells.address(cell, %s)", if (raw_beneath) "true" else "false"))),
    action = .app_col("action", "Action", minWidth = 150, cell = js("gnafrCells.action(cell)"), html = TRUE, na = ""),
    confidence = .app_col("confidence", "Confidence", minWidth = 120, cell = js("gnafrCells.meter(cell.value)"), html = TRUE, na = ""),
    status = .app_col("status", "Status", minWidth = 105, cell = badge("status"), html = TRUE, na = ""),
    match_level = .app_col("match_level", "Level", minWidth = 125, cell = badge("match_level"), html = TRUE, na = ""),
    match_basis = .app_col("match_basis", "Found by", minWidth = 120, cell = badge("match_basis"), html = TRUE, na = ""),
    match_codes = .app_col("match_codes", "Match codes", minWidth = 300,
                           cell = js(sprintf("gnafrCells.chips(cell.value, %s)", hide_absent)), html = TRUE, na = ""),
    text_similarity = .app_col("text_similarity", "Text alike", maxWidth = 95, align = "center",
                               format = reactable::colFormat(digits = 0)),
    n_sources = .app_col("n_sources", "Sources", maxWidth = 80, align = "center"),
    address_detail_pid = .app_col("address_detail_pid", "Address ID", minWidth = 150),
    total_score = .app_col("total_score", "Weighted score", maxWidth = 110, align = "center"),
    inspect = reactable::colDef(name = "", maxWidth = 90, sortable = FALSE, html = TRUE,
                                cell = js("gnafrCells.inspect(cell)")))
  for (k in setdiff(names(data), names(defs))) defs[[k]] <- .app_col(k, .gnaf_pretty_colname(k), minWidth = 110)
  for (k in intersect(hidden, names(defs))) defs[[k]]$show <- FALSE
  reactable::reactable(data, columns = defs[names(data)], pagination = FALSE, sortable = FALSE, resizable = TRUE,
    highlight = TRUE, striped = isTRUE(prefs$striped), wrap = !isFALSE(prefs$wrap),
    compact = !identical(prefs$density, "comfortable"), theme = .app_table_theme(prefs),
    details = reactable::colDef(name = "", width = 36, html = TRUE, details = reactable::JS(sprintf(
      "function(row) { return gnafrCells.details(%s, row.values); }", encodeString(run, quote = "'")))))
}

.app_diff_table <- function(results, input, prefs = NULL) {
  pair_cols <- .gnaf_diff_pair_columns(input$diff_pair %||% "raw_std")
  method_fn <- if (identical(input$diff_granularity, "diff_chars")) jsdiffr::diff_chars else jsdiffr::diff_words
  extra_cols <- setdiff(intersect(input$diff_extra_cols, names(results)), c(pair_cols$left, pair_cols$right))
  diff_data <- results[, c("input_id", "match_rank", "matched", "match_status", extra_cols,
                           pair_cols$left, pair_cols$right), with = FALSE]
  data.table::setnames(diff_data, c(pair_cols$left, pair_cols$right), c("left", "right"))
  diff_data[, has_diff := !is.na(right) & nzchar(right) & (is.na(left) | left != right)]
  diff_data[, diff := ""]
  data.table::setcolorder(diff_data, c("input_id", "match_rank", "matched", "match_status", extra_cols,
                                       "left", "right", "has_diff", "diff"))
  if (isTRUE(input$diff_changes_only)) diff_data <- diff_data[has_diff == TRUE]
  diff_cell <- function(value, index) {
    row <- diff_data[index, ]
    .gnaf_diff_cell(row$left, row$right, method_fn)
  }
  extra_defs <- stats::setNames(lapply(extra_cols, function(col) .app_col(col, .gnaf_pretty_colname(col), minWidth = .gnaf_col_width(col))),
                                extra_cols)
  reactable::reactable(diff_data, pagination = FALSE, highlight = TRUE, striped = TRUE, resizable = TRUE, sortable = FALSE,
    columns = c(list(
      input_id = .app_col("input_id", "#", maxWidth = 60),
      match_rank = .app_col("match_rank", "Rank", maxWidth = 60),
      matched = .app_col("matched", "Matched", maxWidth = 90),
      match_status = .app_col("match_status", "Match status", minWidth = 130,
                              cell = function(v) .app_term_badge("match_status", v))),
      extra_defs,
      list(left = reactable::colDef(name = pair_cols$left_label, minWidth = 220),
           right = reactable::colDef(name = pair_cols$right_label, minWidth = 220),
           has_diff = reactable::colDef(show = FALSE),
           diff = reactable::colDef(name = "Difference", cell = diff_cell, html = TRUE, minWidth = 380))),
    defaultColDef = reactable::colDef(na = "\u2014", minWidth = 80), theme = .app_table_theme(prefs),
    compact = !identical(prefs$density, "comfortable"))
}
