# Review: a whole job in the app. Open or start a project (its own DuckDB
# file, see gnaf_project_create()), geocode its rows, review the ones that
# need it one at a time, and export the rows with their matches and the
# decisions made. Moving between records only reads what is stored: the
# matcher runs only when geocoding.

.APP_REVIEW_SHOW <- c("To review" = "todo", "Needs a review" = "queue", "Decided" = "decided",
                      "Flagged" = "flagged", "Excluded" = "excluded", "Every row" = "all")

.APP_REVIEW_REASONS <- c("Not an address", "PO box or private bag", "Outside the area loaded", "Too vague",
                         "Address no longer exists", "Other (see note)")

.APP_REVIEW_PAGE <- 60L

.APP_REVIEW_OUTCOMES <- list(
  accepted = list(label = "Accepted", tone = "good"),
  chosen = list(label = "Chosen", tone = "info"),
  edited = list(label = "Edited and accepted", tone = "good"),
  manual = list(label = "Placed by hand", tone = "info"),
  cant_geocode = list(label = "Can't geocode", tone = "bad"),
  automatic = list(label = "Accepted automatically", tone = "muted"),
  not_reviewed = list(label = "To review", tone = "warn"))

# ---- Queries ---------------------------------------------------------------------

# Every geocoded row with its current state: its best candidate and its
# latest decision.
.app_review_state_sql <- function() paste(
  "(SELECT b.*, d.outcome, d.address_label AS decided_label, coalesce(d.flagged, FALSE) AS flagged,",
  "  coalesce(d.included, TRUE) AS included, d.note",
  " FROM best b LEFT JOIN (SELECT * FROM decisions",
  "   QUALIFY row_number() OVER (PARTITION BY gnafr_row ORDER BY decision_id DESC) = 1) d USING (gnafr_row)) s")

# Ties and close calls, the rows most worth a person's choice.
.APP_REVIEW_STATUS <- c("Tied" = "tied", "Close call" = "ambiguous")

.APP_REVIEW_SORT <- c("Row order" = "row", "Lowest confidence first" = "confidence", "Suburb" = "suburb",
                      "Ties first" = "ties")

# The filter on that state, from the page's controls. `group` is a list of
# `by` and `key` (rows in one group, see .project_group_sql()); `con` is
# needed with it.
.app_review_where <- function(show = "todo", actions = character(), search = "", status = character(),
                              levels = character(), conf = NULL, suburbs = character(), group = NULL, con = NULL,
                              split = FALSE, area_layer = "", areas = character()) {
  w <- switch(show %||% "todo",
    todo = "s.in_queue AND s.outcome IS NULL",
    queue = "s.in_queue",
    decided = "s.outcome IS NOT NULL",
    flagged = "s.flagged",
    excluded = "NOT s.included",
    "TRUE")
  named <- setdiff(actions, "unmatched")
  parts <- c(if (length(named)) sprintf("(s.matched AND s.action IN (%s))", paste(.sql_string(named), collapse = ", ")),
             if ("unmatched" %in% actions) "NOT s.matched")
  if (length(parts)) w <- c(w, paste0("(", paste(parts, collapse = " OR "), ")"))
  status <- intersect(status, .APP_REVIEW_STATUS)
  if (length(status)) w <- c(w, sprintf("(s.matched AND s.status IN (%s))", paste(.sql_string(status), collapse = ", ")))
  levels <- intersect(levels, .LADDER_LEVELS)
  if (length(levels)) w <- c(w, sprintf("(s.matched AND s.match_level IN (%s))", paste(.sql_string(levels), collapse = ", ")))
  conf <- suppressWarnings(as.numeric(conf))
  if (length(conf) == 2L && all(is.finite(conf)) && (conf[1L] > 0 || conf[2L] < 100))
    w <- c(w, sprintf("(s.matched AND s.confidence BETWEEN %.0f AND %.0f)", min(conf), max(conf)))
  suburbs <- suburbs[!is.na(suburbs) & nzchar(suburbs)]
  if (length(suburbs)) w <- c(w, sprintf("s.locality_name IN (%s)", paste(.sql_string(suburbs), collapse = ", ")))
  # Boundary layers: rows whose close candidates fall in different areas, and
  # rows whose best match (or a close candidate) is in one of the areas picked.
  layers <- if (!is.null(con) && (isTRUE(split) || length(areas))) .project_layers(con) else character()
  if (isTRUE(split) && !is.null(con)) {
    sql <- .project_split_sql(con, layers)
    w <- c(w, if (is.null(sql)) "FALSE" else sprintf("s.gnafr_row IN (SELECT gnafr_row FROM (%s) WHERE split)", sql))
  }
  areas <- areas[!is.na(areas) & nzchar(areas)]
  if (length(areas) && length(area_layer) == 1L && area_layer %in% layers) {
    code <- as.character(DBI::dbQuoteIdentifier(con, paste0(area_layer, "_code")))
    w <- c(w, sprintf(paste0("s.gnafr_row IN (SELECT c.gnafr_row FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row",
                             " AND b.run_id = c.run_id WHERE c.matched AND c.confidence > b.confidence - %s",
                             " AND list_has_any(string_split(c.%s, ' | '), [%s]))"),
                      .LADDER$ambiguous_gap, code, paste(.sql_string(areas), collapse = ", ")))
  }
  if (length(group$key) == 1L && !is.null(con))
    w <- c(w, sprintf("s.gnafr_row IN (SELECT gnafr_row FROM (%s) WHERE key = %s)",
                      .project_group_sql(con, group$by), .sql_string(group$key)))
  term <- trimws(search %||% "")
  if (nzchar(term)) {
    t <- .sql_string(tolower(term))
    w <- c(w, sprintf(paste0("(contains(lower(coalesce(s.input_raw, '')), %1$s) OR contains(lower(coalesce(s.address_label, '')), %1$s)",
                             " OR CAST(s.gnafr_row AS VARCHAR) = %1$s)"), t))
  }
  paste(w, collapse = " AND ")
}

# The queue's order, as SQL; row order breaks every tie.
.app_review_order <- function(sort = "row") {
  switch(.app_choice(sort %||% "row", .APP_REVIEW_SORT, "row"),
    confidence = "s.matched NULLS FIRST, s.confidence NULLS FIRST, s.gnafr_row",
    suburb = "s.locality_name NULLS LAST, s.gnafr_row",
    ties = "CASE s.status WHEN 'tied' THEN 0 WHEN 'ambiguous' THEN 1 ELSE 2 END, s.gnafr_row",
    "s.gnafr_row")
}

.app_review_queue <- function(con, where, page = 1L, size = .APP_REVIEW_PAGE, order = .app_review_order()) {
  from <- paste("FROM", .app_review_state_sql(), "WHERE", where)
  n <- as.numeric(DBI::dbGetQuery(con, paste("SELECT count(*) AS n", from))$n)
  pages <- max(1, ceiling(n / size))
  page <- min(max(1, page), pages)
  data <- DBI::dbGetQuery(con, sprintf(paste(
    "SELECT s.gnafr_row, s.matched, s.action, s.status, s.input_raw, s.address_label, s.outcome, s.flagged,",
    "s.included, s.in_queue %s ORDER BY %s LIMIT %d OFFSET %.0f"), from, order, size, (page - 1) * size))
  list(data = data, rows = n, page = page, pages = pages)
}

# The next (or previous) row after `from`, in the queue's order, that the
# filter shows. Wraps round to the start (or end) when `wrap`. A row the
# filter no longer shows (just decided) steps on by row number in row order,
# and from the start otherwise.
.app_review_step <- function(con, where, from, forward = TRUE, wrap = FALSE, order = .app_review_order()) {
  if (identical(order, .app_review_order())) {
    from <- if (is.na(from)) if (forward) 0L else .Machine$integer.max else from
    q <- function(cond, agg) DBI::dbGetQuery(con, sprintf("SELECT %s(s.gnafr_row) AS r FROM %s WHERE %s AND %s",
                                                          agg, .app_review_state_sql(), where, cond))$r
    r <- q(sprintf("s.gnafr_row %s %d", if (forward) ">" else "<", as.integer(from)), if (forward) "min" else "max")
    if (is.na(r) && wrap) r <- q("TRUE", if (forward) "min" else "max")
    return(as.integer(r))
  }
  r <- DBI::dbGetQuery(con, sprintf(paste(
    "WITH q AS (SELECT s.gnafr_row, row_number() OVER (ORDER BY %s) AS pos FROM %s WHERE %s),",
    "here AS (SELECT pos FROM q WHERE gnafr_row = %s)",
    "SELECT gnafr_row AS r FROM q WHERE (SELECT count(*) FROM here) = 0 OR pos %s (SELECT pos FROM here)",
    "ORDER BY pos %s LIMIT 1"), order, .app_review_state_sql(), where,
    if (is.na(from)) "NULL" else as.integer(from), if (forward) ">" else "<", if (forward) "ASC" else "DESC"))$r
  if (!length(r) && wrap) r <- DBI::dbGetQuery(con, sprintf(
    "SELECT s.gnafr_row AS r FROM %s WHERE %s ORDER BY %s %s LIMIT 1", .app_review_state_sql(), where, order,
    if (forward) "" else "DESC"))$r
  if (!length(r)) NA_integer_ else as.integer(r[1L])
}

# Counts for the quick filters: rows still to review that are tied, close
# calls, unmatched, and only at street or suburb level.
.app_review_quick_counts <- function(con) {
  sql <- .project_split_sql(con)
  q <- as.list(DBI::dbGetQuery(con, paste(
    "SELECT count(*) FILTER (WHERE s.matched AND s.status = 'tied') AS tied,",
    "  count(*) FILTER (WHERE s.matched AND s.status = 'ambiguous') AS ambiguous,",
    "  count(*) FILTER (WHERE NOT s.matched) AS unmatched,",
    "  count(*) FILTER (WHERE s.matched AND s.match_level IN ('STREET', 'LOCALITY')) AS approx",
    "FROM", .app_review_state_sql(), "WHERE s.in_queue AND s.outcome IS NULL")))
  q$split <- if (is.null(sql)) 0 else DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS n FROM", .app_review_state_sql(), sprintf("JOIN (%s) t USING (gnafr_row)", sql),
    "WHERE s.in_queue AND s.outcome IS NULL AND t.split"))$n
  lapply(q, as.numeric)
}

# Every point the filter shows, for the map of what is left: each row's best
# candidate.
.app_review_points <- function(con, where, limit = 20000L) {
  data.table::as.data.table(DBI::dbGetQuery(con, sprintf(paste(
    "SELECT s.gnafr_row, s.action, s.status, s.input_raw, c.longitude, c.latitude FROM %s",
    "JOIN candidates c ON c.gnafr_row = s.gnafr_row AND c.run_id = s.run_id AND c.match_rank = 1",
    "WHERE %s AND s.matched AND c.longitude IS NOT NULL ORDER BY s.gnafr_row LIMIT %d"),
    .app_review_state_sql(), where, as.integer(limit))))
}

# Everything shown for one record, read from the project only.
.app_review_record <- function(con, row) {
  one <- function(sql) DBI::dbGetQuery(con, sql, params = list(as.integer(row)))
  input <- one("SELECT * FROM input WHERE gnafr_row = ?")
  if (!nrow(input)) return(NULL)
  best <- one("SELECT * FROM best WHERE gnafr_row = ?")
  cands <- data.table::as.data.table(one(paste(
    "SELECT c.* FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row AND b.run_id = c.run_id",
    "WHERE c.gnafr_row = ? ORDER BY c.match_rank NULLS LAST")))
  history <- one("SELECT * FROM decisions WHERE gnafr_row = ? ORDER BY decision_id")
  # Projects made before a column was added lack it in old decisions.
  state <- .PROJECT_BLANK
  if (nrow(history)) for (k in intersect(names(state), names(history))) state[[k]] <- history[[k]][nrow(history)]
  runs <- .project_row_runs(con, row)
  list(row = as.integer(row), input = input, best = best, cands = cands, history = history, state = state, runs = runs)
}

# The candidate to show first: the one chosen, if it is still listed, or the best.
.app_review_start_rank <- function(rec) {
  s <- rec$state
  if (!is.null(s$outcome) && !is.na(s$outcome) && s$outcome %in% c("accepted", "chosen", "edited") && nrow(rec$cands)) {
    hit <- which(rec$cands$address_detail_pid %in% s$address_detail_pid & rec$cands$matched %in% TRUE)
    if (length(hit)) return(rec$cands$match_rank[hit[1L]])
  }
  1L
}

# ---- Filters ----------------------------------------------------------------------

.APP_REVIEW_FILTER_BLANK <- list(show = "todo", status = character(), actions = character(), search = "",
                                 levels = character(), conf = c(0, 100), suburbs = character(), sort = "row",
                                 group_by = "", group = "", split = FALSE, area_layer = "", areas = character())

# A filter with every field, each checked; anything unknown is left out.
.app_review_filter <- function(f = list()) {
  b <- .APP_REVIEW_FILTER_BLANK
  chr <- function(x) { x <- as.character(unlist(if (is.null(x)) character() else x)); x[!is.na(x)] }
  one <- function(x, default) { x <- chr(x); if (length(x)) x[1L] else default }
  conf <- suppressWarnings(as.numeric(unlist(f$conf)))
  list(show = .app_choice(one(f$show, b$show), .APP_REVIEW_SHOW, b$show),
       status = intersect(chr(f$status), .APP_REVIEW_STATUS),
       actions = intersect(chr(f$actions), names(.APP_GLOSSARY$action)),
       search = one(f$search, ""),
       levels = intersect(chr(f$levels), names(.APP_GLOSSARY$match_level)),
       conf = if (length(conf) == 2L && all(is.finite(conf))) sort(pmin(pmax(conf, 0), 100)) else b$conf,
       suburbs = chr(f$suburbs),
       sort = .app_choice(one(f$sort, b$sort), .APP_REVIEW_SORT, b$sort),
       group_by = { g <- one(f$group_by, ""); if (g %in% .PROJECT_GROUPS) g else "" },
       group = one(f$group, ""),
       split = isTRUE(as.logical(one(f$split, FALSE))),
       area_layer = one(f$area_layer, ""),
       areas = chr(f$areas))
}
.app_review_filter_read <- function(json) {
  .app_review_filter(tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) list()))
}
.app_review_filter_json <- function(f) {
  as.character(jsonlite::toJSON(lapply(.app_review_filter(f), function(v) if (length(v) == 1L && !is.numeric(v)) v else I(v)),
                                auto_unbox = TRUE))
}
.app_review_saved_read <- function(json) {
  if (length(json) != 1L || is.na(json)) return(list())
  x <- tryCatch(jsonlite::fromJSON(json, simplifyVector = FALSE), error = function(e) list())
  x <- Filter(function(s) is.list(s) && length(s$name) == 1L && nzchar(s$name), x)
  stats::setNames(lapply(x, function(s) .app_review_filter(s$filter)), vapply(x, function(s) as.character(s$name), ""))
}
.app_review_saved_json <- function(saved) {
  as.character(jsonlite::toJSON(lapply(names(saved), function(k) list(name = k,
    filter = jsonlite::fromJSON(.app_review_filter_json(saved[[k]]), simplifyVector = FALSE))), auto_unbox = TRUE))
}

# ---- Recent projects --------------------------------------------------------------

.app_projects_file <- function() {
  getOption("gnafr.app_projects_file", file.path(tools::R_user_dir("gnafr", "data"), "projects.rds"))
}

.app_recent_projects <- function(file = .app_projects_file()) {
  x <- if (file.exists(file)) tryCatch(readRDS(file), error = function(e) NULL) else NULL
  if (!is.data.frame(x)) return(data.frame(path = character(), name = character(), opened = as.POSIXct(character()),
                                           rows = numeric(), queue = numeric(), reviewed = numeric()))
  x[file.exists(x$path), , drop = FALSE]
}

.app_remember_project <- function(project, file = .app_projects_file()) {
  p <- tryCatch(gnaf_project_progress(project), error = function(e) NULL)
  if (is.null(p)) return(invisible())
  old <- .app_recent_projects(file)
  new <- data.frame(path = project$path, name = .project_meta(project, "name"), opened = Sys.time(),
                    rows = p$rows, queue = p$queue, reviewed = p$reviewed)
  out <- utils::head(rbind(new, old[old$path != project$path, , drop = FALSE]), 12L)
  try({
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(out, file)
  }, silent = TRUE)
  invisible(out)
}

# A new project's file: beside the data file when it is on this computer,
# otherwise in gnafr's own folder.
.app_suggest_project_path <- function(data_path = NULL, name = NULL) {
  stem <- tools::file_path_sans_ext(basename(name %||% data_path %||% "project"))
  dir <- if (!is.null(data_path) && nzchar(data_path) && file.exists(data_path) && is.null(name))
    dirname(normalizePath(data_path, winslash = "/")) else file.path(tools::R_user_dir("gnafr", "data"), "projects")
  file.path(gsub("\\\\", "/", dir), paste0(stem, "-review.duckdb"))
}

# ---- Map links --------------------------------------------------------------------

# Links that open other maps at a point. They send the coordinates only, and
# only when clicked.
.app_map_links <- function(lat, lng) {
  if (!is.finite(lat) || !is.finite(lng)) return(NULL)
  ll <- sprintf("%.6f,%.6f", lat, lng)
  links <- c(
    "Street View" = sprintf("https://www.google.com/maps/@?api=1&map_action=pano&viewpoint=%s", ll),
    "Google Maps (satellite)" = sprintf("https://www.google.com/maps/@?api=1&map_action=map&center=%s&zoom=19&basemap=satellite", ll),
    "OpenStreetMap" = sprintf("https://www.openstreetmap.org/?mlat=%.6f&mlon=%.6f#map=19/%.6f/%.6f", lat, lng, lat, lng))
  shiny::div(class = "g-row g-map-links",
    lapply(names(links), function(k) shiny::tags$a(class = "btn btn-sm btn-outline-secondary", href = links[[k]],
      target = "_blank", rel = "noopener noreferrer", `data-gnafr-tip` = paste(
        "Opens", k, "at this point in a new tab. Only the point's coordinates are sent; no address or other data."),
      shiny::icon(if (k == "Street View") "street-view" else "map"), k)))
}

# ---- The page ----------------------------------------------------------------------

.app_review_ui <- function() {
  ctl <- .app_input
  card <- function(title, info, ...) bslib::card(.app_card_header(title, info), bslib::card_body(...))
  shiny::div(class = "g-page g-review",
    shiny::div(class = "g-page-head", shiny::div(shiny::h2("Review"),
      shiny::p("Do a whole job here: start a project from your file, geocode it, review the addresses that need it one at a time, and export your rows with their matches and your decisions. A project is saved in its own file as you go, so you can stop and come back to exactly where you were."))),
    shiny::conditionalPanel("output.review_open !== true",
      bslib::layout_columns(col_widths = c(5, 7),
        card("Open a project", .app_info(title = "Projects",
            shiny::tags$p("A project is one DuckDB file holding your rows, every geocoding run and its candidates, and every decision. It is separate from the address lookup, which can be rebuilt."),
            shiny::tags$p("Copy the file to carry on on another computer. One person can change a project at a time; anyone else can open it read-only.")),
          ctl(shiny::textInput, "review_path", "Project file", placeholder = "C:/jobs/clients-review.duckdb", width = "100%"),
          shiny::div(class = "g-row",
            .app_locked(ctl(shiny::actionButton, "review_open_btn", "Open", icon = shiny::icon("folder-open"), class = "btn-primary")),
            ctl(shiny::checkboxInput, "review_read_only", "Read-only", FALSE)),
          .app_label("Recent projects"),
          shiny::uiOutput("review_recent")),
        card("Start a new project", .app_info(title = "A new project",
            shiny::tags$p("Choose a CSV or RDS file of your rows and the column that holds the addresses. Every row and column is copied into the project untouched, and given a row number (gnafr_row) that never changes."),
            shiny::tags$p("Then press Geocode. The rows are matched with the settings on the Settings page.")),
          ctl(shiny::fileInput, "review_file", "Upload a CSV or RDS file", accept = .APP_IMPORT_TYPES, width = "100%"),
          ctl(shiny::textInput, "review_data_path", "Or a file on this computer", placeholder = "C:/jobs/clients.csv", width = "100%"),
          shiny::uiOutput("review_file_preview"),
          ctl(shiny::textInput, "review_new_path", "Save the project as", placeholder = "C:/jobs/clients-review.duckdb", width = "100%"),
          .app_locked(ctl(shiny::actionButton, "review_create", "Create the project", icon = shiny::icon("plus"),
                          class = "btn-primary"))))),
    shiny::conditionalPanel("output.review_open === true",
      bslib::card(class = "g-accent-card", bslib::card_body(
        shiny::div(class = "g-row", style = "justify-content:space-between;align-items:flex-start;",
          shiny::uiOutput("review_head"),
          ctl(shiny::actionButton, "review_close", "Close project", icon = shiny::icon("xmark"),
              class = "btn-sm btn-outline-secondary")),
        shiny::uiOutput("review_tiles"),
        bslib::layout_columns(col_widths = c(6, 6),
          shiny::div(
            .app_label("Geocode", .app_info(title = "Geocoding a project",
              shiny::tags$p("Two passes. First every row gets its best match, quickly and using the match cache. Then the rows that need a review (every one that is not Accept) get their runners-up, so you can choose between them."),
              shiny::tags$p("Each piece is saved as it finishes. If geocoding is stopped, press Geocode again to carry on: rows already done are not matched again."),
              shiny::tags$p("The settings on the Settings page are used, and kept with the run."),
              shiny::tags$p("Geocode again matches once more every row nobody has decided, with the lookup and settings open now: use it after building a newer lookup or changing settings. Decisions already made stay as they are."))),
            shiny::div(class = "g-row", style = "align-items:flex-end;",
              shiny::div(style = "width:130px;", ctl(shiny::numericInput, "review_candidates", "Candidates", value = 5L, min = 2L, max = 25L)),
              shiny::div(style = "padding-bottom:1px;", .app_go("Starting\u2026", .app_locked(ctl(shiny::actionButton, "review_geocode",
                "Geocode", icon = shiny::icon("play"), class = "btn-primary g-btn-go")))),
              shiny::div(style = "padding-bottom:1px;", .app_locked(ctl(shiny::actionButton, "review_geocode_again",
                "Geocode again\u2026", icon = shiny::icon("rotate"), class = "btn-sm btn-outline-secondary"))),
              shiny::uiOutput("review_cancel", inline = TRUE)),
            shiny::uiOutput("review_job"), shiny::uiOutput("review_geo_hint")),
          shiny::div(
            .app_label("Export", .app_info(title = "The export",
              shiny::tags$p("Your rows, every column and in their order, with the match added in columns that start gnafr_: the address you accepted or chose, or the best match for rows not reviewed."),
              shiny::tags$p("gnafr_decision says what happened to each row: automatic (accepted automatically), accepted, chosen, edited (found by searching again; gnafr_searched_for has the text searched), manual (placed by hand on the map, with its point and description and no G-NAF address), cant_geocode, or not_reviewed. Notes, flags, who and when come too."),
              shiny::tags$p("Rows marked Exclude are kept, with gnafr_include = FALSE, unless you tick Leave out excluded rows."))),
            shiny::div(class = "g-row", style = "align-items:flex-end;",
              shiny::div(style = "width:110px;", ctl(shiny::selectInput, "review_format", NULL, .GNAF_OUTPUT_FORMATS, selected = "csv")),
              ctl(shiny::downloadButton, "review_export", "Your rows with their matches", class = "btn-sm btn-primary"),
              ctl(shiny::downloadButton, "review_log", "Decision log", class = "btn-sm btn-outline-primary")),
            ctl(shiny::checkboxInput, "review_leave_out", "Leave out excluded rows", FALSE),
            shiny::tags$details(shiny::tags$summary(class = "g-hint", "Match columns to add"),
              ctl(shiny::selectizeInput, "review_cols", NULL, choices = .app_batch_col_choices(.GNAF_OUTPUT_COLUMNS),
                  selected = .GNAF_OUTPUT_COLUMNS, multiple = TRUE, width = "100%",
                  options = list(plugins = list("remove_button", "drag_drop"))))))))),
    shiny::conditionalPanel("output.review_ready === true",
      shiny::div(id = "review_workspace",
        bslib::card(bslib::card_body(class = "g-review-bar",
          shiny::div(class = "g-filters",
            shiny::div(style = "width:170px;", ctl(shiny::selectInput, "review_show", "Show", .APP_REVIEW_SHOW, selected = "todo")),
            ctl(shiny::checkboxGroupInput, "review_status", "Problem", inline = TRUE, choices = .APP_REVIEW_STATUS),
            shiny::conditionalPanel("output.review_has_layers === true", style = "padding-top:22px;",
              ctl(shiny::checkboxInput, "review_split", "Crosses a boundary", FALSE)),
            ctl(shiny::checkboxGroupInput, "review_actions", "Action", inline = TRUE,
                choices = stats::setNames(names(.APP_GLOSSARY$action), vapply(.APP_GLOSSARY$action, `[[`, "", "label"))),
            shiny::div(style = "width:220px;", ctl(shiny::textInput, "review_search", "Find", placeholder = "Text or row number")),
            shiny::div(style = "padding-top:22px;", ctl(shiny::checkboxInput, "review_advance", "Move on after a decision", TRUE)),
            shiny::div(style = "padding-top:18px;margin-left:auto;", ctl(shiny::actionButton, "review_undo", "Undo",
              icon = shiny::icon("rotate-left"), class = "btn-sm btn-outline-secondary"))),
          shiny::tags$details(class = "g-more-filters", shiny::tags$summary("More filters, order and saved filters"),
            shiny::div(class = "g-filters",
              shiny::div(style = "width:230px;", ctl(shiny::selectizeInput, "review_levels", "Match level", multiple = TRUE,
                choices = stats::setNames(names(.APP_GLOSSARY$match_level), vapply(.APP_GLOSSARY$match_level, `[[`, "", "label")),
                options = list(placeholder = "Any level", plugins = list("remove_button")))),
              shiny::div(style = "width:220px;", ctl(shiny::sliderInput, "review_conf", "Confidence", min = 0, max = 100,
                                                    value = c(0, 100), step = 1, ticks = FALSE)),
              shiny::div(style = "width:230px;", ctl(shiny::selectizeInput, "review_suburbs", "Suburb", choices = NULL,
                multiple = TRUE, options = list(placeholder = "Any suburb", plugins = list("remove_button")))),
              shiny::conditionalPanel("output.review_has_layers === true", class = "g-row", style = "gap:8px;",
                shiny::div(style = "width:200px;", ctl(shiny::selectInput, "review_area_layer", "Boundary layer", choices = c("(none)" = ""))),
                shiny::div(style = "width:250px;", ctl(shiny::selectizeInput, "review_areas", "Area", choices = NULL,
                  multiple = TRUE, options = list(placeholder = "Any area", plugins = list("remove_button"))))),
              shiny::div(style = "width:190px;", ctl(shiny::selectInput, "review_sort", "Order", .APP_REVIEW_SORT, selected = "row")),
              shiny::div(style = "width:190px;", ctl(shiny::selectInput, "review_saved", "Saved filters", choices = c("(none)" = ""))),
              shiny::div(class = "g-row", style = "padding-top:22px;gap:4px;",
                ctl(shiny::actionButton, "review_save_filter", "Save…", icon = shiny::icon("bookmark"),
                    class = "btn-sm btn-outline-secondary"),
                ctl(shiny::actionButton, "review_delete_filter", NULL, icon = shiny::icon("trash"),
                    class = "btn-sm btn-outline-secondary"),
                ctl(shiny::actionButton, "review_clear_filters", "Clear filters", icon = shiny::icon("filter-circle-xmark"),
                    class = "btn-sm btn-outline-secondary")))),
          shiny::uiOutput("review_counts"))),
        bslib::layout_columns(col_widths = c(3, 5, 4),
          bslib::card(class = "g-review-queue", .app_card_header("Queue", .app_info(title = "The queue",
              shiny::tags$p("The rows the filter above shows, in the order chosen. Click one to open it."),
              shiny::tags$p("To review: rows that need a review and have no decision yet. Needs a review: every row whose best match is not Accept, decided or not."),
              shiny::tags$p("Group by puts rows with the same problem together, biggest group first: the same written address, the same kind of tie (the tied candidates differ in the same way on the same street), or the same street and suburb. Open a group to work through it, and use Apply to all like this to decide the rest at once."))),
            bslib::card_body(
              ctl(shiny::selectInput, "review_group_by", NULL, c("No groups" = "", .PROJECT_GROUPS), width = "100%"),
              shiny::uiOutput("review_queue"),
              shiny::div(class = "g-row", style = "justify-content:space-between;",
                ctl(shiny::actionButton, "review_prev_page", NULL, icon = shiny::icon("chevron-left"), class = "btn-sm btn-outline-secondary"),
                shiny::textOutput("review_page_text", inline = TRUE),
                ctl(shiny::actionButton, "review_next_page", NULL, icon = shiny::icon("chevron-right"), class = "btn-sm btn-outline-secondary")))),
          bslib::card(.app_card_header("Record", .app_info(title = "Reviewing a record",
              shiny::tags$p("Your row as it came in, then every candidate, best first. Click a candidate, its point on the map or press its number to select it, then Accept (or press Enter)."),
              shiny::tags$p("Keys, when you are not typing in a box: 1 to 9 select a candidate, Enter accepts it, J or the right arrow goes to the next row, K or the left arrow to the previous one, N to the next row to review, X marks can't geocode, F flags, E excludes or includes, U undoes."))),
            bslib::card_body(shiny::uiOutput("review_record"))),
          bslib::card(full_screen = TRUE, .app_card_header("On the map", .app_info(title = "Map",
              shiny::tags$p("Each candidate's point, numbered. Click one to select it. Switch to Satellite in the corner to see which building a point lands on."),
              shiny::tags$p("Everything the filter shows puts every row the filter shows on the map (its best match), so you can zoom into a troublesome area. Click a point to open its row."),
              shiny::tags$p("The links below open Street View and other maps at the selected point, in a new tab. They send only the point's coordinates, and only when you click one."))),
            bslib::card_body(
              ctl(shiny::radioButtons, "review_map_mode", NULL, inline = TRUE,
                  c("This record" = "record", "Everything the filter shows" = "all"), selected = "record"),
              ctl(shiny::selectizeInput, "review_layers", NULL, choices = NULL, multiple = TRUE, width = "100%",
                  options = list(placeholder = "Boundary layers to draw", plugins = list("remove_button"))),
              leaflet::leafletOutput("review_map", height = 420), shiny::uiOutput("review_map_note"),
              shiny::uiOutput("review_links")))))),
    shiny::conditionalPanel("output.review_open === true && output.review_ready !== true",
      shiny::uiOutput("review_empty")))
}

# The project's name, file and lookup.
.app_review_head_ui <- function(project, lookup_now = NULL) {
  meta <- .project_meta(project)
  last <- .app_na(meta$lookup_path %||% NA, "")
  shiny::div(
    shiny::div(style = "font-weight:650;font-size:1.1rem;", meta$name %||% "Project",
               if (project$read_only) .app_badge("read-only", "warn")),
    shiny::div(class = "g-hint", style = "margin:0;", shiny::tags$code(project$path),
      sprintf(" \u00b7 %s rows from %s \u00b7 addresses in %s%s", format(as.numeric(meta$rows %||% 0), big.mark = ","),
              .app_na(meta$source_file %||% NA, "a table"),
              if (nzchar(.app_na(meta$address_col %||% NA, ""))) sprintf("\"%s\"", meta$address_col) else "-",
              if (nzchar(.app_na(meta$pid_col %||% NA, ""))) sprintf(", IDs in \"%s\"", meta$pid_col) else "")),
    if (nzchar(last)) shiny::div(class = "g-hint", style = "margin:0;", "Last geocoded with ", shiny::tags$code(last),
      if (!is.null(lookup_now) && !identical(normalizePath(lookup_now, winslash = "/", mustWork = FALSE),
                                             normalizePath(last, winslash = "/", mustWork = FALSE)))
        .app_badge("a different lookup is open now", "warn",
                   "New runs use the lookup open now. Rows already geocoded keep their matches.")))
}

.app_review_tiles_ui <- function(p) {
  if (is.null(p)) return(NULL)
  n <- function(x) format(x, big.mark = ",")
  share <- if (p$queue) 100 * p$reviewed / p$queue else 100
  shiny::tagList(
    shiny::div(class = "g-tiles",
      .app_tile(n(p$rows), "rows"),
      .app_tile(n(p$geocoded), "geocoded", if (p$to_geocode) "warn" else "good",
                sub = if (p$to_geocode) sprintf("%s still to do", n(p$to_geocode))),
      .app_tile(n(p$queue), "need a review", "warn", "Rows whose best match is not Accept."),
      .app_tile(sprintf("%.0f%%", share), "reviewed", "good", sub = sprintf("%s of %s", n(p$reviewed), n(p$queue))),
      .app_tile(n(p$flagged), "flagged", "violet"),
      .app_tile(n(p$excluded), "excluded", "bad")),
    shiny::div(class = "g-progress", shiny::tags$span(style = sprintf("width:%.1f%%;", max(share, 1)))))
}

.app_review_queue_ui <- function(q, current) {
  if (is.null(q) || !nrow(q$data)) return(.app_hint("No rows match this filter."))
  d <- q$data
  shiny::div(class = "g-queue", role = "listbox",
    lapply(seq_len(nrow(d)), function(i) {
      r <- d[i, ]
      action <- if (isTRUE(r$matched)) r$action else "unmatched"
      outcome <- if (!is.na(r$outcome)) r$outcome else if (isTRUE(r$in_queue)) "not_reviewed" else "automatic"
      o <- .APP_REVIEW_OUTCOMES[[outcome]]
      shiny::tags$button(type = "button", role = "option",
        class = paste("g-q-item", if (identical(as.integer(r$gnafr_row), as.integer(current))) "active"),
        `data-gnafr-review-row` = r$gnafr_row,
        shiny::tags$span(class = "n", r$gnafr_row),
        shiny::tags$span(class = "t", .app_na(r$input_raw, "(address ID only)")),
        shiny::tags$span(class = "m",
          shiny::tags$i(class = "dot", style = paste0("background:", .app_action_colour(.app_na(action, "review")))),
          shiny::tags$span(class = paste0("g-badge tone-", o$tone), o$label),
          if (isTRUE(r$flagged)) shiny::icon("flag", class = "flag"),
          if (isFALSE(r$included)) shiny::tags$span(class = "g-badge tone-bad", "excluded")))
    }))
}

# Groups of rows with the same problem, biggest first.
.app_review_groups_ui <- function(groups, limit = 200L) {
  if (is.null(groups) || !nrow(groups)) return(.app_hint("No groups of two or more rows still to review."))
  n <- function(x) format(x, big.mark = ",")
  shown <- utils::head(groups, limit)
  shiny::tagList(
    shiny::div(class = "g-hint", style = "margin:0 0 6px;", sprintf("%s groups, biggest first.%s", n(nrow(groups)),
      if (nrow(groups) > limit) sprintf(" The first %s are listed.", n(limit)) else "")),
    shiny::div(class = "g-queue g-groups", role = "listbox",
      lapply(seq_len(nrow(shown)), function(i) shiny::tags$button(type = "button", role = "option", class = "g-q-item",
        `data-gnafr-review-group` = shown$key[i],
        shiny::tags$span(class = "n", n(shown$to_review[i])),
        shiny::tags$span(class = "t", shown$label[i]),
        shiny::tags$span(class = "m g-hint", sprintf("%s to review of %s rows", n(shown$to_review[i]), n(shown$rows[i])))))))
}

# What a bulk step would do, row by row, before it is applied.
.app_review_bulk_ui <- function(x, limit = 100L) {
  if (is.null(x) || !nrow(x)) return(.app_hint("No other rows."))
  n <- function(v) format(v, big.mark = ",")
  changes <- sum(x$change)
  shown <- utils::head(x, limit)
  label <- function(o) vapply(o, function(k) (.APP_REVIEW_OUTCOMES[[k]] %||% list(label = k))$label, "")
  shiny::tagList(
    shiny::div(class = "g-hint", sprintf("%s of %s rows would change; the rest are left alone, for the reason shown.%s",
                                        n(changes), n(nrow(x)), if (nrow(x) > limit) sprintf(" The first %s are listed.", n(limit)) else "")),
    shiny::div(class = "g-kv-wrap", style = "max-height:360px;overflow:auto;", shiny::tags$table(class = "g-cands g-bulk",
      shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Row"), shiny::tags$th("Written"), shiny::tags$th("Now"),
                                       shiny::tags$th("Would get"), shiny::tags$th("Why"))),
      shiny::tags$tbody(lapply(seq_len(nrow(shown)), function(i) shiny::tags$tr(class = if (!shown$change[i]) "skip",
        shiny::tags$td(shown$gnafr_row[i]), shiny::tags$td(.app_na(shown$input_raw[i], "")),
        shiny::tags$td(label(shown$now[i])),
        shiny::tags$td(if (shown$change[i]) .app_na(shown$address_label[i], "Can't geocode") else "—"),
        shiny::tags$td(class = "g-hint", shown$how[i])))))))
}

.app_review_group_label <- function(groups, key) {
  if (is.null(groups) || is.null(key)) return(key)
  i <- match(key, groups$key)
  if (is.na(i)) key else sprintf("%s (%s rows)", groups$label[i], format(groups$rows[i], big.mark = ","))
}

# What separates the candidates that put the best one in doubt.
.app_review_tie_ui <- function(rec) {
  t <- .project_rivals(rec$cands)
  if (is.null(t)) return(NULL)
  status <- .app_na(rec$best$status, "")
  head <- if (t$tied) sprintf("Tied: %d addresses score %s.", length(t$ranks), t$confidence)
          else sprintf("Close call: %d addresses score within %d points of each other.", length(t$ranks),
                       as.integer(.LADDER$ambiguous_gap))
  # Boundary layers have their own note, by name, under Areas.
  parts <- setdiff(t$differs, t$layers)
  what <- if (length(parts)) paste0("They differ in ", paste(vapply(parts, function(k)
    sprintf("%s (%s)", k, paste(t$values[[k]], collapse = " / ")), ""), collapse = "; "), ".")
    else if (length(t$layers)) "They read the same, but fall in different areas (see Areas)."
    else "They read the same: the same address recorded more than once."
  far <- if (is.finite(t$metres)) {
    if (t$metres < 30) "They are at the same spot, so for location it hardly matters which you pick."
    else sprintf("They are up to %s apart.", if (t$metres >= 1000) sprintf("%.1f km", t$metres / 1000)
                                             else sprintf("%.0f m", t$metres))
  }
  shiny::div(class = paste("g-tie", if (identical(status, "tied") || t$tied) "tied"),
    shiny::tags$b(head), " ", what, " ", far,
    shiny::tags$span(class = "g-hint", style = "margin:0;", sprintf(" Candidates %s.", paste(t$ranks, collapse = ", "))))
}

# The areas each candidate is in, from the boundary layers in the lookup, and
# whether the tied or close candidates fall in different areas.
.app_review_areas_ui <- function(rec, areas, layers) {
  if (is.null(areas) || !nrow(areas) || !nrow(layers)) return(NULL)
  m <- rec$cands[matched %in% TRUE]
  if (!nrow(m)) return(NULL)
  m <- utils::head(m[order(match_rank)], 6L)
  title <- stats::setNames(.app_na(layers$title, layers$name), layers$name)
  cell <- function(pid, l) {
    a <- areas[address_detail_pid == pid & layer == l]
    if (!nrow(a)) return(list(text = "\u2014", key = "", unsure = FALSE))
    list(text = paste(unique(a$name), collapse = " | "), key = paste(sort(unique(a$code)), collapse = "|"),
         unsure = nrow(a) > 1L || any(a$near_edge %in% TRUE))
  }
  used <- intersect(layers$name, unique(areas$layer))
  t <- .project_rivals(rec$cands)
  rival_pids <- if (!is.null(t)) m$address_detail_pid[m$match_rank %in% t$ranks] else character()
  split <- same <- character()
  rows <- lapply(used, function(l) {
    cells <- lapply(m$address_detail_pid, cell, l = l)
    keys <- vapply(cells, `[[`, "", "key")
    differ <- length(rival_pids) >= 2L && length(unique(keys[m$address_detail_pid %in% rival_pids])) > 1L
    if (length(rival_pids) >= 2L) { if (differ) split <<- c(split, title[[l]]) else same <<- c(same, title[[l]]) }
    shiny::tags$tr(class = if (differ) "differ",
      shiny::tags$th(title[[l]]),
      lapply(cells, function(c) shiny::tags$td(class = if (c$unsure) "unsure", c$text,
        if (c$unsure) shiny::tags$span(class = "g-hint", style = "margin:0;", " (near an edge or in two areas)"))))
  })
  note <- if (length(split)) shiny::div(class = "g-tie tied", shiny::tags$b("The tie crosses a boundary: "),
      sprintf("the candidates are in different %s, so for %s it matters which you pick.",
              paste(split, collapse = ", "), if (length(split) > 1L) "these layers" else "this layer"),
      if (length(same)) sprintf(" They share %s.", paste(same, collapse = ", ")))
    else if (length(same)) shiny::div(class = "g-tie", shiny::tags$b("The tie does not cross a boundary: "),
      sprintf("every candidate is in the same %s, so for %s the answer is the same whichever you pick.",
              paste(same, collapse = ", "), if (length(same) > 1L) "these layers" else "this layer"))
  shiny::tagList(note, shiny::tags$details(class = "g-review-parts", open = if (length(split)) NA,
    shiny::tags$summary(sprintf("Areas (%d layer%s)", length(used), if (length(used) == 1L) "" else "s")),
    shiny::div(class = "g-kv-wrap g-areas-wrap", shiny::tags$table(class = "g-kv g-areas",
      shiny::tags$tr(shiny::tags$th(""), lapply(m$match_rank, function(k) shiny::tags$th(paste0("#", k)))), rows))))
}

# The candidates as a table to click, with the selected and the chosen marked.
.app_review_cands_ui <- function(cands, pick, chosen_pid = NA) {
  m <- cands[matched %in% TRUE]
  if (!nrow(m)) return(NULL)
  shiny::tags$table(class = "g-cands",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("#"), shiny::tags$th("Address"), shiny::tags$th("Action"),
      shiny::tags$th("Confidence"), shiny::tags$th("Level"))),
    shiny::tags$tbody(lapply(seq_len(nrow(m)), function(i) {
      r <- m[i]
      shiny::tags$tr(class = paste(c(if (identical(as.integer(r$match_rank), as.integer(pick))) "sel",
                                     if (!is.na(chosen_pid) && identical(r$address_detail_pid, chosen_pid)) "chosen"), collapse = " "),
        `data-gnafr-review-rank` = r$match_rank,
        shiny::tags$td(class = "k", shiny::tags$kbd(r$match_rank)),
        shiny::tags$td(shiny::div(class = "g-addr", .app_val(r, "address_label")),
                       shiny::tags$small(class = "g-hint", .app_na(.app_val(r, "address_detail_pid"), ""))),
        shiny::tags$td(.app_term_badge("action", .app_val(r, "action"))),
        shiny::tags$td(.app_mini_meter(suppressWarnings(as.numeric(.app_val(r, "confidence"))))),
        shiny::tags$td(.app_term_badge("match_level", .app_val(r, "match_level"))))
    })))
}

# What a run found for a row, in words: geocoding, or a search and its text.
.app_review_run_label <- function(runs) {
  if (!nrow(runs)) return(character())
  vapply(seq_len(nrow(runs)), function(i) {
    n <- sprintf(" (%d found)", as.integer(runs$n[i]))
    if (!identical(runs$pass[i], "search"))
      return(paste0(if (identical(runs$pass[i], "best")) "Geocoding, best match" else "Geocoding, candidates", n))
    o <- tryCatch(jsonlite::fromJSON(runs$options[i]), error = function(e) list())
    how <- names(.PROJECT_SEARCHES)[match(o$how %||% "text", .PROJECT_SEARCHES)]
    sprintf("%s: %s%s", .app_na(how, "Search"), o$text %||% "", n)
  }, "")
}

# Searching again for the row, and going back to what another search or the
# geocoding found.
.app_review_search_ui <- function(rec, address_col = "") {
  text <- .app_na(rec$state$edited_text, "")
  if (!nzchar(text) && nzchar(address_col) && address_col %in% names(rec$input))
    text <- .app_na(as.character(rec$input[[address_col]][1L]), "")
  runs <- rec$runs
  open <- !any(rec$cands$matched %in% TRUE)
  shiny::tags$details(class = "g-review-search", open = if (open) NA,
    shiny::tags$summary("Search again or place it by hand"),
    shiny::div(class = "g-row", style = "align-items:flex-end;gap:6px;",
      shiny::div(style = "flex:1;min-width:220px;", .app_input(shiny::textInput, "review_search_text", NULL, value = text,
        width = "100%", placeholder = "Fix the address, or a G-NAF address ID"))),
    shiny::div(class = "g-row", style = "align-items:flex-end;gap:6px;",
      shiny::div(style = "width:250px;", .app_input(shiny::selectInput, "review_search_how", NULL, .PROJECT_SEARCHES)),
      shiny::div(style = "padding-bottom:6px;", .app_input(shiny::actionButton, "review_search_go", "Search",
        icon = shiny::icon("magnifying-glass"), class = "btn-sm btn-outline-primary")),
      shiny::div(style = "padding-bottom:6px;", .app_input(shiny::actionButton, "review_manual", "Place on the map",
        icon = shiny::icon("location-dot"), class = "btn-sm btn-outline-secondary"))),
    if (any(runs$pass == "search")) shiny::div(class = "g-row", style = "align-items:flex-end;gap:6px;",
      shiny::div(style = "flex:1;min-width:220px;", .app_input(shiny::selectInput, "review_run", "Candidates from",
        stats::setNames(as.character(runs$run_id), .app_review_run_label(runs)),
        selected = as.character(rec$best$run_id %||% runs$run_id[1L]), width = "100%"))))
}

# The parts of a custom address, read from the text of a row placed by hand,
# for the reviewer to check before it is added to the lookup.
.APP_REVIEW_CUSTOM_PARTS <- c(flat_type = "Unit type", flat_number = "Unit number", number_first = "Street number",
                              street_name = "Street name", street_type = "Street type", locality_name = "Suburb or town",
                              state = "State", postcode = "Postcode")
.app_review_custom_parts <- function(text) {
  text <- as.character(text)
  p <- if (length(text) == 1L && !is.na(text) && nzchar(trimws(text))) address_parse(text) else NULL
  v <- function(k) { x <- if (is.null(p)) NA else p[[paste0("in_", k)]][1L]; if (is.null(x) || is.na(x)) "" else as.character(x) }
  list(flat_type = v("flat_type"), flat_number = v("flat_number"), number_first = v("number_first"),
       street_name = v("street_name"), street_type = v("street_type"), locality_name = v("locality"),
       state = v("state"), postcode = v("postcode"))
}

.app_review_record_ui <- function(rec, pick, address_col = "", read_only = FALSE, areas = NULL) {
  if (is.null(rec)) return(.app_hint("Choose a row from the queue."))
  s <- rec$state
  cands <- rec$cands
  matched <- cands[matched %in% TRUE]
  sel <- matched[match_rank == pick]
  if (!nrow(sel) && nrow(matched)) sel <- matched[1L]
  outcome <- .app_na(s$outcome, if (isTRUE(rec$best$in_queue)) "not_reviewed" else "automatic")
  o <- .APP_REVIEW_OUTCOMES[[outcome]]
  values <- rec$input[1L, setdiff(names(rec$input), "gnafr_row"), drop = FALSE]
  original <- shiny::tags$table(class = "g-kv",
    lapply(names(values), function(k) shiny::tags$tr(class = if (identical(k, address_col)) "addr",
      shiny::tags$th(k), shiny::tags$td(.app_na(as.character(values[[k]]), "\u2014")))))
  history <- rec$history

  btn <- function(id, label, icon, class = "btn-sm btn-outline-secondary", tip = NULL)
    if (!read_only) .app_input(shiny::actionButton, id, label, icon = shiny::icon(icon), class = class)
  shiny::tagList(
    shiny::div(class = "g-row", style = "justify-content:space-between;align-items:center;",
      shiny::div(shiny::tags$b(sprintf("Row %s", rec$row)), " ",
        shiny::tags$span(class = paste0("g-badge tone-", o$tone), o$label),
        if (isTRUE(s$flagged)) .app_badge("flagged", "violet"),
        if (isFALSE(s$included)) .app_badge("excluded", "bad")),
      shiny::div(class = "g-row", style = "gap:4px;",
        .app_input(shiny::actionButton, "review_prev", NULL, icon = shiny::icon("arrow-left"), class = "btn-sm btn-outline-secondary"),
        .app_input(shiny::actionButton, "review_next", NULL, icon = shiny::icon("arrow-right"), class = "btn-sm btn-outline-secondary"),
        .app_input(shiny::actionButton, "review_next_todo", "Next to review", icon = shiny::icon("forward"),
                   class = "btn-sm btn-outline-primary"))),
    .app_label("Your row"), shiny::div(class = "g-kv-wrap", original),
    .app_label(sprintf("Candidates (%d)", nrow(matched))),
    .app_review_tie_ui(rec),
    areas,
    if (nrow(matched)) .app_review_cands_ui(cands, if (nrow(sel)) sel$match_rank else NA, s$address_detail_pid)
    else shiny::div(class = "alert alert-warning py-2 mb-2",
      shiny::tags$b("No match. "), (.app_term("match_status", .app_val(cands[1L], "match_status")) %||% list(short = ""))$short,
      " Search again with the address fixed, place it on the map, mark it can't geocode, flag it to come back to, or exclude it."),
    if (identical(outcome, "manual")) shiny::div(class = "g-row", style = "align-items:center;gap:8px;",
      shiny::div(class = "g-hint", style = "margin:0;", sprintf("Placed by hand at %.6f, %.6f%s.",
        s$latitude, s$longitude, if (!is.na(s$address_label)) paste0(": ", s$address_label) else "")),
      if (!read_only) .app_input(shiny::actionButton, "review_add_custom", "Add as a custom address…",
        icon = shiny::icon("plus"), class = "btn-sm btn-outline-secondary")),
    if (identical(outcome, "edited")) shiny::div(class = "g-hint", "Found by searching for ",
      shiny::tags$code(s$edited_text), "."),
    if (!read_only) .app_review_search_ui(rec, address_col),
    if (nrow(sel)) shiny::tags$details(class = "g-review-parts",
      shiny::tags$summary(sprintf("Candidate %s, part by part", sel$match_rank)),
      .app_parts_table(sel, show_candidate = TRUE),
      shiny::div(class = "g-verdict-say", style = "margin-top:6px;", .app_verdict_notes(sel, nrow(matched)))),
    if (read_only) .app_hint("The project is open read-only, so no decisions can be made."),
    if (!read_only) shiny::div(class = "g-review-actions",
      if (nrow(sel)) btn("review_accept", if (sel$match_rank == 1L) "Accept" else sprintf("Choose #%s", sel$match_rank),
                         "check", "btn-sm btn-primary"),
      shiny::div(class = "g-row", style = "gap:4px;align-items:center;",
        shiny::div(style = "width:190px;", .app_input(shiny::selectInput, "review_reason", NULL, .APP_REVIEW_REASONS,
                                                      selected = .app_na(s$reason, .APP_REVIEW_REASONS[1L]))),
        btn("review_cant", "Can't geocode", "ban", "btn-sm btn-outline-danger")),
      btn("review_flag", if (isTRUE(s$flagged)) "Unflag" else "Flag", "flag"),
      btn("review_exclude", if (isFALSE(s$included)) "Include" else "Exclude", if (isFALSE(s$included)) "eye" else "eye-slash"),
      if (!is.na(s$outcome)) btn("review_clear", "Clear decision", "eraser"),
      if (isTRUE(s$outcome %in% c("accepted", "chosen", "edited", "cant_geocode")))
        btn("review_bulk", "Apply to all like this…", "layer-group", "btn-sm btn-outline-primary")),
    if (!read_only) shiny::div(class = "g-row", style = "align-items:flex-end;margin-top:6px;",
      shiny::div(style = "flex:1;", .app_input(shiny::textInput, "review_note", "Note", value = .app_na(s$note, ""),
                                              width = "100%", placeholder = "Why, for whoever looks next")),
      shiny::div(style = "padding-bottom:6px;", btn("review_save_note", "Save note", "floppy-disk"))),
    if (nrow(history)) shiny::tags$details(class = "g-review-history",
      shiny::tags$summary(sprintf("History (%d)", nrow(history))),
      shiny::tags$ol(lapply(rev(seq_len(nrow(history))), function(i) {
        h <- history[i, ]
        what <- switch(h$step, accept = if (identical(h$outcome, "chosen")) sprintf("chose %s", h$address_label)
                                       else if (identical(h$outcome, "edited")) sprintf("searched again and accepted %s", h$address_label)
                                       else sprintf("accepted %s", h$address_label),
                       manual = sprintf("placed it by hand%s", if (!is.na(h$address_label)) paste0(": ", h$address_label) else ""),
                       cant_geocode = paste0("can't geocode", if (!is.na(h$reason)) paste0(": ", h$reason)),
                       clear = "cleared the decision", flag = "flagged", unflag = "unflagged", exclude = "excluded",
                       include = "included", note = "changed the note", undo = "undid a step", h$step)
        shiny::tags$li(shiny::tags$span(class = "g-hint", format(h$made_at, "%d %b %H:%M"), " \u00b7 ", h$who, " \u00b7 "), what)
      }))))
}

# ---- The server --------------------------------------------------------------------

.app_review_server <- function(input, output, session, current_con, connection_info, open_lookup,
                               release_connection, app_state, busy_elsewhere, match_options,
                               prefs = shiny::reactive(.app_option_defaults()), record = function(...) NULL) {
  project <- shiny::reactiveVal(NULL)
  changed <- shiny::reactiveVal(0)          # bumps after anything that changes the project
  current <- shiny::reactiveVal(NA_integer_)
  chosen_rank <- shiny::reactiveVal(list(row = NA_integer_, rank = 1L))
  page <- shiny::reactiveVal(1L)
  active <- shiny::reactiveVal(NULL)
  job_text <- shiny::reactiveVal("")
  counter <- shiny::reactiveVal(list())
  touch <- function() changed(shiny::isolate(changed()) + 1)
  con_of <- function() { p <- project(); if (is.null(p)) NULL else p$con }
  writable <- function() { p <- shiny::isolate(project()); !is.null(p) && !p$read_only }

  # ---- opening and creating ----
  close_project <- function() {
    p <- shiny::isolate(project())
    if (is.null(p)) return()
    if (!p$read_only) .app_remember_project(p)
    try(gnaf_project_close(p), silent = TRUE)
    project(NULL)
    current(NA_integer_)
  }
  # The filter's controls, set from a saved filter.
  apply_filter <- function(f) {
    f <- .app_review_filter(f)
    shiny::updateSelectInput(session, "review_show", selected = f$show)
    shiny::updateCheckboxGroupInput(session, "review_status", selected = f$status)
    shiny::updateCheckboxGroupInput(session, "review_actions", selected = f$actions)
    shiny::updateTextInput(session, "review_search", value = f$search)
    shiny::updateSelectizeInput(session, "review_levels", selected = f$levels)
    shiny::updateSliderInput(session, "review_conf", value = f$conf)
    shiny::updateSelectizeInput(session, "review_suburbs", selected = f$suburbs,
                                choices = union(f$suburbs, shiny::isolate(suburb_choices())), server = TRUE)
    shiny::updateSelectInput(session, "review_sort", selected = f$sort)
    shiny::updateSelectInput(session, "review_group_by", selected = f$group_by)
    shiny::updateCheckboxInput(session, "review_split", value = f$split)
    # The areas are chosen once their layer's choices are there.
    if (identical(f$area_layer, shiny::isolate(input$review_area_layer) %||% "")) {
      ch <- shiny::isolate(area_choices())
      shiny::updateSelectizeInput(session, "review_areas", choices = ch, selected = intersect(f$areas, ch), server = TRUE)
    } else {
      area_wanted(list(layer = f$area_layer, areas = f$areas))
      shiny::updateSelectInput(session, "review_area_layer", selected = f$area_layer)
    }
    group_key(if (nzchar(f$group)) f$group else NULL)
  }
  restore <- function(p) {
    meta <- .project_meta(p)
    f <- if (!is.na(meta$review_filter %||% NA)) .app_review_filter_read(meta$review_filter)
         else .app_review_filter(list(show = meta$review_show %||% "todo", search = .app_na(meta$review_search %||% NA, ""),
                                      actions = tryCatch(jsonlite::fromJSON(meta$review_actions %||% "[]"), error = function(e) character())))
    apply_filter(f)
    saved_filters(.app_review_saved_read(meta$review_saved %||% NA))
    row <- suppressWarnings(as.integer(meta$review_row %||% NA))
    if (is.na(row)) row <- .app_review_step(p$con, .app_review_where("todo"), NA, wrap = TRUE)
    if (is.na(row)) row <- .app_review_step(p$con, "TRUE", NA, wrap = TRUE)
    page(1L)
    current(row)
  }
  use_project <- function(p) {
    close_project()
    project(p)
    if (!p$read_only) .app_remember_project(p)
    restore(p)
    touch()
    # Open the lookup it was last geocoded with, when none is open.
    last <- .project_meta(p, "lookup_path")
    if (is.null(shiny::isolate(current_con())) && !is.na(last) && file.exists(last)) {
      if (open_lookup(last, FALSE)) shiny::showNotification(paste("Opened the project's lookup:", basename(last)), type = "message")
    }
  }
  open_path <- function(path, read_only = FALSE) {
    tryCatch({
      p <- gnaf_project_open(path, read_only = read_only)
      use_project(p)
      record("Open the review project", "Review", sprintf("project <- gnaf_project_open(%s%s)",
             .app_r_value(gsub("\\\\", "/", path)), if (read_only) ", read_only = TRUE" else ""))
      shiny::updateTextInput(session, "review_path", value = path)
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = NULL))
  }
  shiny::observeEvent(input$review_open_btn, {
    shiny::req(is.null(active()))
    path <- trimws(input$review_path %||% "")
    if (!nzchar(path)) return(shiny::showNotification("Enter the project file's path.", type = "warning"))
    open_path(path, isTRUE(input$review_read_only))
  })
  shiny::observeEvent(input$review_recent_open, {
    shiny::req(is.null(active()))
    open_path(input$review_recent_open$path, isTRUE(input$review_read_only))
  })
  shiny::observeEvent(input$review_close, {
    shiny::req(is.null(active()))
    close_project()
  })
  recent <- shiny::reactive({ changed(); project(); .app_recent_projects() })
  output$review_recent <- shiny::renderUI({
    r <- recent()
    if (!nrow(r)) return(.app_hint("Projects you open appear here."))
    shiny::div(class = "g-recent", lapply(seq_len(nrow(r)), function(i) shiny::tags$button(type = "button",
      class = "g-recent-item", `data-gnafr-review-open` = r$path[i],
      shiny::tags$b(r$name[i]), shiny::tags$span(class = "g-hint", style = "margin:0;",
        sprintf("Reviewed %s of %s \u00b7 %s rows \u00b7 %s", format(r$reviewed[i], big.mark = ","), format(r$queue[i], big.mark = ","),
                format(r$rows[i], big.mark = ","), format(r$opened[i], "%d %b %Y"))),
      shiny::tags$code(r$path[i]))))
  })

  # The new project's data file, read once and shown.
  typed <- shiny::debounce(shiny::reactive(trimws(input$review_data_path %||% "")), 600)
  source_file <- shiny::reactive({
    if (!is.null(input$review_file)) return(list(path = input$review_file$datapath, name = input$review_file$name, upload = TRUE))
    p <- typed()
    if (nzchar(p) && file.exists(p) && !dir.exists(p)) list(path = p, name = p, upload = FALSE)
  })
  source_table <- shiny::reactive({
    src <- source_file()
    if (is.null(src)) return(NULL)
    tryCatch(.app_read_table(src$path, src$name), error = function(e) e)
  })
  output$review_file_preview <- shiny::renderUI(.app_import_preview_ui(source_table(), "review"))
  shiny::observeEvent(source_file(), {
    src <- source_file()
    if (!nzchar(trimws(shiny::isolate(input$review_new_path) %||% "")) && !is.null(src))
      shiny::updateTextInput(session, "review_new_path",
                             value = .app_suggest_project_path(if (!src$upload) src$path, if (src$upload) src$name))
  })
  shiny::observeEvent(input$review_create, {
    shiny::req(is.null(active()))
    tryCatch({
      src <- source_file()
      data <- source_table()
      if (is.null(src)) stop("Choose a CSV or RDS file of your rows first.", call. = FALSE)
      if (inherits(data, "error")) stop(data)
      path <- trimws(input$review_new_path %||% "")
      if (!nzchar(path)) stop("Enter where to save the project.", call. = FALSE)
      start <- .app_start_columns(data)
      # Not yet shown: the columns the preview would pick. "" is (none).
      picked <- !is.null(input$review_address_col)
      address_col <- if (picked) input$review_address_col else start$address
      pid_col <- if (picked) (if (is.null(input$review_pid_col)) "" else input$review_pid_col) else start$pid
      p <- gnaf_project_create(path, data, address_col, pid_col, name = tools::file_path_sans_ext(basename(src$name)))
      .project_set_meta(p, list(source_file = basename(src$name)))
      .app_remember_columns(names(data), address_col, pid_col)
      use_project(p)
      shiny::updateTextInput(session, "review_path", value = path)
      read <- if (src$upload) sprintf("\"%s\"   # uploaded to the app: put the file's full path here", src$name)
              else .app_r_value(gsub("\\\\", "/", src$path))
      record("Start a review project", "Review", sprintf(
        "project <- gnaf_project_create(\n  %s,\n  %s,\n  address_col = %s, pid_col = %s\n)",
        .app_r_value(gsub("\\\\", "/", path)), read, .app_r_value(address_col), .app_r_value(pid_col)),
        why = "Copies your rows into the project file, each with a row number (gnafr_row) that never changes.")
      shiny::showNotification("Project created. Press Geocode to match its rows.", type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = NULL))
  })

  output$review_open <- shiny::reactive(!is.null(project()))
  shiny::outputOptions(output, "review_open", suspendWhenHidden = FALSE)
  progress <- shiny::reactive({
    changed()
    p <- project()
    if (is.null(p) || !DBI::dbIsValid(p$con)) return(NULL)
    gnaf_project_progress(p)
  })
  # While a background run has the file, the page keeps the last counts.
  shown_progress <- shiny::reactiveVal(NULL)
  shiny::observe({
    pr <- progress()
    if (!is.null(pr) || is.null(project())) shown_progress(pr)
  })
  output$review_ready <- shiny::reactive({ pr <- progress(); !is.null(pr) && pr$geocoded > 0 })
  shiny::outputOptions(output, "review_ready", suspendWhenHidden = FALSE)
  output$review_head <- shiny::renderUI({
    p <- project()
    shiny::req(p, DBI::dbIsValid(p$con), cancelOutput = TRUE)
    changed()
    .app_review_head_ui(p, connection_info()$path)
  })
  output$review_tiles <- shiny::renderUI(.app_review_tiles_ui(shown_progress()))
  output$review_empty <- shiny::renderUI({
    if (!is.null(active())) return(.app_empty("Geocoding",
      shiny::tags$p("The review opens here when geocoding finishes. Progress is shown above.")))
    .app_empty("Nothing geocoded yet",
      shiny::tags$p("Press ", shiny::tags$b("Geocode"), " above to match the project's rows. The lookup open on the ",
                    .app_nav_link("Home", "home"), " page and the settings on the ", .app_nav_link("Settings", "settings"),
                    " page are used."))
  })
  shiny::observe({
    pr <- progress()
    label <- if (is.null(pr)) "Geocode"
             else if (pr$to_geocode > 0 && pr$geocoded > 0) sprintf("Carry on geocoding (%s left)", format(pr$to_geocode, big.mark = ","))
             else if (pr$to_geocode > 0) sprintf("Geocode %s rows", format(pr$to_geocode, big.mark = ","))
             else if (pr$to_fetch > 0) sprintf("Fetch candidates (%s rows)", format(pr$to_fetch, big.mark = ","))
             else "Geocode (all done)"
    shiny::updateActionButton(session, "review_geocode", label = label)
  })

  # ---- geocoding ----
  output$review_cancel <- shiny::renderUI({
    if (is.null(active()$worker)) return(NULL)
    .app_input(shiny::actionButton, "review_cancel_btn", "Cancel", icon = shiny::icon("stop"), class = "btn-sm btn-outline-danger")
  })
  finish <- function(job, error = NULL) {
    active(NULL)
    counter(list())
    if (!is.null(job$worker)) {
      if (!is.null(job$lookup)) open_lookup(job$lookup, isTRUE(job$lookup_read_only))
      p <- tryCatch(gnaf_project_open(job$project), error = function(e) e)
      if (inherits(p, "error")) {
        project(NULL)
        shiny::showNotification(conditionMessage(p), type = "error", duration = NULL)
        return()
      }
      project(p)
    }
    p <- project()
    if (!is.null(error)) {
      job_text(paste("Geocoding stopped.", conditionMessage(error), "Rows already done are kept: press the button again to carry on."))
    } else {
      job_text(sprintf("Geocoded in %s.", .app_duration(as.numeric(difftime(Sys.time(), job$started, units = "secs")))))
      code <- c(.app_r_lookups(job$options), .app_r_call("gnaf_project_geocode", c("project", "con",
        sprintf("candidates = %dL", job$candidates), if (isTRUE(job$again)) "again = TRUE", .app_match_args(job$options))))
      record(if (isTRUE(job$again)) "Geocode the project again" else "Geocode the project", "Review", paste(code, collapse = "\n"),
             why = if (isTRUE(job$again)) "Matches again every row nobody has decided, then fetches candidates for the rows that need a review."
                   else "Matches every row not yet geocoded, then fetches candidates for the rows that need a review.")
    }
    if (!is.null(p) && !p$read_only) .app_remember_project(p)
    if (is.na(shiny::isolate(current())) && !is.null(p)) restore(p)
    touch()
  }
  can_geocode <- function() {
    if (!is.null(active()) || !is.null(busy_elsewhere())) return(FALSE)
    p <- project()
    if (is.null(p)) return(FALSE)
    if (p$read_only) { shiny::showNotification("The project is open read-only.", type = "warning"); return(FALSE) }
    if (is.null(current_con())) {
      shiny::showNotification("Open a lookup first, on the Home page.", type = "warning")
      return(FALSE)
    }
    TRUE
  }
  shiny::observeEvent(input$review_geocode, {
    if (!can_geocode()) return()
    pr <- gnaf_project_progress(project())
    if (pr$to_geocode == 0 && pr$to_fetch == 0) return(shiny::showNotification("Every row is geocoded already.", type = "message"))
    start_geocode(pr$to_geocode + pr$to_fetch)
  })
  shiny::observeEvent(input$review_geocode_again, {
    if (!can_geocode()) return()
    pr <- gnaf_project_progress(project())
    n <- pr$undecided + pr$to_geocode
    if (!n) return(shiny::showNotification("Every row has a decision, so there is nothing to geocode again.", type = "message"))
    shiny::showModal(shiny::modalDialog(title = "Geocode again",
      shiny::p(sprintf("This matches again the %s rows nobody has decided, with the lookup open now and the settings on the Settings page. Rows that need a review then get their candidates again.",
                       format(n, big.mark = ","))),
      shiny::p(sprintf("The %s rows with a decision (accepted, chosen, can't geocode and so on) are not touched. Flags, notes and exclusions stay. Earlier runs are kept in the project.",
                       format(pr$decided, big.mark = ","))),
      shiny::p("Use it after building a newer lookup or changing the settings."),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
                              shiny::actionButton("review_geocode_again_ok", "Geocode again", class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$review_geocode_again_ok, {
    shiny::removeModal()
    if (!can_geocode()) return()
    pr <- gnaf_project_progress(project())
    start_geocode(pr$undecided + pr$to_geocode, again = TRUE)
  })
  start_geocode <- function(total, again = FALSE) {
    p <- project()
    tryCatch({
      opts <- match_options()
      opts$max_results <- NULL
      n <- suppressWarnings(as.integer(input$review_candidates))
      n <- if (length(n) == 1L && !is.na(n)) min(max(n, 2L), 25L) else 5L
      job <- list(id = basename(tempfile("geo-")), started = Sys.time(), options = opts, candidates = n,
                  total = total, project = p$path, again = isTRUE(again))
      info <- connection_info()
      if (isTRUE(prefs()$background) && app_state$owns_connection && !identical(info$path, ":memory:") &&
          .app_exclusive_connection(current_con())) {
        job$lookup <- info$path
        job$lookup_read_only <- isTRUE(info$read_only)
        job$progress <- tempfile("gnafr-progress-")
        release_connection()
        gnaf_project_close(p)
        job$worker <- .app_start_project_worker(job$project, job$lookup, job$lookup_read_only, opts, n,
                                                prefs()$chunk_size, job$progress, job$again)
        job_text("Starting R in the background and opening the lookup.")
      } else {
        job_text(sprintf("Geocoding %s rows. The app is busy until they are done.", format(job$total, big.mark = ",")))
      }
      active(job)
    }, error = function(e) finish(list(started = Sys.time()), e))
  }
  shiny::observeEvent(input$review_cancel_btn, {
    job <- active()
    shiny::req(!is.null(job$worker))
    if (job$worker$is_alive()) job$worker$kill()
    finish(job, simpleError("Cancelled."))
  })
  shiny::observe({
    job <- active()
    shiny::req(!is.null(job))
    tryCatch({
      if (!is.null(job$worker)) {
        if (!job$worker$is_alive()) {
          err <- tryCatch({ job$worker$get_result(); NULL }, error = function(e) e)
          return(finish(job, err))
        }
        line <- tryCatch(readLines(job$progress, warn = FALSE), error = function(e) character())
        if (length(line)) {
          bits <- strsplit(line[1L], " ")[[1L]]
          stage <- if (bits[1L] == "best") "Finding the best match" else "Fetching candidates for review"
          counter(list(done = as.numeric(bits[2L]), total = as.numeric(bits[3L]), stage = stage, started = job$started))
          job_text(sprintf("%s: %s of %s rows.", stage, format(as.numeric(bits[2L]), big.mark = ","),
                           format(as.numeric(bits[3L]), big.mark = ",")))
        }
        shiny::invalidateLater(500, session)
      } else if (!isTRUE(job$shown)) {
        job$shown <- TRUE
        later::later(function() if (!session$isClosed()) active(job), delay = 0)
      } else {
        .app_with_lookups(job$options, do.call(gnaf_project_geocode,
          c(list(shiny::isolate(project()), shiny::isolate(current_con()), candidates = job$candidates,
                 chunk = shiny::isolate(prefs()$chunk_size), again = isTRUE(job$again)), job$options)))
        finish(job)
      }
    }, error = function(e) finish(job, e))
  })
  output$review_job <- shiny::renderUI({
    k <- counter()
    shiny::tagList(
      if (length(k)) {
        shiny::invalidateLater(1000, session)
        share <- if (k$total) 100 * k$done / k$total else 0
        shiny::div(class = "g-progress run", shiny::tags$span(style = sprintf("width:%.1f%%;", max(share, 2))))
      },
      shiny::div(class = "g-hint", job_text()))
  })

  # ---- the queue ----
  search <- shiny::debounce(shiny::reactive(input$review_search %||% ""), 400)
  conf <- shiny::debounce(shiny::reactive({ v <- input$review_conf; if (is.null(v)) c(0, 100) else v }), 400)
  group_key <- shiny::reactiveVal(NULL)    # the group open in the queue, by its key
  saved_filters <- shiny::reactiveVal(list())
  filt <- shiny::reactive(.app_review_filter(list(
    show = input$review_show, status = input$review_status, actions = input$review_actions, search = search(),
    levels = input$review_levels, conf = conf(), suburbs = input$review_suburbs, sort = input$review_sort,
    group_by = input$review_group_by, group = group_key() %||% "", split = input$review_split,
    area_layer = input$review_area_layer, areas = input$review_areas)))
  where_of <- function(f, con) .app_review_where(f$show, f$actions, f$search, f$status, f$levels, f$conf, f$suburbs,
                                                 if (nzchar(f$group_by) && nzchar(f$group)) list(by = f$group_by, key = f$group), con,
                                                 f$split, f$area_layer, f$areas)
  where <- shiny::reactive({
    con <- con_of()
    shiny::req(con)
    where_of(filt(), con)
  })
  order <- shiny::reactive(.app_review_order(filt()$sort))
  shiny::observeEvent(filt(), {
    page(1L)
    p <- shiny::isolate(project())
    if (!is.null(p) && !p$read_only && DBI::dbIsValid(p$con))
      try(.project_set_meta(p, list(review_filter = .app_review_filter_json(filt()))), silent = TRUE)
  }, ignoreInit = TRUE)
  # A new grouping starts from its list of groups.
  shiny::observeEvent(input$review_group_by, group_key(NULL), ignoreInit = TRUE)
  shiny::observeEvent(input$review_group_pick, {
    k <- input$review_group_pick$key
    if (is.null(k) || !nzchar(k)) return(group_key(NULL))
    group_key(k)
    con <- con_of()
    if (!is.null(con)) {
      f <- filt()
      f$group <- k
      first <- .app_review_step(con, where_of(f, con), NA, TRUE, TRUE, order())
      if (!is.na(first)) go(first)
    }
  })
  # The suburbs in the project, for the suburb filter.
  suburb_choices <- shiny::reactive({
    changed()
    con <- con_of()
    if (is.null(con) || !DBI::dbIsValid(con)) return(character())
    DBI::dbGetQuery(con, "SELECT DISTINCT locality_name FROM best WHERE locality_name IS NOT NULL ORDER BY 1")$locality_name
  })
  shiny::observeEvent(suburb_choices(), shiny::updateSelectizeInput(session, "review_suburbs",
    choices = union(shiny::isolate(input$review_suburbs), suburb_choices()),
    selected = shiny::isolate(input$review_suburbs), server = TRUE))
  # Boundary layers the project was geocoded with, for the boundary filters.
  proj_layers <- shiny::reactive({
    changed()
    con <- con_of()
    if (is.null(con) || !DBI::dbIsValid(con)) return(character())
    .project_layers(con)
  })
  output$review_has_layers <- shiny::reactive(length(proj_layers()) > 0L)
  # Boundary layers in the lookup that the project does not carry: say where
  # to choose them, so the export and the area filters have them.
  output$review_geo_hint <- shiny::renderUI({
    b <- boundary_layers()
    if (!nrow(b) || length(proj_layers()) || length(input$geographies)) return(NULL)
    shiny::div(class = "g-hint", style = "margin-top:6px;", sprintf(paste(
      "The lookup has %d boundary layer%s. To add their areas to your rows, and filter by area or by ties that cross",
      "a boundary, choose them on the Settings page under Add areas from boundary layers, then geocode."),
      nrow(b), if (nrow(b) == 1L) "" else "s"))
  })
  shiny::outputOptions(output, "review_has_layers", suspendWhenHidden = FALSE)
  area_wanted <- shiny::reactiveVal(NULL)   # a saved filter's layer and areas, until that layer's choices are there
  shiny::observeEvent(list(proj_layers(), boundary_layers()), {
    l <- proj_layers()
    b <- boundary_layers()
    want <- shiny::isolate(area_wanted()$layer %||% input$review_area_layer %||% "")
    shiny::updateSelectInput(session, "review_area_layer",
      choices = c("(none)" = "", stats::setNames(l, .app_na(b$title[match(l, b$name)], l))),
      selected = if (want %in% l) want else "")
  })
  # The areas the filter can find: of each row's best match and close candidates.
  area_choices <- shiny::reactive({
    changed()
    con <- con_of()
    l <- input$review_area_layer %||% ""
    if (is.null(con) || !DBI::dbIsValid(con) || !nzchar(l) || !l %in% proj_layers()) return(character())
    qi <- function(k) as.character(DBI::dbQuoteIdentifier(con, k))
    d <- DBI::dbGetQuery(con, sprintf(paste(
      "SELECT code, min(name) AS name FROM (SELECT unnest(string_split(%1$s, ' | ')) AS code,",
      "unnest(string_split(%2$s, ' | ')) AS name FROM candidates c JOIN best b ON b.gnafr_row = c.gnafr_row",
      "AND b.run_id = c.run_id WHERE c.matched AND c.confidence > b.confidence - %3$s AND %1$s IS NOT NULL)",
      "GROUP BY code ORDER BY name, code"), qi(paste0(l, "_code")), qi(paste0(l, "_name")), .LADDER$ambiguous_gap))
    stats::setNames(d$code, ifelse(is.na(d$name) | d$name == d$code, d$code, paste0(d$name, " (", d$code, ")")))
  })
  shiny::observeEvent(area_choices(), {
    ch <- area_choices()
    want <- shiny::isolate(area_wanted())
    sel <- if (!is.null(want) && identical(want$layer, shiny::isolate(input$review_area_layer))) {
      area_wanted(NULL)
      want$areas
    } else shiny::isolate(input$review_areas)
    shiny::updateSelectizeInput(session, "review_areas", choices = ch, selected = intersect(sel, ch), server = TRUE)
  }, ignoreNULL = FALSE)
  groups <- shiny::reactive({
    changed()
    p <- project()
    by <- input$review_group_by %||% ""
    shiny::req(p, DBI::dbIsValid(p$con), nzchar(by))
    gnaf_project_groups(p, by, todo = TRUE)
  })
  queue <- shiny::reactive({
    changed()
    con <- con_of()
    shiny::req(con, DBI::dbIsValid(con))
    .app_review_queue(con, where(), page(), order = order())
  })
  showing_groups <- shiny::reactive(nzchar(input$review_group_by %||% "") && is.null(group_key()))
  output$review_queue <- shiny::renderUI({
    if (showing_groups()) return(.app_review_groups_ui(groups()))
    shiny::tagList(
      if (!is.null(group_key())) shiny::div(class = "g-group-head",
        shiny::tags$button(type = "button", class = "btn btn-sm btn-link p-0", `data-gnafr-review-group` = "",
                           shiny::icon("chevron-left"), " All groups"),
        shiny::div(class = "g-hint", style = "margin:2px 0 6px;", shiny::tags$b(.app_review_group_label(groups(), group_key())))),
      .app_review_queue_ui(queue(), current()))
  })
  output$review_page_text <- shiny::renderText({
    if (showing_groups()) return("")
    q <- queue()
    sprintf("%s rows \u00b7 page %d of %d", format(q$rows, big.mark = ","), q$page, q$pages)
  })
  shiny::observeEvent(input$review_prev_page, page(max(1L, page() - 1L)))
  shiny::observeEvent(input$review_next_page, page(min(queue()$pages, page() + 1L)))
  quick <- shiny::reactive({
    changed()
    con <- con_of()
    shiny::req(con, DBI::dbIsValid(con))
    .app_review_quick_counts(con)
  })
  output$review_counts <- shiny::renderUI({
    pr <- progress()
    shiny::req(pr)
    q <- quick()
    chip <- function(key, label, n, tip) if (n > 0) shiny::tags$button(type = "button", class = "g-quick",
      `data-gnafr-review-quick` = key, `data-gnafr-tip` = tip, shiny::tags$b(format(n, big.mark = ",")), " ", label)
    shiny::div(class = "g-row g-review-counts", style = "margin:4px 0 0;gap:6px;align-items:center;",
      shiny::span(class = "g-hint", style = "margin:0;", sprintf(
        "Reviewed %s of %s that need a review%s.", format(pr$reviewed, big.mark = ","), format(pr$queue, big.mark = ","),
        if (pr$to_fetch > 0) sprintf(" \u00b7 %s still need their candidates fetched (press the Geocode button)",
                                     format(pr$to_fetch, big.mark = ",")) else "")),
      if (sum(unlist(q)) > 0) shiny::span(class = "g-hint", style = "margin:0 0 0 8px;", "Still to review:"),
      chip("tied", "tied", q$tied, "Rows where two different addresses score the same. Click to show only these."),
      chip("ambiguous", "close calls", q$ambiguous, "Rows where another address scored within 3 points. Click to show only these."),
      chip("split", "cross a boundary", q$split, "Ties and close calls whose candidates fall in different areas of a boundary layer, so the choice changes the area. Click to show only these."),
      chip("unmatched", "no match", q$unmatched, "Rows nothing matched. Click to show only these."),
      chip("approx", "street or suburb only", q$approx, "Rows matched only to the street or the suburb. Click to show only these."))
  })
  # One click on a count shows just those rows, still to review.
  shiny::observeEvent(input$review_quick, {
    k <- input$review_quick$key %||% ""
    f <- .APP_REVIEW_FILTER_BLANK
    f$sort <- filt()$sort
    if (k %in% .APP_REVIEW_STATUS) f$status <- k
    if (k == "unmatched") f$actions <- "unmatched"
    if (k == "split") f$split <- TRUE
    if (k == "approx") f$levels <- c("STREET", "LOCALITY")
    apply_filter(f)
  })
  shiny::observeEvent(input$review_clear_filters, {
    f <- .APP_REVIEW_FILTER_BLANK
    f$sort <- filt()$sort
    apply_filter(f)
  })
  # Saved filters, kept in the project.
  shiny::observe({
    s <- saved_filters()
    shiny::updateSelectInput(session, "review_saved", choices = c("(none)" = "", stats::setNames(names(s), names(s))),
                             selected = "")
  })
  shiny::observeEvent(input$review_saved, {
    k <- input$review_saved %||% ""
    if (nzchar(k) && !is.null(saved_filters()[[k]])) apply_filter(saved_filters()[[k]])
  }, ignoreInit = TRUE)
  shiny::observeEvent(input$review_save_filter, {
    shiny::showModal(shiny::modalDialog(title = "Save this filter",
      shiny::textInput("review_filter_name", "Name", placeholder = "e.g. Ties in Burpengary"),
      shiny::div(class = "g-hint", "The filter, order and grouping are kept in the project, for anyone who opens it."),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
                              shiny::actionButton("review_filter_name_ok", "Save", class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$review_filter_name_ok, {
    k <- trimws(input$review_filter_name %||% "")
    if (!nzchar(k)) return(shiny::showNotification("Give the filter a name.", type = "warning"))
    s <- saved_filters()
    s[[k]] <- filt()
    saved_filters(s)
    p <- project()
    if (!is.null(p) && !p$read_only) .project_set_meta(p, list(review_saved = .app_review_saved_json(s)))
    shiny::removeModal()
    shiny::showNotification(sprintf("Saved \"%s\".", k), type = "message", duration = 3)
  })
  shiny::observeEvent(input$review_delete_filter, {
    k <- input$review_saved %||% ""
    if (!nzchar(k)) return(shiny::showNotification("Choose a saved filter to delete.", type = "message", duration = 3))
    s <- saved_filters()
    s[[k]] <- NULL
    saved_filters(s)
    p <- project()
    if (!is.null(p) && !p$read_only) .project_set_meta(p, list(review_saved = .app_review_saved_json(s)))
  })

  # ---- the record ----
  go <- function(row) {
    if (length(row) != 1L || is.na(row)) return(invisible(FALSE))
    current(as.integer(row))
    p <- shiny::isolate(project())
    if (!is.null(p) && !p$read_only) try(.project_set_meta(p, list(review_row = row)), silent = TRUE)
    invisible(TRUE)
  }
  rec <- shiny::reactive({
    changed()
    con <- con_of()
    row <- current()
    shiny::req(con, DBI::dbIsValid(con), !is.na(row))
    .app_review_record(con, row)
  })
  # The selected candidate belongs to its record: a record opens on the one
  # chosen for it, or the best.
  pick <- shiny::reactive({
    r <- rec()
    k <- chosen_rank()
    if (is.null(r)) return(1L)
    if (identical(k$row, r$row)) k$rank else .app_review_start_rank(r)
  })
  set_pick <- function(k) chosen_rank(list(row = shiny::isolate(current()), rank = as.integer(k)))
  shiny::observeEvent(input$review_go, go(suppressWarnings(as.integer(input$review_go))))
  # The next row still to review: within what the filter shows, then anywhere.
  next_todo <- function(con, from) {
    todo <- .app_review_where("todo")
    r <- .app_review_step(con, paste0("(", where(), ") AND ", todo), from, TRUE, wrap = TRUE, order = order())
    if (is.na(r)) r <- .app_review_step(con, todo, from, TRUE, wrap = TRUE)
    r
  }
  step <- function(forward = TRUE, todo = FALSE) {
    con <- con_of()
    shiny::req(con)
    r <- if (todo) next_todo(con, current()) else .app_review_step(con, where(), current(), forward, order = order())
    if (is.na(r)) shiny::showNotification(if (todo) "Nothing left to review." else
      if (forward) "That was the last row this filter shows." else "That was the first row this filter shows.",
      type = "message", duration = 3)
    else go(r)
  }
  shiny::observeEvent(input$review_next, step(TRUE))
  shiny::observeEvent(input$review_prev, step(FALSE))
  shiny::observeEvent(input$review_next_todo, step(TRUE, todo = TRUE))
  shiny::observeEvent(input$review_pick, {
    k <- suppressWarnings(as.integer(input$review_pick))
    if (length(k) == 1L && !is.na(k)) set_pick(k)
  })
  shiny::observeEvent(input$review_map_marker_click, {
    id <- as.character(input$review_map_marker_click$id %||% "")
    if (startsWith(id, "row:")) return(go(suppressWarnings(as.integer(sub("^row:", "", id)))))
    k <- suppressWarnings(as.integer(id))
    if (length(k) == 1L && !is.na(k)) set_pick(k)
  })
  # Boundary layers in the lookup, and the areas of this record's candidates.
  boundary_layers <- shiny::reactive({
    connection_info()
    con <- current_con()
    if (is.null(con)) return(data.table::data.table(name = character(), title = character()))
    tryCatch(gnaf_list_boundaries(con), error = function(e) data.table::data.table(name = character(), title = character()))
  })
  shiny::observeEvent(boundary_layers(), {
    b <- boundary_layers()
    shiny::updateSelectizeInput(session, "review_layers", choices = stats::setNames(b$name, .app_na(b$title, b$name)),
                                selected = intersect(shiny::isolate(input$review_layers), b$name))
  })
  rec_areas <- shiny::reactive({
    r <- rec()
    con <- current_con()
    if (is.null(con) || !nrow(boundary_layers())) return(NULL)
    gnaf_boundary_areas(con, r$cands[matched %in% TRUE]$address_detail_pid)
  })
  output$review_record <- shiny::renderUI({
    p <- project()
    r <- rec()
    .app_review_record_ui(r, pick(), .app_na(.project_meta(p, "address_col"), ""), p$read_only,
                          tryCatch(.app_review_areas_ui(r, rec_areas(), boundary_layers()), error = function(e) NULL))
  })

  # ---- decisions ----
  decide <- function(decision, ..., move = FALSE) {
    p <- project()
    row <- current()
    if (is.null(p) || is.na(row)) return()
    if (p$read_only) return(shiny::showNotification("The project is open read-only.", type = "warning"))
    ok <- tryCatch({
      gnaf_project_decide(p, row, decision, ...)
      TRUE
    }, error = function(e) {
      shiny::showNotification(conditionMessage(e), type = "error")
      FALSE
    })
    if (!ok) return()
    touch()
    if (move && !isFALSE(input$review_advance)) {
      nxt <- next_todo(p$con, row)
      if (!is.na(nxt)) go(nxt) else shiny::showNotification("That was the last row to review.", type = "message")
    }
  }
  note_now <- function() { n <- input$review_note; if (is.null(n)) NULL else n }
  shiny::observeEvent(input$review_accept, decide("accept", rank = pick(), note = note_now(), move = TRUE))
  shiny::observeEvent(input$review_cant, decide("cant_geocode", reason = input$review_reason, note = note_now(), move = TRUE))
  shiny::observeEvent(input$review_flag, decide(if (isTRUE(rec()$state$flagged)) "unflag" else "flag"))
  shiny::observeEvent(input$review_exclude, decide(if (isFALSE(rec()$state$included)) "include" else "exclude"))
  shiny::observeEvent(input$review_clear, decide("clear"))
  shiny::observeEvent(input$review_save_note, decide("note", note = input$review_note %||% ""))
  undo <- function() {
    p <- project()
    if (is.null(p) || p$read_only) return()
    rows <- gnaf_project_undo(p)
    if (!length(rows)) return(shiny::showNotification("Nothing to undo.", type = "message", duration = 3))
    touch()
    go(rows[1L])
  }
  shiny::observeEvent(input$review_undo, undo())

  # ---- searching again, and placing a point by hand ----
  shiny::observeEvent(input$review_search_go, {
    p <- project()
    row <- current()
    shiny::req(p, !is.na(row))
    if (p$read_only) return(shiny::showNotification("The project is open read-only.", type = "warning"))
    con <- current_con()
    if (is.null(con)) return(shiny::showNotification("Open a lookup first, on the Home page.", type = "warning"))
    text <- trimws(input$review_search_text %||% "")
    how <- .app_choice(input$review_search_how, .PROJECT_SEARCHES, "text")
    opts <- match_options()
    opts$max_results <- NULL
    n <- suppressWarnings(as.integer(input$review_candidates))
    n <- if (length(n) == 1L && !is.na(n)) min(max(n, 2L), 25L) else 5L
    found <- tryCatch(.app_with_lookups(opts, do.call(gnaf_project_search,
                        c(list(p, con, row, text, how = how, candidates = n), if (how %in% c("text", "pid")) opts))),
                      error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    if (is.null(found)) return()
    if (!nrow(found)) return(shiny::showNotification("Nothing found. The row is as it was.", type = "warning"))
    record("Search again for one row", "Review", .app_r_call("gnaf_project_search", c("project", "con", as.character(row),
      .app_r_value(text), if (how != "text") sprintf("how = \"%s\"", how))))
    chosen_rank(list(row = row, rank = 1L))
    touch()
    shiny::showNotification(sprintf("Found %d. Accepting one records it as edited, with the text searched.", nrow(found)),
                            type = "message", duration = 4)
  })
  shiny::observeEvent(input$review_run, {
    p <- project()
    r <- rec()
    k <- suppressWarnings(as.integer(input$review_run))
    shiny::req(p, !p$read_only, r, length(k) == 1L, !is.na(k))
    if (identical(k, as.integer(r$best$run_id))) return()
    ok <- tryCatch({ .project_use_run(p, r$row, k); TRUE },
                   error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); FALSE })
    if (ok) { chosen_rank(list(row = r$row, rank = 1L)); touch() }
  }, ignoreInit = TRUE)
  # Place on the map: the next click on the map is the point.
  placing <- shiny::reactiveVal(NA_integer_)
  shiny::observeEvent(input$review_manual, {
    row <- current()
    shiny::req(!is.na(row))
    shiny::updateRadioButtons(session, "review_map_mode", selected = "record")
    placing(row)
    shiny::showNotification("Click the map where this address is. Switch to Satellite to see the buildings.",
                            type = "message", duration = 6)
  })
  shiny::observeEvent(current(), if (!identical(placing(), current())) placing(NA_integer_), ignoreInit = TRUE)
  shiny::observeEvent(input$review_manual_stop, {
    placing(NA_integer_)
    leaflet::clearGroup(leaflet::leafletProxy("review_map", session), "manual")
  })
  manual_point <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$review_map_click, {
    row <- placing()
    if (is.na(row)) return()
    pt <- c(input$review_map_click$lng, input$review_map_click$lat)
    manual_point(pt)
    leaflet::addMarkers(leaflet::clearGroup(leaflet::leafletProxy("review_map", session), "manual"),
                        lng = pt[1L], lat = pt[2L], group = "manual")
    r <- rec()
    col <- .app_na(.project_meta(project(), "address_col"), "")
    label <- if (nzchar(col) && col %in% names(r$input)) .app_na(as.character(r$input[[col]][1L]), "") else ""
    shiny::showModal(shiny::modalDialog(title = sprintf("Place row %d here", row),
      shiny::p(sprintf("Latitude %.6f, longitude %.6f.", pt[2L], pt[1L])),
      shiny::textInput("review_manual_label", "Address or description", value = label, width = "100%"),
      .app_hint("Saved as placed by hand: the export has this point and description, and no G-NAF address."),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
                              shiny::actionButton("review_manual_ok", "Save the point", class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$review_manual_ok, {
    pt <- manual_point()
    shiny::req(!is.null(pt), !is.na(placing()))
    shiny::removeModal()
    row <- placing()
    placing(NA_integer_)
    label <- input$review_manual_label %||% ""
    decide("manual", point = pt, label = label, note = note_now(), move = TRUE)
    record("Place a row by hand", "Review", .app_r_call("gnaf_project_decide", c("project", as.character(row), "\"manual\"",
      sprintf("point = c(%.6f, %.6f)", pt[1L], pt[2L]), if (nzchar(label)) paste("label =", .app_r_value(label)))))
  })

  # A row placed by hand, added to the lookup as a custom address so the same
  # address matches next time. Only when asked, with the parts checked first.
  shiny::observeEvent(input$review_add_custom, {
    r <- rec()
    shiny::req(r, identical(r$state$outcome, "manual"))
    col <- .app_na(.project_meta(project(), "address_col"), "")
    text <- .app_na(r$state$address_label, if (nzchar(col) && col %in% names(r$input)) .app_na(as.character(r$input[[col]][1L]), "") else "")
    parts <- .app_review_custom_parts(text)
    shiny::showModal(shiny::modalDialog(title = sprintf("Add row %d as a custom address", r$row),
      shiny::p(sprintf("At latitude %.6f, longitude %.6f, the point placed by hand.", r$state$latitude, r$state$longitude)),
      shiny::div(class = "g-grid-2", lapply(names(.APP_REVIEW_CUSTOM_PARTS), function(k)
        shiny::textInput(paste0("review_cust_", k), .APP_REVIEW_CUSTOM_PARTS[[k]], value = parts[[k]], width = "100%"))),
      .app_hint(paste("Read from the text; check each part. Saved in the lookup's custom addresses, so this address",
                      "matches in later batches and projects. If it was wrong, remove it in R with gnaf_remove_custom().")),
      footer = shiny::tagList(shiny::modalButton("Cancel"),
                              shiny::actionButton("review_cust_ok", "Add to the lookup", class = "btn-primary")),
      easyClose = TRUE))
  })
  shiny::observeEvent(input$review_cust_ok, {
    r <- rec()
    shiny::req(r, identical(r$state$outcome, "manual"))
    con <- current_con()
    if (is.null(con)) return(shiny::showNotification("Open a lookup first.", type = "warning"))
    if (isTRUE(connection_info()$read_only))
      return(shiny::showNotification("The lookup is open read-only. Reopen it without Read-only to add addresses.", type = "warning"))
    v <- lapply(stats::setNames(names(.APP_REVIEW_CUSTOM_PARTS), names(.APP_REVIEW_CUSTOM_PARTS)),
                function(k) toupper(trimws(input[[paste0("review_cust_", k)]] %||% "")))
    need <- c("number_first", "street_name", "street_type", "locality_name", "state", "postcode")
    if (any(!nzchar(unlist(v[need]))))
      return(shiny::showNotification("Fill in the street number, street name and type, suburb, state and postcode.", type = "error"))
    flat <- trimws(paste(v$flat_type, v$flat_number))
    label <- paste0(if (nzchar(flat)) paste0(flat, " "), v$number_first, " ", v$street_name, " ", v$street_type, ", ",
                    v$locality_name, " ", v$state, " ", v$postcode)
    rows <- data.table::as.data.table(c(lapply(v, function(x) if (nzchar(x)) x else NA_character_),
      list(longitude = r$state$longitude, latitude = r$state$latitude, address_label = label)))
    shiny::removeModal()
    ok <- tryCatch({
      if (!DBI::dbExistsTable(con, "custom_addresses")) gnaf_init(con)
      gnaf_add(con, rows)
      TRUE
    }, error = function(e) { shiny::showNotification(conditionMessage(e), type = "error", duration = NULL); FALSE })
    if (!ok) return()
    info <- connection_info()
    info$status <- tryCatch(gnaf_status(con), error = function(e) info$status)
    connection_info(info)
    keep <- names(rows)[!vapply(rows, function(x) all(is.na(x)), logical(1))]
    record("Add a row placed by hand as a custom address", "Review", .app_r_call("gnaf_add", c("con",
      .app_r_call("data.table", vapply(keep, function(k) paste(k, "=", .app_r_value(rows[[k]])), "")))))
    pid <- tryCatch(DBI::dbGetQuery(con, paste(
      "SELECT address_detail_pid FROM custom_addresses WHERE address_label = ?",
      "ORDER BY TRY_CAST(substr(address_detail_pid, 8) AS BIGINT) DESC NULLS LAST LIMIT 1"), params = list(label))$address_detail_pid,
      error = function(e) character())
    shiny::showNotification(sprintf("Added %s to the lookup%s. It matches from the next batch.", label,
                                    if (length(pid)) paste0(" as ", pid) else ""), type = "message", duration = 8)
  })

  # ---- applying one decision to rows like it ----
  bulk_row <- shiny::reactiveVal(NA_integer_)
  shiny::observeEvent(input$review_bulk, {
    p <- project()
    row <- current()
    shiny::req(p, !is.na(row))
    sizes <- vapply(.PROJECT_GROUPS, function(by) {
      g <- tryCatch(gnaf_project_bulk(p, row, by), error = function(e) NULL)
      if (is.null(g)) 0L else nrow(g)
    }, integer(1))
    if (!any(sizes > 0L)) return(shiny::showNotification("No other row is like this one.", type = "message"))
    bulk_row(row)
    choices <- .PROJECT_GROUPS[sizes > 0L]
    names(choices) <- sprintf("%s (%s other rows)", names(choices), format(sizes[sizes > 0L], big.mark = ","))
    shiny::showModal(shiny::modalDialog(title = sprintf("Apply row %d's decision to rows like it", row), size = "l",
      shiny::radioButtons("review_bulk_by", "Rows like this", choices, selected = choices[[1L]]),
      shiny::checkboxInput("review_bulk_overwrite", "Also change rows that already have a decision made by hand", FALSE),
      shiny::uiOutput("review_bulk_preview"),
      footer = shiny::tagList(shiny::modalButton("Cancel"), shiny::uiOutput("review_bulk_go", inline = TRUE)),
      easyClose = TRUE))
  })
  bulk_preview <- shiny::reactive({
    p <- project()
    row <- bulk_row()
    by <- input$review_bulk_by %||% ""
    shiny::req(p, !is.na(row), by %in% .PROJECT_GROUPS)
    changed()
    gnaf_project_bulk(p, row, by, overwrite = isTRUE(input$review_bulk_overwrite))
  })
  output$review_bulk_preview <- shiny::renderUI(.app_review_bulk_ui(bulk_preview()))
  output$review_bulk_go <- shiny::renderUI({
    n <- sum(bulk_preview()$change)
    if (!n) return(shiny::tags$span(class = "g-hint", "Nothing would change."))
    shiny::actionButton("review_bulk_ok", sprintf("Apply to %s rows", format(n, big.mark = ",")), class = "btn-primary",
                        icon = shiny::icon("layer-group"))
  })
  shiny::observeEvent(input$review_bulk_ok, {
    p <- project()
    row <- bulk_row()
    shiny::req(p, !is.na(row))
    if (p$read_only) return(shiny::showNotification("The project is open read-only.", type = "warning"))
    by <- input$review_bulk_by
    over <- isTRUE(input$review_bulk_overwrite)
    out <- tryCatch(gnaf_project_bulk(p, row, by, overwrite = over, apply = TRUE),
                    error = function(e) { shiny::showNotification(conditionMessage(e), type = "error"); NULL })
    shiny::removeModal()
    if (is.null(out)) return()
    n <- sum(out$change)
    record("Apply a decision to rows like it", "Review", .app_r_call("gnaf_project_bulk", c("project", as.character(row),
           sprintf("by = \"%s\"", by), if (over) "overwrite = TRUE", "apply = TRUE")))
    touch()
    shiny::showNotification(sprintf("Applied to %s rows. Undo takes them all back at once.", format(n, big.mark = ",")),
                            type = "message")
  })
  shiny::observeEvent(input$review_key, {
    k <- input$review_key
    switch(k$key %||% "",
      pick = { r <- suppressWarnings(as.integer(k$rank)); if (!is.na(r) && r %in% rec()$cands$match_rank) set_pick(r) },
      accept = if (any(rec()$cands$matched %in% TRUE)) decide("accept", rank = pick(), note = note_now(), move = TRUE),
      cant = decide("cant_geocode", reason = input$review_reason, note = note_now(), move = TRUE),
      flag = decide(if (isTRUE(rec()$state$flagged)) "unflag" else "flag"),
      exclude = decide(if (isFALSE(rec()$state$included)) "include" else "exclude"),
      undo = undo(),
      `next` = step(TRUE), prev = step(FALSE), todo = step(TRUE, todo = TRUE))
  })

  # ---- the map ----
  output$review_map <- leaflet::renderLeaflet({
    project()
    framed <<- NA_integer_
    map <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE))
    map <- leaflet::addMapPane(map, "areas", zIndex = 350)    # under the points, so they stay clickable
    map <- leaflet::addTiles(map, group = "Street map")
    map <- leaflet::addProviderTiles(map, "Esri.WorldImagery", group = "Satellite")
    map <- leaflet::addLayersControl(map, baseGroups = c("Street map", "Satellite"),
                                     options = leaflet::layersControlOptions(collapsed = FALSE))
    leaflet::setView(map, 134, -27, 4)
  })
  # Points sent before the map is drawn (it is hidden until the project has
  # rows) are lost, so the markers wait until the map reports its view.
  map_ready <- shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$review_map_bounds, map_ready(TRUE), once = TRUE)
  # A record's view is set once, straight away, and shows all its candidates;
  # selecting another candidate only redraws the points.
  framed <- NA_integer_
  map_all <- shiny::reactive(identical(input$review_map_mode, "all"))
  shiny::observe({
    shiny::req(map_ready())
    r <- rec()
    # Over everything, the view stays where the reviewer put it.
    if (map_all() || identical(r$row, framed)) return()
    m <- r$cands[matched %in% TRUE & is.finite(longitude) & is.finite(latitude)]
    if (!nrow(m)) return()
    proxy <- leaflet::leafletProxy("review_map", session)
    lng <- range(m$longitude)
    lat <- range(m$latitude)
    if (diff(lng) < 0.003 && diff(lat) < 0.003) leaflet::setView(proxy, mean(lng), mean(lat), zoom = 18)
    else leaflet::fitBounds(proxy, lng[1L], lat[1L], lng[2L], lat[2L], options = list(padding = c(40, 40), maxZoom = 18))
    framed <<- r$row
  })
  shiny::observe({
    shiny::req(map_ready())
    r <- rec()
    k <- pick()
    m <- r$cands[matched %in% TRUE & is.finite(longitude) & is.finite(latitude)]
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("review_map", session), "cands")
    proxy <- leaflet::clearGroup(proxy, "manual")
    s <- r$state
    if (identical(s$outcome, "manual") && is.finite(s$longitude) && is.finite(s$latitude)) {
      proxy <- leaflet::addMarkers(proxy, lng = s$longitude, lat = s$latitude, group = "manual",
                                   label = paste("Placed by hand", if (!is.na(s$address_label)) paste0(": ", s$address_label) else ""))
      if (!nrow(m)) leaflet::setView(proxy, s$longitude, s$latitude, zoom = 18)
    }
    if (!nrow(m)) return()
    # Draw the selected candidate last so it sits on top when points coincide.
    m <- m[order(match_rank == k, -match_rank)]
    chosen <- r$state$address_detail_pid
    colour <- ifelse(m$match_rank == k, "#0f8a5f", ifelse(m$address_detail_pid %in% chosen, "#0b3d2e", "#2563eb"))
    proxy <- leaflet::addCircleMarkers(proxy, lng = m$longitude, lat = m$latitude, layerId = as.character(m$match_rank),
      group = "cands", radius = ifelse(m$match_rank == k, 12, 9), color = "#fff", weight = 2, fillColor = colour,
      fillOpacity = .92, label = sprintf("%s. %s (%s)", m$match_rank, m$address_label, m$confidence %||% ""),
      labelOptions = leaflet::labelOptions(direction = "top"))
    proxy <- leaflet::addLabelOnlyMarkers(proxy, lng = m$longitude, lat = m$latitude, group = "cands",
      label = as.character(m$match_rank), labelOptions = leaflet::labelOptions(noHide = TRUE, textOnly = TRUE,
        direction = "center", className = "g-map-num"))
  })
  # Every row the filter shows, clustered, coloured by action. The view fits
  # them when the mode is turned on or the filter changes.
  all_points <- shiny::reactive({
    shiny::req(map_all())
    changed()
    con <- con_of()
    shiny::req(con, DBI::dbIsValid(con))
    .app_review_points(con, where())
  })
  shiny::observe({
    shiny::req(map_ready())
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("review_map", session), "all")
    if (!map_all()) return()
    pts <- all_points()
    if (!nrow(pts)) return()
    colour <- vapply(.app_na(pts$action, "review"), .app_action_colour, "")
    leaflet::addCircleMarkers(proxy, lng = pts$longitude, lat = pts$latitude, layerId = paste0("row:", pts$gnafr_row),
      group = "all", radius = 6, color = "#fff", weight = 1, fillColor = colour, fillOpacity = .85,
      label = sprintf("Row %s: %s", pts$gnafr_row, .app_na(pts$input_raw, "")),
      clusterOptions = leaflet::markerClusterOptions(disableClusteringAtZoom = 17, spiderfyOnMaxZoom = TRUE))
  })
  shiny::observeEvent(list(map_all(), where()), {
    shiny::req(map_ready(), map_all())
    pts <- all_points()
    if (!nrow(pts)) return()
    leaflet::fitBounds(leaflet::leafletProxy("review_map", session), min(pts$longitude), min(pts$latitude),
                       max(pts$longitude), max(pts$latitude), options = list(padding = c(30, 30), maxZoom = 17))
  })
  # Boundary layers drawn around what is on show: this record's candidates,
  # or every row the filter shows. Hover an area for its name.
  shiny::observe({
    shiny::req(map_ready())
    proxy <- leaflet::clearGroup(leaflet::leafletProxy("review_map", session), "areas")
    layers <- input$review_layers
    con <- current_con()
    if (!length(layers) || is.null(con)) return()
    pts <- if (map_all()) all_points() else {
      r <- rec()
      m <- r$cands[matched %in% TRUE & is.finite(longitude) & is.finite(latitude)]
      if (!nrow(m) && identical(r$state$outcome, "manual")) data.frame(longitude = r$state$longitude, latitude = r$state$latitude) else m
    }
    if (is.null(pts) || !nrow(pts)) return()
    pad <- if (map_all()) 0.002 else 0.01
    box <- c(min(pts$longitude) - pad, min(pts$latitude) - pad, max(pts$longitude) + pad, max(pts$latitude) + pad)
    colours <- c("#7c3aed", "#d97706", "#0891b2", "#be123c", "#15803d")
    for (i in seq_along(layers)) {
      s <- tryCatch(.boundary_shapes_in(con, layers[i], box), error = function(e) NULL)
      if (is.null(s)) next
      proxy <- leaflet::addPolygons(proxy, data = s, group = "areas", color = colours[(i - 1L) %% length(colours) + 1L],
        weight = 2, opacity = .8, fillOpacity = .04, options = leaflet::pathOptions(pane = "areas"), label = sprintf("%s: %s (%s)", layers[i], s$name, s$code),
        highlightOptions = leaflet::highlightOptions(weight = 3, fillOpacity = .12, bringToFront = FALSE))
    }
  })
  output$review_map_note <- shiny::renderUI({
    if (!is.na(placing())) return(shiny::div(class = "g-hint", shiny::tags$b("Click the map where this address is."),
      " ", shiny::actionLink("review_manual_stop", "Stop placing")))
    if (!map_all()) return(NULL)
    n <- nrow(all_points())
    shiny::div(class = "g-hint", if (n >= 20000L) "The first 20,000 rows the filter shows. Narrow the filter to see the rest."
                               else sprintf("%s rows the filter shows. Click a point to open its row.", format(n, big.mark = ",")))
  })
  output$review_links <- shiny::renderUI({
    r <- rec()
    sel <- r$cands[matched %in% TRUE & match_rank == pick()]
    pt <- if (nrow(sel)) c(sel$latitude[1L], sel$longitude[1L])
          else if (identical(r$state$outcome, "manual")) c(r$state$latitude, r$state$longitude)
    if (is.null(pt)) return(.app_hint("No point to show: nothing matched."))
    shiny::tagList(.app_map_links(as.numeric(pt[1L]), as.numeric(pt[2L])),
      shiny::div(class = "g-hint", "These links send only the point's coordinates to that site, and only when you click one."))
  })

  # ---- export ----
  export_name <- NULL
  output$review_export <- shiny::downloadHandler(
    filename = function() {
      p <- project()
      export_name <<- sprintf("%s-%s.%s", gsub("[^A-Za-z0-9_-]+", "-", .project_meta(p, "name")),
                              format(Sys.time(), "%Y%m%d-%H%M"), .app_choice(input$review_format, .GNAF_OUTPUT_FORMATS, "csv"))
      export_name
    },
    content = function(file) {
      p <- shiny::req(project())
      cols <- if (length(input$review_cols)) input$review_cols else .GNAF_OUTPUT_COLUMNS
      format <- .app_choice(input$review_format, .GNAF_OUTPUT_FORMATS, "csv")
      gnaf_project_export(p, file, format = format, cols = cols, excluded = !isTRUE(input$review_leave_out))
      record("Export the project", "Review", .app_r_call("gnaf_project_export", c("project", .app_r_value(export_name %||% basename(file)),
        if (!identical(cols, .GNAF_OUTPUT_COLUMNS)) paste("cols =", .app_r_vector(cols)),
        if (isTRUE(input$review_leave_out)) "excluded = FALSE")))
    })
  output$review_log <- shiny::downloadHandler(
    filename = function() sprintf("%s-decisions-%s.%s", gsub("[^A-Za-z0-9_-]+", "-", .project_meta(project(), "name")),
                                  format(Sys.time(), "%Y%m%d-%H%M"), .app_choice(input$review_format, .GNAF_OUTPUT_FORMATS, "csv")),
    content = function(file) {
      p <- shiny::req(project())
      .gnaf_write_query(p$con, "SELECT * FROM decisions ORDER BY decision_id", file,
                        .app_choice(input$review_format, .GNAF_OUTPUT_FORMATS, "csv"))
    })

  session$onSessionEnded(function() {
    job <- shiny::isolate(active())
    if (!is.null(job$worker) && job$worker$is_alive()) job$worker$kill()
    close_project()
  })
  list(active = active, project = project, current = current, pick = pick, rec = rec, queue = queue,
       progress = progress, filt = filt, groups = groups, group_key = group_key, quick = quick,
       all_points = all_points, saved_filters = saved_filters, bulk_preview = bulk_preview)
}

# ---- The background worker -------------------------------------------------------------

.app_project_worker <- function(project_path, lookup_path, read_only, options, candidates, chunk, progress_file,
                                again = FALSE) {
  project <- gnaf_project_open(project_path)
  on.exit(gnaf_project_close(project))
  con <- gnaf_connect(lookup_path, read_only = read_only)
  on.exit(gnaf_disconnect(con), add = TRUE)
  report <- function(done, total, pass) writeLines(sprintf("%s %.0f %.0f", pass, done, total), progress_file)
  .app_with_lookups(options, do.call(gnaf_project_geocode,
    c(list(project, con, candidates = candidates, chunk = chunk, progress = report, again = again), options)))
  invisible(TRUE)
}

.app_start_project_worker <- function(project_path, lookup_path, read_only, options, candidates, chunk, progress_file,
                                      again = FALSE) {
  pkg <- getNamespaceInfo(asNamespace("gnafr"), "path")
  callr::r_bg(function(pkg, ...) {
    if (file.exists(file.path(pkg, "Meta", "package.rds"))) {
      loadNamespace("gnafr", lib.loc = dirname(pkg))
    } else {
      pkgload::load_all(pkg, quiet = TRUE)
    }
    utils::getFromNamespace(".app_project_worker", "gnafr")(...)
  }, args = list(pkg, project_path, lookup_path, read_only, options, candidates, chunk, progress_file, again),
  supervise = TRUE)
}
