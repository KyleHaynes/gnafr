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

# The filter on that state, from the page's controls.
.app_review_where <- function(show = "todo", actions = character(), search = "") {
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
  term <- trimws(search %||% "")
  if (nzchar(term)) {
    t <- .sql_string(tolower(term))
    w <- c(w, sprintf(paste0("(contains(lower(coalesce(s.input_raw, '')), %1$s) OR contains(lower(coalesce(s.address_label, '')), %1$s)",
                             " OR CAST(s.gnafr_row AS VARCHAR) = %1$s)"), t))
  }
  paste(w, collapse = " AND ")
}

.app_review_queue <- function(con, where, page = 1L, size = .APP_REVIEW_PAGE) {
  from <- paste("FROM", .app_review_state_sql(), "WHERE", where)
  n <- as.numeric(DBI::dbGetQuery(con, paste("SELECT count(*) AS n", from))$n)
  pages <- max(1, ceiling(n / size))
  page <- min(max(1, page), pages)
  data <- DBI::dbGetQuery(con, sprintf(paste(
    "SELECT s.gnafr_row, s.matched, s.action, s.status, s.input_raw, s.address_label, s.outcome, s.flagged,",
    "s.included, s.in_queue %s ORDER BY s.gnafr_row LIMIT %d OFFSET %.0f"), from, size, (page - 1) * size))
  list(data = data, rows = n, page = page, pages = pages)
}

# The next (or previous) row after `from` that the filter shows. Wraps round
# to the start (or end) when `wrap`.
.app_review_step <- function(con, where, from, forward = TRUE, wrap = FALSE) {
  from <- if (is.na(from)) if (forward) 0L else .Machine$integer.max else from
  q <- function(cond, agg) DBI::dbGetQuery(con, sprintf("SELECT %s(s.gnafr_row) AS r FROM %s WHERE %s AND %s",
                                                        agg, .app_review_state_sql(), where, cond))$r
  r <- q(sprintf("s.gnafr_row %s %d", if (forward) ">" else "<", as.integer(from)), if (forward) "min" else "max")
  if (is.na(r) && wrap) r <- q("TRUE", if (forward) "min" else "max")
  as.integer(r)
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
  state <- if (nrow(history)) as.list(history[nrow(history), names(.PROJECT_BLANK)]) else .PROJECT_BLANK
  list(row = as.integer(row), input = input, best = best, cands = cands, history = history, state = state)
}

# The candidate to show first: the one chosen, if it is still listed, or the best.
.app_review_start_rank <- function(rec) {
  s <- rec$state
  if (!is.null(s$outcome) && !is.na(s$outcome) && s$outcome %in% c("accepted", "chosen") && nrow(rec$cands)) {
    hit <- which(rec$cands$address_detail_pid %in% s$address_detail_pid & rec$cands$matched %in% TRUE)
    if (length(hit)) return(rec$cands$match_rank[hit[1L]])
  }
  1L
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
              shiny::tags$p("The settings on the Settings page are used, and kept with the run."))),
            shiny::div(class = "g-row", style = "align-items:flex-end;",
              shiny::div(style = "width:130px;", ctl(shiny::numericInput, "review_candidates", "Candidates", value = 5L, min = 2L, max = 25L)),
              shiny::div(style = "padding-bottom:1px;", .app_go("Starting\u2026", .app_locked(ctl(shiny::actionButton, "review_geocode",
                "Geocode", icon = shiny::icon("play"), class = "btn-primary g-btn-go")))),
              shiny::uiOutput("review_cancel", inline = TRUE)),
            shiny::uiOutput("review_job")),
          shiny::div(
            .app_label("Export", .app_info(title = "The export",
              shiny::tags$p("Your rows, every column and in their order, with the match added in columns that start gnafr_: the address you accepted or chose, or the best match for rows not reviewed."),
              shiny::tags$p("gnafr_decision says what happened to each row: accepted automatically, accepted, chosen, can't geocode or still to review. Notes, flags, who and when come too."),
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
            ctl(shiny::checkboxGroupInput, "review_actions", "Action", inline = TRUE,
                choices = stats::setNames(names(.APP_GLOSSARY$action), vapply(.APP_GLOSSARY$action, `[[`, "", "label"))),
            shiny::div(style = "width:220px;", ctl(shiny::textInput, "review_search", "Find", placeholder = "Text or row number")),
            shiny::div(style = "padding-top:22px;", ctl(shiny::checkboxInput, "review_advance", "Move on after a decision", TRUE)),
            shiny::div(style = "padding-top:18px;margin-left:auto;", ctl(shiny::actionButton, "review_undo", "Undo",
              icon = shiny::icon("rotate-left"), class = "btn-sm btn-outline-secondary"))),
          shiny::uiOutput("review_counts"))),
        bslib::layout_columns(col_widths = c(3, 5, 4),
          bslib::card(class = "g-review-queue", .app_card_header("Queue", .app_info(title = "The queue",
              shiny::tags$p("The rows the filter above shows, in row order. Click one to open it."),
              shiny::tags$p("To review: rows that need a review and have no decision yet. Needs a review: every row whose best match is not Accept, decided or not."))),
            bslib::card_body(shiny::uiOutput("review_queue"),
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
              shiny::tags$p("The links below open Street View and other maps at the selected point, in a new tab. They send only the point's coordinates, and only when you click one."))),
            bslib::card_body(leaflet::leafletOutput("review_map", height = 420), shiny::uiOutput("review_links")))))),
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

.app_review_record_ui <- function(rec, pick, address_col = "", read_only = FALSE) {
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
    if (nrow(matched)) .app_review_cands_ui(cands, if (nrow(sel)) sel$match_rank else NA, s$address_detail_pid)
    else shiny::div(class = "alert alert-warning py-2 mb-2",
      shiny::tags$b("No match. "), (.app_term("match_status", .app_val(cands[1L], "match_status")) %||% list(short = ""))$short,
      " Mark it can't geocode, flag it to come back to, or exclude it."),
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
      if (!is.na(s$outcome)) btn("review_clear", "Clear decision", "eraser")),
    if (!read_only) shiny::div(class = "g-row", style = "align-items:flex-end;margin-top:6px;",
      shiny::div(style = "flex:1;", .app_input(shiny::textInput, "review_note", "Note", value = .app_na(s$note, ""),
                                              width = "100%", placeholder = "Why, for whoever looks next")),
      shiny::div(style = "padding-bottom:6px;", btn("review_save_note", "Save note", "floppy-disk"))),
    if (nrow(history)) shiny::tags$details(class = "g-review-history",
      shiny::tags$summary(sprintf("History (%d)", nrow(history))),
      shiny::tags$ol(lapply(rev(seq_len(nrow(history))), function(i) {
        h <- history[i, ]
        what <- switch(h$step, accept = if (identical(h$outcome, "chosen")) sprintf("chose %s", h$address_label)
                                       else sprintf("accepted %s", h$address_label),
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
  restore <- function(p) {
    meta <- .project_meta(p)
    show <- .app_choice(meta$review_show %||% "todo", .APP_REVIEW_SHOW, "todo")
    actions <- tryCatch(jsonlite::fromJSON(meta$review_actions %||% "[]"), error = function(e) character())
    shiny::updateSelectInput(session, "review_show", selected = show)
    shiny::updateCheckboxGroupInput(session, "review_actions", selected = as.character(actions))
    shiny::updateTextInput(session, "review_search", value = .app_na(meta$review_search %||% NA, ""))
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
        sprintf("candidates = %dL", job$candidates), .app_match_args(job$options))))
      record("Geocode the project", "Review", paste(code, collapse = "\n"),
             why = "Matches every row not yet geocoded, then fetches candidates for the rows that need a review.")
    }
    if (!is.null(p) && !p$read_only) .app_remember_project(p)
    if (is.na(shiny::isolate(current())) && !is.null(p)) restore(p)
    touch()
  }
  shiny::observeEvent(input$review_geocode, {
    if (!is.null(active()) || !is.null(busy_elsewhere())) return()
    p <- project()
    if (is.null(p)) return()
    if (p$read_only) return(shiny::showNotification("The project is open read-only.", type = "warning"))
    if (is.null(current_con())) return(shiny::showNotification("Open a lookup first, on the Home page.", type = "warning"))
    pr <- gnaf_project_progress(p)
    if (pr$to_geocode == 0 && pr$to_fetch == 0) return(shiny::showNotification("Every row is geocoded already.", type = "message"))
    tryCatch({
      opts <- match_options()
      opts$max_results <- NULL
      n <- suppressWarnings(as.integer(input$review_candidates))
      n <- if (length(n) == 1L && !is.na(n)) min(max(n, 2L), 25L) else 5L
      job <- list(id = basename(tempfile("geo-")), started = Sys.time(), options = opts, candidates = n,
                  total = pr$to_geocode + pr$to_fetch, project = p$path)
      info <- connection_info()
      if (isTRUE(prefs()$background) && app_state$owns_connection && !identical(info$path, ":memory:") &&
          .app_exclusive_connection(current_con())) {
        job$lookup <- info$path
        job$lookup_read_only <- isTRUE(info$read_only)
        job$progress <- tempfile("gnafr-progress-")
        release_connection()
        gnaf_project_close(p)
        job$worker <- .app_start_project_worker(job$project, job$lookup, job$lookup_read_only, opts, n,
                                                prefs()$chunk_size, job$progress)
        job_text("Starting R in the background and opening the lookup.")
      } else {
        job_text(sprintf("Geocoding %s rows. The app is busy until they are done.", format(job$total, big.mark = ",")))
      }
      active(job)
    }, error = function(e) finish(list(started = Sys.time()), e))
  })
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
                 chunk = shiny::isolate(prefs()$chunk_size)), job$options)))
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
  where <- shiny::reactive(.app_review_where(input$review_show %||% "todo", input$review_actions, search()))
  shiny::observeEvent(list(input$review_show, input$review_actions, search()), {
    page(1L)
    p <- shiny::isolate(project())
    if (!is.null(p) && !p$read_only) try(.project_set_meta(p, list(
      review_show = input$review_show %||% "todo", review_search = search(),
      review_actions = as.character(jsonlite::toJSON(as.character(input$review_actions %||% character()))))), silent = TRUE)
  }, ignoreInit = TRUE)
  queue <- shiny::reactive({
    changed()
    con <- con_of()
    shiny::req(con, DBI::dbIsValid(con))
    .app_review_queue(con, where(), page())
  })
  output$review_queue <- shiny::renderUI(.app_review_queue_ui(queue(), current()))
  output$review_page_text <- shiny::renderText({
    q <- queue()
    sprintf("%s rows \u00b7 page %d of %d", format(q$rows, big.mark = ","), q$page, q$pages)
  })
  shiny::observeEvent(input$review_prev_page, page(max(1L, page() - 1L)))
  shiny::observeEvent(input$review_next_page, page(min(queue()$pages, page() + 1L)))
  output$review_counts <- shiny::renderUI({
    pr <- progress()
    shiny::req(pr)
    shiny::div(class = "g-hint", style = "margin:4px 0 0;", sprintf(
      "Reviewed %s of %s that need a review%s.", format(pr$reviewed, big.mark = ","), format(pr$queue, big.mark = ","),
      if (pr$to_fetch > 0) sprintf(" \u00b7 %s still need their candidates fetched (press the Geocode button)",
                                   format(pr$to_fetch, big.mark = ",")) else ""))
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
  step <- function(forward = TRUE, todo = FALSE) {
    con <- con_of()
    shiny::req(con)
    w <- if (todo) .app_review_where("todo") else where()
    r <- .app_review_step(con, w, current(), forward, wrap = todo)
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
    k <- suppressWarnings(as.integer(input$review_map_marker_click$id))
    if (length(k) == 1L && !is.na(k)) set_pick(k)
  })
  output$review_record <- shiny::renderUI({
    p <- project()
    .app_review_record_ui(rec(), pick(), .app_na(.project_meta(p, "address_col"), ""), p$read_only)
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
      nxt <- .app_review_step(p$con, .app_review_where("todo"), row, TRUE, wrap = TRUE)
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
  shiny::observe({
    shiny::req(map_ready())
    r <- rec()
    if (identical(r$row, framed)) return()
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
  output$review_links <- shiny::renderUI({
    r <- rec()
    sel <- r$cands[matched %in% TRUE & match_rank == pick()]
    if (!nrow(sel)) return(.app_hint("No point to show: nothing matched."))
    shiny::tagList(.app_map_links(as.numeric(sel$latitude[1L]), as.numeric(sel$longitude[1L])),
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
       progress = progress)
}

# ---- The background worker -------------------------------------------------------------

.app_project_worker <- function(project_path, lookup_path, read_only, options, candidates, chunk, progress_file) {
  project <- gnaf_project_open(project_path)
  on.exit(gnaf_project_close(project))
  con <- gnaf_connect(lookup_path, read_only = read_only)
  on.exit(gnaf_disconnect(con), add = TRUE)
  report <- function(done, total, pass) writeLines(sprintf("%s %.0f %.0f", pass, done, total), progress_file)
  .app_with_lookups(options, do.call(gnaf_project_geocode,
    c(list(project, con, candidates = candidates, chunk = chunk, progress = report), options)))
  invisible(TRUE)
}

.app_start_project_worker <- function(project_path, lookup_path, read_only, options, candidates, chunk, progress_file) {
  pkg <- getNamespaceInfo(asNamespace("gnafr"), "path")
  callr::r_bg(function(pkg, ...) {
    if (file.exists(file.path(pkg, "Meta", "package.rds"))) {
      loadNamespace("gnafr", lib.loc = dirname(pkg))
    } else {
      pkgload::load_all(pkg, quiet = TRUE)
    }
    utils::getFromNamespace(".app_project_worker", "gnafr")(...)
  }, args = list(pkg, project_path, lookup_path, read_only, options, candidates, chunk, progress_file),
  supervise = TRUE)
}
