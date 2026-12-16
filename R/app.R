#' Launch the gnafr geocoder app
#'
#' A point-and-click front end to everything gnafr does, for people who would
#' rather not write R:
#'
#' * **Single search**: type one address and see every step: how it was read,
#'   each candidate, the verdict (accept, accept with changes or review), how
#'   its confidence was worked out point by point, the checks that apply, and
#'   every source's point on a map. The same search is shown as R code.
#' * **Batch**: paste addresses or use a CSV or RDS file, picking its address
#'   column from a preview. In the background, a batch is
#'   matched in pieces (100,000 addresses unless changed under Settings), with
#'   progress, and can be cancelled. With a connection passed in (`con =`) or background jobs
#'   off, it is matched in one go and the app waits until it finishes. Results come with a
#'   summary (how many to accept, check or review), a table that filters,
#'   searches and sorts across every page, a map, how each input was read,
#'   a text comparison, and downloads of every
#'   row, the best match per address, only those that need a check, or your
#'   own rows with the best match added in `gnafr_` columns.
#' * **Review**: a whole job, saved as a project file (see [gnaf_project]):
#'   start it from a CSV or RDS file, geocode it in two passes, go through
#'   the addresses that need a look one at a time (candidates side by side, a
#'   map with Street View links, accept, choose, can't geocode, flag, exclude,
#'   notes, undo and keyboard shortcuts), and export your rows with the
#'   matches and every decision. Reopening a project puts you back where you
#'   were.
#' * **Database**: build the lookup from G-NAF and Queensland's PLI, add your
#'   own addresses or a named source, remove a source, rebuild indexes and
#'   clear the match cache.
#' * **Settings**: every [gnaf_match()] option, explained, with presets and the
#'   equivalent R call, and how batches run (in the background, and the piece
#'   size).
#' * **R script**: everything done in the app (searches, batches, downloads
#'   and database changes) written as R code that does the same thing. Steps
#'   can be removed or given notes, and the script copied or downloaded and
#'   re-run with [source()].
#' * **Help**: what every label, code and column means. Every coloured label
#'   in the app links to its entry, and every control and column heading
#'   explains itself on hover. Hover tips can be switched off in the header,
#'   which also has a light/dark switch; both choices are remembered.
#'
#' The gear in the header opens **Options**: table spacing and text size, the
#' Batch columns and their order, default rows per page and sort, map
#' background and point limits, and what the R script
#' records. Options and match settings can be saved as your defaults, in
#' `tools::R_user_dir("gnafr", "config")` (or the file named by
#' `options(gnafr.app_options_file = ...)`), and are put back each time the
#' app starts.
#'
#' @param con Optional DBI connection created by [gnaf_connect()]. The app
#'   uses it and leaves it open when the session ends.
#' @param db_path Optional DuckDB path to pre-fill in the app and open on
#'   launch when `con` is `NULL`.
#' @param mode What the session is for. `"ask"` (default) asks when the app
#'   opens. `"work"` uses the usual settings. `"test"` is for testing the
#'   geocoder: the match cache is neither read nor written, so every address
#'   is worked out by the current code and no test address is left behind,
#'   and Options can also switch off the exact-label index and the one-slip
#'   keys. The checks before an accept stay on. Testing choices are not saved
#'   as defaults, and the Database page can remove the matches a session
#'   added to the cache.
#' @param launch.browser Passed to [shiny::runApp()] when `run = TRUE`.
#' @param run If `TRUE` (default), launches the app immediately. If `FALSE`,
#'   returns the [shiny::shiny.appobj()] for embedding or testing.
#' @return Invisibly returns the app object when `run = TRUE`, otherwise returns
#'   the app object.
#' @examples
#' \dontrun{
#' gnaf_app(db_path = "C:/data/gnaf_qld.duckdb")
#' }
#' @export
gnaf_app <- function(con = NULL, db_path = NULL, mode = c("ask", "work", "test"),
                     launch.browser = interactive(), run = TRUE) {
  .gnaf_require_app_packages()
  mode <- match.arg(mode)

  if (!is.null(con) && !inherits(con, "DBIConnection")) {
    stop("'con' must be a DBI connection returned by gnaf_connect()")
  }
  if (!is.null(db_path) && (!is.character(db_path) || length(db_path) != 1L)) {
    stop("'db_path' must be a single character string")
  }

  version <- tryCatch(as.character(utils::packageVersion("gnafr")), error = function(e) "dev")
  ui <- bslib::page_navbar(
    id = "nav",
    title = shiny::tags$span(shiny::tags$span(class = "g-brand-mark", shiny::icon("location-dot")),
                             "gnafr geocoder", shiny::tags$span(class = "g-brand-ver", version)),
    window_title = "gnafr geocoder",
    theme = .app_theme(),
    navbar_options = bslib::navbar_options(theme = "dark"),
    fillable = FALSE,
    header = shiny::tagList(.app_assets(), if (.app_has("offcanvas")) .app_options_ui(mode)),
    bslib::nav_panel("Home", value = "home", icon = shiny::icon("house"), .app_home_ui(db_path)),
    bslib::nav_panel("Single search", value = "search", icon = shiny::icon("magnifying-glass"), .app_inspect_ui()),
    bslib::nav_panel("Batch", value = "batch", icon = shiny::icon("table-list"), .app_batch_ui()),
    bslib::nav_panel("Review", value = "review", icon = shiny::icon("list-check"), .app_review_ui()),
    bslib::nav_panel("Database", value = "database", icon = shiny::icon("database"), .app_database_ui()),
    bslib::nav_panel("Settings", value = "settings", icon = shiny::icon("sliders"), .app_settings_ui()),
    bslib::nav_panel("R script", value = "script", icon = shiny::icon("code"), .app_script_ui()),
    if (!.app_has("offcanvas")) bslib::nav_panel("Options", value = "options", icon = shiny::icon("gear"),
      shiny::div(class = "g-page", bslib::card(bslib::card_body(.app_options_ui(mode))))),
    bslib::nav_panel("Help", value = "help", icon = shiny::icon("circle-question"),
      shiny::div(class = "g-page",
        shiny::div(class = "g-page-head", shiny::div(shiny::h2("What everything means"),
          shiny::p("Every label, code and column the geocoder shows, in plain words. Click a coloured label anywhere in the app to jump straight to its entry."))),
        bslib::card(bslib::card_body(.app_glossary_ui())))),
    bslib::nav_spacer(),
    bslib::nav_item(shiny::div(class = "g-head-tools",
      shiny::uiOutput("mode_pill", inline = TRUE),
      shiny::uiOutput("script_pill", inline = TRUE),
      shiny::uiOutput("conn_pill", inline = TRUE),
      shiny::tags$div(class = "form-check form-switch", `data-gnafr-tip` = "Show or hide these explanations when you hover over things. Your choice is remembered.",
        shiny::tags$input(class = "form-check-input", type = "checkbox", id = "gnafr-tips", checked = NA),
        shiny::tags$label(class = "form-check-label", `for` = "gnafr-tips", "Tooltips")),
      shiny::tags$span(`data-gnafr-tip` = "Switch between light and dark. Your choice is remembered.",
                       bslib::input_dark_mode(id = "color_mode", mode = "light")),
      if (.app_has("offcanvas")) shiny::tags$button(type = "button", class = "btn btn-sm g-gear", `data-gnafr-tip` = "Options: tables, columns, maps, batches, the R script, and saving your defaults.",
        `aria-label` = "Options", `data-bs-toggle` = "offcanvas", `data-bs-target` = "#options_panel", shiny::icon("gear"))))
  )

  server <- function(input, output, session) {
    prefs <- .app_options_server(input, output, session)
    app_mode <- .app_mode_server(input, output, session, mode)
    script <- .app_script_server(input, output, session, prefs)
    record <- script$record
    record_connect <- function(path, read_only) record("Open the lookup", "Home",
      function(again) .app_script_connect(path, read_only, again), kind = "connect")

    # Each session owns its connection state. Reactive values also invalidate
    # current_con() when the user connects or replaces a connection.
    app_state <- shiny::reactiveValues(con = con, owns_connection = FALSE)
    connection_info <- shiny::reactiveVal(list(connected = !is.null(con), path = db_path, status = NULL,
                                               read_only = FALSE))

    release_connection <- function() {
      owned <- shiny::isolate(app_state$owns_connection)
      connection <- shiny::isolate(app_state$con)
      if (isTRUE(owned) && !is.null(connection)) {
        try(gnaf_disconnect(connection, shutdown = .app_exclusive_connection(connection)), silent = TRUE)
      }
      app_state$con <- NULL
      app_state$owns_connection <- FALSE
    }
    current_con <- shiny::reactive(app_state$con)

    open <- function(path, read_only = FALSE) {
      tryCatch({
        # Also runs as the session starts, where reactive values cannot be read.
        connection <- gnaf_connect(path, read_only = read_only)
        app_state$con <- connection
        app_state$owns_connection <- TRUE
        connection_info(list(connected = TRUE, path = path, status = gnaf_status(connection),
                             read_only = read_only))
        TRUE
      }, error = function(e) {
        release_connection()
        connection_info(list(connected = FALSE, path = path, status = conditionMessage(e), read_only = read_only))
        FALSE
      })
    }
    if (!is.null(con)) {
      connection_info(list(connected = TRUE, path = if (is.null(db_path)) "Existing connection" else db_path,
                           status = tryCatch(gnaf_status(con), error = function(e) NULL), read_only = FALSE))
      record_connect(db_path, FALSE)
    } else if (!is.null(db_path) && nzchar(trimws(db_path))) {
      if (open(trimws(db_path))) record_connect(trimws(db_path), FALSE)
    }

    batch <- review <- NULL
    busy <- shiny::reactive({
      a <- if (!is.null(batch)) batch$active()
      b <- if (!is.null(review)) review$active()
      a %||% b
    })
    replace_lookup <- function(path) {
      batch$clear()
      inspection(NULL)
      release_connection()
      if (open(path, isTRUE(input$read_only))) {
        shiny::showNotification("Database open.", type = "message")
        record_connect(path, isTRUE(input$read_only))
      } else {
        shiny::showNotification(connection_info()$status, type = "error", duration = NULL)
      }
    }
    shiny::observeEvent(input$connect, {
      shiny::req(is.null(busy()), nzchar(trimws(input$db_path %||% "")))
      replace_lookup(trimws(input$db_path))
    })
    browsing <- .app_browse_server(input, output, session, busy, replace_lookup)

    match_options <- shiny::reactive({
      opts <- .app_match_options(input)
      # A read-only database cannot store matches in its cache.
      if (isTRUE(connection_info()$read_only)) opts$cache <- FALSE
      .app_mode_options(opts, app_mode(), input$test_exact_index %||% TRUE, input$test_det_keys %||% TRUE)
    })
    safe_options <- shiny::reactive(tryCatch(match_options(), error = function(e) e))
    db_path_now <- shiny::reactive(connection_info()$path)

    batch <- .app_batch_server(input, output, session, current_con, app_state,
                               connection_info, release_connection, match_options, prefs, record,
                               busy_elsewhere = function() if (!is.null(review)) review$active())
    open_lookup <- function(path, read_only = FALSE) {
      ok <- open(path, read_only)
      if (ok) record_connect(path, read_only)
      ok
    }
    review <- .app_review_server(input, output, session, current_con, connection_info, open_lookup, release_connection,
                                 app_state, batch$active, match_options, prefs, record)
    shiny::observe(session$sendCustomMessage("gnafr-busy", !is.null(busy())))
    database <- .app_database_server(input, output, session, current_con, connection_info, busy, record)
    inspection <- .app_inspect_server(input, output, session, current_con, busy, match_options, db_path_now,
                                      prefs, record)

    # Options that set a starting value on another page.
    shiny::observeEvent(input$opt_inspect_n, shiny::updateNumericInput(session, "inspect_n", value = prefs()$inspect_n),
                        ignoreInit = TRUE)
    shiny::observeEvent(input$opt_page_size, for (view in c("matches", "parsed", "compare"))
      shiny::updateSelectInput(session, paste0(view, "_size"), selected = input$opt_page_size), ignoreInit = TRUE)

    # Presets.
    for (id in names(.APP_PRESETS)) local({
      preset <- id
      shiny::observeEvent(input[[paste0("preset_", preset)]], {
        .app_apply_preset(session, preset)
        shiny::showNotification(paste("Settings:", .APP_PRESETS[[preset]]$label), type = "message", duration = 3)
      })
    })
    shiny::observeEvent(input$preset_standard_top, .app_apply_preset(session, "standard"))

    # Boundary layers available in this database.
    shiny::observe({
      connection_info()
      con2 <- shiny::isolate(current_con())
      geo <- if (is.null(con2)) character() else tryCatch(gnaf_list_geographies(con2)$name, error = function(e) character())
      choices <- if (length(geo)) c("All registered" = "__all__", geo) else character()
      shiny::updateSelectizeInput(session, "geographies", choices = choices,
                                  selected = intersect(shiny::isolate(input$geographies), choices))
    })

    session$onSessionEnded(function() release_connection())

    output$conn_pill <- shiny::renderUI({
      info <- connection_info()
      if (isTRUE(info$connected)) {
        name <- basename(info$path %||% "connection")
        .app_tip(shiny::tags$a(class = "g-conn on", href = "#", `data-gnafr-nav` = "home",
          shiny::tags$span(class = "dot"), name, if (isTRUE(info$read_only)) " (read-only)"),
          paste("Open:", info$path %||% "an existing connection"))
      } else {
        .app_tip(shiny::tags$a(class = "g-conn", href = "#", `data-gnafr-nav` = "home",
          shiny::tags$span(class = "dot"), "No database"), "Open a lookup on the Home page.")
      }
    })
    output$connection_status <- shiny::renderUI({
      info <- connection_info()
      if (isTRUE(info$connected)) {
        shiny::div(class = "g-row", .app_badge("Open", "good"),
          shiny::tags$span(class = "g-hint", style = "margin:0;", shiny::tags$code(info$path %||% "Existing connection"),
                           if (isTRUE(info$read_only)) " \u00b7 read-only"))
      } else {
        shiny::div(class = "g-row", .app_badge("Not open", "bad"),
                   shiny::tags$span(class = "g-hint", style = "margin:0;", info$status %||% "Enter a path and press Open."))
      }
    })
    output$home_overview <- shiny::renderUI(.app_db_tiles(database$counts(), connection_info()))
    output$settings_code <- shiny::renderUI({
      opts <- safe_options()
      if (inherits(opts, "error")) return(.app_hint(conditionMessage(opts)))
      shiny::tags$pre(class = "g-code", id = "settings_code_text",
                    .app_r_code(opts, "10 St James Ct, Tamborine Mountain QLD 4272", db_path = db_path_now()))
    })
    output$weights_check <- shiny::renderUI({
      w <- suppressWarnings(as.numeric(c(input$w_postcode, input$w_suburb, input$w_street_name,
                                         input$w_street_type, input$w_number, input$w_flat)))
      total <- sum(w, na.rm = TRUE)
      if (isTRUE(all.equal(total, 100))) .app_badge("Adds up to 100", "good")
      else .app_badge(sprintf("Adds up to %g: must be 100", total), "bad", "Matching is blocked until the weights add up to 100.")
    })
    output$inspect_settings <- shiny::renderUI(.app_settings_summary(safe_options()))
    output$batch_settings <- shiny::renderUI(.app_settings_summary(safe_options()))
  }

  app <- shiny::shinyApp(ui = ui, server = server, onStart = function() {
    if (is.null(getOption("shiny.maxRequestSize"))) {
      options(shiny.maxRequestSize = 100 * 1024^2)
      shiny::onStop(function() options(shiny.maxRequestSize = NULL))
    }
  })
  if (!isTRUE(run)) {
    return(app)
  }

  shiny::runApp(app, launch.browser = launch.browser)
  invisible(app)
}

.app_home_ui <- function(db_path) {
  ctl <- .app_input
  step <- function(icon, title, text, panel, button) bslib::card(bslib::card_body(
    shiny::div(style = "display:flex;gap:12px;align-items:flex-start;",
      shiny::tags$span(class = "g-brand-mark", style = "width:34px;height:34px;flex:none;", shiny::icon(icon)),
      shiny::div(shiny::tags$div(style = "font-weight:650;font-size:1.02rem;margin-bottom:4px;", title),
        shiny::tags$div(class = "g-hint", text),
        shiny::tags$a(href = "#", class = "btn btn-sm btn-outline-primary", `data-gnafr-nav` = panel, button)))))
  actions <- .APP_GLOSSARY$action
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head", shiny::div(shiny::h2("Australian address matching"),
      shiny::p("Match addresses against the Geocoded National Address File (G-NAF) and other sources you load, and see exactly why each one matched. Everything runs on this computer: no address leaves it. Map backgrounds are fetched from the internet, and the Street View and map links on the Review page send a point's coordinates (never an address), only when you click one."))),
    bslib::layout_columns(col_widths = c(5, 7),
      bslib::card(class = "g-accent-card", .app_card_header("Open a lookup", .app_info(title = "The lookup",
          shiny::tags$p("gnafr matches against a DuckDB file built from G-NAF. Open one you have built, or type a new file name and build it on the Database page."),
          shiny::tags$p("In R: ", shiny::tags$code("gnaf_app(db_path = \"C:/data/gnaf_qld.duckdb\")"), " opens it for you."))),
        bslib::card_body(
          shiny::div(class = "g-path-row",
            ctl(shiny::textInput, "db_path", "Database file", value = db_path %||% "", placeholder = "C:/data/gnaf_qld.duckdb",
                width = "100%"),
            .app_locked(ctl(shiny::actionButton, "browse_lookup", "Browse", icon = shiny::icon("folder-open"),
                            class = "btn-outline-primary"))),
          shiny::div(class = "g-row",
            .app_locked(ctl(shiny::actionButton, "connect", "Open", icon = shiny::icon("plug"), class = "btn-primary")),
            ctl(shiny::checkboxInput, "read_only", "Read-only", FALSE)),
          shiny::uiOutput("connection_status"))),
      bslib::card(.app_card_header("What's in it"), bslib::card_body(shiny::uiOutput("home_overview")))),
    bslib::layout_column_wrap(width = "300px",
      step("magnifying-glass", "Check one address", "See how it is read, every candidate, the confidence worked out point by point, and the map.",
           "search", "Single search"),
      step("table-list", "Match a list", "Paste addresses or use a CSV of any size. Get a summary, filter the results, map them and download them.",
           "batch", "Batch"),
      step("list-check", "Review a whole file", "Geocode a file as a project, go through the addresses that need a look one by one, and export your rows with every decision. Pick up where you left off.",
           "review", "Review"),
      step("database", "Build or extend the lookup", "Load G-NAF and Queensland's PLI, add your own addresses, and look after the indexes.",
           "database", "Database"),
      step("circle-question", "Learn what the results mean", "Every label, code and column explained in plain words.",
           "help", "Help")),
    bslib::card(.app_card_header("Reading a result in ten seconds", NULL, .app_nav_link("Everything explained", "help")),
      bslib::card_body(
        shiny::tags$p(class = "g-hint", "Every match gets an action. Hover over one for a summary, or click it for the full explanation."),
        bslib::layout_column_wrap(width = "260px", !!!lapply(names(actions), function(a) shiny::div(
          .app_term_badge("action", a, "lg"), shiny::tags$p(class = "g-hint", style = "margin-top:6px;", actions[[a]]$short)))),
        shiny::tags$p(class = "g-hint", style = "margin-top:8px;",
          "Behind each action is a confidence from 0 to 100, a match level (how far down the address it reaches) and a match code for each part of the address."))))
}
