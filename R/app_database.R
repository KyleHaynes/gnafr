# Database: build the lookup, add addresses, see and remove sources, and look
# after the indexes and the match cache.

.APP_SOURCE_COLUMNS <- c(
  source = "The source's name.", pid_prefix = "The prefix of its address IDs, such as PLI.",
  loaded_at = "When it was loaded.", n_read = "Rows read from the source file.",
  n_added = "Addresses the source added, because G-NAF did not have them.",
  n_linked = "Addresses G-NAF already had: these are linked, so the source's point is kept but no duplicate is added.",
  median_distance_m = "For linked addresses, the typical distance between the source's point and G-NAF's.",
  n_far = "Linked addresses whose two points are more than 100 m apart."
)

.app_database_ui <- function() {
  ctl <- .app_input
  form_fields <- c(number_first = "Street number", street_name = "Street name", street_type = "Street type",
                   locality_name = "Suburb or town", state = "State", postcode = "Postcode",
                   longitude = "Longitude (optional)", latitude = "Latitude (optional)")
  card <- function(title, info, ...) bslib::card(.app_card_header(title, info), bslib::card_body(...))
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head", shiny::div(shiny::h2("Database"),
      shiny::p("Build the address lookup, add your own addresses, and look after it. Changes apply to the database that is open; nothing here runs while a batch is matching."))),
    shiny::div(class = "g-busy-note", .app_empty("A batch is running",
      shiny::tags$p("Database changes are switched off until it finishes, so the batch reads a stable lookup."))),
    shiny::uiOutput("db_overview"),
    bslib::layout_column_wrap(width = "460px", heights_equal = "row",
      card("Build the lookup", .app_info(title = "Building",
          shiny::tags$p("Loads G-NAF's Standard files for the chosen states into the open database, then builds the indexes gnafr needs: street aliases, the exact-label shortcut and the one-slip keys."),
          shiny::tags$p("Queensland alone takes a few minutes and about 2 GB of disk. Download G-NAF from ",
            shiny::tags$a(href = "https://data.gov.au/data/dataset/geocoded-national-address-file-g-naf", target = "_blank",
                          rel = "noopener", "data.gov.au"), ".")),
        ctl(shiny::textInput, "gnaf_dir", "G-NAF Standard folder", placeholder = "C:/data/G-NAF/G-NAF NOVEMBER 2026/Standard"),
        ctl(shiny::selectizeInput, "build_states", "States", selected = "QLD", multiple = TRUE,
            choices = c("ALL", "ACT", "NSW", "NT", "QLD", "SA", "TAS", "VIC", "WA")),
        ctl(shiny::textInput, "pli_path", "Queensland PLI (optional)", placeholder = "C:/data/DP_PROP_LOCATION_INDEX_QLD.zip"),
        shiny::div(class = "g-row",
          .app_go("Building\u2026", .app_locked(ctl(shiny::actionButton, "build", "Build", icon = shiny::icon("hammer"), class = "btn-primary"))),
          .app_go("Adding the PLI\u2026", .app_locked(ctl(shiny::actionButton, "load_pli", "Add the PLI only", icon = shiny::icon("plus"),
                          class = "btn-outline-primary"))))),
      card("Add your own addresses", .app_info(title = "Custom addresses and sources",
          lapply(.APP_HELP$add_kind$more, shiny::tags$p)),
        ctl(shiny::radioButtons, "add_kind", "Store them as", c("Custom addresses" = "custom", "A named source" = "source"), inline = TRUE),
        shiny::conditionalPanel("input.add_kind === 'source'", ctl(shiny::textInput, "source_name", "Source name", placeholder = "council")),
        ctl(shiny::radioButtons, "add_mode", "From", c("One address" = "one", "A CSV file" = "csv"), inline = TRUE),
        shiny::conditionalPanel("input.add_mode === 'csv'",
          ctl(shiny::fileInput, "add_file", "Address CSV", accept = ".csv", width = "100%"),
          shiny::conditionalPanel("input.add_kind === 'custom'", .app_hint("Needs columns number_first, street_name, street_type, locality_name, state and postcode. Optional: longitude, latitude, flat_type, flat_number and other address parts.")),
          shiny::conditionalPanel("input.add_kind === 'source'", .app_hint("Needs columns source_pid, street_name, locality_name, state, and number_first or lot_number. Optional: longitude, latitude, postcode, street_type."))),
        shiny::conditionalPanel("input.add_mode === 'one'",
          shiny::conditionalPanel("input.add_kind === 'source'", ctl(shiny::textInput, "source_pid", "Source's ID for it")),
          bslib::layout_column_wrap(width = "150px", !!!lapply(names(form_fields), function(id) ctl(shiny::textInput, id, form_fields[[id]])))),
        .app_locked(ctl(shiny::actionButton, "add_rows", "Save", icon = shiny::icon("floppy-disk"), class = "btn-primary"))),
      card("Loaded sources", .app_info(title = "Sources",
          shiny::tags$p("G-NAF, your custom addresses, and every named source loaded on top. Hover over a column heading for its meaning.")),
        reactable::reactableOutput("sources_table"),
        shiny::div(class = "g-row", style = "margin-top:10px;align-items:flex-end;",
          shiny::div(style = "min-width:200px;", ctl(shiny::selectInput, "remove_source", "Source to remove", choices = character())),
          shiny::div(style = "padding-bottom:16px;", .app_locked(ctl(shiny::actionButton, "remove", "Remove", icon = shiny::icon("trash"),
                                                                     class = "btn-outline-danger"))))),
      card("Upkeep", .app_info(title = "Indexes and the cache",
          shiny::tags$p("gnafr builds these itself. Rebuild them only after changing the tables yourself (outside gnafr), or when told an index is stale."),
          shiny::tags$p("The match cache remembers confident matches. Clear it after loading new addresses or upgrading gnafr, so old answers are not reused.")),
        shiny::uiOutput("upkeep_status"),
        shiny::uiOutput("cache_session"),
        shiny::div(class = "g-row",
          .app_locked(ctl(shiny::actionButton, "rebuild_exact", "Rebuild exact-label index", class = "btn-sm btn-outline-secondary")),
          .app_locked(ctl(shiny::actionButton, "rebuild_det", "Rebuild one-slip keys", class = "btn-sm btn-outline-secondary")),
          .app_locked(ctl(shiny::actionButton, "rebuild_locality", "Rebuild suburb index", class = "btn-sm btn-outline-secondary")),
          .app_locked(ctl(shiny::actionButton, "clear_cache", "Clear match cache", class = "btn-sm btn-outline-danger")))),
      card("Boundary layers", .app_info(title = "Geographies",
          shiny::tags$p("Boundary layers (SA2, local government area, ...) let a match carry the area it falls in. Add them in R with ",
                        shiny::tags$code("gnaf_add_geography()"), "; then pick them in Settings.")),
        reactable::reactableOutput("geographies_table"))))
}

# Counts for the overview tiles: one scan of the address table.
.app_db_counts <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_addresses")) return(NULL)
  a <- DBI::dbGetQuery(con, paste(
    "SELECT count(*) AS total,",
    "count(*) FILTER (WHERE alias_type IS NULL AND coalesce(source, 'gnaf') = 'gnaf') AS gnaf,",
    "count(*) FILTER (WHERE coalesce(source, 'gnaf') <> 'gnaf') AS other,",
    "count(*) FILTER (WHERE alias_type IS NOT NULL) AS aliases,",
    "string_agg(DISTINCT state, ', ' ORDER BY state) AS states",
    "FROM gnaf_addresses"))
  n <- function(table) if (DBI::dbExistsTable(con, table)) as.numeric(DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM %s", table))$n) else NA
  c(as.list(a), custom = n("custom_addresses"), cache = n("gnaf_match_cache"),
    exact = DBI::dbExistsTable(con, "gnaf_exact_index"), det = DBI::dbExistsTable(con, "gnaf_det_keys"))
}

.app_db_tiles <- function(k, info) {
  if (!isTRUE(info$connected)) return(.app_empty("No database is open",
    shiny::tags$p("Open one on the ", .app_nav_link("Home", "home"), " page. To build a new lookup, open a new file name there, then come back here.")))
  if (is.null(k)) return(.app_empty("This database is empty",
    shiny::tags$p("Use ", shiny::tags$b("Build the lookup"), " below to load G-NAF into it.")))
  f <- function(x) if (is.na(x)) "-" else format(x, big.mark = ",")
  shiny::div(class = "g-tiles",
    .app_tile(f(k$total), "rows in the lookup", tip = "Every row gnafr searches: addresses, alternative names and other sources' additions."),
    .app_tile(f(k$gnaf), "G-NAF addresses", "good", "Official G-NAF addresses, without alternative names."),
    .app_tile(f(k$aliases), "alternative names", "info", "Rows that are another name for an address, street or suburb."),
    .app_tile(f(k$other), "from other sources", "violet", "Addresses added by loaded sources such as the PLI."),
    .app_tile(f(k$custom), "custom addresses", tip = "Addresses you added yourself."),
    .app_tile(f(k$cache), "remembered matches", tip = "Rows in the match cache."),
    .app_tile(k$states %|NA|% "-", "states", tip = "States present in the lookup."),
    .app_tile(if (isTRUE(k$exact) && isTRUE(k$det)) "Ready" else "Missing", "indexes",
              if (isTRUE(k$exact) && isTRUE(k$det)) "good" else "warn",
              "The exact-label shortcut and the one-slip keys. Without them matching still works, more slowly."))
}

.app_database_server <- function(input, output, session, current_con, connection_info, busy,
                                 record = function(...) NULL) {
  refreshed <- shiny::reactiveVal(0L)
  counts <- shiny::reactive({
    refreshed()
    connection_info()
    con <- current_con()
    if (is.null(con)) return(NULL)
    tryCatch(.app_db_counts(con), error = function(e) NULL)
  })
  output$db_overview <- shiny::renderUI(.app_db_tiles(counts(), connection_info()))
  catalogue <- shiny::reactive({
    refreshed()
    connection_info()
    con <- shiny::req(current_con())
    if (DBI::dbExistsTable(con, "address_sources"))
      DBI::dbGetQuery(con, "SELECT * FROM address_sources ORDER BY source")
    else data.frame(source = character(), n_read = numeric(), n_added = numeric(), n_linked = numeric())
  })
  output$sources_table <- reactable::renderReactable({
    other <- catalogue()
    k <- counts()
    base <- data.frame(source = c("G-NAF", "Custom addresses"), n_added = c(k$gnaf %||% NA, k$custom %||% NA))
    base <- base[!is.na(base$n_added) & base$n_added > 0, , drop = FALSE]
    d <- as.data.frame(data.table::rbindlist(list(base, other), fill = TRUE, use.names = TRUE))
    d <- d[, c("source", setdiff(names(d), "source")), drop = FALSE]
    defs <- lapply(names(d), function(k) reactable::colDef(name = .gnaf_pretty_colname(k),
      header = function(value) shiny::tags$span(class = "g-th", `data-gnafr-tip` = unname(.APP_SOURCE_COLUMNS[k]) %|NA|% "", value),
      format = if (k %in% c("n_read", "n_added", "n_linked", "n_far")) reactable::colFormat(separators = TRUE)
               else if (k == "median_distance_m") reactable::colFormat(digits = 1)))
    names(defs) <- names(d)
    reactable::reactable(d, columns = defs, compact = TRUE, pagination = FALSE, sortable = FALSE,
                         theme = .gnaf_reactable_theme(), defaultColDef = reactable::colDef(na = "\u2014"))
  })
  output$geographies_table <- reactable::renderReactable({
    refreshed()
    con <- shiny::req(current_con())
    g <- tryCatch(as.data.frame(gnaf_list_geographies(con)), error = function(e) data.frame())
    if (!nrow(g)) g <- data.frame(note = "No boundary layers are registered.")
    reactable::reactable(g, compact = TRUE, pagination = FALSE, theme = .gnaf_reactable_theme())
  })
  output$upkeep_status <- shiny::renderUI({
    k <- counts()
    if (is.null(k)) return(NULL)
    yes <- function(x, what) .app_badge(paste(what, if (isTRUE(x)) "built" else "missing"), if (isTRUE(x)) "good" else "warn")
    shiny::div(class = "g-row", style = "margin-bottom:10px;", yes(k$exact, "Exact-label index"), yes(k$det, "One-slip keys"),
               .app_badge(sprintf("%s remembered matches", format(k$cache %|NA|% 0, big.mark = ",")), "muted"))
  })
  shiny::observe(shiny::updateSelectInput(session, "remove_source", choices = catalogue()$source))

  # Matches remembered since this session started, so a tester who forgot
  # testing mode can remove only their own answers (issue #47).
  started <- Sys.time()
  since <- function(con) {
    if (!DBI::dbExistsTable(con, "gnaf_match_cache")) return(0)
    DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM gnaf_match_cache WHERE cached_at >= '%s'",
                                 .cache_timestamp_string(started, "started")))$n
  }
  output$cache_session <- shiny::renderUI({
    input$nav
    counts()
    con <- current_con()
    if (is.null(con)) return(NULL)
    n <- tryCatch(as.numeric(since(con)), error = function(e) NA_real_)
    if (is.na(n)) return(NULL)
    at <- format(started, "%H:%M")
    if (n == 0) return(.app_hint(sprintf("Nothing has been added to the match cache since this session started at %s.", at)))
    shiny::div(class = "g-row", style = "margin-bottom:10px;",
      .app_hint(style = "margin:0;", sprintf("%s %s added to the match cache since this session started at %s.",
        format(n, big.mark = ","), if (n == 1) "answer was" else "answers were", at)),
      .app_locked(.app_input(shiny::actionButton, "cache_session_rollback", "Remove them",
                             class = "btn-sm btn-outline-danger")))
  })
  shiny::observeEvent(input$cache_session_rollback, run(
    function(con) suppressMessages(gnaf_cache_rollback(con, after = started, ask = FALSE)),
    "The matches remembered in this session are gone.", "Forget the matches remembered in this session",
    sprintf("gnaf_cache_rollback(con, after = as.POSIXct(%s, tz = \"UTC\"), ask = FALSE)",
            .app_r_value(format(started, "%Y-%m-%d %H:%M:%S", tz = "UTC")))))

  # `code` is the R that does the same thing: a string, or a function of the
  # connection returning one (called before the change, so it sees the inputs).
  run <- function(action, done = "Database updated.", title = NULL, code = NULL, why = NULL) {
    shiny::req(is.null(busy()), current_con())
    if (isTRUE(connection_info()$read_only)) {
      shiny::showNotification("The database is open read-only. Reopen it without Read-only to change it.", type = "warning")
      return()
    }
    shiny::withProgress(message = "Working...", value = 0.3, tryCatch({
      script <- if (is.function(code)) code() else code
      action(current_con())
      info <- connection_info()
      info$status <- gnaf_status(current_con())
      connection_info(info)
      # A linked source can change without changing the base row counts.
      refreshed(refreshed() + 1L)
      if (!is.null(title) && !is.null(script)) record(title, "Database", script, why = why)
      shiny::showNotification(done, type = "message")
    }, error = function(e) shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)))
  }
  build_states <- function() if ("ALL" %in% input$build_states) "ALL" else input$build_states
  shiny::observeEvent(input$build, run(function(con) {
    if (!length(input$build_states)) stop("Choose at least one state.")
    if (!nzchar(trimws(input$gnaf_dir %||% ""))) stop("Enter the G-NAF Standard folder.")
    pli <- trimws(input$pli_path %||% "")
    gnaf_build_db(con, trimws(input$gnaf_dir), build_states(), sources = if (nzchar(pli)) list(pli = pli))
  }, "The lookup is built.", "Build the lookup", function() {
    pli <- trimws(input$pli_path %||% "")
    .app_r_call("gnaf_build_db", c("con", .app_r_value(trimws(input$gnaf_dir %||% "")), .app_r_value(build_states()),
                                   if (nzchar(pli)) sprintf("sources = list(pli = %s)", .app_r_value(pli))))
  }, "Loads G-NAF's Standard files for these states and builds the indexes. Takes a few minutes for one state."))
  shiny::observeEvent(input$load_pli, run(function(con) {
    if (!nzchar(trimws(input$pli_path %||% ""))) stop("Enter the PLI file.")
    gnaf_load_pli(con, trimws(input$pli_path))
  }, "The PLI is loaded.", "Add Queensland's PLI",
  function() sprintf("gnaf_load_pli(con, %s)", .app_r_value(trimws(input$pli_path %||% "")))))
  add_rows <- function() {
    named <- identical(input$add_kind, "source")
    if (identical(input$add_mode, "csv")) {
      if (is.null(input$add_file)) stop("Choose a CSV to add.")
      return(list(rows = data.table::fread(file = input$add_file$datapath, colClasses = "character"), named = named,
                  upload = input$add_file$name))
    }
    fields <- c("number_first", "street_name", "street_type", "locality_name", "state", "postcode")
    if (named) fields <- c(fields, "source_pid")
    required <- if (named) setdiff(fields, c("postcode", "street_type")) else fields
    fields <- c(fields, "longitude", "latitude")
    vals <- lapply(stats::setNames(fields, fields), function(id) trimws(input[[id]] %||% ""))
    if (any(!nzchar(unlist(vals[required])))) stop("Fill in the required address fields.")
    rows <- as.data.table(lapply(vals, function(x) if (nzchar(x)) x else NA_character_))
    if (!named) rows[, address_label := paste(number_first, street_name, street_type, locality_name, state, postcode)]
    list(rows = rows, named = named)
  }
  add_code <- function(a) {
    rows <- if (!is.null(a$upload)) {
      sprintf("fread(%s, colClasses = \"character\")", .app_r_value(a$upload))
    } else {
      keep <- names(a$rows)[!vapply(a$rows, function(x) all(is.na(x)), logical(1))]
      .app_r_call("data.table", vapply(keep, function(k) paste(k, "=", .app_r_value(a$rows[[k]])), ""))
    }
    call <- if (a$named) .app_r_call("gnaf_add_source", c("con", rows, .app_r_value(trimws(input$source_name %||% ""))))
            else .app_r_call("gnaf_add", c("con", rows))
    paste0(if (!is.null(a$upload)) sprintf("# Uploaded to the app as %s: put the file's full path here.\n", a$upload), call)
  }
  shiny::observeEvent(input$add_rows, {
    a <- tryCatch(add_rows(), error = function(e) e)
    if (inherits(a, "error")) return(shiny::showNotification(conditionMessage(a), type = "error"))
    run(function(con) {
      if (a$named) {
        if (!nzchar(trimws(input$source_name %||% ""))) stop("Enter a source name.")
        gnaf_add_source(con, a$rows, trimws(input$source_name))
      } else {
        if (!DBI::dbExistsTable(con, "custom_addresses")) gnaf_init(con)
        gnaf_add(con, a$rows)
      }
    }, "Addresses saved.", if (a$named) paste("Add addresses to the source", trimws(input$source_name %||% ""))
       else "Add your own addresses", add_code(a))
  })
  shiny::observeEvent(input$rebuild_exact, run(function(con) gnaf_rebuild_exact_index(con), "Exact-label index rebuilt.",
                                               "Rebuild the exact-label index", "gnaf_rebuild_exact_index(con)"))
  shiny::observeEvent(input$rebuild_det, run(function(con) gnaf_rebuild_det_keys(con), "One-slip keys rebuilt.",
                                             "Rebuild the one-slip keys", "gnaf_rebuild_det_keys(con)"))
  shiny::observeEvent(input$rebuild_locality, run(function(con) gnaf_rebuild_locality_index(con), "Suburb index rebuilt.",
                                                  "Rebuild the suburb index", "gnaf_rebuild_locality_index(con)"))

  shiny::observeEvent(input$clear_cache, {
    shiny::req(is.null(busy()), current_con())
    shiny::showModal(shiny::modalDialog(title = "Clear the match cache?",
      "Every remembered match is forgotten. Matching still works; the next batch is slower until the cache fills again.",
      footer = shiny::tagList(.app_input(shiny::actionButton, "cancel_clear_cache", "Cancel"),
                              .app_input(shiny::actionButton, "confirm_clear_cache", "Clear it", class = "btn-danger"))))
  })
  shiny::observeEvent(input$cancel_clear_cache, shiny::removeModal())
  shiny::observeEvent(input$confirm_clear_cache, {
    shiny::removeModal()
    run(function(con) suppressMessages(gnaf_cache_clear(con, ask = FALSE)), "The match cache is empty.",
        "Clear the match cache", "gnaf_cache_clear(con, ask = FALSE)")
  })

  pending <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$remove, {
    source <- shiny::req(input$remove_source)
    shiny::req(is.null(busy()), source %in% catalogue()$source)
    pending(list(source = source, con = current_con()))
    shiny::showModal(shiny::modalDialog(title = paste("Remove", source, "from this database?"),
      "This deletes the source's addresses and its links to G-NAF addresses. It cannot be undone; you can load the source again later.",
      footer = shiny::tagList(.app_input(shiny::actionButton, "cancel_remove", "Cancel"),
                              .app_input(shiny::actionButton, "confirm_remove", "Remove source", class = "btn-danger"))))
  })
  shiny::observeEvent(input$cancel_remove, { pending(NULL); shiny::removeModal() })
  shiny::observeEvent(input$confirm_remove, {
    target <- shiny::req(pending())
    pending(NULL)
    shiny::removeModal()
    run(function(con) {
      if (!identical(con, target$con)) stop("The database has changed. Choose the source again.")
      gnaf_remove_source(con, target$source)
    }, "Source removed.", paste("Remove the source", target$source),
    sprintf("gnaf_remove_source(con, %s)", .app_r_value(target$source)))
  })
  list(counts = counts, refresh = function() refreshed(refreshed() + 1L))
}
