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
      card("Boundary layers", .app_info(title = "Boundary layers",
          shiny::tags$p("The areas an address falls in: ABS statistical areas (SA1 to SA4), council areas, school catchments, electorates, police and health regions. Pick layers in the list, download them, then add them to the lookup."),
          shiny::tags$p("Adding a layer works out once which area every address point is in, so matching with it later costs almost nothing. Queensland takes from a few seconds to a few minutes a layer. Then pick the layers in Settings, under Add areas from boundary layers, and they appear in Batch, Review and the exports."),
          shiny::tags$p("A point within 10 m of a boundary, or in two overlapping areas (some school catchments), is marked uncertain, because the address point itself is only so precise."),
          shiny::tags$p("If a download is blocked (a work firewall), download the file by hand from the publisher's page and put it in the folder: the message says which file and where. The folder can be a shared copy.")),
        shiny::div(class = "g-row", style = "align-items:flex-end;",
          shiny::div(style = "flex:1;min-width:240px;", ctl(shiny::textInput, "boundary_dir", "Folder for downloaded layers",
                                                            value = gnaf_boundary_dir(), width = "100%")),
          shiny::div(style = "padding-bottom:16px;", ctl(shiny::actionButton, "boundary_dir_set", "Use this folder",
                                                         class = "btn-sm btn-outline-secondary"))),
        reactable::reactableOutput("boundary_table"),
        shiny::div(class = "g-row", style = "margin-top:8px;",
          .app_locked(ctl(shiny::actionButton, "boundary_download", "Download", icon = shiny::icon("download"),
                          class = "btn-sm btn-outline-primary")),
          .app_locked(ctl(shiny::actionButton, "boundary_add", "Add to the lookup", icon = shiny::icon("layer-group"),
                          class = "btn-sm btn-primary")),
          .app_locked(ctl(shiny::actionButton, "boundary_remove", "Remove from the lookup", icon = shiny::icon("trash"),
                          class = "btn-sm btn-outline-danger"))),
        shiny::uiOutput("boundary_attribution"),
        shiny::tags$details(class = "g-more-filters", shiny::tags$summary("A boundary file of your own"),
          ctl(shiny::textInput, "boundary_file", "File", width = "100%",
              placeholder = "C:/data/catchments.gpkg, .shp, .zip, .geojson, .kml or .csv with WKT"),
          shiny::div(class = "g-row", style = "align-items:flex-end;",
            ctl(shiny::actionButton, "boundary_preview", "Look at it", class = "btn-sm btn-outline-secondary"),
            shiny::div(style = "width:160px;", ctl(shiny::textInput, "boundary_name", "Name in the lookup", placeholder = "catchments"))),
          shiny::uiOutput("boundary_file_preview")),
        .app_label("Registered geographies"),
        reactable::reactableOutput("geographies_table"))))
}

# The catalogue, for the Database page: what each layer is, where it is from,
# and whether it is downloaded or in the lookup.
.app_boundary_table <- function(cat) {
  d <- data.frame(layer = cat$layer, title = cat$title, kind = cat$kind, publisher = cat$publisher,
                  edition = cat$edition, licence = cat$licence, areas = cat$features - cat$empty,
                  downloaded = ifelse(cat$downloaded, "\u2713", ""),
                  size_mb = if ("size_mb" %in% names(cat)) cat$size_mb else NA_real_,
                  in_lookup = if ("in_lookup" %in% names(cat)) ifelse(cat$in_lookup, "\u2713", "") else "",
                  stringsAsFactors = FALSE)
  reactable::reactable(d, selection = "multiple", onClick = "select", compact = TRUE, searchable = TRUE,
    groupBy = NULL, pagination = TRUE, defaultPageSize = 8, theme = .gnaf_reactable_theme(),
    defaultColDef = reactable::colDef(na = "\u2014"),
    columns = list(layer = reactable::colDef(show = FALSE), title = reactable::colDef(name = "Layer", minWidth = 200),
                   kind = reactable::colDef(name = "Kind", minWidth = 130), publisher = reactable::colDef(name = "Publisher", minWidth = 150),
                   edition = reactable::colDef(name = "Edition", width = 70), licence = reactable::colDef(name = "Licence", minWidth = 100),
                   areas = reactable::colDef(name = "Areas", width = 70, format = reactable::colFormat(separators = TRUE)),
                   downloaded = reactable::colDef(name = "Downloaded", width = 95, align = "center"),
                   size_mb = reactable::colDef(name = "MB", width = 65, format = reactable::colFormat(digits = 1)),
                   in_lookup = reactable::colDef(name = "In lookup", width = 80, align = "center")))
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
    else g$columns <- vapply(g$columns, paste, "", collapse = ", ")
    reactable::reactable(g, compact = TRUE, pagination = FALSE, theme = .gnaf_reactable_theme())
  })

  # ---- boundary layers ----
  boundary_dir <- shiny::reactiveVal(gnaf_boundary_dir())
  shiny::observeEvent(input$boundary_dir_set, {
    d <- trimws(input$boundary_dir %||% "")
    if (!nzchar(d)) return()
    options(gnafr.boundary_dir = d)
    boundary_dir(gnaf_boundary_dir())
    record("Use a folder for boundary layers", "Database", sprintf("options(gnafr.boundary_dir = %s)", .app_r_value(d)))
    shiny::showNotification(paste("Boundary layers go in", boundary_dir()), type = "message")
  })
  boundaries <- shiny::reactive({
    refreshed()
    connection_info()
    con <- current_con()
    tryCatch(gnaf_boundary_layers(boundary_dir(), con), error = function(e) gnaf_boundary_layers(boundary_dir()))
  })
  output$boundary_table <- reactable::renderReactable(.app_boundary_table(boundaries()))
  picked <- function() {
    i <- reactable::getReactableState("boundary_table", "selected")
    if (!length(i)) { shiny::showNotification("Pick one or more layers in the list first.", type = "warning"); return(NULL) }
    boundaries()$layer[i]
  }
  writable <- function() {
    if (!isTRUE(connection_info()$read_only)) return(TRUE)
    shiny::showNotification("The database is open read-only. Reopen it without Read-only to change it.", type = "warning")
    FALSE
  }
  changed_lookup <- function() {
    info <- connection_info()
    info$status <- tryCatch(gnaf_status(current_con()), error = function(e) info$status)
    info$boundary_changes <- (info$boundary_changes %||% 0) + 1   # so pages showing the layers refresh
    connection_info(info)
    refreshed(refreshed() + 1L)
  }
  shiny::observeEvent(input$boundary_download, {
    shiny::req(is.null(busy()))
    layers <- picked()
    if (is.null(layers)) return()
    res <- shiny::withProgress(message = "Downloading boundary layers", value = 0, {
      gnaf_boundary_download(layers, boundary_dir(), quiet = TRUE, progress = function(done, total, layer)
        shiny::setProgress(done / total, detail = if (nzchar(layer)) layer else NULL))
    })
    record("Download boundary layers", "Database", .app_r_call("gnaf_boundary_download", .app_r_value(layers)))
    refreshed(refreshed() + 1L)
    for (i in seq_len(nrow(res)))
      shiny::showNotification(paste0(res$layer[i], ": ", res$message[i]), type = if (res$ok[i]) "message" else "error",
                              duration = if (res$ok[i]) 6 else NULL)
  })
  shiny::observeEvent(input$boundary_add, {
    shiny::req(is.null(busy()), current_con())
    layers <- picked()
    if (is.null(layers) || !writable()) return()
    cat <- boundaries()
    missing <- layers[!cat$downloaded[match(layers, cat$layer)]]
    if (length(missing)) return(shiny::showNotification(paste("Download these first:", paste(missing, collapse = ", ")),
                                                        type = "warning"))
    con <- current_con()
    shiny::withProgress(message = "Adding boundary layers", value = 0, {
      for (j in seq_along(layers)) {
        shiny::setProgress((j - 1) / length(layers), detail = paste(layers[j], "- reading"))
        r <- tryCatch(gnaf_add_boundary(con, layers[j], dir = boundary_dir(), replace = TRUE, verbose = FALSE,
          progress = function(done, total) shiny::setProgress((j - 1 + done / total) / length(layers),
                                                              detail = sprintf("%s - %s of %s points", layers[j],
                                                                               format(done, big.mark = ","), format(total, big.mark = ",")))),
          error = function(e) e)
        if (inherits(r, "error")) shiny::showNotification(paste0(layers[j], ": ", conditionMessage(r)), type = "error", duration = NULL)
        else shiny::showNotification(sprintf("%s: %s points in an area, %s uncertain (two areas, or near an edge). %.0f s.",
          layers[j], format(r$in_an_area, big.mark = ","), format(r$near_edge + r$in_two_or_more, big.mark = ","), r$seconds),
          type = "message", duration = 8)
      }
    })
    record("Add boundary layers to the lookup", "Database", paste(vapply(layers, function(l)
      .app_r_call("gnaf_add_boundary", c("con", .app_r_value(l), "replace = TRUE")), ""), collapse = "\n"),
      why = "Works out once which area every address is in, so matches can carry the areas.")
    changed_lookup()
  })
  shiny::observeEvent(input$boundary_remove, {
    shiny::req(is.null(busy()), current_con())
    layers <- picked()
    if (is.null(layers) || !writable()) return()
    for (l in layers) gnaf_remove_boundary(current_con(), l)
    record("Remove boundary layers", "Database", paste(sprintf("gnaf_remove_boundary(con, %s)", .app_r_value(layers)), collapse = "\n"))
    changed_lookup()
    shiny::showNotification(paste("Removed:", paste(layers, collapse = ", ")), type = "message")
  })
  output$boundary_attribution <- shiny::renderUI({
    refreshed()
    connection_info()
    con <- current_con()
    b <- if (is.null(con)) NULL else tryCatch(gnaf_list_boundaries(con), error = function(e) NULL)
    if (is.null(b) || !nrow(b)) return(NULL)
    shiny::div(class = "g-hint", style = "margin-top:8px;", shiny::tags$b("In the lookup: "),
      lapply(seq_len(nrow(b)), function(i) shiny::tags$span(
        if (i > 1) "; ", b$title[i], if (!is.na(b$publisher[i])) paste0(", ", b$publisher[i]),
        if (!is.na(b$edition[i])) paste0(" (", b$edition[i], ")"),
        if (!is.na(b$licence[i])) paste0(", ", b$licence[i]),
        if (!is.na(b$source_url[i])) shiny::tagList(", ", shiny::tags$a(href = b$source_url[i], target = "_blank",
                                                                         rel = "noopener", "source")))),
      ". Show this attribution wherever you use the areas.")
  })
  # A file of the user's own: look at its columns, pick the code and name.
  own <- shiny::reactiveVal(NULL)
  shiny::observeEvent(input$boundary_preview, {
    path <- trimws(input$boundary_file %||% "")
    x <- tryCatch(.boundary_read_file(path), error = function(e) e)
    if (inherits(x, "error")) { own(NULL); return(shiny::showNotification(conditionMessage(x), type = "error")) }
    own(list(path = path, shapes = x))
    if (!nzchar(trimws(input$boundary_name %||% "")))
      shiny::updateTextInput(session, "boundary_name", value = tolower(gsub("[^A-Za-z0-9]+", "_", tools::file_path_sans_ext(basename(path)))))
  })
  output$boundary_file_preview <- shiny::renderUI({
    o <- own()
    if (is.null(o)) return(NULL)
    attrs <- sf::st_drop_geometry(o$shapes)
    cols <- names(attrs)
    guess <- function(p) { k <- grep(p, cols, ignore.case = TRUE, value = TRUE); if (length(k)) k[1] else cols[1] }
    shiny::tagList(
      shiny::div(class = "g-hint", sprintf("%s areas, datum %s. First rows:", format(nrow(attrs), big.mark = ","),
                                          sf::st_crs(o$shapes)$input %||% "unknown")),
      shiny::div(class = "g-kv-wrap", shiny::tags$table(class = "g-kv",
        shiny::tags$tr(lapply(cols, shiny::tags$th)),
        lapply(seq_len(min(3L, nrow(attrs))), function(i) shiny::tags$tr(lapply(cols, function(k)
          shiny::tags$td(substr(as.character(attrs[[k]][i]), 1, 40))))))),
      shiny::div(class = "g-row", style = "align-items:flex-end;",
        shiny::div(style = "width:200px;", shiny::selectInput("boundary_code_col", "Area code", cols, selected = guess("code|_id$"))),
        shiny::div(style = "width:200px;", shiny::selectInput("boundary_name_col", "Area name", cols, selected = guess("name"))),
        shiny::div(style = "padding-bottom:16px;", .app_locked(shiny::actionButton("boundary_add_own", "Add to the lookup",
                                                                                     class = "btn-sm btn-primary")))))
  })
  shiny::observeEvent(input$boundary_add_own, {
    o <- own()
    shiny::req(o, current_con(), is.null(busy()))
    if (!writable()) return()
    name <- trimws(input$boundary_name %||% "")
    r <- shiny::withProgress(message = "Adding the layer", value = 0, tryCatch({
      shapes <- .boundary_standard(o$shapes, input$boundary_code_col, input$boundary_name_col)
      gnaf_add_boundary(current_con(), shapes, name = name, replace = TRUE, verbose = FALSE,
                        progress = function(done, total) shiny::setProgress(done / total))
    }, error = function(e) e))
    if (inherits(r, "error")) return(shiny::showNotification(conditionMessage(r), type = "error", duration = NULL))
    record("Add a boundary file to the lookup", "Database", paste(
      sprintf("areas <- gnaf_boundary_read(%s, code_col = %s, name_col = %s)", .app_r_value(o$path),
              .app_r_value(input$boundary_code_col), .app_r_value(input$boundary_name_col)),
      sprintf("gnaf_add_boundary(con, areas, name = %s, replace = TRUE)", .app_r_value(name)), sep = "\n"))
    changed_lookup()
    shiny::showNotification(sprintf("%s: %s points in an area.", name, format(r$in_an_area, big.mark = ",")), type = "message")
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
