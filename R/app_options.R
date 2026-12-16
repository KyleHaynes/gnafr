# Options: how the app looks and behaves, as opposed to how addresses are
# matched (Settings). Opened from the gear in the header and grouped into
# labelled sections. Options and match settings can be saved together as
# "my defaults" and are then put back each time the app starts.

# Each option: its default, the kind of control (so a saved value can be put
# back), and its hover tip and longer note.
.APP_OPTIONS <- list(
  density = list(default = "compact", kind = "radio",
    tip = "How tightly table rows are packed."),
  font = list(default = 12, kind = "numeric",
    tip = "Text size in the results tables, in pixels. Headings scale with it."),
  striped = list(default = FALSE, kind = "checkbox",
    tip = "Shade every other row, which helps when reading across wide tables."),
  wrap = list(default = TRUE, kind = "checkbox",
    tip = "Let long addresses wrap onto a second line. Off keeps one line per row and cuts long text short."),
  show_absent = list(default = FALSE, kind = "checkbox",
    tip = "Show match codes for parts that neither address has (a dash), as well as the ones that matter."),
  batch_cols = list(default = c("input_id", "match_rank", "input_raw", "address_label", "action", "confidence", "status",
                                "match_level", "match_basis", "match_codes", "text_similarity", "n_sources",
                                "address_detail_pid"),
    kind = "selectize",
    tip = "The columns of the Batch results table, in the order picked. Drop one with its x; type to add one.",
    more = c("Without the Raw input column, your input is shown beneath the matched address instead. The Inspect button is always first.",
             "Columns added under More columns on the Batch page are shown after these.")),
  page_size = list(default = "12", kind = "select",
    tip = "Rows on each page of the Batch tables when a batch finishes."),
  sort = list(default = "", kind = "select",
    tip = "How the Batch results are ordered when a batch finishes. You can still change it on the page."),
  sort_desc = list(default = FALSE, kind = "checkbox",
    tip = "Largest values first for the default order."),
  inspect_n = list(default = 5L, kind = "numeric",
    tip = "How many candidates Single search shows, unless you change it on the page."),
  basemap = list(default = "osm", kind = "select",
    tip = "The background of both maps.",
    more = c("Street map is OpenStreetMap. Satellite is Esri's World Imagery, useful for seeing which building a point lands on. All need an internet connection; the points do not.")),
  map_lines = list(default = TRUE, kind = "checkbox",
    tip = "On the Single search map, draw a line from each candidate to other sources' points for the same address."),
  point_size = list(default = 5, kind = "numeric",
    tip = "Size of the points on the Batch map."),
  map_points = list(default = 5000, kind = "numeric",
    tip = "Most points the Batch map draws. Above this a random sample is shown, so the map stays quick.",
    more = c("The sample is the same each time for the same batch. Up to about 20,000 is fine on most computers.")),
  background = list(default = TRUE, kind = "checkbox",
    tip = "Match in a separate R process, so the app stays usable while a batch runs.",
    more = c("On (usual): you can keep using the app, watch progress and press Cancel. Starting the separate process adds a few seconds.",
             "Off: the batch is matched in one go and the app waits until it finishes, with no progress bar and no Cancel. Turn it off if a firewall or antivirus stops R from starting another process.",
             "Only possible when the app opened the database itself (not one passed in with con =).")),
  chunk_size = list(default = .APP_BATCH_CHUNK, kind = "numeric",
    tip = "How many addresses a background batch matches at a time. Larger is faster; smaller shows progress sooner and uses less memory.",
    more = c("Speed: every piece pays the same start-up cost, and small pieces are matched less efficiently, so many small pieces are much slower overall. 100,000 suits most work.",
             "In one test on one desktop, 100,000 addresses took 65 seconds in one piece, 66 in pieces of 50,000, 86 in pieces of 25,000 and 148 in pieces of 10,000. So 50,000 gives a halfway update almost free.",
             "Seeing progress: the progress bar and time left only move when a piece finishes. A batch no bigger than one piece shows no progress until it is done.",
             "Your computer: each piece is held in memory until it is saved. If a large batch runs short of memory or the computer becomes sluggish, use smaller pieces.",
             "The answers are the same whatever the size.")),
  record = list(default = TRUE, kind = "checkbox",
    tip = "Add each search, batch, download and database change to the R script."),
  comments = list(default = TRUE, kind = "checkbox",
    tip = "Explain each step of the R script in a comment above it."),
  extras = list(default = TRUE, kind = "checkbox",
    tip = "After each match, add the calls that show its checks (gnaf_match_diagnostics) and its sources' points (gnaf_join_sources)."),
  notify = list(default = TRUE, kind = "checkbox",
    tip = "Show a short note each time a step is added to the R script.")
)

.app_option_defaults <- function() lapply(.APP_OPTIONS, `[[`, "default")

.APP_BASEMAPS <- c("Street map" = "osm", "Satellite" = "Esri.WorldImagery", "Esri streets" = "Esri.WorldStreetMap",
                   "Topographic" = "OpenTopoMap", "Grey canvas" = "Esri.WorldGrayCanvas")

# Every option the user can change, with what they read now.
.app_prefs <- function(input) {
  out <- .app_option_defaults()
  for (k in names(out)) {
    v <- input[[paste0("opt_", k)]]
    if (!is.null(v)) out[[k]] <- v
  }
  num <- function(x, lo, hi, d) {
    x <- suppressWarnings(as.numeric(x))
    if (length(x) != 1L || is.na(x)) d else max(lo, min(hi, x))
  }
  out$font <- num(out$font, 9, 18, 12)
  out$inspect_n <- as.integer(num(out$inspect_n, 1, 25, 5))
  out$point_size <- num(out$point_size, 2, 12, 5)
  out$map_points <- as.integer(num(out$map_points, 100, 100000, 5000))
  out$chunk_size <- as.integer(num(out$chunk_size, 1000, 1e7, .APP_BATCH_CHUNK))
  if (!length(out$batch_cols)) out$batch_cols <- .APP_OPTIONS$batch_cols$default
  out
}

# Tables follow the display options.
.app_table_theme <- function(prefs = NULL) {
  font <- prefs$font %||% 12
  pad <- if (identical(prefs$density, "comfortable")) "9px 10px" else "6px 8px"
  reactable::reactableTheme(
    borderColor = "#e2e8f0", stripedColor = "#f7f9fb", highlightColor = "#eef7f3", cellPadding = pad,
    style = list(fontSize = paste0(font, "px"), lineHeight = "1.35", color = "#1f2937"),
    headerStyle = list(fontSize = paste0(max(9, font - 1), "px"), textTransform = "uppercase",
                       letterSpacing = "0.05em", color = "#5b6472", fontWeight = 600),
    rowSelectedStyle = list(backgroundColor = "#e3f3ec", boxShadow = "inset 3px 0 0 #0f8a5f"))
}

.app_base_map <- function(prefs = NULL) {
  map <- leaflet::leaflet(options = leaflet::leafletOptions(preferCanvas = TRUE))
  tiles <- prefs$basemap %||% "osm"
  if (identical(tiles, "osm") || !tiles %in% .APP_BASEMAPS) return(leaflet::addTiles(map))
  leaflet::addProviderTiles(map, tiles)
}

.app_has <- function(fn) fn %in% getNamespaceExports("bslib")

# Every output column, the chosen ones first and in their order: the picker
# shows selected columns in the order of its choices.
.app_batch_col_choices <- function(first = character()) {
  cols <- unique(c(intersect(first, names(.APP_COLUMNS)), names(.APP_COLUMNS)))
  stats::setNames(cols, paste0(vapply(cols, .gnaf_pretty_colname, ""), " (", cols, ")"))
}

# ---- The panel ---------------------------------------------------------------

.app_opt <- function(widget, name, label, ...) {
  o <- .APP_OPTIONS[[name]]
  id <- paste0("opt_", name)
  if (is.character(label) && length(o$more)) label <- shiny::tagList(label, .app_info(title = label, lapply(o$more, shiny::tags$p)))
  shiny::tags$div(class = "gnafr-control", `data-gnafr-tip` = o$tip, widget(id, label, ...))
}

.app_options_ui <- function(mode = "work") {
  d <- .app_option_defaults()
  cols <- names(.APP_COLUMNS)
  col_choices <- .app_batch_col_choices(d$batch_cols)
  section <- function(title, ...) shiny::div(class = "g-opt-section", .app_label(title), ...)
  content <- shiny::tagList(
    shiny::p(class = "g-hint", "How the app looks and behaves. How addresses are matched is under ",
             .app_nav_link("Settings", "settings"), ". Changes apply straight away."),
    .app_mode_ui(mode),
    section("Tables",
      .app_opt(shiny::radioButtons, "density", "Row spacing", c("Compact" = "compact", "Comfortable" = "comfortable"),
               selected = d$density, inline = TRUE),
      shiny::div(class = "g-opt-grid",
        .app_opt(shiny::numericInput, "font", "Text size (px)", d$font, min = 9, max = 18, step = 0.5),
        shiny::div(.app_opt(shiny::checkboxInput, "striped", "Striped rows", d$striped),
                   .app_opt(shiny::checkboxInput, "wrap", "Wrap long text", d$wrap))),
      .app_opt(shiny::checkboxInput, "show_absent", "Show codes for parts neither address has", d$show_absent)),
    section("Batch results",
      .app_opt(shiny::selectizeInput, "batch_cols", "Columns, in order", choices = col_choices, selected = d$batch_cols,
               multiple = TRUE, width = "100%", options = list(plugins = list("remove_button"))),
      shiny::div(class = "g-opt-grid",
        .app_opt(shiny::selectInput, "page_size", "Rows per page", c("12" = "12", "25" = "25", "50" = "50", "100" = "100"),
                 selected = d$page_size),
        .app_opt(shiny::selectInput, "sort", "Order by", c("Input order" = "", stats::setNames(cols, vapply(cols, .gnaf_pretty_colname, ""))),
                 selected = d$sort)),
      .app_opt(shiny::checkboxInput, "sort_desc", "Largest first", d$sort_desc)),
    section("Single search",
      .app_opt(shiny::numericInput, "inspect_n", "Candidates to show", d$inspect_n, min = 1, max = 25, step = 1),
      .app_opt(shiny::checkboxInput, "map_lines", "Join each candidate to other sources' points", d$map_lines)),
    section("Maps",
      .app_opt(shiny::selectInput, "basemap", "Background", .APP_BASEMAPS, selected = d$basemap),
      shiny::div(class = "g-opt-grid",
        .app_opt(shiny::numericInput, "point_size", "Point size", d$point_size, min = 2, max = 12, step = 1),
        .app_opt(shiny::numericInput, "map_points", "Most points on the Batch map", d$map_points, min = 100, step = 1000))),
    section("Running batches",
      .app_hint("Background running and piece size are under ", .app_nav_link("Settings", "settings"), ".")),
    section("R script",
      .app_opt(shiny::checkboxInput, "record", "Record what I do", d$record),
      .app_opt(shiny::checkboxInput, "comments", "Explain each step in a comment", d$comments),
      .app_opt(shiny::checkboxInput, "extras", "Add the checks and sources calls after each match", d$extras),
      .app_opt(shiny::checkboxInput, "notify", "Tell me when a step is added", d$notify),
      .app_nav_link("Open the R script", "script")),
    section("Saved options",
      .app_hint("Save these options and every match setting as your defaults. They are put back each time the app starts, for you on this computer."),
      shiny::div(class = "g-row",
        .app_input(shiny::actionButton, "options_save", "Save as my defaults", icon = shiny::icon("floppy-disk"),
                   class = "btn-sm btn-primary"),
        .app_input(shiny::actionButton, "options_load", "Put my defaults back", icon = shiny::icon("rotate-left"),
                   class = "btn-sm btn-outline-secondary"),
        .app_input(shiny::actionButton, "options_reset", "Reset everything", icon = shiny::icon("eraser"),
                   class = "btn-sm btn-outline-danger")),
      shiny::uiOutput("options_saved")))
  if (.app_has("offcanvas")) {
    bslib::offcanvas(content, title = "Options", id = "options_panel",
                     placement = "end", width = "520px", scroll = TRUE)
  } else content
}

# ---- Saving and putting back ------------------------------------------------

.app_options_file <- function() {
  getOption("gnafr.app_options_file",
            file.path(tools::R_user_dir("gnafr", "config"), "app-options.rds"))
}

# The kind of control behind every saved input, so it can be put back.
.app_input_kinds <- function() {
  w <- grep("^w_", names(.app_defaults()), value = TRUE)
  match <- c(stats::setNames(rep("numeric", 4L + length(w)), c("max_results", "min_score", "fallback_threshold",
                                                                "cache_threshold", w)),
             stats::setNames(rep("checkbox", 12L), c("sources", "include_custom", "include_aliases", "resolve_principal",
               "return_principal", "return_primary", "locality_fallback", "street_number_fallback",
               "street_only_fallback", "normalize", "cache", "verbose")),
             scoring = "radio", alias_types = "selectize", geographies = "selectize")
  opts <- stats::setNames(vapply(.APP_OPTIONS, `[[`, "", "kind"), paste0("opt_", names(.APP_OPTIONS)))
  c(match, opts)
}

.app_update_inputs <- function(session, values) {
  kinds <- .app_input_kinds()
  for (id in intersect(names(values), names(kinds))) {
    v <- values[[id]]
    switch(kinds[[id]],
      numeric = shiny::updateNumericInput(session, id, value = v),
      checkbox = shiny::updateCheckboxInput(session, id, value = isTRUE(v)),
      radio = shiny::updateRadioButtons(session, id, selected = v),
      select = shiny::updateSelectInput(session, id, selected = v),
      selectize = if (id == "opt_batch_cols") {
        shiny::updateSelectizeInput(session, id, choices = .app_batch_col_choices(v), selected = v)
      } else shiny::updateSelectizeInput(session, id, selected = if (length(v)) v else character()))
  }
}

.app_collect_inputs <- function(input) {
  ids <- names(.app_input_kinds())
  vals <- lapply(stats::setNames(ids, ids), function(id) shiny::isolate(input[[id]]))
  vals[!vapply(vals, is.null, logical(1))]
}

.app_save_options <- function(values, file = .app_options_file()) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  saveRDS(list(saved_at = Sys.time(), gnafr = tryCatch(as.character(utils::packageVersion("gnafr")), error = function(e) "dev"),
               values = values), file)
  invisible(file)
}

.app_read_options <- function(file = .app_options_file()) {
  if (!file.exists(file)) return(NULL)
  tryCatch(readRDS(file), error = function(e) NULL)
}

# Everything back to how the app first opens.
.app_reset_values <- function() {
  d <- .app_defaults()
  d <- d[setdiff(names(d), "verbose")]
  o <- .app_option_defaults()
  c(d, stats::setNames(o, paste0("opt_", names(o))))
}

.app_options_server <- function(input, output, session) {
  saved <- shiny::reactiveVal(.app_read_options())
  if (!is.null(shiny::isolate(saved())) && isTRUE(getOption("gnafr.app_load_options", TRUE))) {
    # Inputs exist once the page has loaded: put the saved values back then.
    session$onFlushed(function() .app_update_inputs(session, shiny::isolate(saved())$values), once = TRUE)
  }
  shiny::observeEvent(input$options_save, {
    tryCatch({
      file <- .app_save_options(.app_collect_inputs(input))
      saved(.app_read_options(file))
      shiny::showNotification("Saved. These options come back each time the app starts.", type = "message")
    }, error = function(e) shiny::showNotification(paste("Could not save:", conditionMessage(e)), type = "error"))
  })
  shiny::observeEvent(input$options_load, {
    s <- saved()
    if (is.null(s)) return(shiny::showNotification("Nothing saved yet. Use Save as my defaults first.", type = "warning"))
    .app_update_inputs(session, s$values)
    shiny::showNotification("Your saved options are back.", type = "message")
  })
  shiny::observeEvent(input$options_reset, {
    .app_update_inputs(session, .app_reset_values())
    shiny::showNotification("Options and match settings are back to the standard ones. Your saved defaults are kept.",
                            type = "message")
  })
  output$options_saved <- shiny::renderUI({
    s <- saved()
    if (is.null(s)) return(.app_hint("Nothing saved yet."))
    .app_hint(sprintf("Saved %s, in ", format(s$saved_at, "%d %b %Y %H:%M")), shiny::tags$code(.app_options_file()), ".")
  })
  output$chunk_hint <- shiny::renderUI(.app_chunk_hint(.app_prefs(input)$chunk_size))
  shiny::reactive(.app_prefs(input))
}

# What a piece size means for progress and speed, under the box on Settings.
.app_chunk_hint <- function(size) {
  n <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
  pieces <- function(total) {
    k <- ceiling(total / size)
    if (k <= 1) "1 piece (no progress until it finishes)" else paste(n(k), "pieces")
  }
  .app_hint(sprintf("100,000 addresses would run as %s; 1,000,000 as %s.", pieces(1e5), pieces(1e6)),
            if (size < 50000) shiny::tags$b(" Pieces this small make large batches noticeably slower."))
}
