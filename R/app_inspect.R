# Single search: one address, every step shown. How it was read, which
# candidates came back and why the first one won, how its confidence was
# worked out, the checks that apply, and every source's point on a map.

.APP_EXAMPLES <- c(
  "10 St James Ct, Tamborine Mountain QLD 4272" = "a clean address",
  "u 3 77 broadwater rd mt gravatt east 4122" = "a unit G-NAF doesn't have",
  "1410 Logan Road, Mount Gravatt QLD 4122" = "a suburb slip",
  "52 Home Hill, Ayr" = "no street type or postcode",
  "LOT 2 CAMPBELLS ROAD, PUNCHS CREEK QLD 4357" = "a lot with no number",
  "12 Smiht Stret Brisbane" = "typing slips"
)

.app_inspect_ui <- function() {
  ctl <- .app_input
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head", shiny::div(shiny::h2("Single search"),
      shiny::p("Type one address to see every step: how it was read, which addresses came back, how confident the match is and why, and where each source puts it. Click any coloured label for its full meaning."))),
    bslib::card(class = "g-accent-card", bslib::card_body(
      shiny::div(class = "g-search-row",
        shiny::div(class = "g-grow", ctl(shiny::textInput, "inspect_address", "Address",
          placeholder = "e.g. 3/77 Broadwater Rd, Mount Gravatt East QLD 4122")),
        shiny::div(style = "width:220px;", ctl(shiny::textInput, "inspect_pid", "Address ID (optional)",
          placeholder = "GAQLD...")),
        shiny::div(style = "width:150px;", ctl(shiny::numericInput, "inspect_n", "Candidates", value = 5L, min = 1L, max = 25L)),
        shiny::div(style = "padding-bottom:1px;", .app_go("Searching\u2026", .app_locked(ctl(shiny::actionButton, "inspect", "Search",
          icon = shiny::icon("magnifying-glass"), class = "btn-primary g-btn-go"))))),
      shiny::div(class = "g-examples", style = "margin-top:10px;", shiny::tags$span("Try:"),
        lapply(names(.APP_EXAMPLES), function(x) shiny::tags$button(type = "button", class = "g-example",
          `data-gnafr-example` = x, `data-gnafr-tip` = paste("Search for", x), x,
          shiny::tags$small(.APP_EXAMPLES[[x]])))),
      shiny::div(style = "margin-top:10px;", shiny::uiOutput("inspect_settings")))),
    shiny::uiOutput("inspect_empty"),
    shiny::conditionalPanel("output.inspect_ready == true",
      bslib::layout_columns(col_widths = c(7, 5),
        bslib::card(.app_card_header("Verdict", .app_info(title = "The verdict",
            shiny::tags$p("What gnafr thinks of the selected candidate: what to do with it, how confident it is and how far down the address it reaches."),
            shiny::tags$p("Click another row in the Candidates table to see its verdict instead."))),
          bslib::card_body(shiny::uiOutput("inspect_verdict"))),
        bslib::card(.app_card_header("How the confidence was worked out", .app_info(title = "Confidence workings",
            shiny::tags$p("Confidence starts at the ceiling for the match level and loses points for each part that had to be changed or assumed. Two caps then apply."),
            shiny::tags$p(shiny::tags$a(href = "#gl-confidence", "Every deduction")))),
          bslib::card_body(shiny::uiOutput("inspect_confidence")))),
      bslib::card(.app_card_header("Your address, part by part", .app_info(title = "Reading the address",
          shiny::tags$p("The left column is what gnafr read from your text. The middle column is what the selected candidate has. The code says how the two compare: green agrees, red conflicts, grey means neither has it."),
          shiny::tags$p(shiny::tags$a(href = "#gl-codes", "What the codes mean")))),
        bslib::card_body(shiny::uiOutput("inspect_parts"))),
      bslib::card(full_screen = TRUE, .app_card_header("Candidates", .app_info(title = "Candidates",
          shiny::tags$p("Every address returned for this search, best first. Click a row to see its verdict, workings and parts above."),
          shiny::tags$p("Ties and close calls are decided in this order: confidence, then exact routes first, then match level, then weighted score, then the nearest house number, then the address ID."))),
        bslib::card_body(shiny::div(class = "g-hint", shiny::textOutput("winner_reason")),
                         reactable::reactableOutput("inspect_candidates"))),
      bslib::layout_columns(col_widths = c(7, 5),
        bslib::card(full_screen = TRUE, .app_card_header("On the map", .app_info(title = "Map",
            shiny::tags$p("Each candidate's point, and the point every other source (such as the PLI) holds for the same address, joined by a line. Long lines mean the sources disagree on where the address is."))),
          bslib::card_body(leaflet::leafletOutput("inspect_map", height = 430),
            shiny::div(class = "g-legend",
              shiny::tags$span(shiny::tags$i(style = "background:#0f8a5f"), "selected candidate"),
              shiny::tags$span(shiny::tags$i(style = "background:#2563eb"), "other candidates"),
              shiny::tags$span(shiny::tags$i(style = "background:#d97706"), "another source's point")),
            shiny::div(class = "g-hint", shiny::textOutput("map_status")))),
        bslib::card(.app_card_header("Checks and warnings", .app_info(title = "Checks",
            shiny::tags$p("From gnaf_match_diagnostics(). These describe the evidence for the selected candidate. They never accept a match for you."),
            shiny::tags$p(shiny::tags$a(href = "#gl-checks", "What each check means")))),
          bslib::card_body(shiny::uiOutput("inspect_checks")))),
      bslib::card(.app_card_header("The same search in R", NULL,
          .app_copy_button("inspect_code_text", "Copy")),
        bslib::card_body(shiny::uiOutput("inspect_code")))))
}

.app_winner_reason <- function(x) {
  if (!any(x$matched %in% TRUE)) return(paste("No candidate returned:", x$match_status[1L]))
  w <- x[1L]
  ladder <- "confidence" %in% names(x)
  score <- if (ladder) "confidence" else "total_score"
  basis <- switch(w$match_basis %|NA|% "none",
    address_detail_pid = "The address ID you gave identified it directly.",
    exact_components = "Every part matched exactly.",
    deterministic = "It was the only address left after fixing one slip.",
    postcode_only = "It was the only address that matched apart from the postcode.",
    weighted = "Each candidate was compared part by part.", "")
  headline <- sprintf("Rank 1 scored %s (%s). %s", w[[score]], if (ladder) "confidence" else "weighted points", basis)
  if (nrow(x) == 1L) return(paste(headline, "It was the only candidate returned."))
  runner <- x[2L]
  if (ladder && !identical(w$confidence, runner$confidence))
    return(paste(headline, sprintf("The next candidate scored %s.", runner$confidence)))
  identity <- if (ladder) x$match_basis %in% c("address_detail_pid", "exact_components", "deterministic") else x$match_basis
  reason <- if (!identical(identity[1L], identity[2L])) {
    "It was found by an exact route, which ranks ahead of scoring."
  } else if (ladder && !identical(w$match_level, runner$match_level)) {
    sprintf("The confidences tied, and its level (%s) ranks ahead of %s.", w$match_level, runner$match_level)
  } else if (!identical(w$total_score, runner$total_score)) {
    sprintf("The confidences tied, so the weighted scores decided: %s against %s.", w$total_score, runner$total_score)
  } else {
    number <- if ("matched_number_first" %in% names(x)) x$matched_number_first else x$number_first
    distance <- abs(number - x$in_number_first)
    if (!is.na(distance[1L]) && (is.na(distance[2L]) || distance[1L] < distance[2L])) {
      "The scores tied, and its house number is nearer the one you gave."
    } else "Everything tied, so the address ID decided the order. Treat the two as equally likely."
  }
  paste(headline, reason)
}

.app_tone_of_action <- function(action, matched = TRUE) {
  if (!isTRUE(matched)) return("bad")
  .app_term("action", action)$tone %||% "muted"
}

.app_verdict_ui <- function(row, x) {
  if (!isTRUE(row$matched)) {
    status <- .app_val(row, "match_status")
    return(shiny::div(class = "g-verdict",
      shiny::div(class = "g-verdict-top", .app_term_badge("action", "unmatched", "lg"),
                 .app_term_badge("match_status", status)),
      shiny::div(class = "g-verdict-say", shiny::tags$p((.app_term("match_status", status) %||% list(short = ""))$short),
        lapply((.app_term("match_status", status) %||% list(long = character()))$long, shiny::tags$p),
        shiny::tags$p("Things to try: check the spelling; add the suburb or postcode; lower the minimum score in ",
                      .app_nav_link("Settings", "settings"), "; or check the right states are loaded."))))
  }
  ladder <- !is.na(.app_val(row, "confidence"))
  conf <- if (ladder) as.numeric(row$confidence) else as.numeric(row$total_score)
  tone <- if (ladder) .app_tone_of_action(row$action) else "info"
  label <- .app_val(row, "address_label")
  original <- .app_val(row, "matched_address_label")
  shiny::div(class = "g-verdict",
    shiny::div(class = "g-verdict-top",
      if (ladder) .app_term_badge("action", row$action, "lg"),
      .app_term_badge("status", .app_val(row, "status")),
      .app_term_badge("match_level", .app_val(row, "match_level")),
      .app_term_badge("match_basis", .app_val(row, "match_basis"))),
    shiny::div(class = "g-verdict-addr", label),
    if (!is.na(original) && !identical(original, label))
      shiny::div(class = "g-verdict-input", "Originally matched ", shiny::tags$b(original), ", then swapped by a linked-return setting."),
    shiny::div(class = "g-verdict-input", "You searched: ", shiny::tags$b(.app_val(row, "input_raw") %|NA|% "(address ID only)"),
               if (!is.na(.app_val(row, "address_detail_pid"))) shiny::tagList(" \u00b7 ID ", shiny::tags$code(row$address_detail_pid))),
    .app_tip(shiny::div(class = "g-conf",
      shiny::div(class = "g-conf-num", round(conf), shiny::tags$small(if (ladder) " confidence" else " weighted score")),
      .app_meter(conf, tone)), if (ladder) .APP_COLUMNS[["confidence"]] else .APP_COLUMNS[["total_score"]]),
    if (ladder) shiny::div(.app_code_chips(.app_val(row, "match_codes"))),
    shiny::div(class = "g-verdict-say", .app_verdict_notes(row, nrow(x))))
}

.app_checks_ui <- function(d) {
  if (is.null(d) || !nrow(d)) return(.app_hint("No checks for an unmatched address."))
  reasons <- d$review_reasons[[1L]]
  shiny::tagList(
    .app_label("Completeness"),
    shiny::div(.app_term_badge("completeness", d$match_completeness[[1L]]),
               shiny::tags$span(class = "g-hint", style = "margin-left:6px;",
                 (.app_term("completeness", d$match_completeness[[1L]]) %||% list(short = ""))$short)),
    .app_label("Reasons to look"),
    if (length(reasons)) shiny::tags$ul(style = "padding-left:18px;margin:0;", lapply(reasons, function(r) {
      t <- .app_term("review_reason", r)
      shiny::tags$li(style = "margin-bottom:5px;", .app_term_badge("review_reason", r), " ",
                     shiny::tags$span(class = "g-hint", t$short %||% ""))
    })) else .app_hint("None."),
    .app_label("The point"),
    shiny::div(.app_term_badge("geocode_type", .app_val(d, "geocode_type")), " ",
               shiny::tags$span(class = "g-hint", .app_val(d, "geocode_description") %|NA|% "")),
    .app_label("Candidates returned"),
    shiny::div(class = "g-hint", sprintf("%s distinct %s. One candidate never proves there is no other: the search keeps only the best few.",
      d$returned_candidate_count[[1L]], if (d$returned_candidate_count[[1L]] == 1L) "address" else "addresses")))
}

.app_candidate_table <- function(x, selected = 1L, prefs = NULL) {
  ladder <- "confidence" %in% names(x)
  cols <- intersect(c("match_rank", "address_label", "action", "confidence", "status", "match_level",
                      "match_basis", "match_codes", "total_score", "source", "n_sources", "source_distance_m",
                      "address_detail_pid", "legal_parcel_id", "geocode_type"), names(x))
  data <- as.data.frame(x[, cols, with = FALSE])
  defs <- list(
    match_rank = .app_col("match_rank", "#", maxWidth = 50, align = "center"),
    address_label = .app_col("address_label", "Address", minWidth = 260,
      cell = function(v) shiny::div(class = "g-addr", v %|NA|% "No match")),
    action = .app_col("action", "Action", minWidth = 150, cell = function(v) .app_term_badge("action", v)),
    confidence = .app_col("confidence", "Confidence", minWidth = 120, cell = function(v) .app_mini_meter(v)),
    status = .app_col("status", "Status", minWidth = 110, cell = function(v) .app_term_badge("status", v)),
    match_level = .app_col("match_level", "Level", minWidth = 130, cell = function(v) .app_term_badge("match_level", v)),
    match_basis = .app_col("match_basis", "Found by", minWidth = 120, cell = function(v) .app_term_badge("match_basis", v)),
    match_codes = .app_col("match_codes", "Match codes", minWidth = 320, cell = function(v) .app_code_chips(v, hide_absent = !isTRUE(prefs$show_absent))),
    total_score = .app_col("total_score", "Weighted", maxWidth = 90, align = "center"),
    source = .app_col("source", "Source", maxWidth = 80),
    n_sources = .app_col("n_sources", "Sources", maxWidth = 80, align = "center"),
    source_distance_m = .app_col("source_distance_m", "Points apart (m)", maxWidth = 110, align = "right",
                                 format = reactable::colFormat(digits = 0, separators = TRUE)),
    address_detail_pid = .app_col("address_detail_pid", "Address ID", minWidth = 150),
    legal_parcel_id = .app_col("legal_parcel_id", "Lot/plan", minWidth = 110),
    geocode_type = .app_col("geocode_type", "Point", maxWidth = 70,
      cell = function(v) .app_term_badge("geocode_type", v)))
  reactable::reactable(data, columns = defs[cols], selection = "single", onClick = "select",
    defaultSelected = selected, highlight = TRUE, compact = !identical(prefs$density, "comfortable"),
    pagination = FALSE, sortable = FALSE, striped = isTRUE(prefs$striped), wrap = !isFALSE(prefs$wrap),
    theme = .app_table_theme(prefs), defaultColDef = reactable::colDef(na = "\u2014"))
}

# A reactable column whose heading explains itself on hover.
.app_col <- function(column, name, ..., na = "\u2014") {
  tip <- unname(.APP_COLUMNS[column])
  reactable::colDef(name = name, na = na, ..., header = function(value) {
    shiny::tags$span(class = "g-th", `data-gnafr-tip` = if (!is.na(tip)) paste0(tip, " (", column, ")"), value)
  })
}

.app_mini_meter <- function(v) {
  if (is.null(v) || is.na(v)) return("\u2014")
  colour <- if (v >= .LADDER$accept) "var(--g-accent)" else if (v >= .LADDER$accept_with_changes) "var(--g-blue)"
            else if (v >= 70) "var(--g-amber)" else "var(--g-danger)"
  shiny::div(class = "g-mini-meter", shiny::tags$b(v),
    shiny::tags$span(class = "t", shiny::tags$span(style = sprintf("width:%s%%;background:%s;", v, colour))))
}

.app_inspect_server <- function(input, output, session, current_con, busy, match_options, db_path,
                               prefs = shiny::reactive(.app_option_defaults()), record = function(...) NULL) {
  report <- shiny::reactiveVal(NULL)
  run <- function(address, pid) {
    shiny::req(current_con(), is.null(busy()))
    con <- current_con()
    tryCatch({
      address <- trimws(address %||% "")
      pid <- trimws(pid %||% "")
      if (!nzchar(address) && !nzchar(pid)) stop("Enter an address or an address ID.")
      opts <- match_options()
      n <- suppressWarnings(as.integer(input$inspect_n))
      opts$max_results <- if (length(n) == 1L && !is.na(n) && n >= 1L) min(n, 25L) else 5L
      x <- .app_with_lookups(opts, do.call(gnaf_match, c(list(con = con, addresses = if (nzchar(address)) address,
                                     address_detail_pid = if (nzchar(pid)) pid), opts)))
      pts <- tryCatch(gnaf_join_sources(x, con), error = function(e) data.table())
      # A linked return can swap a candidate for its parent: show both.
      if ("matched_address_detail_pid" %in% names(x) && nrow(pts)) {
        original <- copy(x[matched %in% TRUE & matched_address_detail_pid != address_detail_pid])
        if (nrow(original)) {
          for (field in intersect(sub("^matched_", "", grep("^matched_", names(original), value = TRUE)), names(original)))
            set(original, j = field, value = original[[paste0("matched_", field)]])
          more <- gnaf_join_sources(original, con)
          more[, link_kind := paste("original", link_kind)]
          pts <- unique(rbindlist(list(pts, more), use.names = TRUE, fill = TRUE))
        }
      }
      diag <- tryCatch(gnaf_match_diagnostics(x), error = function(e) NULL)
      if (nrow(pts)) pts <- pts[is.finite(pts$longitude) & is.finite(pts$latitude)]
      report(list(x = x, points = pts, diag = diag, address = address, pid = pid, opts = opts))
      record(paste("Single search:", if (nzchar(address)) substr(address, 1, 60) else pid), "Single search",
             function(name, extras) .app_script_search(name, address, pid, opts, extras), prefix = "search")
    }, error = function(e) {
      report(NULL)
      shiny::showNotification(conditionMessage(e), type = "error", duration = NULL)
    })
  }
  shiny::observeEvent(input$inspect, run(input$inspect_address, input$inspect_pid))
  shiny::observeEvent(input$inspect_request, {
    req <- input$inspect_request
    shiny::updateTextInput(session, "inspect_address", value = req$address %||% "")
    shiny::updateTextInput(session, "inspect_pid", value = req$pid %||% "")
    run(req$address, req$pid)
  })

  selected <- shiny::reactive({
    r <- shiny::req(report())
    s <- reactable::getReactableState("inspect_candidates", "selected")
    if (length(s) == 1L && s <= nrow(r$x)) s else 1L
  })
  row <- shiny::reactive(report()$x[selected()])

  output$inspect_ready <- shiny::reactive(!is.null(report()))
  shiny::outputOptions(output, "inspect_ready", suspendWhenHidden = FALSE)
  output$inspect_empty <- shiny::renderUI({
    if (!is.null(report())) return(NULL)
    if (is.null(current_con())) return(.app_empty("No database is open",
      shiny::tags$p("Open a lookup on the ", .app_nav_link("Home", "home"), " page first.")))
    .app_empty("Search for an address to see how it is matched",
      shiny::tags$p("You will see:"),
      shiny::tags$ul(
        shiny::tags$li(shiny::tags$b("The verdict"), ": accept, accept with changes, or review, with the confidence and why."),
        shiny::tags$li(shiny::tags$b("How the confidence was worked out"), ": the starting point and every point taken off."),
        shiny::tags$li(shiny::tags$b("Your address part by part"), ": what was read, what the match has, and how they compare."),
        shiny::tags$li(shiny::tags$b("Every candidate"), ", ranked, and on a map with every source's point."),
        shiny::tags$li(shiny::tags$b("The same search as R code"), ", to paste into a script.")),
      shiny::tags$p("Pick one of the examples above to start."))
  })
  output$inspect_verdict <- shiny::renderUI(.app_verdict_ui(row(), report()$x))
  output$inspect_confidence <- shiny::renderUI({
    r <- row()
    if (!isTRUE(r$matched)) return(.app_hint("Nothing was matched, so there is no confidence to explain."))
    .app_confidence_table(r)
  })
  output$inspect_parts <- shiny::renderUI({
    r <- row()
    shiny::tagList(.app_parts_table(r, show_candidate = isTRUE(r$matched)),
      shiny::div(class = "g-hint", style = "margin-top:8px;", "Tidied input: ",
                 shiny::tags$code(.app_val(r, "input_standardised") %|NA|% "\u2014")))
  })
  output$winner_reason <- shiny::renderText(.app_winner_reason(shiny::req(report())$x))
  output$inspect_candidates <- reactable::renderReactable({
    x <- shiny::req(report())$x
    if (!any(x$matched %in% TRUE)) return(NULL)
    .app_candidate_table(x, prefs = prefs())
  })
  output$inspect_checks <- shiny::renderUI({
    d <- report()$diag
    if (is.null(d)) return(.app_hint("Checks are not available for this result."))
    .app_checks_ui(d[selected()][matched %in% TRUE])
  })
  output$inspect_code <- shiny::renderUI({
    r <- shiny::req(report())
    shiny::tags$pre(class = "g-code", id = "inspect_code_text",
      .app_r_code(r$opts, if (nzchar(r$address)) r$address, if (nzchar(r$pid)) r$pid, db_path()))
  })
  output$map_status <- shiny::renderText({
    pts <- shiny::req(report())$points
    if (!nrow(pts)) "No coordinates to show." else
      sprintf("%d %s from %d %s. Hover over a point for its details.", nrow(pts),
              if (nrow(pts) == 1L) "point" else "points", length(unique(pts$source)),
              if (length(unique(pts$source)) == 1L) "source" else "sources")
  })
  output$inspect_map <- leaflet::renderLeaflet({
    r <- shiny::req(report())
    pts <- r$points
    map <- .app_base_map(prefs())
    if (!nrow(pts)) return(leaflet::setView(map, 134, -27, 4))
    sel <- shiny::isolate(selected())
    own <- grepl("lookup$", pts$link_kind)
    colour <- ifelse(!own, "#d97706", ifelse(pts$match_rank == sel, "#0f8a5f", "#2563eb"))
    label <- sprintf("Rank %s \u00b7 %s \u00b7 %s %s \u00b7 %s%s", pts$match_rank, pts$source, .app_na(pts$source_pid, ""),
                     pts$link_kind, .app_na(pts$geocode_type, ""),
                     ifelse(is.na(pts$distance_m) | own, "", sprintf(" \u00b7 %s m from the address's own point",
                                                                     format(round(pts$distance_m), big.mark = ","))))
    # Join each other source's point to the candidate's own point.
    if (!isFALSE(prefs()$map_lines)) for (rank in unique(pts$match_rank)) {
      p <- pts[pts$match_rank == rank]
      base <- p[grepl("lookup$", p$link_kind)][1L]
      if (!nrow(base) || is.na(base$longitude)) next
      for (i in which(!grepl("lookup$", p$link_kind)))
        map <- leaflet::addPolylines(map, lng = c(base$longitude, p$longitude[i]), lat = c(base$latitude, p$latitude[i]),
                                     color = "#d97706", weight = 2, opacity = .7, dashArray = "4 4")
    }
    leaflet::addCircleMarkers(map, lng = pts$longitude, lat = pts$latitude, color = "#fff", weight = 2,
      fillColor = colour, radius = ifelse(own & pts$match_rank == sel, 10, 7), fillOpacity = .9, label = label)
  })
  shiny::observeEvent(selected(), {
    pts <- report()$points
    if (is.null(pts) || !nrow(pts)) return()
    p <- pts[pts$match_rank == selected() & grepl("lookup$", pts$link_kind)][1L]
    if (nrow(p) && !is.na(p$longitude))
      leaflet::flyTo(leaflet::leafletProxy("inspect_map"), p$longitude, p$latitude, zoom = 16)
  }, ignoreInit = TRUE)
  report
}
