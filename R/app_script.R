# The R script: everything done in the app, written as R code that does the
# same thing from a script. Each search, batch, download and database change
# adds a step; the steps together re-run the session from the top.

# ---- Writing the code -------------------------------------------------------

# A character vector as c(...), one value a line once it is long.
.app_r_vector <- function(x) {
  one <- .app_r_value(x)
  if (length(x) <= 1L || nchar(one) <= 70L) return(one)
  paste0("c(\n", paste0("  ", vapply(x, .app_r_value, ""), collapse = ",\n"), "\n)")
}

.app_script_connect <- function(path, read_only = FALSE, again = FALSE) {
  if (is.null(path) || !nzchar(path) || identical(path, "Existing connection")) {
    path <- "path/to/lookup.duckdb"
    note <- "# The app was given an open connection: put its database file here.\n"
  } else note <- ""
  path <- gsub("\\\\", "/", path)
  args <- c(.app_r_value(path), if (isTRUE(read_only)) "read_only = TRUE")
  paste0(note, if (again) "gnaf_disconnect(con)\n", .app_r_call("gnaf_connect", args, "con"))
}

.app_script_search <- function(name, address, pid, opts, extras = TRUE) {
  args <- c(if (nzchar(address)) .app_r_value(address) else "NULL", "con",
            if (nzchar(pid)) paste("address_detail_pid =", .app_r_value(pid)), .app_match_args(opts))
  paste(c(.app_r_lookups(opts), .app_r_call("gnaf_match", args, name),
          if (extras) c(sprintf("gnaf_match_diagnostics(%s)   # checks and warnings", name),
                        sprintf("gnaf_join_sources(%s, con)   # every source's point", name)),
          if (!extras) name), collapse = "\n")
}

# `input` describes where the batch came from: mode ("paste" or "csv"), the
# rows read, and the CSV's path or uploaded file name.
.app_script_batch <- function(name, input, opts, extras = TRUE) {
  rows <- input$rows
  have_address <- any(!is.na(rows$address))
  have_pid <- any(!is.na(rows$pid))
  data <- paste0(name, "_input")
  file <- identical(input$mode, "csv")
  columns <- input$columns %||% list(address = "address", pid = "address_detail_pid")
  read <- if (file) {
    where <- input$upload %||% gsub("\\\\", "/", input$path)
    read_one <- if (identical(tolower(tools::file_ext(where)), "rds"))
      sprintf("%s <- as.data.table(readRDS(%s))", data, .app_r_value(where))
    else .app_r_call("fread", c(.app_r_value(where), "colClasses = \"character\""), data)
    paste0(if (!is.null(input$upload)) sprintf("# Uploaded to the app as %s: put the file's full path here.\n", input$upload),
           read_one)
  } else {
    cols <- c(if (have_address) paste("address =", .app_r_vector(rows$address)),
              if (have_pid) paste("address_detail_pid =", .app_r_vector(rows$pid)))
    .app_r_call("data.table", cols, data)
  }
  column <- function(k) {
    if (!file) return(sprintf("%s$%s", data, k))
    sprintf("as.character(%s[[%s]])", data, .app_r_value(if (k == "address") columns$address else columns$pid))
  }
  have_address <- have_address && (!file || nzchar(columns$address %||% ""))
  have_pid <- have_pid && (!file || nzchar(columns$pid %||% ""))
  first <- if (have_address) column("address") else sprintf("rep(NA_character_, nrow(%s))", data)
  args <- c(first, "con", if (have_pid) paste("address_detail_pid =", column("address_detail_pid")), .app_match_args(opts))
  ladder <- !identical(opts$scoring, "legacy")
  paste(c(read, .app_r_lookups(opts),
          .app_r_call("gnaf_match", args, name),
          sprintf("%s <- gnaf_text_scores(%s)   # the text-likeness columns the app shows", name, name),
          if (extras && ladder) c(
            "# What to do with them: one row per input, its best candidate.",
            sprintf("%s[match_rank %%in%% 1L | is.na(match_rank) | !matched, .N, by = .(action = fifelse(matched, action, \"unmatched\"))]", name),
            sprintf("%s_checks <- gnaf_match_diagnostics(%s)", name, name))),
        collapse = "\n")
}

# R versions of the Batch table filters. Each piece matches a piece of the
# SQL the app runs, so a download of the view and its script agree.
.app_view_filter <- function(input, view, have) {
  sql <- r <- character()
  term <- trimws(input[[paste0(view, "_search")]] %||% "")
  if (nzchar(term)) {
    search <- if (view == "parsed") "input_raw" else c("input_raw", "address_label", "address_detail_pid")
    field <- input[[paste0(view, "_field")]] %||% ""
    if (field %in% have) search <- field
    q <- DBI::dbQuoteIdentifier(DBI::ANSI(), search)
    sql <- paste0("(", paste(sprintf("contains(lower(CAST(%s AS VARCHAR)), lower(%s))", q, .sql_string(term)),
                             collapse = " OR "), ")")
    r <- paste0("(", paste(sprintf("grepl(%s, tolower(%s), fixed = TRUE)", .app_r_value(tolower(term)), search),
                           collapse = " | "), ")")
  }
  if (view == "matches") {
    actions <- input$matches_action
    if (length(actions)) {
      named <- setdiff(actions, "unmatched")
      parts <- c(if ("action" %in% have && length(named))
                   sprintf("(matched AND action IN (%s))", paste(.sql_string(named), collapse = ", ")),
                 if ("unmatched" %in% actions) "NOT matched")
      sql <- c(sql, if (length(parts)) paste0("(", paste(parts, collapse = " OR "), ")") else "FALSE")
      rparts <- c(if ("action" %in% have && length(named)) sprintf("(matched & action %%in%% %s)", .app_r_value(named)),
                  if ("unmatched" %in% actions) "!matched")
      r <- c(r, if (length(rparts) > 1L) paste0("(", paste(rparts, collapse = " | "), ")")
                else if (length(rparts)) rparts else "FALSE")
    }
    statuses <- input$matches_status
    if (length(statuses) && "status" %in% have) {
      sql <- c(sql, sprintf("status IN (%s)", paste(.sql_string(statuses), collapse = ", ")))
      r <- c(r, sprintf("status %%in%% %s", .app_r_value(statuses)))
    }
    if (isTRUE(input$matches_top)) {
      sql <- c(sql, "(match_rank = 1 OR match_rank IS NULL OR NOT matched)")
      r <- c(r, "(match_rank %in% 1L | is.na(match_rank) | !matched)")
    }
  }
  if (view == "compare" && isTRUE(input$diff_changes_only)) {
    pair <- .gnaf_diff_pair_columns(input$diff_pair %||% "raw_std")
    sql <- c(sql, sprintf("%1$s IS NOT NULL AND %1$s <> '' AND %1$s IS DISTINCT FROM %2$s", pair$right, pair$left))
  }
  sort_field <- input[[paste0(view, "_sort")]] %||% ""
  desc <- isTRUE(input[[paste0(view, "_descending")]])
  list(where = if (length(sql)) paste("WHERE", paste(sql, collapse = " AND ")) else "",
       r = if (length(r)) paste(r, collapse = " & ") else "",
       sort = if (sort_field %in% have) sort_field, descending = desc)
}

.app_script_download <- function(name, kind, file, filter = NULL, ladder = TRUE) {
  best <- "match_rank %in% 1L | is.na(match_rank) | !matched"
  rows <- switch(kind,
    all = name,
    top = sprintf("%s[%s]", name, best),
    review = if (ladder) sprintf("%s[(%s) & (!matched | action != \"accept\")]", name, best)
             else sprintf("%s[(%s) & !matched]", name, best),
    view = if (nzchar(filter$r %||% "")) sprintf("%s[%s]", name, filter$r) else sprintf("copy(%s)", name))
  if (kind == "view") {
    out <- paste0(name, "_view")
    code <- paste0(out, " <- ", rows)
    if (!is.null(filter$sort)) code <- c(code, sprintf(
      "setorderv(%s, c(%s, \"input_id\", \"match_rank\"), order = c(%dL, 1L, 1L), na.last = TRUE)",
      out, .app_r_value(filter$sort), if (isTRUE(filter$descending)) -1L else 1L))
    return(paste(c(code, sprintf("fwrite(%s, %s)", out, .app_r_value(file))), collapse = "\n"))
  }
  sprintf("fwrite(%s, %s)", rows, .app_r_value(file))
}

# Your rows with their best match: the batch's own table with the match
# columns added, in input order, as the app's joined download writes it.
.app_script_joined <- function(name, cols, file, format = "csv") {
  best <- paste0(name, "_best")
  out <- paste0(name, "_joined")
  write <- switch(format, rds = sprintf("saveRDS(%s, %s)", out, .app_r_value(file)),
                  parquet = paste0(sprintf("duckdb::duckdb_register(con, \"%s\", %s)\n", out, out),
                                   sprintf("DBI::dbExecute(con, \"COPY %s TO '%s' (FORMAT PARQUET)\")", out,
                                           gsub("'", "''", file, fixed = TRUE))),
                  sprintf("fwrite(%s, %s)", out, .app_r_value(file)))
  paste(c(
    sprintf("%s <- %s[match_rank %%in%% 1L | is.na(match_rank) | !matched][order(input_id)]", best, name),
    sprintf("%s <- cbind(%s_input, %s)", out, name, .gnaf_output_r(cols, best)),
    write), collapse = "\n")
}

# The whole script, from the steps recorded so far.
.app_script_text <- function(steps, comments = TRUE, when = Sys.time()) {
  version <- tryCatch(as.character(utils::packageVersion("gnafr")), error = function(e) "dev")
  head <- c("# gnafr session script",
            sprintf("# Written by gnaf_app() on %s with gnafr %s.", format(when, "%d %b %Y %H:%M"), version),
            "# Run it all with source(\"gnafr-session.R\", echo = TRUE), or one step at a time.",
            "", "library(gnafr)", "library(data.table)", "")
  if (!length(steps)) return(paste(c(head, "# Nothing recorded yet. Search, match a batch or change the database, and the code appears here."),
                                   collapse = "\n"))
  body <- unlist(lapply(seq_along(steps), function(i) {
    s <- steps[[i]]
    rule <- sprintf("# ---- %d. %s (%s, %s) ", i, s$title, s$page, format(s$time, "%H:%M"))
    rule <- paste0(rule, strrep("-", max(4L, 78L - nchar(rule))))
    c(if (comments) c(rule,
                      if (length(s$why)) paste("#", strwrap(s$why, 74L))),
      s$code, "")
  }))
  opened <- any(vapply(steps, function(s) identical(s$kind, "connect"), logical(1)))
  paste(c(head, body, if (opened) c("gnaf_disconnect(con)")), collapse = "\n")
}

# ---- The page -----------------------------------------------------------------

.app_script_ui <- function() {
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head",
      shiny::div(shiny::h2("R script"),
        shiny::p("Everything you do in the app, written as R code. Download it and run it to repeat the session exactly: the same searches, batches, downloads and database changes, with the same settings.")),
      shiny::uiOutput("script_state")),
    bslib::layout_columns(col_widths = c(4, 8),
      bslib::card(.app_card_header("Steps", .app_info(title = "Steps",
          shiny::tags$p("A step is added each time you search, finish a batch, download results or change the database. Only things that worked are added."),
          shiny::tags$p("Remove a step with its x. Notes become comments in the script."))),
        bslib::card_body(
          shiny::uiOutput("script_steps"),
          shiny::div(class = "g-row", style = "margin-top:10px;align-items:flex-end;",
            shiny::div(style = "flex:1;min-width:160px;", .app_input(shiny::textInput, "script_note", "Add a note",
                                                                     placeholder = "Why this batch, say")),
            shiny::div(style = "padding-bottom:6px;", .app_input(shiny::actionButton, "script_add_note", "Add",
                                                                 class = "btn-sm btn-outline-primary"))),
          shiny::div(class = "g-row",
            .app_input(shiny::actionButton, "script_pause", "Pause recording", icon = shiny::icon("pause"),
                       class = "btn-sm btn-outline-secondary"),
            .app_input(shiny::actionButton, "script_clear", "Start again", icon = shiny::icon("eraser"),
                       class = "btn-sm btn-outline-danger")))),
      bslib::card(.app_card_header("The script", .app_info(title = "Running it",
          shiny::tags$p("Save it as a .R file and run it with ", shiny::tags$code("source(\"gnafr-session.R\", echo = TRUE)"),
                        ", or open it in RStudio and run it a step at a time."),
          shiny::tags$p("Each match writes out only the settings that differ from gnaf_match()'s defaults, so the script shows exactly what was changed."),
          shiny::tags$p("A file you uploaded is not on disk where R can see it: the script says where to put its path.")),
          shiny::div(class = "g-row", style = "gap:6px;",
            .app_copy_button("script_text", "Copy"),
            .app_input(shiny::downloadButton, "download_script", "Download .R", class = "btn-sm btn-primary"))),
        bslib::card_body(shiny::uiOutput("script_code")))))
}

.app_script_server <- function(input, output, session, prefs) {
  steps <- shiny::reactiveVal(list())
  counters <- new.env(parent = emptyenv())
  connected_before <- FALSE

  # Adds a step. `code` is the code, or a function of a fresh object name
  # (search_1, batch_2, ...) when `prefix` is given. Returns the name used.
  record <- function(title, page, code, why = NULL, prefix = NULL, kind = "step") {
    p <- shiny::isolate(prefs())
    name <- NULL
    if (kind == "connect") {
      again <- connected_before
      connected_before <<- TRUE
      if (!isTRUE(p$record)) return(invisible(NULL))
      code <- code(again)
    } else {
      if (!isTRUE(p$record)) return(invisible(NULL))
      if (!is.null(prefix)) {
        n <- (counters[[prefix]] %||% 0L) + 1L
        assign(prefix, n, envir = counters)
        name <- paste0(prefix, "_", n)
      }
      if (is.function(code)) code <- code(name, isTRUE(p$extras))
    }
    s <- shiny::isolate(steps())
    id <- max(c(0L, vapply(s, `[[`, 0L, "id"))) + 1L
    s[[length(s) + 1L]] <- list(id = id, time = Sys.time(), title = title, page = page, why = why, code = code,
                                kind = kind, name = name)
    steps(s)
    if (isTRUE(p$notify)) shiny::showNotification(shiny::tagList(shiny::icon("code"), " Added to the R script: ", title),
                                                  duration = 2.5, id = "gnafr-script-note")
    invisible(name)
  }

  text <- shiny::reactive(.app_script_text(steps(), comments = isTRUE(prefs()$comments)))

  output$script_code <- shiny::renderUI(shiny::tags$pre(class = "g-code g-script", id = "script_text", text()))
  output$script_steps <- shiny::renderUI({
    s <- steps()
    if (!length(s)) return(.app_hint("Nothing yet. Steps appear here as you work."))
    shiny::tags$ol(class = "g-steps", lapply(seq_along(s), function(i) shiny::tags$li(class = paste("g-step", s[[i]]$kind),
      shiny::tags$span(class = "g-step-n", i),
      shiny::div(class = "g-step-body",
        shiny::div(class = "g-step-title", s[[i]]$title),
        shiny::div(class = "g-step-meta", s[[i]]$page, " \u00b7 ", format(s[[i]]$time, "%H:%M:%S"),
                   if (!is.null(s[[i]]$name)) shiny::tagList(" \u00b7 ", shiny::tags$code(s[[i]]$name)))),
      shiny::tags$button(type = "button", class = "g-step-x", `data-gnafr-step-remove` = s[[i]]$id,
                         `aria-label` = "Remove this step", `data-gnafr-tip` = "Remove this step from the script.",
                         shiny::icon("xmark")))))
  })
  output$script_state <- shiny::renderUI({
    on <- isTRUE(prefs()$record)
    shiny::div(class = "g-row", .app_badge(if (on) "Recording" else "Paused", if (on) "good" else "warn",
      if (on) "Each search, batch, download and database change is added." else "Nothing is being added. Press Resume recording."),
      .app_badge(sprintf("%d %s", length(steps()), if (length(steps()) == 1L) "step" else "steps"), "muted"))
  })
  shiny::observe(shiny::updateActionButton(session, "script_pause",
    label = if (isTRUE(prefs()$record)) "Pause recording" else "Resume recording",
    icon = shiny::icon(if (isTRUE(prefs()$record)) "pause" else "play")))
  output$script_pill <- shiny::renderUI({
    n <- length(steps())
    .app_tip(shiny::tags$a(class = paste("g-conn", if (isTRUE(prefs()$record)) "rec"), href = "#", `data-gnafr-nav` = "script",
      shiny::icon("code"), sprintf(" R script \u00b7 %d", n)),
      "Everything you have done, as R code you can run again. Click to see it.")
  })

  shiny::observeEvent(input$script_remove, {
    id <- suppressWarnings(as.integer(input$script_remove))
    steps(Filter(function(s) !identical(s$id, id), steps()))
  })
  shiny::observeEvent(input$script_clear, steps(list()))
  shiny::observeEvent(input$script_pause, shiny::updateCheckboxInput(session, "opt_record", value = !isTRUE(prefs()$record)))
  shiny::observeEvent(input$script_add_note, {
    note <- trimws(input$script_note %||% "")
    shiny::req(nzchar(note))
    steps(c(steps(), list(list(id = max(c(0L, vapply(steps(), `[[`, 0L, "id"))) + 1L, time = Sys.time(),
                               title = paste("Note:", substr(note, 1, 60)), page = "Note", why = NULL,
                               code = paste("#", strwrap(note, 76L)), kind = "note"))))
    shiny::updateTextInput(session, "script_note", value = "")
  })
  output$download_script <- shiny::downloadHandler(
    filename = function() sprintf("gnafr-session-%s.R", format(Sys.time(), "%Y%m%d-%H%M")),
    content = function(file) writeLines(.app_script_text(steps(), comments = isTRUE(prefs()$comments)), file))

  list(record = record, steps = steps, text = text)
}
