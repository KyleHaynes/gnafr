# Real work or testing (issue #47). The app asks once at the start. Testing
# works every address out from scratch and leaves nothing behind: the match
# cache is neither read nor written, and the two lookup shortcuts can be
# switched off so the parser and scoring answer clean inputs too. The
# pre-accept checks always stay on, because they catch the wrong accepts that
# testing is meant to find. Testing choices are never saved as defaults.

.APP_MODES <- list(
  work = list(label = "Geocode addresses for real work",
    about = "The usual settings. Confident matches are remembered in the match cache and answered instantly next time."),
  test = list(label = "Test the geocoder to help improve gnafr",
    about = "Testing mode works every address out from scratch and keeps nothing. Results may be a little slower."))

# The match settings for a mode. In testing, the R options the matcher reads
# go with them as an attribute, so they reach a background batch too and are
# never passed to gnaf_match() as arguments.
.app_mode_options <- function(opts, mode, exact_index = TRUE, det_keys = TRUE) {
  if (!identical(mode, "test")) return(opts)
  opts$cache <- FALSE
  lookups <- list()
  if (!isTRUE(exact_index)) lookups$gnafr.exact_index <- FALSE
  if (!isTRUE(det_keys)) lookups$gnafr.det_keys <- FALSE
  if (!isTRUE(getOption("gnafr.accept_checks", TRUE))) lookups$gnafr.accept_checks <- TRUE
  attr(opts, "gnafr_options") <- lookups
  attr(opts, "gnafr_mode") <- "test"
  opts
}

.app_testing <- function(opts) identical(attr(opts, "gnafr_mode"), "test")

# Evaluate `code` with the mode's R options set, and put them back after.
.app_with_lookups <- function(opts, code) {
  lookups <- attr(opts, "gnafr_options")
  if (length(lookups)) {
    old <- options(lookups)
    on.exit(options(old), add = TRUE)
  }
  force(code)
}

# The same options as a line of R code, for the R script.
.app_r_lookups <- function(opts) {
  lookups <- attr(opts, "gnafr_options")
  if (!length(lookups)) return(character())
  paste0(.app_r_call("options", sprintf("%s = %s", names(lookups), vapply(lookups, .app_r_value, ""))),
         "   # testing mode")
}

.app_mode_modal <- function() {
  choice <- function(id, mode, icon, class) shiny::div(style = "margin-bottom:12px;",
    .app_input(shiny::actionButton, id, .APP_MODES[[mode]]$label, icon = shiny::icon(icon),
               class = paste("btn", class), style = "width:100%;text-align:left;"),
    .app_hint(.APP_MODES[[mode]]$about))
  shiny::modalDialog(title = "What are you here to do?", easyClose = FALSE, footer = NULL,
    choice("mode_work", "work", "briefcase", "btn-primary"),
    choice("mode_test", "test", "flask", "btn-outline-warning"),
    .app_hint("You can change this at any time in Options (the gear in the header)."))
}

.app_mode_ui <- function(mode) {
  shiny::div(class = "g-opt-section", .app_label("What you're doing"),
    .app_input(shiny::radioButtons, "app_mode", NULL,
      c("Real work" = "work", "Testing the geocoder" = "test"),
      selected = if (identical(mode, "test")) "test" else "work", inline = TRUE),
    shiny::conditionalPanel("input.app_mode === 'test'",
      .app_hint("Testing never reads or writes the match cache, so every address is worked out by today's code and no test address is left behind. The checks before an accept stay on. These choices are not saved as defaults."),
      .app_input(shiny::checkboxInput, "test_exact_index", "Answer exact G-NAF labels from the exact-label index", TRUE),
      .app_input(shiny::checkboxInput, "test_det_keys", "Answer one-slip addresses from the one-slip keys", TRUE)))
}

# The mode for this session: "ask" until the user chooses.
.app_mode_server <- function(input, output, session, mode) {
  current <- shiny::reactiveVal(mode)
  if (identical(mode, "ask")) shiny::showModal(.app_mode_modal())
  set_mode <- function(value) {
    shiny::removeModal()
    current(value)
    shiny::updateRadioButtons(session, "app_mode", selected = value)
    if (identical(value, "test")) shiny::showNotification(.APP_MODES$test$about, type = "warning", duration = 6)
  }
  shiny::observeEvent(input$mode_work, set_mode("work"))
  shiny::observeEvent(input$mode_test, set_mode("test"))
  shiny::observeEvent(input$mode_change, shiny::showModal(.app_mode_modal()))
  shiny::observeEvent(input$app_mode, {
    if (!identical(input$app_mode, current()) && !(identical(current(), "ask") && identical(input$app_mode, "work")))
      current(input$app_mode)
  }, ignoreInit = TRUE)
  output$mode_pill <- shiny::renderUI({
    if (!identical(current(), "test")) return(NULL)
    .app_tip(shiny::actionLink("mode_change", class = "g-conn on", style = "color:#f59e0b;",
                               shiny::icon("flask"), "Testing"),
             "Testing mode: no match cache, nothing kept. Click to change.")
  })
  current
}
