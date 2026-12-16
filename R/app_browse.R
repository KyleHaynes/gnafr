# Browse for a lookup on the computer running R.

.APP_LOOKUP_FILES <- "\\.(duckdb|ddb|db)$"

.app_slash <- function(path) normalizePath(path, winslash = "/", mustWork = FALSE)

.app_browse_memory_file <- function() {
  getOption("gnafr.app_browse_file",
            file.path(tools::R_user_dir("gnafr", "config"), "browse-folder.rds"))
}

.app_recall_folder <- function(file = .app_browse_memory_file()) {
  dir <- if (file.exists(file)) tryCatch(readRDS(file), error = function(e) NULL)
  if (is.character(dir) && length(dir) == 1L && !is.na(dir) && dir.exists(dir)) dir
}

.app_remember_folder <- function(dir, file = .app_browse_memory_file()) {
  try({
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    saveRDS(dir, file)
  }, silent = TRUE)
  invisible(dir)
}

.app_browse_start <- function(path = "", last = .app_recall_folder()) {
  path <- trimws(path %||% "")
  if (nzchar(path)) {
    at <- .app_slash(path.expand(path))
    repeat {
      if (dir.exists(at)) return(at)
      up <- dirname(at)
      if (identical(up, ".")) return(.app_slash(getwd()))
      if (identical(up, at)) break
      at <- up
    }
  }
  .app_slash(last %||% getwd())
}

# fsutil first: dir.exists() can hang on a disconnected network drive.
.app_drives <- function() {
  if (.Platform$OS.type != "windows") return("/")
  said <- tryCatch(suppressWarnings(system2("fsutil", c("fsinfo", "drives"), stdout = TRUE, stderr = FALSE)),
                   error = function(e) character())
  said <- paste(said, collapse = " ")
  found <- regmatches(said, gregexpr("[A-Z]:(?=\\\\)", said, perl = TRUE))[[1L]]
  if (length(found)) paste0(found, "/") else Filter(dir.exists, paste0(LETTERS, ":/"))
}

.app_list_folder <- function(dir, pattern = .APP_LOOKUP_FILES) {
  up <- dirname(dir)
  if (identical(up, dir)) up <- NULL
  if (!dir.exists(dir) || file.access(dir, 4L) != 0L)
    return(list(dir = dir, up = up, error = "Can't open this folder"))
  names <- list.files(dir, no.. = TRUE)
  names <- names[!grepl("^[.$]", names)]
  info <- file.info(file.path(dir, names), extra_cols = FALSE)
  folders <- names[info$isdir %in% TRUE]
  match <- !info$isdir %in% TRUE & grepl(pattern, names, ignore.case = TRUE)
  files <- data.frame(name = names[match], size = info$size[match], modified = info$mtime[match])
  list(dir = dir, up = up, folders = folders[order(tolower(folders))],
       files = files[order(files$modified, decreasing = TRUE), , drop = FALSE], error = NULL)
}

.app_browse_ui <- function(x, places) {
  go <- function(path, icon, text, class = "g-browse-item") shiny::tags$button(type = "button", class = class,
    `data-gnafr-browse-go` = path, shiny::icon(icon), shiny::tags$span(class = "t", text))
  here <- function(name) paste0(sub("/$", "", x$dir), "/", name)
  size <- function(b) format(structure(b, class = "object_size"), units = "auto", standard = "SI")
  shiny::tagList(
    shiny::div(class = "g-browse-places", lapply(names(places), function(n)
      go(places[[n]], "folder", n, "btn btn-sm btn-outline-secondary"))),
    shiny::div(class = "g-browse-here", shiny::tags$code(x$dir)),
    shiny::div(class = "g-browse",
      if (!is.null(x$up)) go(x$up, "arrow-up", "Up"),
      lapply(seq_len(NROW(x$files)), function(i) shiny::tags$button(type = "button", class = "g-browse-item file",
        `data-gnafr-browse-pick` = here(x$files$name[i]), shiny::icon("database"),
        shiny::tags$span(class = "t", x$files$name[i]),
        shiny::tags$span(class = "m", paste0(size(x$files$size[i]), " \u00b7 ", format(x$files$modified[i], "%d %b %Y"))))),
      lapply(x$folders, function(f) go(here(f), "folder", f))),
    if (!is.null(x$error) || !NROW(x$files)) .app_hint(x$error %||% "No lookups here"))
}

.app_browse_server <- function(input, output, session, busy, pick) {
  listing <- shiny::reactiveVal(NULL)
  places <- NULL
  shiny::observeEvent(input$browse_lookup, {
    shiny::req(is.null(busy()))
    if (is.null(places)) {
      drives <- .app_drives()
      places <<- c(list(Home = .app_slash(path.expand("~"))),
                   stats::setNames(as.list(drives), sub("(?<=:)/$", "", drives, perl = TRUE)))
    }
    listing(.app_list_folder(.app_browse_start(input$db_path)))
    shiny::showModal(shiny::modalDialog(title = "Open a lookup", size = "l", easyClose = TRUE,
      shiny::uiOutput("browse_listing"), footer = shiny::modalButton("Cancel")))
  })
  output$browse_listing <- shiny::renderUI(.app_browse_ui(shiny::req(listing()), places))
  shiny::observeEvent(input$browse_go, listing(.app_list_folder(.app_slash(input$browse_go))))
  shiny::observeEvent(input$browse_pick, {
    shiny::req(is.null(busy()))
    path <- input$browse_pick
    if (!file.exists(path) || dir.exists(path)) return(listing(.app_list_folder(listing()$dir)))
    .app_remember_folder(dirname(path))
    shiny::removeModal()
    shiny::updateTextInput(session, "db_path", value = path)
    pick(path)
  })
  listing
}
