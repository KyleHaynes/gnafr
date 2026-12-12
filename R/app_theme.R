# Look and feel of gnaf_app().
#
# The palette, the dark header with its accent rule, the stat tiles, the "i"
# help overlays and the remembered light/dark and tooltip choices are borrowed
# from the mgid Group Checker's design system, so the two apps feel related.
# Every colour is a CSS variable (inst/app/gnafr-app.css); dark mode swaps the
# variables, not the rules. Tables and maps stay on white in dark mode: their
# colours carry meaning (confidence, action) and are chosen against white.
#
# System fonts only, so nothing is fetched from the web.

.APP_FONTS <- c("system-ui", "-apple-system", "Segoe UI Variable Text", "Segoe UI",
                "Roboto", "Helvetica Neue", "Arial", "sans-serif")

.APP_COLOURS <- c(
  accent = "#0f8a5f", accent_hover = "#0b6e4c", link = "#1d6fb8", blue = "#2563eb",
  amber = "#d97706", danger = "#dc2626", violet = "#6d28d9", header = "#10201c",
  muted = "#64748b"
)

.app_theme <- function() {
  fonts <- do.call(bslib::font_collection, as.list(.APP_FONTS))
  bslib::bs_theme(
    version = 5,
    primary = .APP_COLOURS[["accent"]],
    success = .APP_COLOURS[["accent"]],
    info = .APP_COLOURS[["blue"]],
    warning = .APP_COLOURS[["amber"]],
    danger = .APP_COLOURS[["danger"]],
    base_font = fonts, heading_font = fonts,
    "border-radius" = "0.5rem",
    "link-color" = .APP_COLOURS[["link"]],
    "font-size-base" = "0.9rem"
  )
}

# Stylesheet and script, served from inst/app.
.app_assets <- function() {
  shiny::addResourcePath("gnafr-app-assets", system.file("app", package = "gnafr"))
  shiny::tags$head(
    shiny::tags$link(rel = "stylesheet", href = "gnafr-app-assets/gnafr-app.css"),
    shiny::tags$script(shiny::HTML(paste0("window.gnafrTerms = ", .app_client_terms(), ";"))),
    shiny::tags$script(src = "gnafr-app-assets/gnafr-app.js"),
    shiny::tags$style(shiny::HTML(jsdiffr::diff_css_default()))
  )
}

# A small "i" that opens its explanation over the page on click (or Enter),
# and closes on a click elsewhere or Escape. Takes any tags, links included,
# which a hover tooltip cannot.
.app_info <- function(..., title = NULL, width = "420px") {
  shiny::tags$span(class = "g-info",
    shiny::tags$span(class = "g-info-btn", tabindex = "0", role = "button",
                     `aria-label` = paste0(title %||% "More information", ": show help"), "i"),
    shiny::tags$span(class = "g-info-pop", style = paste0("width:", width, ";"),
      if (!is.null(title)) shiny::tags$span(class = "g-info-title", title),
      ...))
}

# Hover help for any element. Off throughout the app when "Tooltips" is off.
.app_tip <- function(tag, tip) {
  if (is.null(tip) || !length(tip) || is.na(tip[[1L]]) || !nzchar(tip[[1L]])) return(tag)
  htmltools::tagAppendAttributes(tag, `data-gnafr-tip` = unname(as.character(tip)))
}

# A coloured label. `tone` is good, warn, bad, violet, info or muted. `href`
# (an anchor on the Help page, "#gl-...") opens the full explanation.
.app_badge <- function(text, tone = "muted", tip = NULL, href = NULL, class = NULL) {
  tag <- if (is.null(href)) {
    shiny::tags$span(class = paste(c("g-badge", paste0("tone-", tone), class), collapse = " "), unname(text))
  } else {
    shiny::tags$a(class = paste(c("g-badge g-gl", paste0("tone-", tone), class), collapse = " "),
                  href = href, unname(text))
  }
  .app_tip(tag, tip)
}

# A number with a caption, coloured by tone.
.app_tile <- function(value, label, tone = NULL, tip = NULL, sub = NULL) {
  .app_tip(shiny::tags$div(class = paste(c("g-tile", if (!is.null(tone)) paste0("tone-", tone)),
                                         collapse = " "),
    shiny::tags$span(class = "g-tile-val", value),
    shiny::tags$span(class = "g-tile-lab", label),
    if (!is.null(sub)) shiny::tags$span(class = "g-tile-sub", sub)), tip)
}

# Uppercase section caption, optionally with an "i".
.app_label <- function(text, info = NULL) {
  shiny::tags$div(class = "g-section-label", text, info)
}

# Muted explanatory line.
.app_hint <- function(...) shiny::tags$div(class = "g-hint", ...)

# A card header with an optional "i".
.app_card_header <- function(title, info = NULL, ...) {
  bslib::card_header(class = "g-card-head", shiny::tags$span(title, info), ...)
}

# A horizontal bar for a 0-100 value, with the action bands behind it.
.app_meter <- function(value, tone = "good") {
  value <- max(0, min(100, as.numeric(value)))
  shiny::tags$div(class = "g-meter",
    shiny::tags$div(class = "g-meter-band band-guess", style = "left:0;width:70%;"),
    shiny::tags$div(class = "g-meter-band band-look", style = "left:70%;width:20%;"),
    shiny::tags$div(class = "g-meter-band band-changes", style = "left:90%;width:5%;"),
    shiny::tags$div(class = "g-meter-band band-accept", style = "left:95%;width:5%;"),
    shiny::tags$div(class = paste0("g-meter-fill tone-", tone), style = sprintf("width:%.1f%%;", value)),
    shiny::tags$div(class = "g-meter-ticks",
      shiny::tags$span(style = "left:70%;", "70"), shiny::tags$span(style = "left:90%;", "90"),
      shiny::tags$span(style = "left:95%;", "95")))
}

# Bars for a breakdown: `counts` is a named numeric vector, `tones` and `tips`
# are named like it. Each bar's share is of the total.
.app_bars <- function(counts, labels = names(counts), tones = NULL, tips = NULL, hrefs = NULL) {
  total <- sum(counts)
  if (!total) return(.app_hint("Nothing to show yet."))
  shiny::tags$div(class = "g-bars", lapply(seq_along(counts), function(i) {
    key <- names(counts)[i]
    share <- 100 * counts[[i]] / total
    name <- if (!is.null(hrefs[[key]])) shiny::tags$a(class = "g-gl", href = hrefs[[key]], labels[[i]])
            else labels[[i]]
    .app_tip(shiny::tags$div(class = "g-bar-row",
      shiny::tags$span(class = "g-bar-name", name),
      shiny::tags$span(class = "g-bar-track",
        shiny::tags$span(class = paste0("g-bar-fill tone-", tones[[key]] %||% "info"),
                         style = sprintf("width:%.2f%%;", share))),
      shiny::tags$span(class = "g-bar-num",
        sprintf("%s (%.1f%%)", format(counts[[i]], big.mark = ","), share))), tips[[key]])
  }))
}

# Button that copies the text of element `target` to the clipboard.
.app_copy_button <- function(target, label = "Copy") {
  shiny::tags$button(type = "button", class = "btn btn-sm btn-outline-secondary",
                     `data-gnafr-copy` = target, shiny::icon("copy"), label)
}

# Empty state: a friendly box saying what will appear here.
.app_empty <- function(title, ...) {
  shiny::tags$div(class = "g-empty", shiny::tags$div(class = "g-empty-title", title), ...)
}

# A link that switches to another page of the app.
.app_nav_link <- function(text, panel, class = NULL) {
  shiny::tags$a(href = "#", class = paste(c("g-nav-link", class), collapse = " "),
                `data-gnafr-nav` = panel, text)
}
