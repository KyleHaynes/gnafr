# Controls and their help. Each control has a one-line hover tip and,
# where there is more to say, an "i" beside its label with what it does and
# when to change it. Keep the text with the input ID here, so every control is
# explained in one place.

.APP_HELP <- list(
  db_path = list(tip = "The DuckDB file holding the address lookup, on the computer running R.",
    more = c("Enter the full path, for example C:/data/gnaf_qld.duckdb. To build a new lookup, enter a path that does not exist yet, connect, then use Build on this page.")),
  read_only = list(tip = "Open the database without the right to change it.",
    more = c("Use this when another R session already has the database open: DuckDB lets several sessions read one file, but only one write to it. Matching works read-only, but the match cache is not updated and the Database page cannot change anything.")),
  browse_lookup = list(tip = "Find a lookup file."),
  connect = list(tip = "Open the database at this path. Any open database is closed first."),
  inspect_address = list(tip = "Type one address as you would write it. Press Enter to search, or / from anywhere to jump here."),
  inspect_pid = list(tip = "Optional: a G-NAF address ID such as GAQLD155009319. It is looked up directly."),
  inspect_n = list(tip = "How many candidates to show for this search. Only affects this page.",
    more = c("More candidates make it easier to see what else came close. The best candidate and its label are the same however many you ask for.")),
  inspect = list(tip = "Search for this address with the current settings."),
  batch_mode = list(tip = "Paste a few addresses, or use a CSV or RDS file for a large batch."),
  addresses = list(tip = "One address per line. Leave a line blank if that row has only an address ID."),
  address_detail_pid = list(tip = "Optional: G-NAF address IDs, one per line, lined up with the addresses above.",
    more = c("An ID is looked up directly. Put it on the same line number as its address, or give IDs alone. If an ID is not found, its address (if any) is matched in the usual way.")),
  batch_file = list(tip = "A CSV, or an RDS file holding a data frame. Its first rows are shown below so you can pick the address column."),
  batch_address_col = list(tip = "The column that holds the addresses. Picked for you when a column looks like addresses; the choice is remembered for files with the same columns."),
  batch_pid_col = list(tip = "Optional: a column of G-NAF address IDs (such as GAQLD155009319). An ID is looked up directly; when it is not found, the address is matched instead."),
  batch_path = list(tip = "For a large CSV or RDS file already on the computer running R, type its path instead of uploading it."),
  run_match = list(tip = "Match every row with the current settings. The last finished batch stays browsable while it runs."),
  cancel_match = list(tip = "Stop the running batch. Nothing it has done so far is kept."),
  download_results = list(tip = "Every row of the last finished batch, all candidates included, as CSV."),
  download_top = list(tip = "One row per input: just the best candidate (or the unmatched row), as CSV."),
  download_review = list(tip = "Only the inputs whose best candidate needs a check (accept with changes, review or no match), as CSV."),
  download_joined = list(tip = "Your own rows, every column and in their order, with the best match added in columns that start gnafr_.",
    more = c("Choose the match columns to add under Match columns to add. An input with no match keeps its row, with the match columns empty and gnafr_action set to unmatched.")),
  joined_format = list(tip = "The file type for Your rows with their best match: CSV for spreadsheets, RDS to keep R column types, Parquet for large files and other tools."),
  joined_cols = list(tip = "The match columns added to your rows, each named gnafr_ and the column name. Drag to reorder."),
  max_results = list(tip = "How many candidates to return for each address in a batch.",
    more = c("1 is fastest and is what most work needs: the best candidate.",
             "More than 1 returns runners-up too, which helps when reviewing ties, but it switches off the match cache and the exact-label shortcut, so large batches run slower.")),
  min_score = list(tip = "Candidates scoring under this are not returned.",
    more = c("Under the default ladder scoring this is confidence (0 to 100); under legacy scoring it is the weighted total.",
             "The default, 60, drops guesses. Lower it to see weak candidates for addresses that found nothing; raise it to 90 to return only matches you could accept.")),
  scoring = list(tip = "How candidates are scored and ranked.",
    more = c("Confidence ladder (default): each candidate gets a confidence, a match level, match codes, a status and an action. This is what every explanation in the app is about.",
             "Legacy weights: the older weighted total, made of six parts whose weights you can set. No action, level or codes.")),
  sources = list(tip = "Add how many sources hold each match, and how far apart their points are.",
    more = c("Only matters once another source, such as Queensland's PLI, has been loaded. Adds n_sources and source_distance_m. Points far apart mean the location is less certain.")),
  include_custom = list(tip = "Also search the addresses you added yourself.",
    more = c("Custom addresses (added on the Database page, or with gnaf_add()) compete with G-NAF's. Clear this to match against G-NAF alone, which also lets the fast exact-label shortcut work.")),
  include_aliases = list(tip = "Also search alternative names for addresses, streets and suburbs.",
    more = c("G-NAF knows many addresses by more than one name: a suburb's old name, a street's other name, an address's alternative. Including them finds more matches. Clear it to search official names only.")),
  alias_types = list(tip = "Search only some kinds of alternative names. Empty means all of them.",
    more = c("Choose \"Core rows\" to keep the official addresses, plus any alias kinds you want. Leave it empty to search everything. Has no effect when \"Include aliases\" is off.")),
  resolve_principal = list(tip = "For a match on an alternative name, add the official address alongside it.",
    more = c("Adds principal_address_label, principal_longitude and friends. The match itself is not changed.")),
  return_principal = list(tip = "Return the official address instead of an alternative name.",
    more = c("When the match is an alias, its address fields are replaced with those of the official address. The original is kept in matched_ columns, and scores still describe the original.")),
  return_primary = list(tip = "Return the building instead of the unit.",
    more = c("When the match is a unit (a secondary address), its address fields are replaced with those of its building. Use this for building-level work. The original is kept in matched_ columns.")),
  locality_fallback = list(tip = "When the suburb looks wrong, search again by suburb name across postcodes.",
    more = c("Catches addresses whose postcode is wrong or missing, and suburbs that span postcodes. Leave it on unless you are testing.")),
  street_number_fallback = list(tip = "When the house number is not found, still find the street.",
    more = c("G-NAF lags new houses by months. With this on, an address whose number is missing is matched to its street (match level Street only) instead of nothing. Leave it on.")),
  street_only_fallback = list(tip = "As a last resort, match anything left to a street on its own.",
    more = c("Needs street-level aliases in the database (built with the database by default). Gives a rough location for addresses that otherwise find nothing. Off by default because the points are only approximate.")),
  fallback_threshold = list(tip = "Results at or below this weighted score get a second search.",
    more = c("Default 90. A clean, correct match scores 95 or more; one at 90 or less usually has a real problem in its suburb, street or number, so it is worth searching again. Raise it to search again more often (slower); lower it to search again less.")),
  normalize = list(tip = "Tidy the text before reading it: spacing, punctuation and common spellings.",
    more = c("Leave it on. Turn it off only to test how the raw text behaves.")),
  cache = list(tip = "Remember confident matches and reuse them next time.",
    more = c("Matches at or above the cache threshold are stored in the database, and the same address is answered instantly next time. Only used with the default settings and one result per input. Clear the cache on the Database page after changing the lookup.")),
  cache_threshold = list(tip = "Only matches at least this confident are remembered.", more = character()),
  verbose = list(tip = "Print progress and timings to the R console. Useful for finding what is slow."),
  geographies = list(tip = "Add the area each address falls in, from boundary layers loaded into the database.",
    more = c("For example SA2 or local government area. Load layers with gnaf_add_geography(). Empty adds none.")),
  diff_pair = list(tip = "Which two versions of the address to compare."),
  diff_granularity = list(tip = "Highlight whole changed words, or single changed letters."),
  diff_changes_only = list(tip = "Hide rows where the two texts are the same."),
  diff_extra_cols = list(tip = "Columns shown before the comparison, in this order. Drag to reorder. Your raw input is there to start with; drop it or add others, such as confidence."),
  gnaf_dir = list(tip = "The folder of G-NAF's Standard files, unzipped. It holds one set of PSV files for each state."),
  build_states = list(tip = "Which states to load. ALL loads every state in the folder.",
    more = c("Queensland alone is about 3 million addresses and takes a few minutes. All of Australia is about 15 million and needs more memory and time.")),
  pli_path = list(tip = "Optional: Queensland's property index (PLI) file or zip. Leave empty for G-NAF only.",
    more = c("The PLI adds Queensland addresses G-NAF is missing (often new estates and rural lots) and a second point for addresses both hold.")),
  build = list(tip = "Build the lookup into the connected database. This replaces what is there and can take several minutes."),
  load_pli = list(tip = "Add the PLI to the lookup that is already built."),
  add_kind = list(tip = "How to store the addresses you add.",
    more = c("Custom addresses are matched like G-NAF's, competing with them.",
             "A named source (such as council) is linked to the G-NAF addresses it shares, adding only those G-NAF lacks. Each keeps its own point, and you can remove the whole source later.")),
  add_mode = list(tip = "Type one address, or upload many as a CSV."),
  add_file = list(tip = "A CSV with the columns listed below, and a header row."),
  source_name = list(tip = "A short lower-case name for the source, such as council. Used to remove it later."),
  source_pid = list(tip = "The source's own ID for this address. Leading zeroes are kept."),
  number_first = list(tip = "The house number, such as 12."),
  street_name = list(tip = "The street name without its type, such as George."),
  street_type = list(tip = "The street type, such as STREET or ROAD."),
  locality_name = list(tip = "The suburb or town."),
  state = list(tip = "The state, such as QLD."),
  postcode = list(tip = "The four-digit postcode."),
  longitude = list(tip = "Optional: east-west position in decimal degrees, such as 153.0251."),
  latitude = list(tip = "Optional: north-south position in decimal degrees, such as -27.4698."),
  add_rows = list(tip = "Save these addresses into the connected database."),
  remove_source = list(tip = "The named source to remove."),
  remove = list(tip = "Remove the chosen source. You will be asked to confirm."),
  confirm_remove = list(tip = "Permanently remove this source's addresses and links."),
  cancel_remove = list(tip = "Keep the source."),
  download_view = list(tip = "Download every row the table's filters, search and order give, across all pages, not only this page. Also added to the R script."),
  options_save = list(tip = "Save these options and every match setting as your defaults. They come back each time the app starts."),
  options_load = list(tip = "Put back the options and match settings you saved last."),
  options_reset = list(tip = "Put every option and match setting back to the standard ones. Your saved defaults are kept."),
  script_note = list(tip = "A note to yourself or a colleague. It goes into the script as a comment."),
  script_add_note = list(tip = "Add the note as the next step."),
  script_pause = list(tip = "Stop or restart adding steps. Pausing keeps the steps already recorded."),
  script_clear = list(tip = "Remove every step and start the script again. Nothing in the app is undone."),
  download_script = list(tip = "Save the script as a .R file you can run, change or share."),
  rebuild_exact = list(tip = "Rebuild the exact-label shortcut. Do this after changing gnaf_addresses yourself."),
  rebuild_det = list(tip = "Rebuild the one-slip keys. Do this after changing gnaf_addresses yourself."),
  rebuild_locality = list(tip = "Rebuild the suburb index used when a postcode is wrong."),
  clear_cache = list(tip = "Forget every remembered match. Do this after changing the lookup or upgrading gnafr."),
  confirm_clear_cache = list(tip = "Empty the match cache."),
  cancel_clear_cache = list(tip = "Keep the match cache."),
  cache_session_rollback = list(tip = "Forget only the matches remembered since this app session started. Older ones are kept."),
  review_path = list(tip = "A review project's file (.duckdb), on the computer running R."),
  review_open_btn = list(tip = "Open this project. It opens where you left off: the same row and filter."),
  review_read_only = list(tip = "Look at the project without changing it. Use this when someone else has it open."),
  review_file = list(tip = "The CSV or RDS file of rows to geocode and review. Every column is kept."),
  review_data_path = list(tip = "For a large file already on the computer running R, type its path instead of uploading it."),
  review_address_col = list(tip = "The column that holds the addresses."),
  review_pid_col = list(tip = "Optional: a column of G-NAF address IDs, looked up directly."),
  review_new_path = list(tip = "Where to save the new project. Keep it somewhere backed up: it holds every decision."),
  review_create = list(tip = "Copy the rows into a new project file. Nothing is matched until you press Geocode."),
  review_close = list(tip = "Close the project. Everything is already saved."),
  review_candidates = list(tip = "How many candidates to fetch for each row that needs a review.",
    more = c("5 suits most work. More helps where many addresses share a street or building, but takes longer.")),
  review_geocode = list(tip = "Match the rows not yet geocoded, then fetch candidates for those that need a review. Stopped runs carry on where they stopped."),
  review_cancel_btn = list(tip = "Stop geocoding. Pieces already finished are kept."),
  review_format = list(tip = "The file type for the export and the decision log: CSV for spreadsheets, RDS to keep R column types, Parquet for large files and other tools."),
  review_export = list(tip = "Your rows, in their order, with the accepted or chosen match and every decision, in columns that start gnafr_."),
  review_log = list(tip = "Every decision ever made in this project, in order, including the ones later undone."),
  review_leave_out = list(tip = "Leave rows marked Exclude out of the export. Unticked, they are kept with gnafr_include = FALSE."),
  review_cols = list(tip = "The match columns added to your rows, each named gnafr_ and the column name. Drag to reorder."),
  review_show = list(tip = "Which rows the queue lists.",
    more = c("To review: rows that need a review and have no decision yet.", "Needs a review: every row whose best match is not Accept.",
             "Decided: rows accepted, chosen or marked can't geocode, by anyone.")),
  review_actions = list(tip = "Only rows whose best match has one of these actions. None ticked means all."),
  review_search = list(tip = "Rows whose input or best match contains this text, or the row with this number."),
  review_advance = list(tip = "After Accept, Choose or Can't geocode, open the next row to review."),
  review_undo = list(tip = "Take back the latest decision in this project, whichever row it was on. Press again to go further back. Key: U."),
  review_prev = list(tip = "The previous row the filter shows. Keys: K or the left arrow."),
  review_next = list(tip = "The next row the filter shows. Keys: J or the right arrow."),
  review_next_todo = list(tip = "The next row still to review: first among the rows the filter shows, then anywhere. Key: N."),
  review_status = list(tip = "Only ties (two different addresses score the same) or close calls (another address within 3 points). These are the rows where your choice matters most."),
  review_levels = list(tip = "Only rows whose best match reaches this level, such as Street only or Suburb only."),
  review_conf = list(tip = "Only rows whose best match's confidence is in this range."),
  review_suburbs = list(tip = "Only rows whose best match is in these suburbs."),
  review_add_custom = list(tip = "Add this row's address and the point placed by hand to the lookup's custom addresses, so the same address matches in later batches. You check its parts first."),
  review_split = list(tip = "Only ties and close calls whose candidates fall in different areas of a boundary layer (council, school catchment, SA1 and so on), so the choice changes the area. Shown when the project was geocoded with boundary layers (Settings)."),
  review_area_layer = list(tip = "A boundary layer the project was geocoded with, to filter by its areas."),
  review_areas = list(tip = "Only rows whose best match, or a candidate within 3 points of it, is in one of these areas."),
  review_sort = list(tip = "The order of the queue, and of Next and Previous."),
  review_saved = list(tip = "Filters saved in this project. Choose one to use it."),
  review_save_filter = list(tip = "Keep this filter, order and grouping under a name, in the project."),
  review_delete_filter = list(tip = "Delete the saved filter chosen beside it."),
  review_clear_filters = list(tip = "Back to every row still to review, with no other filter."),
  review_group_by = list(tip = "Put rows with the same problem together, biggest group first: the same written address, the same kind of tie, or the same street and suburb."),
  review_map_mode = list(tip = "Show this record's candidates, or every row the filter shows, to find a troublesome area."),
  review_bulk = list(tip = "Copy this row's decision to the rows like it, after a preview. Rows decided by hand are left alone unless you say so. One Undo takes it all back."),
  review_search_text = list(tip = "The address to search for. Fix the spelling, add the suburb or postcode, or paste a G-NAF address ID. Your row itself is never changed."),
  review_search_how = list(tip = "As written matches the text as an address. By G-NAF address ID fetches one address. Nearby numbers lists the same street near the house number. Other suburbs lists the same street everywhere in the state."),
  review_search_go = list(tip = "Search and show what it finds as this row's candidates. Accepting one is recorded as edited, with the text searched."),
  review_run = list(tip = "Go back to the candidates from the geocoding, or from an earlier search."),
  review_manual = list(tip = "Click the map where the address is to save that point for this row. The export has the point and your description, and no G-NAF address."),
  review_geocode_again = list(tip = "Match again every row nobody has decided, with the lookup and settings open now. Decisions already made are kept."),
  review_accept = list(tip = "Use the selected candidate for this row. Key: Enter."),
  review_reason = list(tip = "Why this row can't be geocoded. Kept with the decision."),
  review_cant = list(tip = "Mark this row as one that can't be geocoded, with the reason. Its match columns are left empty in the export. Key: X."),
  review_flag = list(tip = "Mark this row to come back to. Flagging is not a decision. Key: F."),
  review_exclude = list(tip = "Mark this row to leave out of the output, or put it back. Key: E."),
  review_clear = list(tip = "Take back this row's decision, so it is to review again. Flag, exclusion and note stay."),
  review_note = list(tip = "A note kept with the row. It is saved with your next decision, or with Save note."),
  review_save_note = list(tip = "Save the note now."),
  review_prev_page = list(tip = "The previous page of the queue."),
  review_next_page = list(tip = "The next page of the queue."),
  mode_work = list(tip = "The usual settings, with the match cache on."),
  mode_test = list(tip = "No match cache, nothing kept: every address is worked out by today's code."),
  app_mode = list(tip = "Real work uses the usual settings. Testing switches off the match cache and keeps nothing.",
    more = c("Testing never reads or writes the match cache. A cached answer shows what an older version decided, not what the code does now, and a test address stored there would be answered from the cache in later real work.",
             "The checks before an accept stay on in testing, because they catch the wrong accepts testing is meant to find.",
             "Testing choices are not saved as your defaults, so the next session starts in real work unless you choose testing again.")),
  test_exact_index = list(tip = "On: an input that is exactly a G-NAF label is answered from the exact-label index without parsing. Off: the parser and scoring answer it too.",
    more = c("The index is part of what gnafr ships, so it is on by default. Switch it off to test parsing and scoring on clean labels.")),
  test_det_keys = list(tip = "On: an input that names exactly one address after a single fix (postcode, suburb or street type) is answered from the one-slip keys. Off: scoring answers it.",
    more = c("The keys are part of what gnafr ships, so they are on by default. Switch them off to test scoring on these inputs."))
)

.app_help_tip <- function(id) {
  if (startsWith(id, "w_")) return("Points this part adds to the legacy weighted score. The six weights must add up to 100.")
  if (endsWith(id, "_page")) return("Which page of results to show. Pages are fetched from the server as you go.")
  if (endsWith(id, "_size")) return("How many rows to show on each page.")
  if (endsWith(id, "_field")) return("Search only this column. Empty searches the address text and ID.")
  if (endsWith(id, "_sort")) return("Order every page by this column.")
  if (endsWith(id, "_descending")) return("Largest values, or the end of the alphabet, first.")
  if (endsWith(id, "_search")) return("Find text in every page of results, not just this one.")
  if (endsWith(id, "_action")) return("Show only inputs whose best candidate has one of these actions.")
  if (endsWith(id, "_status")) return("Show only inputs whose best candidate has one of these statuses.")
  if (endsWith(id, "_top")) return("Show only the best candidate for each input.")
  if (endsWith(id, "_cols")) return("Add more columns to the table.")
  .APP_HELP[[id]]$tip %||% ""
}

# A control wrapped with its hover tip. A text `label` gets an "i" when the
# control has more to explain.
.app_input <- function(widget, id, label = NULL, ...) {
  more <- .APP_HELP[[id]]$more
  if (is.character(label) && length(more)) {
    label <- shiny::tagList(label, .app_info(title = label, lapply(more, shiny::tags$p)))
  }
  args <- c(list(id, label), list(...))
  shiny::tags$div(class = "gnafr-control", `data-gnafr-tip` = .app_help_tip(id), do.call(widget, args))
}

# A button that is switched off while a batch runs.
.app_locked <- function(tag) htmltools::tagAppendAttributes(tag, `data-gnafr-lock` = "true")

# A slow button: once pressed it shows `text` with a spinner, and cannot be
# pressed again, until the app has answered (see gnafr-app.js).
.app_go <- function(text, tag) htmltools::tagAppendAttributes(tag, `data-gnafr-go` = text)

# ---- Settings ---------------------------------------------------------------

.APP_ALIAS_CHOICES <- c(
  "Core rows (official addresses)" = "__core__",
  "Street-only aliases" = "street_only",
  "Address aliases (ADDRESS:RA)" = "ADDRESS:RA",
  "Address synonyms (ADDRESS:SYN)" = "ADDRESS:SYN",
  "Locality synonyms (LOCALITY:SYN)" = "LOCALITY:SYN",
  "Locality street refs (LOCALITY:SR)" = "LOCALITY:SR",
  "Street synonyms (STREET:SYN)" = "STREET:SYN",
  "Street alternatives (STREET:ALT)" = "STREET:ALT"
)
.gnaf_alias_type_choices <- function() .APP_ALIAS_CHOICES

# gnaf_match()'s own defaults, except that the app is quiet in the console.
.app_defaults <- function() {
  w <- .default_match_weights()
  list(max_results = 1L, min_score = 60L, scoring = "ladder", sources = TRUE,
       include_custom = TRUE, include_aliases = TRUE, alias_types = character(),
       resolve_principal = FALSE, return_principal = FALSE, return_primary = FALSE,
       locality_fallback = TRUE, street_number_fallback = TRUE, street_only_fallback = FALSE,
       fallback_threshold = 90L, normalize = TRUE, cache = TRUE, cache_threshold = 95L,
       verbose = FALSE, geographies = character(),
       w_postcode = w$postcode, w_suburb = w$suburb, w_street_name = w$street_name,
       w_street_type = w$street_type, w_number = w$number, w_flat = w$flat)
}

.APP_PRESETS <- list(
  standard = list(label = "Standard", icon = "check",
    about = "gnaf_match()'s defaults: the best candidate for each address, guesses dropped. Right for most work.",
    set = list()),
  explore = list(label = "Show alternatives", icon = "layer-group",
    about = "Up to 5 candidates for each address, down to confidence 40. For reviewing ties and close calls.",
    set = list(max_results = 5L, min_score = 40L)),
  strict = list(label = "Only sure matches", icon = "shield-halved",
    about = "Return a match only when its confidence is 90 or more. Everything else comes back unmatched.",
    set = list(min_score = 90L)),
  everything = list(label = "Find something for everything", icon = "magnifying-glass-location",
    about = "No minimum score, and a street-level last resort. Every address gets some location, however rough.",
    set = list(min_score = 0L, street_only_fallback = TRUE, max_results = 3L))
)

.app_settings_ui <- function() {
  d <- .app_defaults()
  ctl <- .app_input
  num <- function(id, label, min = 0, max = 100) ctl(shiny::numericInput, id, label, value = d[[id]], min = min, max = max, step = 1)
  chk <- function(id, label) ctl(shiny::checkboxInput, id, label, value = d[[id]])
  card <- function(title, info, ...) bslib::card(.app_card_header(title, info), bslib::card_body(...))
  shiny::div(class = "g-page",
    shiny::div(class = "g-page-head",
      shiny::div(shiny::h2("Settings"),
        shiny::p("How addresses are matched, for both Single search and Batch. Every matching option is gnaf_match()'s own; the box at the bottom shows the same call in R. Running batches changes only how the app runs them, not the answers.")),
      shiny::actionButton("preset_standard_top", "Reset to standard", icon = shiny::icon("rotate-left"),
                          class = "btn-outline-secondary btn-sm")),
    bslib::card(class = "g-accent-card", .app_card_header("Start from a preset",
        .app_info(title = "Presets", shiny::tags$p("A preset sets several options at once. You can change any of them afterwards."))),
      bslib::card_body(bslib::layout_column_wrap(width = "240px", heights_equal = "row",
        !!!lapply(names(.APP_PRESETS), function(id) {
          p <- .APP_PRESETS[[id]]
          shiny::div(
            .app_tip(shiny::actionButton(paste0("preset_", id), p$label, icon = shiny::icon(p$icon),
                                         class = "btn-outline-primary w-100"), p$about),
            .app_hint(style = "margin-top:6px;", p$about))
        })))),
    bslib::layout_column_wrap(width = "380px", heights_equal = "row",
      card("What comes back", .app_info(title = "What comes back",
          shiny::tags$p("How many candidates each address returns, the lowest score worth returning, and how scores are worked out.")),
        num("max_results", "Candidates per address (batch)", 1, 50),
        num("min_score", "Minimum score"),
        ctl(shiny::radioButtons, "scoring", "Scoring", c("Confidence ladder" = "ladder", "Legacy weights" = "legacy"),
            selected = d$scoring, inline = TRUE),
        chk("sources", "Report agreement between sources")),
      card("Searching harder", .app_info(title = "Second searches",
          shiny::tags$p("When the first search finds nothing good, gnafr can search again in other ways. Each is cheap and safe; the defaults suit nearly everyone.")),
        chk("locality_fallback", "Search again by suburb name"),
        chk("street_number_fallback", "Find the street when the number is missing"),
        chk("street_only_fallback", "Street-level last resort"),
        num("fallback_threshold", "Search again at or below")),
      card("Alternative names and linked addresses", .app_info(title = "Aliases",
          shiny::tags$p("G-NAF holds alternative names for many addresses, streets and suburbs, and links units to their buildings. These options choose what is searched and what is returned.")),
        chk("include_aliases", "Include alternative names"),
        ctl(shiny::selectizeInput, "alias_types", "Only these kinds", choices = .APP_ALIAS_CHOICES,
            multiple = TRUE, options = list(placeholder = "All kinds (default)")),
        chk("resolve_principal", "Add the official address for an alias"),
        chk("return_principal", "Return the official address instead"),
        chk("return_primary", "Return the building instead of the unit")),
      card("What is searched and added", NULL,
        chk("include_custom", "Include your custom addresses"),
        ctl(shiny::selectizeInput, "geographies", "Add areas from boundary layers", choices = NULL, multiple = TRUE,
            options = list(placeholder = "None"))),
      card("Running batches", .app_info(title = "Running batches",
          shiny::tags$p("A trade-off between speed, seeing what is happening, and what your computer can cope with. The usual settings are a background batch in pieces of 100,000.")),
        .app_opt(shiny::checkboxInput, "background", "Run batches in the background", .app_option_defaults()$background),
        shiny::conditionalPanel("input.opt_background",
          .app_opt(shiny::numericInput, "chunk_size", "Addresses per piece", .app_option_defaults()$chunk_size,
                   min = 1000, step = 10000),
          shiny::uiOutput("chunk_hint")),
        shiny::conditionalPanel("!input.opt_background",
          .app_hint("The batch is matched in one go, and the app waits until it finishes."))),
      card("Speed and tidying", NULL,
        chk("normalize", "Tidy the text before reading it"),
        chk("cache", "Remember confident matches"),
        num("cache_threshold", "Remember at or above"),
        chk("verbose", "Print progress in the R console")),
      card("Legacy weights", .app_info(title = "Weights",
          shiny::tags$p("Only used with Legacy scoring. Each part of the address earns up to this many points, and the six must add up to 100. The confidence ladder ignores them.")),
        bslib::layout_column_wrap(width = "140px",
          num("w_postcode", "Postcode"), num("w_suburb", "Suburb"), num("w_street_name", "Street name"),
          num("w_street_type", "Street type"), num("w_number", "House number"), num("w_flat", "Unit and level")),
        shiny::uiOutput("weights_check"))),
    bslib::card(.app_card_header("The same call in R",
        .app_info(title = "Reproduce in R", shiny::tags$p("Only options that differ from gnaf_match()'s defaults are written out. Paste this into R to get exactly what the app gets.")),
        .app_copy_button("settings_code_text", "Copy")),
      bslib::card_body(shiny::uiOutput("settings_code"))))
}

# The current settings as gnaf_match() arguments.
.app_match_options <- function(input) {
  include_aliases <- isTRUE(input$include_aliases)
  raw_types <- input$alias_types
  alias_types <- if (!include_aliases || !length(raw_types)) NULL else if ("__core__" %in% raw_types) {
    c(NA_character_, setdiff(raw_types, "__core__"))
  } else raw_types
  geo <- input$geographies
  geographies <- if (!length(geo)) NULL else if ("__all__" %in% geo) TRUE else setdiff(geo, "__all__")
  weights <- list(postcode = as.numeric(input$w_postcode), suburb = as.numeric(input$w_suburb),
                  street_name = as.numeric(input$w_street_name), street_type = as.numeric(input$w_street_type),
                  number = as.numeric(input$w_number), flat = as.numeric(input$w_flat))
  if (anyNA(unlist(weights)) || length(unlist(weights)) != 6L ||
      !isTRUE(all.equal(sum(unlist(weights)), 100, tolerance = 1e-8)))
    stop("The legacy weights must add up to 100. Fix them in Settings.")
  int <- function(x, default) { x <- suppressWarnings(as.integer(x)); if (length(x) != 1L || is.na(x)) default else x }
  list(
    max_results = max(1L, int(input$max_results, 1L)), min_score = int(input$min_score, 60L),
    include_custom = isTRUE(input$include_custom), include_aliases = include_aliases,
    alias_types = alias_types, resolve_principal = isTRUE(input$resolve_principal),
    return_principal = isTRUE(input$return_principal), return_primary = isTRUE(input$return_primary),
    locality_fallback = isTRUE(input$locality_fallback), street_only_fallback = isTRUE(input$street_only_fallback),
    fallback_threshold = int(input$fallback_threshold, 90L), weights = weights,
    normalize = isTRUE(input$normalize), cache = isTRUE(input$cache),
    cache_threshold = int(input$cache_threshold, 95L), verbose = isTRUE(input$verbose),
    street_number_fallback = isTRUE(input$street_number_fallback),
    scoring = input$scoring %||% "ladder", sources = isTRUE(input$sources), geographies = geographies)
}

.app_apply_preset <- function(session, id) {
  d <- utils::modifyList(.app_defaults(), .APP_PRESETS[[id]]$set)
  for (k in c("max_results", "min_score", "fallback_threshold", "cache_threshold",
              grep("^w_", names(d), value = TRUE)))
    shiny::updateNumericInput(session, k, value = d[[k]])
  for (k in c("sources", "include_custom", "include_aliases", "resolve_principal", "return_principal",
              "return_primary", "locality_fallback", "street_number_fallback", "street_only_fallback",
              "normalize", "cache", "verbose"))
    shiny::updateCheckboxInput(session, k, value = d[[k]])
  shiny::updateRadioButtons(session, "scoring", selected = d$scoring)
  shiny::updateSelectizeInput(session, "alias_types", selected = character())
}

# R code for one value, as it would be typed.
.app_r_value <- function(x) {
  if (is.null(x)) return("NULL")
  if (!length(x)) return(paste0(class(x)[1L], "()"))
  if (is.list(x)) return(paste0("list(", paste(sprintf("%s = %s", names(x), vapply(x, .app_r_value, "")), collapse = ", "), ")"))
  if (length(x) > 1L) return(paste0("c(", paste(vapply(x, .app_r_value, ""), collapse = ", "), ")"))
  if (is.na(x)) return(if (is.character(x)) "NA_character_" else "NA")
  if (is.character(x)) return(encodeString(x, quote = "\""))
  if (is.logical(x)) return(if (x) "TRUE" else "FALSE")
  if (is.numeric(x) && x == round(x)) return(paste0(format(x, scientific = FALSE), if (is.integer(x)) "L" else ""))
  format(x)
}

# The gnaf_match() arguments, as "name = value", that differ from its
# defaults. verbose is left out: it only changes what the console shows.
.app_match_args <- function(opts) {
  defaults <- formals(gnaf_match)
  is_default <- function(name, x) {
    if (name == "verbose") return(TRUE)
    if (name == "scoring") return(identical(x, "ladder"))
    if (name == "weights") return(isTRUE(all.equal(unlist(x)[names(.default_match_weights())],
                                                   unlist(.default_match_weights()))))
    d <- tryCatch(eval(defaults[[name]]), error = function(e) NULL)
    if (is.numeric(d) && is.numeric(x)) return(isTRUE(all.equal(as.numeric(d), as.numeric(x))))
    if (is.null(d) && !length(x)) return(TRUE)
    identical(d, x)
  }
  keep <- names(opts)[!vapply(names(opts), function(n) is_default(n, opts[[n]]), logical(1))]
  vapply(keep, function(n) paste(n, "=", .app_r_value(opts[[n]])), "", USE.NAMES = FALSE)
}

# A function call, on one line when it fits and one argument a line otherwise.
.app_r_call <- function(fun, args, assign = NULL, width = 78L) {
  lhs <- if (is.null(assign)) "" else paste(assign, "<- ")
  one <- paste0(lhs, fun, "(", paste(args, collapse = ", "), ")")
  if (nchar(one) <= width && !any(grepl("\n", args, fixed = TRUE))) return(one)
  paste0(lhs, fun, "(\n  ", paste(gsub("\n", "\n  ", args, fixed = TRUE), collapse = ",\n  "), "\n)")
}

# R code for a gnaf_match() call with these options, writing out only what
# differs from the function's defaults.
.app_r_code <- function(opts, addresses = NULL, pid = NULL, db_path = NULL, max_results = NULL) {
  if (!is.null(max_results)) opts$max_results <- max_results
  args <- character()
  if (length(addresses)) args <- c(args, .app_r_value(addresses))
  args <- c(args, "con")
  if (length(pid) && any(nzchar(pid))) args <- c(args, paste("address_detail_pid =", .app_r_value(pid)))
  args <- c(args, .app_match_args(opts))
  paste0("library(gnafr)\n",
         "con <- gnaf_connect(", .app_r_value(db_path %||% "path/to/lookup.duckdb"), ")\n",
         paste0(.app_r_lookups(opts), if (length(.app_r_lookups(opts))) "\n"),
         .app_r_call("gnaf_match", args, "result"), "\n",
         "gnaf_match_diagnostics(result)   # checks and warnings\n",
         "gnaf_join_sources(result, con)   # every source's point")
}

# One line of badges saying how matching is set up.
.app_settings_summary <- function(opts) {
  if (inherits(opts, "error")) return(shiny::div(class = "g-hint", style = "color:var(--g-danger-text);",
                                                 conditionMessage(opts), " ", .app_nav_link("Open Settings", "settings")))
  bits <- list(
    .app_badge(if (identical(opts$scoring, "legacy")) "Legacy scoring" else "Confidence ladder", "info",
               "How candidates are scored. Change it in Settings."),
    .app_badge(paste("Minimum", opts$min_score), "muted", "Candidates scoring under this are not returned."),
    .app_badge(paste(opts$max_results, if (opts$max_results == 1L) "candidate per address" else "candidates per address"),
               "muted", "How many candidates a batch returns for each address."))
  off <- c(if (!opts$locality_fallback) "suburb search", if (!opts$street_number_fallback) "street search")
  if (length(off)) bits <- c(bits, list(.app_badge(paste("Off:", paste(off, collapse = ", ")), "warn",
                                                   "Second searches that are switched off.")))
  if (opts$street_only_fallback) bits <- c(bits, list(.app_badge("Street-level last resort", "warn",
                                                                 "Unmatched addresses get a rough street point.")))
  if (!opts$include_aliases) bits <- c(bits, list(.app_badge("No alternative names", "warn", "Alternative names are not searched.")))
  if (.app_testing(opts)) bits <- c(list(.app_badge("Testing mode", "warn", .APP_MODES$test$about)), bits)
  if (!opts$cache) bits <- c(bits, list(.app_badge("Cache off", "muted", "Matches are not remembered.")))
  shiny::div(class = "g-row", style = "font-size:12px;", shiny::tags$span(class = "g-hint", style = "margin:0;", "Matching with:"),
             bits, .app_nav_link("Change", "settings"))
}

.app_page_controls <- function(view, filters = FALSE) {
  shiny::div(class = "g-pager",
    shiny::div(style = "min-width:260px;flex:1;", .app_input(shiny::textInput, paste0(view, "_search"), NULL,
      placeholder = "Search every page: address text or ID")),
    .app_input(shiny::selectInput, paste0(view, "_field"), NULL, choices = c("Address text or ID" = ""), width = "170px"),
    .app_input(shiny::selectInput, paste0(view, "_sort"), NULL, choices = c("Input order" = ""), width = "160px"),
    .app_input(shiny::checkboxInput, paste0(view, "_descending"), "Descending"),
    shiny::tags$span("Page"),
    .app_input(shiny::numericInput, paste0(view, "_page"), NULL, 1L, min = 1L, step = 1L),
    shiny::textOutput(paste0(view, "_pages"), inline = TRUE),
    .app_input(shiny::selectInput, paste0(view, "_size"), NULL, choices = c("12 rows" = 12, "25 rows" = 25,
                                                                           "50 rows" = 50, "100 rows" = 100),
               width = "105px"))
}
