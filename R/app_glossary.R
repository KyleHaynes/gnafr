# The app's vocabulary: what every output label means, in plain words.
#
# One list feeds the hover tooltips, the coloured badges, the Help page and the
# "how confidence was worked out" table, so they can never disagree. Points
# and thresholds are read from the matcher's own constants (.LADDER,
# .LADDER_CODE_LETTERS, .LADDER_CODE_FIELDS), so the explanations follow the
# matcher when it changes.

.APP_REPO <- "https://github.com/KyleHaynes/gnafr"
.APP_DOCS <- "https://kylehaynes.github.io/gnafr"

.app_repo_link <- function(path, text) {
  shiny::tags$a(href = paste0(.APP_REPO, "/blob/main/", utils::URLencode(path)),
                target = "_blank", rel = "noopener", text)
}

.APP_READING <- list(
  list(path = "reports/LOT_ONLY_ADDRESSES.md", text = "Why lots without a house number need a check",
       about = "Lot 3 Ridge Road can be two properties: the same lot number recurs on other plans along a road."),
  list(path = "reports/SUBURB_AND_STREET_TYPE_FIXES.md", text = "When a suburb or street type is fixed straight away",
       about = "Which one-slip fixes are taken without a check, with real Queensland examples."),
  list(path = "reports/SCORING_OVERHAUL.md", text = "How the confidence scoring works",
       about = "The design of the confidence ladder, and how it was checked."),
  list(path = "Adding PLI.md", text = "Adding Queensland's property index (PLI)",
       about = "What loading the PLI adds, links and leaves out.")
)

# kind -> value -> label, tone (badge colour), short (one line, the tooltip)
# and long (paragraphs for the Help page).
.APP_GLOSSARY <- list(
  action = list(
    accept = list(label = "Accept", tone = "good",
      short = "Safe to use as it is: confidence 95 or more, and no other address came close.",
      long = c("gnafr found this address without changing or guessing anything important, and no other address scored within 3 points. Before accepting, it also checks the answer against what you wrote: every number you wrote is in the address, nothing you supplied was changed, and the address is not recorded twice in different places.",
               "In checks against Queensland's own address list, accepted matches were almost always right. You can use these without looking at them.")),
    accept_with_changes = list(label = "Accept with changes", tone = "info",
      short = "Probably right, but something small was changed or assumed (confidence 90 to 94). Worth a quick look when a wrong address would matter.",
      long = c("The match is very likely the address you meant, but gnafr had to change or assume something small to get there. Typical reasons are a different street type (Road for Street), a house number inside a range (12 for 10-14), 12 for 12A, a fixed suburb or postcode, or a lot with no house number.",
               "A match that would otherwise be accepted lands here when one of the checks before accepting fails; the action_reason column says which. The match codes say exactly what was changed. Check these when being wrong would matter.")),
    review = list(label = "Review", tone = "warn",
      short = "Needs a person to check it: confidence under 90, or another address scored the same or nearly the same.",
      long = c("Common reasons: you gave a unit but only the building was found; the house number is not in G-NAF so only the street was found; the suburb and postcode both disagree; or two addresses fit equally well.",
               "Look at the other candidates and the map before using it. Under 70 is little better than a guess.")),
    unmatched = list(label = "No match", tone = "bad",
      short = "No address was returned. The match status says why.",
      long = c("Nothing scored at least the minimum score, or the text could not be read as an address. See the match status for the reason. Lowering the minimum score in Settings shows weaker candidates."))
  ),
  status = list(
    matched = list(label = "Clear winner", tone = "good",
      short = "The best candidate is clearly ahead: no other address scored within 3 points.",
      long = c("The best candidate is at least 3 confidence points ahead of the next one, or it was found by an exact route (its ID, its exact label, or a safe one-slip fix).")),
    tied = list(label = "Tied", tone = "violet",
      short = "Another address scored exactly the same, so the text alone cannot tell them apart.",
      long = c("Two or more addresses have the same confidence and the same match level. Common causes: a lot number that appears on two plans along one road, the same address held by two sources, or an address written without enough detail (no unit, no street type).",
               "A tie always needs a check. Look at the other candidates: the order between tied addresses carries no meaning.")),
    ambiguous = list(label = "Close call", tone = "violet",
      short = "Another address scored within 3 points of the best one.",
      long = c("The runner-up is close behind, so choosing between them is not safe without a look. Compare the candidates' match codes to see what separates them."))
  ),
  match_status = list(
    matched = list(label = "Matched", tone = "good",
      short = "A candidate was found and returned.", long = c("At least one candidate scored the minimum score or more.")),
    below_min_score = list(label = "Below minimum score", tone = "warn",
      short = "Candidates were found, but every one scored under the minimum score.",
      long = c("Lower the minimum score in Settings to see them. They are usually weak: a different street, or the right street in another suburb.")),
    no_candidate = list(label = "No candidate", tone = "bad",
      short = "Nothing in the database looked like this address.",
      long = c("The address was read, but no address on a street like it was found in or near the suburb or postcode given.",
               "The address may be new (G-NAF lags new estates by months), in a state that is not loaded, or misspelt beyond recognition. Loading Queensland's PLI adds many addresses G-NAF is missing.")),
    insufficient_parse = list(label = "Couldn't read address", tone = "bad",
      short = "The text could not be read as an address: it needs a street name and a suburb, postcode or state.",
      long = c("gnafr needs at least a street name and one of suburb, postcode or state to search. Check that the text is an address and that the street and the suburb are both there.")),
    pid_not_found = list(label = "Address ID not found", tone = "bad",
      short = "The address ID you gave is not in this database.",
      long = c("If you gave address text too, it was matched in the normal way instead, and this only shows when that found nothing either. Check the ID, and that the right states are loaded."))
  ),
  match_basis = list(
    address_detail_pid = list(label = "By address ID", tone = "good",
      short = "Fetched directly by the G-NAF address ID you gave. No reading or scoring.",
      long = c("You supplied an address_detail_pid and it exists, so that address was returned as it is: no reading, no scoring and no guessing. Always exact.")),
    exact_components = list(label = "Exact", tone = "good",
      short = "Every part matched one address exactly.",
      long = c("The address as written, after routine tidying such as ST to STREET, names exactly one address. This is the quickest and surest kind of match.")),
    deterministic = list(label = "One slip fixed", tone = "good",
      short = "Matched straight away after fixing one small slip: a wrong or missing postcode, suburb or street type.",
      long = c("The address had exactly one slip, and fixing it named exactly one address.",
               "A suburb or street type is only fixed this way when the fix is safe: when the street you wrote exists in the suburb you wrote, close to the answer. Otherwise the address is scored instead, so a new house G-NAF does not have yet is not turned into the neighbour's address."),
      read = 2L),
    postcode_only = list(label = "Postcode differs", tone = "info",
      short = "Everything matched except the postcode, and only one address fits.",
      long = c("An otherwise exact address in a different postcode, and the only one like it. Common when a postcode is mistyped or a suburb spans two postcodes.")),
    weighted = list(label = "Scored", tone = "muted",
      short = "Found by searching and comparing each candidate part by part.",
      long = c("No shortcut applied, so candidates were found by searching and each one was compared part by part. The confidence, the match level and the match codes describe how well it fits."))
  ),
  match_level = list(
    SUBADDRESS = list(label = "Unit or level", tone = "good",
      short = "Matched right down to the unit or level you gave.",
      long = c("The street number, street and suburb match, and so does the unit or level. Confidence starts at 100.")),
    ADDRESS = list(label = "Street address", tone = "good",
      short = "Matched the full street address: number, street and suburb.",
      long = c("The house number, street and suburb all match. Confidence starts at 100.")),
    RANGE = list(label = "In a number range", tone = "info",
      short = "Your house number falls inside a numbered range, like 12 in 10-14.",
      long = c("The address found is a range, as shops, farms and blocks often are, and your number falls inside it. It is likely the right property, but not certain. Confidence starts at 94, so a range match is never accepted without a look.")),
    PRIMARY = list(label = "Building only", tone = "warn",
      short = "You gave a unit, but only the building's address was found.",
      long = c("For example, 3/77 Broadwater Road matched 77 Broadwater Road because G-NAF has no unit 3 there. The location is right for the building, but the unit itself is not confirmed. Confidence starts at 88.")),
    UNIT_MISMATCH = list(label = "Different unit", tone = "warn",
      short = "The building matched, but its unit or level is different from the one you gave.",
      long = c("The street address matches, but the unit or level number disagrees. It may be a typing slip or a different home in the same building. Confidence starts at 84.")),
    STREET = list(label = "Street only", tone = "bad",
      short = "Only the street was found, not the house number. The point is somewhere on the street.",
      long = c("The street and suburb match, but the house number is not there, or conflicts. The point is on the street, not at the property. Confidence starts at 70: treat it as approximate.",
               "New houses are often missing from G-NAF for a few months, so this is common in new estates.")),
    LOCALITY = list(label = "Suburb only", tone = "bad",
      short = "Only the suburb or town matched. The point is the suburb, not the property.",
      long = c("The street name did not match anything in the suburb. Confidence starts at 40."))
  ),
  completeness = list(
    complete_address = list(label = "Complete", tone = "good",
      short = "Street, suburb and a house number (or matching lot) agree on both sides.", long = character()),
    number_range = list(label = "Number in range", tone = "info",
      short = "The number fits within a range address rather than matching a single number.", long = character()),
    incomplete_subaddress = list(label = "Unit not confirmed", tone = "warn",
      short = "A unit or level was given on one side only.", long = character()),
    incomplete_address = list(label = "Incomplete", tone = "warn",
      short = "Something needed to pin the address down is missing, such as the street type or the number.", long = character()),
    street_only = list(label = "Street only", tone = "bad",
      short = "Only the street is confirmed.", long = character()),
    approximate_address = list(label = "Approximate", tone = "warn",
      short = "The street or suburb text is close but not the same, or the postcode was corrected.", long = character()),
    conflicting_address = list(label = "Conflict", tone = "bad",
      short = "A part conflicts outright, such as a different house or unit number.", long = character()),
    unmatched = list(label = "Unmatched", tone = "muted", short = "No candidate.", long = character())
  ),
  review_reason = list(
    identifier_conflict = list(label = "A number conflicts", tone = "bad",
      short = "A house, unit, level or lot number disagrees between the input and the address.", long = character()),
    approximate_text_or_postcode = list(label = "Approximate text", tone = "warn",
      short = "The street or suburb is spelt differently, or the postcode was corrected.", long = character()),
    missing_address_evidence = list(label = "Missing detail", tone = "warn",
      short = "The input or the address lacks a part needed to confirm the match, such as the number.", long = character()),
    incomplete_subaddress = list(label = "Unit not confirmed", tone = "warn",
      short = "A unit or level appears on one side only.", long = character()),
    compatible_number_range = list(label = "Number range", tone = "info",
      short = "The numbers are compatible as a range, not an exact number.", long = character()),
    multiple_returned_candidates = list(label = "Other candidates", tone = "muted",
      short = "More than one candidate was returned for this input. Compare them.", long = character()),
    candidate_search_unverified = list(label = "Search not exhaustive", tone = "muted",
      short = "Always shown: the search keeps only the best few candidates, so it cannot prove no other address exists.", long = character())
  ),
  geocode_type = list(
    PC = list(label = "Property centroid", tone = "muted", short = "The middle of the property's land parcel.", long = character()),
    BC = list(label = "Building centroid", tone = "muted", short = "The middle of the building.", long = character()),
    UC = list(label = "Unit centroid", tone = "muted", short = "The middle of the unit.", long = character()),
    PAP = list(label = "Property access point", tone = "muted", short = "Where the property meets the road.", long = character()),
    PAPS = list(label = "Access point setback", tone = "muted", short = "A little inside the property from its access point.", long = character()),
    BAP = list(label = "Building access point", tone = "muted", short = "The building's entrance.", long = character()),
    LB = list(label = "Letterbox", tone = "muted", short = "The letterbox.", long = character()),
    DF = list(label = "Driveway frontage", tone = "muted", short = "Where the driveway meets the road.", long = character()),
    FC = list(label = "Frontage centre", tone = "muted", short = "The middle of the property's road frontage.", long = character()),
    EA = list(label = "Emergency access", tone = "muted", short = "The access point for emergency services.", long = character()),
    TGP = list(label = "Temporary point", tone = "muted", short = "A temporary point, usually for a new address.", long = character())
  ),
  link_kind = list(
    lookup = list(label = "This address", tone = "good", short = "The point of the address itself.", long = character()),
    exact = list(label = "Same address, other source", tone = "info",
      short = "Another source (such as the PLI) holds this address with the same label.", long = character()),
    relaxed = list(label = "Same address, written differently", tone = "info",
      short = "Another source holds this address, written slightly differently (for example ST for STREET).", long = character())
  )
)

# What each code letter means.
.APP_CODE_MEANING <- c(
  Y = "matches exactly",
  E = "is the same, written differently (ST for STREET, a lot for its house)",
  `1` = "is one typing slip away",
  F = "is similar but not the same",
  R = "falls inside the address's number range",
  P = "only partly overlaps the address's range",
  O = "was left out of your input, but the address has one",
  U = "is in your input, but the address has none",
  T = "has a different type (UNIT and FLAT, LEVEL and FLOOR)",
  N = "conflicts: the two are different",
  M = "is missing from your input",
  `-` = "is not in either, which is fine",
  L = "was read as a level"
)
.APP_CODE_TONE <- c(Y = "good", E = "good", `1` = "info", F = "warn", R = "info", P = "warn",
                    O = "muted", U = "warn", T = "info", N = "bad", M = "warn", `-` = "muted", L = "warn")
.APP_CODE_FIELD_NAME <- c(NR = "Street number", NS = "Number suffix (the A in 12A)", UN = "Unit or flat",
  LV = "Level or floor", SN = "Street name", ST = "Street type (Road, Street, ...)",
  SS = "Street suffix (North, East, ...)", LN = "Suburb or town", SA = "State", PC = "Postcode",
  BN = "Building name")

# Every column gnaf_match() and the app can return, in plain words.
.APP_COLUMNS <- c(
  input_id = "Which input row this is, counting from 1. Several candidates for one input share it.",
  input_raw = "Your address exactly as given.",
  input_standardised = "Your address after tidying: upper case, standard spellings (ST to STREET, U to UNIT), and parts in a standard order. When the exact-label shortcut answered, this is the matched label.",
  address_label = "The address that was matched, as G-NAF (or another source) writes it.",
  match_rank = "1 for the best candidate, 2 for the next, and so on.",
  matched = "TRUE when a candidate was returned.",
  match_status = "Whether a candidate was found, and if not, why: matched, below_min_score, no_candidate, insufficient_parse or pid_not_found.",
  match_basis = "How the match was found: by address ID, an exact label, one slip fixed, a postcode difference, or by scoring.",
  confidence = "0 to 100: how sure the match is. It starts at the match level's ceiling and loses points for everything that had to be changed or assumed. 95+ accept, 90-94 accept with changes, under 90 review, under 70 a guess.",
  match_level = "How far down the address the match reaches: unit, street address, number range, building only, different unit, street only or suburb only.",
  status = "Whether the best candidate is clearly ahead (matched), tied with another, or only just ahead (ambiguous).",
  action = "What to do with the match: accept, accept with changes (a quick look), or review (a person should check).",
  action_reason = "Why a match that would otherwise be accepted was held back, in plain words: a number you wrote that is not in the address, a postcode or suburb that was changed, a street type that was never written, or the same address recorded again somewhere else. Empty when nothing was held back.",
  match_codes = "One code for each part of the address, such as NR:Y;SN:1;LN:N. The letters say whether each part matched exactly, was close, was left out or conflicts.",
  total_score = "The older weighted score (0 to 100), the sum of the six score_ columns. Used to find candidates, and to rank them under legacy scoring.",
  score_postcode = "Weighted points for the postcode (out of 12 by default).",
  score_suburb = "Weighted points for the suburb (out of 12 by default).",
  score_street_name = "Weighted points for the street name (out of 16 by default).",
  score_street_type = "Weighted points for the street type and direction (out of 10 by default).",
  score_number = "Weighted points for the house number (out of 30 by default), scaled by how well the street agrees.",
  score_flat = "Weighted points for the unit and level (out of 20 by default).",
  in_postcode = "The postcode read from your input.", in_state = "The state read from your input.",
  in_locality = "The suburb or town read from your input.", in_street_name = "The street name read from your input.",
  in_street_type = "The street type read from your input, such as ROAD.",
  in_street_suffix = "The street direction read from your input, such as NORTH.",
  in_number_first = "The house number read from your input (the first one of a range).",
  in_number_last = "The last number of a range in your input, such as 14 in 10-14.",
  in_number_suffix = "The letter after the house number in your input, such as A in 12A.",
  in_flat_type = "The unit type read from your input, such as UNIT or SHOP.",
  in_flat_number = "The unit number read from your input.", in_level_type = "The level type read from your input, such as LEVEL.",
  in_level_number = "The level number read from your input.", in_lot_number = "The lot number read from your input.",
  in_building_name = "A building or property name read from your input.",
  address_detail_pid = "G-NAF's permanent ID for the address. IDs from other sources start with their prefix, such as PLI.",
  address_site_name = "The name of the site, if G-NAF has one.", building_name = "The building name, if any.",
  flat_type = "The unit type of the matched address.", flat_number = "The unit number of the matched address.",
  level_type = "The level type of the matched address.", level_number = "The level number of the matched address.",
  number_first = "The house number of the matched address.", number_last = "The end of the matched address's number range.",
  lot_number = "The lot number of the matched address.", street_name = "The street name of the matched address.",
  street_type = "The street type of the matched address.", street_suffix = "The street direction of the matched address.",
  locality_name = "The suburb or town of the matched address.", state = "The state of the matched address.",
  postcode = "The postcode of the matched address.",
  longitude = "East-west position of the matched address (GDA2020 degrees).",
  latitude = "North-south position of the matched address (GDA2020 degrees).",
  source = "Where the matched address comes from: gnaf, a loaded source such as pli, or custom.",
  alias_type = "Empty for a real address. Otherwise the kind of alternative name it is, such as a locality synonym.",
  alias_principal = "PRINCIPAL for a real address, ALIAS for an alternative name of one.",
  principal_pid = "For an alias, the ID of the real address it stands for.",
  primary_secondary = "P for a building (primary) that has units, S for a unit (secondary).",
  primary_pid = "For a unit, the ID of its building.",
  geocode_type = "What the point marks, such as PC (property centroid) or BC (building centroid).",
  date_created = "When G-NAF first recorded the address.",
  legal_parcel_id = "The lot and plan of the land, such as 3/RP617007. Compare it with your own records for lot-only addresses.",
  mb_code = "The ABS mesh block the address sits in.",
  code_street_name = "How the street name compared (exact, fuzzy1, fuzzy, conflict ...).",
  code_locality = "How the suburb compared.", code_postcode = "How the postcode compared.",
  code_state = "How the state compared.", code_street_type = "How the street type compared.",
  code_street_suffix = "How the street direction compared.", code_number = "How the house number compared.",
  code_number_suffix = "How the number suffix compared.", code_unit = "How the unit compared.",
  code_level = "How the level compared.", code_building = "How the building name compared.",
  n_sources = "How many sources hold this address: G-NAF plus each loaded source that agrees.",
  source_distance_m = "How far apart, in metres, the different sources' points for this address are at most. Empty when only one source has it.",
  jarowinkler_score = "Whole-text similarity (Jaro-Winkler, 0 to 100) between your input and the matched label. Only a diagnostic: it does not affect the match.",
  jaccard_score = "Whole-text similarity (shared letter pairs, 0 to 100) between your input and the matched label. Only a diagnostic.",
  levenshtein_score = "Whole-text similarity (edit distance, 0 to 100) between your input and the matched label. Only a diagnostic.",
  text_similarity = "The average of the Jaro-Winkler and Jaccard scores. A quick way to spot matches that read very differently from the input.",
  matched_address_label = "With a linked return switched on, the address that was originally matched, before it was swapped for its principal or primary.",
  principal_address_label = "For an alias match, the real address it stands for (with Resolve principal on)."
)

.app_anchor <- function(kind, value) {
  paste0("gl-", kind, "-", gsub("[^A-Za-z0-9]+", "_", tolower(as.character(value))))
}

.app_term <- function(kind, value) {
  if (is.null(value) || length(value) != 1L || is.na(value)) return(NULL)
  .APP_GLOSSARY[[kind]][[as.character(value)]]
}

# A badge for one value of one kind, with its tooltip and a link to its Help
# entry. Unknown values get a plain grey badge.
.app_term_badge <- function(kind, value, size = NULL, prefix = NULL) {
  if (is.null(value) || length(value) != 1L || is.na(value) || !nzchar(value)) return(NULL)
  term <- .app_term(kind, value)
  if (is.null(term)) return(.app_badge(value, "muted"))
  .app_badge(paste0(prefix, term$label), term$tone,
             tip = paste(term$short, "Click for the full explanation."),
             href = paste0("#", .app_anchor(kind, value)),
             class = if (identical(size, "lg")) "g-badge-lg")
}

# Match codes ("NR:Y;SN:1;...") as chips, each explained on hover.
.app_code_chips <- function(codes, hide_absent = FALSE) {
  if (is.null(codes) || length(codes) != 1L || is.na(codes) || !nzchar(codes)) return(NULL)
  parts <- strsplit(strsplit(codes, ";", fixed = TRUE)[[1L]], ":", fixed = TRUE)
  chips <- lapply(parts, function(p) {
    if (length(p) < 2L) return(NULL)
    key <- p[[1L]]; letter <- p[[2L]]
    if (hide_absent && identical(letter, "-")) return(NULL)
    field <- .APP_CODE_FIELD_NAME[key] %|NA|% key
    meaning <- unname(.APP_CODE_MEANING[letter])
    tip <- sprintf("%s:%s. %s %s.", key, letter, field, if (is.na(meaning)) "has an unknown code" else meaning)
    .app_tip(shiny::tags$a(class = paste("g-chip", paste0("tone-", .APP_CODE_TONE[letter] %|NA|% "muted"),
                                         if (identical(letter, "-")) "dim"),
                           href = paste0("#", .app_anchor("code", letter)),
                           shiny::tags$span(class = "k", key), shiny::tags$span(class = "v", letter)), tip)
  })
  shiny::tags$span(class = "g-chips", chips)
}

`%|NA|%` <- function(a, b) if (length(a) == 0L || is.na(a)) b else unname(a)

# ---- How confidence was worked out ----------------------------------------
#
# Re-traces .ladder_confidence_sql() for one candidate from the columns
# gnaf_match() returns. Fixed deductions are exact. A street or suburb name
# that is close but not the same costs an amount graded by similarity, which
# the result does not carry, so it is reported as the difference left over.

.app_val <- function(row, col) {
  v <- row[[col]]
  if (is.null(v) || length(v) == 0L || is.na(v[[1L]]) || !nzchar(as.character(v[[1L]]))) NA_character_
  else as.character(v[[1L]])
}

.app_confidence_steps <- function(row) {
  L <- .LADDER
  level <- .app_val(row, "match_level")
  conf <- suppressWarnings(as.numeric(.app_val(row, "confidence")))
  if (is.na(level) || is.na(conf)) return(NULL)
  ceiling <- unname(L$ceiling[level])
  code <- function(f) .app_val(row, paste0("code_", f))
  pair <- function(i, g) {
    a <- .app_val(row, i); b <- .app_val(row, g)
    sprintf("you wrote %s, the address has %s", if (is.na(a)) "nothing" else a, if (is.na(b)) "nothing" else b)
  }
  steps <- list()
  graded <- character()
  add <- function(points, label, why) {
    points <- suppressWarnings(as.numeric(points))
    if (length(points) && !is.na(points) && points > 0)
      steps[[length(steps) + 1L]] <<- list(points = points, label = label, why = why)
  }
  sn <- code("street_name")
  if (identical(sn, "fuzzy1")) add(L$street_fuzzy1, "Street name has one typing slip", pair("in_street_name", "street_name"))
  if (sn %in% c("fuzzy", "equivalent")) graded <- c(graded, sprintf("street name (%s)", pair("in_street_name", "street_name")))
  ln <- code("locality")
  switch(ln %|NA|% "none",
    missing = add(L$locality_missing, "No suburb given", "the input has no suburb, so it could not be confirmed"),
    fuzzy1 = add(L$locality_fuzzy1, "Suburb has one typing slip", pair("in_locality", "locality_name")),
    conflict = add(L$locality_conflict, "Suburb is different", pair("in_locality", "locality_name")),
    fuzzy = { graded <- c(graded, sprintf("suburb (%s)", pair("in_locality", "locality_name"))) },
    NULL)
  pc <- code("postcode")
  if (identical(pc, "omitted")) add(L$postcode_omitted, "No postcode given", "the input has no postcode")
  if (identical(pc, "conflict"))
    add(if (identical(ln, "exact")) L$postcode_conflict else L$postcode_conflict_weak_locality,
        "Postcode is different", paste0(pair("in_postcode", "postcode"),
          if (!identical(ln, "exact")) ", and the suburb is not an exact match either, so it costs more"))
  st <- code("street_type")
  switch(st %|NA|% "none",
    omitted = add(L$type_omitted, "No street type given", pair("in_street_type", "street_type")),
    unused = add(L$type_unused, "Street type not in the address", pair("in_street_type", "street_type")),
    conflict = add(L$type_conflict, "Street type is different", pair("in_street_type", "street_type")), NULL)
  ss <- code("street_suffix")
  switch(ss %|NA|% "none",
    omitted = add(L$suffix_omitted, "No street direction given", pair("in_street_suffix", "street_suffix")),
    unused = add(L$suffix_unused, "Street direction not in the address", pair("in_street_suffix", "street_suffix")),
    conflict = add(L$suffix_conflict, "Street direction is different", pair("in_street_suffix", "street_suffix")), NULL)
  nr <- code("number")
  ns <- code("number_suffix")
  if (nr %in% c("exact", "range", "partial")) {
    if (identical(ns, "omitted")) add(L$number_suffix_omitted, "Number suffix left out",
      "the address is a lettered number such as 12A, and the input has no letter")
    if (identical(ns, "unused")) add(L$number_suffix_unused, "Number suffix not in the address",
      "the input has a letter such as 12A, and the address is plain 12")
  }
  if (identical(nr, "equivalent")) add(L$number_as_lot, "Number read as a lot",
    "the house number was taken to be the lot number of an address with no house number")
  if (is.na(.app_val(row, "number_first")) && !is.na(.app_val(row, "lot_number")))
    add(L$lot_only, "Lot with no house number",
        "the same lot number can recur on other plans along a road, so this is never accepted unseen")
  un <- code("unit")
  switch(un %|NA|% "none",
    type_differs = add(L$unit_type_differs, "Unit type is different", pair("in_flat_type", "flat_type")),
    omitted = add(L$unit_omitted, "Unit left out", "the address is a unit, and the input names no unit"),
    as_level = add(L$unit_as_level, "Unit read as a level", "the input's unit number matches the address's level"), NULL)
  lv <- code("level")
  unit_ok <- un %in% c("exact", "type_differs")
  switch(lv %|NA|% "none",
    type_differs = add(L$level_type_differs, "Level type is different", pair("in_level_type", "level_type")),
    omitted = add(L$level_omitted, "Level left out", "the address has a level, and the input names none"),
    conflict = if (unit_ok) add(L$level_conflict, "Level is different", pair("in_level_number", "level_number")),
    unused = if (unit_ok) add(L$level_unused, "Level not in the address", pair("in_level_number", "level_number")), NULL)
  bn <- code("building")
  switch(bn %|NA|% "none",
    conflict = add(L$building_conflict, "Building name is different", pair("in_building_name", "building_name")),
    fuzzy = add(L$building_fuzzy, "Building name is close", pair("in_building_name", "building_name")),
    unused = add(L$building_unused, "Building name not in the address", pair("in_building_name", "building_name")), NULL)
  alias <- .app_val(row, "alias_type")
  if (!is.na(alias) && alias != "street_only" && !startsWith(alias, "ADDRESS"))
    add(L$alias, "Matched through another name", sprintf("it needed an alternative name (%s) for the street or suburb", alias))

  fixed <- sum(vapply(steps, function(s) s$points, numeric(1)))
  caps <- list()
  if (!(ln %in% c("exact", "fuzzy1")) && !identical(pc, "exact"))
    caps[[length(caps) + 1L]] <- list(points = L$cap_weak_region, label = "Capped: suburb and postcode both doubtful",
      why = "neither the suburb nor the postcode is a sure match, so the match cannot be trusted further")
  if (identical(code("state"), "conflict"))
    caps[[length(caps) + 1L]] <- list(points = L$cap_state_conflict, label = "Capped: state is different",
      why = pair("in_state", "state"))
  cap <- if (length(caps)) min(vapply(caps, function(c) c$points, numeric(1))) else 100
  raw <- ceiling - fixed
  # A cap that sets the result hides any graded cost; otherwise the graded
  # cost is what is left between the fixed deductions and the result.
  hidden_by_cap <- cap < raw && conf == cap
  rest <- if (length(graded) && !hidden_by_cap) max(0, raw - conf) else 0
  if (rest > 0)
    steps[[length(steps) + 1L]] <- list(points = rest, label = "Name spelt differently",
      why = paste0("graded by how similar the names are: ", paste(graded, collapse = "; ")))
  capped <- cap < raw - rest
  list(level = level, ceiling = ceiling, steps = steps,
       caps = if (capped) Filter(function(c) c$points < raw - rest, caps) else list(),
       confidence = conf, matches = isTRUE(max(0, min(raw - rest, cap)) == conf))
}

.app_confidence_table <- function(row) {
  x <- .app_confidence_steps(row)
  if (is.null(x)) return(.app_hint("Confidence is only worked out under ladder scoring."))
  level <- .app_term("match_level", x$level)
  rows <- list(shiny::tags$tr(class = "start",
    shiny::tags$td(shiny::tags$div("Starting point: ", .app_term_badge("match_level", x$level)),
                   shiny::tags$div(class = "why", level$short)),
    shiny::tags$td(class = "pts", x$ceiling)))
  for (s in x$steps) rows[[length(rows) + 1L]] <- shiny::tags$tr(class = "minus",
    shiny::tags$td(shiny::tags$div(s$label), shiny::tags$div(class = "why", s$why)),
    shiny::tags$td(class = "pts", paste0("\u2212", format(s$points))))
  for (c in x$caps) rows[[length(rows) + 1L]] <- shiny::tags$tr(class = "cap",
    shiny::tags$td(shiny::tags$div(c$label), shiny::tags$div(class = "why", c$why)),
    shiny::tags$td(class = "pts", paste("at most", c$points)))
  if (!length(x$steps) && !length(x$caps)) rows[[length(rows) + 1L]] <- shiny::tags$tr(
    shiny::tags$td(class = "why", "Nothing had to be changed or assumed."), shiny::tags$td(class = "pts", "0"))
  rows[[length(rows) + 1L]] <- shiny::tags$tr(class = "total",
    shiny::tags$td("Confidence"), shiny::tags$td(class = "pts", x$confidence))
  shiny::tagList(shiny::tags$table(class = "g-steps", shiny::tags$tbody(rows)),
    if (!x$matches) .app_hint("Some of the difference comes from a part the workings above do not itemise."))
}

# ---- The parsed input against the match, part by part ----------------------

.APP_PARTS <- list(
  list(label = "Unit or flat", input = c("in_flat_type", "in_flat_number"), cand = c("flat_type", "flat_number"), code = "UN"),
  list(label = "Level", input = c("in_level_type", "in_level_number"), cand = c("level_type", "level_number"), code = "LV"),
  list(label = "Building", input = "in_building_name", cand = "building_name", code = "BN"),
  list(label = "Lot", input = "in_lot_number", cand = "lot_number", code = NULL),
  list(label = "House number", input = c("in_number_first", "in_number_last"), cand = c("number_first", "number_last"), code = "NR", sep = "-"),
  list(label = "Number suffix", input = "in_number_suffix", cand = NULL, code = "NS"),
  list(label = "Street name", input = "in_street_name", cand = "street_name", code = "SN"),
  list(label = "Street type", input = "in_street_type", cand = "street_type", code = "ST"),
  list(label = "Street direction", input = "in_street_suffix", cand = "street_suffix", code = "SS"),
  list(label = "Suburb or town", input = "in_locality", cand = "locality_name", code = "LN"),
  list(label = "State", input = "in_state", cand = "state", code = "SA"),
  list(label = "Postcode", input = "in_postcode", cand = "postcode", code = "PC")
)

.app_join_vals <- function(row, cols, sep = " ") {
  if (is.null(cols)) return(NA_character_)
  v <- vapply(cols, function(c) .app_val(row, c), character(1))
  v <- v[!is.na(v)]
  if (!length(v)) NA_character_ else paste(unique(v), collapse = sep)
}

# One row per part: what you wrote (as read), what the best match has, and
# the code. `row` is a candidate (or the parsed input alone).
.app_parts_table <- function(row, show_candidate = TRUE) {
  codes <- .app_val(row, "match_codes")
  code_of <- function(key) {
    if (is.na(codes) || is.null(key)) return(NA_character_)
    m <- regmatches(codes, regexpr(paste0(key, ":[^;]+"), codes))
    if (length(m)) sub(".*:", "", m) else NA_character_
  }
  rows <- lapply(.APP_PARTS, function(p) {
    a <- .app_join_vals(row, p$input, p$sep %||% " ")
    b <- if (show_candidate) .app_join_vals(row, p$cand, p$sep %||% " ") else NA_character_
    letter <- code_of(p$code)
    if (is.na(a) && is.na(b) && (is.na(letter) || letter == "-")) return(NULL)
    meaning <- if (!is.na(letter)) unname(.APP_CODE_MEANING[letter]) else NA
    differs <- !is.na(letter) && letter %in% c("N", "F", "1", "U", "O", "T", "M", "P")
    shiny::tags$tr(class = paste(c(if (differs) "diff", if (is.na(a)) "blank"), collapse = " "),
      shiny::tags$td(p$label),
      shiny::tags$td(class = "val", if (is.na(a)) "\u2014" else a),
      if (show_candidate) shiny::tags$td(class = "val cand", if (is.na(b)) "\u2014" else b),
      if (show_candidate) shiny::tags$td(
        if (!is.na(letter)) .app_tip(shiny::tags$a(class = paste0("g-chip tone-", .APP_CODE_TONE[letter] %|NA|% "muted"),
          href = paste0("#", .app_anchor("code", letter)),
          shiny::tags$span(class = "k", p$code), shiny::tags$span(class = "v", letter)),
          sprintf("%s %s.", p$label, if (is.na(meaning)) "has an unknown code" else meaning)),
        if (!is.na(meaning)) shiny::tags$span(class = "why", style = "margin-left:6px;", meaning)))
  })
  rows <- Filter(Negate(is.null), rows)
  if (!length(rows)) return(.app_hint("No address parts were read."))
  shiny::tags$table(class = "g-steps",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("Part"), shiny::tags$th("Read from your input"),
      if (show_candidate) shiny::tags$th("Best match has"), if (show_candidate) shiny::tags$th("Comparison"))),
    shiny::tags$tbody(rows))
}

# ---- Plain-language verdict ------------------------------------------------

.app_verdict_notes <- function(row, n_candidates = 1L) {
  notes <- list()
  add <- function(...) notes[[length(notes) + 1L]] <<- shiny::tags$p(...)
  basis <- .app_val(row, "match_basis")
  level <- .app_val(row, "match_level")
  action <- .app_val(row, "action")
  status <- .app_val(row, "status")
  if (!is.na(action)) add(shiny::tags$b(paste0(.app_term("action", action)$label, ": ")), .app_term("action", action)$short)
  reason <- .app_val(row, "action_reason")
  if (!is.na(reason)) add(shiny::tags$b("Held back: "), reason, " ",
                          .app_repo_link("reports/FAST_LOOKUP_SAFETY.md", "Why"), ".")
  if (!is.na(level)) add(shiny::tags$b("Level: "), .app_term("match_level", level)$short)
  if (!is.na(basis)) add(shiny::tags$b("Found by: "), .app_term("match_basis", basis)$short)
  if (!is.na(status) && status != "matched")
    add(shiny::tags$b(paste0(.app_term("status", status)$label, ": ")), .app_term("status", status)$short,
        " See the other candidates below.")
  if (is.na(.app_val(row, "number_first")) && !is.na(.app_val(row, "lot_number")))
    add(shiny::tags$b("A lot without a house number. "),
        "The same lot number often appears on more than one plan along a road. If you have the lot and plan, compare it with ",
        shiny::tags$code(.app_val(row, "legal_parcel_id") %|NA|% "legal_parcel_id"), ". ",
        .app_repo_link("reports/LOT_ONLY_ADDRESSES.md", "Why lots need a check"), ".")
  if (identical(basis, "deterministic")) {
    fixed <- c(LN = "suburb", ST = "street type", PC = "postcode")
    codes <- .app_val(row, "match_codes")
    which <- names(fixed)[vapply(names(fixed), function(k) grepl(paste0(k, ":[NO]"), codes %|NA|% ""), logical(1))]
    if (length(which)) add(shiny::tags$b("One slip fixed: "),
      sprintf("the %s was changed to find this address. ", paste(fixed[which], collapse = " and ")),
      .app_repo_link("reports/SUBURB_AND_STREET_TYPE_FIXES.md", "When fixes are taken straight away"), ".")
  }
  far <- suppressWarnings(as.numeric(.app_val(row, "source_distance_m")))
  if (!is.na(far) && far > 100)
    add(shiny::tags$b("Sources disagree on the point: "),
        sprintf("the %s sources holding this address put it up to %s m apart. The map shows each one.",
                .app_val(row, "n_sources") %|NA|% "", format(round(far), big.mark = ",")))
  geo <- .app_val(row, "geocode_type")
  if (!is.na(geo) && !is.null(.app_term("geocode_type", geo)))
    add(shiny::tags$b("The point marks: "), paste0(.app_term("geocode_type", geo)$label, " (",
        sub("\\.$", "", tolower(.app_term("geocode_type", geo)$short)), ")."))
  notes
}

# ---- The Help page ---------------------------------------------------------

.app_term_rows <- function(kind, extra = NULL) {
  terms <- .APP_GLOSSARY[[kind]]
  lapply(names(terms), function(value) {
    t <- terms[[value]]
    shiny::tags$div(class = "g-term", id = .app_anchor(kind, value),
      shiny::tags$div(class = "g-term-name", .app_badge(t$label, t$tone), shiny::tags$code(value),
                      if (!is.null(extra)) extra(value)),
      shiny::tags$div(class = "g-term-body", shiny::tags$p(class = "g-term-short", t$short),
                      lapply(t$long, shiny::tags$p),
                      if (identical(value, "deterministic"))
                        shiny::tags$p(.app_repo_link("reports/SUBURB_AND_STREET_TYPE_FIXES.md",
                                                     "Examples of safe and unsafe fixes"))))
  })
}

.app_deduction_table <- function() {
  L <- .LADDER
  rows <- list(
    c("Street name has one typing slip", L$street_fuzzy1),
    c("Street name spelt differently", sprintf("%g to %g, by similarity", L$street_fuzzy_min, L$street_fuzzy_max)),
    c("Suburb missing", L$locality_missing), c("Suburb has one typing slip", L$locality_fuzzy1),
    c("Suburb spelt differently", sprintf("%g to %g, by similarity", L$locality_fuzzy_min, L$locality_fuzzy_max)),
    c("Suburb different", L$locality_conflict), c("Postcode missing", L$postcode_omitted),
    c("Postcode different (suburb exact)", L$postcode_conflict),
    c("Postcode different (suburb not exact)", L$postcode_conflict_weak_locality),
    c("Street type missing, or not in the address", L$type_omitted), c("Street type different", L$type_conflict),
    c("Street direction missing", L$suffix_omitted), c("Street direction not in the address", L$suffix_unused),
    c("Street direction different", L$suffix_conflict),
    c("Number suffix missing or extra (12 for 12A)", L$number_suffix_omitted),
    c("House number read as a lot", L$number_as_lot), c("Lot with no house number", L$lot_only),
    c("Unit type different (UNIT and FLAT)", L$unit_type_differs), c("Unit left out", L$unit_omitted),
    c("Unit read as a level", L$unit_as_level), c("Level type different", L$level_type_differs),
    c("Level left out", L$level_omitted), c("Level not in the address", L$level_unused),
    c("Level different", L$level_conflict), c("Building name different", L$building_conflict),
    c("Building name close", L$building_fuzzy), c("Building name not in the address", L$building_unused),
    c("Matched through an alternative name", L$alias),
    c("Suburb and postcode both doubtful", sprintf("at most %g", L$cap_weak_region)),
    c("State different", sprintf("at most %g", L$cap_state_conflict))
  )
  shiny::tags$table(class = "g-steps",
    shiny::tags$thead(shiny::tags$tr(shiny::tags$th("What had to be changed or assumed"), shiny::tags$th("Points off"))),
    shiny::tags$tbody(lapply(rows, function(r) shiny::tags$tr(shiny::tags$td(r[[1L]]),
                                                             shiny::tags$td(class = "pts", r[[2L]])))))
}

.app_glossary_ui <- function() {
  L <- .LADDER
  section <- function(id, title, ...) shiny::tagList(shiny::tags$h3(id = id, title), ...)
  toc <- c("gl-reading" = "Reading a result", "gl-action" = "Action", "gl-confidence" = "Confidence",
           "gl-level" = "Match level", "gl-status" = "Status", "gl-codes" = "Match codes",
           "gl-basis" = "How it was found", "gl-why" = "Why there's no match",
           "gl-checks" = "Checks and warnings", "gl-points" = "Map points and sources",
           "gl-columns" = "Every column", "gl-reading-more" = "Further reading")
  shiny::div(class = "g-gloss",
    shiny::tags$nav(class = "g-gloss-toc",
      lapply(names(toc), function(id) shiny::tags$a(href = paste0("#", id), class = "g-toc", toc[[id]]))),
    shiny::div(
      section("gl-reading", "Reading a result",
        shiny::tags$p("Every match comes with four labels. Read them in this order:"),
        shiny::tags$ol(
          shiny::tags$li(shiny::tags$b("Action"), " says what to do: accept it, accept it after a quick look, or have a person review it."),
          shiny::tags$li(shiny::tags$b("Confidence"), " (0 to 100) says how sure the match is. The action comes from it."),
          shiny::tags$li(shiny::tags$b("Match level"), " says how far down the address the match reaches: the unit, the street address, or only the street."),
          shiny::tags$li(shiny::tags$b("Match codes"), " say, part by part, what matched and what did not.")),
        shiny::tags$p("Click any coloured label in the app to jump to its explanation here. Hover over it for a one-line summary.")),
      section("gl-action", "Action", .app_term_rows("action")),
      section("gl-confidence", "Confidence",
        shiny::tags$p("Confidence starts from the match level's ceiling (100 for a full address, 70 for a street only) and loses a fixed number of points for every part that had to be changed or assumed. Then two caps apply."),
        shiny::tags$p(sprintf("%g or more: accept. %g to %g: accept with changes. Under %g: review. Under 70: little better than a guess. A tie or a runner-up within %g points always means review.",
                              L$accept, L$accept_with_changes, L$accept - 1, L$accept_with_changes, L$ambiguous_gap)),
        shiny::tags$p("The Single search page shows the workings for any address. This is the full list of deductions:"),
        .app_deduction_table()),
      section("gl-level", "Match level",
        shiny::tags$p("How far down the address the match reaches, and the confidence each level starts at."),
        .app_term_rows("match_level", function(v) .app_badge(paste("starts at", L$ceiling[[v]]), "muted"))),
      section("gl-status", "Status", .app_term_rows("status")),
      section("gl-codes", "Match codes",
        shiny::tags$p("One code for each part of the address, in the form ", shiny::tags$code("NR:Y;SN:1;LN:N"),
                      ". The two letters before the colon name the part, the letter after it says how it compared. ",
                      "The same codes are spelled out in the ", shiny::tags$code("code_"), " columns."),
        shiny::tags$h4(style = "font-size:1rem;margin-top:14px;", "The parts"),
        lapply(names(.APP_CODE_FIELD_NAME), function(k) shiny::tags$div(class = "g-term", id = .app_anchor("field", k),
          shiny::tags$div(class = "g-term-name", shiny::tags$code(k)),
          shiny::tags$div(class = "g-term-body", .APP_CODE_FIELD_NAME[[k]]))),
        shiny::tags$h4(style = "font-size:1rem;margin-top:14px;", "The letters"),
        lapply(names(.APP_CODE_MEANING), function(k) shiny::tags$div(class = "g-term", id = .app_anchor("code", k),
          shiny::tags$div(class = "g-term-name", shiny::tags$span(class = paste0("g-chip tone-", .APP_CODE_TONE[[k]]),
            shiny::tags$span(class = "k", "XX"), shiny::tags$span(class = "v", k)),
            shiny::tags$code(names(.LADDER_CODE_LETTERS)[match(k, .LADDER_CODE_LETTERS)] %|NA|% "")),
          shiny::tags$div(class = "g-term-body", paste0("The part ", .APP_CODE_MEANING[[k]], "."))))),
      section("gl-basis", "How it was found", .app_term_rows("match_basis")),
      section("gl-why", "Why there's no match (match status)", .app_term_rows("match_status")),
      section("gl-checks", "Checks and warnings",
        shiny::tags$p("The Single search page also lists these checks from ", shiny::tags$code("gnaf_match_diagnostics()"),
                      ". They describe the evidence; they never accept a match for you."),
        shiny::tags$h4(style = "font-size:1rem;", "Completeness"), .app_term_rows("completeness"),
        shiny::tags$h4(style = "font-size:1rem;", "Reasons to look"), .app_term_rows("review_reason")),
      section("gl-points", "Map points and sources",
        shiny::tags$p("A point says where the address is. What it marks depends on its geocode type. When another source such as the PLI holds the same address, its point is shown too: the further apart the points, the less sure the location."),
        .app_term_rows("geocode_type"), .app_term_rows("link_kind")),
      section("gl-columns", "Every column",
        shiny::tags$p("What each column of the results means. The same text appears when you hover over a column heading."),
        lapply(names(.APP_COLUMNS), function(k) shiny::tags$div(class = "g-term", id = .app_anchor("col", k),
          shiny::tags$div(class = "g-term-name", shiny::tags$code(k)),
          shiny::tags$div(class = "g-term-body", .APP_COLUMNS[[k]])))),
      section("gl-reading-more", "Further reading",
        shiny::tags$ul(
          shiny::tags$li(shiny::tags$a(href = .APP_DOCS, target = "_blank", rel = "noopener", "The gnafr documentation"),
                         ": installing, building a database, and every function."),
          lapply(.APP_READING, function(r) shiny::tags$li(.app_repo_link(r$path, r$text), ": ", r$about))))
    ))
}

# Vectorised: NA (and NULL) become `b`.
.app_na <- function(x, b) {
  if (is.null(x)) return(b)
  x[is.na(x)] <- b
  x
}

# The meanings the browser needs to draw badges, bars and match-code chips
# itself (see gnafrCells in gnafr-app.js), as JSON sent once with the page.
.app_client_terms <- function() {
  kinds <- c("action", "status", "match_level", "match_basis", "match_status")
  terms <- lapply(.APP_GLOSSARY[kinds], function(k) lapply(k, function(t) list(label = t$label, tone = t$tone, short = t$short)))
  json <- jsonlite::toJSON(list(terms = terms, codeMeaning = as.list(.APP_CODE_MEANING), codeTone = as.list(.APP_CODE_TONE),
                                codeField = as.list(.APP_CODE_FIELD_NAME),
                                ladder = list(accept = .LADDER$accept, change = .LADDER$accept_with_changes)),
                           auto_unbox = TRUE)
  # Keep "</" out of the inline script.
  gsub("</", "<\\/", json, fixed = TRUE)
}
