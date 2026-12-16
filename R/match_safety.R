# Checks before a match is accepted unseen.
#
# The ladder's "accept" means a person need not look. The fast lookups (the
# exact-label index and the one-slip keys) earn it by construction, and a
# confidence of 95 earns it by score, but both judge the parsed input. When the
# parser drops or respells something, the match can be confidently wrong and
# nothing downstream sees it. These checks compare the answer with the text as
# it was written, independently of the parser and of the lookup tables, and
# hold a match back to accept_with_changes when:
#
#   * a number written in the input is not part of the answer ("UNIT H47A 356
#     BLUNDER ROAD" when the parser missed the unit, "LOT 1 NO 6 BRANCH ROAD"
#     answered as 6 BRANCH ROAD), or the answer has a house, unit or level
#     number the input does not show;
#   * a postcode, suburb, street type, street direction or state the input
#     supplied was changed, or a suburb or street name was matched loosely
#     (in the Queensland PLI check, an accepted changed postcode was wrong 34
#     times in 43);
#   * a unit or level number was changed, or a unit was read as a level
#     ("UNIT 9 71-89 ADELAIDE STREET" answered as LEVEL 9 when the building
#     has no unit 9);
#   * a building name was written and the answer is another building;
#   * a lot was read as a street or unit number ("LT 48 MAY STREET"
#     answered as 48 MAY STREET, which is lot 17);
#   * the street type was never written: the parser respelled another word as
#     one ("72 FIG TREE" read as 72 FIG STREET, 5 km away).
#
# They only ever make the action more cautious, and say why in action_reason.

# Digit groups in each string, without leading zeros ("QLD4054" gives 4054,
# "H47A" gives 47). Returns a long table of (row, n).
.safety_numbers <- function(x, row = seq_along(x)) {
  x[is.na(x)] <- ""
  m <- stringi::stri_extract_all_regex(x, "[0-9]+", omit_no_match = TRUE)
  n <- unlist(m, use.names = FALSE)
  data.table(row = rep(row, lengths(m)), n = sub("^0+(?=[0-9])", "", n, perl = TRUE))
}

# The words that spell street type `type`: the type itself and every written
# form the parser's dictionary maps to it.
.safety_type_words <- function(types) {
  st <- .get_street_type_map()
  u <- unique(stats::na.omit(types))
  data.table(type = c(u, unname(st[st %in% u])), word = c(u, names(st)[st %in% u]))
}

# Ways a lot is written, typos included, before its number.
.SAFETY_LOT_WORDS <- c("LOT", "LT", "LTO", "OLT", "L0T", "LOTT", "LOOT", "LLOT")

.safety_list <- function(x, n = 3L) {
  x <- unique(x)
  more <- length(x) > n
  paste0(paste(utils::head(x, n), collapse = ", "), if (more) ", ..." else "")
}

# One reason per row of `m` (NA when none). `m` holds the parsed in_* columns,
# the candidate's columns and the ladder's code_* columns.
.accept_safety_reasons <- function(m) {
  n <- nrow(m)
  out <- vector("list", n)
  note <- function(rows, text) for (k in seq_along(rows))
    out[[rows[k]]] <<- c(out[[rows[k]]], text[k])
  col <- function(x) if (x %in% names(m)) m[[x]] else rep(NA, n)
  v <- function(x) {
    y <- toupper(trimws(as.character(col(x))))
    y[!is.na(y) & !nzchar(y)] <- NA_character_
    y
  }

  # Numbers. The answer explains a written number when it is one of its own
  # numbers, its postcode, a number in its label (a numbered street or
  # building name), or the postcode the input gave (a changed postcode is
  # reported below). Its house, unit and level numbers, and its lot when it
  # has no house number, must all be written.
  raw <- .repair_address_encoding(as.character(col("input_raw")))
  written <- .safety_numbers(raw)
  parcels <- .written_parcel_evidence(raw)
  verified_parcels <- integer()
  if (nrow(parcels)) {
    parcels <- .compare_written_parcels(parcels, v("legal_parcel_id"), v("lot_number"))
    verified_parcels <- unique(parcels[verified == TRUE, row])
    bad <- parcels[!is.na(reason)]
    if (nrow(bad)) note(bad$row, bad$reason)
  }
  first <- col("number_first")
  required <- rbindlist(list(
    .safety_numbers(as.character(first)),
    .safety_numbers(as.character(col("number_last"))),
    .safety_numbers(v("flat_number")),
    .safety_numbers(v("level_number")),
    .safety_numbers(fifelse(is.na(first), v("lot_number"), NA_character_))))
  allowed <- unique(rbindlist(list(
    required,
    .safety_numbers(v("lot_number")),
    .safety_numbers(as.character(col("postcode"))),
    .safety_numbers(as.character(col("in_postcode"))),
    .safety_numbers(v("address_label")),
    .safety_numbers(v("legal_parcel_id")[verified_parcels], row = verified_parcels))))
  has_text <- !is.na(raw) & nzchar(trimws(raw))
  units <- .written_unit_evidence(raw)
  units <- units[!is.na(id) & has_text[row]]
  if (nrow(units)) {
    units[, candidate := .score_identifier_value(v("flat_number")[row])]
    units[, id := .score_identifier_value(id)]
    bad_units <- units[id != candidate]
    if (nrow(bad_units)) {
      u <- bad_units[, .(text = .safety_list(id)), by = row]
      note(u$row, sprintf("The unit identifier you wrote, %s, is not the unit identifier of this address.", u$text))
    }
  }
  extra <- unique(written[!allowed, on = c("row", "n")])
  extra <- extra[has_text[row]]
  if (nrow(extra)) {
    e <- extra[, .(text = .safety_list(n)), by = row]
    note(e$row, sprintf("You wrote %s, which %s not part of this address.", e$text,
                        ifelse(grepl(",", e$text), "are", "is")))
  }
  absent <- unique(required[!written, on = c("row", "n")])
  absent <- absent[has_text[row]]
  if (nrow(absent)) {
    a <- absent[, .(text = .safety_list(n)), by = row]
    note(a$row, sprintf("This address has %s, which you did not write.", a$text))
  }

  # Values the input supplied that the answer changed or only loosely matches.
  code <- function(x) as.character(col(x))
  changed <- function(code_col, values, in_col, out_col, what) {
    rows <- which(code(code_col) %in% values & !is.na(v(in_col)) & !is.na(v(out_col)))
    if (length(rows)) note(rows, sprintf("The %s you wrote, %s, was changed to %s.",
                                         what, v(in_col)[rows], v(out_col)[rows]))
  }
  changed("code_postcode", "conflict", "in_postcode", "postcode", "postcode")
  changed("code_locality", "conflict", "in_locality", "locality_name", "suburb")
  changed("code_street_type", "conflict", "in_street_type", "street_type", "street type")
  changed("code_street_suffix", "conflict", "in_street_suffix", "street_suffix", "street direction")
  changed("code_state", "conflict", "in_state", "state", "state")
  loose <- function(code_col, in_col, out_col, what) {
    rows <- which(code(code_col) %in% "fuzzy" & !is.na(v(in_col)) & !is.na(v(out_col)))
    if (length(rows)) note(rows, sprintf("The %s you wrote, %s, only loosely matches %s.",
                                         what, v(in_col)[rows], v(out_col)[rows]))
  }
  loose("code_locality", "in_locality", "locality_name", "suburb")
  loose("code_street_name", "in_street_name", "street_name", "street name")
  changed("code_unit", "conflict", "in_flat_number", "flat_number", "unit")
  changed("code_level", "conflict", "in_level_number", "level_number", "level")
  # "STUART CT LOT 8 8 NICOL WAY" answered by MARSHALL COURT 8 NICOL WAY.
  changed("code_building", "conflict", "in_building_name", "building_name", "building name")
  # A unit read as a level: UNIT 9 answered by LEVEL 9 when the building has
  # no unit 9.
  as_level <- which(code("code_unit") %in% "as_level")
  if (length(as_level)) note(as_level, sprintf(
    "You wrote unit %s; this address is level %s, not a unit.",
    v("in_flat_number")[as_level], v("level_number")[as_level]))

  # A lot read as a street or unit number: "LT 48 MAY STREET" (or OLT, LTO)
  # answered as 48 MAY STREET, which is lot 17.
  lots <- stringi::stri_match_all_regex(toupper(raw), paste0(
    "(?<![A-Z0-9])(", paste(.SAFETY_LOT_WORDS, collapse = "|"),
    ")\\s*(?:NO\\.?\\s*|#\\s*)?0*([0-9]+)(?![0-9])"), omit_no_match = TRUE)
  lots <- data.table(row = rep(seq_len(n), vapply(lots, nrow, 1L)),
                     word = unlist(lapply(lots, function(x) x[, 2L]), use.names = FALSE),
                     n = unlist(lapply(lots, function(x) x[, 3L]), use.names = FALSE))
  if (nrow(lots)) {
    used <- rbindlist(list(.safety_numbers(as.character(first)),
                           .safety_numbers(as.character(col("number_last"))),
                           .safety_numbers(v("flat_number"))))
    lot_of <- .safety_numbers(v("lot_number"))
    bad <- unique(lots[used, on = c("row", "n"), nomatch = 0L][!lot_of, on = c("row", "n")],
                  by = c("row", "n"))
    bad <- bad[has_text[row]]
    if (nrow(bad)) note(bad$row, sprintf(
      "You wrote %s %s, which looks like a lot number; in this address %s is not the lot.",
      bad$word, bad$n, bad$n))
  }

  # A street type the parser reports but nobody typed.
  in_type <- v("in_street_type")
  check <- which(code("code_street_type") %in% "exact" & !is.na(in_type) & has_text)
  if (length(check)) {
    words <- stringi::stri_extract_all_regex(toupper(raw[check]), "[A-Z]+", omit_no_match = TRUE)
    typed <- data.table(row = rep(check, lengths(words)), word = unlist(words, use.names = FALSE))
    typed[, type := in_type[row]]
    spelled <- .safety_type_words(in_type[check])
    ok <- unique(typed[spelled, on = c("type", "word"), nomatch = 0L]$row)
    miss <- setdiff(check, ok)
    if (length(miss)) note(miss, sprintf(
      "The street type %s is not written in your address; it was read from another word.",
      in_type[miss]))
  }

  vapply(out, function(x) if (length(x)) paste(x, collapse = " ") else NA_character_,
         character(1L))
}

# Hold back matches the checks above question. `m` is the ladder's matched
# rows with action set; adds action_reason.
.apply_accept_safety <- function(m, con = NULL) {
  set(m, j = "action_reason", value = NA_character_)
  if (!isTRUE(getOption("gnafr.accept_checks", TRUE))) return(m)
  rows <- which(m$action %in% "accept" & !(m$match_basis %in% "address_detail_pid"))
  if (length(rows)) {
    why <- .accept_safety_reasons(m[rows])
    held <- rows[!is.na(why)]
    if (length(held)) {
      set(m, held, "action", "accept_with_changes")
      set(m, held, "action_reason", why[!is.na(why)])
    }
  }
  # A one-letter fix is a typo only if the name as written is not real: 8
  # BURTON STREET is not 8 BARTON STREET when the suburb has a Burton Street.
  # Swapping one real name for another is a different address, so it goes to
  # review, whatever an earlier check already noted.
  rows <- which(m$action %in% c("accept", "accept_with_changes") &
                  !(m$match_basis %in% "address_detail_pid"))
  if (length(rows) && !is.null(con)) {
    why <- .safety_real_spellings(con, m[rows])
    held <- rows[!is.na(why)]
    if (length(held)) {
      why <- why[!is.na(why)]
      set(m, held, "action", "review")
      set(m, held, "action_reason", ifelse(is.na(m$action_reason[held]), why,
                                           paste(m$action_reason[held], why)))
    }
  }
  # A corner, two addresses, or the back of or near a place: the text does
  # not name one address, so a match is a suggestion to check.
  rows <- which(m$action %in% c("accept", "accept_with_changes") &
                  !(m$match_basis %in% "address_detail_pid"))
  if (length(rows) && "input_raw" %in% names(m)) {
    label <- if ("address_label" %in% names(m)) m$address_label[rows] else NA_character_
    raw <- .normalize_written_slashes(.repair_address_encoding(as.character(m$input_raw[rows])))
    why <- .safety_place_notes(raw, label)
    held <- rows[!is.na(why)]
    if (length(held)) {
      why <- why[!is.na(why)]
      set(m, held, "action", "review")
      set(m, held, "action_reason", ifelse(is.na(m$action_reason[held]), why,
                                           paste(m$action_reason[held], why)))
    }
    # The slash form removes the plan from the parsed street line. A candidate
    # cannot be accepted on that shorter text unless its own parcel agrees.
    slash <- which(stringi::stri_detect_fixed(raw, "/"))
    if (length(slash)) {
      parcels <- .written_parcel_evidence(raw[slash], slash_only = TRUE)
      if (nrow(parcels)) {
        refs <- if ("legal_parcel_id" %in% names(m)) m$legal_parcel_id[rows[slash]] else NA_character_
        lots <- if ("lot_number" %in% names(m)) m$lot_number[rows[slash]] else NA_character_
        refs <- rep_len(refs, length(slash))
        lots <- rep_len(lots, length(slash))
        bad <- .compare_written_parcels(parcels, refs, lots)[!is.na(reason)]
        held <- rows[slash[bad$row]]
        for (i in seq_along(held)) {
          row <- held[i]
          reason <- m$action_reason[row]
          why <- bad$reason[i]
          set(m, row, "action", "review")
          if (is.na(reason) || !grepl(why, reason, fixed = TRUE)) {
            set(m, row, "action_reason", if (is.na(reason)) why else paste(reason, why))
          }
        }
      }
    }
  }
  # An address recorded again somewhere else: the input cannot say which.
  rows <- which(m$action %in% c("accept", "accept_with_changes") &
                  !(m$match_basis %in% "address_detail_pid"))
  if (length(rows) && !is.null(con)) {
    key <- m$address_detail_pid[rows]
    if (all(c("alias_type", "principal_pid") %in% names(m))) {
      alias <- !is.na(m$alias_type[rows]) & !is.na(m$principal_pid[rows]) &
        nzchar(m$principal_pid[rows])
      key[alias] <- m$principal_pid[rows][alias]
    }
    tw <- .safety_twins(con, m[rows], key)
    if (nrow(tw)) {
      r <- rows[tw$row]
      text <- sprintf(ifelse(tw$twin_kind %in% "alias",
        "Another address, %s away (%s), is also written this way; the input cannot say which one is meant.",
        "G-NAF also has this address %s away (%s); the input cannot say which one is meant."),
                      .safety_distance(tw$distance_m), tw$twin_pid)
      set(m, r, "action", "review")
      set(m, r, "action_reason", ifelse(is.na(m$action_reason[r]), text,
                                        paste(m$action_reason[r], text)))
    }
  }
  m
}

# For matched rows whose street or suburb needed a one-letter fix, a reason
# when the name as written is itself real (NA otherwise).
# Words that place the input at a corner, at more than one address, or near
# (behind, opposite) an address. A word the answer's own label also has is
# part of the address (REAR 1 12 JOHNSTON STREET, STONES CORNER, NEAR A NUFF),
# so it is not a reason to hold the answer back.
.safety_place_notes <- function(raw, label) {
  out <- rep(NA_character_, length(raw))
  text <- stringi::stri_replace_all_regex(toupper(raw), "\\s+", " ")
  rows <- which(!is.na(text) & stringi::stri_detect_regex(text, paste0(
    "[&/]|\\b(?:AND|REAR|BACK OF|BEHIND|OPPOSITE|OPP|NEAR|ADJACENT|ADJ|NEXT TO|",
    "CNR|CRN|CORNER OF|INTERSECTION)\\b")))
  if (!length(rows)) return(out)
  label <- rep_len(toupper(as.character(label)), length(raw))
  type <- paste0("(?:", .get_parser_resources()$st_alt, ")")
  checks <- list(
    c(paste0("(?<![A-Z])(?:REAR(?: OF)?|BACK OF|BEHIND|OPPOSITE|OPP|NEAR|",
             "ADJACENT(?: TO)?|ADJ|NEXT TO)(?![A-Z])"),
      "You wrote %s, which describes a place near an address, not the address itself."),
    c("(?<![A-Z])(?:CNR|CRN|CORNER OF|INTERSECTION OF)(?![A-Z])",
      "You wrote %s, which names a corner, not one address."),
    c(paste0("(?<![A-Z])[A-Z][A-Z']* +", type, "\\.?(?: +(?:NORTH|SOUTH|EAST|WEST|N|S|E|W))?",
             " *(?:&|\\bAND\\b|/) *(?:[0-9]+[A-Z]? +)?[A-Z][A-Z']*(?: [A-Z][A-Z']*){0,2}? +",
             type, "(?![A-Z])"),
      "You wrote %s, which names more than one street, not one address."),
    c("(?<![A-Z0-9/-])[0-9]+[A-Z]? *(?:&|\\bAND\\b) *[0-9]+[A-Z]?(?= +[A-Z])",
      "You wrote %s, which names more than one address."))
  for (check in checks) {
    hit <- stringi::stri_extract_first_regex(text[rows], check[1L])
    own <- !is.na(hit) & !is.na(label[rows]) & stringi::stri_detect_regex(label[rows],
      paste0("(?<![A-Z0-9])\\Q", hit, "\\E(?![A-Z0-9])"))
    take <- which(!is.na(hit) & !own)
    if (length(take)) {
      r <- rows[take]
      note <- sprintf(check[2L], hit[take])
      out[r] <- ifelse(is.na(out[r]), note, paste(out[r], note))
    }
  }
  out
}

.safety_real_spellings <- function(con, m) {
  out <- rep(NA_character_, nrow(m))
  code <- function(x) if (x %in% names(m)) as.character(m[[x]]) else rep(NA_character_, nrow(m))
  up <- function(x) if (x %in% names(m)) toupper(trimws(as.character(m[[x]]))) else rep(NA_character_, nrow(m))
  st <- which(code("code_street_name") %in% "fuzzy1" & !is.na(up("in_street_name")) & !is.na(up("in_locality")))
  lo <- which(code("code_locality") %in% "fuzzy1" & !is.na(up("in_locality")))
  if (!length(st) && !length(lo)) return(out)
  q <- data.table(r = c(st, lo), what = rep(c("street", "suburb"), c(length(st), length(lo))),
                  street = up("in_street_name")[c(st, lo)], loc = up("in_locality")[c(st, lo)])
  duckdb::duckdb_register(con, "__gnafr_spell_q__", q, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_spell_q__"), silent = TRUE), add = TRUE)
  real <- tryCatch(DBI::dbGetQuery(con, "
    SELECT DISTINCT q.r, q.what FROM __gnafr_spell_q__ q
    WHERE (q.what = 'street' AND EXISTS (SELECT 1 FROM gnaf_addresses a
             WHERE a.locality_name = q.loc AND a.street_name = q.street))
       OR (q.what = 'suburb' AND EXISTS (SELECT 1 FROM gnaf_addresses a
             WHERE a.locality_name = q.loc))"), error = function(e) NULL)
  if (is.null(real) || !nrow(real)) return(out)
  s <- real$r[real$what == "street"]
  if (length(s)) out[s] <- sprintf(
    "The street you wrote, %s, is a real street in %s; this address is on %s.",
    up("in_street_name")[s], up("in_locality")[s], up("street_name")[s])
  l <- real$r[real$what == "suburb"]
  if (length(l)) out[l] <- paste0(ifelse(is.na(out[l]), "", paste0(out[l], " ")),
    sprintf("The suburb you wrote, %s, is a real suburb; this address is in %s.",
            up("in_locality")[l], up("locality_name")[l]))
  out
}

.safety_distance <- function(m) {
  ifelse(m >= 1000, sprintf("%.1f km", m / 1000), sprintf("%.0f m", m))
}

# Metres between points (equirectangular; plenty for "the same place?").
.ladder_metres <- function(lon1, lat1, lon2, lat2) {
  sqrt(((lon2 - lon1) * 111320 * cos(lat1 * pi / 180))^2 + ((lat2 - lat1) * 110574)^2)
}

# Each candidate row of `d` (sorted by input_id, best first) against its
# input's top row. twin: another record of the same address, by its label or
# by its numbers on the same street (SAINT and ST, MOUNT and MT, compared as
# the ladder compares names); same: a twin at the same place. A lot without a
# street number is only a twin on the same parcel.
.ladder_twins <- function(d) {
  n <- nrow(d)
  first <- !duplicated(d$input_id)
  top <- which(first)[cumsum(first)]
  col <- function(x) if (x %in% names(d)) d[[x]] else rep(NA, n)
  eq <- function(x) {
    x <- col(x)
    a <- x[top]
    (is.na(a) & is.na(x)) | (!is.na(a) & !is.na(x) & a == x)
  }
  label <- col("address_label")
  lot_only <- is.na(col("number_first")) & !is.na(col("lot_number"))
  same_label <- !first & !is.na(label) & eq("address_label") & !(lot_only & !eq("legal_parcel_id"))
  same_numbers <- !first & eq("number_first") & eq("number_last") & eq("flat_number") &
    eq("level_number") & eq("lot_number") & eq("street_type") & eq("street_suffix") &
    eq("locality_name") & eq("postcode") & !lot_only
  same_street <- same_numbers
  check <- which(same_numbers & !eq("street_name"))
  if (length(check)) {
    rows <- unique(c(check, top[check]))
    words <- rep(NA_character_, n)
    words[rows] <- vapply(.ladder_street_words(col("street_name")[rows]), paste, "",
                          collapse = " ")
    same_street[check] <- words[check] == words[top[check]]
  }
  twin <- same_label | same_street
  dist <- .ladder_metres(col("longitude")[top], col("latitude")[top],
                         col("longitude"), col("latitude"))
  # A label twice with no coordinates stays one address, as before; records
  # written differently are only merged when known to be at one place.
  near <- !is.na(dist) & dist <= .LADDER$same_place_m
  list(twin = twin, same = (same_label & (near | is.na(dist))) | (same_street & near))
}

# ---- Addresses G-NAF records twice, in different places ---------------------
# The same street address can appear twice in one locality and postcode, once
# as SAINT BEES STREET and once as ST BEES STREET (41 km apart in ISISFORD),
# as AUTON & JOHNSON ROAD and AUTON AND JOHNSON ROAD (2 km apart), or with one
# address's alternative name (another suburb, another street name) written
# exactly as a second address. The parser writes both the same way, so an
# input cannot say which it means, and a fast lookup that answers it without
# fetching candidates never sees the other. gnaf_address_twins lists, for
# every principal address, each suburb in which another address further away
# than .LADDER$same_place_m is written the same way; a match to one, with the
# input in that suburb, is never accepted unseen.

.TWINS_VERSION <- 2L

# A street name as it is compared here: full stops and apostrophes go, a
# hyphen is a space, & is AND, SAINT is ST, MOUNT is MT ("MT. OSSA - SEAFORTH"
# and "MOUNT OSSA-SEAFORTH" are both MT OSSA SEAFORTH).
.twins_name_sql <- function(x) {
  s <- sprintf("regexp_replace(UPPER(TRIM(%s)), '[.'']', '', 'g')", x)
  s <- sprintf("regexp_replace(%s, '[-/]', ' ', 'g')", s)
  s <- sprintf("regexp_replace(%s, '[[:space:]]*&[[:space:]]*', ' AND ', 'g')", s)
  s <- sprintf("regexp_replace(%s, '\\bSAINT\\b', 'ST', 'g')", s)
  s <- sprintf("regexp_replace(%s, '\\bMOUNT\\b', 'MT', 'g')", s)
  sprintf("TRIM(regexp_replace(%s, '[[:space:]]+', ' ', 'g'))", s)
}

# SQL selecting (address_detail_pid, locality_name, twin_pid, distance_m,
# twin_kind): principal address_detail_pid is written, in locality_name, the
# same way as principal twin_pid. twin_kind is "record" when both are the
# addresses' own records and "alias" when either is an alternative name.
# Restricted to the principal addresses in `only` (a table with column pid)
# when given.
.twins_sql <- function(only = NULL) {
  f <- .det_candidate_fields("a")
  rec <- function(where) sprintf("
    SELECT CASE WHEN a.alias_type IS NOT NULL AND NULLIF(TRIM(a.principal_pid), '') IS NOT NULL
                THEN a.principal_pid ELSE a.address_detail_pid END AS pid,
           a.alias_type IS NULL AS own, UPPER(TRIM(a.locality_name)) AS loc,
           COALESCE(CAST(a.postcode AS VARCHAR), '') AS pc, %s AS nm,
           COALESCE(a.street_type, '') AS stype, COALESCE(a.street_suffix, '') AS ssuf,
           a.number_first AS n1, COALESCE(CAST(a.number_last AS VARCHAR), '') AS n2,
           %s AS nsuf, %s AS flat, %s AS lvl, a.longitude AS lon, a.latitude AS lat
    FROM gnaf_addresses a
    WHERE COALESCE(a.alias_type, '') <> 'street_only' AND a.street_name IS NOT NULL
      AND a.number_first IS NOT NULL AND a.locality_name IS NOT NULL
      AND a.longitude IS NOT NULL AND a.latitude IS NOT NULL%s",
    .twins_name_sql("a.street_name"), f$nsuf, f$flat, f$level, where)
  left <- if (is.null(only)) rec("") else
    sprintf("SELECT * FROM (%s) WHERE pid IN (SELECT pid FROM %s)", rec(""), only)
  # The other side only needs the numbers and suburbs the left side has.
  right <- if (is.null(only)) "SELECT * FROM l" else
    sprintf("SELECT * FROM (%s) WHERE n1 IN (SELECT n1 FROM l) AND loc IN (SELECT loc FROM l)", rec(""))
  metres <- "sqrt(power((r.lon - l.lon) * 111320 * cos(radians(l.lat)), 2) + power((r.lat - l.lat) * 110574, 2))"
  sprintf("
    WITH l AS (%s), r AS (%s)
    SELECT l.pid AS address_detail_pid, l.loc AS locality_name, r.pid AS twin_pid,
           min(%s) AS distance_m,
           CASE WHEN bool_or(l.own AND r.own) THEN 'record' ELSE 'alias' END AS twin_kind
    FROM l JOIN r ON r.loc = l.loc AND r.nm = l.nm AND r.n1 = l.n1 AND r.n2 = l.n2
     AND r.pc = l.pc AND r.stype = l.stype AND r.ssuf = l.ssuf
     AND r.nsuf = l.nsuf AND r.flat = l.flat AND r.lvl = l.lvl AND r.pid <> l.pid
    WHERE %s > %g
    GROUP BY l.pid, l.loc, r.pid",
    left, right, metres, metres, .LADDER$same_place_m)
}

# Built with the deterministic keys (see .rebuild_det_keys()).
.rebuild_address_twins <- function(con) {
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TABLE gnaf_address_twins AS %s
                               ORDER BY address_detail_pid", .twins_sql()))
  DBI::dbExecute(con, sprintf("
    CREATE OR REPLACE TABLE gnaf_address_twins_meta AS
    SELECT (SELECT count(*) FROM gnaf_addresses WHERE alias_type IS NULL) AS n_principal,
           (SELECT count(*) FROM gnaf_address_twins) AS n_twins,
           %d AS version, now() AS built_at", .TWINS_VERSION))
  invisible(DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_address_twins")$n)
}

.twins_usable <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_address_twins") ||
      !DBI::dbExistsTable(con, "gnaf_address_twins_meta")) return(FALSE)
  meta <- tryCatch(DBI::dbGetQuery(con, "SELECT n_principal, version FROM gnaf_address_twins_meta"),
                   error = function(e) NULL)
  if (is.null(meta) || nrow(meta) != 1L || !identical(as.integer(meta$version), .TWINS_VERSION))
    return(FALSE)
  n <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM gnaf_addresses WHERE alias_type IS NULL")$n
  identical(as.numeric(n), as.numeric(meta$n_principal))
}

# For principal PIDs `pid`, their twins: data.table(pid, locality_name,
# twin_pid, distance_m, twin_kind), the nearest twin in each suburb. Reads
# gnaf_address_twins when it is current, otherwise works them out for these
# addresses only.
.address_twins <- function(con, pid) {
  pid <- unique(stats::na.omit(pid))
  empty <- data.table(pid = character(), locality_name = character(), twin_pid = character(),
                      distance_m = numeric(), twin_kind = character())
  if (is.null(con) || !length(pid) || !DBI::dbExistsTable(con, "gnaf_addresses")) return(empty)
  duckdb::duckdb_register(con, "__gnafr_twin_q__", data.table(pid = pid), overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_twin_q__"), silent = TRUE), add = TRUE)
  sql <- if (.twins_usable(con))
    "SELECT * FROM gnaf_address_twins WHERE address_detail_pid IN (SELECT pid FROM __gnafr_twin_q__)" else
    .twins_sql("__gnafr_twin_q__")
  tryCatch(setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT address_detail_pid AS pid, locality_name, arg_min(twin_pid, distance_m) AS twin_pid,
            min(distance_m) AS distance_m, arg_min(twin_kind, distance_m) AS twin_kind
     FROM (%s) GROUP BY 1, 2", sql))),
    error = function(e) empty)
}

# For each row of `m` whose principal is `key`, the nearest twin in a suburb
# the input names (its own suburb, or the answer's), or in any suburb when the
# input names none: data.table(row, twin_pid, distance_m, twin_kind).
.safety_twins <- function(con, m, key) {
  tw <- .address_twins(con, key)
  if (!nrow(tw)) return(tw[0L, .(row = integer(), twin_pid, distance_m, twin_kind)])
  up <- function(x) if (x %in% names(m)) toupper(trimws(as.character(m[[x]]))) else rep(NA_character_, nrow(m))
  q <- data.table(row = seq_len(nrow(m)), pid = key, in_loc = up("in_locality"), out_loc = up("locality_name"))
  x <- tw[q, on = "pid", nomatch = 0L, allow.cartesian = TRUE]
  x <- x[is.na(in_loc) | (locality_name == in_loc) %in% TRUE |
           (locality_name == out_loc) %in% TRUE]
  x[order(row, distance_m)][!duplicated(row), .(row, twin_pid, distance_m, twin_kind)]
}
