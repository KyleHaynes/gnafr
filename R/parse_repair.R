# Parse repairs that need the database.
#
# address_parse() works from the text alone, so some splits cannot be known
# until the lookup is at hand. These repairs run in gnaf_match() after
# parsing, change only the rows they recognise, and only when the lookup
# confirms the new reading (see also .recover_missing_locality()).

# "12 A SMITH ST": a letter typed apart from its number. Street names can
# start with an initial (T E PETERS DRIVE, J HICKEY AVENUE), so the letter is
# moved to the number only when the street as parsed ("A SMITH") does not
# exist in the input's postcode or suburb and the rest ("SMITH") does.
.repair_spaced_number_suffix <- function(con, parsed) {
  idx <- parsed[, which(!is.na(in_number_first) & is.na(in_number_suffix) &
    !is.na(in_street_name) & grepl("^[A-Z] [A-Z]", in_street_name) &
    (!is.na(in_postcode) | !is.na(in_locality)))]
  if (!length(idx)) return(invisible(NULL))
  check <- data.table(row = idx, full = parsed$in_street_name[idx],
                      rest = substring(parsed$in_street_name[idx], 3L),
                      postcode = as.integer(parsed$in_postcode[idx]),
                      locality = parsed$in_locality[idx])
  duckdb::duckdb_register(con, "__gnafr_suffix_check__", check, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_suffix_check__"), silent = TRUE), add = TRUE)
  area <- "(g.postcode = c.postcode OR g.locality_name = c.locality)"
  streets <- paste(vapply(intersect(c("gnaf_addresses", "custom_addresses"),
                                    DBI::dbListTables(con)), function(t)
    sprintf("SELECT street_name, postcode, locality_name FROM %s", t), ""),
    collapse = " UNION ALL ")
  found <- setDT(DBI::dbGetQuery(con, sprintf("
    WITH g AS (%2$s)
    SELECT DISTINCT c.row, 'full' AS which FROM __gnafr_suffix_check__ c
      JOIN g ON g.street_name = c.full WHERE %1$s
    UNION ALL
    SELECT DISTINCT c.row, 'rest' AS which FROM __gnafr_suffix_check__ c
      JOIN g ON g.street_name = c.rest WHERE %1$s", area, streets)))
  fix <- setdiff(found[which == "rest", row], found[which == "full", row])
  if (!length(fix)) return(invisible(NULL))
  set(parsed, fix, "in_number_suffix", substr(parsed$in_street_name[fix], 1L, 1L))
  set(parsed, fix, "in_street_name", substring(parsed$in_street_name[fix], 3L))
  invisible(NULL)
}

# "122 MOUNT COTTON CAPALABA QLD 4157": with no street type and no commas the
# parser cannot tell where the street ends, and guesses street MOUNT, suburb
# COTTON CAPALABA. When that suburb is not one the postcode has (exactly or
# within one typing slip), its leading words go back to the street until what
# is left is a known suburb of the postcode ("CAPALABA"). If no ending is a
# suburb, the input named none: "MOUNT COTTON, QLD 4157" is all street.
#
# A compass word read as the street type is treated the same way, but only
# when it starts a known suburb: "5 SMITH NORTH LAKES QLD 4509" is SMITH in
# NORTH LAKES, though NORTH is also a (rare) street type.
.UNTYPED_COMPASS_TYPES <- c("NORTH", "SOUTH", "EAST", "WEST")

.recover_untyped_locality <- function(con, parsed) {
  idx <- parsed[, which(!is.na(in_locality) & !is.na(in_street_name) &
    (is.na(in_street_type) | in_street_type %in% .UNTYPED_COMPASS_TYPES) &
    !is.na(in_postcode))]
  # A comma before the suburb settles where the street ended ("88 THE
  # ESPLANADE, SURFERS PRSD"): a misspelt suburb stays a suburb.
  if (length(idx) && "input_raw" %in% names(parsed)) {
    first <- sub(" .*$", "", parsed$in_locality[idx])
    comma <- vapply(seq_along(idx), function(k) grepl(
      paste0(",\\s*", gsub("([^A-Z0-9])", "\\\\\\1", first[k]), "\\b"),
      toupper(parsed$input_raw[idx[k]]), perl = TRUE), logical(1L))
    idx <- idx[!comma]
  }
  if (!length(idx)) return(invisible(NULL))
  rows <- data.table(row = idx, postcode = as.integer(parsed$in_postcode[idx]),
                     state = parsed$in_state[idx], locality = parsed$in_locality[idx])
  query <- function(dt, sql) {
    duckdb::duckdb_register(con, "__gnafr_untyped__", dt, overwrite = TRUE)
    on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_untyped__"), silent = TRUE))
    setDT(DBI::dbGetQuery(con, sql))
  }
  # Suburbs the postcode has, as typed or one slip away, are left alone.
  known <- query(rows, "
    SELECT DISTINCT c.row FROM __gnafr_untyped__ c
    JOIN gnaf_locality_index l ON l.postcode = c.postcode
     AND (c.state IS NULL OR l.state = c.state)
    WHERE l.locality_name = c.locality
       OR (ABS(LENGTH(l.locality_name) - LENGTH(c.locality)) <= 1
           AND damerau_levenshtein(l.locality_name, c.locality) <= 1)")
  rows <- rows[!row %in% known$row]
  if (!nrow(rows)) return(invisible(NULL))

  compass <- !is.na(parsed$in_street_type[rows$row])
  words <- strsplit(paste(parsed$in_street_name[rows$row],
    ifelse(compass, parsed$in_street_type[rows$row], ""), rows$locality), "\\s+")
  n_words <- lengths(words)
  tries <- rbindlist(lapply(3:1, function(k) {
    ok <- which(n_words > k)
    if (!length(ok)) return(NULL)
    data.table(row = rows$row[ok], k = k, postcode = rows$postcode[ok], state = rows$state[ok],
      suffix = vapply(words[ok], function(w) paste(utils::tail(w, k), collapse = " "), ""),
      prefix = vapply(words[ok], function(w) paste(utils::head(w, length(w) - k), collapse = " "), ""))
  }))
  tries <- tries[prefix != "THE"]
  hits <- if (nrow(tries)) query(tries, "
    SELECT DISTINCT c.row, c.k, c.suffix, c.prefix FROM __gnafr_untyped__ c
    JOIN gnaf_locality_index l ON l.postcode = c.postcode AND l.locality_name = c.suffix
     AND (c.state IS NULL OR l.state = c.state)") else data.table()
  if (nrow(hits)) {
    # The longest suburb wins, so RIVER HEIGHTS is not cut to HEIGHTS.
    setorder(hits, row, -k)
    hits <- hits[!duplicated(row)]
    # A compass type moves only into a suburb it begins (NORTH LAKES).
    type_now <- parsed$in_street_type[hits$row]
    hits <- hits[is.na(type_now) | startsWith(suffix, paste0(type_now, " "))]
  }
  if (nrow(hits)) {
    set(parsed, hits$row, "in_locality", hits$suffix)
    # A lone trailing letter abbreviates a street type ("34 ELM A WOODRIDGE").
    street <- sub("^(.+) [A-Z]$", "\\1", hits$prefix)
    set(parsed, hits$row, "in_street_name", street)
    set(parsed, hits$row, "in_street_type", NA_character_)
  }
  # With no known suburb at the end, only an untyped street absorbs it.
  none <- setdiff(rows$row[!compass], hits$row %||% integer())
  if (length(none)) {
    set(parsed, none, "in_street_name",
        paste(parsed$in_street_name[none], parsed$in_locality[none]))
    set(parsed, none, "in_locality", NA_character_)
  }
  invisible(NULL)
}

# "18 HALL ST SOUTH MOUNT MORGAN 4714": without a comma the parser gives a
# full compass word to the suburb (it usually is one: NORTH LAKES, SOUTH
# BRISBANE), here making SOUTH MOUNT MORGAN, and HALL STREET then matches the
# wrong street. The word moves to the street only when the lookup confirms
# that reading: the suburb as parsed is not one the postcode has, the rest of
# it is, and that suburb has the street with that direction (HALL STREET S).
# A real suburb (12 SMITH ST SOUTH BRISBANE) is left as it is.
.LOCALITY_DIRECTION_CODES <- c(NORTH = "N", SOUTH = "S", EAST = "E", WEST = "W")

.repair_locality_direction <- function(con, parsed) {
  first <- sub(" .*$", "", parsed$in_locality)
  idx <- which(!is.na(parsed$in_street_name) & is.na(parsed$in_street_suffix) &
    !is.na(parsed$in_locality) & first %in% names(.LOCALITY_DIRECTION_CODES) &
    grepl(" ", parsed$in_locality))
  if (!length(idx)) return(invisible(NULL))
  rows <- data.table(row = idx, locality = parsed$in_locality[idx],
                     rest = sub("^[A-Z]+ ", "", parsed$in_locality[idx]),
                     code = unname(.LOCALITY_DIRECTION_CODES[first[idx]]),
                     street = parsed$in_street_name[idx], type = parsed$in_street_type[idx],
                     postcode = as.integer(parsed$in_postcode[idx]), state = parsed$in_state[idx])
  duckdb::duckdb_register(con, "__gnafr_dir_check__", rows, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_dir_check__"), silent = TRUE), add = TRUE)
  fix <- DBI::dbGetQuery(con, "
    SELECT DISTINCT c.row FROM __gnafr_dir_check__ c
    JOIN gnaf_addresses g ON g.locality_name = c.rest AND g.street_name = c.street
     AND g.street_suffix = c.code
     AND (c.type IS NULL OR g.street_type = c.type)
     AND (c.postcode IS NULL OR g.postcode = c.postcode)
     AND (c.state IS NULL OR g.state = c.state)
    WHERE NOT EXISTS (
      SELECT 1 FROM gnaf_locality_index l WHERE l.locality_name = c.locality
        AND (c.postcode IS NULL OR l.postcode = c.postcode)
        AND (c.state IS NULL OR l.state = c.state))")$row
  if (!length(fix)) return(invisible(NULL))
  set(parsed, fix, "in_street_suffix", sub(" .*$", "", parsed$in_locality[fix]))
  set(parsed, fix, "in_locality", sub("^[A-Z]+ ", "", parsed$in_locality[fix]))
  invisible(NULL)
}

# "BURPENGARY EST", "RAILWAY EST", "CROWS EST": a short word in a suburb that
# stands for one of several words (EST is ESTATE, or EAST, WEST or NEST with a
# letter missing). A spelling check cannot choose: EST is as close to EAST as
# to WEST. The lookup can. Each reading is tried, and kept when it is a suburb
# the postcode has, holding the street (and the house number, when one was
# written). One reading that fits replaces the suburb. When several fit
# (BUNDABERG EAST and BUNDABERG WEST both have 38 QUAY STREET), the suburb is
# dropped so the postcode finds them all and the tie goes to review, instead
# of one being accepted. A suburb as written that exists is left alone (EC-017, #66).
.repair_locality_short_word <- function(con, parsed) {
  est <- "(^| )EST(?= |$)"
  direction <- " ([NSEW])$"
  locality <- parsed$in_locality
  idx <- which(!is.na(parsed$in_street_name) &
    stringi::stri_detect_regex(locality, paste(est, direction, sep = "|")))
  if (!length(idx)) return(invisible(NULL))
  est_rows <- idx[stringi::stri_detect_regex(locality[idx], est)]
  checks <- lapply(c("ESTATE", "EAST", "WEST", "NEST"), function(word) data.table(
    row = est_rows, reading = stringi::stri_replace_all_regex(locality[est_rows], est, paste0("$1", word)),
    initial = rep(FALSE, length(est_rows))))

  # A trailing compass initial can also be literal text. Expand it only with
  # a postcode or state, and an exact street/house in the expanded locality.
  initial_rows <- setdiff(idx, est_rows)
  initial_rows <- initial_rows[(!is.na(parsed$in_postcode[initial_rows]) |
    !is.na(parsed$in_state[initial_rows])) &
    !is.na(parsed$in_number_first[initial_rows])]
  if (length(initial_rows)) {
    written <- locality[initial_rows]
    last <- substr(written, nchar(written), nchar(written))
    full <- names(.LOCALITY_DIRECTION_CODES)[match(last, .LOCALITY_DIRECTION_CODES)]
    checks[[length(checks) + 1L]] <- data.table(row = initial_rows,
      reading = paste0(substr(written, 1L, nchar(written) - 1L), full), initial = TRUE)
  }
  checks <- rbindlist(checks)
  if (!nrow(checks)) return(invisible(NULL))
  checks[, `:=`(street = parsed$in_street_name[row], type = parsed$in_street_type[row],
                written = locality[row], street_suffix = parsed$in_street_suffix[row],
                number = as.integer(parsed$in_number_first[row]), postcode = as.integer(parsed$in_postcode[row]),
                number_suffix = parsed$in_number_suffix[row], number_last = parsed$in_number_last[row],
                state = parsed$in_state[row])]
  duckdb::duckdb_register(con, "__gnafr_short_word__", checks, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_short_word__"), silent = TRUE), add = TRUE)
  fits <- setDT(DBI::dbGetQuery(con, sprintf("
    SELECT c.row, c.reading, bool_or(c.number IS NOT NULL AND g.number_first = c.number) AS has_number
    FROM __gnafr_short_word__ c
    JOIN gnaf_addresses g ON g.locality_name = c.reading AND g.street_name = c.street
     AND (c.type IS NULL OR g.street_type = c.type)
     AND (c.postcode IS NULL OR g.postcode = c.postcode)
     AND (c.state IS NULL OR g.state = c.state)
     AND (NOT c.initial OR (g.number_first = c.number
       AND REGEXP_EXTRACT(%s, '^[0-9]+([A-Z]?)', 1) = COALESCE(c.number_suffix, '')
       AND (c.number_last IS NULL OR g.number_last = c.number_last)
       AND (c.street_suffix IS NULL OR g.street_suffix = c.street_suffix)))
    WHERE NOT EXISTS (
      SELECT 1 FROM gnaf_locality_index l WHERE l.locality_name = c.written
        AND (c.postcode IS NULL OR l.postcode = c.postcode)
        AND (c.state IS NULL OR l.state = c.state))
    GROUP BY 1, 2", .candidate_number_token_sql())))
  if (!nrow(fits)) return(invisible(NULL))
  # With the number written, the readings that hold it; failing that, those
  # with the street.
  fits[, keep := if (any(has_number)) has_number else rep(TRUE, .N), by = row]
  fits <- fits[keep == TRUE]
  one <- fits[, if (.N == 1L) .(reading = reading), by = row]
  if (nrow(one)) set(parsed, one$row, "in_locality", one$reading)
  many <- setdiff(unique(fits$row), one$row)
  many <- many[!is.na(parsed$in_postcode[many])]
  if (length(many)) set(parsed, many, "in_locality", NA_character_)
  invisible(NULL)
}
