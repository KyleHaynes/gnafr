# Explicit address labels written in a different order or with punctuation.
# Keep these repairs separate from guesses about bare numbers and letters.
.repair_written_address_forms <- function(x) {
  resources <- .get_parser_resources()
  flat <- paste0("(?:", resources$ft_alt, ")")
  id <- "[A-Z]?[0-9]+[A-Z]?(?:-[A-Z]?[0-9]+[A-Z]?)?"
  unusual_level <- paste0(
    "\\b(?:LOT|LEVEL|LVL|FLOOR|FLR) *(?:NO\\.?|NUMBER|:|#)|",
    "[0-9](?:ST|ND|RD|TH) +(FLOOR|FLR|FL)\\b|\\b(?:FLOOR|FLR|GROUND|BASEMENT)\\b")
  # Ordinary bulk inputs only pay for this single scan. Run the more involved
  # repairs on unusual rows, not on every canonical address.
  original <- x
  selected <- which(stringi::stri_detect_regex(x, paste0(
    "NO[ .]|NUMBER|[:#@]|FLOOR|FLR|GROUND|BASEMENT|\\b(?:OF|AT)\\b|[ ,]", flat, " +")))
  if (!length(selected)) return(x)
  x <- x[selected]
  next_address <- paste0("(?=[ ,]+(?:", flat, " +", id,
    "\\b|[0-9]+[A-Z]?(?:-[0-9]+[A-Z]?)? +[A-Z]))")
  rows <- which(stringi::stri_detect_regex(x, unusual_level))
  if (length(rows)) {
    y <- x[rows]
    y <- stringi::stri_replace_all_regex(y,
      "\\b(LOT|LEVEL|LVL|FLOOR|FLR) *(?:NO\\.?|NUMBER|:|#) *([0-9]+[A-Z]?)\\b", "$1 $2")
    y <- stringi::stri_replace_all_regex(y, paste0(
      "(?<![A-Z0-9])([0-9]+)(?:ST|ND|RD|TH) +(FLOOR|FLR|FL)\\b", next_address), "$2 $1")
    spelled_floor <- paste0("\\b(", paste(.ORDINAL_REPLACEMENTS, collapse = "|"),
      ") +(FLOOR|FLR|FL)\\b", next_address)
    words <- stringi::stri_match_first_regex(y, spelled_floor)[, 2L]
    take <- which(!is.na(words))
    if (length(take)) {
      y[take] <- stringi::stri_replace_first_regex(y[take], spelled_floor,
        paste("FLOOR", match(words[take], .ORDINAL_REPLACEMENTS)))
    }
    # Ground and basement have identifiers G, LG and B, not an invented zero.
    for (label in c("LOWER GROUND(?: FLOOR)?", "GROUND FLOOR", "BASEMENT")) {
      replacement <- if (label == "BASEMENT") "BASEMENT B" else
        if (startsWith(label, "LOWER")) "LOWER GROUND FLOOR LG" else "GROUND FLOOR G"
      y <- stringi::stri_replace_all_regex(y,
        paste0("\\b", label, "\\b", next_address), replacement)
    }
    x[rows] <- y
  }
  rows <- which(stringi::stri_detect_regex(x, "@|\\b(?:OF|AT)\\b"))
  if (length(rows)) {
    x[rows] <- stringi::stri_replace_first_regex(x[rows], paste0(
      "\\b(", flat, " +", id, ") +(?:@|OF|AT) +",
      "(?=(?:(?:", resources$level_alt, ") +[A-Z0-9]+[ ,]+)?",
      "[0-9]+[A-Z]?(?:-[0-9]+[A-Z]?)? +[A-Z])"), "$1 ")
  }
  rows <- which(stringi::stri_detect_regex(x, paste0("[0-9].*\\b", flat, " +", id)))
  if (length(rows)) {
    m <- stringi::stri_match_first_regex(x[rows], paste0(
      "^(.+?)[ ,]+(", flat, " +", id, "),(.+)$"))
    street <- m[, 2L]
    # A known type and a number must precede the unit. Do not move a
    # suburb, a building name, or a second unit marker into the street line.
    type <- resources$st_regex
    take <- !is.na(street) & stringi::stri_detect_regex(street, "[0-9]") &
      stringi::stri_detect_regex(street, paste0(type, "(?: +(NORTH|SOUTH|EAST|WEST|N|S|E|W))?$")) &
      !stringi::stri_detect_regex(street, paste0("\\b", flat, " +", id))
    take[is.na(take)] <- FALSE
    x[rows[take]] <- paste0(m[take, 3L], " ", street[take], ",", m[take, 4L])
    # A separate final unit field after a complete state/postcode pair.
    m <- stringi::stri_match_first_regex(x[rows], paste0(
      "^(.+), *(", flat, " +", id, ")$"))
    street <- m[, 2L]
    states <- .state_alternation(.STATE_CODES)
    take <- !is.na(street) & stringi::stri_detect_regex(street,
      paste0("\\b", states, " +[0-9]{4}$")) &
      stringi::stri_detect_regex(street, type) &
      !stringi::stri_detect_regex(street, paste0("\\b", flat, " +", id))
    take[is.na(take)] <- FALSE
    x[rows[take]] <- paste(m[take, 3L], street[take])
  }
  original[selected] <- x
  original
}

# Compound and copied forms (EC-005 to EC-011 in the edge-case register):
# brackets, HTML line breaks, a country name, a spaced unit letter, a building
# between unit and street, compact levels, a plan after a lot, and a second
# street or number. Only the text read for matching changes. The accept checks
# still read what was written, so a corner or a second address goes to review.
.repair_compound_address_forms <- function(x) {
  selected <- which(.compound_form_rows(x))
  if (!length(selected)) return(x)
  resources <- .get_parser_resources()
  flat <- paste0("(?:", resources$ft_alt, ")")
  type <- paste0("(?:", resources$st_alt, ")")
  suffix <- "(?: +(?:NORTH|SOUTH|EAST|WEST|N|S|E|W))?"
  house <- "[0-9]+[A-Z]?(?:-[0-9]+[A-Z]?)?"
  id <- "[A-Z]{0,2}[0-9]+[A-Z]?(?:-[A-Z]{0,2}[0-9]+[A-Z]?)?"
  unit <- paste0(flat, " *(?:NO\\.? *|NUMBER *|[:#] *)?", id)
  before_house <- paste0("(?=[ ,]+", house, " +[A-Z])")
  y <- x[selected]
  edit <- function(trigger, pattern, replacement) {
    rows <- which(stringi::stri_detect_regex(y, trigger))
    if (length(rows)) y[rows] <<- stringi::stri_replace_all_regex(y[rows], pattern, replacement)
  }

  # Copied web text: line breaks become commas, other tags and &amp; go.
  edit("<", "<\\s*/?\\s*(?:BR|P|DIV|LI|TR|TD)\\b[^<>]*>", ",")
  edit("<", "</?[A-Z][A-Z0-9]*(?:\\s[^<>]*)?/?>", " ")
  edit("&", "&(?:AMP|#0*38);", "&")
  # A country name in brackets or between the state and the postcode. Other
  # countries are left as written, so a foreign address does not match here.
  edit("AU", "[ ,]*\\( *(?:AUSTRALIA|AUS|AU) *\\)", "")
  states <- .state_alternation(c(.STATE_CODES, names(.STATE_FULL_NAMES)))
  edit("AUS", paste0("(?<![A-Z])(", states, ")[ ,]+(?:AUSTRALIA|AUS)[ ,]+(?=[0-9]{4}[ ,]*$)"), "$1 ")

  # Brackets around a unit or a street, or a name after the street.
  if (length(rows <- which(stringi::stri_detect_fixed(y, "(")))) {
    z <- y[rows]
    z <- stringi::stri_replace_all_regex(z, paste0(
      "(?<![A-Z0-9])(", unit, ") *\\( *(", house, " +[A-Z][^()]*?) *\\)"), "$1, $2")
    z <- stringi::stri_replace_all_regex(z, paste0(
      "(?<![A-Z0-9/-])(", house, " +[A-Z][^(),]*?\\b", type, suffix,
      ") *\\( *(", unit, ") *\\)"), "$2 $1")
    z <- stringi::stri_replace_all_regex(z, paste0(
      "\\( *(", unit, ") *\\)[ ,]*(?=", house, " +[A-Z])"), ", $1 ")
    z <- stringi::stri_replace_all_regex(z, paste0(
      "(\\b", type, suffix, ") *\\( *(?:REAR|FRONT|BACK) *\\)"), "$1")
    # A property name in brackets after the street moves in front, where
    # building names are read. Locality notes such as (LGA BRISBANE) stay.
    named <- which(stringi::stri_detect_regex(z, "\\( *(?!LGA\\b)[A-Z][A-Z' &-]*[A-Z] *\\)"))
    m <- stringi::stri_match_first_regex(z[named], paste0(
      "^(.*?\\b", type, suffix, ") *\\( *((?!LGA\\b)[A-Z][A-Z' &-]*[A-Z]) *\\)(.*)$"))
    take <- which(!is.na(m[, 1L]))
    z[named[take]] <- paste0(m[take, 3L], ", ", m[take, 2L], m[take, 4L])
    y[rows] <- z
  }

  # REAR 25 SMITH ST is the back of number 25; REAR 1 12 SMITH ST stays a unit.
  edit("REAR|BEHIND", paste0("(^|,) *(?:REAR(?: OF)?|BEHIND) +(?=", house, " +[A-Z])"), "$1")
  # UNIT 3 A, 25 SMITH ST: the letter belongs to the unit.
  edit("[0-9] [A-Z][ ,]+[0-9]", paste0("(?<![A-Z0-9])(", flat, " +[0-9]+) +([A-Z])", before_house), "$1$2")
  # SUITE 3, BUILDING A, 25 SMITH ST: the building is read before the unit.
  edit("(?<![A-Z])(?:BUILDING|BLDG|BLOCK|BLK|TOWER|TWR|WING)(?![A-Z])", paste0(
    "(^|,) *(", unit, ")[ ,]+((?:BUILDING|BLDG|BLOCK|BLK|TOWER|TWR|WING) +[A-Z0-9]{1,3})[ ,]+",
    "(?=", house, " +[A-Z])"), "$1$3, $2, ")
  # L2 U3 25 SMITH ST, and U3 L2: a level and a unit, both compact.
  edit("[LU][0-9]+[A-Z]?[ ,]+[LU][0-9]", paste0("(^|[ ,])L([0-9]+)[ ,]+U([0-9]+[A-Z]?)(?=[ ,/]+", house, " +[A-Z])"),
       "$1LEVEL $2 UNIT $3")
  edit("[LU][0-9]+[A-Z]?[ ,]+[LU][0-9]", paste0("(^|[ ,])U([0-9]+[A-Z]?)[ ,]+L([0-9]+)", before_house),
       "$1UNIT $2 LEVEL $3")
  # LOT 7 RP12345 SMITH RD: the plan is not part of the street. The parcel
  # check still compares the written plan with the answer's parcel.
  edit("LOT", paste0("(\\bLOT +(?:NO\\.? *|NUMBER *|[:#] *)?[0-9]+[A-Z]?)[ ,]+",
    "(?:ON +(?:PLAN +)?[A-Z]{1,4} *[0-9]{3,}|(?:RP|SP|BUP|GTP|CP|AP|DP|PS|LP|FP) *[0-9]{3,})\\b"), "$1")
  edit("LOT", .SLASH_PARCEL_PATTERN, "$1")
  # A corner or a second street or number: read the first address only. Both
  # must end the street line (a comma follows), because building names such
  # as VORES ROAD/WHITESIDE ROAD LINK or BERTH 6 & 7 name two places as well.
  second <- paste0("(\\b[A-Z][A-Z']* +", type, suffix, ")[ ,]*(?:&|\\bAND\\b|/)[ ,]*",
    "(?:", house, " +)?(?:[A-Z][A-Z']* +){1,3}?", type, suffix, "(?= *,)")
  rows <- which(stringi::stri_detect_regex(y, "&|(?<![A-Z])AND(?![A-Z])|[A-Z] ?/ ?[A-Z]"))
  if (length(rows)) rows <- rows[stringi::stri_detect_regex(y[rows], second)]
  if (length(rows)) {
    z <- stringi::stri_replace_first_regex(y[rows], second, "$1")
    y[rows] <- stringi::stri_replace_first_regex(z, "^(?:CNR|CRN|CORNER OF) +", "")
  }
  edit("&|(?<![A-Z])AND(?![A-Z])", paste0("(?<![A-Z0-9/-])([0-9]+[A-Z]?) *(?:&|\\bAND\\b) *[0-9]+[A-Z]?",
    "(?= +(?:[A-Z][A-Z']* +){1,4}?", type, suffix, " *,)"), "$1")
  x[selected] <- y
  x
}

# Rows that may hold one of the forms above. Every input pays for this scan,
# so it uses plain text searches, which cost a tenth of a pattern search, and
# confirms the common words (AND, LOT, a slash) with a pattern only on the
# rows that have them. Two patterns cover the forms with no marker word.
.compound_form_rows <- function(x) {
  has <- function(text, rows = seq_along(x)) stringi::stri_detect_fixed(x[rows], text)
  out <- stringi::stri_detect_charclass(x, "[\\(\\<\\&]")
  for (word in c("AUS", "REAR", "BEHIND", "CNR", "CRN", "BUILDING", "BLDG", "BLOCK", "BLK",
                 "TOWER", "TWR", "WING")) out <- out | has(word)
  out[is.na(out)] <- FALSE
  confirm <- function(text, pattern) {
    rows <- which(!out)
    rows <- rows[has(text, rows) %in% TRUE]
    if (length(rows)) out[rows] <<- stringi::stri_detect_regex(x[rows], pattern)
  }
  confirm("/", "[A-Z] ?/ ?[A-Z]")
  confirm("AND", "(?<![A-Z])AND(?![A-Z])")
  confirm("LOT", paste0("LOT +[^ ,]+[ ,]+(?:ON|", .PARCEL_PLAN_PREFIXES, ")|", .SLASH_PARCEL_PATTERN))
  rows <- which(!out & !is.na(x))
  if (length(rows)) out[rows] <- stringi::stri_detect_regex(x[rows],
    "[0-9] [A-Z][ ,]+[0-9]|(?<![A-Z0-9])[LU][0-9]+[A-Z]?[ ,]+[LU][0-9]")
  out
}
