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
