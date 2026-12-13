# Self-test against the official addresses themselves (issue #21).
#
# Every G-NAF address (and every PLI address, once loaded) has a known label
# and known parts. This samples them, then:
#   1. parses each full label and compares the parts with the official ones,
#      by part and by pattern (multi-word suburbs, hyphenated streets, streets
#      named after a street type, numbers with letters, lots, levels, units,
#      building names, ranges);
#   2. matches each label back and checks that the same address comes back.
#
# Run from the repository root:
#   Rscript dev/selftest_official.R C:/temp/gnaf.duckdb 100000 20261213 C:/temp/selftest
# Arguments: database, sample size (default 100,000), seed, output folder.
# The output folder gets parse_failures.csv and match_failures.csv, with every
# failing row, for turning systematic failures into tests.

suppressMessages(pkgload::load_all(quiet = TRUE))
library(data.table)

args <- commandArgs(TRUE)
db <- args[1]
n <- if (length(args) >= 2) as.integer(args[2]) else 100000L
seed <- if (length(args) >= 3) as.integer(args[3]) else 20261213L
out_dir <- if (length(args) >= 4) args[4] else tempfile("selftest-")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
if (is.na(db) || !file.exists(db)) stop("Give the database path as the first argument.")

con <- gnaf_connect(db, read_only = TRUE)
on.exit(gnaf_disconnect(con), add = TRUE)
official <- setDT(DBI::dbGetQuery(con, sprintf("
  SELECT * FROM (
    SELECT address_detail_pid, address_label, source, building_name, flat_type, flat_number,
           level_type, level_number, number_first, number_last, lot_number, street_name,
           street_type, street_suffix, locality_name, state, postcode, longitude, latitude
    FROM gnaf_addresses
    WHERE alias_type IS NULL AND address_label IS NOT NULL
  ) USING SAMPLE %d ROWS (reservoir, %d)", n, seed)))
setorder(official, address_detail_pid)
cat(sprintf("%s official addresses sampled (%s)\n", format(nrow(official), big.mark = ","),
            paste(sprintf("%s %s", format(official[, .N, by = source]$N, big.mark = ","),
                          official[, .N, by = source]$source), collapse = ", ")))

# ---- 1. Parse each label and compare its parts -----------------------------
t0 <- proc.time()[["elapsed"]]
p <- address_parse(official$address_label)
parse_secs <- proc.time()[["elapsed"]] - t0

ident <- function(x) .score_identifier_value(x)
mapped <- function(x, map) .score_mapped_value(x, map)
# G-NAF writes GLADSTONE - MONTO; spacing around a hyphen is not a part.
name <- function(x) gsub("\\s*-\\s*", "-", .score_name_value(x))
# Street names as the matcher compares them: MT and MOUNT, E and EAST, & and
# AND are one word each, so the parser writing them out is not an error.
street <- function(x) {
  out <- vapply(.ladder_street_words(x), paste, "", collapse = " ")
  out[is.na(x)] <- ""
  out
}
lot_only <- is.na(official$number_first)
# G-NAF sometimes keeps a unit type with no unit number, and the label then
# does not show it.
flat_shown <- !is.na(official$flat_number)
parts <- list(
  number_first = list(ident(official$number_first), ident(p$in_number_first)),
  number_last = list(ident(official$number_last), ident(p$in_number_last)),
  flat_type = list(mapped(ifelse(flat_shown, official$flat_type, NA), .get_flat_type_map()),
                   mapped(ifelse(flat_shown, p$in_flat_type, NA), .get_flat_type_map())),
  flat_number = list(ident(official$flat_number), ident(p$in_flat_number)),
  level_type = list(mapped(official$level_type, .get_level_type_map()),
                    mapped(p$in_level_type, .get_level_type_map())),
  level_number = list(ident(official$level_number), ident(p$in_level_number)),
  # A lot is only written in the label when there is no street number.
  lot_number = list(ident(ifelse(lot_only, official$lot_number, NA)),
                    ident(ifelse(lot_only, p$in_lot_number, NA))),
  building_name = list(name(official$building_name), name(p$in_building_name)),
  street_name = list(street(official$street_name), street(p$in_street_name)),
  street_type = list(mapped(official$street_type, .get_street_type_map()),
                     mapped(p$in_street_type, .get_street_type_map())),
  street_suffix = list(mapped(official$street_suffix, .SCORE_DIRECTIONS),
                       mapped(p$in_street_suffix, .SCORE_DIRECTIONS)),
  locality = list(name(official$locality_name), name(p$in_locality)),
  state = list(.score_value(official$state), .score_value(p$in_state)),
  postcode = list(ident(official$postcode), ident(p$in_postcode))
)
wrong <- as.data.table(lapply(parts, function(x) (x[[1]] != x[[2]]) %in% TRUE))
# A building name G-NAF keeps but leaves out of the label cannot be parsed.
in_label <- mapply(function(b, l) is.na(b) || !nzchar(b) || grepl(b, l, fixed = TRUE),
                   toupper(official$building_name), toupper(official$address_label))
wrong[!in_label, building_name := FALSE]
official[, parsed_ok := !Reduce(`|`, wrong)]
official[, wrong_parts := apply(wrong, 1L, function(w) paste(names(parts)[w], collapse = ", "))]

type_words <- unique(c(names(.get_street_type_map()), unname(.get_street_type_map())))
last_word <- sub("^.* ", "", official$street_name)
patterns <- list(
  "every address" = rep(TRUE, nrow(official)),
  "multi-word suburb" = grepl(" ", official$locality_name),
  "hyphenated street" = grepl("-", official$street_name),
  "street named after a street type" = last_word %in% type_words | official$street_name %in% type_words,
  "number with a letter" = grepl("^(?:[^,]*\\s)?[0-9]+[A-Z](?:-[0-9]+[A-Z]?)?\\s", official$address_label, perl = TRUE),
  "range (12-14)" = !is.na(official$number_last),
  "lot without a number" = lot_only & !is.na(official$lot_number),
  "unit or flat" = !is.na(official$flat_number),
  "level" = !is.na(official$level_number),
  "building name" = !is.na(official$building_name) & in_label
)
by_pattern <- rbindlist(lapply(names(patterns), function(k) {
  rows <- patterns[[k]]
  w <- wrong[rows]
  top <- if (nrow(w)) sort(colSums(w), decreasing = TRUE) else integer()
  top <- top[top > 0]
  data.table(pattern = k, addresses = sum(rows),
             parsed_right = round(100 * mean(official$parsed_ok[rows]), 2),
             most_often_wrong = if (length(top)) paste(sprintf("%s (%s)", names(top)[1:min(3, length(top))],
                                                                format(top[1:min(3, length(top))], big.mark = ",")),
                                                       collapse = ", ") else "")
}))
by_part <- data.table(part = names(parts), wrong = colSums(wrong),
                      wrong_pct = round(100 * colMeans(wrong), 3))[order(-wrong)]

cat(sprintf("\nParsing %s labels took %.1f s.\n", format(nrow(official), big.mark = ","), parse_secs))
cat("\nParts read wrongly, by part:\n"); print(by_part)
cat("\nLabels parsed right, by pattern:\n"); print(by_pattern)

# ---- 2. Match each label back ---------------------------------------------
t0 <- proc.time()[["elapsed"]]
m <- gnaf_match(official$address_label, con, cache = FALSE, verbose = FALSE)
match_secs <- proc.time()[["elapsed"]] - t0
top <- m[order(input_id, match_rank)][!duplicated(input_id)]
official[, `:=`(got_pid = top$address_detail_pid, got_label = top$address_label,
                got_basis = top$match_basis, got_action = top$action,
                got_m = .ladder_metres(longitude, latitude, top$longitude, top$latitude))]
# Itself: the same record, one of its alternative names, or its label. Same
# place: another record within 100 m (a unit and its building, or a second
# record of one property). Otherwise a different address.
own <- (top$address_detail_pid == official$address_detail_pid) %in% TRUE |
  (top$principal_pid == official$address_detail_pid) %in% TRUE |
  (top$address_label == official$address_label) %in% TRUE
official[, came_back := own]
official[, outcome := fcase(came_back, "itself",
                            is.na(got_pid), "no match",
                            (got_m <= .LADDER$same_place_m) %in% TRUE, "same place",
                            default = "different address")]

cat(sprintf("\nMatching %s labels back took %.1f s.\n", format(nrow(official), big.mark = ","), match_secs))
cat(sprintf("Came back as themselves: %s of %s (%.3f%%).\n",
            format(sum(official$came_back), big.mark = ","), format(nrow(official), big.mark = ","),
            100 * mean(official$came_back)))
cat("\nWhat came back, by the action given:\n")
print(dcast(official, got_action ~ outcome, fun.aggregate = length, value.var = "address_detail_pid"))
cat("\nAccepted as a different address (these are the ones that matter):\n")
print(official[outcome == "different address" & got_action %in% "accept",
               .(address_label, got_label, got_basis, metres = round(got_m))])
cat("\nCame back as themselves, by pattern:\n")
print(rbindlist(lapply(names(patterns), function(k) data.table(
  pattern = k, addresses = sum(patterns[[k]]),
  came_back_pct = round(100 * mean(official$came_back[patterns[[k]]]), 3)))))

fwrite(official[!(parsed_ok)], file.path(out_dir, "parse_failures.csv"))
fwrite(official[!(came_back)], file.path(out_dir, "match_failures.csv"))
saveRDS(list(by_part = by_part, by_pattern = by_pattern, official = official,
             parse_seconds = parse_secs, match_seconds = match_secs),
        file.path(out_dir, "selftest.rds"))
cat(sprintf("\nFailures written to %s\n", out_dir))
