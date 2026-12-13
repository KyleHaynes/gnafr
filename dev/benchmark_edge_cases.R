# Edge-case benchmark: how matching copes with the ways people write addresses.
#
# Samples real principal addresses from a database, writes each one in many
# ways (state left out, postcode left out, no street type, no commas, unit
# written "2/5", ...), matches every version, and reports per case how many
# came back right, wrong, or unmatched. A wrong match is the costly outcome,
# so `wrong` and `wrong_accepted` (wrong and scored 95+) matter most.
#
# Run from the repository root:
#
#   source("dev/benchmark_edge_cases.R")
#   ec <- run_edge_case_benchmark(n = 2000, db = "C:/temp/test3d.duckdb")
#
# Or: GNAFR_EC_N=2000 GNAFR_EC_DB=... Rscript dev/benchmark_edge_cases.R
pkgload::load_all(".", quiet = TRUE)
library(data.table)

# Sample principal street addresses (seeded), a third of them with a unit.
edge_case_sample <- function(con, n = 2000L, seed = 1L) {
  base <- "FROM gnaf_addresses WHERE alias_type IS NULL AND source = 'gnaf'
    AND number_first IS NOT NULL AND street_type IS NOT NULL
    AND locality_name IS NOT NULL AND postcode IS NOT NULL"
  pick <- function(extra, k) setDT(DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM (SELECT * %s %s ORDER BY hash(address_detail_pid || '%d')) LIMIT %d",
    base, extra, seed, k)))
  n_unit <- n %/% 3L
  rbind(pick("AND flat_number IS NOT NULL", n_unit),
        pick("AND flat_number IS NULL", n - n_unit))
}

.ec_short_type <- local({
  short <- NULL
  function(type) {
    if (is.null(short)) {
      st <- .get_street_type_map()
      short <<- tapply(names(st), st, function(v) v[which.min(nchar(v))])
    }
    out <- unname(short[type])
    ifelse(is.na(out), type, out)
  }
})

# Every written version of each sampled address, one row per (address, case).
edge_case_inputs <- function(s) {
  # The address line is the label before the locality; drop any building name.
  line <- sub(",[^,]*$", "", s$address_label)
  has_bn <- !is.na(s$building_name) & startsWith(line, paste0(s$building_name, " "))
  line[has_bn] <- substring(line[has_bn], nchar(s$building_name[has_bn]) + 2L)
  sfx <- ifelse(is.na(s$street_suffix), "", paste0(" ", s$street_suffix))
  type_tail <- paste0(" ", s$street_type, sfx, "$")
  line_notype <- mapply(function(l, p, sx) sub(p, sx, l), line, type_tail, sfx, USE.NAMES = FALSE)
  line_short <- mapply(function(l, p, t, sx) sub(p, paste0(" ", t, ".", sx), l),
    line, type_tail, .ec_short_type(s$street_type), sfx, USE.NAMES = FALSE)
  loc <- s$locality_name; st <- s$state; pc <- s$postcode
  num_part <- ifelse(is.na(s$number_last), s$number_first,
                     paste0(s$number_first, "-", s$number_last))
  unit <- !is.na(s$flat_number)
  unit_prefix <- paste0(s$flat_type, " ", s$flat_number, " ")
  # "UNIT 2 66 SMITH ST" -> "2/66 SMITH ST" (only when the line starts that way).
  line_slash <- ifelse(unit & startsWith(line, unit_prefix),
    paste0(s$flat_number, "/", substring(line, nchar(unit_prefix) + 1L)), NA_character_)
  line_u <- ifelse(unit & s$flat_type == "UNIT" & startsWith(line, unit_prefix),
    paste0("U", s$flat_number, " ", substring(line, nchar(unit_prefix) + 1L)), NA_character_)
  loc_abbrev <- sub("^MOUNT ", "MT ", sub("^SAINT ", "ST ", loc))
  loc_abbrev[loc_abbrev == loc] <- NA_character_
  loc_typo <- vapply(loc, function(x) {
    w <- strsplit(x, " ", fixed = TRUE)[[1L]]
    i <- which.max(nchar(w))
    if (nchar(w[i]) < 5L) return(NA_character_)
    w[i] <- paste0(substr(w[i], 1L, 2L), substr(w[i], 4L, 4L), substr(w[i], 3L, 3L),
                   substring(w[i], 5L))
    paste(w, collapse = " ")
  }, "", USE.NAMES = FALSE)
  suffix_spaced <- mapply(function(l, n) {
    p <- paste0("\\b(", n, ")([A-Z])\\b")
    if (grepl(p, l)) sub(p, "\\1 \\2", l) else NA_character_
  }, line, s$number_first, USE.NAMES = FALSE)

  cases <- list(
    full                       = paste0(line, ", ", loc, " ", st, " ", pc),
    no_state                   = paste0(line, ", ", loc, " ", pc),
    no_postcode                = paste0(line, ", ", loc, " ", st),
    no_state_postcode          = paste0(line, ", ", loc),
    no_locality                = paste0(line, ", ", st, " ", pc),
    postcode_only              = paste0(line, " ", pc),
    street_and_state_only      = paste0(line, ", ", st),
    no_street_type             = paste0(line_notype, ", ", loc, " ", st, " ", pc),
    no_street_type_no_commas   = paste0(line_notype, " ", loc, " ", st, " ", pc),
    no_street_type_no_postcode = paste0(line_notype, ", ", loc, " ", st),
    no_street_type_no_locality = paste0(line_notype, ", ", st, " ", pc),
    no_commas                  = paste0(line, " ", loc, " ", st, " ", pc),
    no_commas_locality_only    = paste0(line, " ", loc),
    state_in_full              = paste0(line, ", ", loc, ", QUEENSLAND, ", pc),
    postcode_before_state      = paste0(line, ", ", loc, " ", pc, " ", st),
    street_type_dotted         = paste0(line_short, ", ", loc, " ", st, " ", pc),
    unit_slash                 = ifelse(is.na(line_slash), NA, paste0(line_slash, ", ", loc, " ", st, " ", pc)),
    unit_u_prefix              = ifelse(is.na(line_u), NA, paste0(line_u, " ", loc, " ", pc)),
    lower_case_punctuation     = tolower(paste0(line, ",, ", loc, ". ", st, " ", pc, ".")),
    locality_mt_st             = ifelse(is.na(loc_abbrev), NA, paste0(line, ", ", loc_abbrev, " ", st, " ", pc)),
    locality_typo_no_postcode  = ifelse(is.na(loc_typo), NA, paste0(line, ", ", loc_typo, " ", st)),
    number_suffix_spaced       = ifelse(is.na(suffix_spaced), NA, paste0(suffix_spaced, ", ", loc, " ", st, " ", pc)),
    care_of_line               = paste0("C/- J SMITH, ", line, ", ", loc, " ", st, " ", pc),
    placeholder_xxx            = paste0("XXX, ", line, ", ", loc, " ", st, " ", pc)
  )
  out <- rbindlist(lapply(names(cases), function(k) data.table(
    case = k, truth = s$address_detail_pid, truth_label = s$address_label,
    unit = unit, input = cases[[k]])))
  out <- out[!is.na(input)]
  out[, input := gsub("\\s+", " ", trimws(input))]
  out[]
}

run_edge_case_benchmark <- function(n = 2000L, db = "C:/temp/test3d.duckdb",
                                    match_args = list(), seed = 1L, save = NULL) {
  con <- gnaf_connect(db, read_only = TRUE)
  on.exit(gnaf_disconnect(con), add = TRUE)
  inputs <- edge_case_inputs(edge_case_sample(con, n, seed))
  args <- utils::modifyList(list(cache = FALSE, verbose = FALSE), match_args)
  elapsed <- system.time(res <- do.call(gnaf_match, c(list(inputs$input, con), args)))[["elapsed"]]
  top <- res[match_rank %in% 1L | !matched][!duplicated(input_id)]
  setorder(top, input_id)
  inputs[, `:=`(matched = top$matched, pid = top$address_detail_pid,
                principal = top$principal_pid, label = top$address_label,
                basis = top$match_basis,
                score = if ("confidence" %in% names(top)) top$confidence else top$total_score,
                status = if ("status" %in% names(top)) top$status else NA_character_,
                action = if ("action" %in% names(top)) top$action else NA_character_)]
  # G-NAF holds some addresses twice under labels that differ only by
  # SAINT/ST or MOUNT/MT; no input can tell those apart.
  same <- function(x) gsub("\\bSAINT\\b", "ST", gsub("\\bMOUNT\\b", "MT", x))
  inputs[, correct := matched & (pid == truth | (!is.na(principal) & principal == truth) |
                                 (!is.na(label) & same(label) == same(truth_label)))]
  inputs[is.na(correct), correct := FALSE]
  # Accepted: the ladder's action says so, or (legacy) a score of 95 or more.
  inputs[, accepted := if (all(is.na(action))) score >= 95 else action == "accept"]
  by_case <- inputs[, .(n = .N,
    correct = round(mean(correct), 4),
    wrong = sum(matched & !correct),
    unmatched = sum(!matched),
    wrong_accepted = sum(matched & !correct & accepted, na.rm = TRUE),
    accepted = round(mean(accepted %in% TRUE), 4),
    tied_or_ambiguous = sum(status %in% c("tied", "ambiguous"))), by = case]
  by_case[, order := match(case, unique(inputs$case))]
  setorder(by_case, order)[, order := NULL]
  cat(sprintf("%d inputs from %d addresses in %.1f s\n", nrow(inputs), n, elapsed))
  print(by_case)
  out <- list(by_case = by_case, rows = inputs, seconds = elapsed)
  if (!is.null(save)) saveRDS(out, save)
  invisible(out)
}

if (!interactive() && sys.nframe() == 0L) {
  n <- Sys.getenv("GNAFR_EC_N", "2000")
  scoring <- Sys.getenv("GNAFR_EC_SCORING", "")
  ec <- run_edge_case_benchmark(
    n = as.integer(n),
    db = Sys.getenv("GNAFR_EC_DB", "C:/temp/test3d.duckdb"),
    match_args = if (nzchar(scoring)) list(scoring = scoring) else list(),
    save = if (nzchar(Sys.getenv("GNAFR_EC_SAVE", ""))) Sys.getenv("GNAFR_EC_SAVE") else NULL)
}
