# PLI benchmark: check matching against Queensland's own address list.
#
# The Property Location Index (PLI) is written independently of G-NAF, so it
# tests the matcher in two ways no G-NAF-derived test can:
#
#   * Addresses in both (linked by gnaf_load_pli()): written the PLI's way
#     (its unit codes VLLA, TNHS, DUPL..., property names, spelled-out
#     directions, lot-only addresses), they should find the linked G-NAF
#     address.
#   * Addresses only in the PLI (added by gnaf_load_pli()): G-NAF does not
#     have them, so matching them against a G-NAF-only database must never
#     confidently return some other address. Every "accept" here is a
#     candidate false positive. The distance from the PLI's own point to the
#     returned address helps tell a real look-alike (same spot) from a wrong
#     one.
#
# It needs two copies of one G-NAF database: one as built (`db`), one with the
# PLI loaded (`pli_db`, for the links and the added addresses).
#
#   source("dev/benchmark_pli.R")
#   pb <- run_pli_benchmark(db = "C:/temp/claude_pli/gnaf_only.duckdb",
#                           pli_db = "C:/temp/claude_pli/gnaf_pli.duckdb",
#                           pli_txt = "C:/temp/claude_pli/raw/DP_PROP_LOCATION_INDEX_QLD_20261208.txt")
pkgload::load_all(".", quiet = TRUE)
library(data.table)

# Raw PLI rows joined to what gnaf_load_pli() decided about each: linked to a
# G-NAF address (truth = its principal) or added (truth = none in G-NAF).
pli_truth <- function(pli_db, pli_txt) {
  raw <- fread(pli_txt, sep = "|", colClasses = "character", quote = "",
               encoding = "UTF-8", na.strings = NULL)
  setnames(raw, 1L, "ADDRESS_PID")   # the header starts with a byte-order mark
  con <- gnaf_connect(pli_db, read_only = TRUE)
  on.exit(gnaf_disconnect(con), add = TRUE)
  links <- setDT(DBI::dbGetQuery(con, "
    SELECT l.source_pid, l.link_kind, l.distance_m,
           COALESCE(NULLIF(g.principal_pid, ''), g.address_detail_pid) AS truth,
           g.address_label AS truth_label, g.postcode
    FROM address_source_links l
    JOIN gnaf_addresses g ON g.address_detail_pid = l.address_detail_pid
    -- An added address is linked to itself; it is not in G-NAF.
    WHERE l.source = 'pli' AND l.link_kind <> 'added'"))
  added <- setDT(DBI::dbGetQuery(con, "
    SELECT substr(address_detail_pid, 4) AS source_pid, address_label AS truth_label,
           postcode
    FROM gnaf_addresses WHERE source = 'pli'"))
  links[, set := "linked"]
  added[, `:=`(set = "pli_only", truth = NA_character_, link_kind = NA_character_,
               distance_m = NA_real_)]
  truth <- rbind(links, added, use.names = TRUE)
  out <- raw[truth, on = c(ADDRESS_PID = "source_pid"), nomatch = 0L]
  out[]
}

# The shortest written form of each street type ("ST" for STREET).
.pli_short_type <- local({
  short <- NULL
  function(type) {
    if (is.null(short)) {
      st <- .get_street_type_map()
      short <<- tapply(names(st), st, function(v) v[which.min(nchar(v))])
    }
    out <- unname(short[type])
    ifelse(is.na(out) | type == "", type, out)
  }
})

# Every written version of each PLI address, one row per (address, case).
pli_inputs <- function(s) {
  nz <- function(x) !is.na(x) & nzchar(x)
  sp <- function(...) gsub("\\s+", " ", trimws(paste(...)))
  loc <- trimws(sub("\\s*\\(.*\\)\\s*$", "", s$LOCALITY))
  pc <- sprintf("%04d", as.integer(s$postcode))
  type <- ifelse(s$STREET_TYPE %in% c("XXX", ""), "", s$STREET_TYPE)
  sfx <- s$STREET_SUFFIX
  street <- sp(s$STREET_NAME, type, sfx)
  street_short <- sp(s$STREET_NAME, .pli_short_type(type), sfx)
  street_notype <- sp(s$STREET_NAME, sfx)
  lot_ok <- nz(s$LOT) & !s$LOT %in% c("0", "9999")
  has_num <- nz(s$STREET_NO_1)
  num <- ifelse(has_num, paste0(s$STREET_NO_1, s$STREET_NO_1_SUFFIX,
    ifelse(nz(s$STREET_NO_2), paste0("-", s$STREET_NO_2, s$STREET_NO_2_SUFFIX), "")),
    ifelse(lot_ok, paste0("LOT ", s$LOT), ""))
  num_spaced <- ifelse(has_num & nz(s$STREET_NO_1_SUFFIX) & !nz(s$STREET_NO_2),
    paste0(s$STREET_NO_1, " ", s$STREET_NO_1_SUFFIX), NA_character_)
  unit <- paste0(s$UNIT_NUMBER, s$UNIT_SUFFIX)
  has_unit <- nz(s$UNIT_NUMBER)
  # The PLI's own unit code, as a system fed from the PLI would print it.
  unit_word <- ifelse(has_unit, sp(s$UNIT_TYPE, unit), "")
  line <- sp(unit_word, num, street)
  line_slash <- ifelse(has_unit & has_num, sp(paste0(unit, "/", num), street_short), NA)
  prop <- ifelse(nz(s$PROPERTY_NAME), s$PROPERTY_NAME, NA)

  cases <- list(
    pli_words      = paste0(line, ", ", loc, " QLD ", pc),
    slash_short    = ifelse(is.na(line_slash), paste0(sp(unit_word, num, street_short), " ", loc, " ", pc),
                            paste0(line_slash, " ", loc, " ", pc)),
    no_postcode    = paste0(line, ", ", loc, " QLD"),
    no_locality    = paste0(line, ", QLD ", pc),
    no_street_type = ifelse(type == "", NA, paste0(sp(unit_word, num, street_notype), ", ", loc, " QLD ", pc)),
    property_first = ifelse(is.na(prop), NA, paste0(prop, ", ", line, ", ", loc, " QLD ", pc)),
    suffix_spaced  = ifelse(is.na(num_spaced), NA,
                            paste0(sp(unit_word, num_spaced, street), ", ", loc, " QLD ", pc)),
    lower_case     = tolower(paste0(line, " ", loc, " qld ", pc))
  )
  out <- rbindlist(lapply(names(cases), function(k) data.table(
    case = k, set = s$set, pli_pid = s$ADDRESS_PID, status = s$ADDRESS_STATUS,
    pli_parcel = paste0(s$LOT, "/", s$PLAN),
    unit_type = s$UNIT_TYPE, truth = s$truth, truth_label = s$truth_label,
    link_kind = s$link_kind, pli_lat = as.numeric(s$LATITUDE),
    pli_lon = as.numeric(s$LONGITUDE), input = cases[[k]])))
  out <- out[!is.na(input) & !grepl("^\\s*,", input)]
  out[, input := gsub("\\s+", " ", trimws(input))]
  out[]
}

# Sample: every PLI-only address, and `n_linked` linked ones (a third with a
# unit, so the PLI's unit codes are well covered).
pli_sample <- function(truth, n_linked = 20000L, seed = 1L) {
  set.seed(seed)
  lk <- truth[set == "linked"]
  u <- lk[nzchar(UNIT_NUMBER)]
  nu <- lk[!nzchar(UNIT_NUMBER)]
  n_u <- min(nrow(u), n_linked %/% 3L)
  rbind(truth[set == "pli_only"], u[sample.int(.N, n_u)],
        nu[sample.int(.N, min(.N, n_linked - n_u))])
}

run_pli_benchmark <- function(db, pli_db, pli_txt, n_linked = 20000L, seed = 1L,
                              match_args = list(), save = NULL, truth = NULL) {
  if (is.null(truth)) truth <- pli_truth(pli_db, pli_txt)
  inputs <- pli_inputs(pli_sample(truth, n_linked, seed))
  con <- gnaf_connect(db, read_only = TRUE)
  on.exit(gnaf_disconnect(con), add = TRUE)
  args <- utils::modifyList(list(cache = FALSE, verbose = FALSE), match_args)
  elapsed <- system.time(res <- do.call(gnaf_match, c(list(inputs$input, con), args)))[["elapsed"]]
  top <- res[match_rank %in% 1L | !matched][!duplicated(input_id)]
  setorder(top, input_id)
  inputs[, `:=`(matched = top$matched, pid = top$address_detail_pid,
                principal = fifelse(is.na(top$principal_pid) | top$principal_pid == "",
                                    top$address_detail_pid, top$principal_pid),
                label = top$address_label, basis = top$match_basis,
                level = top$match_level, confidence = top$confidence,
                match_status = top$status, action = top$action,
                codes = top$match_codes, reason = top$action_reason, parcel = top$legal_parcel_id,
                dist_m = sqrt(((top$longitude - pli_lon) * 111320 *
                                 cos(pli_lat * pi / 180))^2 +
                                ((top$latitude - pli_lat) * 110574)^2))]
  same <- function(x) gsub("\\s*-\\s*", "-", gsub("\\bSAINT\\b", "ST", gsub("\\bMOUNT\\b", "MT", x)))
  inputs[, correct := set == "linked" & matched %in% TRUE &
           (principal == truth | (!is.na(label) & same(label) == same(truth_label)))]
  # A PLI-only address matched on its own lot/plan, close to the PLI's point,
  # is the same property described differently (G-NAF has it after all). One
  # matched far away on another parcel is a different property: a false
  # positive. Anything else is left undecided.
  inputs[set == "pli_only" & matched %in% TRUE, correct :=
           !is.na(parcel) & parcel == pli_parcel & dist_m <= 100]
  inputs[, wrong := matched %in% TRUE & !correct &
           (set == "linked" | (dist_m > 100 & (is.na(parcel) | parcel != pli_parcel)))]
  inputs[, accepted := action %in% "accept"]
  summarise <- function(d) d[, .(n = .N,
    correct = round(mean(correct), 4),
    accepted = round(mean(accepted), 4),
    wrong_accepted = sum(accepted & wrong),
    wrong_review = sum(!accepted & wrong),
    wrong_deterministic = sum(accepted & basis %in% c("exact_components", "deterministic") & wrong)),
    by = .(set, case)]
  by_case <- summarise(inputs)
  cat(sprintf("%d inputs in %.1f s\n", nrow(inputs), elapsed))
  print(by_case)
  out <- list(by_case = by_case, rows = inputs, seconds = elapsed)
  if (!is.null(save)) saveRDS(out, save)
  invisible(out)
}

if (!interactive() && sys.nframe() == 0L) {
  pb <- run_pli_benchmark(
    db = Sys.getenv("GNAFR_PLI_DB", "C:/temp/claude_pli/gnaf_only.duckdb"),
    pli_db = Sys.getenv("GNAFR_PLI_PLIDB", "C:/temp/claude_pli/gnaf_pli.duckdb"),
    pli_txt = Sys.getenv("GNAFR_PLI_TXT",
      "C:/temp/claude_pli/raw/DP_PROP_LOCATION_INDEX_QLD_20261208.txt"),
    n_linked = as.integer(Sys.getenv("GNAFR_PLI_N", "20000")),
    save = if (nzchar(Sys.getenv("GNAFR_PLI_SAVE"))) Sys.getenv("GNAFR_PLI_SAVE") else NULL)
}
