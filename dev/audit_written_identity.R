# From the repository root:
# source("dev/audit_written_identity.R")
# audit_written_identity("C:/temp/gnafx.duckdb")
# Omit the database to run just the competing-record fixtures.
pkgload::load_all(".", quiet = TRUE)
library(data.table)

audit_written_identity <- function(db = NULL, seed = 20261216L, n = 100L) {
  fixture <- gnaf_connect(":memory:", threads = 2L)
  on.exit(gnaf_disconnect(fixture), add = TRUE)
  gnaf_init(fixture)
  ref <- data.table(
    address_detail_pid = c("BASE", "UNIT3", "UNIT3A", "UNIT25", "LEVEL3", "HOUSE25A", "LOT7A"),
    address_label = c("25 SMITH STREET", "UNIT 3 25 SMITH STREET", "UNIT 3A 25 SMITH STREET",
      "UNIT 25 25 SMITH STREET", "LEVEL 3 25 SMITH STREET", "25A SMITH STREET", "26 SMITH STREET"),
    flat_number = c(NA, "3", "3A", "25", NA, NA, NA), level_number = c(NA, NA, NA, NA, "3", NA, NA),
    number_first = c(rep(25L, 6L), 26L), lot_number = c(rep("7", 6L), "7A"),
    legal_parcel_id = c(rep("7/SP25", 6L), "7A/SP25"), street_name = "SMITH", street_type = "STREET",
    locality_name = "KEPERRA", state = "QLD", postcode = 4054L, longitude = 153, latitude = -27, source = "gnaf")
  ref[, `:=`(address_label = paste0(address_label, ", KEPERRA QLD 4054"),
    flat_type = fifelse(is.na(flat_number), NA_character_, "UNIT"),
    level_type = fifelse(is.na(level_number), NA_character_, "LEVEL"))]
  DBI::dbAppendTable(fixture, "gnaf_addresses", as.data.frame(ref))
  gnaf_rebuild_locality_index(fixture)
  gnaf_rebuild_det_keys(fixture)
  gnaf_rebuild_exact_index(fixture)

  cases <- rbindlist(list(
    data.table(input = c("25 Smith St", "25A Smith St", "3/25 Smith St", "Unit 3A 25 Smith St",
      "Unit #25 25 Smith St", "Level 3 25 Smith St", "Lot 7/SP25, 25 Smith St", "Lot 7A, 26 Smith St"),
      expected_pid = c("BASE", "HOUSE25A", "UNIT3", "UNIT3A", "UNIT25", "LEVEL3", "BASE", "LOT7A")),
    data.table(input = c("25 Smith St #3", "25 Smith St, #3", "25 Smith St (#25)",
      "Lot 7/RP25, 25 Smith St", "Lot 7/RP25. 25 Smith St", "Lot 7/RP25; 25 Smith St",
      "(Lot 7/RP25), 25 Smith St", "Lot 7/RP25: 25 Smith St", "Lot 7\\RP25, 25 Smith St",
      "Lot 7\u2215RP25, 25 Smith St", "Lot 7/ZZ25, 25 Smith St", "Lot 7\uFF0FRP25, 25 Smith St",
      "Lot 7A, 25 Smith St", "Lot A7, 25 Smith St", "Unit A 25 Smith St", "A/25 Smith St"),
      expected_pid = NA_character_),
    data.table(input = c("25 Smith St, 3rd Floor", "25 Smith St (Third Floor)"), expected_pid = "LEVEL3"),
    data.table(input = c(NA_character_, "987654 Unrecorded Street"), expected_pid = NA_character_)))
  cases <- rbind(copy(cases)[, has_postcode := TRUE], cases[, has_postcode := FALSE])
  input <- with(cases, fifelse(is.na(input), NA_character_,
    paste(input, fifelse(has_postcode, "Keperra QLD 4054", "Keperra QLD"), sep = ", ")))
  out <- gnaf_match(input, fixture,
    cache = FALSE, verbose = FALSE)[match(seq_len(nrow(cases)), input_id)]
  obs <- cbind(cases, out[, .(address_detail_pid, in_flat_number, in_level_number, in_lot_number,
    in_street_name, action, action_reason)])
  obs[, passed := fifelse(is.na(expected_pid), !(action %in% c("accept", "accept_with_changes")),
    address_detail_pid == expected_pid & action %in% "accept")]
  obs[is.na(passed), passed := FALSE]
  print(obs, nrows = nrow(obs))
  if (is.null(db)) return(invisible(list(fixtures = obs)))

  con <- gnaf_connect(db, read_only = TRUE, threads = 2L)
  on.exit(gnaf_disconnect(con), add = TRUE)
  rows <- setDT(DBI::dbGetQuery(con, sprintf("
    SELECT address_detail_pid, address_label, legal_parcel_id,
      number_first = TRY_CAST(regexp_extract(legal_parcel_id, '[0-9]+$', 0) AS INTEGER) AS shares_number
    FROM gnaf_addresses WHERE source = 'gnaf' AND state = 'QLD' AND alias_type IS NULL
      AND flat_number IS NULL AND level_number IS NULL AND postcode IS NOT NULL AND number_first IS NOT NULL
      AND regexp_full_match(legal_parcel_id, '[0-9]+/(SP|RP)[0-9]+')
      AND regexp_matches(address_label, '^[0-9]+[A-Z]? [A-Z]')
    ORDER BY shares_number DESC, hash(address_detail_pid || '%d'), address_detail_pid LIMIT %d", seed, n)))
  stopifnot(nrow(rows) == n)
  wrong <- paste0(sub("/.*$", "", rows$legal_parcel_id),
    fifelse(grepl("/SP", rows$legal_parcel_id, fixed = TRUE), "/RP", "/SP"),
    sub("^.*/[A-Z]+", "", rows$legal_parcel_id))
  address <- function(case, input) data.table(case, input, truth = rows$address_detail_pid)
  probes <- rbindlist(list(address("unmodified", rows$address_label),
    address("matching_plan", paste0("Lot ", rows$legal_parcel_id, ", ", rows$address_label)),
    address("wrong_plan", paste0("Lot ", wrong, ", ", rows$address_label)),
    address("wrong_plan_period", paste0("Lot ", wrong, ". ", rows$address_label)),
    address("wrong_plan_semicolon", paste0("Lot ", wrong, "; ", rows$address_label)),
    address("wrong_plan_parentheses", paste0("(Lot ", wrong, "), ", rows$address_label)),
    address("wrong_lot_with_suffix", paste0("Lot ", sub("/.*$", "", rows$legal_parcel_id), "A, ", rows$address_label)),
    address("letter_only_unit", paste0("Unit A ", rows$address_label))))
  result <- gnaf_match(probes$input, con, cache = FALSE, verbose = FALSE)[match(seq_len(nrow(probes)), input_id)]
  result[, `:=`(case = probes$case, truth = probes$truth)]
  counts <- result[, .(inputs = .N, exact_pid = sum(truth == address_detail_pid, na.rm = TRUE),
    alias_of_truth = sum(truth == principal_pid & truth != address_detail_pid, na.rm = TRUE),
    accept = sum(action %in% "accept"), accept_with_changes = sum(action %in% "accept_with_changes"),
    review = sum(action %in% "review"), unmatched = sum(is.na(address_detail_pid)),
    plan_reason = sum(grepl("lot and plan", action_reason, fixed = TRUE))), by = case]
  message(sum(rows$shares_number), " sampled records share their house number with their plan number")
  print(counts)
  invisible(list(fixtures = obs, sampled_counts = counts))
}
