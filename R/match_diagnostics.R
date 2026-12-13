#' Interpret address completeness and returned-candidate ambiguity
#'
#' Adds diagnostics to [gnaf_match_features()] without changing input rows,
#' scores or ranking. These are descriptions of evidence, not probabilities or
#' an automatic acceptance policy.
#'
#' @param x A `data.table` returned by [gnaf_match()]. Input IDs must identify
#'   one matching call; make them unique before combining calls.
#' @return A copy of `x`, including the features from [gnaf_match_features()],
#'   with the following additional columns:
#'   * `match_completeness`: `complete_address`, `number_range`,
#'     `incomplete_subaddress`, `incomplete_address`, `street_only`,
#'     `approximate_address`, `conflicting_address`, or `unmatched`.
#'   * `returned_candidate_count`: distinct original candidate PIDs per input.
#'     Aliases with different PIDs count separately, even after linked returns.
#'   * `candidate_ambiguity`: `multiple_returned`, `unknown`, or `unmatched`.
#'     One candidate never establishes uniqueness: retrieval and result limits
#'     may have excluded alternatives.
#'   * `acceptance_status`: `review`, `not_assessed`, or `unmatched`.
#'     `not_assessed` requires a separately validated acceptance policy; it is
#'     never an instruction to accept the result automatically.
#'   * `review_reasons`: a list of character vectors describing conflicts,
#'     missing evidence, compatible ranges, approximate text, multiple returned
#'     candidates and unverified search completeness. Unmatched rows contain
#'     `unmatched` only.
#'   * `geocode_description`: meaning of the original candidate's geocode type;
#'     unrecognised or absent codes have an unknown description. This describes
#'     the point's purpose, not its measured accuracy.
#'
#' @details
#' A complete address requires street and locality agreement and a house number
#' or matching lot identifier on both sides. Optional state and postcode may be
#' omitted by the input; supplied values must be present and agree. Missing
#' street types or asymmetric unit, level, suffix or identifier types reduce
#' completeness. Two absent unit identifiers do not establish that a building
#' has no units. Compatible ranges remain distinct from complete point numbers.
#'
#' Structural conflicts take precedence, followed by street-only matches,
#' incomplete subaddresses, incomplete addresses, approximate street/locality
#' text or postcode corrections, and compatible ranges. All applicable reasons
#' remain available independently of that precedence. Raw locality differences
#' include official aliases; these require interpretation, not a fixed penalty.
#'
#' Linked returns use the original `matched_*` fields, including geocode type.
#' Neither identical coordinates nor a shared primary PID merges distinct units.
#' No search is repeated and no external service is contacted.
#' @examples
#' \dontrun{
#' candidates <- gnaf_match(addresses, con, max_results = 5, cache = FALSE)
#' diagnostics <- gnaf_match_diagnostics(candidates)
#' diagnostics[acceptance_status == "review"]
#' }
#' @md
#' @export
gnaf_match_diagnostics <- function(x) {
  out <- gnaf_match_features(x)
  pairs <- data.table::copy(x)
  fields <- sub("^matched_", "", grep("^matched_", names(pairs), value = TRUE))
  for (field in intersect(fields, names(pairs))) {
    data.table::set(pairs, j = field, value = pairs[[paste0("matched_", field)]])
  }
  n <- nrow(out)
  matched <- out$matched %in% TRUE
  flag <- function(name) out[[name]] %in% TRUE
  value <- function(name) .score_identifier_value(.pair_column(pairs, name))
  asymmetric <- function(field) {
    flag(paste0(field, "_input_missing")) != flag(paste0(field, "_candidate_missing"))
  }
  any_flag <- function(names) {
    Reduce(`|`, lapply(names, flag), init = rep(FALSE, n))
  }
  subaddress_missing <- Reduce(`|`, lapply(
    c("flat_number", "level_number", "flat_type", "level_type"), asymmetric),
    init = rep(FALSE, n))
  for (part in c("flat", "level")) {
    type_present <- !flag(paste0(part, "_type_input_missing")) |
      !flag(paste0(part, "_type_candidate_missing"))
    number_missing <- flag(paste0(part, "_number_input_missing")) |
      flag(paste0(part, "_number_candidate_missing"))
    subaddress_missing <- subaddress_missing | (type_present & number_missing)
  }
  number_available <- !flag("number_input_missing") & !flag("number_candidate_missing")
  lot_available <- !flag("lot_number_input_missing") & !flag("lot_number_candidate_missing")
  located <- number_available | lot_available
  core_missing <- any_flag(c("street_name_input_missing", "street_name_candidate_missing",
    "locality_input_missing", "locality_candidate_missing",
    "street_type_input_missing", "street_type_candidate_missing"))
  core_missing <- core_missing | asymmetric("number_suffix") |
    asymmetric("street_suffix") | (!flag("lot_number_input_missing") &
      flag("lot_number_candidate_missing"))
  for (field in c("state", "postcode")) {
    core_missing <- core_missing | (!flag(paste0(field, "_input_missing")) &
      flag(paste0(field, "_candidate_missing")))
  }
  # A supplied house number cannot be silently replaced by lot evidence.
  core_missing <- core_missing | (!flag("number_input_missing") &
    flag("number_candidate_missing"))
  approximate <- any_flag(c("street_name_conflict", "locality_conflict", "postcode_conflict"))
  conflict <- flag("has_identifier_conflict")
  input_end <- .pair_column(pairs, "in_number_last", NA_integer_)
  candidate_end <- .pair_column(pairs, "number_last", NA_integer_)
  candidate_first <- pairs$number_first
  missing_first <- is.na(candidate_first)
  if (any(missing_first)) {
    token <- .candidate_number_token(pairs[missing_first])
    candidate_first[missing_first] <- suppressWarnings(as.integer(sub("[^0-9].*$", "", token)))
  }
  range <- number_available & !flag("number_conflict") &
    ((!is.na(input_end) & input_end != pairs$in_number_first) |
       (!is.na(candidate_end) & candidate_end != candidate_first))
  range[is.na(range)] <- FALSE

  completeness <- rep("complete_address", n)
  completeness[range] <- "number_range"
  completeness[approximate] <- "approximate_address"
  completeness[core_missing] <- "incomplete_address"
  completeness[subaddress_missing] <- "incomplete_subaddress"
  street_present <- !flag("street_name_input_missing") & !flag("street_name_candidate_missing")
  completeness[!located] <- "incomplete_address"
  completeness[!located & street_present] <- "street_only"
  completeness[conflict] <- "conflicting_address"
  completeness[!matched] <- "unmatched"

  # Use candidate PIDs, never coordinates or final primary/principal PIDs.
  identities <- data.table::data.table(input_id = out$input_id,
    pid = pairs$address_detail_pid)
  identities <- unique(identities[matched & !is.na(identities$pid)])
  counts <- identities[, list(returned_candidate_count = .N), by = "input_id"]
  count <- counts$returned_candidate_count[match(out$input_id, counts$input_id)]
  count[is.na(count)] <- 0L
  ambiguity <- as.character(ifelse(!matched, "unmatched",
    ifelse(count > 1L, "multiple_returned", "unknown")))
  status <- as.character(ifelse(!matched, "unmatched", ifelse(
    completeness != "complete_address" | count > 1L, "review", "not_assessed")))
  reason_flags <- list(identifier_conflict = conflict,
    approximate_text_or_postcode = approximate,
    missing_address_evidence = core_missing | !located,
    incomplete_subaddress = subaddress_missing,
    compatible_number_range = range,
    multiple_returned_candidates = count > 1L,
    candidate_search_unverified = rep(TRUE, n))
  reasons <- lapply(seq_len(n), function(i) {
    if (!matched[i]) return("unmatched")
    names(reason_flags)[vapply(reason_flags, function(flag) flag[i], logical(1L))]
  })
  types <- c(PC = "Property centroid", BC = "Building centroid", UC = "Unit centroid",
    PAP = "Property access point", PAPS = "Property access point setback",
    BAP = "Building access point", LB = "Letterbox", DF = "Driveway frontage",
    FC = "Frontage centre", EA = "Emergency access", TGP = "Temporary geocode point")
  description <- unname(types[value("geocode_type")])
  description[is.na(description)] <- "Unknown geocode type"
  description[!matched] <- NA_character_
  data.table::set(out, j = "match_completeness", value = completeness)
  data.table::set(out, j = "returned_candidate_count", value = as.integer(count))
  data.table::set(out, j = "candidate_ambiguity", value = ambiguity)
  data.table::set(out, j = "acceptance_status", value = status)
  data.table::set(out, j = "review_reasons", value = reasons)
  data.table::set(out, j = "geocode_description", value = description)
  out[]
}
