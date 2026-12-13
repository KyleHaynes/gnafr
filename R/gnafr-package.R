#' gnafr: Australian Address Matching Using GNAF
#'
#' Fast, fuzzy Australian address matching against the Geocoded National
#' Address File (GNAF). Supports bulk lookup (100k+), a confidence scoring
#' algorithm, DuckDB-backed storage, and custom address additions.
#'
#' Loading the package prints the function index below as a tree. Silence it
#' with \code{options(gnafr.verbose = FALSE)} before \code{\link[base]{library}},
#' or wrap the call in \code{\link[base]{suppressPackageStartupMessages}}.
#'
#' @eval .index_roxygen()
#'
#' @docType package
#' @name gnafr-package
#' @import data.table
#' @importFrom cli cli_alert_danger cli_alert_info cli_alert_success cli_alert_warning cli_h1 cli_li cli_text col_blue col_cyan col_green col_grey col_magenta col_yellow combine_ansi_styles is_utf8_output style_bold
#' @importFrom DBI dbConnect dbDisconnect dbExecute dbExistsTable dbGetQuery dbWriteTable
#' @importFrom duckdb duckdb duckdb_register duckdb_unregister
#' @importFrom stringdist stringdist
"_PACKAGE"

utils::globalVariables(c(
  ".", ".address_key", ".identity_count", ".identity_rank", "address_detail_pid",
  "address_label", "alt_postcode", "best_score", "candidate_count",
  "comparison", "complete", "date_created", "flat_number", "has_diff", "i.input_id",
  "i.principal_address_label", "i.principal_longitude", "i.principal_latitude",
  "i.principal_locality_name", "i.principal_postcode",
  "in_building_name", "in_flat_number", "in_flat_type", "in_locality",
  "in_number_first", "in_number_last", "in_postcode", "in_state",
  "in_street_name", "in_street_type", "input_id", "input_raw",
  "input_standardised", "jaccard_score", "jarowinkler_score", "lbl_key",
  "left", "locality_id", "match_input_id", "match_rank", "match_status", "match_basis", "matched",
  "number_first", "number_last", "perturbations", "postcode",
  "retained_count", "right", "score_flat", "score_number",
  "score_postcode", "score_street_name", "score_street_type",
  "score_suburb", "simulated_address", "street_type", "text_similarity",
  "total_score", "at", "component", "diff", "flagged", "levenshtein_score",
  "scope", "score",
  # data.table columns referenced unquoted in newer code paths: the exact-label
  # index and its street-type overlay, the postcode-identity search, the PLI
  # loader's coordinate conversion and summary, and sample_gnaf()'s table list.
  "address_pid", "alias_type", "i.effective_name", "i.effective_type",
  "in_street_suffix", "lat", "lat2020", "locality_name", "lon", "lon2020",
  "n", "number_distance", "pct", "perfect_matches", "principal_pid",
  "remainder", "street_name", "table_name", "uq_id",
  "row", "id", "candidate", "lot", "plan", "known", "verified"
))
