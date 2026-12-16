#' Match a vector of address strings against the GNAF database
#'
#' Uses an exact-identity search alongside five fuzzy retrieval paths:
#' \enumerate{
#'   \item \strong{Postcode path} - primary, blocks on the parsed postcode.
#'   \item \strong{State path} - for inputs with no parseable postcode.
#'   \item \strong{Locality fallback} - for inputs whose best postcode result is
#'         weak (score below \code{fallback_threshold}). Uses DuckDB's built-in
#'         \code{jaro_winkler_similarity} to find the correct postcode from the
#'         parsed suburb name, then re-scores. Handles wrong or missing postcodes.
#'   \item \strong{Street-number-relaxed fallback} - for inputs whose best result
#'         so far is weak specifically because of a poor or absent number match
#'         (score below \code{fallback_threshold} with a near-zero number score,
#'         or no result at all). Every path above blocks candidates on the
#'         parsed number before street name is ever scored, so a real row on the
#'         correct street at a *different* number is invisible to them no matter
#'         how strong the rest of the match would be. This path drops the number
#'         constraint and joins on street name instead, letting the correct
#'         street (with an honestly low number score) compete on its merits
#'         against whatever else happened to satisfy the number filter.
#'   \item \strong{Street-only fallback} - optional; fires for inputs that are
#'         still unmatched after all other paths. Matches against street-level
#'         aliases built by \code{gnaf_build_street_aliases}. Useful when a
#'         specific street number is absent from GNAF but the street itself
#'         exists and \code{street_number_fallback} was disabled or didn't find it
#'         (e.g. the street name itself needs fuzzy resolution).
#' }
#'
#' Inputs that already read like GNAF labels skip all of this. When the database
#' has an exact-label index (built by \code{\link{gnaf_load}},
#' \code{\link{gnaf_load_psv}} or \code{\link{gnaf_rebuild_exact_index}}), each
#' input is first reduced to a key (upper case, commas and full stops removed,
#' whitespace collapsed) and looked up directly. An input that names exactly one
#' principal address, by its label or by a common written variant of it (a
#' shortened flat word or street type, \code{5/12} unit notation, or no state),
#' is matched on the spot: it is not parsed, standardised or scored, and is
#' returned with every component at full weight and
#' \code{match_basis = "exact_components"}. On large batches of clean addresses
#' this is many times faster than the full pipeline. See Details.
#'
#' Parsed inputs then go through deterministic keys (built by the loaders or
#' \code{\link{gnaf_rebuild_det_keys}}): when the components name exactly one
#' address, allowing one wrong or missing postcode, locality or street type, the
#' input is answered without fuzzy scoring. Anything ambiguous goes on to the
#' scorer.
#'
#' @param con DBI connection from \code{gnaf_connect}.
#' @param addresses Character vector of address strings. May be
#'   \code{NULL} when \code{address_detail_pid} is supplied, and individual
#'   elements may be \code{NA} for rows that carry a PID instead.
#' @param address_detail_pid Optional character vector of known GNAF
#'   \code{address_detail_pid} values, either length 1 or the same length as
#'   \code{addresses}. Each non-\code{NA} entry is resolved
#'   \emph{deterministically} by a direct primary-key lookup: that row is
#'   returned as the match with every component at full weight,
#'   \code{match_basis = "address_detail_pid"}, and no parsing, scoring, cache
#'   consultation, \code{min_score} or alias filtering. Exactly one row is
#'   returned per resolved PID, whatever \code{max_results} says. Derived alias PIDs
#'   (\code{<pid>_LA<n>}, \code{<pid>_SA<n>}, \code{SO_<hash>}) resolve too.
#'   A PID that is not in the database does not match: if an address string was
#'   also supplied for that row it falls through to the normal pipeline, and
#'   otherwise - or if that fallback also finds nothing - the row is returned
#'   unmatched with \code{match_status = "pid_not_found"}.
#' @param max_results Maximum number of matches to return per input.
#' @param min_score Minimum score (0-100) to include in results:
#'   \code{confidence} under ladder scoring, \code{total_score} under legacy.
#' @param include_custom Include custom addresses in matching.
#' @param include_aliases If \code{FALSE}, a friendly shortcut for excluding
#'   every alias/synonym row (locality, street, address and street-only
#'   aliases) from matching — equivalent to \code{alias_types = NA}. Default
#'   \code{TRUE}. Cannot be combined with an explicit \code{alias_types}
#'   (throws an error) — use \code{alias_types} directly for finer control.
#' @param alias_types Character vector of \code{alias_type} values to include
#'   in matching. Use \code{NA} to include core GNAF rows (where
#'   \code{alias_type} is \code{NULL}). Default \code{NULL} matches all rows
#'   regardless of alias type or match strength; aliases compete with core
#'   addresses before ranking. Example: \code{c(NA, "street_only")} restricts
#'   to core addresses and street-level aliases only.
#' @param resolve_principal If \code{TRUE}, results that are an alias
#'   (\code{alias_type} is not \code{NA} and \code{principal_pid} is set) get
#'   extra \code{principal_address_label}, \code{principal_longitude},
#'   \code{principal_latitude}, \code{principal_locality_name} and
#'   \code{principal_postcode} columns, resolved from the real/canonical GNAF
#'   record the alias was derived from. \code{NA} for non-alias rows and for
#'   aliases with no \code{principal_pid} (e.g. \code{street_only}). Default
#'   \code{FALSE}.
#' @param return_principal If \code{TRUE}, replace an alias match's address
#'   fields with the full non-alias record linked by \code{principal_pid}.
#'   Default \code{FALSE}. Unlike \code{resolve_principal}, this changes the
#'   returned \code{address_detail_pid}, label, components and coordinates.
#' @param return_primary If \code{TRUE}, replace a secondary match's address
#'   fields with the full primary record linked by \code{primary_pid}.
#'   Default \code{FALSE}. When both return options are enabled, resolve the
#'   principal first, then its primary address. Both options apply regardless
#'   of match strength or \code{fallback_threshold}.
#' @param geographies Registered geography names, e.g. \code{"sa2_2021"}, or \code{TRUE}
#'   for all available layers. Default \code{NULL} adds none. Attributes are appended
#'   for the final returned PID/source, after principal/primary resolution.
#'   Missing assignments remain \code{NA}; match order, ranks and scores are retained.
#'   See \code{\link{gnaf_list_geographies}}, \code{\link{gnaf_add_geography}} and
#'   \code{\link{gnaf_join_geographies}}. Column-name collisions are errors.
#' @param locality_fallback If \code{TRUE} (default), re-searches by locality
#'   name for unmatched inputs and results below \code{fallback_threshold}
#'   whose locality component is weak. Also searches exact locality names across
#'   postcodes for otherwise exact addresses, independently of scores and
#'   \code{fallback_threshold}.
#' @param street_number_fallback If \code{TRUE} (default), re-searches by
#'   street name (dropping the number-based candidate filter every other path
#'   uses) for unmatched inputs and results below \code{fallback_threshold}
#'   whose number component is weak - i.e. the parsed street exists, just not
#'   at the requested number. See Details.
#' @param street_only_fallback If \code{TRUE}, inputs still unmatched after all
#'   other paths are re-matched against street-level aliases
#'   (\code{alias_type = "street_only"}) in \code{gnaf_addresses}. Requires
#'   \code{gnaf_build_street_aliases} to have been run first. Default
#'   \code{FALSE}.
#' @param fallback_threshold Total score at or below which a weak-locality
#'   result is eligible for locality fallback. Default 90: a clean correct
#'   match typically scores 95+, whereas a result at or below 90 has a real
#'   discrepancy in its suburb, street, number or unit. 90 leaves enough margin
#'   to let the locality scan (which discovers the right postcode from the
#'   suburb name regardless of how far off the stated one is) find the true
#'   candidate, without firing for genuinely good matches.
#' @param weights Named list of score weights. Defaults to postcode = 12,
#'   suburb = 12, street_name = 16, street_type = 10, number = 30, flat = 20.
#'   Weights must sum to 100.
#' @details Street numbers compare both range endpoints: exact intervals earn
#'   full number weight, a candidate containing the input earns 70%, a candidate
#'   contained by the input earns 50%, and partial overlap earns 30%. Number
#'   suffixes are checked immediately before the candidate street in its label,
#'   including labels with unit, level or building prefixes.
#'   An explicit street number takes precedence over a lot number in both
#'   candidate retrieval and number scoring. Lots are used for this purpose only
#'   when the input has no street number. Use [gnaf_match_features()] to inspect
#'   lot agreement separately, alongside other conflicts and missing evidence.
#'
#'   A house number or unit only locates an address within a street, so number
#'   and flat credit is conditional on the street: \code{score_number} and
#'   \code{score_flat} are scaled by how well the street name agrees (1 for the
#'   same street, falling with the same name similarity that drives
#'   \code{score_street_name}, and left alone when either street name is
#'   missing). A different street that merely shares the number and unit earns
#'   almost nothing for them, so it cannot outrank the right street whose number
#'   is absent from GNAF, for example because GNAF lags new development; that
#'   street is found by the street-number-relaxed fallback and returned with an
#'   honestly low \code{score_number}. Ties in score go to the address whose
#'   house number is nearest the one requested, then to the lowest PID.
#'   \code{total_score} sums the gated components, while [gnaf_match_features()]
#'   still reports raw agreement.
#'
#'   The exact-label index is used only when it cannot change the answer:
#'   \code{max_results = 1}, and \code{alias_types} either unset or including
#'   \code{NA} (only principal addresses are indexed, so an alias label never
#'   shadows the address that owns it). A key that would name more than one
#'   address, or that is also the label of a custom address, is left to the full
#'   pipeline, as is any input the index does not contain; the written variants
#'   are ignored when \code{normalize = FALSE}. For an input answered this way
#'   \code{input_standardised} is the matched GNAF label, the parsed \code{in_*}
#'   columns describe the matched address (normalised as the parser would), and a
#'   lot-only label is reported as \code{exact_components}. A label-shaped key
#'   that two addresses can claim - by either one's own label or a written
#'   variant of it - names neither, and is resolved by the full matcher instead.
#'   The index is skipped entirely when the database holds custom addresses and
#'   \code{include_custom = TRUE}: only \code{gnaf_addresses} is indexed, so a
#'   competing custom record cannot be seen from the index, and answering from
#'   it would hide that record. Pass \code{include_custom = FALSE} to use the
#'   index against G-NAF alone.
#'
#'   The index is also ignored if the number of principal rows in
#'   \code{gnaf_addresses} has changed since it was built. That guard does not
#'   catch an edit that leaves the row count unchanged, so rebuild the index
#'   with \code{\link{gnaf_rebuild_exact_index}} after modifying the table
#'   yourself. Inputs answered by the index are not written to the match cache,
#'   since they never consult it.
#'
#'   Street directions qualify the street-type score: agreement keeps full
#'   credit, a missing direction halves it, and conflicting directions score
#'   zero. Unit and level identifiers contribute independently to the flat
#'   score (60% unit, 40% level when both dimensions are present). Missing
#'   identifiers earn half credit; conflicting identifiers earn none. UNIT,
#'   APARTMENT and FLAT are equivalent designators, as are LEVEL and FLOOR.
#'   These scores measure agreement; they are not calibrated probabilities.
#'
#'   Ranking first prefers exact component matches, then a unique otherwise
#'   exact address with a different postcode, then weighted matches. The
#'   postcode preference requires \code{locality_fallback = TRUE}. It requires
#'   an exact, present street number (including both range endpoints), street
#'   name and locality. State and street type must agree when supplied; number
#'   suffixes, directions, units and levels must agree, including their presence
#'   or absence. Supplied lot and building names must agree. Existing canonical
#'   designators and numeric identifier normalisation apply.
#'   Uniqueness is checked before \code{min_score} or \code{max_results} filters;
#'   aliases of one principal share an identity, but secondary addresses remain
#'   distinct. Ambiguous alternatives retain weighted ranking. Scores and
#'   \code{min_score} retain their numerical meaning: a preferred candidate can
#'   have a lower score than a later result, and cannot bypass the score cutoff.
#'   Candidate pruning uses the requested weights and minimum score: a street
#'   comparison is discarded only if its rounded score plus an upper bound on
#'   the other components cannot reach \code{min_score}. Postcode/state and
#'   number/lot blocking still limit which addresses are considered. Database
#'   query failures raise an error, including when \code{verbose = FALSE}.
#'
#'   The return options apply after matching, ranking and cache storage. Scores,
#'   ranks and parsed input fields still describe the original match, recorded
#'   in a complete set of \code{matched_*} address columns whenever either
#'   option is enabled (e.g. \code{matched_address_label},
#'   \code{matched_longitude} and \code{matched_principal_pid}). All returned address fields come from
#'   the linked record, including missing values. Missing or unavailable links
#'   leave the matched address unchanged. Lookups include custom addresses when
#'   \code{include_custom = TRUE}, preferring GNAF if a PID exists in both tables.
#'   Multiple matches resolving to the same address retain their original rows
#'   and ranks. \code{resolve_principal} columns describe the original alias.
#' @param normalize Passed to \code{address_parse}; defaults to \code{TRUE}.
#' @param cache If \code{TRUE} (default), checks \code{gnaf_match_cache} for
#'   previously matched addresses and stores new high-confidence results. The
#'   one-result cache requires default weights, normalisation, candidate filters
#'   and fallback settings, and is bypassed when \code{max_results > 1}.
#'   Postcode-only corrections are not cached because their uniqueness must be
#'   established by a fresh search.
#' @param cache_threshold Minimum score for a new result to be cached.
#'   Default 95.
#' @param verbose If \code{TRUE}, prints colored progress, timings, and match
#'   summary information using the \pkg{cli} package.
#' @param scoring \code{"ladder"} (default) or \code{"legacy"}. The ladder
#'   re-scores the best few candidates found for each input: \code{confidence}
#'   starts from how deep the match reaches (\code{match_level}) and loses a
#'   fixed amount for each thing that had to be changed or assumed, after the
#'   Queensland geocoder and NSW Point. Under the ladder, \code{min_score}
#'   applies to \code{confidence}; inputs left unmatched are searched once more
#'   on a lower candidate floor. \code{"legacy"} returns the weighted
#'   \code{total_score} ranking of earlier versions, without the ladder columns,
#'   and is the only mode in which \code{weights} change the score.
#' @param sources If \code{TRUE} (default) and other address sources have been
#'   added (\code{\link{gnaf_load_pli}}, \code{\link{gnaf_add_source}}), adds
#'   \code{n_sources}, how many sources hold the matched address (G-NAF and
#'   each source that agrees), and \code{source_distance_m}, the furthest any
#'   of their points lies from the returned one (\code{NA} when only one
#'   source has it). \code{\link{gnaf_join_sources}} returns every point.
#' @return A \code{data.table} ordered by \code{input_id} then \code{match_rank}.
#'   The \code{match_basis} column is \code{address_detail_pid},
#'   \code{exact_components}, \code{deterministic}, \code{postcode_only}, or
#'   \code{weighted}, and is \code{NA} for unmatched inputs.
#'   \code{deterministic} means the parsed components named exactly one address
#'   after a single correction of the postcode, the locality or the street type
#'   (see \code{\link{gnaf_rebuild_det_keys}}). Includes a standardised input
#'   string for every row and retains unmatched inputs with missing match
#'   columns.
#'
#'   With \code{scoring = "ladder"}, candidates sort by descending
#'   \code{confidence}, then identity bases first, then level, then
#'   \code{total_score}, nearest house number and PID, and these columns are
#'   added:
#'   \describe{
#'     \item{\code{confidence}}{0-100: the level's ceiling less deductions.
#'       95 and over is safe to accept; 90-94 is right with small changes;
#'       below 90 wants a look; below 70 is a guess.}
#'     \item{\code{match_level}}{\code{SUBADDRESS} or \code{ADDRESS} (100),
#'       \code{RANGE} (the number falls in a range address, 96),
#'       \code{PRIMARY} (a unit was given but only the building's address was
#'       found, 88), \code{UNIT_MISMATCH} (84), \code{STREET} (70) or
#'       \code{LOCALITY} (40).}
#'     \item{\code{status}}{\code{matched}, or \code{tied} / \code{ambiguous}
#'       when another address scored the same or within 3 points.}
#'     \item{\code{action}}{\code{accept}, \code{accept_with_changes} or
#'       \code{review}.}
#'     \item{\code{action_reason}}{Why a match that would otherwise be
#'       accepted is held back to \code{accept_with_changes}, in plain words;
#'       \code{NA} otherwise. Before accepting, the answer is compared with the
#'       text as written: every number written must be part of the address
#'       and the address may not have a house, unit or level number the input
#'       lacks; a postcode, suburb, street type, direction or state that was
#'       supplied may not have been changed, or a suburb or street name only
#'       loosely matched; the street type must have been written, not
#'       read from another word; a written lot may not have become the
#'       house number, nor a written building name another building; and
#'       a labelled unit identifier must agree including its letters. An explicit
#'       lot-on-plan reference must agree with the stored legal parcel reference;
#'       absent or unrecognised parcel metadata requires a check. Finally,
#'       a one-letter fix may not
#'       turn a real street or suburb name into another. A match whose
#'       address G-NAF also records more than 100 m away goes to
#'       \code{review} instead, with the reason saying where.
#'       \code{options(gnafr.accept_checks = FALSE)}
#'       turns the checks off. See \code{\link{gnaf_check_lookups}} to check a
#'       database's lookup tables.}
#'     \item{\code{match_codes}}{One code per component, e.g.
#'       \code{NR:Y;SN:E;LN:1;PC:N}: \code{Y} exact, \code{E} the same word
#'       written differently, \code{1} one typing slip, \code{F} fuzzy,
#'       \code{R} in range, \code{O} left out of the input, \code{U} not in the
#'       address, \code{T} a different unit or level type, \code{N} conflict,
#'       \code{-} neither has it. Components: number (\code{NR}), number
#'       suffix (\code{NS}), unit (\code{UN}), level (\code{LV}), street name
#'       (\code{SN}), type (\code{ST}), suffix (\code{SS}), locality
#'       (\code{LN}), state (\code{SA}), postcode (\code{PC}), building
#'       (\code{BN}). The same codes are in the \code{code_*} columns.}
#'   }
#'   With \code{scoring = "legacy"}, candidates sort within each basis by
#'   descending \code{total_score}, then nearest house number, then PID.
#' @export
gnaf_match <- function(addresses = NULL, con, max_results = 1L, min_score = 60L,
                       address_detail_pid = NULL,
                       include_custom = TRUE,
                       include_aliases = TRUE,
                       alias_types = NULL,
                       resolve_principal = FALSE,
                       locality_fallback = TRUE,
                       street_number_fallback = TRUE,
                       street_only_fallback = FALSE,
                       fallback_threshold = 90L,
                       weights = .default_match_weights(),
                       normalize = TRUE,
                       cache = TRUE,
                       cache_threshold = 95L,
                       verbose = TRUE,
                       return_principal = FALSE,
                       return_primary = FALSE,
                       geographies = NULL,
                       scoring = c("ladder", "legacy"),
                       sources = TRUE) {

  legacy_order <- tryCatch(DBI::dbIsValid(addresses), error = function(e) FALSE) &&
    is.character(con)
  if (legacy_order) {
    warning(
      "`gnaf_match(con, addresses)` is deprecated; use `gnaf_match(addresses, con)`.",
      call. = FALSE
    )
    tmp <- addresses
    addresses <- con
    con <- tmp
  }

  # A deterministic PID lookup needs no address text, so `addresses` is
  # optional when `address_detail_pid` is supplied (and vice versa). The two
  # are row-parallel: index i of each describes the same input.
  if (!is.null(address_detail_pid)) {
    if (!is.character(address_detail_pid) || length(address_detail_pid) == 0L)
      stop("'address_detail_pid' must be a non-empty character vector",
           call. = FALSE)
    if (is.null(addresses)) {
      addresses <- rep(NA_character_, length(address_detail_pid))
    } else {
      # c(NA, NA) is logical, not character; a caller marking "no text for this
      # row" that way means NA_character_, so take it rather than erroring.
      if (is.logical(addresses) && all(is.na(addresses)))
        addresses <- as.character(addresses)
      if (!is.character(addresses))
        stop("'addresses' must be a character vector", call. = FALSE)
      if (length(address_detail_pid) == 1L) {
        address_detail_pid <- rep(address_detail_pid, length(addresses))
      } else if (length(address_detail_pid) != length(addresses)) {
        stop("'address_detail_pid' must be length 1 or the same length as ",
             "'addresses' (", length(addresses), "); got ",
             length(address_detail_pid), ".", call. = FALSE)
      }
    }
  }
  if (!is.character(addresses) || length(addresses) == 0L)
    stop("'addresses' must be a non-empty character vector, or ",
         "'address_detail_pid' must be supplied", call. = FALSE)

  max_results <- .as_positive_integer(max_results, "max_results")
  if (length(min_score) != 1L || is.na(min_score) || !is.numeric(min_score) ||
      min_score < 0 || min_score > 100) {
    stop("'min_score' must be one number between 0 and 100", call. = FALSE)
  }
  min_score <- as.integer(min_score)

  for (arg in c("fallback_threshold", "cache_threshold")) {
    value <- get(arg)
    if (!is.numeric(value) || length(value) != 1L || !is.finite(value) ||
        value < 0 || value > 100)
      stop("'", arg, "' must be one number between 0 and 100", call. = FALSE)
  }
  for (arg in c("include_custom", "include_aliases", "resolve_principal",
                "return_principal", "return_primary", "sources",
                "locality_fallback", "street_number_fallback", "street_only_fallback",
                "normalize", "cache", "verbose")) {
    value <- get(arg)
    if (!is.logical(value) || length(value) != 1L || is.na(value))
      stop("'", arg, "' must be TRUE or FALSE", call. = FALSE)
  }

  weights <- .validate_match_weights(weights)
  geography_specs <- .geography_specs(con, geographies)

  if (!isTRUE(include_aliases)) {
    if (!is.null(alias_types))
      stop("'include_aliases = FALSE' cannot be combined with an explicit ",
           "'alias_types'; pass alias_types = NA directly instead, or ",
           "leave include_aliases at its default (TRUE).", call. = FALSE)
    alias_types <- NA_character_
  }

  # Cached scores were computed with the default weights; serving or storing
  # them under different weights would silently mis-score, so the cache is
  # bypassed for the whole call when non-default weights are supplied.
  cache_schema_current <- DBI::dbExistsTable(con, "gnaf_match_cache") &&
    "algorithm_version" %in% DBI::dbListFields(con, "gnaf_match_cache")
  cache_usable <- isTRUE(cache) && cache_schema_current &&
    max_results == 1L &&
    isTRUE(include_custom) && is.null(alias_types) && isTRUE(normalize) &&
    isTRUE(locality_fallback) && isTRUE(street_number_fallback) &&
    !isTRUE(street_only_fallback) &&
    identical(as.numeric(fallback_threshold), 90) &&
    identical(weights, .validate_match_weights(.default_match_weights()))

  # Ladder scoring re-ranks the few best candidates the search keeps per input
  # (R/score_ladder.R), so the search keeps a few more, on a lenient floor,
  # and the caller's max_results and min_score apply after re-ranking.
  # Decisions that an answer is final use the caller's max_results.
  scoring <- match.arg(scoring)
  user_max_results <- max_results
  user_min_score <- min_score
  if (scoring == "ladder") {
    if (!identical(weights, .validate_match_weights(.default_match_weights())))
      warning("With scoring = \"ladder\", 'weights' only shape which candidates ",
              "are found; use scoring = \"legacy\" for the weighted total.", call. = FALSE)
    max_results <- max(max_results, .LADDER$rerank_k)
    min_score <- min(min_score, .ladder_retrieval_floor())
  }
  retrieval_min_score <- min_score

  total_timer <- proc.time()[["elapsed"]]
  address_count <- length(addresses)
  address_word <- if (address_count == 1L) "address" else "addresses"

  # ------------------------------------------------------------------
  # Fast path -1: supplied address_detail_pid. A caller-named PID is an
  # explicit instruction, not a guess, so it is resolved by primary key before
  # anything else and wins over every other path. Rows resolved here are
  # excluded from parsing and from the index lookup below.
  # ------------------------------------------------------------------
  pid_elapsed <- 0
  pidm <- NULL
  if (!is.null(address_detail_pid)) {
    .cli_match_step(verbose, sprintf(
      "Resolving %s supplied address_detail_pid value(s) by primary key.",
      cli::col_blue(format(sum(!is.na(address_detail_pid)), big.mark = ","))
    ))
    pid_timer <- proc.time()[["elapsed"]]
    pidm <- .pid_match(con, address_detail_pid, addresses, include_custom,
                       weights, normalize)
    pid_elapsed <- proc.time()[["elapsed"]] - pid_timer
    .cli_match_detail(verbose, sprintf(
      "%s input(s) matched deterministically by address_detail_pid in %s.",
      cli::col_green(format(length(pidm$ids %||% integer(0L)), big.mark = ",")),
      cli::col_cyan(sprintf("%.2fs", pid_elapsed))
    ))
  }
  pid_ids <- pidm$ids %||% integer(0L)
  # The index lookup and the parser both key off `addresses`; blanking the
  # rows the PID path already answered keeps them out of both without
  # renumbering input_id.
  index_addresses <- addresses
  if (length(pid_ids) > 0L) index_addresses[pid_ids] <- NA_character_

  # ------------------------------------------------------------------
  # Fast path 0: exact-label index. An input that is (case, commas and the
  # common written variants aside) a GNAF label needs no parsing, standardising
  # or scoring - the index names the address directly. Only one result per
  # input is ever complete this way, and only principal rows are indexed, so
  # the path is used just when neither can change the answer.
  #
  # Custom addresses disable it outright. Only gnaf_addresses is indexed, and a
  # custom address competing for the same address cannot be detected from the
  # index: address_label is optional in gnaf_add(), so a custom row often has
  # none to compare, and even when it has one it has to agree character for
  # character while the real matcher ranks on components. Answering from the
  # index would then return the GNAF row at a perfect score and retire the
  # input, so the custom address would never be retrieved by any later path -
  # contradicting gnaf_add()'s promise that custom records are included in
  # every gnaf_match() call. Correctness outranks the speed-up, and the
  # overwhelmingly common case (no custom addresses) is unaffected.
  # ------------------------------------------------------------------
  index_usable <- isTRUE(getOption("gnafr.exact_index", TRUE)) &&
    user_max_results == 1L && (is.null(alias_types) || anyNA(alias_types)) &&
    !(include_custom && .table_has_rows(con, "custom_addresses"))
  index_state <- if (index_usable) .exact_index_state(con) else NULL
  fast <- NULL
  fast_elapsed <- 0
  if (!is.null(index_state)) {
    .cli_match_step(
      verbose,
      sprintf(
        "Looking up %s %s in the exact-label index.",
        cli::col_blue(format(address_count, big.mark = ",")),
        address_word
      )
    )
    fast_timer <- proc.time()[["elapsed"]]
    fast <- .exact_index_match(
      con, index_addresses, index_state, include_custom, min_score, weights,
      normalize
    )
    fast_elapsed <- proc.time()[["elapsed"]] - fast_timer
    .cli_match_detail(verbose, sprintf(
      "%s input(s) matched via the exact-label index in %s (parsing skipped).",
      cli::col_green(format(length(fast$ids), big.mark = ",")),
      cli::col_cyan(sprintf("%.2fs", fast_elapsed))
    ))
  } else if (isTRUE(verbose) && address_count >= 20000L) {
    .cli_match_detail(verbose, paste0(
      "Tip: gnaf_rebuild_exact_index(con) builds an index that matches inputs ",
      "already in GNAF label form without parsing them (needs a writable ",
      "connection); none is available for this call."
    ))
  }
  # Both paths produce complete, fully-scored single rows, so they merge into
  # one `fast` object that the rest of the function already knows how to
  # fold back in.
  if (!is.null(pidm)) {
    fast <- if (is.null(fast)) pidm else list(
      rows   = rbindlist(list(pidm$rows, fast$rows), use.names = TRUE, fill = TRUE),
      parsed = rbindlist(list(pidm$parsed, fast$parsed), use.names = TRUE, fill = TRUE),
      ids    = c(pidm$ids, fast$ids)
    )
  }
  fast_ids <- fast$ids %||% integer(0L)
  rest_idx <- if (length(fast_ids) > 0L) seq_len(address_count)[-fast_ids] else
    seq_len(address_count)

  if (length(rest_idx) > 0L)
    .cli_match_step(
      verbose,
      sprintf(
        "Parsing %s %s.",
        cli::col_blue(format(length(rest_idx), big.mark = ",")),
        if (length(rest_idx) == 1L) "address" else "addresses"
      )
    )
  parse_timer <- proc.time()[["elapsed"]]
  parsed <- address_parse(addresses[rest_idx], normalize = normalize)
  parse_elapsed <- proc.time()[["elapsed"]] - parse_timer

  # address_parse() has no database access, so when a comma-less address's
  # trailing street-type word is also a real locality word (e.g. "Point
  # Lookout" - LOOKOUT is a legitimate street type), it can only guess from a
  # fixed word list and sometimes loses the locality entirely. Now that a
  # real connection exists, recover it against the actual locality index.
  # Gated behind locality_fallback since it's the same kind of DB-assisted
  # locality guessing that flag already controls.
  if (isTRUE(locality_fallback)) {
    .recover_missing_locality(con, parsed)
    .recover_untyped_locality(con, parsed)
  }
  .repair_spaced_number_suffix(con, parsed)
  .repair_locality_direction(con, parsed)
  .repair_locality_short_word(con, parsed)

  if (length(rest_idx) > 0L)
    .cli_match_step(verbose, "Standardising parsed input addresses.")
  standardise_timer <- proc.time()[["elapsed"]]
  parsed[, input_standardised := .standardise_input(parsed)]
  standardise_elapsed <- proc.time()[["elapsed"]] - standardise_timer
  if (length(rest_idx) > 0L)
    .cli_match_detail(verbose, sprintf(
      "Input standardisation completed in %s.",
      cli::col_cyan(sprintf("%.2fs", standardise_elapsed))
    ))

  # Everything below that still needs matching works on `slow_parsed`; `parsed`
  # additionally carries the inputs the index resolved, in input order.
  parsed[, input_id := rest_idx[input_id]]
  slow_parsed <- parsed
  if (!is.null(fast)) {
    parsed <- rbindlist(list(fast$parsed, parsed), use.names = TRUE, fill = TRUE)
    setorder(parsed, input_id)
  }

  verbose_stats <- list(
    parse_elapsed = parse_elapsed,
    standardise_elapsed = standardise_elapsed,
    pid_inputs = length(pid_ids),
    pid_elapsed = pid_elapsed,
    fast_inputs = length(fast_ids),
    fast_elapsed = fast_elapsed,
    exact_inputs = 0L,
    exact_elapsed = 0,
    cache_inputs = 0L,
    cache_elapsed = 0,
    slow_inputs = 0L,
    slow_elapsed = 0,
    wrangle_elapsed = 0
  )

  results    <- list()
  diagnostics <- list()
  skip_ids   <- fast_ids

  # ------------------------------------------------------------------
  # Fast path 1: exact address_label match
  # Fires when input_raw (uppercased) equals a GNAF address_label exactly.
  # Ideal for re-processing previously matched/standardised output.
  # ------------------------------------------------------------------
  # This used to be gated on at least 5% of the RAW inputs already equalling
  # their standardised form - that is, on them already being verbatim GNAF
  # labels. But the path deliberately keys on input_standardised precisely so
  # that abbreviated input ("12 Smith St") still reaches the label it belongs
  # to, and such a batch scores 0% on that test. The gate therefore turned the
  # path off for exactly the input it was built to catch. The lookup is one
  # query over the distinct keys, so it is cheap enough to always attempt.
  exact_timer <- proc.time()[["elapsed"]]
  exact_path <- .exact_label_match(
    con, slow_parsed, include_custom, alias_types, weights, min_score
  )
  verbose_stats$exact_elapsed <- proc.time()[["elapsed"]] - exact_timer
  if (!is.null(exact_path) && nrow(exact_path) > 0L) {
    results[["exact"]] <- exact_path
    # Labels can disagree with their stored components. Only verified identity
    # can stop retrieval; 100 points can hide conflicts in zero-weight fields.
    exact_done <- exact_path[, .(complete = sum(match_basis == "exact_components") >= user_max_results),
                              by = input_id][complete == TRUE, input_id]
    skip_ids <- c(skip_ids, exact_done)
    verbose_stats$exact_inputs <- uniqueN(exact_path$input_id)
    .cli_match_detail(verbose, sprintf(
      "%s input(s) matched via exact label lookup in %s.",
      cli::col_green(format(length(exact_done), big.mark = ",")),
      cli::col_cyan(sprintf("%.2fs", verbose_stats$exact_elapsed))
    ))
  } else {
    .cli_match_detail(verbose, sprintf(
      "%s input(s) matched via exact label lookup in %s.",
      cli::col_green("0"),
      cli::col_cyan(sprintf("%.2fs", verbose_stats$exact_elapsed))
    ))
  }

  # ------------------------------------------------------------------
  # Fast path 1b: deterministic keys
  # Parsed components that name exactly one address, allowing one slip on the
  # postcode, the locality or the street type, are answered without fuzzy
  # scoring (see R/det_keys.R). Keys cover every gnaf_addresses row, aliases
  # folded to their principal, so they apply only when every row is eligible
  # and no custom address could compete.
  # ------------------------------------------------------------------
  det_eligible <- isTRUE(getOption("gnafr.det_keys", TRUE)) &&
    user_max_results == 1L && is.null(alias_types) &&
    !(include_custom && .table_has_rows(con, "custom_addresses"))
  det_usable <- det_eligible && .det_keys_usable(con)
  if (verbose && det_eligible && !det_usable && DBI::dbExistsTable(con, "gnaf_det_keys"))
    cli::cli_alert_warning(paste(
      "The fast-match keys are out of date, so matching is slower.",
      "Run {.code gnaf_rebuild_det_keys(con)} once to rebuild them."))
  verbose_stats$det_inputs <- 0L
  if (det_usable) {
    det_timer <- proc.time()[["elapsed"]]
    det_path <- .det_key_match(con, slow_parsed[!input_id %in% skip_ids],
                               weights, min_score, keep_named = scoring == "ladder")
    det_elapsed <- proc.time()[["elapsed"]] - det_timer
    if (!is.null(det_path)) {
      results[["deterministic"]] <- det_path
      skip_ids <- unique(c(skip_ids, det_path$input_id))
      verbose_stats$det_inputs <- uniqueN(det_path$input_id)
    }
    .cli_match_detail(verbose, sprintf(
      "%s input(s) matched via deterministic keys in %s.",
      cli::col_green(format(verbose_stats$det_inputs, big.mark = ",")),
      cli::col_cyan(sprintf("%.2fs", det_elapsed))
    ))
  }

  # ------------------------------------------------------------------
  # Fast path 2: match cache
  # Previously matched addresses above cache_threshold skip the full pipeline.
  # ------------------------------------------------------------------
  cache_timer <- proc.time()[["elapsed"]]
  if (isTRUE(cache) && !cache_usable)
    .cli_match_detail(
      verbose,
      "Match cache bypassed: it requires a current schema, default matching settings and max_results = 1."
    )
  if (cache_usable && DBI::dbExistsTable(con, "gnaf_match_cache")) {
    remaining_stds <- unique(stats::na.omit(
      slow_parsed[!input_id %in% skip_ids, input_standardised]
    ))
    if (length(remaining_stds) > 0L) {
      cache_raw <- .cache_lookup(
        con, remaining_stds, include_custom, alias_types, min_score
      )
      if (nrow(cache_raw) > 0L) {
        cache_hits <- cache_raw[
          slow_parsed[!input_id %in% skip_ids],
          on = "input_standardised", nomatch = 0L
        ]
        if (nrow(cache_hits) > 0L) {
          .set_exact_match_basis(cache_hits, con)
          cache_hits[, match_rank := 1L]
          results[["cache"]] <- cache_hits
          verbose_stats$cache_inputs <- uniqueN(cache_hits$input_id)
          skip_ids <- unique(c(skip_ids, cache_hits$input_id))
        }
      }
    }
  }
  verbose_stats$cache_elapsed <- proc.time()[["elapsed"]] - cache_timer
  .cli_match_detail(verbose, sprintf(
    "%s input(s) served from match cache in %s.",
    cli::col_green(format(verbose_stats$cache_inputs, big.mark = ",")),
    cli::col_cyan(sprintf("%.2fs", verbose_stats$cache_elapsed))
  ))

  deduplicated <- .deduplicate_match_inputs(
    slow_parsed[!input_id %in% skip_ids]
  )
  match_inputs <- deduplicated$inputs
  input_fanout <- deduplicated$fanout
  has_pc <- match_inputs[!is.na(in_postcode)]
  no_pc  <- match_inputs[is.na(in_postcode)]
  slow_timer <- proc.time()[["elapsed"]]

  # ------------------------------------------------------------------
  # Path 1: postcode path - scored entirely in DuckDB
  # ------------------------------------------------------------------
  if (nrow(has_pc) > 0L) {
    n_pc <- uniqueN(has_pc$in_postcode)
    .cli_match_step(verbose, sprintf(
      "Scoring %s input(s) across %s unique postcode(s) in DuckDB.",
      cli::col_blue(format(nrow(has_pc), big.mark = ",")),
      cli::col_cyan(format(n_pc, big.mark = ","))
    ))
    # A separate exact-component pass is faster for interactive-sized calls,
    # but becomes a second full table scan for large registered input batches.
    # Large batches use exact-number, range, lot, suffix, and missing-number
    # branches inside one postcode query instead.
    use_separate_exact_path <- nrow(has_pc) <= 100L
    exact_components <- if (use_separate_exact_path) {
      .match_exact_components_duckdb(
        con, has_pc, max_results, min_score, weights, include_custom,
        verbose, alias_types
      )
    } else {
      .empty_path_result()
    }
    strong_ids <- if (!is.null(exact_components$matches) &&
                      nrow(exact_components$matches) > 0L) {
      exact_components$matches[
        , .(perfect_matches = sum(match_basis == "exact_components")), by = input_id
      ][perfect_matches >= user_max_results, input_id]
    } else {
      integer()
    }
    fuzzy_inputs <- if (use_separate_exact_path) {
      has_pc[!input_id %in% strong_ids]
    } else {
      has_pc
    }
    fuzzy_components <- .match_postcode_duckdb(
      con, fuzzy_inputs, max_results, min_score, weights, include_custom,
      verbose, alias_types
    )
    pc_path <- .combine_path_results(
      exact_components, fuzzy_components, max_results
    )
    results[["postcode"]]     <- pc_path$matches
    diagnostics[["postcode"]] <- pc_path$diagnostics
  }

  # ------------------------------------------------------------------
  # Path 2: no-postcode inputs - state-level fallback in DuckDB
  # ------------------------------------------------------------------
  if (nrow(no_pc) > 0L) {
    no_pc_state <- no_pc[!is.na(in_state)]
    if (nrow(no_pc_state) > 0L) {
      input_word <- if (nrow(no_pc_state) == 1L) "row" else "rows"
      .cli_match_step(verbose, sprintf(
        "Attempting state fallback for %s input %s without a postcode.",
        cli::col_yellow(format(nrow(no_pc_state), big.mark = ",")),
        input_word
      ))
      st_path <- .match_state_duckdb(con, no_pc_state, max_results, min_score,
                                      weights, include_custom, verbose,
                                      alias_types)
      results[["no_postcode"]]     <- st_path$matches
      diagnostics[["no_postcode"]] <- st_path$diagnostics
    } else {
      .cli_match_alert(verbose, "warning",
                       "No postcode or state found for some inputs; skipping.")
    }
  }

  # ------------------------------------------------------------------
  # Exact identity search is independent of scores and the weak-locality gate.
  # It also retains same-postcode exact matches before any top-N truncation.
  if (locality_fallback) {
    identity_inputs <- match_inputs
    if (user_max_results == 1L) {
      # Exact identity already outranks every correction, so its winner does
      # not need an additional search. Never use a weighted total for this.
      exact_ids <- unique(unlist(lapply(results, function(rows) {
        if (is.null(rows)) return(integer())
        rows[match_basis == "exact_components", input_id]
      })))
      identity_inputs <- identity_inputs[!input_id %in% exact_ids]
    }
    identity_path <- .match_postcode_identity_duckdb(
      con, identity_inputs, max_results, min_score, weights, include_custom,
      verbose, alias_types
    )
    results[["identity"]] <- identity_path$matches
    diagnostics[["identity"]] <- identity_path$diagnostics
  }

  # Path 3: locality fallback for weak / wrong-postcode results
  # ------------------------------------------------------------------
  if (locality_fallback) {
    pc_res <- results[["postcode"]]

    best_by_input <- if (!is.null(pc_res) && nrow(pc_res) > 0L) {
      ordered_pc <- copy(pc_res)
      setorder(ordered_pc, input_id, -total_score, address_detail_pid)
      ordered_pc[, .SD[1L], by = input_id]
    } else {
      data.table(
        input_id = integer(), total_score = integer(),
        score_suburb = integer()
      )
    }

    weak_ids <- best_by_input[
      total_score <= fallback_threshold & score_suburb < round(weights$suburb * 0.85),
      input_id
    ]
    matched_ids   <- best_by_input$input_id
    unmatched_ids <- has_pc[!input_id %in% matched_ids, input_id]
    # The state path already scored every eligible address in that state.
    # A locality-to-postcode retry can only repeat a subset of those candidates.
    no_pc_loc_ids <- no_pc[is.na(in_state) & !is.na(in_locality), input_id]

    fallback_ids   <- unique(c(weak_ids, unmatched_ids, no_pc_loc_ids))
    fallback_parse <- match_inputs[
      input_id %in% fallback_ids & !is.na(in_locality)
    ]

    if (nrow(fallback_parse) > 0L) {
      fallback_word <- if (nrow(fallback_parse) == 1L) "row" else "rows"
      .cli_match_step(verbose, sprintf(
        "Running locality fallback for %s input %s.",
        cli::col_magenta(format(nrow(fallback_parse), big.mark = ",")),
        fallback_word
      ))
      loc_path <- .match_locality_duckdb(con, fallback_parse, max_results,
                                          min_score, weights, include_custom,
                                          verbose, alias_types)
      results[["locality"]]     <- loc_path$matches
      diagnostics[["locality"]] <- loc_path$diagnostics
    }
  }

  # ------------------------------------------------------------------
  # Path 4: street-number-relaxed fallback. The number pre-filter shared by
  # every path above (.number_prefilter_sql()) excludes a candidate from the
  # SQL join - before street name is ever scored - whenever its number
  # doesn't match or overlap the input's. A real row on the correct street at
  # a *different* number is therefore invisible to every path above, no
  # matter how strong the street/suburb/postcode match would otherwise be.
  # This path drops the number constraint and joins on street_name instead,
  # for inputs whose best result so far is weak - letting the already-correct
  # scoring formula decide whether the real street (right name, honestly-low
  # number score) beats whatever else happened to satisfy the number filter.
  #
  # Deliberately not conditioned on the current best candidate's own
  # score_number: the winning candidate under the old number-first filter
  # necessarily has a matching/overlapping number (that's how it got
  # through), so its number says nothing about whether its street is right.
  # Number and flat credit is now scaled by street agreement (see
  # .street_gate()), which is what stops such a wrong-street candidate from
  # posting a high total and suppressing this path. A plain weak-total-score bar (mirroring locality
  # fallback's) lets the street-name search itself decide whether re-running
  # helps; if the parsed street has no better row anywhere, it simply finds
  # nothing and the existing result stands.
  # ------------------------------------------------------------------
  if (isTRUE(street_number_fallback)) {
    # "identity" belongs here too. Without it, an input that only the
    # exact-component/postcode-correction search answered has no row in
    # best_overall, counts as unmatched, and triggers a full street-name
    # search whose result the identity ranking then discards anyway.
    combined_so_far <- rbindlist(
      Filter(function(r) !is.null(r) && nrow(r) > 0L,
             results[c("identity", "postcode", "no_postcode", "locality")]),
      fill = TRUE, use.names = TRUE
    )
    best_overall <- if (nrow(combined_so_far) > 0L) {
      ordered <- copy(combined_so_far)
      setorder(ordered, input_id, -total_score, address_detail_pid)
      ordered[, .SD[1L], by = input_id]
    } else {
      data.table(input_id = integer(), total_score = integer())
    }
    weak_ids <- best_overall[total_score <= fallback_threshold, input_id]
    zero_ids <- match_inputs[!input_id %in% best_overall$input_id, input_id]
    snr_ids <- unique(c(weak_ids, zero_ids))
    snr_parse <- match_inputs[
      input_id %in% snr_ids & !is.na(in_street_name) &
      (!is.na(in_postcode) | !is.na(in_state))
    ]
    if (nrow(snr_parse) > 0L) {
      .cli_match_step(verbose, sprintf(
        "Running street-number-relaxed fallback for %s input(s).",
        cli::col_magenta(format(nrow(snr_parse), big.mark = ","))
      ))
      snr_path <- .match_street_number_relaxed_duckdb(
        con, snr_parse, max_results, min_score, weights, include_custom,
        verbose, alias_types
      )
      results[["street_number_relaxed"]]     <- snr_path$matches
      diagnostics[["street_number_relaxed"]] <- snr_path$diagnostics
    }
  }

  # ------------------------------------------------------------------
  # Path 5: street-only fallback for inputs still unmatched after all paths
  # ------------------------------------------------------------------
  if (isTRUE(street_only_fallback) &&
      (is.null(alias_types) || "street_only" %in% alias_types)) {
    matched_so_far <- unique(unlist(lapply(
      results,
      function(r) if (!is.null(r) && nrow(r) > 0L) r$input_id else integer(0L)
    )))
    so_parse <- match_inputs[
      !input_id %in% matched_so_far &
      !is.na(in_postcode) &
      !is.na(in_street_name)
    ]
    if (nrow(so_parse) > 0L) {
      .cli_match_step(verbose, sprintf(
        "Running street-only fallback for %s input(s).",
        cli::col_magenta(format(nrow(so_parse), big.mark = ","))
      ))
      so_path <- .match_street_only_duckdb(
        con, so_parse, max_results, min_score, weights, verbose
      )
      results[["street_only"]]     <- so_path$matches
      diagnostics[["street_only"]] <- so_path$diagnostics
    }
  }

  verbose_stats$slow_elapsed <- proc.time()[["elapsed"]] - slow_timer

  # ------------------------------------------------------------------
  # Combine paths, deduplicate, re-rank
  # ------------------------------------------------------------------
  .cli_match_step(verbose, "Wrangling final match output.")
  wrangle_timer <- proc.time()[["elapsed"]]
  # These paths ran on real input ids, before de-duplication.
  slow_names <- setdiff(names(results), c("exact", "deterministic", "cache"))
  for (nm in slow_names) {
    results[[nm]] <- .fanout_match_rows(results[[nm]], input_fanout)
  }
  for (nm in names(diagnostics)) {
    diagnostics[[nm]] <- .fanout_match_rows(diagnostics[[nm]], input_fanout)
  }
  out <- rbindlist(results, fill = TRUE, use.names = TRUE)
  if (nrow(out) > 0L) {
    # Preserve identity preferences before deduplicating and applying top-N.
    .order_address_matches(out)
    out <- unique(out, by = c("input_id", "address_detail_pid"))
    # The ladder needs distinct addresses to judge ties, so each address takes
    # at most two places before any further rows of it (a stable reorder).
    if (scoring == "ladder" && all(c("alias_type", "principal_pid") %in% names(out))) {
      out[, .address_key := fifelse(!is.na(alias_type) & alias_type != "street_only" &
                                      !is.na(principal_pid) & nzchar(principal_pid),
                                    principal_pid, address_detail_pid)]
      out[, .extra_row := seq_len(.N) > 2L, by = .(input_id, .address_key)]
      setorder(out, input_id, .extra_row)
      out[, c(".address_key", ".extra_row") := NULL]
    }

    # Re-apply max_results and assign final rank
    out <- out[out[, .I[seq_len(min(.N, max_results))], by = input_id]$V1]
    out[, match_rank := seq_len(.N), by = input_id]
    out[, number_distance := NULL]
  } else {
    out <- .empty_result()
  }
  # Index matches are complete single rows, so they skip the ranking above.
  if (!is.null(fast)) {
    out <- rbindlist(list(fast$rows, out), use.names = TRUE, fill = TRUE)
  }

  common_cols <- setdiff(intersect(names(out), names(parsed)), "input_id")
  if (length(common_cols) > 0L) out[, (common_cols) := NULL]

  out <- merge(parsed, out, by = "input_id", all.x = TRUE, sort = FALSE)
  out[, matched := !is.na(address_detail_pid)]
  if (scoring == "ladder") {
    out <- .ladder_rerank(out, user_max_results, user_min_score, con,
                         keep = names(parsed))
    max_results <- user_max_results
    min_score <- user_min_score
    # Search again, on a lower floor, for the few inputs still unmatched.
    retry <- integer(0L)
    if (retrieval_min_score > .LADDER$rescue_floor) {
      # Byte-wise, so text with invalid encoding cannot break the check.
      retry <- out[matched == FALSE & !is.na(input_raw) &
                     grepl("[^[:space:]]", input_raw, useBytes = TRUE),
                   unique(input_id)]
      if (!is.null(address_detail_pid)) {
        given_pid <- trimws(address_detail_pid[retry])
        retry <- retry[is.na(given_pid) | !nzchar(given_pid)]
      }
    }
    if (length(retry)) {
      # The keys and the exact-label index already failed these inputs.
      old_floor <- options(gnafr.ladder_floor = .LADDER$rescue_floor, gnafr.det_keys = FALSE,
                           gnafr.exact_index = FALSE)
      again <- tryCatch(gnaf_match(addresses[retry], con, max_results = user_max_results,
        min_score = user_min_score, include_custom = include_custom,
        alias_types = alias_types, locality_fallback = locality_fallback,
        street_number_fallback = street_number_fallback,
        street_only_fallback = street_only_fallback,
        fallback_threshold = fallback_threshold, weights = weights,
        normalize = normalize, cache = FALSE, verbose = FALSE, scoring = "ladder",
        sources = FALSE),
        finally = options(old_floor))
      again <- again[matched == TRUE]
      if (nrow(again)) {
        again[, input_id := retry[input_id]]
        again <- again[, intersect(names(out), names(again)), with = FALSE]
        out <- rbindlist(list(out[!input_id %in% again$input_id], again),
                         use.names = TRUE, fill = TRUE)
        setorder(out, input_id, match_rank, na.last = TRUE)
      }
    }
  }
  out <- .append_match_status(out, parsed, diagnostics)
  # A caller-supplied PID that resolved to nothing is a specific, actionable
  # condition; reporting it as a parse or candidate failure would hide that the
  # PID itself is the problem (commonly a PID retired by a later GNAF release).
  if (!is.null(address_detail_pid) && nrow(out) > 0L) {
    supplied_pid <- trimws(address_detail_pid)
    has_supplied_pid <- !is.na(supplied_pid) & nzchar(supplied_pid)
    out[matched == FALSE & has_supplied_pid[input_id],
        match_status := "pid_not_found"]
  }

  cols_first <- c("input_id", "input_raw", "input_standardised", "address_label", "match_rank",
                  "matched", "match_status", "match_basis",
                  "confidence", "match_level", "status", "action", "action_reason", "match_codes",
                  "total_score", "score_postcode", "score_suburb",
                  "score_street_name", "score_street_type", "score_number",
                  "score_flat")
  cols_first <- intersect(cols_first, names(out))
  setcolorder(out, c(cols_first, setdiff(names(out), cols_first)))
  setorder(out, input_id, -matched, match_rank)
  # Store newly matched high-confidence results in the cache. Inputs the index
  # answered are left out: they never consult the cache, and a batch of clean
  # addresses would otherwise insert every one of its rows.
  if (cache_usable && is.null(alias_types) &&
      DBI::dbExistsTable(con, "gnaf_match_cache") && nrow(out) > 0L)
    .cache_store(con, out[matched == TRUE & !input_id %in% c(
                   fast_ids, results[["cache"]]$input_id)],
                 cache_threshold)

  verbose_stats$wrangle_elapsed <- proc.time()[["elapsed"]] - wrangle_timer
  slow_path_matches <- out[
    matched == TRUE & !input_id %in% unique(c(
      fast_ids,
      results[["exact"]]$input_id %||% integer(0L),
      results[["deterministic"]]$input_id %||% integer(0L),
      results[["cache"]]$input_id %||% integer(0L)
    )),
    uniqueN(input_id)
  ]
  verbose_stats$slow_inputs <- slow_path_matches
  .cli_match_detail(verbose, sprintf(
    "Final output wrangling completed in %s.",
    cli::col_cyan(sprintf("%.2fs", verbose_stats$wrangle_elapsed))
  ))

  if (isTRUE(resolve_principal)) out <- .resolve_principal(con, out)
  if (return_principal || return_primary) {
    # Snapshot the complete candidate before following either relationship.
    # Scores/ranks still belong to this candidate, including on cache hits.
    address_fields <- trimws(strsplit(gsub("g\\.", "", .GNAF_SELECT_COLS),
                                     ",", fixed = TRUE)[[1L]])
    for (field in address_fields)
      set(out, j = paste0("matched_", field), value = out[[field]])
    if (return_principal)
      out <- .return_linked_address(con, out, "principal_pid", include_custom)
    if (return_primary)
      out <- .return_linked_address(con, out, "primary_pid", include_custom)
  }

  if (nrow(geography_specs)) out <- .join_geography_specs(out, con, geography_specs)
  if (isTRUE(sources)) out <- .append_source_agreement(out, con)

  .cli_match_summary(verbose, parsed, out, total_timer, verbose_stats)
  out[]
}

# Replace the complete address record so labels, components and geocodes never
# mix fields from the original match and its linked address. Cache entries retain
# the original candidate; returning linked records is specific to this call.
.return_linked_address <- function(con, out, link_column, include_custom) {
  pids <- out[[link_column]]
  rows <- which(out$matched & !is.na(pids) & nzchar(trimws(pids)))
  if (length(rows) == 0L) return(out)

  links <- data.table(address_detail_pid = unique(pids[rows]))
  duckdb::duckdb_register(con, "__gnafr_return_links__", links, overwrite = TRUE)
  on.exit(duckdb::duckdb_unregister(con, "__gnafr_return_links__"), add = TRUE)

  tables <- "gnaf_addresses"
  if (include_custom && DBI::dbExistsTable(con, "custom_addresses"))
    tables <- c(tables, "custom_addresses")
  lookup <- rbindlist(lapply(tables, function(table) {
    setDT(DBI::dbGetQuery(con, sprintf(
      "SELECT %s FROM %s g
       JOIN __gnafr_return_links__ l USING (address_detail_pid)",
      .GNAF_SELECT_COLS, table
    )))
  }), use.names = TRUE)
  lookup <- unique(lookup, by = "address_detail_pid")
  target <- match(pids[rows], lookup$address_detail_pid)
  found <- !is.na(target)
  if (!any(found)) return(out)

  for (col in names(lookup))
    set(out, i = rows[found], j = col, value = lookup[[col]][target[found]])
  out
}

# Adds principal_address_label / principal_longitude / principal_latitude /
# principal_locality_name / principal_postcode columns, resolved from
# gnaf_addresses via each alias row's principal_pid. NA for non-alias rows and
# for aliases with no principal_pid (e.g. street_only).
.resolve_principal <- function(con, out) {
  cols <- c("principal_address_label", "principal_longitude",
            "principal_latitude", "principal_locality_name",
            "principal_postcode")
  out[, (cols) := list(NA_character_, NA_real_, NA_real_, NA_character_, NA_integer_)]

  if (nrow(out) > 0L && "principal_pid" %in% names(out)) {
    pids <- unique(out$principal_pid[!is.na(out$principal_pid)])
    if (length(pids) > 0L) {
      quoted <- paste0("'", gsub("'", "''", pids), "'", collapse = ", ")
      lookup <- setDT(DBI::dbGetQuery(con, sprintf("
        SELECT address_detail_pid AS principal_pid,
               address_label      AS principal_address_label,
               longitude          AS principal_longitude,
               latitude           AS principal_latitude,
               locality_name      AS principal_locality_name,
               postcode           AS principal_postcode
        FROM gnaf_addresses
        WHERE address_detail_pid IN (%s)
      ", quoted)))
      out[lookup, on = "principal_pid", `:=`(
        principal_address_label = i.principal_address_label,
        principal_longitude     = i.principal_longitude,
        principal_latitude      = i.principal_latitude,
        principal_locality_name = i.principal_locality_name,
        principal_postcode      = i.principal_postcode
      )]
    }
  }
  out
}

# ---------------------------------------------------------------------------
# DuckDB-based path implementations
# All scoring, joining, filtering and top-N ranking happen inside DuckDB.
# Only the final (small) result set is transferred to R.
# ---------------------------------------------------------------------------

# Candidate columns selected from the GNAF/custom side in every path query.
.GNAF_SELECT_COLS <- "g.address_detail_pid, g.address_label, g.address_site_name,
    g.building_name, g.flat_type, g.flat_number, g.level_type, g.level_number,
    g.number_first, g.number_last, g.lot_number,
    g.street_name, g.street_type, g.street_suffix, g.locality_name,
    g.state, g.postcode, g.longitude, g.latitude, g.source, g.alias_type,
    g.alias_principal, g.principal_pid, g.primary_secondary, g.primary_pid,
    g.geocode_type, g.date_created, g.legal_parcel_id, g.mb_code"

.table_has_rows <- function(con, table) {
  if (!DBI::dbExistsTable(con, table)) return(FALSE)
  isTRUE(tryCatch(
    DBI::dbGetQuery(
      con,
      sprintf("SELECT EXISTS (SELECT 1 FROM %s LIMIT 1) AS has_rows", table)
    )$has_rows[[1L]],
    error = function(e) FALSE
  ))
}

# Coarse street-number pre-filter shared by the postcode, state and locality
# paths: keep intersecting numeric intervals, or recover a suffixed number from
# the candidate label when its numeric field is missing. Bounds are explicit
# so unrelated ranges do not inflate the candidate set.
.number_prefilter_sql <- function() {
  paste(
    "(",
    sprintf("  (i.in_number_first IS NULL AND i.in_lot_number IS NOT NULL AND %s = %s)",
      .score_identifier_value_sql("g.lot_number"),
      .score_identifier_value_sql("i.in_lot_number")),
    "  OR (i.in_number_first IS NULL AND i.in_lot_number IS NULL)",
    "  OR (i.in_number_first IS NOT NULL AND (",
    "    g.number_first = i.in_number_first",
    "    OR (g.number_first <= COALESCE(i.in_number_last, i.in_number_first)",
    "        AND i.in_number_first <= COALESCE(g.number_last, g.number_first))",
    "    OR (g.number_first IS NULL AND i.in_number_suffix IS NOT NULL",
    sprintf("        AND %s = CAST(i.in_number_first AS VARCHAR) || i.in_number_suffix)",
            .candidate_number_token_sql()),
    sprintf("    OR (%s)", .number_as_lot_sql()),
    "  ))",
    ")"
  )
}

# Rows whose number or lot can earn any credit in .score_number_sql(). Wider
# than .number_prefilter_sql(): a candidate with no stored number is kept, as
# its label may hold one.
.number_credit_sql <- function() {
  paste(
    "((i.in_number_first IS NULL AND i.in_lot_number IS NOT NULL AND",
    sprintf("%s = %s)", .score_identifier_value_sql("g.lot_number"),
            .score_identifier_value_sql("i.in_lot_number")),
    "OR (i.in_number_first IS NOT NULL AND (g.number_first IS NULL OR (",
    "g.number_first <= GREATEST(COALESCE(i.in_number_last, i.in_number_first), i.in_number_first)",
    "AND i.in_number_first <= COALESCE(g.number_last, g.number_first)))))"
  )
}

# A house number that is really the lot of a lot-only address ("5 TOBACCO RD"
# for LOT 5 TOBACCO ROAD). Scored by .score_number_sql().
.number_as_lot_sql <- function() {
  sprintf(paste(
    "g.number_first IS NULL AND g.lot_number IS NOT NULL",
    "AND i.in_lot_number IS NULL AND i.in_number_last IS NULL",
    "AND %s = CAST(i.in_number_first AS VARCHAR) || COALESCE(i.in_number_suffix, '')"),
    .score_identifier_value_sql("g.lot_number"))
}

# Core query runner shared by all paths.
# inputs_tbl  : name of a duckdb_register'd virtual table of parsed inputs
# gnaf_tbl    : "gnaf_addresses" or "custom_addresses"
# join_clause : SQL ON expression (uses aliases i = inputs, g = gnaf).
#               Write {eff_street_name} rather than g.street_name to match on
#               the street name - it expands to the backfilled name for rows
#               whose street_type is blank. See the substitution below.
# pre_filter  : additional WHERE predicates (coarse, no JW)
#
# Design notes:
#   * No window-function aggregates (COUNT/MAX OVER) before the score filter -
#     those force full materialisation of the join which kills RAM at scale.
#   * A score upper bound prunes impossible candidates without imposing an
#     unrelated similarity floor on calls with custom weights or low min_score.
#   * candidate_count is set to NA; match_status "below_min_score" vs
#     "no_candidate" is not distinguishable, which is an acceptable trade-off.
# street_block: for joins that block on an area rather than a street, a single
#             gnaf column = input column pair such as c(postcode = "in_postcode")
#             matching join_clause's equality. The score upper bound is then
#             applied once per input and distinct street, before any address row
#             is joined. See .street_pruning_sql().
# no_postcode: TRUE when no input has a postcode, so a street name scores the
#             same in every postcode and is compared once.
.run_duckdb_score_query <- function(con, inputs_tbl, gnaf_tbl, join_clause,
                                    pre_filter, weights, max_results, min_score,
                                    verbose = FALSE, label = "",
                                    split_number = FALSE, identity_only = FALSE,
                                    street_block = NULL, no_postcode = FALSE) {
  exprs <- .score_sql_exprs(
    weights, i = "c", g = "c",
    suburb_similarity = "c.suburb_similarity",
    street_similarity = "c.street_similarity",
    street_gate = "c.street_gate"
  )
  sel_scores <- paste(
    mapply(function(nm, ex) sprintf("    %s AS %s", ex, nm), names(exprs), exprs),
    collapse = ",\n"
  )
  score_total <- paste(names(exprs), collapse = " + ")
  # Postcode agreement is cheap and known already. Use its actual score so a
  # distant fallback postcode cannot borrow points it will never receive.
  # Bound the remaining components conservatively, including fractional weights.
  # Use the actual name expression, including blended metrics, directions and
  # exact/rounding rules. A raw-JW bound could discard a valid improved score.
  # Number and flat credit is scaled by the street gate, so a candidate on a
  # different street can earn almost none of it: bound those two by the gate
  # (+1 for their independent half-even roundings) rather than their full
  # weights, which prunes wrong streets before they are scored in full.
  other_max <- sum(ceiling(unlist(weights[c("suburb", "street_type")])))
  gated_max <- sum(ceiling(unlist(weights[c("number", "flat")])))
  bound_sql <- function(street_score, street_gate) sprintf(
    "(%s) + (%s) + %g + CEIL(%g * %s) + 1 >= %d",
    exprs$score_postcode, street_score, other_max, gated_max, street_gate, min_score
  )
  street_bound <- bound_sql(exprs$score_street_name, "c.street_gate")
  # Some GNAF rows have a blank street_type with any type word embedded in
  # street_name instead (e.g. "THE POINT CIRCUIT" with street_type NULL -
  # see gnaf_rebuild_street_type_index()). Score those rows against the
  # backfilled split so they compare like with like against parsed input;
  # every other row is unaffected. Falls back to the raw columns on a
  # database that hasn't had gnaf_init() re-run since upgrading.
  has_sti <- DBI::dbExistsTable(con, "gnaf_street_type_index")
  sti_join <- if (has_sti) {
    "LEFT JOIN gnaf_street_type_index sti ON g.street_type IS NULL AND sti.street_name = g.street_name"
  } else ""
  eff_name_expr <- if (has_sti) "COALESCE(sti.effective_name, g.street_name)" else "g.street_name"
  eff_type_expr <- if (has_sti) "COALESCE(sti.effective_type, g.street_type)" else "g.street_type"
  # A join_clause that matches on the street name must compare against the
  # backfilled name, not the raw column: a blank-street_type row keeps its type
  # word inside street_name ("THE POINT CIRCUIT"), so an equi-join on the raw
  # value can never meet parsed input ("THE POINT" + "CIRCUIT") and the row is
  # unreachable by the very paths meant to find it. Callers write the
  # placeholder below; the sti join is emitted BEFORE the inputs join so the ON
  # clause can see it.
  join_clause <- gsub("{eff_street_name}", eff_name_expr, join_clause, fixed = TRUE)
  prune_cte <- ""
  source_tbl <- inputs_tbl
  similarity_expr <- .name_similarity_sql("i.in_street_name", eff_name_expr)
  t0 <- proc.time()[["elapsed"]]
  if (!is.null(street_block)) {
    pruning <- .street_pruning_sql(inputs_tbl, gnaf_tbl, join_clause, street_block,
                                   has_sti, weights, bound_sql, no_postcode,
                                   # The least name similarity bound_sql can pass, allowing
                                   # for its roundings.
                                   (min_score - other_max - 2.5 - if (no_postcode) 0 else ceiling(weights$postcode)) /
                                     max(weights$street_name + gated_max, 1))
    # The surviving streets are saved first so DuckDB knows how few they are.
    # Inside one query it guesses billions, then hashes the address table
    # instead of them: several times slower, and it spills to disk.
    source_tbl <- "__gnafr_street_inputs__"
    tryCatch(DBI::dbExecute(con, sprintf(
      "CREATE OR REPLACE TEMP TABLE %s AS WITH %s SELECT * FROM street_inputs",
      source_tbl, sub(",\\s*$", "", pruning$cte))),
      error = function(e) stop(sprintf("%s query failed: %s", label, conditionMessage(e)),
                               call. = FALSE))
    on.exit(try(DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s", source_tbl)),
                silent = TRUE), add = TRUE)
    join_clause <- pruning$join
    similarity_expr <- "i.street_similarity"
  }
  # Only street similarity is needed for the upper bound. Compute suburb
  # similarity in score_suburb after that bound has removed weak candidates.
  # Output columns ride along as o_* to the materialised candidates, which the
  # ranked winners join back to: joining them to the table by rowid would scan
  # every address again, and carrying them through the ranking makes its sort
  # wide.
  out_cols <- trimws(strsplit(gsub("g.", "", .GNAF_SELECT_COLS, fixed = TRUE), ",")[[1L]])
  raw_projection <- sprintf("SELECT
    %s,
    g.rowid AS g_rowid, g.address_detail_pid, g.address_label,
    g.postcode, g.locality_name, g.state, g.building_name,
    %s AS street_name,
    %s AS street_type,
    g.street_suffix,
    g.number_first, g.number_last, g.lot_number,
    g.flat_type, g.flat_number, g.level_type, g.level_number,
    i.input_id,
    i.in_postcode, i.in_locality, i.in_state, i.in_building_name,
    i.in_street_name, i.in_street_type, i.in_street_suffix,
    i.in_number_first, i.in_number_last, i.in_number_suffix, i.in_lot_number,
    i.in_flat_type, i.in_flat_number, i.in_level_type, i.in_level_number,
    %s AS street_similarity",
    paste0("g.", out_cols, " AS o_", out_cols, collapse = ", "),
    eff_name_expr, eff_type_expr, similarity_expr)
  candidate_sql <- if (split_number) {
    branch <- function(predicate) sprintf(
      "%s
       FROM %s g
       %s
       JOIN %s i ON (%s) AND (%s)
       WHERE %s",
      raw_projection, gnaf_tbl, sti_join, source_tbl, join_clause, predicate, pre_filter
    )
    paste(c(
      branch(paste(
        "i.in_number_first IS NULL AND i.in_lot_number IS NOT NULL",
        sprintf("AND %s = %s", .score_identifier_value_sql("g.lot_number"),
          .score_identifier_value_sql("i.in_lot_number"))
      )),
      branch(paste(
        "i.in_number_first IS NOT NULL",
        "AND g.number_first = i.in_number_first"
      )),
      # Ordinary inputs only overlap a different start number when the
      # candidate has a range. This lets DuckDB filter those rows before joining.
      branch(paste(
        "i.in_number_first IS NOT NULL",
        "AND i.in_number_last IS NULL AND g.number_last IS NOT NULL",
        "AND g.number_first < i.in_number_first",
        "AND i.in_number_first <= g.number_last"
      )),
      branch(paste(
        "i.in_number_first IS NOT NULL",
        "AND i.in_number_last IS NOT NULL",
        "AND g.number_first != i.in_number_first",
        "AND g.number_first <= COALESCE(i.in_number_last, i.in_number_first)",
        "AND i.in_number_first <= COALESCE(g.number_last, g.number_first)"
      )),
      branch(paste(
        "i.in_number_first IS NOT NULL",
        "AND i.in_number_suffix IS NOT NULL AND g.number_first IS NULL",
        sprintf("AND %s = CAST(i.in_number_first AS VARCHAR) || i.in_number_suffix",
                .candidate_number_token_sql())
      )),
      # Disjoint from the suffix branch above, so no candidate appears twice.
      branch(paste(
        "i.in_number_first IS NOT NULL AND", .number_as_lot_sql(),
        "AND NOT (i.in_number_suffix IS NOT NULL",
        sprintf("AND COALESCE(%s = CAST(i.in_number_first AS VARCHAR) || i.in_number_suffix, FALSE))",
                .candidate_number_token_sql())
      )),
      branch(
        "i.in_lot_number IS NULL AND i.in_number_first IS NULL"
      )
    ), collapse = "\nUNION ALL\n")
  } else {
    sprintf(
      "%s
       FROM %s g
       %s
       JOIN %s i ON %s
       WHERE %s",
      raw_projection, gnaf_tbl, sti_join, source_tbl, join_clause, pre_filter
    )
  }

  identity_sql <- .address_identity_sql("c", "c")
  final_scores <- paste0("r.", names(exprs), collapse = ", ")
  sql <- sprintf("
WITH %sraw_candidates AS (
%s
),
candidates AS MATERIALIZED (
  SELECT * FROM (
    SELECT c.*, %s AS street_gate FROM raw_candidates c
  ) c
  WHERE %s
),
suburbs AS (
  SELECT in_locality, locality_name, %s AS suburb_similarity
  FROM (SELECT DISTINCT in_locality, locality_name FROM candidates) c
),
numbered AS (
  SELECT c.*, s.suburb_similarity, %s
  FROM candidates c
  LEFT JOIN suburbs s ON s.in_locality IS NOT DISTINCT FROM c.in_locality
    AND s.locality_name IS NOT DISTINCT FROM c.locality_name
),
identified AS (
  SELECT c.*, COALESCE((%s), FALSE) AS is_identity FROM numbered c
),
components AS (
  SELECT g_rowid, input_id, address_detail_pid, is_identity,
    COALESCE(CASE WHEN c.o_alias_type IS NOT NULL AND c.o_alias_type <> 'street_only'
      THEN NULLIF(c.o_principal_pid, '') END, c.address_detail_pid) AS address_group,
    CASE WHEN c.in_postcode = c.postcode AND is_identity
      THEN 'exact_components' ELSE 'weighted' END AS match_basis,
    CAST(ABS(c.number_first - c.in_number_first) AS INTEGER) AS number_distance,
%s
  FROM identified c
),
scored AS (
  SELECT *, %s AS total_score
  FROM components
),
shortlist AS (
  SELECT *,
    ROW_NUMBER() OVER (PARTITION BY input_id, passes ORDER BY
      (match_basis = 'exact_components') DESC, total_score DESC,
      number_distance ASC NULLS LAST, address_detail_pid) AS pre_rank
  FROM (SELECT *, total_score >= %d AS passes FROM scored) s
  QUALIFY (passes AND pre_rank <= %d) OR (NOT passes AND pre_rank = 1)
),
grouped AS (
  -- The aliases of one address are not competitors: each address takes at
  -- most two places (its best rows, often the principal and an alias) before
  -- any further rows, so its aliases cannot crowd out a real rival. Done on
  -- a generous shortlist, so the extra sort stays small.
  SELECT *,
    ROW_NUMBER() OVER (PARTITION BY input_id, passes, address_group ORDER BY pre_rank)
      AS group_rank
  FROM shortlist
),
ranked AS (
  SELECT *,
    ROW_NUMBER() OVER (PARTITION BY input_id, passes ORDER BY (group_rank <= 2) DESC,
      pre_rank) AS match_rank
  FROM grouped
  QUALIFY (passes AND match_rank <= %d) OR (NOT passes AND match_rank = 1)
)
SELECT %s, r.input_id, %s, r.total_score, r.match_rank, r.match_basis,
  r.number_distance, r.passes AS passes_min_score
FROM ranked r
JOIN candidates o ON o.input_id = r.input_id AND o.g_rowid = r.g_rowid%s
",
    prune_cte,
    candidate_sql,
    .street_gate_sql("c.street_similarity"),
    street_bound,
    # Candidates share few suburbs: compare each pair of names once.
    .name_similarity_sql("c.in_locality", "c.locality_name"),
    .pair_columns_sql("c", "c"),
    identity_sql,
    sel_scores,
    score_total,
    min_score,
    as.integer(min(max(5 * as.numeric(max_results), 15), .Machine$integer.max)),
    max_results,
    paste0("o.o_", out_cols, " AS ", out_cols, collapse = ", "),
    final_scores,
    # Filtered after the window, which DuckDB cannot push a filter through.
    # Below it the identity test's equalities become hash keys of the address
    # join and are evaluated for every address in the area.
    if (identity_only) "
WHERE r.is_identity" else ""
  )

  dt <- tryCatch(
    setDT(DBI::dbGetQuery(con, sql)),
    error = function(e) {
      stop(sprintf("%s query failed: %s", label, conditionMessage(e)),
           call. = FALSE)
    }
  )
  elapsed <- proc.time()[["elapsed"]] - t0

  if (verbose && nzchar(label)) {
    .cli_match_detail(verbose, sprintf(
      "%s: %s row(s) returned in %s.",
      label,
      cli::col_green(format(nrow(dt), big.mark = ",")),
      cli::col_cyan(sprintf("%.2fs", elapsed))
    ))
  }

  if (nrow(dt) == 0L) return(.empty_path_result())

  # Each input brings back its retained matches plus, when it has one, its best
  # scored candidate under min_score. That row only feeds the diagnostics, so
  # an input whose candidates all fell short reports below_min_score.
  diag_dt <- dt[, .(
    candidate_count = .N,
    retained_count  = sum(passes_min_score),
    best_score      = max(total_score)
  ), by = input_id]
  dt <- dt[passes_min_score == TRUE]
  dt[, passes_min_score := NULL]
  if (nrow(dt) == 0L) dt <- NULL

  list(matches = dt, diagnostics = diag_dt)
}

# Street-level pruning for area-blocked joins. A postcode or state holds far
# more addresses than streets, and the score upper bound depends only on the
# postcode and the street name. So apply it to each input and distinct street
# first, then join address rows for the surviving pairs only. The bound and the
# similarity are the ones the row-level query uses, so the candidates that
# reach full scoring are the same; most addresses are just never joined.
#
# Returns the leading CTEs, which end in street_inputs (the input columns plus
# one surviving street and its similarity), and the clause joining it to g.
.street_pruning_sql <- function(inputs_tbl, gnaf_tbl, join_clause, street_block,
                                has_sti, weights, bound_sql, no_postcode = FALSE,
                                min_similarity = 0) {
  stopifnot(length(street_block) == 1L)
  area <- names(street_block)
  # With no input postcode, the bound gives zero postcode credit. Do not
  # expand each qualifying state/street pair across its postcodes before
  # joining addresses. The final scoring query still sees the actual postcode.
  columns <- if (no_postcode) area else unique(c(area, "postcode"))
  list_sql <- function(template) paste(sprintf(template, columns), collapse = ", ")
  axes <- names(.NAME_AXES)
  directions <- function(name, prefix) paste(sprintf("%s AS %s_%s",
    vapply(.NAME_AXES, function(axis) .name_direction_sql(name, axis), character(1L)),
    prefix, axes), collapse = ", ")
  similarity <- .name_similarity_core_sql("c.i_name", "c.k_name",
    paste0("c.i_", axes), paste0("c.k_", axes))
  similarity_bound <- .name_similarity_bound_sql("c.i_name", "c.k_name", "c.i_mask", "c.k_mask")
  # Discard streets on their letters alone first, when the score allows it.
  limits <- .name_letter_limits(min_similarity)
  letter_limit <- if (is.null(limits)) "64" else .name_letter_limit_sql("n.i_name", limits)
  letter_test <- if (is.null(limits)) "TRUE" else
    "BIT_COUNT(XOR(i.i_mask, g.k_mask)) <= i.i_limit OR g.k_any"
  bound <- function(similarity) bound_sql(
    .score_normalised_name_sql("c.i_name", "c.k_name", weights$street_name, similarity),
    .street_gate_sql(similarity))
  # Blank street_type rows are compared on their backfilled name, as in the
  # row-level query.
  name <- if (has_sti) "COALESCE(sti.effective_name, g.k_street)" else "g.k_street"
  sti_join <- if (has_sti) paste(
    "LEFT JOIN gnaf_street_type_index sti",
    "ON g.k_untyped AND sti.street_name = g.k_street") else ""
  i_columns <- paste(c(sprintf("i_%s", axes), "i_mask", "i_limit"), collapse = ", ")
  k_columns <- paste(c(sprintf("k_%s", axes), "k_mask", "k_any"), collapse = ", ")
  block <- street_block[[1L]]
  # Compare normalized names once, then expand to the actual inputs and raw
  # street keys. Several raw names can normalize to the same name.
  pairing <- if (no_postcode) {
    list(inputs = sprintf("SELECT DISTINCT %s, i_name, %s, CAST(NULL AS INTEGER) AS in_postcode FROM keyed_inputs",
                          block, i_columns),
         streets = sprintf("SELECT DISTINCT %s, k_name, %s, CAST(NULL AS INTEGER) AS postcode FROM streets",
                           area, k_columns),
         keys = sprintf("i.%s AS i_area, g.%s", block, area),
         expand = sprintf("SELECT i.k_row, %s, g.k_street, g.k_untyped, p.street_similarity
  FROM name_pairs p
  JOIN keyed_inputs i ON i.%s = p.i_area AND i.i_name = p.i_name
  JOIN streets g ON g.%s = p.%s AND g.k_name = p.k_name", list_sql("g.%s"), block, area, area))
  } else {
    list(inputs = "SELECT * FROM keyed_inputs", streets = "SELECT * FROM streets",
         keys = paste0("i.k_row, g.k_street, g.k_untyped", if (area != "postcode") paste0(", g.", area)),
         expand = sprintf("SELECT k_row, %s, k_street, k_untyped, street_similarity FROM name_pairs",
                          paste(columns, collapse = ", ")))
  }
  cte <- sprintf("street_keys AS (
  SELECT DISTINCT %s, g.street_name AS k_street, g.street_type IS NULL AS k_untyped
  FROM %s g
  WHERE g.%s IN (SELECT %s FROM %s)
),
street_names AS (
  SELECT %s, g.k_street, g.k_untyped, %s AS k_name
  FROM street_keys g %s
),
streets AS MATERIALIZED (
  SELECT g.*, %s, %s AS k_mask,
    g.k_name = '' OR OCTET_LENGTH(ENCODE(g.k_name)) <> LENGTH(g.k_name) AS k_any FROM street_names g
),
keyed_inputs AS MATERIALIZED (
  SELECT n.*, %s, %s AS i_mask, %s AS i_limit
  FROM (
    SELECT ROW_NUMBER() OVER () AS k_row, i.*, %s AS i_name
    FROM %s i
  ) n
),
input_names AS MATERIALIZED (
  %s
),
known_names AS MATERIALIZED (
  %s
),
name_bounds AS MATERIALIZED (
  SELECT * FROM (
    SELECT %s, i.in_postcode, g.postcode, i.i_name, g.k_name, %s, %s
    FROM known_names g
    JOIN input_names i ON %s AND (%s)
  ) c
  WHERE %s
),
name_pairs AS MATERIALIZED (
  SELECT * FROM (SELECT c.*, %s AS street_similarity FROM name_bounds c) c
  WHERE %s
),
street_pairs AS MATERIALIZED (
  %s
),
street_inputs AS (
  SELECT i.*, %s, p.k_street, p.k_untyped, p.street_similarity
  FROM street_pairs p
  JOIN keyed_inputs i USING (k_row)
),
",
    list_sql("g.%s"), gnaf_tbl, area, block, inputs_tbl,
    list_sql("g.%s"), .score_name_value_sql(name), sti_join,
    directions("g.k_name", "k"), .name_letter_mask_sql("g.k_name"),
    directions("n.i_name", "i"), .name_letter_mask_sql("n.i_name"),
    letter_limit, .score_name_value_sql("i.in_street_name"), inputs_tbl,
    pairing$inputs, pairing$streets, pairing$keys,
    i_columns, k_columns, join_clause, letter_test,
    # The same bound with an optimistic similarity: no edit distances yet.
    bound(similarity_bound),
    similarity, bound("c.street_similarity"),
    pairing$expand,
    list_sql("p.%1$s AS k_%1$s"))
  # The street name and, when used as a separate key, the postcode can be NULL.
  join <- paste(c(
    sprintf("g.%1$s = i.k_%1$s", area),
    sprintf("g.%1$s IS NOT DISTINCT FROM i.k_%1$s", setdiff(columns, area)),
    "g.street_name IS NOT DISTINCT FROM i.k_street",
    "(g.street_type IS NULL) = i.k_untyped"
  ), collapse = " AND ")
  list(cte = cte, join = join)
}

# Combine results from gnaf_addresses + custom_addresses, re-rank.
.combine_path_results <- function(r1, r2, max_results) {
  matches <- rbindlist(
    Filter(Negate(is.null), list(r1$matches, r2$matches)),
    fill = TRUE, use.names = TRUE
  )
  if (nrow(matches) > 0L) {
    .order_address_matches(matches)
    # Exact and fuzzy paths can return the same candidate. Remove repeats
    # before applying the limit so they cannot displace distinct alternatives.
    matches <- unique(matches, by = c("input_id", "address_detail_pid"))
    matches <- matches[matches[, .I[seq_len(min(.N, max_results))], by = input_id]$V1]
    matches[, match_rank := seq_len(.N), by = input_id]
  } else {
    matches <- NULL
  }

  diags <- rbindlist(
    Filter(Negate(is.null), list(r1$diagnostics, r2$diagnostics)),
    fill = TRUE, use.names = TRUE
  )
  if (nrow(diags) > 0L) {
    diags <- diags[, .(
      candidate_count = sum(candidate_count, na.rm = TRUE),
      retained_count  = sum(retained_count,  na.rm = TRUE),
      best_score      = suppressWarnings(max(best_score, na.rm = TRUE))
    ), by = input_id]
    diags[!is.finite(best_score), best_score := NA_real_]
  } else {
    diags <- NULL
  }

  list(matches = matches, diagnostics = diags)
}

.match_exact_components_duckdb <- function(
    con, inputs_dt, max_results, min_score, weights, include_custom,
    verbose = FALSE, alias_types = NULL) {
  inputs_dt <- inputs_dt[!is.na(in_street_name)]
  if (nrow(inputs_dt) == 0L) return(.empty_path_result())

  duckdb::duckdb_register(
    con, "__gnafr_exact_component_inputs__", inputs_dt, overwrite = TRUE
  )
  on.exit(try(
    duckdb::duckdb_unregister(con, "__gnafr_exact_component_inputs__"),
    silent = TRUE
  ))

  alias_sql <- .alias_type_sql(alias_types)
  split_number <- identical(alias_types, NA_character_)
  pre_filter <- paste(
    if (split_number) "TRUE" else .number_prefilter_sql(),
    if (!is.null(alias_sql)) paste("AND", alias_sql) else ""
  )
  join_on <- paste(
    "g.postcode = i.in_postcode",
    "AND {eff_street_name} = i.in_street_name"
  )
  out <- .run_duckdb_score_query(
    con, "__gnafr_exact_component_inputs__", "gnaf_addresses",
    join_on, pre_filter, weights, max_results, min_score, verbose,
    label = "gnaf_addresses (exact components)", split_number = split_number
  )
  if (include_custom && .table_has_rows(con, "custom_addresses")) {
    custom <- .run_duckdb_score_query(
      con, "__gnafr_exact_component_inputs__", "custom_addresses",
      join_on, pre_filter, weights, max_results, min_score, verbose,
      label = "custom_addresses (exact components)", split_number = split_number
    )
    out <- .combine_path_results(out, custom, max_results)
  }
  out
}

.match_postcode_duckdb <- function(con, inputs_dt, max_results, min_score,
                                   weights, include_custom, verbose = FALSE,
                                   alias_types = NULL) {
  if (nrow(inputs_dt) == 0L) return(.empty_path_result())

  # Block on an exact postcode match - this is the hot path and must stay a
  # cheap hash join against the full multi-million-row gnaf_addresses table.
  # Near-miss postcodes (off by a digit, postal vs. delivery postcode, etc.)
  # are NOT retrieved here; instead .score_sql_exprs still gives partial
  # credit when in_postcode and postcode happen to both appear (e.g. via the
  # locality-fallback path below, which discovers candidates by suburb name
  # regardless of how far off the stated postcode is - the right tool for
  # "the postcode looks fine but is actually wrong", which broadening this
  # join to +/- N would only handle for small, fixed N at a steep cost: every
  # extra offset multiplies the join's candidate volume (and runtime) because
  # both the input side AND the matching gnaf rows per postcode multiply.
  duckdb::duckdb_register(con, "__gnafr_pc_inputs__", inputs_dt, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_pc_inputs__"), silent = TRUE))

  alias_sql <- .alias_type_sql(alias_types)
  join_on  <- "g.postcode = i.in_postcode"
  # With a score cutoff, streets that cannot reach it are removed before the
  # address join. A cutoff of zero removes nothing, so skip the extra pass.
  street_block <- if (min_score > 0) c(postcode = "in_postcode")
  # Splitting the number predicate into one UNION ALL branch per case lets
  # DuckDB filter each branch at join time, but costs a separate pass over
  # gnaf_addresses per branch (six, measured as ~6x the row groups read).
  # Below the crossover the single pass with the OR'd pre-filter wins; above
  # it the per-branch selectivity pays for the extra passes. Both forms return
  # byte-identical results, so this is purely a cost trade-off.
  #
  # Measured on QLD (13.9M rows, 16 threads), postcode path, cache disabled:
  #     n      split    single
  #   2,000   17.1s     12.4s    <- single, 1.38x (mean of 3 interleaved runs)
  #   8,000   39.3s     34.0s    <- single, indicative only
  #  15,000   58.0s     65.2s    <- split,  indicative only
  #  30,000  104.7s    123.1s    <- split,  indicative only
  # Only the 2,000 row is replicated; the others are single runs taken in
  # separate sessions, where page-cache state moves timings by 10-15% - enough
  # to blur where exactly the crossover falls. 10,000 is a mid-range estimate,
  # not a sharp optimum. Re-measure (interleaved, several reps) before moving
  # it, and if the candidate table or core count changes a lot.
  # Street pruning leaves the single pass faster at every size: with 30,000
  # inputs, 15s against 31s for pruning plus the split and 64s for the split
  # alone. The split therefore applies only to unpruned calls.
  split_number <- is.null(street_block) && nrow(inputs_dt) > 10000L
  pre_filt <- paste(
    "i.in_postcode IS NOT NULL",
    if (!split_number) paste("AND", .number_prefilter_sql()) else "",
    if (!is.null(alias_sql)) paste("AND", alias_sql) else ""
  )

  res <- .run_duckdb_score_query(
    con, "__gnafr_pc_inputs__", "gnaf_addresses",
    join_on, pre_filt, weights, max_results, min_score, verbose,
    label = "gnaf_addresses (postcode)", split_number = split_number,
    street_block = street_block
  )

  if (include_custom && .table_has_rows(con, "custom_addresses")) {
    r2 <- .run_duckdb_score_query(
      con, "__gnafr_pc_inputs__", "custom_addresses",
      join_on, pre_filt, weights, max_results, min_score, verbose,
      label = "custom_addresses (postcode)", split_number = split_number,
      street_block = street_block
    )
    res <- .combine_path_results(res, r2, max_results)
  }

  res
}

# The most an input with no postcode, street name, number or lot can score:
# only its suburb, street type and unit are left to agree. Inf for any other
# input, which is searched as usual.
.state_score_ceiling <- function(inputs_dt, weights) {
  blank <- function(column) !nzchar(.score_value(inputs_dt[[column]]))
  bare <- is.na(inputs_dt$in_postcode) & blank("in_street_name") &
    is.na(inputs_dt$in_number_first) & blank("in_lot_number")
  fifelse(bare,
          ceiling(weights$suburb) * (!blank("in_locality")) +
            ceiling(weights$street_type * fifelse(blank("in_street_type"), 0.5, 1)) +
            ceiling(weights$flat),
          Inf)
}

# Inputs whose state has any address, as diagnostics rows: candidates were
# seen, none kept.
.state_seen <- function(con, inputs_dt, include_custom, alias_types = NULL) {
  alias_sql <- .alias_type_sql(alias_types)
  states <- unique(inputs_dt$in_state)
  tables <- c("gnaf_addresses", if (include_custom && .table_has_rows(con, "custom_addresses"))
    "custom_addresses")
  found <- unique(unlist(lapply(tables, function(tbl) DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT g.state FROM %s g WHERE g.state IN (%s) %s", tbl,
    paste(DBI::dbQuoteString(con, states), collapse = ", "),
    if (is.null(alias_sql)) "" else paste("AND", alias_sql)))$state)))
  ids <- inputs_dt[in_state %in% found, input_id]
  if (!length(ids)) return(.empty_path_result())
  list(matches = NULL, diagnostics = data.table(
    input_id = ids, candidate_count = 1L, retained_count = 0L, best_score = NA_real_))
}

.match_state_duckdb <- function(con, inputs_dt, max_results, min_score,
                                weights, include_custom, verbose = FALSE,
                                alias_types = NULL) {
  if (nrow(inputs_dt) == 0L) return(.empty_path_result())

  # With no street, number or lot ("QLD", "BRISBANE QLD") nothing narrows the
  # search: every address in the state would be scored, to reach a score known
  # beforehand to fall short. Such inputs have candidates but no match.
  hopeless <- .state_score_ceiling(inputs_dt, weights) < min_score
  if (any(hopeless)) {
    rest <- .match_state_duckdb(con, inputs_dt[!hopeless], max_results, min_score,
                                weights, include_custom, verbose, alias_types)
    return(.combine_path_results(rest, .state_seen(
      con, inputs_dt[hopeless], include_custom, alias_types), max_results))
  }

  # Without a street name, no street in the state can be ruled out, and pairing
  # each such input with all of them would cost far more than the number joins.
  # Score those inputs separately, unpruned.
  nameless <- is.na(inputs_dt$in_street_name)
  if (min_score > 0 && any(nameless) && !all(nameless)) {
    parts <- lapply(list(inputs_dt[!nameless], inputs_dt[nameless]),
      .match_state_duckdb, con = con, max_results = max_results,
      min_score = min_score, weights = weights, include_custom = include_custom,
      verbose = verbose, alias_types = alias_types)
    return(.combine_path_results(parts[[1L]], parts[[2L]], max_results))
  }

  duckdb::duckdb_register(con, "__gnafr_st_inputs__", inputs_dt, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_st_inputs__"), silent = TRUE))

  alias_sql <- .alias_type_sql(alias_types)
  join_on  <- "g.state = i.in_state"
  # A state is a very wide block. With a score cutoff, prune its streets first;
  # otherwise split the number predicate into selective joins. Either way only
  # rows passing the postcode path's number pre-filter are scored.
  street_block <- if (min_score > 0 && !any(nameless)) c(state = "in_state")
  split_number <- is.null(street_block)
  no_postcode <- all(is.na(inputs_dt$in_postcode))
  pre_filt <- paste(
    "i.in_state IS NOT NULL",
    if (!split_number) paste("AND", .number_prefilter_sql()) else "",
    if (!is.null(alias_sql)) paste("AND", alias_sql) else ""
  )

  res <- .run_duckdb_score_query(
    con, "__gnafr_st_inputs__", "gnaf_addresses",
    join_on, pre_filt, weights, max_results, min_score, verbose,
    label = "gnaf_addresses (state)", split_number = split_number,
    street_block = street_block, no_postcode = no_postcode
  )

  if (include_custom && .table_has_rows(con, "custom_addresses")) {
    r2 <- .run_duckdb_score_query(
      con, "__gnafr_st_inputs__", "custom_addresses",
      join_on, pre_filt, weights, max_results, min_score, verbose,
      label = "custom_addresses (state)", split_number = split_number,
      street_block = street_block, no_postcode = no_postcode
    )
    res <- .combine_path_results(res, r2, max_results)
  }

  res
}

# Recovers a locality that address_parse() lost because, with no comma to
# mark the street/suburb boundary, its rightmost apparent street-type word
# was actually part of the suburb name (e.g. "Edge Hill" - EDGE is a
# legitimate street type; .LOCALITY_COLLISION_WORDS in R/parse.R already
# handles some of these, but it's a fixed word list checked without any
# database access, so it can't be complete, and its "search one word further
# left" strategy still fails when *both* words of a two-word suburb collide
# with the vocabulary, e.g. "River Heights" - RIVER is also a street type).
# The shape that reaches here is the suburb standing alone after the number,
# as in "12 RIVER HEIGHTS QLD 4059" (street RIVER, type HEIGHTS, locality NA).
# An input that also carries a real street name, such as "190 MUSGRAVE RIVER
# HEIGHTS QLD 4059", parses to locality "HEIGHTS" instead and so is not
# recovered here - it is left to the locality fallback's fuzzy suburb search.
#
# Targets only the unambiguous signature of this failure: in_locality is NA
# but there's leftover street text and a parsed postcode. Reconstructs the
# original comma-less tail (in_street_name + in_street_type + in_street_suffix,
# in that left-to-right order - the same order the non-comma parser emits
# them in) and checks whether its last 1-3 words are an exact, known locality
# for that postcode (longest match wins, so "RIVER HEIGHTS" isn't shadowed by
# "HEIGHTS" alone). When one is found, the remaining prefix is re-resolved
# into street_name/street_type with .resolve_boundary_street_types() - the
# same function the comma-hint path already uses - so the fix is: treat the
# newly-found boundary exactly like a comma would have been treated. Modifies
# `parsed` in place; does nothing to rows that already have a locality.
# If exact recovery fails, a unique multi-word suffix within one edit of a
# locality in the supplied postcode/state can establish the boundary. Keep
# the input spelling so the scorer still sees the typo, rather than awarding
# full agreement simply because the reference helped locate the boundary.
# Adjacent letter swaps count as one edit (UBRLEIGH -> BURLEIGH); ordinary
# Levenshtein distance counts them as two and misses this common typing error.
.recover_missing_locality <- function(con, parsed) {
  candidates <- parsed[
    is.na(in_locality) & !is.na(in_street_name) & !is.na(in_postcode),
    .(input_id, in_postcode, in_state, in_street_name, in_street_type, in_street_suffix)
  ]
  if (nrow(candidates) == 0L) return(invisible(NULL))

  candidates[, remainder := trimws(paste(
    fifelse(is.na(in_street_name), "", in_street_name),
    fifelse(is.na(in_street_type), "", in_street_type),
    fifelse(is.na(in_street_suffix), "", in_street_suffix)
  ))]
  words <- strsplit(candidates$remainder, "\\s+")
  n_words <- lengths(words)

  best_locality <- rep(NA_character_, nrow(candidates))
  best_prefix <- rep(NA_character_, nrow(candidates))
  # Longest candidate suffix first, so a genuine two-word locality isn't
  # shadowed by a shorter partial match that also happens to be real
  # elsewhere (e.g. "HEIGHTS" alone is a real locality in other postcodes).
  for (k in 3:1) {
    open <- is.na(best_locality) & n_words > k
    if (!any(open)) next
    idx <- which(open)
    suffix <- vapply(words[idx], function(w) paste(utils::tail(w, k), collapse = " "), character(1L))
    prefix <- vapply(words[idx], function(w) paste(utils::head(w, length(w) - k), collapse = " "), character(1L))
    check <- data.table(row = idx, postcode = candidates$in_postcode[idx],
                        state = candidates$in_state[idx], suffix = suffix)
    duckdb::duckdb_register(con, "__gnafr_locrecover__", check, overwrite = TRUE)
    hits <- tryCatch(
      setDT(DBI::dbGetQuery(con, "
        SELECT DISTINCT c.row
        FROM __gnafr_locrecover__ c
        JOIN gnaf_locality_index l
          ON l.postcode = c.postcode AND l.locality_name = c.suffix
         AND (c.state IS NULL OR l.state = c.state)
      ")),
      finally = try(duckdb::duckdb_unregister(con, "__gnafr_locrecover__"), silent = TRUE)
    )
    if (nrow(hits) == 0L) next
    matched_rows <- match(hits$row, idx)
    best_locality[idx[matched_rows]] <- suffix[matched_rows]
    best_prefix[idx[matched_rows]] <- prefix[matched_rows]
  }

  # Batch only unresolved multi-word tails. Requiring a unique locality AND
  # boundary avoids guessing between multiple plausible splits. A lone THE
  # cannot supply a street name after removing the putative locality.
  fuzzy_checks <- lapply(3:2, function(k) {
    idx <- which(is.na(best_locality) & n_words > k)
    if (length(idx) == 0L) return(NULL)
    data.table(
      row = idx, postcode = candidates$in_postcode[idx],
      state = candidates$in_state[idx],
      suffix = vapply(words[idx], function(w) paste(utils::tail(w, k), collapse = " "), character(1L)),
      prefix = vapply(words[idx], function(w) paste(utils::head(w, length(w) - k), collapse = " "), character(1L))
    )
  })
  fuzzy_checks <- rbindlist(fuzzy_checks)
  if (nrow(fuzzy_checks) > 0L) {
    fuzzy_checks <- fuzzy_checks[nchar(suffix) >= 5L & prefix != "THE"]
  }
  if (nrow(fuzzy_checks) > 0L) {
    duckdb::duckdb_register(con, "__gnafr_locrecover__", fuzzy_checks, overwrite = TRUE)
    hits <- tryCatch(
      setDT(DBI::dbGetQuery(con, "
        SELECT c.row, MIN(c.suffix) AS suffix, MIN(c.prefix) AS prefix
        FROM __gnafr_locrecover__ c
        JOIN gnaf_locality_index l
          ON l.postcode = c.postcode
         AND (c.state IS NULL OR l.state = c.state)
        WHERE ABS(LENGTH(l.locality_name) - LENGTH(c.suffix)) <= 1
          AND LENGTH(l.locality_name) - LENGTH(REPLACE(l.locality_name, ' ', ''))
            = LENGTH(c.suffix) - LENGTH(REPLACE(c.suffix, ' ', ''))
          AND damerau_levenshtein(l.locality_name, c.suffix) = 1
        GROUP BY c.row
        HAVING COUNT(DISTINCT l.locality_name) = 1
           AND COUNT(DISTINCT c.suffix) = 1
      ")),
      finally = try(duckdb::duckdb_unregister(con, "__gnafr_locrecover__"), silent = TRUE)
    )
    if (nrow(hits) > 0L) {
      best_locality[hits$row] <- hits$suffix
      best_prefix[hits$row] <- hits$prefix
    }
  }

  recovered <- which(!is.na(best_locality))
  if (length(recovered) == 0L) return(invisible(NULL))

  # The parser has already expanded ST to SAINT inside the street name; at the
  # end of the street it was the street type ("LAMBERT ST KANGAROO PNT").
  best_prefix[recovered] <- sub(" SAINT$", " ST", best_prefix[recovered])
  resources <- .get_parser_resources()
  resolved <- .resolve_boundary_street_types(
    best_prefix[recovered], rep(TRUE, length(recovered)), resources
  )
  street_name <- ifelse(
    is.na(resolved$start), best_prefix[recovered],
    trimws(substr(best_prefix[recovered], 1L, resolved$start - 1L))
  )
  parsed[
    match(candidates$input_id[recovered], input_id),
    `:=`(
      in_locality = best_locality[recovered],
      in_street_name = street_name,
      in_street_type = resolved$canonical,
      in_street_suffix = NA_character_
    )
  ]
  invisible(NULL)
}

.match_locality_duckdb <- function(con, inputs_dt, max_results, min_score,
                                   weights, include_custom, verbose = FALSE,
                                   alias_types = NULL) {
  if (nrow(inputs_dt) == 0L || !any(!is.na(inputs_dt$in_locality)))
    return(.empty_path_result())

  duckdb::duckdb_register(con, "__gnafr_loc_inputs__", inputs_dt, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_loc_inputs__"), silent = TRUE))

  # Resolve exact locality names with an equi-join. Only genuinely noisy
  # locality tokens pay for an all-locality Jaro-Winkler comparison.
  loc_map <- setDT(DBI::dbGetQuery(con, "
    SELECT DISTINCT i.input_id, l.postcode AS alt_postcode
    FROM __gnafr_loc_inputs__ i
    JOIN gnaf_locality_index l
      ON l.locality_name = i.in_locality
     AND (i.in_state IS NULL OR l.state = i.in_state)
    WHERE i.in_locality IS NOT NULL
  "))

  fuzzy_inputs <- unique(inputs_dt[
    !input_id %in% loc_map$input_id & !is.na(in_locality),
    .(input_id, in_locality, in_state)
  ])
  if (nrow(fuzzy_inputs) > 0L) {
    # Many inputs share the same misspelt locality. Score each locality/state
    # pair once, then expand its postcode choices back to the original inputs.
    fuzzy_inputs[, locality_id := .GRP, by = .(in_locality, in_state)]
    fuzzy_keys <- unique(fuzzy_inputs[, .(locality_id, in_locality, in_state)])
    duckdb::duckdb_register(
      con, "__gnafr_fuzzy_loc_inputs__", fuzzy_keys, overwrite = TRUE
    )
    on.exit(try(
      duckdb::duckdb_unregister(con, "__gnafr_fuzzy_loc_inputs__"),
      silent = TRUE
    ), add = TRUE)
    fuzzy_map <- setDT(DBI::dbGetQuery(con, "
      WITH similarities AS (
        SELECT i.locality_id, l.postcode AS alt_postcode,
               jaro_winkler_similarity(l.locality_name, i.in_locality) AS similarity
        FROM __gnafr_fuzzy_loc_inputs__ i
        JOIN gnaf_locality_index l
          ON i.in_state IS NULL OR l.state = i.in_state
      ), postcodes AS (
        SELECT locality_id, alt_postcode, MAX(similarity) AS similarity
        FROM similarities
        WHERE similarity >= 0.85
        GROUP BY locality_id, alt_postcode
      ), ranked AS (
        SELECT *, ROW_NUMBER() OVER (
          PARTITION BY locality_id ORDER BY similarity DESC, alt_postcode
        ) AS locality_rank
        FROM postcodes
      )
      SELECT DISTINCT locality_id, alt_postcode
      FROM ranked
      WHERE locality_rank <= 5
    "))
    fuzzy_map <- fuzzy_inputs[fuzzy_map, on = "locality_id",
                              nomatch = 0L, allow.cartesian = TRUE][
      , .(input_id, alt_postcode)
    ]
    loc_map <- unique(rbindlist(list(loc_map, fuzzy_map), use.names = TRUE))
  }

  offsets <- inputs_dt[
    !input_id %in% loc_map$input_id & !is.na(in_postcode),
    .(alt_postcode = in_postcode + c(-3L, -2L, -1L, 1L, 2L, 3L)),
    by = input_id
  ]
  alt_map <- unique(rbindlist(list(loc_map, offsets), use.names = TRUE))
  if (nrow(alt_map) == 0L) return(.empty_path_result())

  expanded <- inputs_dt[alt_map, on = "input_id", nomatch = 0L]
  expanded <- expanded[
    is.na(in_postcode) | is.na(alt_postcode) | alt_postcode != in_postcode
  ]
  if (nrow(expanded) == 0L) return(.empty_path_result())
  duckdb::duckdb_register(
    con, "__gnafr_loc_expanded__", expanded, overwrite = TRUE
  )
  on.exit(try(
    duckdb::duckdb_unregister(con, "__gnafr_loc_expanded__"), silent = TRUE
  ), add = TRUE)

  alias_sql <- .alias_type_sql(alias_types)
  # This path never splits the number predicate: it runs on a small set of weak
  # inputs, where the six extra passes over gnaf_addresses dwarf any selectivity
  # they buy (measured 1.3x to 4x slower on QLD from 2,000 to 30,000 inputs).
  pre_filter <- paste(
    .number_prefilter_sql(),
    if (!is.null(alias_sql)) paste("AND", alias_sql) else ""
  )
  street_block <- if (min_score > 0) c(postcode = "alt_postcode")
  res <- .run_duckdb_score_query(
    con, "__gnafr_loc_expanded__", "gnaf_addresses",
    "g.postcode = i.alt_postcode", pre_filter,
    weights, max_results, min_score, verbose,
    label = "gnaf_addresses (locality)", street_block = street_block
  )
  if (include_custom && .table_has_rows(con, "custom_addresses")) {
    custom <- .run_duckdb_score_query(
      con, "__gnafr_loc_expanded__", "custom_addresses",
      "g.postcode = i.alt_postcode", pre_filter,
      weights, max_results, min_score, verbose,
      label = "custom_addresses (locality)", street_block = street_block
    )
    res <- .combine_path_results(res, custom, max_results)
  }
  res
}

# Street-number-relaxed fallback: the number pre-filter shared by every path
# above (.number_prefilter_sql()) excludes a candidate from the SQL join -
# before street name is ever scored - whenever its number doesn't match or
# overlap the input's. A real row on the correct street at a *different*
# number is therefore invisible to every path above, no matter how strong the
# street/suburb/postcode match would otherwise be, so a coincidentally
# numbered but wrong street can win by default. Drops the number constraint
# entirely and joins on street_name instead, so .run_duckdb_score_query()'s
# existing, already-calibrated scoring can compare "right street, honestly
# low number score" against whatever else was found on its own merits -
# nothing about scoring changes here, only which candidates are visible to it.
.match_street_number_relaxed_duckdb <- function(con, inputs_dt, max_results, min_score,
                                                weights, include_custom,
                                                verbose = FALSE, alias_types = NULL) {
  if (nrow(inputs_dt) == 0L) return(.empty_path_result())

  has_pc <- inputs_dt[!is.na(in_postcode)]
  no_pc  <- inputs_dt[is.na(in_postcode) & !is.na(in_state)]

  alias_sql <- .alias_type_sql(alias_types)
  pre_filter <- paste("TRUE", if (!is.null(alias_sql)) paste("AND", alias_sql) else "")

  res <- .empty_path_result()

  if (nrow(has_pc) > 0L) {
    duckdb::duckdb_register(con, "__gnafr_snr_pc__", has_pc, overwrite = TRUE)
    on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_snr_pc__"), silent = TRUE))
    join_on <- "g.postcode = i.in_postcode AND {eff_street_name} = i.in_street_name"
    pc_res <- .run_duckdb_score_query(
      con, "__gnafr_snr_pc__", "gnaf_addresses",
      join_on, pre_filter, weights, max_results, min_score, verbose,
      label = "gnaf_addresses (street-number relaxed, postcode)"
    )
    res <- .combine_path_results(res, pc_res, max_results)
    if (include_custom && .table_has_rows(con, "custom_addresses")) {
      pc_custom <- .run_duckdb_score_query(
        con, "__gnafr_snr_pc__", "custom_addresses",
        join_on, pre_filter, weights, max_results, min_score, verbose,
        label = "custom_addresses (street-number relaxed, postcode)"
      )
      res <- .combine_path_results(res, pc_custom, max_results)
    }
  }

  if (nrow(no_pc) > 0L) {
    duckdb::duckdb_register(con, "__gnafr_snr_st__", no_pc, overwrite = TRUE)
    on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_snr_st__"), silent = TRUE), add = TRUE)
    join_on <- "g.state = i.in_state AND {eff_street_name} = i.in_street_name"
    # A street name can hold thousands of addresses across a state. With no
    # postcode to score, one whose number earns nothing may be unable to reach
    # the cutoff whatever else agrees: then only score those whose number can.
    # The others still count as seen, for match_status.
    number_needed <- sum(ceiling(unlist(
      weights[c("suburb", "street_name", "street_type", "flat")]))) < min_score
    state_filter <- if (number_needed) paste(pre_filter, "AND", .number_credit_sql()) else pre_filter
    if (number_needed) res <- .combine_path_results(res, .state_street_seen(
      con, "__gnafr_snr_st__", "gnaf_addresses", alias_sql), max_results)
    st_res <- .run_duckdb_score_query(
      con, "__gnafr_snr_st__", "gnaf_addresses",
      join_on, state_filter, weights, max_results, min_score, verbose,
      label = "gnaf_addresses (street-number relaxed, state)"
    )
    res <- .combine_path_results(res, st_res, max_results)
    if (include_custom && .table_has_rows(con, "custom_addresses")) {
      st_custom <- .run_duckdb_score_query(
        con, "__gnafr_snr_st__", "custom_addresses",
        join_on, pre_filter, weights, max_results, min_score, verbose,
        label = "custom_addresses (street-number relaxed, state)"
      )
      res <- .combine_path_results(res, st_custom, max_results)
    }
  }

  res
}

# The inputs whose street name exists in their state, as diagnostics rows: a
# candidate was seen, none kept.
.state_street_seen <- function(con, inputs_tbl, gnaf_tbl, alias_sql = NULL) {
  seen <- DBI::dbGetQuery(con, sprintf("
    SELECT DISTINCT i.input_id FROM %1$s i
    JOIN (
      SELECT DISTINCT g.state, %2$s AS street_name FROM %3$s g %4$s %5$s
    ) s ON s.state = i.in_state AND s.street_name = i.in_street_name",
    inputs_tbl,
    if (DBI::dbExistsTable(con, "gnaf_street_type_index"))
      "COALESCE(sti.effective_name, g.street_name)" else "g.street_name",
    gnaf_tbl,
    if (DBI::dbExistsTable(con, "gnaf_street_type_index"))
      "LEFT JOIN gnaf_street_type_index sti ON g.street_type IS NULL AND sti.street_name = g.street_name" else "",
    if (is.null(alias_sql)) "" else paste("WHERE", alias_sql)))$input_id
  list(matches = NULL, diagnostics = data.table(
    input_id = seen, candidate_count = 1L, retained_count = 0L, best_score = NA_real_))
}

# Street-only fallback: match against alias_type = 'street_only' records only.
# Fired for inputs that survived all other paths without a match.
# number_first on these records is NULL, so numbered inputs score 0 for number
# but can still reach min_score via postcode + suburb + street name/type.
.match_street_only_duckdb <- function(con, inputs_dt, max_results, min_score,
                                      weights, verbose = FALSE) {
  if (nrow(inputs_dt) == 0L) return(.empty_path_result())

  duckdb::duckdb_register(con, "__gnafr_so_inputs__", inputs_dt, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_so_inputs__"), silent = TRUE))

  join_on  <- "g.postcode = i.in_postcode AND g.alias_type = 'street_only'"
  pre_filt <- "i.in_postcode IS NOT NULL AND g.alias_type = 'street_only'"

  .run_duckdb_score_query(
    con, "__gnafr_so_inputs__", "gnaf_addresses",
    join_on, pre_filt, weights, max_results, min_score, verbose,
    label = "gnaf_addresses (street_only)"
  )
}

.empty_result <- function() {
  data.table(
    input_id = integer(), input_raw = character(), input_standardised = character(),
    match_rank = integer(), matched = logical(), match_status = character(),
    match_basis = character(),
    total_score = integer(),
    score_postcode = integer(), score_suburb = integer(),
    score_street_name = integer(), score_street_type = integer(),
    score_number = integer(), score_flat = integer(),
    address_detail_pid = character(), address_label = character(),
    address_site_name = character(), building_name = character(),
    flat_type = character(), flat_number = character(),
    level_type = character(), level_number = character(), lot_number = character(),
    number_first = integer(), number_last = integer(),
    street_name = character(), street_type = character(),
    street_suffix = character(),
    locality_name = character(), state = character(),
    postcode = integer(), longitude = numeric(), latitude = numeric(),
    source = character(), alias_type = character(),
    alias_principal = character(), principal_pid = character(),
    primary_secondary = character(), primary_pid = character(),
    geocode_type = character(), date_created = as.Date(character()),
    legal_parcel_id = character(), mb_code = character(),
    in_postcode = integer(), in_state = character(), in_locality = character(),
    in_street_name = character(), in_street_type = character(),
    in_street_suffix = character(), in_number_first = integer(),
    in_number_last = integer(), in_flat_type = character(),
    in_flat_number = character(), in_level_type = character(),
    in_level_number = character(), in_lot_number = character(),
    in_building_name = character()
  )
}

.empty_path_result <- function() {
  list(matches = NULL, diagnostics = NULL)
}

.deduplicate_match_inputs <- function(parsed) {
  if (nrow(parsed) == 0L) {
    return(list(inputs = parsed, fanout = data.table(
      input_id = integer(), match_input_id = integer()
    )))
  }
  signature_cols <- c(
    setdiff(
      grep("^in_", names(parsed), value = TRUE),
      c("input_id", "input_raw", "input_standardised")
    ),
    "input_standardised"
  )
  signature_cols <- unique(signature_cols[signature_cols %in% names(parsed)])
  inputs <- unique(parsed, by = signature_cols)
  lookup <- inputs[, c("input_id", signature_cols), with = FALSE]
  setnames(lookup, "input_id", "match_input_id")
  fanout <- lookup[parsed, on = signature_cols, nomatch = 0L, allow.cartesian = TRUE,
                   .(input_id = i.input_id, match_input_id)]
  list(inputs = inputs, fanout = fanout)
}

.fanout_match_rows <- function(rows, fanout) {
  if (is.null(rows) || nrow(rows) == 0L || nrow(fanout) == 0L) return(rows)
  out <- merge(
    fanout, rows,
    by.x = "match_input_id", by.y = "input_id",
    all = FALSE, sort = FALSE, allow.cartesian = TRUE
  )
  out[, match_input_id := NULL]
  setcolorder(out, c("input_id", setdiff(names(out), "input_id")))
  out
}

.standardise_input <- function(parsed) {
  missing_column <- function(name, mode = "character") {
    if (name %in% names(parsed)) return(parsed[[name]])
    switch(mode,
      integer = rep(NA_integer_, nrow(parsed)),
      rep(NA_character_, nrow(parsed))
    )
  }
  postcode_chr <- ifelse(is.na(parsed$in_postcode), NA_character_, as.character(parsed$in_postcode))
  number_suffix <- missing_column("in_number_suffix")
  suffix_chr <- ifelse(is.na(number_suffix), "", number_suffix)
  number_chr <- ifelse(
    is.na(parsed$in_number_first),
    NA_character_,
    ifelse(
      is.na(parsed$in_number_last),
      paste0(parsed$in_number_first, suffix_chr),
      paste0(parsed$in_number_first, suffix_chr, "-", parsed$in_number_last)
    )
  )
  flat_chr <- ifelse(
    !is.na(parsed$in_flat_type) & !is.na(parsed$in_flat_number),
    paste(parsed$in_flat_type, parsed$in_flat_number),
    ifelse(!is.na(parsed$in_flat_number), parsed$in_flat_number, NA_character_)
  )
  in_level_type <- missing_column("in_level_type")
  in_level_number <- missing_column("in_level_number")
  in_lot_number <- missing_column("in_lot_number")
  level_chr <- ifelse(
    !is.na(in_level_type) & !is.na(in_level_number),
    paste(in_level_type, in_level_number),
    ifelse(!is.na(in_level_number), in_level_number, NA_character_)
  )
  lot_chr <- ifelse(
    !is.na(in_lot_number), paste("LOT", in_lot_number),
    NA_character_
  )

  line_one <- .collapse_address_parts(
    parsed$in_building_name,
    flat_chr,
    level_chr,
    lot_chr,
    number_chr,
    parsed$in_street_name,
    parsed$in_street_type,
    parsed$in_street_suffix
  )
  line_two <- .collapse_address_parts(parsed$in_locality, parsed$in_state, postcode_chr)

  out <- ifelse(
    !is.na(line_one) & !is.na(line_two),
    paste(line_one, line_two, sep = ", "),
    ifelse(!is.na(line_one), line_one, line_two)
  )
  out[nzchar(out) == FALSE] <- NA_character_
  out
}

.collapse_address_parts <- function(...) {
  parts <- list(...)
  parts <- lapply(parts, function(x) ifelse(is.na(x), "", as.character(x)))
  out <- do.call(paste, c(parts, sep = " "))
  out <- trimws(gsub("\\s+", " ", out))
  out[out == ""] <- NA_character_
  out
}

.append_match_status <- function(out, parsed, diagnostics) {
  diagnostic_dt <- rbindlist(diagnostics, fill = TRUE, use.names = TRUE)
  if (nrow(diagnostic_dt) > 0L) {
    diagnostic_dt <- diagnostic_dt[, .(
      candidate_count = sum(candidate_count, na.rm = TRUE),
      retained_count = sum(retained_count, na.rm = TRUE),
      best_score = suppressWarnings(max(best_score, na.rm = TRUE))
    ), by = input_id]
    diagnostic_dt[!is.finite(best_score), best_score := NA_real_]
    out <- diagnostic_dt[out, on = "input_id"]
  } else {
    out[, `:=`(candidate_count = NA_integer_, retained_count = NA_integer_, best_score = NA_real_)]
  }

  # Ladder re-ranking marks inputs whose candidates all fell under min_score.
  below <- if (".ladder_below" %in% names(out)) out$.ladder_below %in% TRUE else FALSE
  out[, match_status := fifelse(
    matched,
    "matched",
    fifelse(
      below | (!is.na(candidate_count) & candidate_count > 0L &
                 (is.na(retained_count) | retained_count == 0L)),
      "below_min_score",
      fifelse(
        is.na(in_street_name) | (is.na(in_postcode) & is.na(in_state) & is.na(in_locality)),
        "insufficient_parse",
        "no_candidate"
      )
    )
  )]

  out[, c("candidate_count", "retained_count", "best_score") := NULL]
  if (".ladder_below" %in% names(out)) out[, .ladder_below := NULL]
  out
}

# Deterministic address_detail_pid lookup. `pids` is row-parallel to
# `addresses` (NA / blank = none supplied for that row). A supplied PID is an
# explicit instruction, so this bypasses parsing, scoring, the match cache and
# the alias_types filter entirely: the named row is the answer. Returns NULL
# when no supplied PID resolves, otherwise list(rows, parsed, ids) in exactly
# the shape .exact_index_match() returns, so both share the fast-path merge.
.pid_match <- function(con, pids, addresses, include_custom, weights, normalize) {
  pids <- trimws(pids)
  usable <- !is.na(pids) & nzchar(pids)
  if (!any(usable)) return(NULL)

  wanted <- data.table(address_detail_pid = unique(pids[usable]))
  duckdb::duckdb_register(con, "__gnafr_pid_in__", wanted, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_pid_in__"), silent = TRUE))

  tables <- "gnaf_addresses"
  if (isTRUE(include_custom) && .table_has_rows(con, "custom_addresses"))
    tables <- c(tables, "custom_addresses")
  hits <- rbindlist(lapply(tables, function(tbl) {
    setDT(DBI::dbGetQuery(con, sprintf(
      "SELECT %s FROM %s g JOIN __gnafr_pid_in__ p USING (address_detail_pid)",
      .GNAF_SELECT_COLS, tbl
    )))
  }), use.names = TRUE, fill = TRUE)
  if (nrow(hits) == 0L) return(NULL)
  # gnaf_addresses is queried first, so a PID present in both tables keeps its
  # GNAF row.
  hits <- unique(hits, by = "address_detail_pid")

  ids <- which(usable)
  at  <- match(pids[ids], hits$address_detail_pid)
  ids <- ids[!is.na(at)]
  at  <- at[!is.na(at)]
  if (length(ids) == 0L) return(NULL)

  rows <- hits[at]
  scores <- .perfect_scores(weights)
  for (nm in names(scores)) set(rows, j = nm, value = scores[[nm]])
  rows[, `:=`(match_basis = "address_detail_pid", match_rank = 1L,
              input_id = ids)]
  # Echo back whatever the caller actually supplied for the row.
  raw <- fifelse(is.na(addresses[ids]), pids[ids], addresses[ids])
  list(rows = rows,
       parsed = .exact_hit_parsed(rows, raw, con, normalize),
       ids = ids)
}

# Exact address_label pass: returns scored candidate pairs for any input whose
# standardised text (uppercased, abbreviations expanded) matches a GNAF
# address_label exactly. Keying on the standardised form rather than the raw
# input means common abbreviations ("St" vs "Street") still hit this fast path
# instead of falling through to component matching. Both paths respect the
# same alias filters; linked-address resolution happens after final ranking.
.exact_label_match <- function(con, parsed, include_custom, alias_types = NULL,
                                weights = .default_match_weights(),
                                min_score = 0L) {
  std_upper <- unique(toupper(trimws(parsed$input_standardised)))
  std_upper <- std_upper[nzchar(std_upper) & !is.na(std_upper)]
  if (length(std_upper) == 0L) return(NULL)

  # Register as a virtual table so DuckDB can hash-join instead of scanning
  # with a 50k-item IN() literal (which kills the query planner at scale).
  lkp <- data.table(lbl_key = std_upper)
  duckdb::duckdb_register(con, "__gnafr_exact_lkp__", lkp, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_exact_lkp__"), silent = TRUE))

  alias_sql   <- .alias_type_sql(alias_types)
  alias_where <- if (!is.null(alias_sql)) sprintf("\n     AND %s", alias_sql) else ""

  label_candidates <- function(table) {
    label_join <- sprintf(
      "FROM %s g JOIN __gnafr_exact_lkp__ l ON g.address_label = l.lbl_key%s",
      table, alias_where
    )
    # On the QLD database the direct indexed join wins through 50 distinct
    # labels. Above that it scans wide address columns even for a batch of
    # misses. Collect row IDs first so only hits need those columns.
    sql <- if (length(std_upper) <= 50L) {
      sprintf("SELECT %s %s", .GNAF_SELECT_COLS, label_join)
    } else {
      sprintf(
        "WITH label_hits AS MATERIALIZED (SELECT g.rowid AS rid %s)
         SELECT %s FROM %s g JOIN label_hits h ON g.rowid = h.rid",
        label_join, .GNAF_SELECT_COLS, table
      )
    }
    setDT(DBI::dbGetQuery(con, sql))
  }
  cands <- label_candidates("gnaf_addresses")

  if (include_custom && .table_has_rows(con, "custom_addresses")) {
    cands <- rbindlist(list(cands, label_candidates("custom_addresses")), fill = TRUE)
  }

  if (nrow(cands) == 0L) return(NULL)

  cands[, lbl_key := toupper(trimws(address_label))]
  pi <- copy(parsed)
  pi[, lbl_key := toupper(trimws(input_standardised))]

  joined <- cands[pi, on = "lbl_key", nomatch = 0L, allow.cartesian = TRUE]
  joined[, lbl_key := NULL]
  if (nrow(joined) == 0L) return(NULL)

  # Overlay the backfilled name/type split for rows whose street_type is
  # blank (see gnaf_rebuild_street_type_index()), matching the SQL bulk
  # path's use of the same index, so this fast path scores consistently.
  if (anyNA(joined$street_type) && DBI::dbExistsTable(con, "gnaf_street_type_index")) {
    sti <- setDT(DBI::dbGetQuery(con,
      "SELECT street_name, effective_name, effective_type FROM gnaf_street_type_index"))
    if (nrow(sti) > 0L) {
      joined[sti, on = "street_name",
        `:=`(street_name = fifelse(is.na(street_type), i.effective_name, street_name),
             street_type = fifelse(is.na(street_type), i.effective_type, street_type))]
    }
  }

  joined <- .score_pairs(joined, weights = weights)
  .set_exact_match_basis(joined, con)
  joined <- joined[total_score >= min_score]
  if (nrow(joined) == 0L) return(NULL)
  joined[, match_rank := 1L]
  joined
}

.cli_match_step <- function(verbose, text) {
  if (isTRUE(verbose)) cli::cli_alert_info(text)
}

.cli_match_detail <- function(verbose, text) {
  if (isTRUE(verbose)) cli::cli_li(text)
}

.cli_match_alert <- function(verbose, level, text) {
  if (!isTRUE(verbose)) return(invisible(NULL))

  switch(
    level,
    warning = cli::cli_alert_warning(text),
    danger = cli::cli_alert_danger(text),
    success = cli::cli_alert_success(text),
    cli::cli_alert_info(text)
  )
}

.cli_match_summary <- function(verbose, parsed, out, total_timer,
                               verbose_stats = NULL) {
  if (!isTRUE(verbose)) return(invisible(NULL))

  total_elapsed <- proc.time()[["elapsed"]] - total_timer
  matched_rows <- out[matched %in% TRUE]
  matched_inputs <- if (nrow(matched_rows) > 0L) uniqueN(matched_rows$input_id) else 0L
  unmatched_inputs <- nrow(parsed) - matched_inputs
  matched_pct <- if (nrow(parsed) > 0L) 100 * matched_inputs / nrow(parsed) else 0
  input_word <- if (nrow(parsed) == 1L) "row" else "rows"
  candidate_word <- if (nrow(matched_rows) == 1L) "row" else "rows"
  avg_best <- if (nrow(matched_rows) > 0L) {
    round(mean(matched_rows[match_rank == 1L, total_score]), 1)
  } else {
    NA_real_
  }

  cli::cli_h1("gnaf_match summary")
  cli::cli_alert_success(
    sprintf(
      "Matched %s of %s input %s (%s).",
      cli::col_green(format(matched_inputs, big.mark = ",")),
      cli::col_blue(format(nrow(parsed), big.mark = ",")),
      input_word,
      cli::col_green(sprintf("%.1f%%", matched_pct))
    )
  )
  cli::cli_li(
    sprintf(
      "Returned %s candidate %s after ranking and filtering.",
      cli::col_cyan(format(nrow(matched_rows), big.mark = ",")),
      candidate_word
    )
  )
  cli::cli_li(
    sprintf(
      "Unmatched inputs above min_score: %s.",
      cli::col_yellow(format(unmatched_inputs, big.mark = ","))
    )
  )
  if (!is.null(verbose_stats)) {
    if (isTRUE(verbose_stats$pid_inputs > 0L)) {
      cli::cli_li(
        sprintf(
          "Deterministic address_detail_pid matches: %s in %s.",
          cli::col_green(format(verbose_stats$pid_inputs, big.mark = ",")),
          cli::col_cyan(sprintf("%.2fs", verbose_stats$pid_elapsed))
        )
      )
    }
    if (isTRUE(verbose_stats$fast_inputs > 0L)) {
      cli::cli_li(
        sprintf(
          "Exact-label index matches: %s in %s.",
          cli::col_green(format(verbose_stats$fast_inputs, big.mark = ",")),
          cli::col_cyan(sprintf("%.2fs", verbose_stats$fast_elapsed))
        )
      )
    }
    cli::cli_li(
      sprintf(
        "Exact label matches: %s in %s.",
        cli::col_green(format(verbose_stats$exact_inputs, big.mark = ",")),
        cli::col_cyan(sprintf("%.2fs", verbose_stats$exact_elapsed))
      )
    )
    cli::cli_li(
      sprintf(
        "Cache matches: %s in %s.",
        cli::col_green(format(verbose_stats$cache_inputs, big.mark = ",")),
        cli::col_cyan(sprintf("%.2fs", verbose_stats$cache_elapsed))
      )
    )
    cli::cli_li(
      sprintf(
        "Slow-path matches: %s in %s.",
        cli::col_green(format(verbose_stats$slow_inputs, big.mark = ",")),
        cli::col_cyan(sprintf("%.2fs", verbose_stats$slow_elapsed))
      )
    )
  }
  if (!is.na(avg_best)) {
    cli::cli_li(sprintf("Average top-match score: %s.", cli::col_magenta(sprintf("%.1f", avg_best))))
  }
  cli::cli_text(
    sprintf(
      "Timings: parse %s, standardise %s, slow path %s, wrangle %s, total %s.",
      cli::col_cyan(sprintf("%.2fs", verbose_stats$parse_elapsed %||% 0)),
      cli::col_cyan(sprintf("%.2fs", verbose_stats$standardise_elapsed %||% 0)),
      cli::col_cyan(sprintf("%.2fs", verbose_stats$slow_elapsed %||% 0)),
      cli::col_cyan(sprintf("%.2fs", verbose_stats$wrangle_elapsed %||% 0)),
      cli::col_cyan(sprintf("%.2fs", total_elapsed))
    )
  )
}
