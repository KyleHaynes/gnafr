# Queensland geocoder comparison

The Queensland geocoder investigation found useful patterns for interpretation,
not evidence that its matching or numeric thresholds outperform gnafr.
The opt-in `gnaf_match_diagnostics()` implements completeness descriptions,
returned-candidate ambiguity, review reasons, and geocode descriptions. It does
not alter parsing, retrieval, scores, ranking, cache entries, or linked returns.

## Evidence and limits

The [linked help document](https://geocode.information.qld.gov.au/help), page 7,
maps confidence values to outcome categories, including complete, incomplete,
number-range and ambiguous subaddress matches. Its locality-alias adjustment is
three points. These rules do not establish a calibrated probability.
The [API specification](https://github.com/qld-gov-au/PLSplus-QG-spec/blob/master/swagger-v3.yml)
describes exact-to-fuzzy retrieval, locality aliases and phonetic fallbacks;
it is not the implementation of the live scoring engine.

The [current checker](https://geocode.information.qld.gov.au/validate) reports
QALI addressing and QSCF cadastral services, whereas older documents refer to
QAMF. The public site's client calls `/api/parseLocationAddress?address=...`.
Exploratory read-only probes in December 2026 observed:

| Input (Brisbane City unless specified) | Response | Score |
|---|---|---:|
| 1 William St, QLD 4000 | 1 William St, QLD 4000 | 100 |
| Same, postcode omitted | Supplied postcode 4000 | 100 |
| Same, postcode 4001 | Corrected to 4000 | 100 |
| Same, state NSW and postcode 4000 | Returned Queensland address | 100 |
| Street spelling Willaim or Wiliam | Corrected to William | 99 |
| 1 William Road | Returned William Street | 98 |
| Locality Brisbane instead of Brisbane City | Returned Brisbane City | 97 |
| 99999/1 William Street | Returned base address | 90 |
| William Street, no house number | 18 distinct addresses | 85 |
| 99999 William Street | Returned 169B William Street | 85 |
| 212 Margaret Street, QLD 4000 | 138 distinct addresses | 92 |

These are observations, not ground-truth labels or stable API guarantees.
In particular, 92 is absent from the linked table. Live behavior does not map
perfectly to that document. No response archive or independently verified
accuracy dataset was created. The single-request client's `isReview` field was
false in these examples, including ambiguous requests; it is not an acceptance
decision. The client sorts by displayed address rather than confidence.

## Adopted interpretation

`gnaf_match_diagnostics()` describes the original ranked candidate, including
when the caller returns its principal or primary. Completeness categories and
review reasons are independent of the ranking weights. All applicable reasons
are retained even when a higher-priority category is shown.

- Structural identifier/type/state conflicts take precedence.
- Missing locating identifiers, asymmetric units/levels and missing address
  components remain distinct from explicit disagreements.
- Approximate street/locality text and postcode corrections are visible without
  importing Queensland's thresholds or an arbitrary alias penalty.
- Compatible number ranges are distinguished from fully specified point numbers.
- Candidate counts use distinct original PIDs. Aliases with different PIDs count
  separately; shared coordinates or primary links never collapse units.
- One returned candidate leaves uniqueness unknown. Search completeness cannot
  be inferred from result count, `max_results`, `min_score` or a high score.
- `acceptance_status = "not_assessed"` means no listed review condition was
  detected for a complete address, not that acceptance is justified. `review`
  and `unmatched` identify other results. No automatic acceptance is enabled.
- Geocode descriptions explain the existing code's meaning, not positional
  accuracy. Unknown codes retain the original value with an unknown description.

## Evaluation before further changes

Keep the current ranker as baseline. Use independently verified labels and
freeze the reference-data snapshot and retrieval settings. Separate exact unit
identity from building-level identity; coordinates alone do not establish either.
Measure candidate recall before proposing broader retrieval. Compare false
accepts, accepted coverage and runtime on held-out cases, including unmatched
inputs in coverage denominators. Keep related addresses in the same split.

Use `dev/calibrate_match_scores.R` as the existing top-result calibration
baseline. Choose acceptance thresholds using validation labels and assess them
on a separate test set. Explicit conflicts and candidate ambiguity must remain
visible alongside any calibrated score. There are no labelled data supplied
for this change and no new production accuracy or acceptance claims.

Additional locality/alias/phonetic retrieval should be considered only after
verified candidate-recall failures. Compare existing PLI supplementation with
current QALI availability before attributing coverage differences to scoring.
Neither live-service integration nor new reference-data ingestion is introduced.
