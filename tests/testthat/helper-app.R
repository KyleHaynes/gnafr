# A small lookup with two addresses on one street, and test settings for the
# app: cache off, so each run is worked out afresh.
.app_test_db <- function(path) {
  con <- gnaf_connect(path)
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = c("G1", "G2"), address_label = c("10 TEST ROAD, BRISBANE QLD 4000", "12 TEST ROAD, BRISBANE QLD 4000"),
    number_first = c(10L, 12L), street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE",
    state = "QLD", postcode = 4000L, longitude = 153, latitude = -27, source = "gnaf"))
  gnaf_disconnect(con)
}

.app_test_settings <- function(session) {
  session$setInputs(max_results = 2L, min_score = 40L, w_postcode = 12, w_suburb = 12,
    w_street_name = 16, w_street_type = 10, w_number = 30, w_flat = 20, normalize = TRUE,
    fallback_threshold = 90L, cache_threshold = 95L, locality_fallback = TRUE,
    street_number_fallback = TRUE, include_custom = TRUE, include_aliases = TRUE,
    scoring = "ladder", sources = TRUE, cache = FALSE)
}

# Five rows for review projects: two accepts, two reviews and one no match.
.project_test_rows <- function() data.frame(
  id = 1:5,
  addr = c("10 TEST RD, BRISBANE QLD 4000",     # 1 accept: no review needed
           "11 TEST ROAD, BRISBANE QLD 4000",   # 2 review: 10 and 12 tie on the street
           "zzz nowhere",                       # 3 no match
           "TEST ROAD, BRISBANE QLD 4000",      # 4 review: no number
           "12 TEST ROAD, BRISBANE QLD 4000"),  # 5 accept
  stringsAsFactors = FALSE)

