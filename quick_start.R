# Quick start: precision geocoding with the latest gnafr
#
# Builds a fresh lookup from G-NAF and Queensland's Property Location Index
# (PLI), geocodes a few addresses and opens the geocoder app. A new database
# built this way is ready to use: there is nothing else to run or update.
#
# Downloads (unzip G-NAF; the PLI can stay zipped):
#   G-NAF (Geoscape, free): https://data.gov.au/data/dataset/geocoded-national-address-file-g-naf
#     Use the "G-NAF ... GDA2020" release; you need its Standard folder.
#   Queensland PLI (Queensland Government, free):
#     https://qldspatial.information.qld.gov.au/catalogue/custom/detail.page?fid={F878C43D-3087-4102-8F28-1CFEA49B34F1}
#     The download is DP_PROP_LOCATION_INDEX_QLD.zip.

# ---- 1. Install the latest release -----------------------------------------
# install.packages("remotes")
# remotes::install_github("KyleHaynes/gnafr")
library(gnafr)
library(data.table)

# ---- 2. Say where things are -----------------------------------------------
gnaf_dir <- "C:/temp/G-NAF/G-NAF NOVEMBER 2026/Standard"   # the Standard folder
pli_file <- "C:/temp/DP_PROP_LOCATION_INDEX_QLD.zip"
db_path  <- "C:/temp/gnafx.duckdb"                    # a new file; it is created
states   <- "QLD"                                    # or "QLD", c("QLD", "NSW")

# ---- 3. Build the lookup (once; all states take a while) -------------------
con <- gnaf_connect(db_path)
gnaf_build_db(con, gnaf_dir, states = states, sources = list(pli = pli_file))

# ---- 4. Geocode ------------------------------------------------------------
addresses <- c(
  "60 albert st brisbane city",              # no state, postcode or capitals
  "2/23 Allenby St, Spring Hill QLD 4000",   # a unit
  "100 Gorge Street Brisbane City 4000"      # a typo
)
res <- gnaf_match(addresses, con)

# One row per input. action says what to do with each match: accept, accept
# with changes (a small fix, explained in action_reason) or review (check it
# yourself). For a file: res <- gnaf_match(my_data$address, con)
res[, .(input_raw, address_label, confidence, action, action_reason,
        longitude, latitude)]

gnaf_disconnect(con)

# ---- 5. The geocoder app ---------------------------------------------------
# Single searches with the working shown, batches from a CSV, a map, and every
# step written out as an R script.
gnaf_app(db_path = db_path)

# Next time, skip the build: library(gnafr); con <- gnaf_connect("C:/data/gnaf.duckdb")
