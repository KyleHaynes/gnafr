# Boundary layers (#58, #57 step 5): read, standardise, and give every address
# all of its areas.

skip_if_not_installed("sf")

# Two areas that overlap: A (152.9-153.1) and B (153.05-153.2), both
# -27.1 to -26.9. A third, C, is empty and must be dropped.
.boundary_test_shapes <- function() {
  sq <- function(x0, x1) sf::st_polygon(list(rbind(c(x0, -27.1), c(x1, -27.1), c(x1, -26.9), c(x0, -26.9), c(x0, -27.1))))
  sf::st_sf(AREA_CODE = c("0001", "0002", "0003"), AREA_NAME = c("Alpha", "Beta", "Empty"),
            geometry = sf::st_sfc(sq(152.9, 153.1), sq(153.05, 153.2), sf::st_polygon(), crs = 4326))
}

# Addresses: P1 inside A only, P2 where A and B overlap, P3 in A about 4 m
# from its western edge, P4 outside both, P5 with no point.
.boundary_test_lookup <- function(env = parent.frame()) {
  path <- tempfile(fileext = ".duckdb")
  con <- gnaf_connect(path)
  gnaf_init(con)
  DBI::dbAppendTable(con, "gnaf_addresses", data.frame(
    address_detail_pid = paste0("P", 1:5), address_label = paste(1:5, "TEST ROAD, BRISBANE QLD 4000"),
    number_first = 1:5, street_name = "TEST", street_type = "ROAD", locality_name = "BRISBANE", state = "QLD",
    postcode = 4000L, longitude = c(153.0, 153.07, 152.90004, 153.5, NA), latitude = c(-27, -27, -27, -27, NA),
    source = "gnaf"))
  withr::defer({ gnaf_disconnect(con, shutdown = TRUE); unlink(path) }, envir = env)
  con
}

test_that("boundaries are read into one shape: text codes, names, GDA2020, empties dropped", {
  x <- .boundary_standard(.boundary_test_shapes())
  expect_identical(x$code, c("0001", "0002"))          # codes stay text, with their zeros
  expect_identical(x$name, c("Alpha", "Beta"))
  expect_identical(sf::st_crs(x)$epsg, 7844L)
  expect_identical(attr(x, "dropped"), 1L)
  expect_true(all(sf::st_geometry_type(x) == "MULTIPOLYGON"))
  # Composite codes and codes inside an HTML description.
  s <- .boundary_test_shapes()[1:2, ]
  s$lga <- c("CAIRNS", "CAIRNS")
  s$div <- c("DIVISION 2", "DIVISION 3")
  s$Description <- c("<table><tr><td>Centre_name</td><td>A School</td></tr><tr><td>Centre_code</td><td>0379</td></tr></table>",
                     "<table><tr><td>Centre_code</td>\n<td>B059</td></tr></table>")
  expect_identical(.boundary_standard(s, code = "lga+div")$code, c("CAIRNS DIVISION 2", "CAIRNS DIVISION 3"))
  expect_identical(.boundary_standard(s, code = "Description:Centre_code", name = "AREA_NAME")$code, c("0379", "B059"))
  expect_error(.boundary_standard(s, code = "nope"), "No column called nope")
})

test_that("an invalid polygon is mended and counted", {
  bowtie <- sf::st_polygon(list(rbind(c(153, -27), c(153.1, -26.9), c(153.1, -27), c(153, -26.9), c(153, -27))))
  s <- sf::st_sf(code = "X", name = "Bow", geometry = sf::st_sfc(bowtie, crs = 7844))
  expect_false(sf::st_is_valid(s))
  x <- .boundary_standard(s, code = "code", name = "name")
  expect_identical(attr(x, "repaired"), 1L)
  expect_true(all(sf::st_is_valid(x)))
})

test_that("files are read whatever their format: GeoJSON, zipped shapefile, CSV with WKT", {
  s <- .boundary_test_shapes()[1:2, ]
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  gj <- file.path(dir, "areas.geojson")
  sf::st_write(s, gj, quiet = TRUE)
  expect_identical(gnaf_boundary_read(gj)$code, c("0001", "0002"))   # columns guessed
  shp <- file.path(dir, "areas.shp")
  sf::st_write(s, shp, quiet = TRUE)
  zip <- file.path(dir, "areas.zip")
  withr::with_dir(dir, utils::zip(zip, list.files(dir, "^areas\\.(shp|shx|dbf|prj)$"), flags = "-q"))
  skip_if_not(file.exists(zip), "no zip program")
  expect_identical(gnaf_boundary_read(zip, code_col = "AREA_CODE", name_col = "AREA_NAME")$name, c("Alpha", "Beta"))
  csv <- file.path(dir, "areas.csv")
  data.table::fwrite(data.frame(code = c("0001", "0002"), name = c("Alpha", "Beta"), WKT = sf::st_as_text(sf::st_geometry(s))), csv)
  expect_identical(gnaf_boundary_read(csv, crs = 4326)$code, c("0001", "0002"))
  expect_error(gnaf_boundary_read(file.path(dir, "nothing.gpkg")), "No such file")
})

test_that("a file geodatabase is read, also from a zip", {
  s <- .boundary_test_shapes()[1:2, ]
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  gdb <- file.path(dir, "areas.gdb")
  ok <- tryCatch({ sf::st_write(s, gdb, layer = "areas", driver = "OpenFileGDB", quiet = TRUE); TRUE },
                 error = function(e) FALSE)
  skip_if_not(ok, "GDAL cannot write a file geodatabase")
  expect_identical(gnaf_boundary_read(gdb, code_col = "AREA_CODE", name_col = "AREA_NAME")$name, c("Alpha", "Beta"))
  zip <- file.path(dir, "areas_gdb.zip")
  withr::with_dir(dir, utils::zip(zip, file.path("areas.gdb", list.files("areas.gdb")), flags = "-q"))
  skip_if_not(file.exists(zip), "no zip program")
  expect_identical(gnaf_boundary_read(zip, code_col = "AREA_CODE", name_col = "AREA_NAME")$code, c("0001", "0002"))
})

test_that("every address gets all of its areas, with overlaps and edges marked", {
  con <- .boundary_test_lookup()
  shapes <- .boundary_standard(.boundary_test_shapes())
  r <- gnaf_add_boundary(con, shapes, name = "zones", near = 10, chunk = 2L, verbose = FALSE)
  expect_equal(unlist(r[c("areas", "points", "in_an_area", "in_two_or_more", "near_edge")]),
               c(areas = 2, points = 4, in_an_area = 3, in_two_or_more = 1, near_edge = 1))
  long <- data.table::as.data.table(DBI::dbGetQuery(con, "SELECT * FROM gnaf_area_zones ORDER BY 1, 2"))
  expect_identical(long$address_detail_pid, c("P1", "P2", "P2", "P3"))   # P2 is in both
  expect_identical(long$near_edge, c(FALSE, FALSE, FALSE, TRUE))
  geo <- data.table::as.data.table(DBI::dbGetQuery(con, "SELECT * FROM gnaf_geo_zones ORDER BY 1"))
  expect_identical(geo$zones_code, c("0001", "0001 | 0002", "0001", NA, NA))
  expect_identical(geo$zones_certain, c(TRUE, FALSE, FALSE, NA, NA))

  # Registered as a geography, so matches can carry it.
  expect_true("zones" %in% gnaf_list_geographies(con)$name)
  joined <- gnaf_join_geographies(data.frame(address_detail_pid = c("P3", "P1")), con, "zones")
  expect_identical(joined$zones_name, c("Alpha", "Alpha"))
  expect_identical(joined$zones_certain, c(FALSE, TRUE))
  areas <- gnaf_boundary_areas(con, c("P2", "P4"))
  expect_identical(areas$code, c("0001", "0002"))
  expect_identical(unique(areas$layer), "zones")
  b <- gnaf_list_boundaries(con)
  expect_identical(b$name, "zones")
  expect_identical(b$areas, 2L)
  # Map copy: only the areas in view.
  m <- .boundary_shapes_in(con, "zones", c(152.95, -27.05, 153.0, -26.95))
  expect_identical(m$code, "0001")

  expect_error(gnaf_add_boundary(con, shapes, name = "zones", verbose = FALSE), "already has a layer called zones")
  gnaf_add_boundary(con, shapes, name = "zones", near = 0, replace = TRUE, verbose = FALSE)
  expect_identical(DBI::dbGetQuery(con, "SELECT address_detail_pid, zones_certain FROM gnaf_geo_zones ORDER BY 1")$zones_certain,
                   c(TRUE, FALSE, TRUE, NA, NA))               # no edge check: P3 is certain
  gnaf_remove_boundary(con, "zones")
  expect_false(DBI::dbExistsTable(con, "gnaf_area_zones"))
  expect_false("zones" %in% gnaf_list_geographies(con)$name)
  expect_identical(nrow(gnaf_list_boundaries(con)), 0L)
})

test_that("the catalogue lists the Queensland layers and what is downloaded", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  cat <- gnaf_boundary_layers(dir)
  expect_true(all(c("sa1_2026", "primary_catchments_2026", "postcodes") %in% cat$layer))
  expect_false(any(cat$downloaded))
  expect_true(all(nzchar(cat$licence)) && all(nzchar(cat$publisher)))
  # ArcGIS layers come in pages of 125.
  files <- .boundary_files(cat[layer == "postcodes"], dir)
  expect_identical(nrow(files), 4L)
  expect_match(files$url[2], "resultOffset=125&resultRecordCount=125", fixed = TRUE)
  file.create(files$path)
  expect_true(gnaf_boundary_layers(dir)[layer == "postcodes"]$downloaded)
  expect_error(gnaf_boundary_read("sa1_2026", dir = dir), "is not downloaded")
  expect_error(gnaf_boundary_download("nope", dir = dir), "Not in the catalogue: nope")
  withr::local_options(gnafr.boundary_dir = dir)
  expect_identical(gnaf_boundary_dir(), normalizePath(dir, winslash = "/"))
})

test_that("a project carries each layer's areas, and a tie across a boundary is not certain", {
  lookup <- tempfile(fileext = ".duckdb")
  path <- tempfile(fileext = ".duckdb")
  .app_test_db(lookup)
  con <- gnaf_connect(lookup)
  on.exit({ try(gnaf_project_close(p), silent = TRUE); gnaf_disconnect(con, shutdown = TRUE)
            unlink(c(lookup, path, paste0(path, ".open"))) }, add = TRUE)
  # 10 TEST ROAD is in zone 0001, 12 TEST ROAD (moved east) in 0002.
  DBI::dbExecute(con, "UPDATE gnaf_addresses SET longitude = 153.08 WHERE address_detail_pid = 'G2'")
  sq <- function(x0, x1) sf::st_polygon(list(rbind(c(x0, -27.1), c(x1, -27.1), c(x1, -26.9), c(x0, -26.9), c(x0, -27.1))))
  zones <- sf::st_sf(code = c("0001", "0002"), name = c("West", "East"),
                     geometry = sf::st_sfc(sq(152.9, 153.05), sq(153.05, 153.2), crs = 7844))
  gnaf_add_boundary(con, .boundary_standard(zones, "code", "name"), name = "zones", verbose = FALSE)
  p <- gnaf_project_create(path, .project_test_rows())
  gnaf_project_geocode(p, con, min_score = 40L, cache = FALSE, geographies = "zones")
  r <- gnaf_project_result(p)
  expect_identical(r$gnafr_zones_code[c(1, 5)], c("0001", "0002"))
  expect_identical(r$gnafr_zones_name[1], "West")
  expect_identical(r$gnafr_zones_certain[1], TRUE)
  # Row 2 (11 TEST ROAD) ties 10 and 12, which are in different zones.
  expect_identical(r$gnafr_decision[2], "not_reviewed")
  expect_identical(r$gnafr_zones_certain[2], FALSE)
  rec <- .app_review_record(p$con, 2L)
  expect_true("zones" %in% .project_rivals(rec$cands)$differs)
  expect_false(grepl("zones (", as.character(.app_review_tie_ui(rec)), fixed = TRUE))   # areas have their own note
  html <- as.character(.app_review_areas_ui(rec, gnaf_boundary_areas(con, rec$cands$address_detail_pid),
                                            gnaf_list_boundaries(con)))
  expect_match(html, "The tie crosses a boundary", fixed = TRUE)
  # The Review filters: rows whose close candidates cross a boundary, and rows
  # with their best match or a close candidate in the areas picked.
  rows_of <- function(...) DBI::dbGetQuery(p$con, paste("SELECT s.gnafr_row FROM", .app_review_state_sql(), "WHERE",
                                                       .app_review_where("all", con = p$con, ...), "ORDER BY 1"))$gnafr_row
  split <- rows_of(split = TRUE)
  expect_true(2L %in% split)
  expect_false(any(c(1L, 3L, 5L) %in% split))
  expect_equal(.app_review_quick_counts(p$con)$split, length(split))
  east <- rows_of(area_layer = "zones", areas = "0002")
  expect_true(all(c(2L, 5L) %in% east))
  expect_false(any(c(1L, 3L) %in% east))
  expect_identical(rows_of(area_layer = "zones", areas = c("0001", "0002")), union(rows_of(area_layer = "zones", areas = "0001"), east) |> sort())
  expect_identical(rows_of(area_layer = "nope", areas = "0002"), 1:5)        # an unknown layer filters nothing
  f <- .app_review_filter_read(.app_review_filter_json(list(split = TRUE, area_layer = "zones", areas = c("0001", "0002"))))
  expect_identical(f[c("split", "area_layer", "areas")], list(split = TRUE, area_layer = "zones", areas = c("0001", "0002")))
  # A project geocoded without layers has no boundary filters to match.
  expect_null(.project_split_sql(p$con, character()))
  # Once someone picks one, its area is the answer.
  gnaf_project_decide(p, 2, "accept", rank = 1)
  expect_identical(gnaf_project_result(p)$gnafr_zones_certain[2], TRUE)
})

test_that("the app adds a boundary file of your own, and Review shows each candidate's areas", {
  lookup <- tempfile(fileext = ".duckdb")
  csv <- tempfile(fileext = ".csv")
  path <- tempfile(fileext = ".duckdb")
  gj <- tempfile(fileext = ".geojson")
  on.exit(unlink(c(lookup, csv, path, gj, paste0(path, ".open"), getOption("gnafr.app_projects_file"))), add = TRUE)
  .app_test_db(lookup)
  data.table::fwrite(.project_test_rows(), csv)
  sq <- sf::st_polygon(list(rbind(c(152.9, -27.1), c(153.2, -27.1), c(153.2, -26.9), c(152.9, -26.9), c(152.9, -27.1))))
  sf::st_write(sf::st_sf(ZONE_CODE = "0007", ZONE_NAME = "Inner", geometry = sf::st_sfc(sq, crs = 4326)), gj, quiet = TRUE)
  code <- NULL
  shiny::testServer(gnaf_app(db_path = lookup, run = FALSE), {
    session$setInputs(opt_background = FALSE)
    .app_test_settings(session)
    session$setInputs(boundary_file = gj, boundary_name = "inner", boundary_preview = 1L)
    expect_match(paste(as.character(output$boundary_file_preview$html), collapse = ""), "ZONE_CODE", fixed = TRUE)
    session$setInputs(boundary_code_col = "ZONE_CODE", boundary_name_col = "ZONE_NAME", boundary_add_own = 1L)
    expect_identical(gnaf_list_boundaries(current_con())$name, "inner")
    expect_match(paste(as.character(output$boundary_attribution$html), collapse = ""), "In the lookup", fixed = TRUE)

    session$setInputs(review_file = list(datapath = csv, name = "clients.csv"), review_new_path = path)
    session$flushReact()
    expect_match(output$review_geo_hint$html, "The lookup has 1 boundary layer.", fixed = TRUE)
    session$setInputs(geographies = "inner")
    session$setInputs(review_create = 1L)
    session$setInputs(review_candidates = 5L, review_geocode = 1L)
    session$flushReact()
    session$flushReact()
    session$setInputs(review_go = "2", review_layers = "inner")
    expect_null(output$review_geo_hint$html)
    html <- output$review_record$html
    expect_match(html, "Areas (1 layer)", fixed = TRUE)
    expect_match(html, "The tie does not cross a boundary", fixed = TRUE)
    # The boundary filters: one area, so no tie crosses a boundary.
    session$setInputs(review_show = "all", review_split = TRUE)
    expect_match(output$review_queue$html, "No rows match this filter", fixed = TRUE)
    session$setInputs(review_split = FALSE, review_area_layer = "inner", review_areas = "0007")
    expect_false(grepl("No rows match", output$review_queue$html, fixed = TRUE))
    session$setInputs(review_areas = "9999")
    expect_match(output$review_queue$html, "No rows match this filter", fixed = TRUE)
    session$setInputs(review_areas = character())
    expect_identical(.app_review_filter_read(.project_meta(review$project(), "review_filter"))$area_layer, "inner")
    code <<- script$text()
  })
  expect_match(code, "gnaf_boundary_read(", fixed = TRUE)
  expect_match(code, "gnaf_add_boundary(con, areas, name = \"inner\"", fixed = TRUE)
})

test_that("the Batch summary counts certain and uncertain areas per layer", {
  dir <- tempfile()
  dir.create(dir)
  on.exit(unlink(dir, recursive = TRUE), add = TRUE)
  reader <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(reader, shutdown = TRUE), add = TRUE)
  # Input 1: certain. 2: near an edge. 3: a tie whose two candidates are in
  # different zones. 4: in no zone. 5: no match.
  m <- data.frame(input_id = c(1L, 2L, 3L, 3L, 4L, 5L), match_rank = c(1L, 1L, 1L, 2L, 1L, NA),
                  matched = c(TRUE, TRUE, TRUE, TRUE, TRUE, FALSE), match_status = c(rep("matched", 5), "no_candidates"),
                  match_basis = "x", action = c("accept", "accept", "review", "review", "accept", NA),
                  status = c("matched", "matched", "tied", "tied", "matched", NA), match_level = "ADDRESS",
                  confidence = c(99, 99, 90, 90, 99, NA), zones_code = c("A", "A", "A", "B", NA, NA),
                  zones_certain = c(TRUE, FALSE, TRUE, TRUE, NA, NA))
  duckdb::duckdb_register(reader, "m", m)
  DBI::dbExecute(reader, sprintf("COPY (SELECT * FROM m) TO %s (FORMAT parquet)", .sql_string(file.path(dir, "matches-1.parquet"))))
  s <- .app_batch_summary(reader, dir)
  expect_equal(unlist(s$areas[, .(certain, unsure, none, tie)]), c(certain = 2, unsure = 1, none = 1, tie = 1))
  expect_match(as.character(.app_batch_summary_ui(s)), "Tie across a boundary", fixed = TRUE)
})
