#' Boundary layers: download them, read them, and give every address its areas
#'
#' Boundary layers are the areas an address falls in: ABS statistical areas
#' (SA1 to SA4), local government areas, school catchments, electorates,
#' police and health regions, and others. gnafr ships a catalogue of
#' Queensland layers, downloads the ones you pick, and works out once which
#' area of each layer every address point is in. After that, adding areas to
#' matches is a plain join, so it costs a batch almost nothing.
#'
#' * `gnaf_boundary_layers()` lists the catalogue, and which layers are
#'   downloaded and which are in a lookup.
#' * `gnaf_boundary_dir()` is the folder the downloads go in. Set it with
#'   `options(gnafr.boundary_dir = ...)` or the `GNAFR_BOUNDARY_DIR`
#'   environment variable, for example to a shared copy on a work computer.
#' * `gnaf_boundary_download()` downloads layers into that folder, skipping
#'   files already there. When a download fails (a firewall, a moved link),
#'   it says where to get the file by hand and where to put it.
#' * `gnaf_boundary_read()` reads a catalogue layer, or any file `sf` can read
#'   (GeoPackage, shapefile or zipped shapefile, GeoJSON, KML, file
#'   geodatabase, or a CSV with a WKT column), into one standard shape.
#' * `gnaf_add_boundary()` works out every address's areas and stores them in
#'   the lookup.
#'
#' @section What is stored:
#' For a layer called `name`, `gnaf_add_boundary()` adds:
#' \describe{
#'   \item{`gnaf_area_<name>`}{Every area each address is in: one row per
#'     address and area, so overlapping areas (some school catchments) are all
#'     kept. `near_edge` is `TRUE` when the point is within `near` metres of a
#'     boundary, where its area is less certain than the point suggests.}
#'   \item{`gnaf_geo_<name>`}{One row per address with `<name>_code`,
#'     `<name>_name` and `<name>_certain`, registered as a geography, so
#'     `gnaf_match(geographies = "<name>")`, Batch and Review add them to
#'     matches. When an address is in two areas their codes are joined with
#'     `" | "`. `_certain` is `TRUE` for one area away from any edge, `FALSE`
#'     for two areas or a point near an edge, and missing when the point is in
#'     no area.}
#'   \item{`gnaf_shape_<name>`}{A simplified copy of the areas, only for
#'     drawing on the app's map. Areas are always assigned from the full
#'     boundaries.}
#' }
#' The layer's title, publisher, edition, licence and source are kept in
#' `gnaf_boundaries`; show the attribution wherever the areas are used.
#'
#' @param layers Catalogue layer names (see `gnaf_boundary_layers()`).
#' @param dir The folder for downloaded layers.
#' @param overwrite Download again files that are already there.
#' @param quiet Say nothing while downloading.
#' @name gnaf_boundaries
NULL

.BOUNDARY_CRS <- 7844L    # GDA2020: the datum of G-NAF and of the PLI points as loaded
.BOUNDARY_WORK_CRS <- 9473L  # GDA2020 / Australian Albers: metres, for lookups and distances

#' @rdname gnaf_boundaries
#' @export
gnaf_boundary_dir <- function() {
  dir <- getOption("gnafr.boundary_dir", Sys.getenv("GNAFR_BOUNDARY_DIR", ""))
  if (!nzchar(dir %||% "")) dir <- file.path(tools::R_user_dir("gnafr", "data"), "boundaries")
  normalizePath(dir, winslash = "/", mustWork = FALSE)
}

.boundary_catalogue <- function() {
  path <- system.file("extdata", "boundary_layers.csv", package = "gnafr")
  if (!nzchar(path)) path <- file.path("inst", "extdata", "boundary_layers.csv")
  x <- data.table::fread(path, colClasses = "character", na.strings = "", encoding = "UTF-8")
  for (k in c("features", "empty", "source_epsg")) data.table::set(x, j = k, value = as.integer(x[[k]]))
  x[]
}

# The files a catalogue layer is downloaded as, with their links.
.boundary_files <- function(entry, dir) {
  if (identical(entry$format, "arcgis")) {
    n <- max(entry$features, 1L)
    offsets <- seq.int(0L, n - 1L, by = 125L)
    query <- paste0("where=", utils::URLencode(entry$where %||% "1=1", reserved = TRUE),
                    "&outFields=*&returnGeometry=true&outSR=4326&orderByFields=", entry$order_field,
                    "&resultOffset=", offsets, "&resultRecordCount=125&f=geojson")
    data.table::data.table(url = paste0(entry$download_url, "/query?", query),
                           path = file.path(dir, sprintf("%s_%04d.geojson", entry$layer, offsets)))
  } else {
    data.table::data.table(url = entry$download_url,
                           path = file.path(dir, basename(sub("\\?.*$", "", entry$download_url))))
  }
}

#' @rdname gnaf_boundaries
#' @param con Optional connection to a lookup, to say which layers are in it.
#' @return `gnaf_boundary_layers()`: a `data.table`, one row per catalogue
#'   layer, with its title, kind, publisher, edition, licence, links, expected
#'   number of areas, `downloaded`, `size_mb` (the downloaded size) and (with
#'   `con`) `in_lookup`.
#' @export
gnaf_boundary_layers <- function(dir = gnaf_boundary_dir(), con = NULL) {
  x <- .boundary_catalogue()
  paths <- lapply(seq_len(nrow(x)), function(i) .boundary_files(x[i], dir)$path)
  data.table::set(x, j = "downloaded", value = vapply(paths, function(p) all(file.exists(p)), logical(1)))
  data.table::set(x, j = "size_mb", value = vapply(paths, function(p)
    if (all(file.exists(p))) round(sum(file.size(p)) / 1024^2, 1) else NA_real_, numeric(1)))
  if (!is.null(con)) {
    have <- if (DBI::dbExistsTable(con, "gnaf_boundaries"))
      DBI::dbGetQuery(con, "SELECT name FROM gnaf_boundaries")$name else character()
    data.table::set(x, j = "in_lookup", value = x$layer %in% have)
  }
  x[]
}

#' @rdname gnaf_boundaries
#' @return `gnaf_boundary_download()`: invisibly, a `data.table` with each
#'   layer, `ok`, and a message saying what happened.
#' @export
gnaf_boundary_download <- function(layers, dir = gnaf_boundary_dir(), overwrite = FALSE, quiet = FALSE,
                                   progress = NULL) {
  cat <- .boundary_catalogue()
  bad <- setdiff(layers, cat$layer)
  if (length(bad)) stop("Not in the catalogue: ", paste(bad, collapse = ", "),
                        ". See gnaf_boundary_layers().", call. = FALSE)
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  out <- data.table::rbindlist(lapply(seq_along(layers), function(j) {
    entry <- cat[layer == layers[j]]
    files <- .boundary_files(entry, dir)
    todo <- if (isTRUE(overwrite)) files else files[!file.exists(path)]
    if (is.function(progress)) progress(done = j - 1L, total = length(layers), layer = entry$layer)
    if (!quiet) message(sprintf("%s: %s", entry$layer, if (!nrow(todo)) "already downloaded" else
      sprintf("downloading %d file%s", nrow(todo), if (nrow(todo) > 1L) "s" else "")))
    failed <- character()
    for (i in seq_len(nrow(todo))) {
      part <- paste0(todo$path[i], ".part")
      ok <- tryCatch({
        utils::download.file(todo$url[i], part, mode = "wb", quiet = TRUE)
        file.rename(part, todo$path[i])
      }, error = function(e) FALSE, warning = function(w) FALSE)
      if (!isTRUE(ok)) { unlink(part); failed <- c(failed, todo$url[i]) }
    }
    if (length(failed)) {
      msg <- sprintf(paste("Could not download %d file%s. Download %s by hand from %s and put %s in %s.",
                           "The publisher's page is %s."),
                     length(failed), if (length(failed) > 1L) "s" else "",
                     if (identical(entry$format, "arcgis")) "each page" else "it", failed[1L],
                     if (identical(entry$format, "arcgis")) "the pages, named as above," else
                       sprintf("the file (%s)", basename(files$path[1L])), dir, entry$source_url)
      if (!quiet) message("  ", msg)
      return(data.table::data.table(layer = entry$layer, ok = FALSE, message = msg))
    }
    # A quick check that the download holds what the publisher lists.
    check <- tryCatch({
      n <- nrow(gnaf_boundary_read(entry$layer, dir = dir))
      if (!is.na(entry$features) && n != entry$features - (entry$empty %||% 0L))
        sprintf("Downloaded, but it holds %d areas where %d were expected: the publisher may have updated it.", n,
                entry$features - (entry$empty %||% 0L))
      else sprintf("Downloaded and checked: %d areas.", n)
    }, error = function(e) paste("Downloaded, but it could not be read:", conditionMessage(e)))
    if (!quiet) message("  ", check)
    data.table::data.table(layer = entry$layer, ok = !grepl("could not be read", check), message = check)
  }))
  if (is.function(progress)) progress(done = length(layers), total = length(layers), layer = "")
  invisible(out)
}

#' @rdname gnaf_boundaries
#' @param x A catalogue layer name, or the path of a boundary file.
#' @param code_col,name_col The columns holding the area code and its name
#'   (a catalogue layer has its own). `code_col` may join columns with `+` (`"lga+elect_div"`), or name a
#'   field inside an HTML description as `"Description:Centre_code"`. Guessed
#'   when not given: a column ending `CODE` (or `_code`, `_id`), and one ending
#'   `NAME`.
#' @param layer For a file holding several layers (a GeoPackage or
#'   geodatabase): the one to read.
#' @param crs For a CSV, or a file with no datum recorded: its EPSG code.
#' @return `gnaf_boundary_read()`: an `sf` table of polygons in GDA2020 with
#'   `code` (always text, so `0379` keeps its zero), `name`, and the
#'   attributes `repaired` (how many invalid polygons were mended) and
#'   `dropped` (how many empty rows were left out).
#' @export
gnaf_boundary_read <- function(x, code_col = NULL, name_col = NULL, layer = NULL, crs = NULL, dir = gnaf_boundary_dir()) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Reading boundaries needs the sf package.", call. = FALSE)
  cat <- .boundary_catalogue()
  entry <- if (length(x) == 1L && x %in% cat$layer) cat[layer == x] else NULL
  if (!is.null(entry)) {
    shapes <- .boundary_read_entry(entry, dir)
    code_col <- code_col %||% entry$code_field
    name_col <- name_col %||% entry$name_field
  } else {
    if (!file.exists(x)) stop("No such file, and not a catalogue layer: ", x, call. = FALSE)
    shapes <- .boundary_read_file(x, layer, crs)
  }
  .boundary_standard(shapes, code_col, name_col, crs)
}

.boundary_read_entry <- function(entry, dir) {
  files <- .boundary_files(entry, dir)
  missing <- files$path[!file.exists(files$path)]
  if (length(missing)) stop(sprintf("%s is not downloaded: %s is missing. Run gnaf_boundary_download(\"%s\").",
                                    entry$layer, basename(missing[1L]), entry$layer), call. = FALSE)
  shapes <- if (identical(entry$format, "arcgis")) {
    do.call(rbind, lapply(files$path, sf::st_read, quiet = TRUE, int64_as_string = TRUE))
  } else if (identical(entry$format, "kml_zip")) {
    .boundary_read_file(files$path[1L], member = entry$member)
  } else .boundary_read_file(files$path[1L])
  if (!is.na(entry$state_filter)) {
    k <- grep("^STE_CODE[0-9]{2}$", names(shapes), value = TRUE)
    if (length(k) == 1L) shapes <- shapes[which(as.character(shapes[[k]]) == entry$state_filter), ]
  }
  shapes
}

.boundary_read_file <- function(path, layer = NULL, crs = NULL, member = NULL) {
  ext <- tolower(tools::file_ext(path))
  if (ext == "zip") {
    files <- utils::unzip(path, list = TRUE)$Name
    gdb <- unique(sub("(\\.gdb)/.*$", "\\1", files[grepl("\\.gdb/", files, ignore.case = TRUE)], ignore.case = TRUE))
    if (is.null(member) && length(gdb) && !any(grepl("\\.(shp|gpkg|geojson|json|kml)$", files, ignore.case = TRUE))) {
      out <- tempfile("gnafr-boundary-")
      utils::unzip(path, exdir = out)
      return(.boundary_read_file(file.path(out, gdb[1L]), layer, crs))
    }
    pick <- member %||% {
      kinds <- c("shp", "gpkg", "geojson", "json", "kml")
      ext <- tolower(tools::file_ext(files))
      main <- files[ext %in% kinds][order(match(ext[ext %in% kinds], kinds))]
      if (!length(main)) stop("The zip file holds no shapefile, GeoPackage, GeoJSON, KML or file geodatabase.", call. = FALSE)
      main[1L]
    }
    out <- file.path(tempfile("gnafr-boundary-"))
    keep <- if (grepl("\\.shp$", pick, ignore.case = TRUE))
      files[tools::file_path_sans_ext(files) == tools::file_path_sans_ext(pick)] else pick
    utils::unzip(path, files = keep, exdir = out)
    return(.boundary_read_file(file.path(out, pick), layer, crs))
  }
  if (ext == "csv") {
    d <- data.table::fread(path, colClasses = "character")
    wkt <- names(d)[toupper(names(d)) %in% c("WKT", "GEOMETRY", "GEOM", "THE_GEOM")][1L]
    if (is.na(wkt)) stop("The CSV needs a column of WKT polygons, called WKT or geometry.", call. = FALSE)
    return(sf::st_as_sf(d, wkt = wkt, crs = crs %||% 4326L))
  }
  if (ext == "kml" && is.null(layer)) {
    layers <- sf::st_layers(path)$name
    return(do.call(rbind, lapply(layers, function(l) sf::st_read(path, layer = l, quiet = TRUE))))
  }
  if (is.null(layer)) sf::st_read(path, quiet = TRUE, int64_as_string = TRUE)
  else sf::st_read(path, layer = layer, quiet = TRUE, int64_as_string = TRUE)
}

# One shape for every layer: code (text), name, polygons only, GDA2020,
# invalid polygons mended and empty rows dropped (both counted).
.boundary_standard <- function(shapes, code = NULL, name = NULL, crs = NULL) {
  if (is.na(sf::st_crs(shapes))) {
    if (is.null(crs)) stop("The file records no datum: give its EPSG code as crs.", call. = FALSE)
    sf::st_crs(shapes) <- sf::st_crs(crs)
  }
  attrs <- sf::st_drop_geometry(shapes)
  guess <- function(pattern) { k <- grep(pattern, names(attrs), ignore.case = TRUE, value = TRUE); if (length(k)) k[1L] else NULL }
  code <- code %||% guess("(code[0-9]*|_id|^id)$") %||% guess("name[0-9]*$")
  name <- name %||% guess("name[0-9]*$") %||% code
  if (is.null(code)) stop("Say which column holds the area code (code = ...).", call. = FALSE)
  value <- function(spec) {
    if (grepl(":", spec, fixed = TRUE)) {
      bits <- strsplit(spec, ":", fixed = TRUE)[[1L]]
      .boundary_html_field(attrs[[bits[1L]]], bits[2L])
    } else {
      parts <- strsplit(spec, "+", fixed = TRUE)[[1L]]
      miss <- setdiff(parts, names(attrs))
      if (length(miss)) stop("No column called ", miss[1L], ". Columns: ", paste(names(attrs), collapse = ", "),
                             call. = FALSE)
      do.call(paste, c(lapply(parts, function(k) trimws(as.character(attrs[[k]]))), sep = " "))
    }
  }
  out <- sf::st_sf(code = value(code), name = value(name), geometry = sf::st_geometry(shapes))
  empty <- sf::st_is_empty(out)
  out <- out[!empty & !is.na(out$code) & nzchar(out$code), ]
  out <- sf::st_transform(out, .BOUNDARY_CRS)
  type <- as.character(sf::st_geometry_type(out))
  if (!all(type %in% c("POLYGON", "MULTIPOLYGON")))
    out <- suppressWarnings(sf::st_collection_extract(out, "POLYGON"))
  valid <- sf::st_is_valid(out, NA_on_exception = TRUE)
  bad <- which(is.na(valid) | !valid)
  if (length(bad)) {
    old <- suppressMessages(sf::sf_use_s2(FALSE))
    on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
    sf::st_geometry(out)[bad] <- sf::st_make_valid(sf::st_geometry(out)[bad])
    out <- suppressWarnings(sf::st_collection_extract(out, "POLYGON"))
  }
  out <- sf::st_cast(out, "MULTIPOLYGON", warn = FALSE)
  attr(out, "repaired") <- length(bad)
  attr(out, "dropped") <- sum(empty)
  out
}

# A field inside the HTML table of a KML description:
# <td>Centre_code</td><td>0379</td>.
.boundary_html_field <- function(html, field) {
  pat <- sprintf("(?s)<td>\\s*%s\\s*</td>\\s*<td>\\s*([^<]*?)\\s*</td>", field)
  m <- stringi::stri_match_first_regex(as.character(html), pat)[, 2L]
  m[!is.na(m) & !nzchar(m)] <- NA_character_
  m
}

#' @rdname gnaf_boundaries
#' @param shapes A catalogue layer name, or boundaries from
#'   `gnaf_boundary_read()` (or any `sf` polygons with `code` and `name`).
#' @param name A short name for the layer in the lookup. Defaults to the
#'   catalogue name. Letters, digits and underscores.
#' @param near How close to a boundary, in metres, a point is marked
#'   `near_edge`. An address point is only so precise, so its area is less
#'   certain there.
#' @param chunk How many points to look up at a time, to keep memory down.
#' @param replace Replace a layer of the same name already in the lookup.
#' @param verbose Say what is happening.
#' @param progress Optional function called with `done` and `total` (points
#'   for `gnaf_add_boundary()`, layers for `gnaf_boundary_download()`, which
#'   also passes `layer`).
#' @return `gnaf_add_boundary()`: invisibly, a list of counts: `areas`,
#'   `points`, `in_an_area`, `in_two_or_more`, `near_edge`, `repaired` and
#'   `seconds`.
#' @export
gnaf_add_boundary <- function(con, shapes, name = NULL, near = 10, chunk = 250000L, replace = FALSE,
                              dir = gnaf_boundary_dir(), verbose = TRUE, progress = NULL) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Adding boundaries needs the sf package.", call. = FALSE)
  started <- Sys.time()
  cat <- .boundary_catalogue()
  entry <- NULL
  if (is.character(shapes) && length(shapes) == 1L) {
    if (!shapes %in% cat$layer) stop("Not in the catalogue: ", shapes, call. = FALSE)
    entry <- cat[layer == shapes]
    name <- name %||% entry$layer
    if (verbose) message("Reading ", entry$title, " ...")
    shapes <- gnaf_boundary_read(entry$layer, dir = dir)
  }
  if (!inherits(shapes, "sf") || !all(c("code", "name") %in% names(shapes)))
    stop("'shapes' must be a catalogue layer or come from gnaf_boundary_read().", call. = FALSE)
  if (is.null(name)) stop("Give the layer a name.", call. = FALSE)
  name <- .geography_name(name)
  chunk <- .as_positive_integer(chunk, "chunk")
  near <- as.numeric(near)
  if (length(near) != 1L || !is.finite(near) || near < 0) stop("'near' must be a distance in metres.", call. = FALSE)
  tables <- paste0(c("gnaf_area_", "gnaf_geo_", "gnaf_shape_"), name)
  have <- vapply(tables, function(t) DBI::dbExistsTable(con, t), logical(1))
  if (any(have) || name %in% gnaf_list_geographies(con)$name) {
    if (!isTRUE(replace)) stop("The lookup already has a layer called ", name, ". Use replace = TRUE to replace it.",
                               call. = FALSE)
    gnaf_remove_boundary(con, name)
  }

  areas <- data.table::data.table(area = seq_len(nrow(shapes)), code = as.character(shapes$code),
                                  name = as.character(shapes$name))
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  work <- sf::st_transform(sf::st_geometry(shapes), .BOUNDARY_WORK_CRS)
  # Near an edge, found with point-in-area tests only (fast, whatever the
  # number of vertices): each area shrunk and grown by `near` metres, once.
  # A point in an area but not in its shrunk copy is near that area's edge;
  # a point in no area but in a grown copy is near the outside of one.
  inner <- outer <- NULL
  if (near > 0) {
    if (verbose) message("Marking the ", format(near), " m along each boundary ...")
    inner <- sf::st_buffer(work, -near, nQuadSegs = 2L)
    outer <- sf::st_buffer(work, near, nQuadSegs = 2L)
  }

  coords <- "__gnafr_boundary_points__"
  hits <- "__gnafr_boundary_hits__"
  on.exit(try(DBI::dbExecute(con, sprintf("DROP TABLE IF EXISTS %s; DROP TABLE IF EXISTS %s", coords, hits)),
              silent = TRUE), add = TRUE)
  DBI::dbExecute(con, sprintf(paste(
    "CREATE OR REPLACE TEMP TABLE %s AS SELECT row_number() OVER () AS pt, longitude, latitude FROM",
    "(SELECT DISTINCT longitude, latitude FROM gnaf_addresses WHERE isfinite(longitude) AND isfinite(latitude)",
    "AND longitude BETWEEN -180 AND 180 AND latitude BETWEEN -90 AND 90)"), coords))
  DBI::dbExecute(con, sprintf("CREATE OR REPLACE TEMP TABLE %s (pt BIGINT, area INTEGER, near_edge BOOLEAN)", hits))
  n <- as.numeric(DBI::dbGetQuery(con, sprintf("SELECT count(*) AS n FROM %s", coords))$n)
  if (verbose) message(sprintf("Finding the %s area of %s address points ...", name, format(n, big.mark = ",")))
  for (start in seq(1, max(n, 1), by = chunk)) {
    pts <- DBI::dbGetQuery(con, sprintf("SELECT pt, longitude, latitude FROM %s WHERE pt >= %.0f AND pt < %.0f",
                                        coords, start, start + chunk))
    if (!nrow(pts)) next
    geom <- sf::st_transform(sf::st_as_sfc(sf::st_as_sf(pts, coords = c("longitude", "latitude"), crs = .BOUNDARY_CRS)),
                             .BOUNDARY_WORK_CRS)
    inside <- sf::st_intersects(geom, work)
    k <- lengths(inside)
    close <- rep(FALSE, nrow(pts))
    if (!is.null(inner)) {
      close[k > 0L] <- lengths(sf::st_intersects(geom[k > 0L], inner)) < k[k > 0L]
      if (any(k == 0L)) close[k == 0L] <- lengths(sf::st_intersects(geom[k == 0L], outer)) > 0L
    }
    if (any(k)) {
      part <- data.frame(pt = rep(pts$pt, k), area = unlist(inside, use.names = FALSE), near_edge = rep(close, k))
      DBI::dbAppendTable(con, hits, part)
    }
    if (verbose) message(sprintf("  %s of %s", format(min(start + chunk - 1, n), big.mark = ",", scientific = FALSE),
                                 format(n, big.mark = ",")))
    if (is.function(progress)) progress(done = min(start + chunk - 1, n), total = n)
  }

  duckdb::duckdb_register(con, "__gnafr_boundary_areas__", areas)
  on.exit(try(duckdb::duckdb_unregister(con, "__gnafr_boundary_areas__"), silent = TRUE), add = TRUE)
  q <- function(k) DBI::dbQuoteIdentifier(con, k)
  shapes_table <- .boundary_map_shapes(shapes)
  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, sprintf(paste(
      "CREATE TABLE %s AS SELECT g.address_detail_pid, a.code, a.name, h.near_edge",
      "FROM gnaf_addresses g JOIN %s c ON c.longitude = g.longitude AND c.latitude = g.latitude",
      "JOIN %s h USING (pt) JOIN __gnafr_boundary_areas__ a USING (area)",
      # Sorted by address, so looking up a few addresses (Review) reads one block.
      "ORDER BY g.address_detail_pid, a.code"), q(tables[1L]), coords, hits))
    DBI::dbExecute(con, sprintf(paste(
      "CREATE TABLE %s AS SELECT g.address_detail_pid,",
      "  string_agg(DISTINCT a.code, ' | ' ORDER BY a.code) AS %s,",
      "  string_agg(DISTINCT a.name, ' | ' ORDER BY a.name) AS %s,",
      "  CASE WHEN count(a.code) = 0 THEN NULL ELSE count(DISTINCT a.code) = 1 AND NOT bool_or(a.near_edge) END AS %s",
      "FROM gnaf_addresses g LEFT JOIN %s a USING (address_detail_pid) GROUP BY 1 ORDER BY 1"),
      q(tables[2L]), q(paste0(name, "_code")), q(paste0(name, "_name")), q(paste0(name, "_certain")), q(tables[1L])))
    .register_geography(con, name, tables[2L], "gnaf_addresses", .BOUNDARY_CRS, validate = FALSE)
    DBI::dbWriteTable(con, tables[3L], shapes_table)
    counts <- DBI::dbGetQuery(con, sprintf(paste(
      "SELECT count(*) AS points, count(*) FILTER (WHERE k >= 1) AS in_an_area, count(*) FILTER (WHERE k >= 2) AS in_two,",
      "count(*) FILTER (WHERE near) AS near FROM (SELECT c.pt, count(h.area) AS k, coalesce(bool_or(h.near_edge), FALSE) AS near",
      "FROM %s c LEFT JOIN %s h USING (pt) GROUP BY 1)"), coords, hits))
    DBI::dbExecute(con, paste(
      "CREATE TABLE IF NOT EXISTS gnaf_boundaries (name VARCHAR PRIMARY KEY, title VARCHAR, publisher VARCHAR,",
      "edition VARCHAR, licence VARCHAR, source_url VARCHAR, areas INTEGER, repaired INTEGER, near_m DOUBLE,",
      "points BIGINT, in_an_area BIGINT, in_two_or_more BIGINT, near_edge BIGINT, seconds DOUBLE,",
      "created_at TIMESTAMP, gnafr_version VARCHAR)"))
    DBI::dbExecute(con, "DELETE FROM gnaf_boundaries WHERE name = ?", params = list(name))
    secs <- as.numeric(difftime(Sys.time(), started, units = "secs"))
    DBI::dbExecute(con, "INSERT INTO gnaf_boundaries VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)",
      params = list(name, entry$title %||% name, entry$publisher %||% NA_character_, entry$edition %||% NA_character_,
                    entry$licence %||% NA_character_, entry$source_url %||% NA_character_, nrow(areas),
                    as.integer(attr(shapes, "repaired") %||% 0L), near, counts$points, counts$in_an_area, counts$in_two,
                    counts$near, secs, Sys.time(), .project_version()))
  })
  out <- list(areas = nrow(areas), points = counts$points, in_an_area = counts$in_an_area,
              in_two_or_more = counts$in_two, near_edge = counts$near,
              repaired = as.integer(attr(shapes, "repaired") %||% 0L),
              seconds = as.numeric(difftime(Sys.time(), started, units = "secs")))
  if (verbose) message(sprintf(paste("%s: %s points in an area (%s in two or more, %s within %s m of an edge),",
                                     "%s not in any. %s s."), name, format(out$in_an_area, big.mark = ","),
                               format(out$in_two_or_more, big.mark = ","), format(out$near_edge, big.mark = ","),
                               format(near), format(out$points - out$in_an_area, big.mark = ","),
                               format(round(out$seconds, 1))))
  invisible(out)
}

# The copy drawn on the map: simplified (to about 15 m) and in WGS 84, with
# each area's box so only the areas in view are read.
.boundary_map_shapes <- function(shapes, tolerance = 15) {
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  g <- sf::st_simplify(sf::st_transform(sf::st_geometry(shapes), .BOUNDARY_WORK_CRS), preserveTopology = TRUE,
                       dTolerance = tolerance)
  g <- sf::st_transform(g, 4326)
  box <- do.call(rbind, lapply(g, function(x) as.numeric(sf::st_bbox(x))))
  data.frame(code = as.character(shapes$code), name = as.character(shapes$name),
             xmin = box[, 1], ymin = box[, 2], xmax = box[, 3], ymax = box[, 4],
             wkt = sf::st_as_text(g), stringsAsFactors = FALSE)
}

#' @rdname gnaf_boundaries
#' @export
gnaf_remove_boundary <- function(con, name) {
  name <- .geography_name(name)
  if (name %in% gnaf_list_geographies(con)$name) gnaf_remove_geography(con, name)
  for (t in paste0(c("gnaf_area_", "gnaf_geo_", "gnaf_shape_"), name))
    if (DBI::dbExistsTable(con, t)) DBI::dbRemoveTable(con, t)
  if (DBI::dbExistsTable(con, "gnaf_boundaries"))
    DBI::dbExecute(con, "DELETE FROM gnaf_boundaries WHERE name = ?", params = list(name))
  invisible(name)
}

#' @rdname gnaf_boundaries
#' @return `gnaf_list_boundaries()`: a `data.table` of the layers in the
#'   lookup, with their source, licence and counts.
#' @export
gnaf_list_boundaries <- function(con) {
  if (!DBI::dbExistsTable(con, "gnaf_boundaries")) return(data.table::data.table(name = character(), title = character()))
  data.table::as.data.table(DBI::dbGetQuery(con, "SELECT * FROM gnaf_boundaries ORDER BY name"))
}

#' @rdname gnaf_boundaries
#' @param pids G-NAF address IDs.
#' @return `gnaf_boundary_areas()`: every area of the layers named (all, by
#'   default) that each address is in: `address_detail_pid`, `layer`, `code`,
#'   `name` and `near_edge`.
#' @export
gnaf_boundary_areas <- function(con, pids, layers = NULL) {
  have <- gnaf_list_boundaries(con)$name
  layers <- if (is.null(layers)) have else intersect(.geography_name_all(layers), have)
  empty <- data.table::data.table(address_detail_pid = character(), layer = character(), code = character(),
                                  name = character(), near_edge = logical())
  pids <- unique(stats::na.omit(as.character(pids)))
  if (!length(layers) || !length(pids)) return(empty)
  ids <- paste(DBI::dbQuoteString(con, pids), collapse = ", ")
  data.table::as.data.table(DBI::dbGetQuery(con, paste(vapply(layers, function(l) sprintf(
    "SELECT address_detail_pid, %s AS layer, code, name, near_edge FROM %s WHERE address_detail_pid IN (%s)",
    DBI::dbQuoteString(con, l), DBI::dbQuoteIdentifier(con, paste0("gnaf_area_", l)), ids), ""),
    collapse = " UNION ALL ")))
}

.geography_name_all <- function(x) vapply(x, .geography_name, "", USE.NAMES = FALSE)

# The areas of a layer inside a box, for drawing on the map.
.boundary_shapes_in <- function(con, layer, box, limit = 400L) {
  t <- DBI::dbQuoteIdentifier(con, paste0("gnaf_shape_", .geography_name(layer)))
  x <- DBI::dbGetQuery(con, sprintf(paste(
    "SELECT code, name, wkt FROM %s WHERE xmax >= %f AND xmin <= %f AND ymax >= %f AND ymin <= %f LIMIT %d"),
    t, box[1L], box[3L], box[2L], box[4L], as.integer(limit)))
  if (!nrow(x)) return(NULL)
  sf::st_sf(code = x$code, name = x$name, geometry = sf::st_as_sfc(x$wkt, crs = 4326))
}
