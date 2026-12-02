## Spatial helpers: shapefile import, fast lookup, plotting

# The ABS SA2 2021 boundaries bundled in inst/extdata. Resolved at call time
# rather than baked into the formals so the path is right for wherever the
# package is installed.
.default_sa2_shapefile <- function() {
  system.file("extdata", "SA2", "SA2_2021_AUST_GDA2020.shp", package = "gnafr")
}

#' Read a shapefile and print available columns
#'
#' This reads a polygon shapefile using the \code{sf} package and verbosely prints
#' the non-geometry column names and their classes. It defaults to the ABS SA2
#' 2021 boundaries shipped with the package, so it works out of the box on any
#' platform (the previous default was a \file{C:/temp} path that only ever
#' existed on one machine).
#'
#' @param path Path to a shapefile (.shp). Defaults to the bundled SA2 2021
#'   boundaries.
#' @param quiet If \code{FALSE} (default), print read messages, CRS and attribute columns.
#' @param ... Passed to \code{sf::st_read}.
#' @return An \code{sf} object (invisible).
#' @examples
#' \dontrun{
#' sa2 <- read_shapefile()
#' }
#' @export
read_shapefile <- function(path = .default_sa2_shapefile(), quiet = FALSE, ...) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Package 'sf' is required; please install it.")
  if (!file.exists(path)) stop(sprintf("Shapefile not found: %s", path))
  sf_obj <- sf::st_read(path, quiet = quiet, ...)
  if (isTRUE(quiet)) return(invisible(sf_obj))
  attrs <- sf::st_drop_geometry(sf_obj)
  cols <- names(attrs)
  classes <- vapply(attrs, function(x) paste(class(x), collapse = "/"), character(1))
  message("Shapefile: ", path)
  message("CRS: ", as.character(sf::st_crs(sf_obj)))
  message("Available non-geometry columns:")
  for (i in seq_along(cols)) message(sprintf(" - %s : %s", cols[i], classes[i]))
  invisible(sf_obj)
}

#' Subset an `sf` object by a column value
#'
#' @param sf_obj An `sf` polygon object.
#' @param var Character name of the column to filter on.
#' @param values Value or vector of values to keep (uses \code{\%in\%}).
#' @param invert If `TRUE`, keep rows not matching `values`.
#' @return Subsetted `sf` object.
#' @export
subset_shapefile <- function(sf_obj, var, values, invert = FALSE) {
  if (missing(var) || !is.character(var)) stop("`var` must be a character column name")
  if (!var %in% names(sf::st_drop_geometry(sf_obj))) stop(sprintf("Column '%s' not found in shapefile", var))
  sel <- sf_obj[[var]] %in% values
  if (invert) sel <- !sel
  sf_obj[which(sel), , drop = FALSE]
}

#' Fast point-in-polygon lookup using `sf` + `data.table`
#'
#' Map a table of latitude/longitude points to attributes from a polygon
#' shapefile. Points are processed in chunks using the indexed
#' `sf::st_intersects` predicate. Repeated coordinates within each chunk are
#' looked up once, then expanded back to the original rows.
#'
#' @param points_dt A `data.table` (or coercible) with longitude and latitude columns.
#' @param shapes An `sf` polygon object (e.g. as returned by `read_shapefile`).
#' @param lat Name of latitude column in `points_dt` (default `"latitude"`).
#' @param lon Name of longitude column in `points_dt` (default `"longitude"`).
#' @param return_cols Character vector of columns from `shapes` to return (default: all non-geometry columns).
#' @param chunk_size Integer number of points to process per chunk (tune for memory).
#'   Use `NULL` to process all points in a single spatial lookup, without batching.
#' @param multiple If `"first"` (default) return first matching polygon per point; if `"all"` return all matches.
#' @param verbose Print progress messages if `TRUE`.
#' @param points_crs CRS of the input coordinates, accepted by `sf::st_crs`.
#'   Default 4326 (WGS84 longitude/latitude). Use the datum of the source data,
#'   e.g. 7844 for GDA2020 or 4283 for GDA94. For projected coordinates, `lon`
#'   names the easting/x column and `lat` names the northing/y column.
#' @details Coordinates are transformed to the polygon CRS before lookup.
#'   Missing, non-finite and out-of-range geographic coordinates return missing
#'   polygon attributes. Empty polygons are ignored. With `multiple = "first"`,
#'   overlapping polygons are resolved in their original row order. Input rows,
#'   attribute types and the caller's data are preserved.
#' @return A `data.table` combining the input point columns with the requested polygon attributes (one row per input point or per match if `multiple = "all"`).
#' @export
spatial_lookup <- function(points_dt, shapes, lat = "latitude", lon = "longitude",
                           return_cols = NULL, chunk_size = 100000L,
                           multiple = c("first", "all"), verbose = TRUE,
                           points_crs = 4326) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Package 'sf' is required; please install it.")
  multiple <- match.arg(multiple)
  if (!is.null(chunk_size)) chunk_size <- .as_positive_integer(chunk_size, "chunk_size")
  points_dt <- data.table::as.data.table(points_dt)
  if (length(lat) != 1L || length(lon) != 1L ||
      !is.character(lat) || !is.character(lon) ||
      is.na(lat) || is.na(lon) || lat == lon ||
      !all(c(lat, lon) %in% names(points_dt)))
    stop("Latitude/longitude columns not found or not distinct in points_dt", call. = FALSE)
  if (!is.numeric(points_dt[[lat]]) || !is.numeric(points_dt[[lon]]))
    stop("Latitude/longitude columns must be numeric", call. = FALSE)
  if (!inherits(shapes, "sf") || is.na(sf::st_crs(shapes)))
    stop("'shapes' must be an sf object with a known CRS", call. = FALSE)
  points_crs <- sf::st_crs(points_crs)
  if (is.na(points_crs)) stop("'points_crs' must be a known CRS", call. = FALSE)
  geographic_points <- isTRUE(sf::st_is_longlat(points_crs))

  shapes_dt <- data.table::as.data.table(sf::st_drop_geometry(shapes))
  if (is.null(return_cols)) return_cols <- names(shapes_dt)
  if (!is.character(return_cols) || anyNA(return_cols) ||
      anyDuplicated(return_cols) || !all(return_cols %in% names(shapes_dt)))
    stop("'return_cols' must name distinct columns in shapes", call. = FALSE)
  if (any(return_cols %in% names(points_dt)))
    stop("Requested shape columns already exist in points_dt: ",
         paste(intersect(return_cols, names(points_dt)), collapse = ", "), call. = FALSE)
  if (length(return_cols) == 0L && multiple == "first")
    return(data.table::copy(points_dt))
  n <- nrow(points_dt)
  if (n == 0L)
    return(cbind(data.table::copy(points_dt), shapes_dt[0L, return_cols, with = FALSE]))
  if (is.null(chunk_size)) chunk_size <- n

  chunk_starts <- seq.int(1L, n, by = chunk_size)
  out_list <- vector("list", length(chunk_starts))
  shapes_crs <- sf::st_crs(shapes)
  shape_geometry <- sf::st_geometry(shapes)
  nonempty_shapes <- which(!sf::st_is_empty(shape_geometry))
  shape_geometry <- shape_geometry[nonempty_shapes]

  for (i in seq_along(chunk_starts)) {
    start <- chunk_starts[i]
    end <- min(n, as.double(start) + chunk_size - 1L)
    chunk <- points_dt[start:end]
    valid_coordinates <- is.finite(chunk[[lon]]) & is.finite(chunk[[lat]])
    if (geographic_points)
      valid_coordinates <- valid_coordinates &
        abs(chunk[[lon]]) <= 180 & abs(chunk[[lat]]) <= 90
    valid <- which(valid_coordinates)
    intersections <- vector("list", nrow(chunk))
    if (length(valid) > 0L && length(nonempty_shapes) > 0L) {
      coordinates <- data.table::data.table(
        lng = chunk[[lon]][valid], lat = chunk[[lat]][valid])
      unique_coordinates <- unique(coordinates)
      coordinate_rows <- unique_coordinates[coordinates, on = c("lng", "lat"), which = TRUE]
      pts_sf <- sf::st_as_sf(unique_coordinates, coords = c("lng", "lat"), crs = points_crs)
      if (!identical(sf::st_crs(pts_sf), shapes_crs))
        pts_sf <- sf::st_transform(pts_sf, shapes_crs)
      hits <- sf::st_intersects(pts_sf, shape_geometry, sparse = TRUE)
      hits <- lapply(hits, function(x) nonempty_shapes[x])
      intersections[valid] <- hits[coordinate_rows]
    }

    # Index the original attribute columns so NA rows retain character, Date,
    # factor and integer types. Chunks already follow input order, so no
    # temporary point-ID column or final sort is necessary.
    if (multiple == "first") {
      shape_rows <- vapply(intersections,
        function(hits) if (length(hits)) hits[1L] else NA_integer_, integer(1L))
      point_rows <- seq_len(nrow(chunk))
    } else {
      intersections[lengths(intersections) == 0L] <- list(NA_integer_)
      point_rows <- rep(seq_len(nrow(chunk)), lengths(intersections))
      shape_rows <- unlist(intersections, use.names = FALSE)
    }
    out_list[[i]] <- if (length(return_cols)) {
      cbind(chunk[point_rows], shapes_dt[shape_rows, return_cols, with = FALSE])
    } else {
      chunk[point_rows]
    }
    if (isTRUE(verbose)) message(sprintf("Processed points %d..%d", start, end))
  }
  data.table::rbindlist(out_list, use.names = TRUE)
}

#' Plot polygon boundaries and a heatmap of latitude/longitude points
#'
#' Draws polygon boundaries (optionally simplified) and overlays a 2D density
#' heatmap of the provided points. Uses `ggplot2` + `sf` for fast, static
#' plotting. For very large point sets, consider pre-aggregating or using
#' a smaller `chunk_size` when performing lookups.
#'
#' @param shapes An `sf` polygon object.
#' @param points_dt Optional data.frame / data.table of points with latitude/longitude.
#' @param lat Name of latitude column in `points_dt`.
#' @param lon Name of longitude column in `points_dt`.
#' @param simplify_tolerance If provided (numeric), geometries are simplified with this tolerance.
#' @param bins Number of grid cells for density estimation (higher = finer).
#' @param alpha Alpha for the density raster.
#' @param palette Color palette function (defaults to `viridisLite::viridis`).
#' @param verbose If `TRUE`, report geometry simplification.
#' @param use_leaflet If `TRUE`, render an interactive `leaflet` map using `leaflet.extras::addHeatmap`.
#' @param heatmap_options A named list of options passed to the leaflet heatmap (e.g. `radius`, `blur`, `max`, `minOpacity`).
#' @return A `ggplot` object (when `use_leaflet = FALSE`) or a `leaflet` map object (when `use_leaflet = TRUE`).
#' @export
plot_boundaries_heatmap <- function(shapes, points_dt = NULL, lat = "latitude", lon = "longitude",
                                    simplify_tolerance = NULL, bins = 150, alpha = 0.6,
                                    palette = viridisLite::viridis, verbose = TRUE,
                                    use_leaflet = FALSE, heatmap_options = list()) {
  if (!requireNamespace("sf", quietly = TRUE)) stop("Package 'sf' is required; please install it.")
  if (!requireNamespace("ggplot2", quietly = TRUE)) stop("Package 'ggplot2' is required; please install it.")

  shp <- shapes
  if (!is.null(simplify_tolerance)) {
    if (isTRUE(verbose)) message(sprintf("Simplifying geometries with tolerance %s", simplify_tolerance))
    shp <- sf::st_simplify(shp, dTolerance = simplify_tolerance)
  }

  shp_plot <- sf::st_transform(shp, 4326)

  if (isTRUE(use_leaflet)) {
    if (!requireNamespace("leaflet", quietly = TRUE)) stop("Package 'leaflet' is required; please install it.")
    if (!requireNamespace("leaflet.extras", quietly = TRUE)) stop("Package 'leaflet.extras' is required; please install it.")

    # prepare points
    if (is.null(points_dt)) {
      m <- leaflet::addTiles(leaflet::leaflet())
      m <- leaflet::addPolygons(m, data = shp_plot, fill = FALSE, color = "black", weight = 1)
      return(m)
    }

    pts_df <- data.table::as.data.table(points_dt)
    if (!(lat %in% names(pts_df) && lon %in% names(pts_df))) stop("Latitude/longitude columns not found in points_dt")
    pts_df2 <- data.table::copy(pts_df)
    # drop NA coords
    pts_df2 <- pts_df2[!is.na(get(lat)) & !is.na(get(lon))]
    if (nrow(pts_df2) == 0L) {
      m <- leaflet::addTiles(leaflet::leaflet())
      m <- leaflet::addPolygons(m, data = shp_plot, fill = FALSE, color = "black", weight = 1)
      return(m)
    }

    # normalize column names to lat/lng for leaflet formula interface
    setnames(pts_df2, old = c(lon, lat), new = c("lng", "lat"))

    # heatmap options defaults
    hm_def <- list(radius = 15, blur = 20, max = 1, minOpacity = 0.5)
    hm <- utils::modifyList(hm_def, heatmap_options)

    m <- leaflet::leaflet(data = pts_df2)
    m <- leaflet::addProviderTiles(m, leaflet::providers$CartoDB.Positron)
    m <- leaflet::addPolygons(m, data = shp_plot, fill = FALSE, color = "black", weight = 1)

    # use addHeatmap from leaflet.extras
    m <- leaflet.extras::addHeatmap(m, lng = ~lng, lat = ~lat,
                                         blur = hm$blur, max = hm$max,
                                         radius = hm$radius, minOpacity = hm$minOpacity)
    return(m)
  }

  # ggplot fallback
  p <- ggplot2::ggplot() + ggplot2::geom_sf(data = shp_plot, fill = NA, colour = "black", size = 0.25)

  if (!is.null(points_dt)) {
    pts_df <- data.table::as.data.table(points_dt)
    if (!(lat %in% names(pts_df) && lon %in% names(pts_df))) stop("Latitude/longitude columns not found in points_dt")
    p <- p + ggplot2::stat_density_2d(data = pts_df, ggplot2::aes_string(x = lon, y = lat, fill = "..density.."), geom = "raster", contour = FALSE, n = bins, alpha = alpha) +
      ggplot2::scale_fill_gradientn(colours = palette(256)) +
      ggplot2::geom_point(data = pts_df, ggplot2::aes_string(x = lon, y = lat), colour = "red", alpha = 0.4, size = 0.5)
  }

  p
}
