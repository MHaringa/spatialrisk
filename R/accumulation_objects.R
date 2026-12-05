object_radii <- function(specification, data) {
  if (is.character(specification)) {
    if (length(specification) != 1L || is.na(specification) ||
        !specification %in% names(data)) {
      stop("Supply an existing numeric column name for `object_radius`.",
           call. = FALSE)
    }
    specification <- data[[specification]]
  }
  n <- nrow(data)
  if (!is.numeric(specification) || is.complex(specification) ||
      !is.null(dim(specification)) ||
      !length(specification) %in% c(1L, n) ||
      any(!is.finite(specification)) || any(specification < 0)) {
    stop("`object_radius` must be finite and non-negative, with one value or one per object.",
         call. = FALSE)
  }
  if (length(specification) == 1L) rep(as.numeric(specification), n) else
    as.numeric(specification)
}

metres_in_planar_crs <- function(crs) {
  crs <- resolve_input_crs(crs)
  if (!grepl("PROJCRS\\[|PROJCS\\[", crs$wkt)) {
    stop("Use a suitable projected CRS for planar disk and polygon calculations.",
         call. = FALSE)
  }
  factor <- tryCatch(as.numeric(units::set_units(crs$ud_unit, "m", mode = "standard")),
                     error = function(e) NA_real_)
  if (length(factor) != 1L || !is.finite(factor) || factor <= 0)
    stop("Projected CRS units must be convertible to metres.", call. = FALSE)
  factor
}

check_accumulation_polygons <- function(x) {
  if (!inherits(x, "sf") ||
      !all(sf::st_geometry_type(x) %in% c("POLYGON", "MULTIPOLYGON")) ||
      any(!vapply(sf::st_geometry(x), inherits, logical(1), "XY"))) {
    stop("Supply two-dimensional sf POLYGON or MULTIPOLYGON geometries.",
         call. = FALSE)
  }
  if (is.na(sf::st_crs(x)))
    stop("The polygon geometry must have a known projected CRS.", call. = FALSE)
  factor <- metres_in_planar_crs(sf::st_crs(x))
  if (any(sf::st_is_empty(x)) || !isTRUE(all(sf::st_is_valid(x)))) {
    stop("Polygon geometries must be non-empty and valid.", call. = FALSE)
  }
  factor
}

#' Convert polygons and multipolygons to minimum enclosing disks
#'
#' @description Convert each polygon or multipolygon into its minimum
#'   enclosing disk, represented by a centre point and a radius.
#'   All non-geometry attributes are retained.
#' @param x An sf object of valid, non-empty two-dimensional POLYGON or
#'   MULTIPOLYGON geometries in a suitable projected CRS.
#' @return An sf POINT object with the input CRS and feature order and an
#'   `object_radius` column in metres. An existing column of that name is
#'   not overwritten. A multipolygon is treated as one object.
#' @details GEOS constructs the minimum bounding circle. Its symmetric
#'   polygonal rendering is used only to recover its centre; the radius is
#'   recomputed from all original vertices with a small outward rounding
#'   guard. The result is a numerical enclosure, not an area-equivalent
#'   disk. Its centre need not belong to the polygon. Requires the GEOS
#'   minimum bounding circle operation (GEOS 3.8 or later).
#' @examples
#' p <- sf::st_as_sfc(c("POLYGON ((0 0, 20 0, 20 10, 0 10, 0 0))",
#'                     "POLYGON ((40 0, 50 0, 50 10, 40 10, 40 0))"), crs = 3857)
#' objects <- sf::st_sf(weight = c(3, 5), geometry = p)
#' if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") >= 0) {
#'   disks <- polygon_to_disk(objects)
#'   upper <- concentration_hotspot(disks, "weight", radius = 15,
#'                                  object_radius = "object_radius", progress = FALSE)
#'   lower <- radius_sum(upper$hotspots, objects, "weight", radius = 15,
#'                       progress = FALSE)$radius_sum
#'   c(lower = lower, upper = upper$hotspots$weight_sum)
#' }
#' @export
polygon_to_disk <- function(x) {
  if ("object_radius" %in% names(x))
    stop("`x` already contains an `object_radius` column.", call. = FALSE)
  factor <- check_accumulation_polygons(x)
  if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") < 0)
    stop("Minimum enclosing disks require GEOS 3.8 or later.", call. = FALSE)
  if (!nrow(x)) {
    sf::st_geometry(x) <- sf::st_sfc(crs = sf::st_crs(x))
    x$object_radius <- numeric()
    return(x)
  }
  geometry <- sf::st_geometry(x)
  circles <- sf::st_minimum_bounding_circle(geometry)
  centre <- sf::st_centroid(circles)
  xy <- sf::st_coordinates(centre)
  radii <- vapply(seq_along(geometry), function(i) {
    vertices <- sf::st_coordinates(sf::st_sfc(geometry[[i]]))[, 1:2, drop = FALSE]
    d <- sqrt(rowSums((sweep(vertices, 2L, xy[i, ], "-") * factor)^2))
    max(d) + 32 * .Machine$double.eps * max(1, abs(vertices * factor), d)
  }, numeric(1))
  sf::st_geometry(x) <- centre
  x$object_radius <- radii
  x
}

polygon_accumulation <- function(target, reference, weight, radius, progress) {
  factor <- check_accumulation_polygons(reference)
  working <- list(crs = sf::st_crs(reference), metres_per_unit = factor,
                  geographic = FALSE)
  xy <- distance_coordinates(target, working)
  good <- which(is.finite(xy$x) & is.finite(xy$y))
  out <- rep(NA_real_, nrow(xy))
  if (!length(good)) return(out)
  if (!nrow(reference)) {
    out[good] <- 0
    return(out)
  }
  x <- xy$x[good] / factor
  y <- xy$y[good] / factor
  slack <- 32 * .Machine$double.eps * max(1, radius, abs(xy$x[good]), abs(xy$y[good]))
  h <- (radius + slack) / factor
  boxes <- lapply(seq_along(x), function(i) {
    xx <- x[i] + c(-h, h, h, -h, -h)
    yy <- y[i] + c(-h, -h, h, h, -h)
    sf::st_polygon(list(cbind(xx, yy)))
  })
  crs <- sf::st_crs(reference)
  geometry <- sf::st_geometry(reference)
  candidates <- sf::st_intersects(sf::st_sfc(boxes, crs = crs), geometry)
  bar <- if (progress) utils::txtProgressBar(max = length(good), style = 3)
  if (!is.null(bar)) on.exit(close(bar), add = TRUE)
  for (i in seq_along(good)) {
    j <- candidates[[i]]
    out[good[i]] <- 0
    if (length(j)) {
      at <- sf::st_point(c(x[i], y[i]))
      points <- sf::st_sfc(rep(list(at), length(j)), crs = crs)
      d <- sf::st_distance(points, geometry[j], by_element = TRUE)
      d <- as.numeric(units::set_units(d, "m", mode = "standard"))
      out[good[i]] <- sum(weight[j[d <= radius + slack]], na.rm = TRUE)
    }
    if (!is.null(bar)) utils::setTxtProgressBar(bar, i)
  }
  out
}

radius_object_sum <- function(targets, reference, target_info, reference_crs,
                              reference_crs_supplied, lon, lat, value, radius,
                              progress, result_col, object_radius) {
  if (!is.numeric(radius) || length(radius) != 1L ||
      !is.finite(radius) || radius <= 0)
    stop("`radius` must be a single finite positive number.", call. = FALSE)
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress))
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  if (!is.character(value) || length(value) != 1L || is.na(value) ||
      !is.numeric(reference[[value]]))
    stop("`value` must identify a numeric reference column.", call. = FALSE)
  if (!is.character(result_col) || length(result_col) != 1L ||
      is.na(result_col) || !nzchar(result_col) || result_col %in% names(targets))
    stop("Choose a new, non-empty `result_col` for the targets.", call. = FALSE)
  is_polygon <- inherits(reference, "sf") &&
    any(sf::st_geometry_type(reference) != "POINT")
  weight <- reference[[value]]
  if (is_polygon) {
    if (!is.null(object_radius))
      stop("Do not supply `object_radius` with polygon reference geometries.", call. = FALSE)
    if (reference_crs_supplied &&
        !isTRUE(resolve_input_crs(reference_crs) == sf::st_crs(reference)))
      stop("`crs_reference` conflicts with the CRS stored in the sf geometry.", call. = FALSE)
    result <- polygon_accumulation(target_info, reference, weight, radius, progress)
  } else {
    info <- get_coordinate_info(reference, reference_crs, lon, lat,
                                reference_crs_supplied, argument = "crs_reference")
    working <- if (!info$geographic) info else target_info
    if (working$geographic)
      stop("Project the reference or targets to a suitable planar CRS for disk evaluation.",
           call. = FALSE)
    xy <- distance_coordinates(info, working)
    lead <- distance_coordinates(target_info, working)
    valid <- is.finite(xy$x) & is.finite(xy$y) & !is.na(weight)
    r <- radius + object_radius[valid]
    idx <- disk_index_cpp(xy$x[valid], xy$y[valid], r, weight[valid],
                          disk_radius_classes(r, radius))
    result <- disk_scores_cpp(idx, lead$x, lead$y, progress)
  }
  targets[[result_col]] <- result
  targets
}
