#' Sum values within a radius around target coordinates
#'
#' @description Sums reference weights within a fixed radius of each target
#' point. Reference objects can be points, disks, or polygonal geometries.
#'
#' @param targets A data.frame of target points for which sums are calculated.
#'   Must include at least two coordinate columns in \code{crs_targets}.
#'   An \code{sf} POINT object can be supplied instead.
#' @param reference A data.frame containing reference points. Must include at least
#'   two coordinate columns in \code{crs_reference} and the value to summarize.
#'   An \code{sf} POINT, POLYGON or MULTIPOLYGON object can be supplied instead.
#' @param value A string giving the name of the column in `reference` to be summed.
#' @param lon_targets,lat_targets Deprecated aliases for \code{x_targets} and
#'   \code{y_targets}. Conflicting selectors for the same coordinate are an error.
#' @param lon_reference,lat_reference Deprecated aliases for \code{x_reference}
#'   and \code{y_reference}.
#' @param x_targets A string naming the first target coordinate column
#'   (longitude or projected x), in \code{crs_targets}. Default is \code{"lon"}.
#' @param y_targets A string naming the second target coordinate column
#'   (latitude or projected y), in \code{crs_targets}. Default is \code{"lat"}.
#' @param x_reference A string naming the first reference coordinate column
#'   (longitude or projected x), in \code{crs_reference}. Default is \code{"lon"}.
#' @param y_reference A string naming the second reference coordinate column
#'   (latitude or projected y), in \code{crs_reference}. Default is \code{"lat"}.
#' @param radius Numeric. Radius of the circle in meters. Must be positive
#'   (default: 200).
#' @param progress Logical. Whether to display a progress bar. Default is `TRUE`.
#' @param result_col A string giving the name of the output column.
#'   Default is `"radius_sum"`.
#' @param crs_targets Input CRS of \code{targets}, as an EPSG code, character CRS
#'   definition, or \code{sf::st_crs()} object. Defaults to \code{crs} for plain
#'   data frames; \code{sf} inputs use their stored CRS. Coordinate-column
#'   arguments are ignored for \code{sf} inputs.
#' @param crs_reference Input CRS of \code{reference}, in the same formats as
#'   \code{crs_targets}, with the same default and \code{sf} behaviour.
#'   The two data sets may use different CRS definitions. Explicit CRS
#'   arguments must agree with any \code{sf} geometry CRS.
#' @param crs Shared input CRS for plain data frames. Default is \code{4326}.
#'   Explicit \code{crs_targets} or \code{crs_reference} take precedence.
#' @param object_radius Disk radii in metres: one non-negative number, a numeric
#'   vector in reference row order, or the name of a numeric reference column.
#'   \code{NULL} (default) or all zero uses the original point calculation.
#'   Do not supply this argument with polygonal reference objects.
#'
#' @return A data.frame equal to `targets` with an additional numeric column
#'   named by `result_col` containing the summed values from `reference`.
#'   Target coordinates and column names are preserved in their original CRS.
#'   \code{sf} targets return an \code{sf} object with their original geometry.
#'
#' @details
#' This function uses a C++ backend for efficient distance calculations
#' with Haversine distances when both inputs are geographic. If either input
#' is projected, Euclidean distances are used in the target CRS when projected,
#' otherwise in the reference CRS. The other input is aligned to that CRS only
#' when necessary. Linear units are converted to meters. Use a projected CRS
#' suitable for distance calculations in the study area. The legacy point
#' route excludes records at exactly \code{radius}.
#'
#' A point score at a centre returned by \code{\link{concentration_hotspot}}
#' need not reproduce the hotspot value, even in the same projected CRS:
#' the ordinary search uses a closed comparison with a numerical allowance.
#' Use the hotspot's contributing records to reconcile its reported score.
#' This function does not verify a bound on the continuous optimum.
#'
#' The disk and polygon routes use planar distances and include boundary
#' contact, up to a small floating-point guard. A reference disk contributes
#' when its centre is within \code{radius + object_radius} of the target.
#' If both disk inputs are geographic, project at least one to a suitable
#' planar CRS first. Polygonal references must be valid, non-empty 2-D
#' geometries in a projected CRS. Their minimum distance to the target is
#' evaluated without approximating the target circle. A multipart object
#' contributes its weight at most once. All radii are in metres.
#'
#' @useDynLib spatialrisk
#' @importFrom Rcpp sourceCpp
#' @importFrom Rcpp evalCpp
#' @import RcppProgress
#' @importFrom rlang abort
#'
#' @author Martin Haringa
#'
#' @examples
#' targets <- data.frame(location = c("p1", "p2"),
#'                       lon = c(6.561561, 6.561398),
#'                       lat = c(53.21369, 53.21326))
#'
#' reference <- data.frame(lon = c(6.5614, 6.5620, 6.5630),
#'                         lat = c(53.2132, 53.2140, 53.2150),
#'                         amount = c(10, 20, 15))
#'
#' radius_sum(targets, reference, value = "amount", radius = 100,
#'            progress = FALSE)
#'
#' # Targets and reference points can use different input CRS definitions.
#' projected <- convert_crs_df(targets, 4326, 28992,
#'   x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
#' radius_sum(projected, reference, "amount", x_targets = "x",
#'   y_targets = "y", crs_targets = 28992, progress = FALSE)
#'
#' points_sf <- sf::st_as_sf(reference, coords = c("lon", "lat"), crs = 4326)
#' radius_sum(points_sf, points_sf, "amount", progress = FALSE)
#'
#' centres <- sf::st_transform(points_sf, 28992)
#' radius_sum(centres, centres, "amount", radius = 30,
#'            object_radius = c(5, 10, 4), progress = FALSE)
#'
#' @export
radius_sum <- function(targets, reference, value,
                       x_targets = "lon", y_targets = "lat",
                       x_reference = "lon", y_reference = "lat",
                       radius = 200, progress = TRUE,
                       result_col = "radius_sum",
                       crs_targets = 4326, crs_reference = 4326, crs = 4326,
                       object_radius = NULL,
                       lon_targets = lifecycle::deprecated(),
                       lat_targets = lifecycle::deprecated(),
                       lon_reference = lifecycle::deprecated(),
                       lat_reference = lifecycle::deprecated()) {
  if (!missing(lon_targets))
    x_targets <- coordinate_alias("radius_sum", x_targets, lon_targets, !missing(x_targets))
  if (!missing(lat_targets))
    y_targets <- coordinate_alias("radius_sum", y_targets, lat_targets, !missing(y_targets))
  if (!missing(lon_reference))
    x_reference <- coordinate_alias("radius_sum", x_reference, lon_reference, !missing(x_reference))
  if (!missing(lat_reference))
    y_reference <- coordinate_alias("radius_sum", y_reference, lat_reference, !missing(y_reference))

  targets_crs_supplied <- !missing(crs_targets) || !missing(crs)
  reference_crs_supplied <- !missing(crs_reference) || !missing(crs)
  if (missing(crs_targets)) crs_targets <- crs
  if (missing(crs_reference)) crs_reference <- crs
  target_info <- get_coordinate_info(targets, crs_targets,
    x_targets, y_targets, targets_crs_supplied, argument = "crs_targets")
  polygons <- inherits(reference, "sf") &&
    any(sf::st_geometry_type(reference) != "POINT")
  if (!polygons && !is.null(object_radius))
    object_radius <- object_radii(object_radius, reference)
  if (polygons || any(object_radius > 0)) {
    return(radius_object_sum(targets, reference, target_info, crs_reference,
      reference_crs_supplied, x_reference, y_reference, value, radius,
      progress, result_col, object_radius))
  }
  reference_info <- get_coordinate_info(reference, crs_reference,
    x_reference, y_reference, reference_crs_supplied, argument = "crs_reference")
  target_data <- target_info$data
  reference_data <- reference_info$data
  x_targets <- target_info$x
  y_targets <- target_info$y
  x_reference <- reference_info$x
  y_reference <- reference_info$y

  if (!is.numeric(radius) || length(radius) != 1 || !is.finite(radius) ||
      radius <= 0) {
    rlang::abort(
      c(
        paste0("Can't calculate sums with `radius = ", radius, "`."),
        "x" = "`radius` must be a single finite positive number."
      ),
      call = NULL
    )
  }

  if (!is.logical(progress) || length(progress) != 1 ||
      is.na(progress)) {
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  }

  column_args <- list(value, x_targets, y_targets, x_reference,
                      y_reference, result_col)
  if (!all(vapply(column_args, is.character, logical(1))) ||
      !all(vapply(column_args, length, integer(1)) == 1) ||
      any(is.na(unlist(column_args, use.names = FALSE)))) {
    stop("Column arguments must be single non-missing strings.", call. = FALSE)
  }

  if (!all(c(x_targets, y_targets) %in% names(target_data))) {
    stop("`targets` does not contain columns '", x_targets, "' and '",
         y_targets, "'.", call. = FALSE)
  }

  if (!all(c(x_reference, y_reference, value) %in% names(reference_data))) {
    stop("`reference` does not contain required columns '", x_reference,
         "', '", y_reference, "', and '", value, "'.", call. = FALSE)
  }

  if (result_col %in% names(targets)) {
    stop("`targets` already contains column '", result_col, "'. Choose a ",
         "different `result_col` to avoid overwriting data.", call. = FALSE)
  }

  numeric_cols <- list(
    x_targets = target_data[[x_targets]],
    y_targets = target_data[[y_targets]],
    x_reference = reference_data[[x_reference]],
    y_reference = reference_data[[y_reference]],
    value = reference_data[[value]]
  )
  invalid_numeric <- names(numeric_cols)[
    !vapply(numeric_cols, is.numeric, logical(1))
  ]

  if (length(invalid_numeric) > 0) {
    stop("The following columns must be numeric: ",
         paste(invalid_numeric, collapse = ", "),
         call. = FALSE)
  }

  working <- if (!target_info$geographic) target_info else reference_info
  if (!nrow(targets)) {
    targets[[result_col]] <- numeric()
    return(targets)
  }
  targets_df <- distance_coordinates(target_info, working)
  reference_df <- distance_coordinates(reference_info, working)
  reference_df$value <- reference_data[[value]]
  res <- if (working$geographic) {
    concentration_loop_cpp(targets_df, reference_df, radius, progress)
  } else {
    concentration_loop_xy_cpp(targets_df, reference_df, radius, progress)
  }
  targets[[result_col]] <- res$cumulation
  targets
}
