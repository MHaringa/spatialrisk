#' Find points within radius around one or more centre coordinates
#'
#' @description This function selects rows from a data frame whose
#' coordinates fall within a given radius (in meters)
#' from one or more specified centre points. It also calculates the distance
#' of each point to the centre.
#'
#' @param data A data.frame with two coordinate columns, or an \code{sf} object
#'   with non-empty, two-dimensional POINT geometries.
#' @param lon_center Numeric scalar or vector, first coordinate(s) of the circle
#'   centre(s) (longitude or projected x), in the same \code{crs} as \code{data}.
#' @param lat_center Numeric scalar or vector, second coordinate(s) of the circle
#'   centre(s) (latitude or projected y), in the same \code{crs} as \code{data}.
#' @param lon A string with the name of the first coordinate column in
#'   \code{data} (longitude or projected x), interpreted in \code{crs}.
#'   Ignored for \code{sf} input, which uses its geometry.
#' @param lat A string with the name of the second coordinate column in
#'   \code{data} (latitude or projected y), interpreted in \code{crs}.
#'   Ignored for \code{sf} input.
#' @param radius Numeric, circle radius in meters. Default is 200.
#' @param sort Logical, if `TRUE` results are sorted by distance within each centre.
#' @param crs Input CRS shared by the records and centre coordinates, as an EPSG
#'   code, character CRS definition, or \code{sf::st_crs()} object. Default is
#'   \code{4326} for plain data frames. For \code{sf} input the stored geometry
#'   CRS is used automatically; an explicitly supplied conflicting CRS is an
#'   error. Centre coordinates must use that same input CRS.
#'
#' @return A data frame subset of `data` with an extra column `distance_m` and
#'   if multiple centres are provided, also a column `center_index`.
#'   Original record coordinates and column names are preserved in the input CRS.
#'   \code{sf} input returns an \code{sf} subset with its geometry and CRS intact.
#'
#' @details Geographic coordinates use the existing Haversine calculation.
#'   Projected coordinates use Euclidean distances directly, with known linear
#'   units converted to meters. Choose a projected CRS appropriate for local
#'   distance calculations; projection distortion is not corrected. Points
#'   exactly on the radius are excluded, as in the original geographic API.
#'   Output names \code{distance_m} and, for multiple centres,
#'   \code{center_index} must not already be attributes of \code{sf} input.
#'
#' @author Martin Haringa
#'
#' @examples
#' nearby <- points_within_radius(
#'   Groningen,
#'   lon_center = 6.52,
#'   lat_center = 53.24,
#'   radius = 200
#' )
#' head(nearby)
#' sum(nearby$amount)
#'
#' # Query two centres; center_index identifies the corresponding centre.
#' nearby_centres <- points_within_radius(
#'   Groningen,
#'   lon_center = c(6.52, 6.55),
#'   lat_center = c(53.24, 53.23),
#'   radius = 200
#' )
#' head(nearby_centres[, c("center_index", "amount", "distance_m")])
#'
#' # Supply projected coordinates directly; the output keeps x and y unchanged.
#' projected <- convert_crs_df(Groningen, 4326, 28992,
#'   x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
#' points_within_radius(projected, projected$x[1], projected$y[1],
#'   lon = "x", lat = "y", crs = 28992)
#'
#' points_sf <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
#' points_within_radius(points_sf, projected$x[1], projected$y[1])
#'
#' @export
points_within_radius <- function(data, lon_center, lat_center,
                                 lon = "lon", lat = "lat",
                                 radius = 200, sort = TRUE, crs = 4326) {

  info <- get_coordinate_info(data, crs, lon, lat, !missing(crs))
  coordinates <- info$data
  lon <- info$lon
  lat <- info$lat
  if (!all(c(lon, lat) %in% names(coordinates))) {
    stop("`data` does not contain columns '", lon, "' and '", lat, "'.",
         call. = FALSE)
  }

  if (!is.numeric(coordinates[[lon]]) || !is.numeric(coordinates[[lat]])) {
    stop(lon, " and ", lat, " must be numeric.", call. = FALSE)
  }

  if (!is.numeric(lon_center) || !is.numeric(lat_center)) {
    stop("`lon_center` and `lat_center` must be numeric.", call. = FALSE)
  }

  if (any(is.infinite(c(lon_center, lat_center)))) {
    stop("`lon_center` and `lat_center` must not contain infinite values.",
         call. = FALSE)
  }

  if (length(lon_center) != length(lat_center)) {
    stop("`lon_center` and `lat_center` must be the same length.",
         call. = FALSE)
  }

  if (length(lon_center) < 1) {
    stop("`lon_center` and `lat_center` must not be empty.", call. = FALSE)
  }
  reserved <- c("distance_m", if (length(lon_center) > 1L) "center_index")
  if (!is.null(info$spatial) && any(reserved %in% names(data))) {
    stop("sf attributes conflict with output columns: rename 'distance_m' or 'center_index' before querying.",
         call. = FALSE)
  }

  if (!is.numeric(radius) || length(radius) != 1 || !is.finite(radius) ||
      radius <= 0) {
    stop("`radius` must be a single finite positive numeric value.",
         call. = FALSE)
  }

  if (!is.logical(sort) || length(sort) != 1 || is.na(sort)) {
    stop("`sort` must be TRUE or FALSE.", call. = FALSE)
  }

  df <- distance_coordinates(info)
  centres <- info
  centres$data <- data.frame(lon = lon_center, lat = lat_center)
  centres$lon <- "lon"
  centres$lat <- "lat"
  centre_xy <- distance_coordinates(centres)
  if (!info$geographic) {
    incircle <- points_in_radius_xy_cpp(df$x, df$y,
      centre_xy$x, centre_xy$y, radius)
    result <- data[incircle$id, , drop = FALSE]
    result$distance_m <- incircle$distance_m
    if (length(lon_center) > 1L) result$center_index <- incircle$center_index
    if (sort) result <- result[order(incircle$center_index, incircle$distance_m), , drop = FALSE]
    rownames(result) <- NULL
    return(result)
  }
  lon_center <- centre_xy$lon
  lat_center <- centre_xy$lat

  if (length(lon_center) > 1) {
    incircle <- points_in_radius_multi_cpp(df, lat_center, lon_center, radius)
    incircle_df <- data[incircle$id, , drop = FALSE]
    incircle_df$distance_m <- incircle$distance_m
    incircle_df$center_index <- incircle$center_index
    if (sort) {
      incircle_df <- incircle_df[order(incircle_df$center_index,
                                       incircle_df$distance_m), ]
    }
    rownames(incircle_df) <- NULL
    incircle_df
  } else {
    incircle <- points_in_radius_cpp(df, lat_center, lon_center, radius)
    incircle_df <- data[incircle$id, , drop = FALSE]
    incircle_df$distance_m <- incircle$distance_m
    if (sort) {
      incircle_df <- incircle_df[order(incircle_df$distance_m), ]
    }
    rownames(incircle_df) <- NULL
    incircle_df
  }
}
