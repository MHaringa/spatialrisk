#' Defunct geohash hotspot search
#'
#' Geohash searches are no longer supported. For fixed-radius hotspot
#' detection, use \code{\link{concentration_hotspot}()}.
#'
#' @param df,value,lon,lat Former data arguments. Not evaluated.
#' @param lowerbound,radius,grid_distance,gh_precision,display_progress
#'   Former search settings. Not evaluated.
#' @return Always raises a defunct error.
#' @author Martin Haringa
#' @export
#' @keywords internal
highest_concentration <- function(df, value, lon = lon, lat = lat,
                                  lowerbound = NULL, radius = 200,
                                  grid_distance = 25, gh_precision = 6,
                                  display_progress = TRUE) {
  .Defunct("concentration_hotspot", package = "spatialrisk", msg = paste(
    "highest_concentration() is defunct. Geohash searches are no longer supported.",
    "Use concentration_hotspot() for fixed-radius hotspot detection."
  ))
}

#' Defunct geohash neighbourhood refinement
#'
#' Geohash refinement is no longer supported. For new hotspot searches,
#' use \code{\link{concentration_hotspot}()} on the original observations.
#'
#' @param hc,highest_geohash,max.call,verbose,seed Former refinement arguments.
#'   Not evaluated.
#' @return Always raises a defunct error.
#' @author Martin Haringa
#' @export
#' @keywords internal
neighborhood_gh_search <- function(hc, highest_geohash = 1, max.call = 1000,
                                   verbose = TRUE, seed = 1) {
  .Defunct(package = "spatialrisk", msg = paste(
    "neighborhood_gh_search() is defunct. Geohash refinement is no longer supported.",
    "Use concentration_hotspot() on the original observations."
  ))
}

#' Defunct plot method for geohash hotspot results
#'
#' Plotting legacy geohash results is no longer supported. Use \code{plot()}
#' on a new result from \code{\link{concentration_hotspot}()}.
#'
#' @param x Legacy object of class \code{conc}.
#' @param grid_points,legend_title,palette,legend_position,providers,... Former
#'   plotting arguments. Not evaluated.
#' @return Always raises a defunct error.
#' @author Martin Haringa
#' @method plot conc
#' @export
#' @keywords internal
plot.conc <- function(x,
                      grid_points = TRUE,
                      legend_title = NULL,
                      palette = "viridis",
                      legend_position = "bottomleft",
                      providers = c("Esri.WorldGrayCanvas", "OpenStreetMap",
                                    "Esri.WorldImagery"),
                      ...) {
  .Defunct(package = "spatialrisk", msg = paste(
    "plot.conc() is defunct. Plotting legacy geohash results is no longer supported.",
    "Use plot() on a new result from concentration_hotspot()."
  ))
}

#' Defunct plot method for geohash neighbourhood results
#'
#' Plotting legacy geohash results is no longer supported. Use \code{plot()}
#' on a new result from \code{\link{concentration_hotspot}()}.
#'
#' @param x Legacy object of class \code{neighborhood}.
#' @param buffer,legend_title,palette,legend_position,providers,... Former
#'   map settings. Not evaluated.
#' @param palette_circle,legend_position_circle,legend_title_circle Former
#'   circle settings. Not evaluated.
#' @return Always raises a defunct error.
#' @author Martin Haringa
#' @method plot neighborhood
#' @export
#' @keywords internal
plot.neighborhood <- function(x,
                              buffer = 0,
                              legend_title = NULL,
                              palette = "viridis",
                              legend_position = "bottomleft",
                              palette_circle = "YlOrRd",
                              legend_position_circle = "bottomright",
                              legend_title_circle = "Highest concentration",
                              providers = c("Esri.WorldGrayCanvas",
                                            "OpenStreetMap",
                                            "Esri.WorldImagery"),
                              ...) {
  .Defunct(package = "spatialrisk", msg = paste(
    "plot.neighborhood() is defunct. Plotting legacy geohash results is no longer supported.",
    "Use plot() on a new result from concentration_hotspot()."
  ))
}
