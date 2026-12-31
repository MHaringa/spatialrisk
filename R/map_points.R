#' Create interactive point map
#'
#' @description Creates an interactive map for a data.frame containing
#' point coordinates, optionally colored by a selected variable.
#'
#' @param data A data.frame containing coordinate columns, or an \code{sf}
#'   object with non-empty XY POINT geometries.
#' @param value A string giving the name of the column in \code{data} to be
#'   visualized. If \code{NULL}, points are mapped without a color variable.
#' @param lon,lat Deprecated aliases for \code{x} and \code{y}. Supplying
#'   conflicting names for the same coordinate is an error.
#' @param x A string with the name of the first coordinate column (longitude
#'   or projected x). Default is \code{"lon"}. Coordinates are interpreted in
#'   \code{crs} (EPSG:4326 by default). Ignored for \code{sf} input.
#' @param y A string with the name of the second coordinate column (latitude
#'   or projected y). Default is \code{"lat"}. Coordinates must use the same
#'   input \code{crs} as \code{x}. Ignored for \code{sf} input.
#' @param crs Input CRS as an EPSG code, character definition, or
#'   \code{sf::st_crs()} object. Defaults to \code{4326} for plain data frames.
#'   \code{sf} inputs use their geometry CRS automatically; explicit conflicting
#'   CRS arguments are rejected.
#' @param at Optional numeric vector; breakpoints used for visualization.
#' @param layer_name Optional layer name passed to \code{mapview}.
#' @param basemaps Character vector of basemap providers. The first provider
#'   is shown initially; the others are available in the layer control.
#'   Defaults to \code{"Esri.WorldGrayCanvas"}, \code{"OpenStreetMap"}, and
#'   \code{"Esri.WorldImagery"}. Passed to \code{mapview::mapview()}.
#' @param point_size A positive number giving the point radius in screen
#'   pixels. Default is \code{3.5}; the size is constant across records.
#' @param point_alpha Point fill opacity between \code{0} (transparent) and
#'   \code{1} (opaque). Default is \code{0.65}.
#' @param palette A palette name from \code{grDevices::hcl.pals()}, a vector
#'   of colors, or a function returning \code{n} colors. Default is
#'   \code{"viridis"}.
#' @param ... Additional arguments passed to \code{mapview::mapview()}.
#'   The mapview arguments \code{cex}, \code{alpha.regions}, and
#'   \code{col.regions} override \code{point_size}, \code{point_alpha}, and
#'   \code{palette}, respectively. Points have no outline by default;
#'   supply \code{lwd} to change the outline width. Markers gain a thin white
#'   outline on \code{"OpenStreetMap"} and \code{"Esri.WorldImagery"}; switching to
#'   other basemaps restores the original style. Maps use Leaflet canvas
#'   rendering by default so this also works when mapview is configured to use
#'   FlatGeobuf or WebGL. Global mapview settings are restored after rendering.
#'   Supply \code{canvas = FALSE} for SVG rendering. An explicit \code{gl = TRUE}
#'   uses WebGL instead and bypasses the automatic basemap outlines.
#'
#' @return An interactive \code{mapview} object.
#'
#' @importFrom sf st_as_sf
#'
#' @examples
#' \dontrun{
#' map_points(Groningen, value = "amount")
#' map_points(Groningen, value = "amount", basemaps = "OpenStreetMap")
#' map_points(Groningen, value = "amount", point_size = 4,
#'            point_alpha = 0.8, palette = "cividis")
#' }
#'
#' @export
map_points <- function(data, value = NULL, x = "lon", y = "lat",
                       crs = 4326, at = NULL, layer_name = NULL, ...,
                       basemaps = c("Esri.WorldGrayCanvas", "OpenStreetMap",
                                    "Esri.WorldImagery"),
                       point_size = 3.5, point_alpha = 0.65,
                       palette = "viridis",
                       lon = lifecycle::deprecated(),
                       lat = lifecycle::deprecated()) {
  if (!missing(lon)) x <- coordinate_alias("map_points", x, lon, !missing(x))
  if (!missing(lat)) y <- coordinate_alias("map_points", y, lat, !missing(y))

  if (!requireNamespace("mapview", quietly = TRUE)) {
    stop("mapview is needed for this function to work. Install it via ",
         "install.packages(\"mapview\")", call. = FALSE)
  }
  extra_args <- list(...)
  if ("house_icons" %in% names(extra_args)) {
    stop("`house_icons` is no longer supported; records use circular markers.",
         call. = FALSE)
  }
  info <- get_coordinate_info(data, crs, x, y, !missing(crs), distance = FALSE)
  coordinates <- info$data
  x <- info$x
  y <- info$y

  column_args <- list(x, y)
  if (!is.null(value)) {
    column_args <- c(column_args, list(value))
  }

  if (!all(vapply(column_args, is.character, logical(1))) ||
      !all(vapply(column_args, length, integer(1)) == 1) ||
      any(is.na(unlist(column_args, use.names = FALSE)))) {
    stop("Column arguments must be single non-missing strings.", call. = FALSE)
  }

  if (!is.null(value) && !value %in% names(data)) {
    stop("Column '", value,
         "' not found in `data`. Please specify an existing column with `value`.",
         call. = FALSE)
  }

  if (!all(c(x, y) %in% names(coordinates))) {
    stop("Columns '", x, "' and/or '", y, "' not found in `data`.",
         call. = FALSE)
  }

  if (!is.numeric(coordinates[[x]]) || !is.numeric(coordinates[[y]])) {
    stop(x, " and ", y, " must be numeric.", call. = FALSE)
  }

  if (!is.null(at) && !is.numeric(at)) {
    stop("`at` must be numeric when supplied.", call. = FALSE)
  }

  if (!is.null(layer_name) &&
      (!is.character(layer_name) || length(layer_name) != 1 ||
       is.na(layer_name))) {
    stop("`layer_name` must be a single non-missing string.", call. = FALSE)
  }

  if (!is.numeric(point_size) || length(point_size) != 1L ||
      !is.finite(point_size) || point_size <= 0) {
    stop("`point_size` must be a single positive finite number.", call. = FALSE)
  }

  if (!is.numeric(point_alpha) || length(point_alpha) != 1L ||
      !is.finite(point_alpha) || point_alpha < 0 || point_alpha > 1) {
    stop("`point_alpha` must be a single number between 0 and 1.", call. = FALSE)
  }

  palette_message <- paste0("`palette` must be an HCL palette name, ",
                             "a vector of valid colors, or a palette function.")
  if (is.function(palette)) {
    palette_function <- palette
  } else {
    if (!is.character(palette) || !length(palette) || anyNA(palette)) {
      stop(palette_message, call. = FALSE)
    }
    if (length(palette) == 1L &&
        tolower(palette) %in% tolower(grDevices::hcl.pals())) {
      palette_function <- function(n) grDevices::hcl.colors(n, palette = palette)
    } else {
      palette_function <- tryCatch(grDevices::colorRampPalette(palette),
        error = function(e) stop(palette_message, call. = FALSE))
    }
  }

  obj_sf <- if (is.null(info$spatial)) {
    sf::st_as_sf(coordinates, coords = c(x, y), crs = info$crs)
  } else data

  if (is.null(layer_name)) {
    layer_name <- if (is.null(value)) "points" else value
  }

  style_args <- list(cex = point_size, alpha.regions = point_alpha,
                     col.regions = palette_function, lwd = 0, canvas = TRUE)
  # Keep existing low-level mapview overrides working through `...`.
  for (name in setdiff(names(style_args), names(extra_args))) {
    extra_args[[name]] <- style_args[[name]]
  }
  map <- spatialrisk_leaflet_map(
    c(list(x = obj_sf, zcol = value, layer.name = layer_name, at = at,
           map.types = basemaps), extra_args))
  style_spatialrisk_map(map, basemaps)
}
