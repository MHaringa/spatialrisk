coordinate_alias <- function(caller, current, legacy, supplied) {
  # Capture the formal names at the public entry point, not the column values.
  new <- as.character(substitute(current))
  old <- as.character(substitute(legacy))
  if (supplied && !isTRUE(all.equal(current, legacy, tolerance = 0,
                                     check.attributes = FALSE))) {
    stop("Conflicting coordinate arguments: `", new, "` and its deprecated alias `",
         old, "` must agree when both are supplied.", call. = FALSE)
  }
  lifecycle::deprecate_warn(
    "0.8.5.9000", paste0(caller, "(", old, ")"),
    paste0(caller, "(", new, ")"), always = TRUE,
    env = rlang::caller_env(), user_env = rlang::caller_env(2)
  )
  legacy
}

resolve_input_crs <- function(crs, argument = "crs") {
  valid_format <- inherits(crs, "crs") ||
    (is.character(crs) && length(crs) == 1L && !is.na(crs) && nzchar(crs)) ||
    (is.numeric(crs) && !is.complex(crs) && length(crs) == 1L &&
       is.finite(crs) && crs > 0 && crs <= .Machine$integer.max &&
       crs == floor(crs))
  result <- if (valid_format) {
    tryCatch(sf::st_crs(crs), error = function(e) NULL)
  }
  if (is.null(result) || is.na(result)) {
    stop("`", argument, "` must specify a valid coordinate reference system (e.g. an EPSG code).",
         call. = FALSE)
  }
  result
}

get_coordinate_info <- function(input, crs = 4326, x = "lon", y = "lat",
                                 crs_supplied = FALSE, distance = TRUE,
                                 argument = "crs") {
  spatial <- inherits(input, "sf")
  original <- if (spatial) input else NULL
  if (spatial) {
    input_crs <- sf::st_crs(input)
    if (is.na(input_crs)) {
      stop("The sf input has no CRS. Set its actual CRS before using this function.",
           call. = FALSE)
    }
    if (crs_supplied && !isTRUE(resolve_input_crs(crs, argument) == input_crs)) {
      stop("`crs` conflicts with the CRS stored in the sf geometry.", call. = FALSE)
    }
    geometry <- sf::st_geometry(input)
    if (any(sf::st_geometry_type(geometry) != "POINT") ||
        any(sf::st_is_empty(geometry)) ||
        any(vapply(geometry, length, integer(1)) != 2L)) {
      stop("sf input must contain non-empty, two-dimensional POINT geometries.",
           call. = FALSE)
    }
    data <- sf::st_drop_geometry(input)
    x <- ".spatialrisk_x"
    y <- ".spatialrisk_y"
    while (x %in% names(data)) x <- paste0(".", x)
    while (y %in% names(data)) y <- paste0(".", y)
    xy <- if (nrow(input)) sf::st_coordinates(geometry) else matrix(numeric(), 0, 2)
    data[[x]] <- xy[, 1]
    data[[y]] <- xy[, 2]
  } else {
    input_crs <- resolve_input_crs(crs, argument)
    data <- input
  }
  if (!is.data.frame(data) || !all(c(x, y) %in% names(data))) {
    stop("Coordinate columns '", x, "' and '", y, "' not found in input.",
         call. = FALSE)
  }
  if (!is.numeric(data[[x]]) || !is.numeric(data[[y]])) {
    stop("Coordinate columns must be numeric.", call. = FALSE)
  }
  geographic <- isTRUE(sf::st_is_longlat(input_crs))
  factor <- NULL
  if (distance && !geographic) {
    if (!grepl("PROJCRS\\[|PROJCS\\[", input_crs$wkt)) {
      stop("Distance calculations require a geographic or projected two-dimensional CRS.",
           call. = FALSE)
    }
    factor <- tryCatch(as.numeric(units::set_units(input_crs$ud_unit, "m",
                                                   mode = "standard")),
                       error = function(e) NA_real_)
    if (length(factor) != 1L || !is.finite(factor) || factor <= 0) {
      stop("Projected CRS units cannot be converted to metres. Use a CRS with known linear units.",
           call. = FALSE)
    }
  }
  list(data = data, x = x, y = y, crs = input_crs,
       geographic = geographic, metres_per_unit = factor,
       spatial = original)
}

distance_coordinates <- function(info, working = info) {
  data <- info$data
  if (working$geographic) {
    if (!input_crs_is_wgs84(info$crs)) {
      data <- transform_input_coordinates(data, info$x, info$y,
                                           info$crs, 4326)
    }
    return(data.frame(lon = data[[info$x]], lat = data[[info$y]]))
  }
  if (!isTRUE(info$crs == working$crs)) {
    data <- transform_input_coordinates(data, info$x, info$y,
                                         info$crs, working$crs)
  }
  data.frame(x = data[[info$x]] * working$metres_per_unit,
             y = data[[info$y]] * working$metres_per_unit)
}

crs_definition <- function(crs) {
  if (is.numeric(crs)) paste0("EPSG:", crs) else sf::st_crs(crs)$wkt
}

hotspot_metric_coordinates <- function(data, crs, crs_metric, x, y) {
  # x/y are backend coordinate names, not necessarily source attributes.
  clashes <- setdiff(c("x", "y"), c(x, y))
  data <- data[, !names(data) %in% clashes, drop = FALSE]
  convert_crs_df(data, crs, crs_metric, x, y, "x", "y")
}

hotspot_working_crs <- function(info, crs_metric, supplied) {
  if (!supplied && !info$geographic) {
    if (info$metres_per_unit != 1) {
      stop("Hotspot optimisation needs a metre-based calculation CRS. Supply `crs_metric` explicitly for non-metre input.",
           call. = FALSE)
    }
    crs_metric <- if (is.na(info$crs$epsg)) info$crs else as.numeric(info$crs$epsg)
  }
  check_hotspot_crs_metric(crs_metric)
  crs_metric
}

hotspot_source_crs <- function(params) {
  crs <- params[["crs"]]
  if (is.null(crs)) 4326 else crs
}

input_crs_is_wgs84 <- function(crs) {
  isTRUE(crs == sf::st_crs(4326))
}

transform_input_coordinates <- function(data, x, y, crs_from,
                                         crs_to = 4326) {
  if (identical(x, y)) {
    stop("Coordinate column names must be distinct.", call. = FALSE)
  }
  # Transform only a working coordinate pair, leaving attributes and column
  # order intact even when the input columns themselves are named x and y.
  coordinates <- convert_crs_df(
    data.frame(x = data[[x]], y = data[[y]]),
    crs_from = crs_from, crs_to = crs_to, x_to = "x", y_to = "y"
  )
  data[[x]] <- coordinates$x
  data[[y]] <- coordinates$y
  data
}

hotspot_result_in_input_crs <- function(result, workflow) {
  p <- complete_hotspot_workflow_params(workflow$params)
  crs <- hotspot_source_crs(p)
  if (!input_crs_is_wgs84(sf::st_crs(crs))) attr(result, "crs") <- crs
  if (!is.null(workflow$spatial_input)) {
    original <- workflow$spatial_input
    result$hotspots <- sf::st_as_sf(result$hotspots,
      coords = c(p$x, p$y), crs = crs)
    points <- result$contributing_points
    points[[p$x]] <- points[[p$y]] <- NULL
    geometry_column <- attr(original, "sf_column")
    points[[geometry_column]] <- sf::st_geometry(original)[points$data_row]
    result$contributing_points <- sf::st_as_sf(points)
    attr(result, "crs") <- crs
  }
  result
}
