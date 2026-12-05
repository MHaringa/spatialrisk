#' Construct a hazard layer with metadata
#'
#' @description Combine a raster and descriptive metadata without reading all
#'   raster values into memory. No event or loss model is implied.
#' @param data A \code{terra::SpatRaster} with a valid CRS. File-backed rasters
#'   remain file-backed. Raster stacks are allowed, but extraction requires
#'   an explicit layer choice.
#' @param peril Non-empty character scalar describing the peril.
#' @param intensity_measure Non-empty character scalar naming the intensity.
#' @param unit Non-empty character scalar naming its measurement unit.
#' @param scenario_id Optional non-empty character scenario identifier.
#' @param return_period Optional finite, strictly positive numeric scalar,
#'   expressed in years. This describes the supplied hazard map; it is not
#'   automatically an annual occurrence probability for a spatially coherent
#'   catastrophe event.
#' @param source Optional non-empty character description of the data source.
#' @param date Optional reference date as a \code{Date} or YYYY-MM-DD string.
#' @param data_type Either \code{"continuous"} or \code{"categorical"}.
#'   Rasters with category tables must be declared categorical.
#' @return A lightweight S3 \code{spatialrisk_hazard} list containing the
#'   original raster in \code{data} and descriptive fields in \code{metadata}.
#'   Metadata apply to all layers. No values, units or probabilities are
#'   converted automatically. Printing invisibly returns its input.
#' @seealso \code{\link{read_hazard}}, \code{\link{add_hazard_intensity}}
#' @author Martin Haringa
#' @examples
#' r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
#'                  ymin = 53, ymax = 54, crs = "EPSG:4326")
#' terra::values(r) <- c(0, 0.5, 1, 2)
#' flood <- hazard_layer(r, peril = "flood", intensity_measure = "depth",
#'                       unit = "m", return_period = 200)
#' print(flood)
#' @export
hazard_layer <- function(data, peril, intensity_measure, unit,
                         scenario_id = NULL, return_period = NULL,
                         source = NULL, date = NULL, data_type = "continuous") {
  check_hazard_raster(data)
  metadata <- list(peril = peril, intensity_measure = intensity_measure, unit = unit,
                    scenario_id = scenario_id, return_period = return_period,
                    source = source, date = date, data_type = data_type)
  for (name in c("peril", "intensity_measure", "unit", "scenario_id", "source")) {
    value <- metadata[[name]]
    optional <- name %in% c("scenario_id", "source")
    if (optional && is.null(value)) next
    if (!is.character(value) || length(value) != 1L || is.na(value) || !nzchar(trimws(value))) {
      stop("`", name, "` must be a non-empty character scalar.", call. = FALSE)
    }
  }
  if (!is.null(return_period) &&
      (!is.numeric(return_period) || is.complex(return_period) ||
       length(return_period) != 1L || !is.finite(return_period) || return_period <= 0)) {
    stop("`return_period` must be a finite, strictly positive number of years.", call. = FALSE)
  }
  if (!is.character(data_type) || length(data_type) != 1L || is.na(data_type) ||
      !data_type %in% c("continuous", "categorical")) {
    stop("`data_type` must be 'continuous' or 'categorical'.", call. = FALSE)
  }
  if (data_type == "continuous" && any(terra::is.factor(data))) {
    stop("A raster with categories requires `data_type = \"categorical\"`.", call. = FALSE)
  }
  if (!is.null(date)) {
    if (length(date) != 1L || !(inherits(date, "Date") || is.character(date))) {
      stop("`date` must be a Date or YYYY-MM-DD character scalar.", call. = FALSE)
    }
    checked <- exposure_date_values(date)
    if (any(checked$invalid) || anyNA(checked$value)) {
      stop("`date` must be a valid, non-missing reference date.", call. = FALSE)
    }
    metadata$date <- checked$value
  }
  structure(list(data = data, metadata = metadata), class = "spatialrisk_hazard")
}

#' Read a raster hazard layer
#'
#' @description Read user-supplied raster data with \code{terra::rast()} and
#'   attach metadata using \code{hazard_layer()}.
#' @param file A single non-empty raster filename or GDAL dataset string.
#'   Formats supported by the local terra/GDAL installation, including GeoTIFF
#'   and NetCDF, can be used. No data catalogue or download is provided.
#' @param peril,intensity_measure,unit Required hazard metadata; see
#'   \code{\link{hazard_layer}}.
#' @param ... Optional metadata arguments passed to \code{hazard_layer()}.
#' @param layer Optional single layer name or positive integer index to read
#'   from the opened raster. If omitted, all layers are retained; use
#'   \code{layer} in \code{add_hazard_intensity()} to choose one for extraction.
#'   For NetCDF with multiple subdatasets, use a GDAL dataset string or select
#'   the intended raster with terra before calling \code{hazard_layer()}.
#' @return A \code{spatialrisk_hazard} object. Reading retains terra's
#'   file-backed behaviour rather than loading the entire raster into memory.
#' @seealso \code{\link{hazard_layer}}, \code{\link{add_hazard_intensity}}
#' @author Martin Haringa
#' @examples
#' r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
#'                  ymin = 53, ymax = 54, crs = "EPSG:4326")
#' terra::values(r) <- c(0, 0.5, 1, 2)
#' file <- tempfile(fileext = ".tif")
#' terra::writeRaster(r, file)
#' flood <- read_hazard(file, "flood", "depth", "m", return_period = 200)
#' print(flood)
#' unlink(file)
#' @export
read_hazard <- function(file, peril, intensity_measure, unit, ..., layer = NULL) {
  if (!is.character(file) || length(file) != 1L || is.na(file) || !nzchar(trimws(file))) {
    stop("`file` must be a single non-empty raster filename or GDAL dataset string.",
         call. = FALSE)
  }
  raster <- terra::rast(file)
  raster <- select_hazard_layer(raster, layer, require_single = FALSE)
  hazard_layer(raster, peril, intensity_measure, unit, ...)
}

#' Add hazard intensity at exposure locations
#'
#' @description Extract one raster layer at point exposures without changing
#'   their geometry, CRS, attributes or order.
#' @param exposure An \code{sf} object with non-empty XY POINT geometries and
#'   a valid CRS, for example the output of \code{prepare_exposure()}.
#' @param hazard A \code{spatialrisk_hazard} object or a \code{terra::SpatRaster}.
#'   Metadata are not required for direct raster input.
#' @param output_col Name of a new output column. Existing columns cannot be
#'   overwritten.
#' @param method \code{"simple"} (default), the containing raster cell's value,
#'   or \code{"bilinear"} for interpolation of suitable continuous data.
#'   Categorical hazard metadata or raster category tables prohibit bilinear
#'   interpolation.
#' @param layer A single layer name or positive integer index. Required when
#'   the raster has multiple layers. Duplicate layer names require an index.
#'
#' @details Only exposure geometries are temporarily transformed when CRS
#'   differ. The hazard raster is not reprojected or resampled. Extraction is
#'   vectorised with \code{terra::extract()} and can use file-backed rasters.
#'   Zero remains a measured zero; missing raster values and locations outside
#'   the raster extent remain \code{NA}, never zero. Interpolation and missing
#'   neighbour handling follow terra. Categorical extraction retains terra's
#'   labels or codes. No damage, loss or event probability is calculated.
#'   For a \code{hazard_layer()}, the new column carries descriptive hazard
#'   metadata used by \code{\link{add_damage_ratio}} to check compatibility.
#'   Some table operations can drop this column attribute; it does not contain
#'   the raster itself. Direct raster input has no supplied hazard metadata.
#' @return A regular \code{sf} object with one added intensity column, preserving
#'   the original exposure row count, order, geometry, CRS and other attributes.
#' @seealso \code{\link{prepare_exposure}}, \code{\link{hazard_layer}},
#'   \code{\link{read_hazard}}
#' @author Martin Haringa
#' @examples
#' r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
#'                  ymin = 53, ymax = 54, crs = "EPSG:4326")
#' terra::values(r) <- c(0, 0.5, 1, 2)
#' portfolio <- data.frame(exposure_id = 1:4,
#'   lon = c(6.25, 6.75, 6.25, 6.75), lat = c(53.75, 53.75, 53.25, 53.25),
#'   sum_insured = rep(100000, 4), currency = "EUR")
#' flood <- hazard_layer(r, "flood", "depth", "m", return_period = 200)
#' result <- portfolio |> prepare_exposure() |>
#'   add_hazard_intensity(flood, output_col = "flood_depth")
#' result$flood_depth
#' sum(result$sum_insured)
#' @export
add_hazard_intensity <- function(exposure, hazard, output_col = "hazard_intensity",
                                  method = "simple", layer = NULL) {
  check_exposure_points(exposure)
  check_output_column(exposure, output_col)
  if (!is.character(method) || length(method) != 1L || is.na(method) ||
      !method %in% c("simple", "bilinear")) {
    stop("`method` must be 'simple' or 'bilinear'.", call. = FALSE)
  }
  wrapped <- inherits(hazard, "spatialrisk_hazard")
  raster <- if (wrapped) hazard$data else hazard
  check_hazard_raster(raster)
  raster <- select_hazard_layer(raster, layer)
  categorical <- (wrapped && identical(hazard$metadata$data_type, "categorical")) ||
    any(terra::is.factor(raster))
  if (method == "bilinear" && categorical) {
    stop("Bilinear interpolation is not supported for categorical hazard data.", call. = FALSE)
  }
  if (!terra::hasValues(raster)) {
    stop("The hazard raster has no values to extract.", call. = FALSE)
  }
  raster_crs <- resolve_input_crs(terra::crs(raster), "hazard CRS")
  points <- sf::st_geometry(exposure)
  if (!isTRUE(sf::st_crs(points) == raster_crs)) points <- sf::st_transform(points, raster_crs)
  coordinates <- if (length(points)) sf::st_coordinates(points) else matrix(numeric(), 0, 2)
  extracted <- terra::extract(raster, coordinates, method = method)
  if (nrow(extracted) != nrow(exposure) || ncol(extracted) != 1L) {
    stop("Raster extraction did not return one intensity per exposure record.", call. = FALSE)
  }
  out <- exposure
  intensity <- extracted[[1L]]
  if (wrapped) attr(intensity, "spatialrisk_hazard_metadata") <- hazard$metadata
  out[[output_col]] <- intensity
  out
}

#' Print hazard layer metadata
#' @param x A \code{spatialrisk_hazard} object.
#' @param ... Unused; included for generic compatibility.
#' @rdname hazard_layer
#' @export
print.spatialrisk_hazard <- function(x, ...) {
  metadata <- x$metadata
  raster <- x$data
  cat("<spatialrisk_hazard>\n")
  for (name in names(metadata)) {
    value <- metadata[[name]]
    if (!is.null(value)) cat("  ", name, ": ", as.character(value), "\n", sep = "")
  }
  cat("  dimensions: ", nrow(raster), " rows x ", ncol(raster), " columns x ",
      terra::nlyr(raster), " layers\n", sep = "")
  cat("  extent (xmin, xmax, ymin, ymax): ",
      paste(as.vector(terra::ext(raster)), collapse = ", "), "\n", sep = "")
  cat("  resolution: ", paste(terra::res(raster), collapse = " x "), "\n", sep = "")
  crs <- sf::st_crs(terra::crs(raster))
  cat("  CRS: ", if (!is.na(crs$epsg)) paste0("EPSG:", crs$epsg, " ") else "",
      crs$Name, "\n", sep = "")
  invisible(x)
}

check_hazard_raster <- function(raster) {
  if (!inherits(raster, "SpatRaster")) {
    stop("Hazard data must be a terra::SpatRaster.", call. = FALSE)
  }
  resolve_input_crs(terra::crs(raster), "hazard CRS")
  if (terra::nlyr(raster) < 1L) stop("The hazard raster must contain a layer.", call. = FALSE)
  invisible(NULL)
}

select_hazard_layer <- function(raster, layer, require_single = TRUE) {
  if (is.null(layer)) {
    if (require_single && terra::nlyr(raster) != 1L) {
      stop("Hazard raster has multiple layers; select one explicitly with `layer`.", call. = FALSE)
    }
    return(raster)
  }
  if (is.character(layer) && length(layer) == 1L && !is.na(layer)) {
    matches <- which(names(raster) == layer)
    if (length(matches) != 1L) {
      stop("`layer` must name exactly one raster layer; use an index for duplicate names.",
           call. = FALSE)
    }
    layer <- matches
  }
  if (!is.numeric(layer) || is.complex(layer) || length(layer) != 1L ||
      !is.finite(layer) || layer != floor(layer) || layer < 1 || layer > terra::nlyr(raster)) {
    stop("`layer` must be a single existing layer name or positive integer index.", call. = FALSE)
  }
  raster[[layer]]
}
