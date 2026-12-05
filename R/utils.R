#' Convert data.frame to simple features (sf) object
#'
#' This function converts a data.frame to a simple features (sf) object.
#'
#' @param df data.frame containing coordinate columns in \code{crs_from}.
#' @param lon First coordinate column (longitude or projected x; default: "lon"),
#'   interpreted in \code{crs_from} (EPSG:4326 by default). Set \code{crs_from} to the
#'   actual source CRS; this function transforms the coordinates internally.
#'   See \code{\link{convert_crs_df}} to transform coordinates in a data frame instead.
#' @param lat Second coordinate column (latitude or projected y; default:
#'   "lat"), interpreted in the same \code{crs_from} as \code{lon}.
#' @param crs_from crs of the original coordinate system (default: 4326).
#' @param crs_to crs of the target coordinate system (default: 3035).
#'
#' @return Returns an sf object with the specified coordinate reference system.
#'
#' @importFrom sf st_as_sf
#' @importFrom sf st_transform
#'
#' @author Martin Haringa
#'
#' @keywords internal
convert_df_to_sf <- function(df, lon = "lon", lat = "lat",
                             crs_from = 4326, crs_to = 3035) {
  if (inherits(df, "sf")) return(sf::st_transform(df, crs_to))
  df_sf <- sf::st_as_sf(df, coords = c(lon, lat), crs = crs_from)
  sf::st_transform(df_sf, crs_to) # A metric CRS
}



#' Transform Coordinates Between Coordinate Reference Systems (CRS)
#'
#' @description Transform coordinate columns in a data.frame from one
#' Coordinate Reference System (CRS) to another using \code{sf}.
#'
#' @param df A data.frame with two finite numeric coordinate columns and unique,
#'   non-empty column names. \code{NULL} is returned unchanged. Objects of class
#'   \code{sf} are not accepted; use \code{sf::st_transform()} for those objects.
#' @param crs_from Source CRS as an EPSG code, a character CRS definition, or an
#'   \code{sf::st_crs()} object. Default is \code{3035}.
#' @param crs_to Target CRS in the same formats as \code{crs_from}.
#'   Default is \code{4326}.
#' @param x_from Name of the input column containing the x coordinate
#'   (or longitude for a geographic CRS).
#'   Default is \code{"x"}.
#' @param y_from Name of the input column containing the y coordinate
#'   (or latitude for a geographic CRS).
#'   Default is \code{"y"}.
#' @param x_to Name of the output x-coordinate column.
#'   Default is \code{"lon"}.
#' @param y_to Name of the output y-coordinate column.
#'   Default is \code{"lat"}.
#' @param lon_from,lat_from,lon_to,lat_to Deprecated aliases for
#'   \code{x_from}, \code{y_from}, \code{x_to} and \code{y_to}, respectively.
#'   Explicit use is softly deprecated. If an alias and its preferred argument
#'   are both supplied, their values must agree; conflicting values cause an
#'   error. Previous positional calls retain their meaning.
#'
#' @details The two input coordinate columns are replaced by the output
#' coordinate columns, which are appended after the other columns. Output names
#' must be distinct and must not conflict with columns other than the two input
#' coordinate columns. This allows in-place transformation using the same input
#' and output names without silently overwriting other data. Coordinates must
#' be finite before and after transformation.
#'
#' @return A data.frame preserving the row order, row names and non-coordinate
#' columns, with transformed coordinates in \code{x_to} and \code{y_to}.
#' An empty data.frame returns an empty data.frame with the output columns.
#' \code{NULL} input returns \code{NULL} for backwards compatibility.
#'
#' @importFrom sf st_coordinates
#' @importFrom sf st_drop_geometry
#'
#' @author Martin Haringa
#'
#' @examples
#' locations <- data.frame(
#'   lon = c(6.55, 6.57),
#'   lat = c(53.23, 53.24),
#'   amount = c(100, 200)
#' )
#' projected <- convert_crs_df(
#'   locations,
#'   crs_from = 4326,
#'   crs_to = 3035,
#'   x_from = "lon",
#'   y_from = "lat",
#'   x_to = "x",
#'   y_to = "y"
#' )
#' projected
#' # Generic x/y arguments can name longitude/latitude output columns.
#' convert_crs_df(
#'   projected, crs_from = 3035, crs_to = 4326,
#'   x_from = "x", y_from = "y", x_to = "lon", y_to = "lat"
#' )
#'
#' @export
convert_crs_df <- function(df, crs_from = 3035, crs_to = 4326,
                           x_from = "x", y_from = "y",
                           x_to = "lon", y_to = "lat",
                           lon_from = lifecycle::deprecated(),
                           lat_from = lifecycle::deprecated(),
                           lon_to = lifecycle::deprecated(),
                           lat_to = lifecycle::deprecated()) {
  if (is.null(df)) return(NULL)
  if (!is.data.frame(df) || inherits(df, "sf")) {
    stop("`df` must be a data.frame without sf geometry; use sf::st_transform() for sf objects.",
         call. = FALSE)
  }
  if (anyNA(names(df)) || any(!nzchar(names(df))) || anyDuplicated(names(df))) {
    stop("`df` must have unique, non-empty column names.", call. = FALSE)
  }
  column_args <- list(x_from = x_from, y_from = y_from,
                      x_to = x_to, y_to = y_to)
  supplied <- c(!missing(x_from), !missing(y_from),
                !missing(x_to), !missing(y_to))
  aliases <- c("lon_from", "lat_from", "lon_to", "lat_to")
  legacy_supplied <- c(!missing(lon_from), !missing(lat_from),
                       !missing(lon_to), !missing(lat_to))
  for (i in which(legacy_supplied)) {
    value <- get(aliases[i], inherits = FALSE)
    if (supplied[i] && !same_argument_value(column_args[[i]], value)) {
      stop("Conflicting coordinate arguments: `", names(column_args)[i],
           "` and its deprecated alias `", aliases[i],
           "` must agree when both are supplied.", call. = FALSE)
    }
    column_args[i] <- list(value)
  }
  for (i in which(legacy_supplied)) {
    lifecycle::deprecate_soft(
      "0.8.4.9000", paste0("convert_crs_df(", aliases[i], ")"),
      paste0("convert_crs_df(", names(column_args)[i], ")")
    )
  }
  x_from <- column_args$x_from
  y_from <- column_args$y_from
  x_to <- column_args$x_to
  y_to <- column_args$y_to
  for (name in names(column_args)) {
    column <- column_args[[name]]
    if (!is.character(column) || length(column) != 1L || is.na(column) ||
        !nzchar(column)) {
      stop("`", name, "` must be a single non-empty column name.", call. = FALSE)
    }
  }
  source_columns <- c(x_from, y_from)
  target_columns <- c(x_to, y_to)
  if (x_from == y_from || x_to == y_to) {
    stop("Input coordinate names must be distinct, as must output coordinate names.",
         call. = FALSE)
  }
  if (!all(source_columns %in% names(df))) {
    stop("`df` must contain coordinate columns '", x_from, "' and '", y_from,
         "'.", call. = FALSE)
  }
  conflicts <- intersect(target_columns, setdiff(names(df), source_columns))
  if (length(conflicts)) {
    stop("Output coordinate columns already exist in `df`: ",
         paste(conflicts, collapse = ", "),
         ". Choose different output names or remove these columns explicitly.",
         call. = FALSE)
  }
  for (name in source_columns) {
    if (!is.numeric(df[[name]]) || is.complex(df[[name]]) ||
        !is.null(dim(df[[name]])) ||
        any(!is.finite(df[[name]]))) {
      stop("Coordinate column '", name, "' must contain finite numeric values.",
           call. = FALSE)
    }
  }
  crs_values <- list(crs_from = crs_from, crs_to = crs_to)
  for (name in names(crs_values)) {
    value <- crs_values[[name]]
    valid_format <- inherits(value, "crs") ||
      (is.character(value) && length(value) == 1L && !is.na(value) && nzchar(value)) ||
      (is.numeric(value) && !is.complex(value) && length(value) == 1L &&
         is.finite(value) && value > 0 && value <= .Machine$integer.max &&
         value == floor(value))
    crs <- if (valid_format) tryCatch(sf::st_crs(value), error = function(e) NULL)
    if (is.null(crs) || is.na(crs)) {
      stop("`", name, "` must specify a valid coordinate reference system.",
           call. = FALSE)
    }
    crs_values[[name]] <- crs
  }
  df <- as.data.frame(df)
  output <- df[, !names(df) %in% source_columns, drop = FALSE]
  if (nrow(df) == 0L) {
    output[[x_to]] <- numeric()
    output[[y_to]] <- numeric()
    return(output)
  }
  df_sf <- convert_df_to_sf(df[, source_columns, drop = FALSE], x_from, y_from,
                             crs_values$crs_from, crs_values$crs_to)
  coord <- sf::st_coordinates(df_sf)
  if (nrow(coord) != nrow(df) || ncol(coord) != 2L || any(!is.finite(coord))) {
    stop("Transformation did not produce finite two-dimensional coordinates for every row.",
         call. = FALSE)
  }
  coord <- as.data.frame(coord)
  names(coord) <- target_columns
  rownames(coord) <- rownames(df)
  cbind(output, coord)
}



#' Create focal ("moving window") weight matrix
#'
#' @description Create a focal ("moving window") weight matrix for use in
#' \code{terra::focal()}.
#'
#' @param r SpatRaster.
#' @param radius radius of the circle (in units of the crs).
#'
#' @details The returned mask includes raster-cell centres whose Euclidean
#'   distance from the focal-cell centre is no greater than `radius` plus the
#'   full raster-cell diagonal. This conservative expansion accounts for the
#'   possible displacement of both a disk centre and a contributing point from
#'   their respective cell centres.
#'
#' @author Martin Haringa
#'
#' @keywords internal
mw_create <- function(r, radius) {
  rs <- terra::res(r)
  # A centre and a contributing point can each lie half a cell diagonal away
  # from their raster-cell centre. The full diagonal therefore has to be added
  # both to the distance cut-off and to the physical window extent.
  cell_diagonal <- sqrt(sum(rs ^ 2))
  upper_bound_radius <- radius + cell_diagonal
  nx <- 1 + 2 * ceiling(upper_bound_radius / rs[1])
  ny <- 1 + 2 * ceiling(upper_bound_radius / rs[2])
  row_offset <- seq_len(ny) - ceiling(ny / 2)
  col_offset <- seq_len(nx) - ceiling(nx / 2)
  included <- outer(
    row_offset * rs[2],
    col_offset * rs[1],
    function(dy, dx) dx ^ 2 + dy ^ 2 <= upper_bound_radius ^ 2
  )
  ifelse(included, 1, NA_real_)
}

#' Identify the focal indices with the highest values
#'
#' @description Generate a data.frame containing the cell indices of the focal
#' cells with the \code{n} highest values. Additionally, include columns for
#' the coordinates \code{(xy)} corresponding to the center of each cell.
#'
#' @param focal focal as output from \code{terra::focal()}.
#' @param n positive integer value greater or equal to 1.
#'
#' @importFrom terra values
#' @importFrom terra xyFromCell
#'
#' @author Martin Haringa
#'
#' @keywords internal
top_n_focals <- function(focal, n) {
  val <- terra::values(focal, mat = FALSE)
  ix <- highest_indices_cpp(val, n) # Faster than base::order()
  xyfromcell <- terra::xyFromCell(focal, ix)
  cbind(data.frame(cell = ix, val = val[ix]), xyfromcell)
}


#' Identify the focal cells exceeding the threshold
#'
#' @description Generate a data.frame containing the cell indices of the focal
#' cells surpassing the specified threshold. Additionally, include columns for
#' the coordinates (xy) corresponding to the center of each cell.
#'
#' @param focal focal as output from \code{terra::focal()}.
#' @param threshold lower (numeric) threshold boundary.
#'
#' @importFrom terra classify
#' @importFrom terra xyFromCell
#'
#' @author Martin Haringa
#'
#' @keywords internal
cells_above_threshold <- function(focal, threshold) {
  x <- terra::classify(focal, cbind(-Inf, threshold, NA), right = FALSE)
  vecp <- as.vector(terra::values(x))
  cellix <- which(!is.na(vecp))
  xyfromcell <- terra::xyFromCell(focal, cellix)
  cbind(data.frame(cell = cellix), xyfromcell)
}


#' Map point coordinates to cell indices
#'
#' @description Map point coordinates to cell indices.
#'
#' @param pts data.frame with coordinate columns in \code{crs_from}.
#' @param focal focal (SpatRaster).
#' @param lon Name of the first coordinate column (longitude or projected x),
#'   interpreted in \code{crs_from}. Coordinates are transformed internally to
#'   \code{crs_to}; see \code{\link{convert_crs_df}} for data-frame CRS conversion.
#' @param lat Name of the second coordinate column (latitude or projected y),
#'   interpreted in the same \code{crs_from} as \code{lon}.
#' @param crs_from crs from
#' @param crs_to crs to
#' @param r buffer around extent (in units of the crs).
#'
#' @importFrom sf st_coordinates
#' @importFrom terra cellFromXY
#' @importFrom terra cells
#' @importFrom terra ext
#'
#' @author Martin Haringa
#'
#' @keywords internal
map_points_to_cells <- function(pts, focal, lon, lat, crs_from, crs_to,
                                r = NULL) {
  pts_sf <- convert_df_to_sf(pts, lon, lat, crs_from, crs_to)
  xy <- sf::st_coordinates(pts_sf)
  gcp <- terra::cellFromXY(focal, xy)
  if (!is.null(r)) {
    ext_box <- terra::ext(focal, gcp)
    gcp <- terra::cells(focal, ext_box + r) # box plus radius
  }
  gcp
}


#' Update current rasterize for the next iteration
#'
#' @description Update current rasterize for the next iteration.
#'
#' @param old_rasterized SpatRaster used in the current iteration.
#' @param extent Extent of the cells corresponding to the coordinates with the
#'     highest concentration for the current iteration.Extent is output from
#'     terra::ext().
#' @param new_spatvector Updated SpatVector for next iteration.
#' @param col Character. Variable name in \code{new_spatvector}.
#'
#' @details Spatial extent refers to the geographic area covered by a spatial
#' dataset. It defines the boundaries in terms of its geographic coordinates
#' (north, east, south, west).
#'
#' @importFrom terra crop
#' @importFrom terra merge
#' @importFrom terra rasterize
#'
#' @author Martin Haringa
#'
#' @keywords internal
update_rasterize <- function(old_rasterized, extent, new_spatvector, col) {
  crop_rasterized <- terra::crop(old_rasterized, extent)
  rasterized_box <- terra::rasterize(new_spatvector, crop_rasterized,
                                     field = col, fun = sum, background = 0,
                                     wopt = list(datatype = "FLT8S"))
  terra::merge(old_rasterized, rasterized_box, first = FALSE,
               wopt = list(datatype = "FLT8S"))
}


#' Update current focal for the next iteration
#'
#' @description Update current focal for the next iteration.
#'
#' @param old_focal Focal obtained from \code{terra::focal()} for the current
#'     iteration.
#' @param new_rasterized Output obtained from \code{update_rasterize()}
#'     for the next iteration.
#' @param extent Extent of the cells corresponding to the coordinates with the
#'     highest concentration for the current iteration. Extent is output from
#'     \code{terra::ext()}.
#' @param mw Moving window obtained from \code{create_mw()}.
#'
#' @details Spatial extent refers to the geographic area covered by a spatial
#' dataset. It defines the boundaries in terms of its geographic coordinates
#' (north, east, south, west).
#'
#' @details An focal is updated by the following steps:
#' \enumerate{
#'  \item The extent of the cells corresponding to
#'  the coordinates with the highest concentration (xmin, xmax, ymin, ymax)
#'  is determined.
#'  \item A buffer of size two times the radius plus the
#'  cell size around this extent. All cells within this new extent will impact
#'  the focal values.
#'  \item Subset (crop) the rasterized data to include only the cells
#'  within this new extent. Perform focal calculations only for these new
#'  cells.
#'  \item As the focal values of the cells near the borders may be
#'  inflated, crop the result again to include only the cells within a radius
#'  of the original extent.
#'  \item Merge this updated focal with the previous focal object.
#' }
#'
#' @importFrom terra crop
#' @importFrom terra focal
#' @importFrom terra merge
#' @importFrom terra xres
#'
#' @author Martin Haringa
#'
#' @keywords internal
update_focal <- function(old_focal, new_rasterized, extent, mw) {
  reach <- (c(ncol(mw), nrow(mw)) - 1) / 2 * terra::res(new_rasterized)
  halo <- rep(reach, each = 2L) * c(-1, 1)
  bounds <- as.vector(extent)
  extent_focal <- terra::ext(bounds + 2 * halo)
  crop_rast <- terra::crop(new_rasterized, extent_focal)
  crop_focal <- hotspot_focal_sum(crop_rast, mw)
  extent_update <- terra::ext(bounds + halo)
  focal_update <- terra::crop(crop_focal, extent_update) # Make bbox smaller
  terra::merge(old_focal, focal_update, first = FALSE,
               wopt = list(datatype = "FLT8S"))
}


#' Determine the concentrations within the highest focal cells for the current
#' iteration
#'
#' @description Determine the concentrations within the highest focal cells for
#' the current iteration.
#'
#' @param candidate_cells data.frame containing cell ids with focal values
#'     selected for refinement in the current iteration.
#' @param dff data.frame with all observations
#' @param value column name in `dff` to find concentrations for.
#' @param size size of cell in meters.
#' @param points number of points per `size`.
#' @param cache data.frame containing previously saved highest concentrations.
#' @param radius radius of circle in meters.
#' @param crs_metric metric CRS used for candidate cell coordinates.
#' @param lon Longitude column name in \code{dff}, in decimal degrees (EPSG:4326).
#'   For observations in another CRS, first use \code{\link{convert_crs_df}} with the
#'   source CRS as \code{crs_from} and \code{crs_to = 4326}.
#' @param lat Latitude column name in \code{dff}, in decimal degrees (EPSG:4326).
#'   See \code{\link{convert_crs_df}} for CRS conversion.
#'
#' @author Martin Haringa
#'
#' @keywords internal
concentration_per_candidate_cell <- function(candidate_cells, dff, value, size,
                                             points, cache, radius,
                                             crs_metric, lon, lat) {
  ix_new <- setdiff(candidate_cells$cell, cache$cell)
  cells_to_refine <- candidate_cells[candidate_cells$cell %in% ix_new, ]
  cells_to_refine <- convert_crs_df(cells_to_refine, crs_metric, 4326)
  colnames(dff)[colnames(dff) == value] <- "value"
  colnames(dff)[colnames(dff) == lon] <- "lon"
  colnames(dff)[colnames(dff) == lat] <- "lat"
  if (!is.null(cells_to_refine) && nrow(cells_to_refine) > 0L) {
    mc <- max_conc_per_cell_cpp(cells_to_refine, dff, points, size, radius)
    colnames(mc)[colnames(mc) == "lon"] <- lon
    colnames(mc)[colnames(mc) == "lat"] <- lat
    mc
  } else {
    NULL
  }
}

conc_per_cell_new <- function(high_foc, dff, value, size, points, db, radius,
                              crs_from, crs_to, lon, lat) {
  concentration_per_candidate_cell(high_foc, dff, value, size, points, db,
                                   radius, crs_from, lon, lat)
}


#' Find the highest concentration for the current iteration
#'
#' @description Find the highest concentration for the current iteration.
#'
#' @param new_candidates highest concentrations from the current iteration.
#' @param candidate_cells data.frame containing cell ids with focal values
#'     selected for refinement in the current iteration.
#' @param cache data.frame containing previously saved highest concentrations.
#'
#' @author Martin Haringa
#'
#' @keywords internal
highest_concentration_candidate <- function(new_candidates, candidate_cells,
                                            cache) {
  ix_old <- setdiff(candidate_cells$cell, new_candidates$cell)
  cached_candidates <- cache[cache$cell %in% ix_old, ]
  hf_conc <- rbind(cached_candidates, new_candidates)
  hf_conc[which.max(hf_conc$concentration), ]
}

highest_conc <- function(hf_conc_new, high_foc, db) {
  highest_concentration_candidate(hf_conc_new, high_foc, db)
}


#' Save highest concentrations per cell for subsequent iterations
#'
#' @description Save highest concentrations per cell for subsequent iterations.
#'
#' @param new_candidates highest concentrations from the current iteration.
#' @param cache data.frame containing previously saved highest concentrations.
#' @param cells cells containing points associated with the current highest
#'     concentration to be removed from \code{cache}.
#'
#' @author Martin Haringa
#'
#' @keywords internal
update_hotspot_cache <- function(new_candidates, cache, cells) {
  rb <- rbind(cache, new_candidates)
  rb[!rb$cell %in% cells, ]
}

update_db <- function(hf_conc_new, db, cells) {
  update_hotspot_cache(hf_conc_new, db, cells)
}




#' @importFrom rlang abort
#'
#' @noRd
check_input <- function(df, value, top_n, radius, cell_size, grid_precision) {

  if (!is.data.frame(df)) {
    rlang::abort("`data` must be a data.frame.", call = NULL)
  }

  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    rlang::abort("`value` must be a single non-missing string.", call = NULL)
  }

  if (!value %in% colnames(df)) {
    msg <- "Can't find concentrations for columns that don't exist."
    error_msg <- paste0("Column `", value, "` doesn't exist.")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (!is.numeric(top_n) || length(top_n) != 1L || is.na(top_n) ||
      !is.finite(top_n) || round(top_n) != top_n || top_n <= 0) {
    msg <- paste0("Can't find the `n_hotspots = ", top_n,
                  "` highest concentrations")
    error_msg <- paste0("`n_hotspots = ", top_n,
                        "` is not a positive integer.")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (!is.numeric(radius) || length(radius) != 1L || is.na(radius) ||
      !is.finite(radius) || radius <= 0) {
    msg <- paste0("Can't find concentrations with `radius = ", radius, "`.")
    error_msg <- paste0("`radius` is not a positive number.")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (!is.numeric(cell_size) || length(cell_size) != 1L || is.na(cell_size) ||
      !is.finite(cell_size) || cell_size <= 0) {
    msg <- paste0("Can't find concentrations with `cell_size = ",
                  cell_size, "`.")
    error_msg <- paste0("`cell_size` is not a positive number.")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (!is.numeric(grid_precision) || length(grid_precision) != 1L ||
      is.na(grid_precision) || !is.finite(grid_precision) ||
      grid_precision <= 0) {
    msg <- paste0("Can't find concentrations with `grid_spacing = ",
                  grid_precision, "`.")
    error_msg <- paste0("`grid_spacing` is not a positive number.")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (cell_size > radius) {
    msg <- paste0("Can't find concentrations with `cell_size` > `radius`.")
    error_msg <- paste0("`cell_size` = ", cell_size,
                        " > `radius` = ", radius, ".")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }

  if (grid_precision > cell_size) {
    msg <- paste0("Can't find concentrations with `grid_spacing` > ",
                  "`cell_size`.")
    error_msg <- paste0("`grid_spacing` = ", grid_precision,
                        " > `cell_size` = ", cell_size, ".")
    rlang::abort(c(msg, "x" = error_msg), call = NULL)
  }
}

resolve_hotspot_deprecated_args <- function(n_hotspots, top_n,
                                            top_n_supplied,
                                            grid_spacing, grid_precision,
                                            grid_precision_supplied,
                                            caller) {
  if (isTRUE(top_n_supplied)) {
    if (!same_argument_value(n_hotspots, 1) &&
        !same_argument_value(n_hotspots, top_n)) {
      rlang::abort(c(
        "Conflicting hotspot-count arguments.",
        "x" = "`n_hotspots` and deprecated `top_n` were supplied with different values.",
        "i" = "Use `n_hotspots` only."
      ), call = NULL)
    }
    lifecycle::deprecate_warn(
      "0.8.1",
      paste0(caller, "(top_n)"),
      paste0(caller, "(n_hotspots)")
    )
    n_hotspots <- top_n
  }

  if (isTRUE(grid_precision_supplied)) {
    if (!same_argument_value(grid_spacing, 1) &&
        !same_argument_value(grid_spacing, grid_precision)) {
      rlang::abort(c(
        "Conflicting grid-spacing arguments.",
        "x" = "`grid_spacing` and deprecated `grid_precision` were supplied with different values.",
        "i" = "Use `grid_spacing` only."
      ), call = NULL)
    }
    lifecycle::deprecate_warn(
      "0.8.1",
      paste0(caller, "(grid_precision)"),
      paste0(caller, "(grid_spacing)")
    )
    grid_spacing <- grid_precision
  }

  list(n_hotspots = n_hotspots, grid_spacing = grid_spacing)
}

same_argument_value <- function(x, y) {
  isTRUE(all.equal(x, y, check.attributes = FALSE))
}


#' @keywords internal
check_coordinate_vectors <- function(lat_from, lon_from, lat_to, lon_to) {
  coords <- list(
    lat_from = lat_from,
    lon_from = lon_from,
    lat_to = lat_to,
    lon_to = lon_to
  )

  if (!all(vapply(coords, is.numeric, logical(1)))) {
    stop(
      "`lat_from`, `lon_from`, `lat_to`, and `lon_to` must be numeric.",
      call. = FALSE
    )
  }

  n <- length(lat_from)

  if (!all(lengths(coords) == n)) {
    stop(
      "`lat_from`, `lon_from`, `lat_to`, and `lon_to` must have the same length.",
      call. = FALSE
    )
  }

  invisible(NULL)
}


#' @keywords internal
check_earth_radius <- function(r) {
  if (!is.numeric(r) || length(r) != 1L || is.na(r) || r <= 0) {
    stop(
      "`r` must be a single positive numeric value.",
      call. = FALSE
    )
  }

  invisible(NULL)
}
