rectangle_focal_window <- function(raster, radius, slack = 0, cache = NULL) {
  res <- terra::res(raster)
  # Cell assignment and centre coordinates are rounded at the scale of the
  # projected coordinates, whereas the offset calculation uses small numbers.
  coordinate_guard <- 64 * .Machine$double.eps *
    max(1, abs(as.vector(terra::ext(raster))), radius, res)
  reach <- radius + slack + coordinate_guard
  # Offsets beyond the raster dimensions cannot connect two raster cells.
  half <- pmin(floor(reach / res) + 1, c(ncol(raster), nrow(raster)) - 1)
  gx <- res[1L] * pmax(abs(seq.int(-half[1L], half[1L])) - 1, 0)
  gy <- res[2L] * pmax(abs(seq.int(-half[2L], half[2L])) - 1, 0)
  included <- outer(gy^2, gx^2, "+") <= reach^2
  if (is.null(cache)) return(ifelse(included, 1, NA_real_))
  # For a centred mask with contiguous rows, these widths specify its support.
  key <- paste(c(ncol(included), rowSums(included)), collapse = ":")
  previous <- get0(key, envir = cache, inherits = FALSE)
  if (!is.null(previous)) return(previous)
  window <- ifelse(included, 1, NA_real_)
  cache[[key]] <- window
  window
}

hotspot_point_bound_slack <- function(radius) {
  # Match both the squared-distance allowance and the per-axis allowance
  # used by point_cell_upper_bounds_cpp().
  tol2 <- 1e-9 * radius^2
  tol2 / (sqrt(radius^2 + tol2) + radius) + sqrt(2) * 1e-9 * max(1, radius)
}

hotspot_focal_roundoff <- function(weights, window) {
  # The raster and the exact scorer sum the same weights in different orders.
  8 * .Machine$double.eps * (length(weights) + length(window) + 1) * sum(weights)
}

hotspot_focal_sum <- function(rasterized, window) {
  if (length(window) == 1L) return(rasterized)
  terra::focal(rasterized, w = window, fun = "sum", na.rm = TRUE,
               wopt = list(datatype = "FLT8S"))
}

hotspot_use_rectangle <- function(weights) {
  all(is.finite(weights) & weights >= 0) && is.finite(sum(weights))
}

hotspot_focal_candidates <- function(state, threshold) {
  roundoff <- state$focal_roundoff
  if (!is.null(roundoff)) threshold <- threshold - roundoff
  cells_above_threshold_with_values(state$focal, threshold)
}

hotspot_point_window <- function(raster, radius, rectangle) {
  if (rectangle) {
    rectangle_focal_window(raster, radius, hotspot_point_bound_slack(radius))
  } else {
    mw_create(raster, radius)
  }
}
