disk_radius_classes <- function(radius, scale) {
  if (!length(radius)) return(integer())
  bins <- floor(log2(pmax(1, radius / scale)))
  match(bins, sort(unique(bins)))
}

disk_focal_screen <- function(x, y, radius, value, group, size, index,
                             rectangle = TRUE, trial_cells = NULL,
                             measure = FALSE) {
  margin <- 128 * .Machine$double.eps * max(1, abs(x), abs(y), radius, size)
  bounds <- c(floor((min(x - radius) - margin) / size),
              ceiling((max(x + radius) + margin) / size),
              floor((min(y - radius) - margin) / size),
              ceiling((max(y + radius) + margin) / size))
  n <- c(bounds[2] - bounds[1], bounds[4] - bounds[3])
  kernel <- 1 + 2 * ceiling((max(radius) + margin) / size + sqrt(2))
  extra <- ceiling(pmax(0, ceiling(kernel / 2) - n) / 2)
  bounds <- bounds + c(-extra[1], extra[1], -extra[2], extra[2])
  n <- n + 2 * extra
  # A very large object or extent can make a raster wasteful. In that case
  # retain the complete geometric search rather than approximate it.
  if (any(!is.finite(n)) || any(n < 1) || prod(n) > 2e6 ||
      kernel > 255 || prod(n) * kernel^2 > 3e8) return(NULL)
  r <- terra::rast(ncols = n[1], nrows = n[2], xmin = bounds[1] * size,
                   xmax = bounds[2] * size, ymin = bounds[3] * size,
                   ymax = bounds[4] * size, crs = "")
  cell <- terra::cellFromXY(r, cbind(x, y))
  focal <- numeric(terra::ncell(r))
  timings <- c(kernel = 0, focal = 0)
  windows <- list()
  groups <- split(seq_along(x), group)
  cache <- if (rectangle && length(groups) > 1L) new.env(parent = emptyenv())
  for (rows in groups) {
    sums <- rowsum(matrix(value[rows]), cell[rows], reorder = FALSE)
    weights <- numeric(length(focal))
    weights[as.integer(rownames(sums))] <- sums[, 1L]
    terra::values(r) <- weights
    if (measure) start <- proc.time()[["elapsed"]]
    reach <- max(radius[rows]) + margin
    win <- if (rectangle) {
      rectangle_focal_window(r, reach, slack = margin, cache = cache)
    } else {
      mw_create(r, reach)
    }
    if (measure) {
      timings["kernel"] <- timings["kernel"] + proc.time()[["elapsed"]] - start
      windows[[length(windows) + 1L]] <- c(nrow(win), ncol(win), sum(!is.na(win)))
      start <- proc.time()[["elapsed"]]
    }
    smoothed <- terra::focal(r, win, fun = "sum", fillvalue = 0,
                             wopt = list(datatype = "FLT8S"))
    focal <- focal + as.vector(terra::values(smoothed))
    if (measure) timings["focal"] <- timings["focal"] + proc.time()[["elapsed"]] - start
  }
  # Account for the different summation orders in a feasible point score,
  # the base-cell sums, and the focal sums. All weights are non-negative.
  gamma <- 128 * .Machine$double.eps * (length(value) + length(focal) + 1)
  focal <- focal + gamma * sum(value)
  if (anyNA(focal)) return(NULL)
  promising <- if (is.null(trial_cells)) head(order(focal, decreasing = TRUE), 5L)
               else trial_cells
  xy <- terra::xyFromCell(r, promising)
  incumbent <- disk_best_of(index, xy[, 1], xy[, 2])
  out <- list(raster = r, upper = focal, lower = incumbent$value,
              keep = focal >= incumbent$value, incumbent = incumbent,
              size = size, classes = length(unique(group)))
  if (measure) {
    out$windows <- do.call(rbind, windows)
    out$timings <- timings
    out$trial_cells <- promising
  }
  out
}

disk_lattice <- function(index, x, y, radius, spacing) {
  bx <- c(ceiling(min(x - radius) / spacing), floor(max(x + radius) / spacing))
  by <- c(ceiling(min(y - radius) / spacing), floor(max(y + radius) / spacing))
  n <- c(diff(bx) + 1, diff(by) + 1)
  if (any(!is.finite(n)) || prod(pmax(0, n)) > 5e6)
    stop("Disk grid exceeds five million centres; use a larger `grid_spacing`.",
         call. = FALSE)
  if (any(n < 1)) stop("No lattice centre falls in the disk search box; use a smaller `grid_spacing`.",
                       call. = FALSE)
  coordinates <- expand.grid(x = seq.int(bx[1], bx[2]) * spacing,
                             y = seq.int(by[1], by[2]) * spacing,
                             KEEP.OUT.ATTRS = FALSE)
  disk_best_of(index, coordinates$x, coordinates$y)
}

disk_best_of <- function(index, x, y) {
  v <- disk_scores_cpp(index, x, y)
  i <- which.max(v)
  list(x = x[i], y = y[i], value = v[i])
}

# Internal variants compare identical geometry and scoring, with or without
# one or both bounds. No public controls are needed for the ablation.
disk_search <- function(x, y, radius, value, size, method = "continuous",
                        spacing = 1, limit = length(x),
                        screening = c("both", "none", "maximum", "classes"),
                        reuse_fixed = FALSE, rectangle = TRUE,
                        trial_cells = NULL, measure = FALSE) {
  screening <- match.arg(screening)
  start <- proc.time()[["elapsed"]]
  group <- disk_radius_classes(radius, size)
  index <- disk_index_cpp(x, y, radius, value, group)
  elapsed <- function() proc.time()[["elapsed"]]
  indexed <- elapsed() - start
  time <- elapsed()
  screen <- if (method == "continuous" && screening != "none") {
    disk_focal_screen(x, y, radius, value,
                      if (screening == "maximum") rep(1L, length(group)) else group,
                      size, index, rectangle, trial_cells, measure)
  }
  first <- second <- cells <- NA_integer_
  max_local <- 0L
  raster_geometry <- numeric()
  keep <- logical()
  anchors <- seq_along(x)
  if (!is.null(screen)) {
    first <- sum(screen$keep)
    if (measure) first_keep <- which(screen$keep)
    if (screening == "both" && first > 0) {
      xy <- terra::xyFromCell(screen$raster, which(screen$keep))
      b <- disk_cell_bounds_cpp(index, xy[, 1], xy[, 2], size / 2, FALSE)
      screen$keep[screen$keep] <- b$bounds >= screen$lower
      second <- sum(screen$keep)
    }
    if (any(screen$keep)) {
      keep <- screen$keep
      g <- hotspot_raster_geometry(screen$raster)
      raster_geometry <- c(g$xmin, g$ymax, size, g$ncol, g$nrow)
      cells <- length(keep)
    } else {
      screen <- NULL
    }
  }
  screened <- elapsed() - time
  time <- elapsed()
  if (length(keep)) {
    xy <- terra::xyFromCell(screen$raster, which(keep))
    available <- disk_cell_bounds_cpp(index, xy[, 1], xy[, 2], size / 2, TRUE)
    anchors <- available$anchors
    max_local <- available$max_local
  }
  fit <- if (method == "observed") {
    disk_best_of(index, x, y)
  } else if (method == "grid" || max_local > limit) {
    was_continuous <- method == "continuous"
    method <- "grid"
    grid <- disk_lattice(index, x, y, radius, spacing)
    if (was_continuous && screen$incumbent$value > grid$value)
      screen$incumbent else grid
  } else if (sum(value) == 0) {
    list(x = x[1L], y = y[1L], value = 0, angular_events = 0)
  } else {
    candidate <- NULL
    if (reuse_fixed && length(anchors) && all(radius == radius[1])) {
      r <- radius[1]
      # The constant-radius routine has a different floating-point distance
      # guard. Reuse it only when its scoring disk encloses ours, and check
      # the returned centre with the common disk scorer.
      legacy_slack <- 1e-9 * r^2 / (sqrt(r^2 + 1e-9 * r^2) + r)
      slack <- 32 * .Machine$double.eps * max(1, abs(x), abs(y), radius,
                                              diff(range(x)), diff(range(y)))
      if (legacy_slack >= slack) {
        geo <- if (length(keep)) hotspot_raster_geometry(screen$raster) else NULL
        fixed <- pair_intersection_best_groups_cpp(
          list(anchors), x, y, value, seq_along(x), r, r, which(keep),
          hotspot_raster_geometry_vector(list(raster_geometry = geo)),
          length(keep) > 0L, FALSE, TRUE)
        if (is.finite(fixed$concentration[1]) &&
            isTRUE(all.equal(disk_scores_cpp(index, fixed$x[1], fixed$y[1]),
                             fixed$concentration[1], tolerance = 64 * .Machine$double.eps))) {
          candidate <- list(x = fixed$x[1], y = fixed$y[1],
                            value = fixed$concentration[1], fixed_sweep = TRUE)
        }
      }
    }
    if (is.null(candidate))
      answer <- disk_sweep_cpp(index, anchors, keep, raster_geometry)
    else answer <- candidate
    if (!is.finite(answer$value)) {
      answer <- disk_sweep_cpp(index, seq_along(x), logical(), numeric())
      screen <- NULL
      anchors <- seq_along(x)
    }
    answer
  }
  fit$members <- disk_members_cpp(index, fit$x, fit$y)
  fit$value <- sum(value[fit$members])
  fit$method <- switch(method, continuous = "pair_intersections",
                       observed = "observed", grid = "grid")
  fit$diagnostics <- list(
    index_seconds = indexed, screening_seconds = screened,
    geometry_seconds = elapsed() - time, initial_cells = cells,
    focal_survivors = first, tightened_survivors = second,
    anchors = length(anchors), max_local = max_local,
    classes = if (is.null(screen)) 0 else screen$classes,
    angular_events = fit$angular_events, confirming_queries = fit$confirming_queries)
  if (measure && !is.null(screen)) {
    fit$focal_diagnostics <- list(first = first_keep, final = which(screen$keep),
                                  upper = screen$upper, initial = screen$lower,
                                  trial_cells = screen$trial_cells,
                                  windows = screen$windows, timings = screen$timings)
  }
  fit
}

concentration_disk_hotspot <- function(info, value, object_radius, n_hotspots,
                                       radius, cell_size, grid_spacing, limit,
                                       working_crs, progress, method) {
  data <- info$data
  check_hotspot_columns(data, value, info$lon, info$lat)
  check_hotspot_radius(radius)
  check_hotspot_cell_size(cell_size)
  check_hotspot_progress(progress)
  if (!is.numeric(n_hotspots) || length(n_hotspots) != 1L ||
      !is.finite(n_hotspots) || n_hotspots < 1 || n_hotspots != floor(n_hotspots) ||
      n_hotspots > nrow(data))
    stop("`n_hotspots` must be a positive integer no larger than the portfolio.", call. = FALSE)
  if (!is.numeric(limit) || length(limit) != 1L || !is.finite(limit) ||
      limit < 1 || limit != floor(limit))
    stop("`max_refinement_points` must be a positive integer.", call. = FALSE)
  if (!is.numeric(grid_spacing) || length(grid_spacing) != 1L ||
      !is.finite(grid_spacing) || grid_spacing <= 0)
    stop("`grid_spacing` must be positive.", call. = FALSE)
  if (any(!is.finite(radius + object_radius)) || any(!is.finite(data[[value]])) ||
      any(data[[value]] < 0) || !is.finite(sum(data[[value]])))
    stop("Disk optimisation requires finite, non-negative weights with a finite total and finite inclusion radii.",
         call. = FALSE)
  factor <- metres_in_planar_crs(working_crs)
  xy <- distance_coordinates(info, list(crs = working_crs, geographic = FALSE,
                                        metres_per_unit = factor))
  live <- seq_len(nrow(data))
  contributors <- centres <- diagnostic <- vector("list", n_hotspots)
  refinement <- character(n_hotspots)
  output_radius <- "object_radius"
  if (!output_radius %in% names(data)) data[[output_radius]] <- object_radius
  else if (!is.numeric(data[[output_radius]]) ||
           !identical(as.numeric(data[[output_radius]]), object_radius)) {
    output_radius <- "object_radius_m"
    while (output_radius %in% names(data)) output_radius <- paste0(".", output_radius)
    data[[output_radius]] <- object_radius
  }
  for (i in seq_len(n_hotspots)) {
    if (!length(live)) stop("No active objects remain for another hotspot.", call. = FALSE)
    fit <- disk_search(xy$x[live], xy$y[live], radius + object_radius[live],
                       data[[value]][live], cell_size, method,
                       grid_spacing, limit, reuse_fixed = TRUE)
    diagnostic[[i]] <- fit$diagnostics
    refinement[i] <- fit$method
    if (method == "continuous" && fit$method == "grid")
      hotspot_progress(progress, "Using grid refinement for disk hotspot ", i, ".")
    rows <- live[fit$members]
    if (!length(rows) && i < n_hotspots)
      stop("The selected lattice centre covers no objects; use a finer grid.", call. = FALSE)
    centre <- data.frame(fit$x / factor, fit$y / factor)
    names(centre) <- c(info$lon, info$lat)
    if (!isTRUE(info$crs == working_crs)) {
      centre <- transform_input_coordinates(centre, info$lon, info$lat,
                                             working_crs, info$crs)
    }
    centre$concentration <- fit$value
    centre$id <- i
    points <- data[rows, , drop = FALSE]
    points$ix <- rows
    points$id <- rep(i, length(rows))
    points$distance_m <- sqrt((xy$x[rows] - fit$x)^2 + (xy$y[rows] - fit$y)^2)
    points[[hotspot_sum_column(value)]] <- rep(fit$value, length(rows))
    centres[[i]] <- centre
    contributors[[i]] <- points
    live <- live[!live %in% rows]
  }
  out <- new_hotspot_object(do.call(rbind, centres), do.call(rbind, contributors),
    radius, NULL, NULL, NA_real_, value, info$lon, info$lat, working_crs)
  attr(out, "method") <- method
  attr(out, "refinement_methods") <- refinement
  attr(out, "object_radius_column") <- output_radius
  attr(out, "disk_diagnostics") <- diagnostic
  hotspot_result_in_input_crs(out, list(
    params = list(lon = info$lon, lat = info$lat, crs = info$crs),
    spatial_input = info$spatial))
}
