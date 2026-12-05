hotspot_search_controls <- function(gap, seconds) {
  valid <- function(x) is.numeric(x) && !is.complex(x) &&
    length(x) == 1L && !is.na(x)
  if (!valid(gap) || gap < 0 || gap > 1)
    stop("max_relative_gap must be a number from 0 to 1.", call. = FALSE)
  if (!valid(seconds) || seconds < 0)
    stop("time_limit must be a non-negative number of seconds or Inf.", call. = FALSE)
  list(gap = gap, seconds = seconds)
}

hotspot_verified_edges <- function(domain, size) {
  spans <- c(diff(domain$x), diff(domain$y))
  n <- pmax(1, ceiling(spans / size))
  if (any(!is.finite(n)) || prod(n) > 2e6 || any(spans <= 0)) return(NULL)
  partition <- function(ext, count) {
    edges <- seq(ext[1L], ext[2L], length.out = count + 1L)
    edges[c(1L, length(edges))] <- ext
    unique(edges)
  }
  list(x = partition(domain$x, n[1L]), y = partition(domain$y, n[2L]))
}

hotspot_verified_bound_update <- function(new, lower, previous) {
  if (!is.finite(new)) return(previous)
  if (new < lower) {
    warning("A regional upper bound was below the verified score; retaining the prior upper bound.",
            call. = FALSE)
    return(previous)
  }
  min(new, previous)
}

hotspot_verified_cell_trials <- function(edges, cells, positions) {
  n <- length(edges$x) - 1L
  j <- (cells - 1L) %/% n + 1L
  i <- (cells - 1L) %% n + 1L
  g <- expand.grid(u = positions, v = positions)
  data.frame(x = unlist(Map(function(a, b) a + (b-a)*g$u,
                            edges$x[i], edges$x[i+1L]), use.names = FALSE),
             y = unlist(Map(function(a, b) a + (b-a)*g$v,
                            edges$y[j], edges$y[j+1L]), use.names = FALSE))
}

controlled_hotspot <- function(info, working, value, radius, sizes, cell_size,
                               spacing, limit, method, controls, start, legacy) {
  check_hotspot_columns(info$data, value, info$lon, info$lat)
  check_hotspot_radius(radius)
  check_hotspot_cell_size(cell_size)
  if (!is.numeric(spacing) || length(spacing) != 1L ||
      !is.finite(spacing) || spacing <= 0)
    stop("grid_spacing must be a positive number.", call. = FALSE)
  if (!is.numeric(limit) || length(limit) != 1L ||
      !is.finite(limit) || limit < 1 || limit != floor(limit))
    stop("max_refinement_points must be a positive integer.", call. = FALSE)
  data <- as.data.frame(info$data)
  n <- nrow(data)
  if (!n) stop("The portfolio must have at least one record.", call. = FALSE)
  w <- data[[value]]
  if (any(!is.finite(w) | w < 0))
    stop("Controlled searches require finite non-negative weights.", call. = FALSE)
  disks <- !is.null(sizes) && any(sizes > 0)
  if (is.null(sizes)) sizes <- rep(0, n)
  factor <- metres_in_planar_crs(working)
  metric <- function(d) distance_coordinates(
    list(data = d, lon = info$lon, lat = info$lat, crs = info$crs),
    list(crs = sf::st_crs(working), geographic = FALSE, metres_per_unit = factor))
  xy <- metric(data)
  if (any(!is.finite(xy$x) | !is.finite(xy$y)))
    stop("Controlled searches require finite projected coordinates.", call. = FALSE)
  domain <- hotspot_verified_domain_cpp(xy$x, xy$y, sizes, w, radius)
  if (any(!is.finite(domain$rhi)))
    stop("Effective inclusion radii must be finite.", call. = FALSE)
  budget <- function() controls$seconds - (proc.time()[["elapsed"]] - start)
  upper <- domain$total
  incumbent <- NULL
  record <- function(candidates, in_metric = TRUE) {
    if (!nrow(candidates)) return(invisible(NULL))
    if (in_metric) {
      candidates <- candidates / factor
      names(candidates) <- c(info$lon, info$lat)
      if (!isTRUE(sf::st_crs(working) == info$crs))
        candidates <- transform_input_coordinates(candidates, info$lon, info$lat,
                                                   working, info$crs)
    }
    at <- metric(candidates)
    good <- is.finite(at$x) & is.finite(at$y)
    if (!any(good)) return(invisible(NULL))
    candidates <- candidates[good, , drop = FALSE]
    at <- at[good, , drop = FALSE]
    trial <- hotspot_verified_trials_cpp(at$x, at$y, xy$x, xy$y, domain$rlo, w)
    if (is.null(incumbent) || trial$lower > incumbent$value)
      incumbent <<- list(value = trial$lower, rows = trial$rows,
        centre = candidates[trial$index, , drop = FALSE],
        x = at$x[trial$index], y = at$y[trial$index])
    invisible(NULL)
  }
  trace <- isTRUE(getOption("spatialrisk.verified.trace"))
  history <- list()
  checkpoint <- function(stage) {
    g <- hotspot_verified_gap_cpp(incumbent$value, upper)
    if (trace) history[[length(history) + 1L]] <<- data.frame(
      stage, elapsed = proc.time()[["elapsed"]] - start,
      lower = incumbent$value, upper = upper, gap = g)
    if (!is.na(g) && g <= controls$gap) return(if (g == 0) "exact" else "accuracy")
    if (budget() <= 0) return("time")
    NULL
  }

  record(data[which.max(w), c(info$lon, info$lat), drop = FALSE], FALSE)
  if (is.null(incumbent))
    stop("Unable to verify an initial candidate centre.", call. = FALSE)
  reason <- checkpoint("seed")
  edges <- bounds <- NULL
  if (is.null(reason)) {
    edges <- hotspot_verified_edges(domain, cell_size)
    if (!is.null(edges)) {
      group <- disk_radius_classes(domain$rhi, cell_size)
      bounds <- hotspot_verified_focal_cpp(edges$x, edges$y, xy$x, xy$y,
                                 domain$rhi, w, group, budget())
      if (length(bounds))
        upper <- hotspot_verified_bound_update(max(bounds), incumbent$value, upper)
    }
    reason <- checkpoint("focal")
  }
  if (is.null(reason) && length(bounds)) {
    top <- function(k) head(order(bounds, decreasing = TRUE), k)
    record(hotspot_verified_cell_trials(edges, top(5L), c(0, .5, 1)))
    reason <- checkpoint("focal_trials")
    if (is.null(reason)) {
      # Only a complete cell recomputation replaces its focal value.
      # A cap bounds the cost of the deliberately simple direct verifier.
      chosen <- top(min(160L, max(8L, floor(8e6 / n))))
      for (start_cell in seq.int(1L, length(chosen), by = 8L)) {
        rows <- chosen[start_cell:min(start_cell + 7L, length(chosen))]
        v <- hotspot_verified_cells_cpp(rows, edges$x, edges$y, xy$x, xy$y,
                                        domain$rhi, w, budget())
        keep <- is.finite(v)
        proposal <- bounds
        proposal[rows[keep]] <- pmin(proposal[rows[keep]], v[keep])
        candidate <- max(proposal)
        upper <- hotspot_verified_bound_update(candidate, incumbent$value, upper)
        if (candidate >= incumbent$value) bounds <- proposal
        reason <- checkpoint("point_to_cell")
        if (!is.null(reason)) break
      }
    }
    if (is.null(reason)) {
      cells <- top(min(20L, max(3L, floor(1600000 / n))))
      positions <- seq(0, 1, length.out = max(3L, min(7L, floor(cell_size / spacing) + 1L)))
      for (cell in cells) {
        record(hotspot_verified_cell_trials(edges, cell, positions))
        reason <- checkpoint("grid")
        if (!is.null(reason)) break
      }
    }
  }
  if (is.null(reason) && (is.infinite(controls$seconds) ||
      (method == "continuous" && length(bounds) && n <= min(128L, limit)))) {
    # The existing optimizer proposes another centre. Completion alone
    # does not justify replacing the verified upper bound by its score.
    proposal <- tryCatch(legacy(), error = function(e) {
      warning("Additional refinement did not complete: ", conditionMessage(e),
              call. = FALSE)
      NULL
    })
    if (!is.null(proposal)) {
      centre <- if (inherits(proposal$hotspots, "sf")) {
        z <- sf::st_coordinates(proposal$hotspots)
        stats::setNames(as.data.frame(z[, 1:2, drop = FALSE]), c(info$lon, info$lat))
      } else proposal$hotspots[c(info$lon, info$lat)]
      record(centre, FALSE)
      # A rounded boundary centre can have an interior witness nearby.
      # Treat these offsets only as proposals; no tolerance enters scoring.
      if (budget() > 0) {
        z <- metric(centre)
        step <- 8 * .Machine$double.eps * max(1, abs(z$x), abs(z$y), radius)
        angle <- 2 * pi * seq_len(16L) / 16
        record(data.frame(x = z$x + step * cos(angle), y = z$y + step * sin(angle)))
      }
    }
    reason <- checkpoint("legacy")
  }
  if (is.null(reason)) reason <- "search_limit"
  centre <- incumbent$centre
  centre$id <- 1L
  centre$concentration <- incumbent$value
  name <- NULL
  if (disks) {
    name <- "object_radius"
    if (name %in% names(data) && !identical(as.numeric(data[[name]]), sizes)) {
      name <- "object_radius_m"
      while (name %in% names(data)) name <- paste0(".", name)
    }
    data[[name]] <- sizes
  }
  rows <- incumbent$rows
  points <- data[rows, , drop = FALSE]
  points$ix <- rows
  points$id <- rep(1L, length(rows))
  points$distance_m <- sqrt((xy$x[rows] - incumbent$x)^2 + (xy$y[rows] - incumbent$y)^2)
  points[[hotspot_sum_column(value)]] <- rep(incumbent$value, length(rows))
  out <- new_hotspot_object(centre, points, radius, NULL, NULL, NA_real_,
                            value, info$lon, info$lat, working)
  attr(out, "method") <- method
  attr(out, "refinement_methods") <- "verified"
  attr(out, "object_radius_column") <- name
  attr(out, "optimization") <- list(
    upper_bound = if (is.finite(upper)) upper else NA_real_,
    relative_gap = hotspot_verified_gap_cpp(incumbent$value, upper),
    termination = reason)
  if (trace) attr(out, "profile") <- do.call(rbind, history)
  hotspot_result_in_input_crs(out, list(
    params = list(lon = info$lon, lat = info$lat, crs = info$crs),
    spatial_input = info$spatial))
}
