#' Find fixed-radius concentration hotspots
#'
#' @description Finds fixed-radius concentration hotspots in weighted
#' point-level data. This is a computational building block for weighted
#' circle-placement problems: given point locations and a fixed radius, find a
#' centre whose surrounding circle contains a large aggregated value. In
#' insurance applications, the weights may represent insured values or another
#' exposure measure.
#' This function is a wrapper around the decomposed workflow
#' \code{\link{prepare_spatialrisk}}, \code{\link{select_candidates}}, and
#' \code{\link{optimize_hotspot}}.
#'
#' @param data A data.frame containing point-level exposures. Must include columns
#'   for two coordinates in \code{crs} and the value of interest. The
#'   coordinates are projected internally to \code{crs_metric}.
#'   Alternatively, supply an \code{sf} object with non-empty XY POINT geometry;
#'   its coordinates and CRS are read from the geometry.
#' @param value A string giving the name of the numeric column in \code{data} to
#'   aggregate within each radius.
#' @param radius Numeric. Radius of the circle in meters. This is typically the
#'   application-specific radius of interest. Default is \code{200}.
#' @param n_hotspots Positive integer greater or equal to 1. Number of
#'   sequential non-overlapping hotspots to return. Default is \code{1}.
#' @param method Hotspot search strategy. \code{"continuous"} is the default
#'   and searches for a centre that may lie between observed points.
#'   \code{"observed"} searches only observed point locations as candidate
#'   centres. \code{"grid"} uses projected grid refinement.
#' @param cell_size Numeric. Size of the initial screening cells in meters.
#'   This is used by \code{method = "continuous"} and \code{method = "grid"}.
#'   Smaller values give a finer initial search but increase computation time.
#'   \code{method = "observed"} searches observed point locations and does not
#'   use this value as a search-grid resolution. Default is \code{100}.
#' @param grid_spacing Numeric. Spacing between candidate grid centres in the
#'   units of \code{crs_metric}; for the default metric CRS these units are
#'   meters. This is used by \code{method = "grid"} and by
#'   \code{method = "continuous"} only when the local subset is larger than
#'   \code{max_refinement_points} and the method falls back to grid refinement.
#'   It is not used by \code{method = "observed"}. Smaller values evaluate more
#'   candidate centres and increase computation time. Default is \code{1}.
#' @param max_refinement_points Positive integer. Maximum number of local points
#'   used for pair-intersection refinement. If the local subset contains more
#'   points, \code{method = "continuous"} automatically falls back to the grid
#'   refinement used by \code{method = "grid"}. Default is \code{1500}.
#' @param top_n Deprecated. Use \code{n_hotspots} instead.
#' @param grid_precision Deprecated. Use \code{grid_spacing} instead.
#' @param lon,lat Deprecated aliases for \code{x} and \code{y}. Supplying
#'   conflicting names for the same coordinate is an error.
#' @param x A string giving the first coordinate column in \code{data}
#'   (longitude or projected x), interpreted in \code{crs}. Default is
#'   \code{"lon"}.
#'   Ignored for \code{sf} input.
#' @param y A string giving the second coordinate column in \code{data}
#'   (latitude or projected y), interpreted in \code{crs}. Default is
#'   \code{"lat"}.
#'   Ignored for \code{sf} input.
#' @param crs Input CRS as an EPSG code, character CRS definition, or
#'   \code{sf::st_crs()} object. Default is \code{4326} (longitude/latitude in
#'   decimal degrees) for plain data frames. \code{sf} input uses its stored CRS
#'   automatically; an explicit conflicting CRS is an error. This describes
#'   the input, not the metric calculation CRS.
#' @param crs_metric Projected calculation CRS with meter units,
#'   used for distances, buffers, raster cells, and pair-intersection
#'   calculations. If omitted, projected meter-based input uses its own CRS;
#'   geographic input retains \code{3035} (ETRS89 / LAEA Europe), which is a
#'   suitable default for Europe-wide applications. For other regions, choose a
#'   metric CRS appropriate to the study area, for example a local UTM zone,
#'   \code{5070} for the conterminous United States, or \code{3577} for
#'   Australia. For Asian portfolios there is no single universal choice; use a
#'   national projected CRS or the relevant UTM zone. Default is \code{3035}.
#' @param progress Logical. Whether to print progress messages for the main
#'   hotspot search steps. This is useful for larger portfolios and for
#'   \code{n_hotspots > 1}. Default is \code{TRUE}.
#' @param object_radius Disk radii in metres: one non-negative number, a vector
#'   in input row order, or the name of a numeric input column. \code{NULL}
#'   (default) or all zero preserves the original point search.
#' @param max_relative_gap Optional maximum proportional underestimation of
#'   the continuous optimum, from 0 to 1. For example, 0.01 allows stopping
#'   when the verified gap is at most 1 percent. The default does not request
#'   early stopping.
#' @param time_limit Optional best-effort wall-clock budget in seconds (default
#'   \code{Inf}). A finite budget includes preparation. Even a zero budget
#'   completes a first feasible evaluation. Projection and indivisible search
#'   steps can overrun the budget.
#'
#' @return An object of class \code{hotspot}. The main components are
#'   \code{hotspots}, containing the selected centre coordinates and summed
#'   values, and \code{contributing_points}, containing the contributing
#'   records. The summed value column is named from \code{value};
#'   for example, \code{value = "amount"} creates an \code{amount_sum} column.
#'   In \code{contributing_points}, \code{data_row} gives the row number of the
#'   contributing point in the original input data.
#'   Centre coordinates are returned in the input \code{crs}, using the input
#'   coordinate column names. Contributing-record coordinates are preserved
#'   exactly. For non-EPSG:4326 input, the CRS is stored in the \code{crs}
#'   attribute for plotting; its absence in existing objects means EPSG:4326.
#'   \code{sf} input returns \code{sf} centre and contributing-point tables in
#'   the original CRS, preserving contributing geometries and attributes.
#'
#' @details Projected input is processed directly in the calculation CRS,
#'   without an intermediate longitude/latitude conversion. All radii and
#'   distances remain in meters. Choose a projected CRS suitable for distance
#'   calculations in the study area. Non-metre input requires an explicit
#'   metre-based \code{crs_metric}. As before, geographic hotspot optimisation
#'   uses projected Euclidean geometry, not a geodesic circle optimiser.
#'   Reserved hotspot output names must not be input attributes; for \code{sf}
#'   input this also applies to \code{id}, \code{ix}, and \code{distance_m}.
#'
#'   With positive object radii, a record contributes its full weight when
#'   its disk intersects the closed accumulation disk, so its centre need
#'   not lie inside the accumulation disk shown on the map. The search uses
#'   the sum of the two radii as the inclusion distance and keeps the physical
#'   accumulation radius unchanged. Geographic disk input requires an explicit
#'   projected \code{crs_metric}; projected disk input supports linear units
#'   convertible to metres. The \code{refinement_methods} attribute indicates
#'   whether pair-intersection or grid refinement was used. For polygon
#'   input, use \code{\link{polygon_to_disk}} as an explicit upper-bound
#'   representation, then \code{\link{radius_sum}} to evaluate actual footprints.
#'
#'   The default \code{method = "continuous"} first uses terra
#'   rasterisation and focal sums to identify candidate areas above an
#'   automatically estimated lower bound. It then refines all retained areas
#'   using observed local points and the circle centres implied by local point
#'   pairs. Local refinement subsets are retrieved from the raster cells that
#'   can affect each candidate area, using a conservative margin based on
#'   \code{radius} and \code{cell_size}. If more
#'   than \code{max_refinement_points} local points are involved, it falls back
#'   to the grid refinement used by \code{method = "grid"}. In that fallback
#'   case, \code{grid_spacing} controls the local refinement grid; otherwise
#'   the pair-intersection step does not use \code{grid_spacing}. With
#'   non-negative values and automatic screening, the focal window includes
#'   base cells whose closed rectangles are within the radius of the centre
#'   cell, including numerical boundary tolerance. For disk objects the
#'   window uses each class's largest effective inclusion radius.
#'   A second screening bound sums only active points
#'   within the radius of the centre-cell rectangle, including numerical
#'   boundary tolerance. Feasible trial centres in the most promising surviving
#'   cells can improve the lower bound before further pruning. With the default automatic lower bound, exact
#'   evaluation is consequently restricted to observed or pair-intersection
#'   centres whose own raster cell passed screening; the two centres generated
#'   by a point pair are tested separately. For a single hotspot, Rcpp processes
#'   these centres as a streaming angular sweep, using conservative interval
#'   totals to select centres for point-level confirmation against the complete
#'   active portfolio. It therefore avoids materialising all
#'   centres or running a separate radius query for each one. A retained centre
#'   is never scored only against the points used to generate it.
#'   This centre-level pruning is disabled for a user-supplied threshold or
#'   negative values. Under non-negative weights, the default automatic
#'   threshold, complete pair-intersection refinement, and exact scoring with no
#'   grid fallback, this screening is optimality-preserving for the
#'   single-disk problem: a cell containing a strictly improving centre cannot
#'   be removed. The \code{"observed"} method is
#'   fast and deterministic, but can miss
#'   a larger hotspot when the optimal centre lies between observed points. The
#'   \code{"grid"} method uses a grid-based search with local refinement;
#'   smaller \code{grid_spacing} values generally increase search resolution and
#'   computation time. Use \code{\link{prepare_spatialrisk}},
#'   \code{\link{select_candidates}}, and \code{\link{optimize_hotspot}} when
#'   these steps need to be run or inspected separately. The high-level
#'   function uses the screened route for \code{method = "continuous"}.
#'
#' All three methods, including grid fallback, evaluate distances in
#' \code{crs_metric} with the same closed-radius test and numerical boundary
#' tolerance. Grid refinement restricts the searched centres, not the scoring
#' portfolio. With automatic screening for non-negative weights, grid fallback
#' retains a previously evaluated trial centre if it scores higher. The
#' \code{refinement_methods} attribute identifies whether pair refinement or
#' grid fallback was used. A grid result is a feasible score, not a certificate
#' for the continuous optimum or an upper bound for polygonal accumulation.
#' Floating-point safeguards do not constitute a formal numerical
#' optimality certificate. The point scorer's squared-distance allowance
#' is relative to the squared radius. Reconcile the reported value using the
#' returned contributing rows. Re-evaluating the centre with
#' \code{\link{radius_sum}} can use a different distance metric or boundary
#' test even in the same CRS. These checks do not prove that the ordinary
#' result is feasible under the exact projected closed-disk model.
#'
#' A positive \code{max_relative_gap} or finite \code{time_limit} opts one
#' continuous or grid hotspot with non-negative weights into verified bounds.
#' The reported accumulation is a conservative sum for the listed, verified
#' contributors; numerically ambiguous boundary records can be omitted.
#' Verification concerns the stored, projected metre coordinates and input
#' weights, not projection error or the true location of an object. Read
#' \code{attr(result, "optimization")} for \code{upper_bound},
#' \code{relative_gap} (the difference divided by the upper bound) and
#' \code{termination}. Missing bounds yield an unavailable gap. A search
#' can stop with an unmet accuracy request. The grid and screening stages
#' check the budget between batches; for a finite budget, the legacy
#' continuous sweep is attempted only for small portfolios. A result from
#' that sweep still needs independent verification.
#'
#' @details
#' The underlying continuous hotspot problem can be viewed as a fixed-radius
#' weighted circle placement problem. For point observations with non-negative
#' values in a projected metric coordinate system, candidate centres formed by
#' observed point locations and by intersections of radius-`r` circles around
#' pairs of observations are sufficient to characterise the single-disk
#' optimum. The practical \code{method = "continuous"} implementation retains
#' that optimum under the screening conditions stated above. This guarantee does
#' not apply to grid fallback, a user-supplied threshold, negative values, or
#' joint optimisation of multiple circles.
#'
#' Calling \code{optimize_hotspot()} directly on an object returned by
#' \code{prepare_spatialrisk()} instead performs the complete geometric
#' candidate search over the full active portfolio. Calling it after
#' \code{select_candidates()} restricts candidate generation to the screened
#' search state. In both routes, every retained centre is scored against the
#' complete active portfolio. The direct full route does not use grid fallback
#' and is principally intended for small validation or benchmark problems.
#'
#' For \code{n_hotspots > 1}, hotspots are selected greedily: after each
#' hotspot is found, the covered observations are removed before the next
#' hotspot is computed. The resulting sequence is not necessarily globally
#' optimal as a joint multi-circle problem.
#'
#' @references
#' Chazelle, B. M. and Lee, D. T. (1986). On a circle placement problem.
#' Computing, 36(1--2), 1--16.
#' \doi{10.1007/BF02238188}.
#'
#' @examples
#' portfolio <- Groningen[1:200, c("lon", "lat", "amount")]
#'
#' hotspot <- concentration_hotspot(
#'   portfolio,
#'   value = "amount",
#'   radius = 200,
#'   n_hotspots = 2,
#'   cell_size = 100,
#'   progress = FALSE
#' )
#'
#' hotspot$hotspots
#' head(hotspot$contributing_points)
#'
#' observed_hotspot <- concentration_hotspot(
#'   portfolio,
#'   value = "amount",
#'   radius = 200,
#'   method = "observed",
#'   progress = FALSE
#' )
#'
#' rbind(
#'   continuous = hotspot$hotspots[1, ],
#'   observed = observed_hotspot$hotspots
#' )
#'
#' # Projected input and output, with the same optimisation geometry.
#' projected <- convert_crs_df(portfolio, 4326, 28992,
#'   x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
#' projected_hotspot <- concentration_hotspot(projected, "amount",
#'   x = "x", y = "y", crs = 28992, progress = FALSE)
#' projected_hotspot$hotspots
#'
#' # A best-effort budget with a requested 1 percent maximum gap.
#' bounded <- concentration_hotspot(portfolio, "amount", max_relative_gap = .01,
#'                                  time_limit = .2, progress = FALSE)
#' attr(bounded, "optimization")
#'
#' points_sf <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
#' concentration_hotspot(points_sf, "amount", progress = FALSE)$hotspots
#'
#' @author Martin Haringa
#'
#' @export
concentration_hotspot <- function(data, value, n_hotspots = 1, radius = 200,
                                  cell_size = 100, grid_spacing = 1,
                                  max_refinement_points = 1500,
                                  x = "lon", y = "lat",
                                  crs_metric = 3035,
                                  progress = TRUE,
                                  method = c("continuous", "observed",
                                             "grid"),
                                  top_n = lifecycle::deprecated(),
                                  grid_precision = lifecycle::deprecated(),
                                  crs = 4326, object_radius = NULL,
                                  max_relative_gap = 0, time_limit = Inf,
                                  lon = lifecycle::deprecated(),
                                  lat = lifecycle::deprecated()) {
  if (!missing(lon))
    x <- coordinate_alias("concentration_hotspot", x, lon, !missing(x))
  if (!missing(lat))
    y <- coordinate_alias("concentration_hotspot", y, lat, !missing(y))

  requested <- !missing(max_relative_gap) || !missing(time_limit)
  if (requested) start <- proc.time()[["elapsed"]]
  method <- match.arg(method)
  args <- resolve_hotspot_deprecated_args(
    n_hotspots = n_hotspots,
    top_n = top_n,
    top_n_supplied = lifecycle::is_present(top_n),
    grid_spacing = grid_spacing,
    grid_precision = grid_precision,
    grid_precision_supplied = lifecycle::is_present(grid_precision),
    caller = "concentration_hotspot"
  )
  n_hotspots <- args$n_hotspots
  grid_spacing <- args$grid_spacing
  value <- validate_hotspot_value(value)
  if (inherits(data, "sf") &&
      any(sf::st_geometry_type(data) %in% c("POLYGON", "MULTIPOLYGON"))) {
    stop("Polygon optimisation is not supported. Use `polygon_to_disk()` explicitly, or evaluate the polygons with `radius_sum()`.",
         call. = FALSE)
  }
  if (requested) {
    controls <- hotspot_search_controls(max_relative_gap, time_limit)
    if (controls$gap > 0 || is.finite(controls$seconds)) {
      if (!is.numeric(n_hotspots) || !isTRUE(n_hotspots == 1) ||
          !method %in% c("continuous", "grid"))
        stop("Search controls require one hotspot and method = \"continuous\" or \"grid\".",
             call. = FALSE)
      check_hotspot_progress(progress)
      hotspot_progress(progress, "Searching with verified optimality bounds.")
      info <- get_coordinate_info(data, crs, x, y, !missing(crs))
      sizes <- if (!is.null(object_radius)) object_radii(object_radius, data)
      if (any(sizes > 0)) {
        if (info$geographic && missing(crs_metric))
          stop("For geographic disk input specify a suitable projected crs_metric.",
               call. = FALSE)
        working <- if (missing(crs_metric)) info$crs else resolve_input_crs(crs_metric)
      } else {
        working <- hotspot_working_crs(info, crs_metric, !missing(crs_metric))
      }
      legacy_args <- list(data = data, value = value, n_hotspots = n_hotspots,
        radius = radius, cell_size = cell_size, grid_spacing = grid_spacing,
        max_refinement_points = max_refinement_points, x = x, y = y,
        method = method, progress = progress, object_radius = sizes)
      if (!missing(crs)) legacy_args["crs"] <- list(crs)
      if (!missing(crs_metric)) legacy_args["crs_metric"] <- list(crs_metric)
      return(controlled_hotspot(info, working, value, radius, sizes,
        cell_size, grid_spacing, max_refinement_points, method, controls, start,
        function() do.call(concentration_hotspot, legacy_args)))
    }
  }
  if (!is.null(object_radius)) {
    object_radius <- object_radii(object_radius, data)
    if (any(object_radius > 0)) {
      info <- get_coordinate_info(data, crs, x, y, !missing(crs))
      if (info$geographic && missing(crs_metric)) {
        stop("For geographic disk input specify a suitable projected `crs_metric`, or project the input first.",
             call. = FALSE)
      }
      working <- if (missing(crs_metric)) info$crs else resolve_input_crs(crs_metric, "crs_metric")
      return(concentration_disk_hotspot(info, value, object_radius, n_hotspots,
        radius, cell_size, grid_spacing, max_refinement_points, working, progress, method))
    }
  }
  # Keep the user-facing function as a thin wrapper so the paper workflow can
  # be inspected through the exported preparation, screening, and optimisation steps.
  prepare_args <- list(data = data, value = value, radius = radius,
                        x = x, y = y, cell_size = cell_size)
  if (!missing(crs)) prepare_args["crs"] <- list(crs)
  if (!missing(crs_metric)) prepare_args["crs_metric"] <- list(crs_metric)
  prepare_args$rectangle <- identical(method, "continuous")
  model <- do.call(prepare_hotspot_workflow, prepare_args)
  model <- select_candidates(model, grid_spacing = grid_spacing,
                             max_refinement_points = max_refinement_points,
                             method = method, progress = progress)
  optimize_hotspot(model, n_hotspots = n_hotspots, progress = progress)
}

concentration_hotspot_terra <- function(data, value, top_n, radius, cell_size,
                                        grid_precision, x, y, crs_metric,
                                        progress, crs = 4326) {

  pts_lst <- vector("list", top_n)
  conc_lst <- vector("list", top_n)

  threshold_db <- conc_db <- empty_hotspot_cache()
  output_col <- hotspot_sum_column(value)

  data$ix <- seq_len(nrow(data))
  state <- initialise_terra_hotspot_state(data, value, radius, cell_size,
                                          x, y, crs_metric, crs)

  for (i in seq_len(top_n)){
    hotspot_progress(progress, "Hotspot ", i, " of ", top_n,
                     ": terra focal screening.")

    # The focal raster is a screening device: only cells whose moving-window
    # sum can beat the current lower bound are refined on a denser local grid.
    candidate <- refine_terra_hotspot_candidate(
      focal = state$focal,
      data = data,
      value = value,
      cell_size = cell_size,
      grid_precision = grid_precision,
      threshold_cache = threshold_db,
      concentration_cache = conc_db,
      radius = radius,
      crs_metric = crs_metric,
      x = x,
      y = y,
      crs = crs
    )

    hc <- candidate$hotspot
    hc$id <- i
    selected <- candidate$selected
    pic <- data[match(selected$ix, data$ix), , drop = FALSE]
    pic$distance_m <- selected$distance_m
    hc$concentration <- sum(pic[[value]])
    pic$id <- i
    pic[[output_col]] <- hc$concentration[1]

    hotspot_progress(progress, "Hotspot ", i, " of ", top_n,
                     ": selected concentration ", hc$concentration[1], ".")

    if (top_n > 1 && i < top_n) {
      # Subsequent hotspots are searched on the remaining portfolio, producing
      # non-overlapping hotspot assignments for interpretation and reporting.
      data <- data[!data$ix %in% pic$ix, ]

      if (nrow(data) == 0) {
        rlang::abort("Need more rows", call = NULL)
      }

      update <- update_terra_hotspot_state(
        state = state,
        selected_points = pic,
        value = value,
        x = x,
        y = y,
        crs_metric = crs_metric,
        threshold_candidates = candidate$threshold_candidates,
        refined_candidates = candidate$refined_candidates,
        threshold_cache = threshold_db,
        concentration_cache = conc_db,
        radius = radius,
        crs = crs
      )
      state <- update$state
      threshold_db <- update$threshold_cache
      conc_db <- update$concentration_cache
    }

    pts_lst[[i]] <- pic
    conc_lst[[i]] <- hc
  }

  out <- new_hotspot_object(
    hotspots = do.call(rbind, c(conc_lst, make.row.names = FALSE)),
    contributing_points = do.call(rbind, pts_lst),
    radius = radius,
    rasterized = state$rasterized,
    focal = state$focal,
    threshold = candidate$threshold,
    value = value,
    x = x,
    y = y,
    crs_metric = crs_metric
  )
  attr(out, "method") <- "grid"
  out
}

validate_terra_hotspot_input <- function(data, value, top_n, radius, cell_size,
                                         grid_precision, x, y, crs_metric,
                                         progress) {
  check_input(data, value, top_n, radius, cell_size, grid_precision)
  check_hotspot_columns(data, value, x, y)
  check_hotspot_crs_metric(crs_metric)
  check_hotspot_progress(progress)
  invisible(NULL)
}

initialise_terra_hotspot_state <- function(data, value, radius, cell_size,
                                           x, y, crs_metric, crs = 4326,
                                           rectangle = FALSE) {
  metric_sf <- hotspot_metric_coordinates(data, crs, crs_metric, x, y)
  terra_crs <- crs_definition(crs_metric)
  spatvctr <- terra::vect(metric_sf, geom = c("x", "y"), crs = terra_crs)
  raster <- hotspot_raster_template(spatvctr, cell_size, terra_crs, radius)
  rasterized <- terra::rasterize(spatvctr, raster, field = value, fun = sum,
                                 wopt = list(datatype = "FLT8S"))
  mw <- hotspot_point_window(raster, radius, rectangle)
  focal <- hotspot_focal_sum(rasterized, mw)
  # Raster values no longer identify the source rows, so retain that mapping
  # once for the later geometric refinement.
  point_cells <- terra::cellFromXY(
    raster,
    as.matrix(metric_sf[, c("x", "y"), drop = FALSE])
  )

  list(
    spatvctr = spatvctr,
    raster = raster,
    rasterized = rasterized,
    moving_window = mw,
    rectangle = rectangle,
    focal_roundoff = if (rectangle) hotspot_focal_roundoff(metric_sf[[value]], mw) else 0,
    focal = focal,
    point_cells = data.frame(ix = metric_sf$ix, cell = point_cells),
    points_by_cell = split(metric_sf$ix, as.character(point_cells)),
    raster_geometry = hotspot_raster_geometry(raster)
  )
}

hotspot_raster_template <- function(points, cell_size, crs, radius = 0) {
  point_extent <- terra::ext(points)
  # A pair-intersection centre can lie outside the point bounding box while
  # remaining within `radius` of its generating points. Include that complete
  # geometric candidate domain so focal-cell screening cannot reject a valid
  # centre merely because it falls just beyond the portfolio extent.
  extra_cells <- ceiling(max(0, radius - cell_size / 2) / cell_size)
  margin <- cell_size / 2 + extra_cells * cell_size
  raster_extent <- terra::ext(
    point_extent$xmin - margin,
    point_extent$xmax + margin,
    point_extent$ymin - margin,
    point_extent$ymax + margin
  )
  terra::rast(raster_extent, resolution = cell_size, crs = crs)
}

hotspot_raster_geometry <- function(raster) {
  extent <- terra::ext(raster)
  resolution <- terra::res(raster)
  list(
    xmin = extent$xmin,
    xmax = extent$xmax,
    ymin = extent$ymin,
    ymax = extent$ymax,
    xres = resolution[1],
    yres = resolution[2],
    nrow = terra::nrow(raster),
    ncol = terra::ncol(raster)
  )
}

refine_terra_hotspot_candidate <- function(focal, data, value, cell_size,
                                           grid_precision, threshold_cache,
                                           concentration_cache, radius,
                                           crs_metric, x, y, metric = NULL,
                                           crs = 4326, incumbent = NULL) {
  if (is.null(metric)) {
    metric <- hotspot_metric_coordinates(data, crs, crs_metric, x, y)
  }
  top_focals <- top_n_focals(focal, n = 5)
  threshold_candidates <- metric_grid_candidates(
    top_focals,
    metric,
    value,
    cell_size,
    points = 10,
    cache = threshold_cache,
    radius = radius
  )
  lower_bound <- highest_concentration_candidate(
    threshold_candidates,
    top_focals,
    threshold_cache
  )
  threshold <- lower_bound$concentration[1]
  # The lower bound is obtained from a quick refinement of the best focal cells;
  # all cells below it cannot improve the currently observed candidate value.
  candidate_cells <- cells_above_threshold(focal, threshold)
  refinement_points <- max(1L, floor(cell_size / grid_precision))
  refined_candidates <- metric_grid_candidates(
    candidate_cells,
    metric,
    value,
    cell_size,
    points = refinement_points,
    cache = concentration_cache,
    radius = radius
  )
  hotspot <- highest_concentration_candidate(
    refined_candidates,
    candidate_cells,
    concentration_cache
  )
  if (!is.null(incumbent)) {
    # A fallback must not discard a previously scored continuous trial centre.
    best_trial <- if (lower_bound$concentration[1] > incumbent$concentration[1])
      lower_bound else incumbent
    if (!nrow(hotspot) || best_trial$concentration[1] > hotspot$concentration[1]) {
      hotspot <- best_trial
    }
  }
  selected <- indexed_points_in_radius_cpp(
    hotspot$x[1], hotspot$y[1], metric$x, metric$y, metric[[value]],
    as.integer(metric$ix), radius, radius
  )
  hotspot <- convert_crs_df(hotspot, crs_metric, crs, "x", "y", x, y)

  list(
    hotspot = hotspot,
    selected = selected,
    threshold = threshold,
    threshold_candidates = threshold_candidates,
    refined_candidates = refined_candidates
  )
}

metric_grid_candidates <- function(candidate_cells, metric, value, size,
                                   points, cache, radius) {
  cells <- candidate_cells[!candidate_cells$cell %in% cache$cell, , drop = FALSE]
  indexed_grid_best_cpp(
    as.integer(cells$cell), cells$x, cells$y,
    metric$x, metric$y, metric[[value]], size, as.integer(points), radius
  )
}

hotspot_contributing_points <- function(data, hotspot, radius, x, y) {
  points_within_radius(data,
                       x_center = hotspot[[x]][1],
                       y_center = hotspot[[y]][1],
                       x = x,
                       y = y,
                       radius = radius)
}

update_terra_hotspot_state <- function(state, selected_points, value, x, y,
                                       crs_metric, threshold_candidates,
                                       refined_candidates, threshold_cache,
                                       concentration_cache, radius, crs = 4326) {
  state$spatvctr <- state$spatvctr[
    !state$spatvctr$ix %in% selected_points$ix,
  ]
  affected_cells <- map_points_to_cells(selected_points, state$focal, x, y,
                                        crs, crs_metric, r = radius)
  threshold_cache <- update_hotspot_cache(threshold_candidates,
                                          threshold_cache,
                                          affected_cells)
  concentration_cache <- update_hotspot_cache(refined_candidates,
                                              concentration_cache,
                                              affected_cells)

  cells <- map_points_to_cells(selected_points, state$focal, x, y, crs,
                               crs_metric)
  extent <- terra::ext(state$raster, cells)
  state$rasterized <- update_rasterize(state$rasterized, extent,
                                       state$spatvctr, value)
  state$focal <- update_focal(state$focal, state$rasterized, extent,
                              state$moving_window)

  list(
    state = state,
    threshold_cache = threshold_cache,
    concentration_cache = concentration_cache
  )
}

empty_hotspot_cache <- function() {
  data.frame(x = vector("numeric"),
             y = vector("numeric"),
             concentration = vector("numeric"),
             cell = vector("integer"))
}

new_hotspot_object <- function(hotspots, contributing_points, radius,
                               rasterized, focal, threshold, value, x, y,
                               crs_metric) {
  output <- format_hotspot_output_columns(hotspots, contributing_points, value,
                                          x, y)
  hotspots <- output$hotspots
  contributing_points <- output$contributing_points
  rownames(hotspots) <- NULL
  rownames(contributing_points) <- NULL
  out <- list(
    hotspots = hotspots,
    contributing_points = contributing_points
  )
  attr(out, "radius") <- radius
  attr(out, "rasterized") <- rasterized
  attr(out, "focal") <- focal
  attr(out, "threshold") <- threshold
  attr(out, "value") <- value
  attr(out, "lon") <- x
  attr(out, "lat") <- y
  attr(out, "crs_metric") <- crs_metric
  class(out) <- append("hotspot", class(out))
  out
}

#' Plot concentration hotspot results
#'
#' @description Visualise objects returned by \code{concentration_hotspot()}.
#' The default plot shows hotspot
#' centres, fixed-radius buffers, and the contributing points. For terra-based
#' results, diagnostic raster layers can also be plotted.
#'
#' @param x An object of class \code{hotspot}.
#' @param type Plot type. \code{"concentration"} shows hotspot buffers and
#'   contributing points and works for all hotspot search methods.
#'   \code{"focal"}, \code{"rasterized"}, and \code{"updated_focal"} are
#'   diagnostic terra layers and are only available for terra-based results.
#' @param color1 Optional colour or colours for hotspot buffers and points. If
#'   \code{NULL}, the sequential viridis palette is used, with hotspot rank 1
#'   darkest. The final 10 percent at the yellow end is omitted, so the
#'   lightest colour is yellow-green. Supplied colours are interpolated to
#'   the number of hotspots without truncation.
#' @param max.rad Backward-compatible alias for \code{point_size}. Default is
#'   \code{NULL}. Do not supply conflicting values for both arguments.
#' @param basemaps Character vector of basemap providers. The first provider
#'   is shown initially; the others are available in the layer control.
#'   Defaults to \code{"Esri.WorldGrayCanvas"}, \code{"OpenStreetMap"}, and
#'   \code{"Esri.WorldImagery"}. Applied to all map layers and plot types.
#' @param point_size Maximum point radius in screen pixels. Default is
#'   \code{3.5}. Scaled radii range from half this value to this value;
#'   \code{size_by = "constant"} uses this radius for every point.
#' @param point_alpha Point fill opacity between \code{0} and \code{1}.
#'   Default is \code{0.65} for ordinary records; highlighted records are
#'   fully opaque.
#' @param size_by Point sizing rule. \code{"rank"} (default) scales by the
#'   descending rank of the individual value within each hotspot;
#'   \code{"constant"} uses a fixed radius; \code{"value"} scales by
#'   square-root-transformed non-negative values across all contributing
#'   records. Tied values have equal radii. Single-record or constant-value
#'   groups use \code{point_size}.
#' @param highlight_top Highlighting rule. Default is \code{0} (no highlighting).
#'   Use \code{"auto"} to highlight a clearly separated upper group of individual
#'   values within each hotspot, provided it makes a substantial contribution
#'   to the total. Automatic highlighting may select no records.
#'   Alternatively, supply a non-negative integer: \code{1} for the largest
#'   or \code{3} for the three largest. Ties at a numeric cutoff
#'   are included.
#' @param ... Additional arguments passed to \code{mapview::mapview()} for the
#'   contributing point layer when \code{type = "concentration"}, or to the
#'   raster mapview call for diagnostic raster layers. For circular markers,
#'   \code{cex} and \code{lwd} override the base sizing and outline defaults;
#'   \code{alpha.regions} overrides ordinary-record opacity. A supplied
#'   \code{label} overrides the rank-and-value hover labels.
#'   A supplied \code{popup} overrides the
#'   default point popups; \code{popup = FALSE} disables point and hotspot
#'   popups.
#'
#' @return A \code{mapview} object.
#'
#' @details The observed-points hotspot method does not create terra raster or
#' focal objects. For observed-points results, use
#' \code{type = "concentration"}. Ordinary point markers have no outline.
#' Highlighted records use a contrasting double ring and are drawn on top of
#' other records.
#' Highlighting is assessed within each hotspot, not
#' from the hotspot's rank in the portfolio.
#'
#' Automatic highlighting is a descriptive visual heuristic, not an outlier
#' test. For each hotspot with non-negative, non-constant values, it finds the
#' two-class natural-break partition minimising within-class squared deviations.
#' The upper class is highlighted only if its mean is at least twice the lower
#' mean, the difference in means is at least four pooled within-class standard
#' deviations, and it accounts for at least 10 percent of the hotspot total.
#' The pooled deviation is \code{sqrt(WSS / max(n - 2, 1))}. Equal values are
#' never split between classes. If no upper class qualifies, no records are
#' highlighted. Single-record, constant-value and signed-value hotspots are
#' not automatically highlighted. The calculation is deterministic
#' and does not change the hotspot result. Numeric \code{highlight_top} settings
#' remain available when a fixed number of records is preferred.
#'
#' On \code{"OpenStreetMap"} and \code{"Esri.WorldImagery"}, ordinary markers
#' gain a thin white outline; other basemaps restore their original style.
#' The geographic hotspot circles always retain the search radius, regardless
#' of the point sizing rule. Rank-based marker sizes compare positions within
#' hotspots, not absolute values between hotspots. Hotspot popups show the
#' total value, contributing-record count and radius. Point popups show the
#' record value, its within-hotspot rank and the hotspot total. Original
#' attributes remain available under expandable details; hover labels show
#' both within-hotspot rank and individual value. Values use the units of the
#' selected column, without assuming a currency. Plotting does not modify the
#' hotspot result.
#' Concentration plots use Leaflet rather than mapview's FlatGeobuf or WebGL
#' backends so markers and popups share a compatible renderer.
#' Existing mapview options are restored after constructing the plot.
#'
#' @method plot hotspot
#' @export
plot.hotspot <- function(x, type = c("concentration", "focal",
                                     "rasterized", "updated_focal"),
                         color1 = NULL, max.rad = NULL, ...,
                         basemaps = c("Esri.WorldGrayCanvas", "OpenStreetMap",
                                      "Esri.WorldImagery"),
                         point_size = 3.5, point_alpha = 0.65,
                         size_by = c("rank", "constant", "value"),
                         highlight_top = 0) {
  type <- match.arg(type)
  size_by <- match.arg(size_by)
  check_hotspot_highlight_top(highlight_top)
  if ("house_icons" %in% names(list(...))) {
    stop("`house_icons` is no longer supported; records use circular markers.",
         call. = FALSE)
  }
  rasterized <- attr(x, "rasterized")
  focal <- attr(x, "focal")
  threshold <- attr(x, "threshold")
  radius <- attr(x, "radius")
  value <- attr(x, "value")
  x_col <- attr(x, "lon")
  y_col <- attr(x, "lat")
  crs_metric <- attr(x, "crs_metric")
  input_crs <- attr(x, "crs", exact = TRUE)
  if (is.null(input_crs)) input_crs <- 4326
  hotspots <- hotspot_centres(x)
  contributing_points <- hotspot_points(x)

  if (type == "focal") {
    check_hotspot_raster_layer(focal, "focal")
  }
  if (type == "rasterized") {
    check_hotspot_raster_layer(rasterized, "rasterized")
  }
  if (type == "updated_focal") {
    check_hotspot_raster_layer(focal, "updated_focal")
  }
  check_hotspot_plot_radius(point_size, "`point_size`")
  if (!is.null(max.rad)) {
    check_hotspot_plot_radius(max.rad, "`max.rad`")
    if (!missing(point_size) && point_size != max.rad) {
      stop("Supply only one of `point_size` and `max.rad`, or use equal values.",
           call. = FALSE)
    }
    point_size <- max.rad
  }
  if (!is.numeric(point_alpha) || length(point_alpha) != 1L ||
      !is.finite(point_alpha) || point_alpha < 0 || point_alpha > 1) {
    stop("`point_alpha` must be a single number between 0 and 1.", call. = FALSE)
  }

  if (!requireNamespace("mapview", quietly = TRUE)) {
    stop("mapview is needed for this function to work. Install it via ",
         "install.packages(\"mapview\")", call. = FALSE)
  }

  if (type == "concentration") {
    disks <- !is.null(attr(x, "object_radius_column"))
    check_hotspot_plot_data(hotspots, contributing_points, value, x_col, y_col,
                            radius, crs_metric, disks)

    cw <- convert_df_to_sf(hotspots, x_col, y_col, input_crs, crs_metric)
    mpv <- convert_df_to_sf(contributing_points, x_col, y_col, input_crs, crs_metric)
    point_style <- hotspot_plot_size(contributing_points[[value]],
      contributing_points$id, point_size, size_by)
    highlighted <- hotspot_plot_highlights(contributing_points[[value]],
      contributing_points$id, highlight_top, point_style$rank)
    rank_name <- "within_hotspot_rank"
    while (rank_name %in% names(mpv)) rank_name <- paste0(".", rank_name)
    mpv[[rank_name]] <- point_style$rank
    # Draw the largest markers last so high-value records remain visible.
    point_order <- order(point_style$radius)
    mpv <- mpv[point_order, ]
    buffer_distance <- if (disks) radius / metres_in_planar_crs(crs_metric) else radius
    cw_buffer <- sf::st_buffer(cw, dist = buffer_distance, nQuadSegs = 50)
    cw_buffer$id <- as.factor(cw_buffer$id)
    mpv$id <- factor(mpv$id, levels = levels(cw_buffer$id))
    legend <- nrow(cw_buffer) > 1

    if (is.null(color1)) {
      color1 <- hotspot_plot_colors(nlevels(cw_buffer$id))
    } else {
      color1 <- grDevices::colorRampPalette(color1)(nlevels(cw_buffer$id))
    }

    point_args <- c(
      list(x = mpv,
           zcol = "id",
           layer.name = "Contributing points",
           map.types = basemaps,
           legend = FALSE),
      list(...)
    )
    style_args <- list(cex = point_style$radius[point_order],
                       min.rad = point_size / 2, max.rad = point_size,
                       alpha.regions = point_alpha, lwd = 0,
                       label = hotspot_point_labels(contributing_points, value,
                         point_style$rank)[point_order])
    for (name in setdiff(names(style_args), names(point_args))) {
      point_args[[name]] <- style_args[[name]]
    }
    if (!"popup" %in% names(point_args)) {
      point_args$popup <- hotspot_point_popups(contributing_points,
        hotspots, value, point_style$rank)[point_order]
    }
    if (!any(c("col.regions", "col.region") %in% names(point_args))) {
      point_args$col.regions <- color1[as.integer(mpv$id)]
    }

    buffer_args <- list(x = cw_buffer,
                        zcol = "id",
                        color = color1[as.integer(cw_buffer$id)],
                        col.regions = color1[as.integer(cw_buffer$id)],
                        lwd = 1,
                        alpha.regions = .05,
                        label = paste0("Hotspot rank: ", cw_buffer$id),
                        popup = if (identical(point_args$popup, FALSE)) FALSE else
                          hotspot_circle_popups(hotspots, contributing_points,
                            value, radius),
                        layer.name = "Hotspot rank",
                        map.types = basemaps,
                        legend = legend)
    ut <- spatialrisk_leaflet_map(point_args, buffer_args)
    ut <- style_spatialrisk_map(ut, basemaps,
      highlighted = highlighted[point_order])
  }

  if (type == "focal") {
    ut <- mapview::mapview(focal, map.types = basemaps, ...)
  }

  if (type == "rasterized") {
    ut <- mapview::mapview(rasterized, map.types = basemaps, ...)
  }

  if (type == "updated_focal") {
    if (!is.numeric(threshold) || length(threshold) != 1L ||
        is.na(threshold)) {
      stop("`type = \"updated_focal\"` requires a finite hotspot threshold.",
           call. = FALSE)
    }
    foc_upd <- terra::classify(focal, cbind(-Inf, threshold, NA), right = FALSE)
    foc_trim <- terra::trim(foc_upd)
    ut <- mapview::mapview(foc_trim, map.types = basemaps, ...)
  }
  ut
}

#' @export
print.hotspot <- function(x, ...) {
  hotspots <- hotspot_centres(x)
  cat("<hotspot>\n")
  cat("Number of hotspots:", nrow(hotspots), "\n")
  cat("Radius:", attr(x, "radius"), "meters\n")
  cat("Value:", attr(x, "value"), "\n\n")
  print(hotspots, ...)
  result <- attr(x, "optimization")
  if (!is.null(result)) {
    gap <- result$relative_gap
    if (!is.na(gap) && gap == 0) {
      cat("Optimization: Exact objective value\n")
    } else {
      cat("Optimization: Approximate\n")
      if (is.na(gap)) {
        cat("Maximum relative gap: Unavailable\n")
      } else {
        cat("Upper bound:", format(result$upper_bound, digits = 17), "\n")
        cat("Maximum relative gap:",
            paste0(sprintf("%.2f", hotspot_verified_percent_cpp(gap)), "%"), "\n")
      }
      if (result$termination == "time") cat("Time limit reached before the requested accuracy.\n")
      if (result$termination == "search_limit") cat("Requested accuracy was not reached.\n")
    }
  }
  invisible(x)
}

check_hotspot_progress <- function(progress) {
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress)) {
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  }
  invisible(NULL)
}

hotspot_progress <- function(progress, ...) {
  if (isTRUE(progress)) {
    cat(paste0(...), "\n")
  }
  invisible(NULL)
}

check_hotspot_columns <- function(data, value, x, y) {
  column_args <- list(value = value, x = x, y = y)
  if (!all(vapply(column_args, is.character, logical(1))) ||
      !all(vapply(column_args, length, integer(1)) == 1) ||
      any(is.na(unlist(column_args, use.names = FALSE)))) {
    stop("Column arguments must be single non-missing strings.", call. = FALSE)
  }

  required <- c(x, y, value)
  if (value %in% setdiff(c("x", "y"), c(x, y))) {
    stop("The value column conflicts with internal coordinate names 'x'/'y'. Rename the value column before hotspot optimisation.",
         call. = FALSE)
  }
  if (!all(required %in% names(data))) {
    missing <- setdiff(required, names(data))
    stop("Column", if (length(missing) > 1L) "s " else " ",
         paste0("'", missing, "'", collapse = ", "),
         " doesn't exist in `data`.", call. = FALSE)
  }

  numeric_cols <- required[
    !vapply(data[required], is.numeric, logical(1))
  ]
  if (length(numeric_cols) > 0L) {
    stop("The following columns must be numeric: ",
         paste(numeric_cols, collapse = ", "), call. = FALSE)
  }

  if (anyNA(data[[x]]) || anyNA(data[[y]])) {
    stop("Coordinate columns must not contain missing values.",
         call. = FALSE)
  }

  if (anyNA(data[[value]])) {
    stop("`value` column must not contain missing values.", call. = FALSE)
  }

  output_col <- hotspot_sum_column(value)
  check_hotspot_output_name_conflicts(data, output_col)

  invisible(NULL)
}

check_hotspot_crs_metric <- function(crs_metric) {
  crs <- resolve_input_crs(crs_metric, "crs_metric")

  units_gdal <- crs$units_gdal
  if (!grepl("PROJCRS\\[|PROJCS\\[", crs$wkt) ||
      is.null(units_gdal) || is.na(units_gdal) ||
      !tolower(units_gdal) %in% c("metre", "meter", "metres", "meters")) {
    stop("`crs_metric` must use meter units. Choose a projected metric CRS, ",
         "not longitude/latitude coordinates.", call. = FALSE)
  }

  invisible(NULL)
}

hotspot_centres <- function(x) {
  x$hotspots
}

hotspot_points <- function(x) {
  x$contributing_points
}

hotspot_sum_column <- function(value) {
  paste0(value, "_sum")
}

format_hotspot_output_columns <- function(hotspots, contributing_points,
                                          value, x, y) {
  output_col <- hotspot_sum_column(value)

  if ("concentration" %in% names(hotspots)) {
    names(hotspots)[names(hotspots) == "concentration"] <- output_col
  }
  hotspots$cell <- NULL
  if ("ix" %in% names(contributing_points)) {
    names(contributing_points)[names(contributing_points) == "ix"] <-
      "data_row"
  }

  hotspots <- hotspot_reorder_columns(hotspots, c("id", x, y,
                                                  output_col))
  contributing_points <- hotspot_reorder_columns(
    contributing_points,
    c("id", "data_row", x, y)
  )

  list(hotspots = hotspots, contributing_points = contributing_points)
}

hotspot_reorder_columns <- function(data, first) {
  first <- first[first %in% names(data)]
  data[c(first, setdiff(names(data), first))]
}

check_hotspot_output_name_conflicts <- function(data, output_col) {
  reserved <- c(output_col, "data_row")
  conflicts <- intersect(reserved, names(data))
  if (length(conflicts) > 0L) {
    stop("`data` already contains reserved output column",
         if (length(conflicts) > 1L) "s " else " ",
         paste0("'", conflicts, "'", collapse = ", "),
         ". Rename before calling `concentration_hotspot()`.",
         call. = FALSE)
  }
  invisible(NULL)
}

check_hotspot_plot_data <- function(hotspots, contributing_points, value, x,
                                    y, radius, crs_metric, disks = FALSE) {
  if (!is.data.frame(hotspots) || nrow(hotspots) == 0L) {
    stop("`x` does not contain hotspot centres to plot.", call. = FALSE)
  }

  if (!is.data.frame(contributing_points) || nrow(contributing_points) == 0L) {
    stop("`x` does not contain contributing points to plot.", call. = FALSE)
  }

  output_col <- hotspot_sum_column(value)
  required_hotspots <- c(x, y, output_col, "id")
  required_points <- c(x, y, value, output_col, "id")
  if (inherits(hotspots, "sf")) required_hotspots <- c(output_col, "id")
  if (inherits(contributing_points, "sf")) required_points <- c(value, output_col, "id")
  if (!all(required_hotspots %in% names(hotspots))) {
    stop("`x` has incomplete hotspot centre data.", call. = FALSE)
  }
  if (!all(required_points %in% names(contributing_points))) {
    stop("`x` has incomplete contributing point data.", call. = FALSE)
  }
  if (!is.numeric(radius) || length(radius) != 1L || is.na(radius) ||
      radius <= 0) {
    stop("`x` has an invalid hotspot radius.", call. = FALSE)
  }
  if (disks) metres_in_planar_crs(crs_metric) else check_hotspot_crs_metric(crs_metric)
  invisible(NULL)
}

check_hotspot_raster_layer <- function(layer, type) {
  if (is.null(layer)) {
    stop("`type = \"", type, "\"` is only available for terra-based ",
         "hotspot results. Use `type = \"concentration\"` for methods ",
         "without terra diagnostic layers.", call. = FALSE)
  }
  invisible(NULL)
}

check_hotspot_plot_radius <- function(x, name) {
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) || x <= 0) {
    stop(name, " must be a single positive finite numeric value.", call. = FALSE)
  }
  invisible(NULL)
}

hotspot_plot_colors <- function(n) {
  colors <- grDevices::hcl.colors(1001, palette = "viridis")
  colors[round(seq(1, 901, length.out = n))]
}

hotspot_plot_size <- function(value, id, point_size, size_by) {
  if (!is.numeric(value)) {
    stop("The hotspot value column must be numeric to scale point sizes.",
         call. = FALSE)
  }
  if (any(!is.finite(value))) {
    stop("The hotspot value column must contain finite values.",
         call. = FALSE)
  }
  if (length(id) != length(value) || anyNA(id)) {
    stop("Hotspot IDs must identify every contributing point.", call. = FALSE)
  }
  ranks <- stats::ave(value, id, FUN = function(x) rank(-x, ties.method = "min"))
  scale <- function(x) {
    if (min(x) == max(x)) return(rep(1, length(x)))
    (x - min(x)) / (max(x) - min(x))
  }
  scaled <- switch(size_by,
    rank = stats::ave(ranks, id, FUN = function(x) scale(-x)),
    constant = rep(1, length(value)),
    value = scale(sqrt(pmax(value, 0))))
  list(rank = ranks, radius = point_size * (0.5 + 0.5 * scaled))
}

validate_hotspot_value <- function(value) {
  value <- tryCatch(
    value,
    error = function(e) {
      stop("`value` must be a single non-missing string.", call. = FALSE)
    }
  )

  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    stop("`value` must be a single non-missing string.", call. = FALSE)
  }

  value
}
