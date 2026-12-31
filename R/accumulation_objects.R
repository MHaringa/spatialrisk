object_radii <- function(specification, data) {
  if (is.character(specification)) {
    if (length(specification) != 1L || is.na(specification) ||
        !specification %in% names(data)) {
      stop("Supply an existing numeric column name for `object_radius`.",
           call. = FALSE)
    }
    specification <- data[[specification]]
  }
  n <- nrow(data)
  if (!is.numeric(specification) || is.complex(specification) ||
      !is.null(dim(specification)) ||
      !length(specification) %in% c(1L, n) ||
      any(!is.finite(specification)) || any(specification < 0)) {
    stop("`object_radius` must be finite and non-negative, with one value or one per object.",
         call. = FALSE)
  }
  if (length(specification) == 1L) rep(as.numeric(specification), n) else
    as.numeric(specification)
}

metres_in_planar_crs <- function(crs) {
  crs <- resolve_input_crs(crs)
  if (!grepl("PROJCRS\\[|PROJCS\\[", crs$wkt)) {
    stop("Use a suitable projected CRS for planar disk and polygon calculations.",
         call. = FALSE)
  }
  factor <- tryCatch(as.numeric(units::set_units(crs$ud_unit, "m", mode = "standard")),
                     error = function(e) NA_real_)
  if (length(factor) != 1L || !is.finite(factor) || factor <= 0)
    stop("Projected CRS units must be convertible to metres.", call. = FALSE)
  factor
}

check_accumulation_polygons <- function(x, offset = 0) {
  if (inherits(x, "sf")) {
    empty <- match(TRUE, sf::st_is_empty(x))
    if (!is.na(empty))
      stop("Missing or empty polygon at row ", offset + empty,
           ". Polygon geometries must be non-empty and valid.", call. = FALSE)
  }
  if (!inherits(x, "sf") || !xy_polygons_cpp(sf::st_geometry(x))) {
    stop("Supply two-dimensional sf POLYGON or MULTIPOLYGON geometries.",
         call. = FALSE)
  }
  if (is.na(sf::st_crs(x)))
    stop("The polygon geometry must have a known projected CRS.", call. = FALSE)
  factor <- metres_in_planar_crs(sf::st_crs(x))
  invalid <- match(FALSE, sf::st_is_valid(x) %in% TRUE)
  if (!is.na(invalid))
    stop("Invalid polygon geometry at row ", offset + invalid, ".", call. = FALSE)
  factor
}

polygon_accumulation <- function(target, reference, weight, radius, progress) {
  factor <- check_accumulation_polygons(reference)
  working <- list(crs = sf::st_crs(reference), metres_per_unit = factor,
                  geographic = FALSE)
  xy <- distance_coordinates(target, working)
  good <- which(is.finite(xy$x) & is.finite(xy$y))
  out <- rep(NA_real_, nrow(xy))
  if (!length(good)) return(out)
  if (!nrow(reference)) {
    out[good] <- 0
    return(out)
  }
  x <- xy$x[good] / factor
  y <- xy$y[good] / factor
  slack <- 32 * .Machine$double.eps * max(1, radius, abs(xy$x[good]), abs(xy$y[good]))
  h <- (radius + slack) / factor
  boxes <- lapply(seq_along(x), function(i) {
    xx <- x[i] + c(-h, h, h, -h, -h)
    yy <- y[i] + c(-h, -h, h, h, -h)
    sf::st_polygon(list(cbind(xx, yy)))
  })
  crs <- sf::st_crs(reference)
  geometry <- sf::st_geometry(reference)
  candidates <- sf::st_intersects(sf::st_sfc(boxes, crs = crs), geometry)
  bar <- if (progress) utils::txtProgressBar(max = length(good), style = 3)
  if (!is.null(bar)) on.exit(close(bar), add = TRUE)
  for (i in seq_along(good)) {
    j <- candidates[[i]]
    out[good[i]] <- 0
    if (length(j)) {
      at <- sf::st_point(c(x[i], y[i]))
      points <- sf::st_sfc(rep(list(at), length(j)), crs = crs)
      d <- sf::st_distance(points, geometry[j], by_element = TRUE)
      d <- as.numeric(units::set_units(d, "m", mode = "standard"))
      out[good[i]] <- sum(weight[j[d <= radius + slack]], na.rm = TRUE)
    }
    if (!is.null(bar)) utils::setTxtProgressBar(bar, i)
  }
  out
}

radius_object_sum <- function(targets, reference, target_info, reference_crs,
                              reference_crs_supplied, x, y, value, radius,
                              progress, result_col, object_radius) {
  if (!is.numeric(radius) || length(radius) != 1L ||
      !is.finite(radius) || radius <= 0)
    stop("`radius` must be a single finite positive number.", call. = FALSE)
  if (!is.logical(progress) || length(progress) != 1L || is.na(progress))
    stop("`progress` must be TRUE or FALSE.", call. = FALSE)
  if (!is.character(value) || length(value) != 1L || is.na(value) ||
      !is.numeric(reference[[value]]))
    stop("`value` must identify a numeric reference column.", call. = FALSE)
  if (!is.character(result_col) || length(result_col) != 1L ||
      is.na(result_col) || !nzchar(result_col) || result_col %in% names(targets))
    stop("Choose a new, non-empty `result_col` for the targets.", call. = FALSE)
  is_polygon <- inherits(reference, "sf") &&
    any(sf::st_geometry_type(reference) != "POINT")
  weight <- reference[[value]]
  if (is_polygon) {
    if (!is.null(object_radius))
      stop("Do not supply `object_radius` with polygon reference geometries.", call. = FALSE)
    if (reference_crs_supplied &&
        !isTRUE(resolve_input_crs(reference_crs) == sf::st_crs(reference)))
      stop("`crs_reference` conflicts with the CRS stored in the sf geometry.", call. = FALSE)
    result <- polygon_accumulation(target_info, reference, weight, radius, progress)
  } else {
    info <- get_coordinate_info(reference, reference_crs, x, y,
                                reference_crs_supplied, argument = "crs_reference")
    working <- if (!info$geographic) info else target_info
    if (working$geographic)
      stop("Project the reference or targets to a suitable planar CRS for disk evaluation.",
           call. = FALSE)
    xy <- distance_coordinates(info, working)
    lead <- distance_coordinates(target_info, working)
    valid <- is.finite(xy$x) & is.finite(xy$y) & !is.na(weight)
    r <- radius + object_radius[valid]
    idx <- disk_index_cpp(xy$x[valid], xy$y[valid], r, weight[valid],
                          disk_radius_classes(r, radius))
    result <- disk_scores_cpp(idx, lead$x, lead$y, progress)
  }
  targets[[result_col]] <- result
  targets
}
