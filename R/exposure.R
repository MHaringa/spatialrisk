#' Prepare point exposure data
#'
#' @description Validate exposure locations and return a regular \code{sf}
#' POINT object for spatial risk modelling.
#'
#' @param data A data.frame or tibble with coordinate columns, or an \code{sf}
#'   object with non-empty, two-dimensional POINT geometries.
#' @param lon,lat Deprecated aliases for \code{x} and \code{y}. Supplying
#'   conflicting names for the same coordinate is an error.
#' @param x,y Names of the input x/longitude and y/latitude columns.
#'   Ignored for \code{sf} input.
#' @param crs CRS of the input coordinates, not a desired output CRS. Defaults
#'   to EPSG:4326 for tabular input. An \code{sf} object's stored CRS is used
#'   automatically; an explicitly supplied conflicting CRS is an error.
#'
#' @details All original columns, row names and row order are preserved.
#'   Coordinate columns in tabular input are retained as attributes. When
#'   \code{exposure_id} is absent, sequential integer identifiers are generated
#'   in input row order. These identifiers are unique within this dataset,
#'   not across independently prepared datasets. Repeated locations and
#'   \code{location_id} values are allowed.
#'
#'   Insurance attributes are optional. If supplied, \code{sum_insured},
#'   \code{asset_value}, \code{deductible} and \code{limit} must be real numeric
#'   vectors without negative, infinite or NaN values. Missing amounts
#'   (\code{NA}) and missing currency information are reported by
#'   \code{check_exposure()} but do not prevent preparation. Invalid locations,
#'   identifiers and validity dates cause errors. No records are removed,
#'   aggregated or imputed. Geographic coordinates are checked in EPSG:4326
#'   when necessary to accommodate geographic CRS with other angular units.
#'
#' @return An \code{sf} POINT object in the input CRS, with an
#'   \code{exposure_id} column.
#' @seealso \code{\link{check_exposure}}, \code{\link{add_risk_zone}},
#'   \code{\link{add_hazard_intensity}}
#' @author Martin Haringa
#' @examples
#' portfolio <- data.frame(
#'   exposure_id = 1:3, lon = c(6.60, 6.62, 6.65),
#'   lat = c(53.16, 53.18, 53.20), sum_insured = c(400000, 600000, 800000),
#'   currency = "EUR", occupancy = c("residential", "office", "retail")
#' )
#' exposure <- prepare_exposure(portfolio)
#' check_exposure(exposure)
#' # Existing sf geometry and CRS are preserved.
#' projected <- sf::st_transform(exposure, 28992)
#' prepare_exposure(projected)
#' @export
prepare_exposure <- function(data, x = "lon", y = "lat", crs = 4326,
                             lon = lifecycle::deprecated(),
                             lat = lifecycle::deprecated()) {
  if (!missing(lon)) x <- coordinate_alias("prepare_exposure", x, lon, !missing(x))
  if (!missing(lat)) y <- coordinate_alias("prepare_exposure", y, lat, !missing(y))

  checks <- exposure_checks(data, x, y, crs, !missing(crs))
  stop_exposure_errors(checks$report)
  out <- if (inherits(data, "sf")) data else {
    geometry_name <- "geometry"
    while (geometry_name %in% names(data)) geometry_name <- paste0(".", geometry_name)
    if (nrow(data)) {
      sf::st_as_sf(as.data.frame(data), coords = c(x, y),
                   crs = checks$crs, remove = FALSE, sf_column_name = geometry_name)
    } else {
      empty <- as.data.frame(data)
      empty[[geometry_name]] <- sf::st_sfc(crs = checks$crs)
      sf::st_as_sf(empty, sf_column_name = geometry_name)
    }
  }
  if (!"exposure_id" %in% names(out)) out$exposure_id <- seq_len(nrow(out))
  out
}

#' Assess exposure data quality
#'
#' @description Return a machine-readable report without changing the input.
#'   The checks are shared with \code{prepare_exposure()}.
#' @param exposure An \code{sf} object or a data.frame to assess.
#' @param lon,lat Deprecated aliases for \code{x} and \code{y}. Supplying
#'   conflicting names for the same coordinate is an error.
#' @param x,y Names of the x/longitude and y/latitude columns in tabular
#'   input. Ignored for \code{sf} input.
#' @param crs Input CRS for tabular data; EPSG:4326 by default. For \code{sf}
#'   input, the geometry CRS is used unless a conflicting CRS is supplied.
#'
#' @details Errors identify invalid spatial data, missing or duplicated
#'   identifiers, invalid supplied monetary values and inconsistent validity
#'   dates. Warnings identify missing amounts and currency information when
#'   monetary columns are present. An absent identifier column is informational:
#'   \code{prepare_exposure()} can generate it. Absent insurance attributes do
#'   not make a minimal exposure dataset invalid. Missing validity endpoints
#'   are interpreted as open-ended intervals. Supplied dates must be
#'   \code{Date}, \code{POSIXt}, or character values in YYYY-MM-DD format.
#'
#' @return A data.frame with \code{check}, \code{severity}, \code{n_affected},
#'   \code{passed} and \code{message} columns. Severity is \code{"error"},
#'   \code{"warning"} or \code{"info"}. Counts refer to affected records;
#'   dataset-level problems also have \code{passed = FALSE} for empty input.
#'   Duplicate counts include every record sharing an identifier.
#' @seealso \code{\link{prepare_exposure}}
#' @author Martin Haringa
#' @examples
#' portfolio <- data.frame(lon = c(6.60, 6.62), lat = c(53.16, 53.18),
#'                         sum_insured = c(400000, NA_real_))
#' report <- check_exposure(portfolio)
#' report[!report$passed, ]
#' @export
check_exposure <- function(exposure, x = "lon", y = "lat", crs = 4326,
                           lon = lifecycle::deprecated(),
                           lat = lifecycle::deprecated()) {
  if (!missing(lon)) x <- coordinate_alias("check_exposure", x, lon, !missing(x))
  if (!missing(lat)) y <- coordinate_alias("check_exposure", y, lat, !missing(y))

  exposure_checks(exposure, x, y, crs, !missing(crs))$report
}

#' Assign exposure locations to risk zones
#'
#' @description Add geographical zone identifiers without aggregating or
#'   duplicating exposure records.
#' @param exposure An \code{sf} object with non-empty XY POINT geometries
#'   and a known CRS. Insurance attributes are not required.
#' @param zones An \code{sf} POLYGON or MULTIPOLYGON object with valid,
#'   non-empty geometries and a known CRS.
#' @param zone_id Name of the zone identifier column. Character identifiers
#'   preserve leading zeros; numeric identifiers are converted to character
#'   without inferring missing zeros. Missing or blank identifiers are errors.
#' @param output_col Name of a new output column; existing columns cannot be
#'   overwritten.
#' @param boundary_tolerance Non-negative finite distance in metres used to
#'   recognise numerical boundary hits. The default \code{1e-7} guards against
#'   floating-point rounding: points this close to a boundary also intersect
#'   its zone. Set to zero to use only \code{sf::st_intersects()}.
#'
#' @details Exposure geometries are temporarily transformed to the zone CRS
#'   when necessary. Boundaries count as intersections. Multiple intersecting
#'   features with the same identifier give one assignment; intersections with
#'   different identifiers, including shared boundaries, cause an error.
#'   No precedence rule is applied to overlapping zones. Empty zone datasets
#'   leave every exposure unmatched. No geographical classification is bundled.
#' @return The original \code{sf} exposure data with a character zone column.
#'   Unmatched locations have \code{NA}. Row count, order, attributes, geometry
#'   and CRS are preserved.
#' @seealso \code{\link{prepare_exposure}},
#'   \code{\link{summarise_points_by_polygon}}
#' @author Martin Haringa
#' @examples
#' exposure <- prepare_exposure(data.frame(lon = c(6.25, 7.25), lat = 53.5))
#' boundary <- sf::st_as_sfc(sf::st_bbox(
#'   c(xmin = 6, xmax = 7, ymin = 53, ymax = 54), crs = sf::st_crs(4326)))
#' zones <- sf::st_sf(code = "001", geometry = boundary)
#' add_risk_zone(exposure, zones, zone_id = "code")
#' @export
add_risk_zone <- function(exposure, zones, zone_id, output_col = "risk_zone",
                           boundary_tolerance = 1e-7) {
  check_exposure_points(exposure)
  check_output_column(exposure, output_col)
  check_coordinate_column_name(zone_id, "zone_id")
  if (!is.numeric(boundary_tolerance) || is.complex(boundary_tolerance) ||
      length(boundary_tolerance) != 1L || !is.finite(boundary_tolerance) ||
      boundary_tolerance < 0) {
    stop("`boundary_tolerance` must be a finite non-negative distance in metres.", call. = FALSE)
  }
  if (!inherits(zones, "sf") || !zone_id %in% names(zones)) {
    stop("`zones` must be an sf object containing the `zone_id` column.", call. = FALSE)
  }
  zone_crs <- resolve_input_crs(sf::st_crs(zones), "zones CRS")
  geometry <- sf::st_geometry(zones)
  valid <- sf::st_is_valid(geometry)
  if (any(!sf::st_geometry_type(geometry) %in% c("POLYGON", "MULTIPOLYGON")) ||
      any(sf::st_is_empty(geometry)) || anyNA(valid) || any(!valid)) {
    stop("`zones` must contain valid, non-empty POLYGON or MULTIPOLYGON geometries.",
         call. = FALSE)
  }
  ids <- zones[[zone_id]]
  if (!is.atomic(ids) || !is.null(dim(ids)) || anyNA(ids) ||
      any(!nzchar(trimws(as.character(ids))))) {
    stop("Zone identifiers must be non-missing, non-empty atomic values.", call. = FALSE)
  }
  ids <- as.character(ids)
  points <- sf::st_geometry(exposure)
  if (!isTRUE(sf::st_crs(points) == zone_crs)) points <- sf::st_transform(points, zone_crs)
  hits <- sf::st_intersects(points, geometry, model = "closed")
  if (boundary_tolerance > 0 && length(points) && length(geometry)) {
    near <- sf::st_is_within_distance(points, sf::st_boundary(geometry),
      dist = units::set_units(boundary_tolerance, "m", mode = "standard"))
    on_boundary <- which(lengths(near) > 0L)
    hits[on_boundary] <- Map(union, hits[on_boundary], near[on_boundary])
  }
  assignments <- lapply(hits, function(i) unique(ids[i]))
  ambiguous <- which(lengths(assignments) > 1L)
  if (length(ambiguous)) {
    stop(length(ambiguous), " exposure records intersect multiple risk zone identifiers",
         " (rows ", paste(utils::head(ambiguous, 5), collapse = ", "),
         "). Resolve overlaps or shared-boundary assignments explicitly.", call. = FALSE)
  }
  out <- exposure
  out[[output_col]] <- vapply(assignments, function(x) {
    if (length(x)) x else NA_character_
  }, character(1))
  out
}

check_coordinate_column_name <- function(x, argument) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    stop("`", argument, "` must be a single non-empty column name.", call. = FALSE)
  }
}

check_output_column <- function(data, output_col) {
  check_coordinate_column_name(output_col, "output_col")
  if (output_col %in% names(data)) {
    stop("Output column '", output_col, "' already exists; choose a new name.", call. = FALSE)
  }
}

stop_exposure_errors <- function(report) {
  errors <- report$severity == "error" & !report$passed
  if (any(errors)) {
    stop("Invalid exposure data: ", paste(report$message[errors], collapse = " "),
         call. = FALSE)
  }
}

check_exposure_points <- function(exposure) {
  if (!inherits(exposure, "sf")) {
    stop("`exposure` must be an sf POINT object; use prepare_exposure() first.",
         call. = FALSE)
  }
  stop_exposure_errors(exposure_spatial_checks(exposure, "lon", "lat", 4326, FALSE)$report)
}

exposure_spatial_checks <- function(data, x, y, crs, crs_supplied) {
  rows <- list()
  add <- function(check, n, message, passed = n == 0L) {
    rows[[length(rows) + 1L]] <<- data.frame(
      check = check, severity = "error", n_affected = as.integer(n),
      passed = passed, message = message, stringsAsFactors = FALSE)
  }
  if (!is.data.frame(data)) {
    add("input_type", 1L, "Input must be a data.frame or sf object.")
    return(list(report = do.call(rbind, rows), crs = NULL))
  }
  n <- nrow(data)
  valid_names <- !anyNA(names(data)) && all(nzchar(names(data))) &&
    !anyDuplicated(names(data))
  add("column_names", if (valid_names) 0L else n,
      "Column names must be unique and non-empty.", valid_names)
  spatial <- inherits(data, "sf")
  input_crs <- tryCatch(
    if (spatial) resolve_input_crs(sf::st_crs(data)) else resolve_input_crs(crs),
    error = function(e) NULL)
  crs_ok <- !is.null(input_crs)
  if (crs_ok && spatial && crs_supplied) {
    explicit <- tryCatch(resolve_input_crs(crs), error = function(e) NULL)
    crs_ok <- !is.null(explicit) && isTRUE(explicit == input_crs)
  }
  add("crs", if (crs_ok) 0L else n,
      "A valid input CRS is required; an explicit CRS must agree with sf geometry.", crs_ok)
  if (spatial) {
    geometry <- sf::st_geometry(data)
    point <- sf::st_geometry_type(geometry) == "POINT"
    empty <- sf::st_is_empty(geometry)
    xy <- point & !empty & vapply(geometry, length, integer(1)) == 2L
    add("geometry_type", sum(!point), "Exposure geometries must be POINTs.")
    add("geometry_empty", sum(empty), "Exposure geometries must not be empty.")
    add("coordinate_dimension", sum(point & !empty & !xy),
        "Exposure POINTs must have two coordinates (XY).")
    coordinates <- if (any(xy)) sf::st_coordinates(geometry[xy]) else matrix(numeric(), 0, 2)
  } else {
    columns_ok <- is.character(x) && length(x) == 1L && !is.na(x) &&
      is.character(y) && length(y) == 1L && !is.na(y) && x != y &&
      all(c(x, y) %in% names(data))
    add("coordinate_columns", if (columns_ok) 0L else n,
        "Supply distinct, existing coordinate column names via x and y.", columns_ok)
    numeric_ok <- columns_ok && all(vapply(data[c(x, y)], function(x) {
      is.numeric(x) && !is.complex(x) && is.null(dim(x))
    }, logical(1)))
    add("coordinate_type", if (numeric_ok) 0L else n,
        "Coordinate columns must be real numeric vectors.", numeric_ok)
    coordinates <- if (numeric_ok) as.matrix(data[c(x, y)]) else matrix(numeric(), 0, 2)
  }
  missing <- rowSums(is.na(coordinates)) > 0L
  finite <- rowSums(is.finite(coordinates)) == 2L
  add("coordinates_missing", sum(missing), "Coordinates must not be missing.")
  add("coordinates_non_finite", sum(!finite & !missing), "Coordinates must be finite.")
  if (!is.null(input_crs) && isTRUE(sf::st_is_longlat(input_crs))) {
    valid <- coordinates[finite, , drop = FALSE]
    # Other geographic CRS can use different angular units or prime meridians.
    if (nrow(valid) && !input_crs_is_wgs84(input_crs)) {
      valid <- tryCatch(sf::st_coordinates(sf::st_transform(
        sf::st_as_sf(data.frame(x = valid[, 1], y = valid[, 2]),
                       coords = c("x", "y"), crs = input_crs), 4326)),
        error = function(e) matrix(NA_real_, nrow(valid), 2))
    }
    out_of_range <- rowSums(!is.finite(valid)) > 0L |
      abs(valid[, 1]) > 180 | abs(valid[, 2]) > 90
    add("coordinate_range", sum(out_of_range),
        "Geographic coordinates must fall within valid longitude/latitude ranges.")
  }
  list(report = do.call(rbind, rows), crs = input_crs)
}

exposure_checks <- function(data, x, y, crs, crs_supplied) {
  result <- exposure_spatial_checks(data, x, y, crs, crs_supplied)
  if (!is.data.frame(data) || any(!result$report$passed[result$report$check == "column_names"])) {
    return(result)
  }
  report <- list(result$report)
  add <- function(check, severity, n, message, passed = n == 0L) {
    report[[length(report) + 1L]] <<- data.frame(
      check = check, severity = severity, n_affected = as.integer(n),
      passed = passed, message = message, stringsAsFactors = FALSE)
  }
  n <- nrow(data)
  has_id <- "exposure_id" %in% names(data)
  add("exposure_id_presence", "info", if (has_id) 0L else n,
      "An absent exposure_id column is generated by prepare_exposure().", has_id)
  if (has_id) {
    id <- data$exposure_id
    type_ok <- (is.character(id) || is.factor(id) ||
                  (is.numeric(id) && !is.complex(id))) && is.null(dim(id))
    add("exposure_id_type", "error", if (type_ok) 0L else n,
        "Exposure identifiers must be character, factor or real numeric values.", type_ok)
    if (type_ok) {
      missing <- is.na(id) | !nzchar(trimws(as.character(id)))
      if (is.numeric(id)) missing <- missing | !is.finite(id)
      duplicate <- (duplicated(id) | duplicated(id, fromLast = TRUE)) & !missing
      add("exposure_id_missing", "error", sum(missing),
          "Exposure identifiers must not be missing, blank or non-finite.")
      add("exposure_id_duplicate", "error", sum(duplicate),
          "Exposure identifiers must be unique; repeated locations are allowed.")
    }
  }
  monetary <- intersect(c("sum_insured", "asset_value", "deductible", "limit"), names(data))
  for (name in monetary) {
    x <- data[[name]]
    numeric <- is.numeric(x) && !is.complex(x) && is.null(dim(x))
    add(paste0(name, "_type"), "error", if (numeric) 0L else n,
        paste0(name, " must be a real numeric vector."), numeric)
    if (numeric) {
      add(paste0(name, "_missing"), "warning", sum(is.na(x) & !is.nan(x)),
          paste0(name, " contains missing amounts; these are not imputed."))
      add(paste0(name, "_negative"), "error", sum(x < 0, na.rm = TRUE),
          paste0(name, " must not be negative."))
      add(paste0(name, "_non_finite"), "error", sum(is.infinite(x) | is.nan(x)),
          paste0(name, " must not contain infinite or NaN values."))
    }
  }
  if (length(monetary)) {
    currency <- if ("currency" %in% names(data)) as.character(data$currency) else rep(NA_character_, n)
    add("currency_missing", "warning", sum(is.na(currency) | !nzchar(trimws(currency))),
        "Currency information is missing for records with monetary attributes.")
  }
  dates <- list()
  for (name in intersect(c("valid_from", "valid_to"), names(data))) {
    dates[[name]] <- exposure_date_values(data[[name]])
    add(paste0(name, "_format"), "error", sum(dates[[name]]$invalid),
        paste0(name, " must contain valid dates (Date, POSIXt or YYYY-MM-DD)."))
  }
  if (all(c("valid_from", "valid_to") %in% names(dates))) {
    inconsistent <- dates$valid_from$value > dates$valid_to$value
    add("validity_order", "error", sum(inconsistent, na.rm = TRUE),
        "valid_from must not be later than valid_to.")
  }
  result$report <- do.call(rbind, report)
  result
}

exposure_date_values <- function(x) {
  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    invalid <- !is.na(x) & !is.finite(as.numeric(x))
    value <- as.Date(x)
  } else if (is.character(x)) {
    value <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
    invalid <- !is.na(x) & (is.na(value) | !grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x) |
                             format(value, "%Y-%m-%d") != x)
  } else {
    value <- rep(as.Date(NA), length(x))
    invalid <- rep(TRUE, length(x))
  }
  list(value = value, invalid = invalid)
}
