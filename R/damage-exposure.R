#' Add expected damage ratios to exposure records
#'
#' Predict a conditional expected damage ratio at each supplied hazard
#' intensity. No spatial operations are performed.
#'
#' @param exposure A data.frame, tibble or \code{sf} object.
#' @param curve A \code{damage_curve}, or a non-empty named list of curves
#'   with distinct, non-blank names when \code{by} is supplied.
#' @param intensity Name of the numeric hazard intensity column.
#' @param output_col Name of the new column. Existing columns cannot be overwritten.
#' @param unit Optional intensity unit. If supplied, it must agree with any
#'   known curve and extracted hazard units. No unit conversion is performed.
#' @param by Optional name of the exposure class column for a named curve list.
#'   Class values are matched exactly to list names. Missing or unmatched
#'   classes are errors, even for rows with missing intensity.
#'
#' @details When the intensity column comes from a \code{hazard_layer()} and
#'   has retained its metadata, known peril, intensity measure and unit must
#'   match the curve. Categorical hazards are not supported. Curves in a list
#'   must also agree on shared metadata where specified, even without hazard
#'   metadata. The list names determine assignment; the curve's optional
#'   \code{vulnerability_class} field is descriptive. Nothing is inferred from
#'   column names. Supply \code{unit} explicitly for unlabelled intensity data
#'   or if a table operation has stripped the column metadata.
#'   If you change the intensity values to another unit yourself, remove the
#'   old metadata (for example with \code{as.numeric()}) and supply the new unit.
#'
#' @return The exposure object with one numeric column appended, preserving
#'   its class, existing columns, row count, order and any geometry and CRS.
#'   Missing intensities yield missing damage ratios.
#' @seealso \code{\link{damage_curve}}, \code{\link{predict_damage_ratio}},
#'   \code{\link{add_hazard_intensity}}, \code{\link{add_scenario_loss}}
#' @author Martin Haringa
#' @examples
#' portfolio <- data.frame(occupancy = c("residential", "commercial"),
#'                         flood_depth = c(0.5, 1), asset_value = c(1e5, 2e5))
#' curves <- list(
#'   residential = damage_curve(c(0, 1), c(0, 0.25), peril = "flood", unit = "m"),
#'   commercial = damage_curve(c(0, 1), c(0, 0.15), peril = "flood", unit = "m")
#' )
#' portfolio |>
#'   add_damage_ratio(curves, intensity = "flood_depth", by = "occupancy", unit = "m") |>
#'   add_scenario_loss(value = "asset_value")
#' @export
add_damage_ratio <- function(exposure, curve, intensity = "hazard_intensity",
                             output_col = "damage_ratio", unit = NULL, by = NULL) {
  check_damage_exposure(exposure, output_col)
  values <- damage_exposure_column(exposure, intensity, "intensity")
  check_damage_vector(values, intensity)
  check_damage_metadata(unit, "unit")
  hazard <- attr(values, "spatialrisk_hazard_metadata", exact = TRUE)
  if (identical(hazard$data_type, "categorical")) {
    stop("Damage curves require continuous hazard intensities, not categorical hazard data.",
         call. = FALSE)
  }
  if (!is.null(hazard$unit) && !is.null(unit) && hazard$unit != unit) {
    stop("`unit` does not match the extracted hazard unit '", hazard$unit, "'.",
         call. = FALSE)
  }
  if (is.null(unit)) unit <- hazard$unit

  if (is.null(by)) {
    check_damage_curve(curve)
    check_curve_hazard(curve, hazard)
    ratio <- predict_damage_ratio(curve, values, unit)
  } else {
    groups <- damage_exposure_column(exposure, by, "by")
    if (!is.atomic(groups) || !is.null(dim(groups))) {
      stop("`by` must name a column of individual vulnerability classes.", call. = FALSE)
    }
    if (!is.list(curve) || inherits(curve, "damage_curve") || is.data.frame(curve) ||
        !length(curve) || is.null(names(curve)) || anyNA(names(curve)) ||
        any(!nzchar(trimws(names(curve)))) || anyDuplicated(names(curve))) {
      stop("With `by`, `curve` must be a non-empty list with unique, non-blank names.",
           call. = FALSE)
    }
    for (item in curve) check_damage_curve(item)
    for (field in c("peril", "intensity_measure", "unit")) {
      known <- unique(unlist(lapply(curve, `[[`, field), use.names = FALSE))
      if (length(known) > 1L) {
        stop("Curves must agree on ", field, " when specified.", call. = FALSE)
      }
      input <- if (field == "unit") unit else hazard[[field]]
      if (length(known)) check_damage_match(field, known, input)
    }
    labels <- as.character(groups)
    if (anyNA(groups) || any(!nzchar(trimws(labels)))) {
      stop("Missing vulnerability classes in column '", by, "'.", call. = FALSE)
    }
    index <- match(labels, names(curve))
    if (anyNA(index)) {
      unknown <- head(unique(labels[is.na(index)]), 5L)
      stop("No damage curve for vulnerability classes: ", paste(unknown, collapse = ", "),
           ".", call. = FALSE)
    }
    ratio <- rep(NA_real_, length(values))
    # Split once, then evaluate each class as a vector and restore row order.
    rows <- split(seq_along(index), index)
    for (k in names(rows)) {
      i <- rows[[k]]
      ratio[i] <- predict_damage_ratio(curve[[as.integer(k)]], values[i], unit)
    }
  }
  exposure[[output_col]] <- ratio
  exposure
}

#' Add conditional expected scenario loss
#'
#' Calculate conditional expected loss for a given hazard scenario.
#' Multiply the chosen value by the expected damage ratio at the supplied
#' hazard intensity. This is a conditional scenario result, not annual
#' expected loss, event probability, or regulatory capital.
#'
#' @param exposure A data.frame, tibble or \code{sf} object.
#' @param value Name of a real numeric valuation column, for example
#'   \code{"asset_value"} or \code{"sum_insured"}. Non-missing values must be
#'   finite and non-negative.
#' @param damage_ratio Name of a real numeric ratio column. Non-missing
#'   values must lie between zero and one, inclusive.
#' @param output_col Name of the new column. Defaults to \code{"scenario_loss"}.
#'   Existing columns cannot be overwritten.
#'
#' @details For a compatible asset value and physical damage curve, the
#'   result estimates expected physical damage conditional on the given hazard
#'   intensity and valuation. With sum insured it is an estimate on that
#'   valuation basis, not necessarily the expected contractual payout.
#'   No deductibles, limits, exclusions, coinsurance or reinsurance are applied.
#'   Applying financial terms to a mean generally does not give the expected
#'   net loss; this can require the conditional damage distribution. Values
#'   are not converted between currencies or aggregated.
#'
#' @return The exposure object with one numeric output column appended,
#'   preserving its class, attributes, row count, order and any geometry and
#'   CRS. If either input is \code{NA}, the output is \code{NA}, even when
#'   the other input is zero. Infinite and \code{NaN} inputs are rejected.
#' @seealso \code{\link{add_damage_ratio}}, \code{\link{prepare_exposure}}
#' @author Martin Haringa
#' @examples
#' exposure <- data.frame(asset_value = c(1e5, 2e5), damage_ratio = c(0.25, 0.5))
#' add_scenario_loss(exposure, value = "asset_value")
#' @export
add_scenario_loss <- function(exposure, value = "sum_insured", damage_ratio = "damage_ratio",
                              output_col = "scenario_loss") {
  check_damage_exposure(exposure, output_col)
  amount <- damage_exposure_column(exposure, value, "value")
  ratio <- damage_exposure_column(exposure, damage_ratio, "damage_ratio")
  check_damage_vector(amount, value)
  check_damage_vector(ratio, damage_ratio)
  if (any(is.infinite(amount) | is.nan(amount)) || any(amount < 0, na.rm = TRUE)) {
    stop("`", value, "` must contain finite, non-negative values or NA.", call. = FALSE)
  }
  if (any(is.infinite(ratio) | is.nan(ratio)) || any(ratio < 0 | ratio > 1, na.rm = TRUE)) {
    stop("`", damage_ratio, "` must contain finite ratios between zero and one or NA.",
         call. = FALSE)
  }
  exposure[[output_col]] <- as.double(amount) * as.double(ratio)
  exposure
}

check_damage_exposure <- function(exposure, output_col) {
  if (!is.data.frame(exposure)) {
    stop("`exposure` must be a data.frame, tibble or sf object.", call. = FALSE)
  }
  check_output_column(exposure, output_col)
}

damage_exposure_column <- function(exposure, column, argument) {
  check_coordinate_column_name(column, argument)
  if (sum(names(exposure) %in% column) != 1L) {
    stop("`", argument, "` must identify a single exposure column; '", column,
         "' is missing or duplicated.", call. = FALSE)
  }
  exposure[[column]]
}

check_curve_hazard <- function(curve, hazard) {
  for (field in c("peril", "intensity_measure")) {
    check_damage_match(field, curve[[field]], hazard[[field]])
  }
}
