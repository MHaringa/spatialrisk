#' Construct a piecewise-linear damage curve
#'
#' A damage curve gives the expected fraction of physical damage conditional on
#' a hazard intensity and, where relevant, a peril and vulnerability class.
#' The ratio is neither a probability of damage nor an annual loss measure.
#'
#' @param intensity Real numeric vector of at least two finite, strictly
#'   increasing hazard intensities. Duplicate knots are not allowed.
#' @param damage_ratio Real numeric vector of the same length, containing finite,
#'   non-decreasing expected damage ratios between zero and one (inclusive).
#'   The first ratio need not be zero and the last need not be one.
#' @param peril,unit,intensity_measure,vulnerability_class,source Optional
#'   non-empty character scalars describing the peril, intensity unit and
#'   measure, vulnerability class and provenance, respectively.
#' @param extrapolation Behaviour outside the knot domain: \code{"constant"}
#'   (default) uses the nearest endpoint ratio, \code{"NA"} returns a missing
#'   ratio, and \code{"error"} rejects out-of-domain predictions. Endpoint
#'   extension is a modelling assumption, not a physical claim.
#' @param x,object A \code{damage_curve} object to inspect or plot.
#' @param xlab,ylab Axis labels. The default x label includes the intensity
#'   measure and unit, when known.
#' @param ylim Vertical axis limits, defaulting to zero and one.
#' @param type Plot type passed to base graphics. By default, \code{plot()}
#'   draws both knots and connecting lines; \code{lines()} draws lines only.
#' @param yaxt Y-axis type; use \code{"n"} to suppress the percentage axis.
#' @param yaxs Base graphics y-axis style; defaults to \code{"i"} (no padding).
#' @param row.names Optional row names for the data frame of knots.
#' @param optional Logical; see \code{as.data.frame()}.
#' @param ... Additional base graphics arguments for \code{plot()} and
#'   \code{lines()}, such as \code{xlim}, \code{col} and \code{lwd}.
#'   Unused by the other methods.
#'
#' @details Knots are validated as supplied, without sorting, smoothing or
#'   inferring a peril-specific intensity domain. Plots draw the curve only
#'   within its knot domain; set a common \code{xlim} when comparing curves.
#'
#' @return \code{damage_curve()} returns an S3 list with the \code{intensity}
#'   and \code{damage_ratio} knots, optional metadata fields and extrapolation
#'   policy. \code{summary()} returns metadata, knot count and ranges;
#'   \code{as.data.frame()} returns the two knot columns. \code{print()}
#'   invisibly returns the curve; the graphics methods draw on the current device.
#' @seealso \code{\link{predict_damage_ratio}}, \code{\link{shift_damage_curve}},
#'   \code{\link{add_damage_ratio}}, \code{\link{add_scenario_loss}}
#' @author Martin Haringa
#' @examples
#' flood <- damage_curve(c(0, 0.5, 1, 2), c(0, 0.10, 0.25, 0.50),
#'   peril = "flood", unit = "m", intensity_measure = "depth",
#'   vulnerability_class = "residential", source = "Synthetic illustration")
#' print(flood)
#' summary(flood)
#' as.data.frame(flood)
#' shifted <- shift_damage_curve(flood, 0.3)
#' plot(flood, xlim = range(c(flood$intensity, shifted$intensity)))
#' lines(shifted, col = "steelblue", lty = 2)
#' @export
damage_curve <- function(intensity, damage_ratio, peril = NULL, unit = NULL,
                         intensity_measure = NULL, extrapolation = "constant",
                         vulnerability_class = NULL, source = NULL) {
  check_damage_vector(intensity, "intensity")
  check_damage_vector(damage_ratio, "damage_ratio")
  if (length(intensity) != length(damage_ratio) || length(intensity) < 2L) {
    stop("`intensity` and `damage_ratio` must have equal lengths of at least two.", call. = FALSE)
  }
  if (any(!is.finite(intensity)) || any(!is.finite(damage_ratio))) {
    stop("All curve intensities and damage ratios must be finite and non-missing.", call. = FALSE)
  }
  if (is.unsorted(intensity, strictly = TRUE)) {
    stop("`intensity` must be strictly increasing, without duplicate knots.", call. = FALSE)
  }
  if (any(damage_ratio < 0 | damage_ratio > 1) || is.unsorted(damage_ratio)) {
    stop("`damage_ratio` must be non-decreasing and lie between zero and one.", call. = FALSE)
  }
  if (!is.character(extrapolation) || length(extrapolation) != 1L ||
      !extrapolation %in% c("constant", "NA", "error")) {
    stop("`extrapolation` must be 'constant', 'NA' or 'error'.", call. = FALSE)
  }
  metadata <- list(peril = peril, unit = unit, intensity_measure = intensity_measure,
                   vulnerability_class = vulnerability_class, source = source)
  for (name in names(metadata)) check_damage_metadata(metadata[[name]], name)
  structure(c(list(intensity = as.double(intensity), damage_ratio = as.double(damage_ratio),
                   extrapolation = extrapolation), metadata), class = "damage_curve")
}

#' @rdname damage_curve
#' @export
as.data.frame.damage_curve <- function(x, row.names = NULL, optional = FALSE, ...) {
  as.data.frame(list(intensity = x$intensity, damage_ratio = x$damage_ratio),
                row.names = row.names, optional = optional)
}

#' @rdname damage_curve
#' @export
summary.damage_curve <- function(object, ...) {
  c(object[c("peril", "vulnerability_class", "intensity_measure", "unit", "source",
             "extrapolation")],
    list(n_knots = length(object$intensity), intensity_range = range(object$intensity),
         damage_ratio_range = range(object$damage_ratio)))
}

#' @rdname damage_curve
#' @export
print.damage_curve <- function(x, ...) {
  info <- summary(x)
  cat("<damage_curve>\n")
  for (name in c("peril", "vulnerability_class", "intensity_measure", "unit", "extrapolation")) {
    if (!is.null(info[[name]])) cat("  ", name, ": ", info[[name]], "\n", sep = "")
  }
  cat("  knots: ", info$n_knots, "\n",
      "  intensity range: ", paste(info$intensity_range, collapse = " to "), "\n",
      "  damage ratio range: ", paste(info$damage_ratio_range, collapse = " to "), "\n", sep = "")
  invisible(x)
}

#' @rdname damage_curve
#' @export
plot.damage_curve <- function(x, ..., xlab = damage_axis_label(x),
                              ylab = "Expected damage ratio", ylim = c(0, 1),
                              type = "o", yaxt = "s", yaxs = "i") {
  graphics::plot(x$intensity, x$damage_ratio, xlab = xlab, ylab = ylab,
                 ylim = ylim, type = type, yaxt = "n", yaxs = yaxs, ...)
  if (yaxt != "n") {
    ticks <- graphics::axTicks(2)
    graphics::axis(2, at = ticks, labels = paste0(format(100 * ticks, trim = TRUE), "%"), las = 1)
  }
  invisible(NULL)
}

#' @rdname damage_curve
#' @importFrom graphics lines
#' @export
lines.damage_curve <- function(x, ..., type = "l") {
  graphics::lines(x$intensity, x$damage_ratio, type = type, ...)
  invisible(NULL)
}

damage_axis_label <- function(curve) {
  label <- if (is.null(curve$intensity_measure)) "Hazard intensity" else curve$intensity_measure
  if (is.null(curve$unit)) label else paste0(label, " (", curve$unit, ")")
}

#' Predict expected damage ratios
#'
#' @param curve A \code{damage_curve} object.
#' @param intensity Real numeric vector of hazard intensities. Missing values
#'   (including \code{NaN}) give \code{NA}; infinite values are errors.
#' @param unit Optional intensity unit. If the curve has a unit, both must
#'   agree exactly. No units are inferred or converted.
#'
#' @details Piecewise-linear interpolation reproduces the supplied knot ratios.
#'   Outside the knot domain, the curve's extrapolation policy applies:
#'   use the nearest endpoint, return \code{NA}, or raise an error.
#' @return A numeric vector in input order, with non-missing ratios in [0, 1].
#' @seealso \code{\link{damage_curve}}, \code{\link{add_damage_ratio}}
#' @author Martin Haringa
#' @examples
#' curve <- damage_curve(c(0, 1, 2, 3), c(0, 0.20, 0.50, 0.80), unit = "m")
#' predict_damage_ratio(curve, c(0, 0.5, 1, 1.5, 2), unit = "m")
#' @export
predict_damage_ratio <- function(curve, intensity, unit = NULL) {
  check_damage_curve(curve)
  check_damage_vector(intensity, "intensity")
  check_damage_metadata(unit, "unit")
  check_damage_match("unit", curve$unit, unit)
  if (any(is.infinite(intensity))) stop("`intensity` must not contain infinite values.", call. = FALSE)

  x <- curve$intensity
  y <- curve$damage_ratio
  n <- length(x)
  input <- as.double(intensity)
  outside <- !is.na(input) & (input < x[1L] | input > x[n])
  if (curve$extrapolation == "error" && any(outside)) {
    stop(sum(outside), " intensities fall outside the damage curve domain [",
         x[1L], ", ", x[n], "].", call. = FALSE)
  }
  ratio <- stats::approx(x, y, xout = input, ties = "ordered",
                         rule = if (curve$extrapolation == "constant") 2L else 1L)$y
  # Avoid an overflowing interval width for finite knots of opposite sign.
  wide <- which(is.infinite(diff(x)))
  if (length(wide)) {
    k <- which(!is.na(input) & input > x[wide] & input < x[wide + 1L])
    t <- (input[k] / 2 - x[wide] / 2) / (x[wide + 1L] / 2 - x[wide] / 2)
    ratio[k] <- y[wide] + t * (y[wide + 1L] - y[wide])
  }
  ratio[is.na(input)] <- NA_real_
  names(ratio) <- names(intensity)
  ratio
}

#' Shift, scale or restrict a damage curve
#'
#' @param curve A \code{damage_curve} object.
#' @param shift Finite shift in the curve's intensity units. Positive values
#'   move the curve to the right: the new ratio at \eqn{h} is the old ratio at
#'   \eqn{h - shift}. Negative values shift left; no knots are truncated.
#' @param factor Finite, non-negative multiplier applied to the damage ratios.
#' @param cap Maximum scaled ratio, between zero and one. The scaled curve
#'   equals \code{min(cap, factor * ratio)} at each intensity.
#' @param min_ratio,max_ratio Finite bounds satisfying
#'   \code{0 <= min_ratio <= max_ratio <= 1}. A positive minimum can imply
#'   damage even at zero hazard intensity.
#' @details Scaling and restriction insert knots at bound crossings, retaining
#'   the original intensity domain and the piecewise-linear prediction between
#'   knots. Shift changes the domain but not the ratios. These are modelling
#'   assumptions, not empirically validated effects of prevention measures.
#'   No physical domain is imposed by peril. Operations are applied in the
#'   order called when piped together.
#' @return A new \code{damage_curve} with the original metadata and extrapolation
#'   policy. The supplied curve is not modified.
#' @seealso \code{\link{damage_curve}}, \code{\link{predict_damage_ratio}}
#' @author Martin Haringa
#' @examples
#' flood <- damage_curve(c(0, 1, 2), c(0, 0.25, 0.75), unit = "m")
#' alternative <- flood |>
#'   shift_damage_curve(shift = 0.30) |>
#'   scale_damage_curve(factor = 0.80) |>
#'   restrict_damage_curve(max_ratio = 0.50)
#' predict_damage_ratio(alternative, c(0.3, 1.3, 2.3))
#' @export
shift_damage_curve <- function(curve, shift) {
  check_damage_curve(curve)
  check_damage_scalar(shift, "shift")
  rebuild_damage_curve(curve, curve$intensity + shift, curve$damage_ratio)
}

#' @rdname shift_damage_curve
#' @export
scale_damage_curve <- function(curve, factor, cap = 1) {
  check_damage_curve(curve)
  check_damage_scalar(factor, "factor")
  check_damage_scalar(cap, "cap")
  if (factor < 0) stop("`factor` must be non-negative.", call. = FALSE)
  if (cap < 0 || cap > 1) stop("`cap` must lie between zero and one.", call. = FALSE)
  bound_damage_curve(curve, factor, 0, cap)
}

#' @rdname shift_damage_curve
#' @export
restrict_damage_curve <- function(curve, min_ratio = 0, max_ratio = 1) {
  check_damage_curve(curve)
  check_damage_scalar(min_ratio, "min_ratio")
  check_damage_scalar(max_ratio, "max_ratio")
  if (min_ratio < 0 || min_ratio > max_ratio || max_ratio > 1) {
    stop("Bounds must satisfy 0 <= `min_ratio` <= `max_ratio` <= 1.", call. = FALSE)
  }
  bound_damage_curve(curve, 1, min_ratio, max_ratio)
}

bound_damage_curve <- function(curve, factor, lower, upper) {
  x <- curve$intensity
  y <- curve$damage_ratio
  scaled <- factor * y
  ratio <- pmax(lower, pmin(upper, scaled))
  if (factor > 0 && lower < upper) {
    for (bound in c(lower, upper)) {
      # Insert the breakpoint in the original linear segment before clipping.
      k <- which(scaled[-length(y)] < bound & scaled[-1L] > bound)
      if (!length(k)) next
      t <- (bound - scaled[k]) / (scaled[k + 1L] - scaled[k])
      left <- x[k]
      right <- x[k + 1L]
      width <- right - left
      cross <- if (!is.finite(width)) (1 - t) * left + t * right else
        if (t <= 0.5) left + t * width else right - (1 - t) * width
      if (!(left < cross && cross < right) || cross %in% x) {
        stop("A bound crossing cannot be represented as a distinct intensity knot at this precision.",
             call. = FALSE)
      }
      ratio <- append(ratio, bound)
      # Keep the original knots indexed by k until all crossings are found.
      x <- append(x, cross)
    }
  }
  order <- order(x)
  rebuild_damage_curve(curve, x[order], ratio[order])
}

rebuild_damage_curve <- function(curve, intensity, damage_ratio) {
  curve$intensity <- intensity
  curve$damage_ratio <- damage_ratio
  do.call(damage_curve, unclass(curve))
}

check_damage_curve <- function(curve) {
  if (!inherits(curve, "damage_curve")) {
    stop("`curve` must be created with damage_curve().", call. = FALSE)
  }
}

check_damage_vector <- function(x, name) {
  if (!is.numeric(x) || is.complex(x) || !is.null(dim(x))) {
    stop("`", name, "` must be a real numeric vector.", call. = FALSE)
  }
}

check_damage_scalar <- function(x, name) {
  check_damage_vector(x, name)
  if (length(x) != 1L || !is.finite(x)) {
    stop("`", name, "` must be a finite numeric scalar.", call. = FALSE)
  }
}

check_damage_metadata <- function(x, name) {
  if (!is.null(x) && (!is.character(x) || length(x) != 1L || is.na(x) ||
                       !is.null(dim(x)) || !nzchar(trimws(x)))) {
    stop("`", name, "` must be NULL or a non-empty character scalar.", call. = FALSE)
  }
}

check_damage_match <- function(name, curve, input) {
  if (!is.null(curve) && !is.null(input) && curve != input) {
    stop("Damage curve ", name, " '", curve, "' does not match input ", name, " '", input, "'.",
         call. = FALSE)
  }
}
