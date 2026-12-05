test_that("damage curves validate the supplied knots and metadata", {
  curve <- damage_curve(c(-1, 1, 2), c(0.1, 0.1, 0.8), peril = "flood", unit = "m",
                        intensity_measure = "depth", vulnerability_class = "office",
                        source = "Synthetic curve")
  expect_s3_class(curve, "damage_curve")
  expect_identical(as.data.frame(curve),
    data.frame(intensity = c(-1, 1, 2), damage_ratio = c(0.1, 0.1, 0.8)))
  expect_identical(summary(curve)$n_knots, 3L)
  expect_identical(summary(curve)$intensity_range, c(-1, 2))
  expect_identical(summary(curve)$damage_ratio_range, c(0.1, 0.8))
  expect_identical(summary(curve)$source, "Synthetic curve")
  expect_output(out <- withVisible(print(curve)), "vulnerability_class: office")
  expect_false(out$visible)
  expect_identical(out$value, curve)

  for (x in list("1", 1 + 1i, matrix(1:3), list(1, 2, 3))) {
    expect_error(damage_curve(x, c(0, 0.1, 1)), "numeric vector")
  }
  expect_error(damage_curve(1, 0.2), "at least two")
  expect_error(damage_curve(1:2, 0.2), "equal lengths")
  for (bad in list(NA_real_, NaN, Inf, -Inf)) {
    expect_error(damage_curve(c(0, bad), c(0, 0.2)), "finite")
    expect_error(damage_curve(c(0, 1), c(0, bad)), "finite")
  }
  expect_error(damage_curve(c(0, 0), c(0, 1)), "strictly increasing")
  expect_error(damage_curve(c(1, 0), c(0, 1)), "strictly increasing")
  for (y in list(c(-0.1, 0.4), c(0.4, 1.1), c(0.7, 0.6))) {
    expect_error(damage_curve(0:1, y), "non-decreasing.*between")
  }
  for (field in c("peril", "unit", "intensity_measure", "vulnerability_class", "source")) {
    for (bad in list("", " ", NA_character_, 1, c("one", "two"))) {
      args <- list(intensity = 0:1, damage_ratio = c(0, 1))
      args[[field]] <- bad
      expect_error(do.call(damage_curve, args), field)
    }
  }
  for (bad in list(NULL, NA, "linear", c("NA", "error"))) {
    expect_error(damage_curve(0:1, c(0, 1), extrapolation = bad), "extrapolation")
  }
})

test_that("prediction is vectorised, exact at knots and explicit outside the domain", {
  curve <- damage_curve(0:3, c(0.1, 0.2, 0.5, 0.8), unit = "m")
  expect_identical(predict_damage_ratio(curve, 0:3), curve$damage_ratio)
  expect_equal(predict_damage_ratio(curve, c(2, 1.5, 0.5, 0), unit = "m"),
               c(0.5, 0.35, 0.15, 0.1))
  expect_identical(predict_damage_ratio(curve, c(above = 4, below = -1)),
                   c(above = 0.8, below = 0.1))
  expect_identical(predict_damage_ratio(curve, c(NA_real_, NaN)), rep(NA_real_, 2))
  expect_identical(predict_damage_ratio(curve, numeric()), numeric())
  expect_error(predict_damage_ratio(curve, c(0, Inf)), "infinite")
  expect_error(predict_damage_ratio(curve, "1"), "numeric vector")
  expect_error(predict_damage_ratio(curve, 1, unit = "mm"), "unit.*does not match")
  expect_equal(predict_damage_ratio(damage_curve(0:1, c(0, 1)), 0.5, unit = "mm"), 0.5)
  for (policy in c("NA", "error")) {
    alternative <- damage_curve(0:1, c(0, 1), extrapolation = policy)
    expect_identical(predict_damage_ratio(alternative, c(1, NA, 0)), c(1, NA, 0))
    if (policy == "error") {
      expect_error(predict_damage_ratio(alternative, c(-1, 0, 1, 2)), "2 intensities.*outside")
    } else {
      expect_identical(predict_damage_ratio(alternative, c(-1, 0, 1, 2)), c(NA, 0, 1, NA))
    }
  }
  wide <- damage_curve(c(-1.5e308, 1.5e308), c(0, 1))
  expect_equal(predict_damage_ratio(wide, c(-1.5e308, -7.5e307, 0, 7.5e307, 1.5e308)),
               seq(0, 1, by = 0.25))
})

test_that("curves shift horizontally without truncation and preserve metadata", {
  curve <- damage_curve(c(0, 1, 3), c(0, 0.4, 0.9), peril = "flood", unit = "m",
                        intensity_measure = "depth", extrapolation = "NA",
                        vulnerability_class = "office", source = "Synthetic")
  original <- curve
  for (shift in c(-0.3, 0, 0.3)) {
    shifted <- shift_damage_curve(curve, shift)
    expect_s3_class(shifted, "damage_curve")
    expect_equal(shifted$intensity, curve$intensity + shift)
    expect_identical(shifted$damage_ratio, curve$damage_ratio)
    expect_identical(summary(shifted)[1:6], summary(curve)[1:6])
    expect_equal(predict_damage_ratio(shifted, c(0.5, 1.5) + shift),
                 predict_damage_ratio(curve, c(0.5, 1.5)))
  }
  expect_identical(curve, original)
  expect_identical(shift_damage_curve(curve, 0), original)
  for (bad in list(NA, Inf, c(0, 1), "0.3", 1 + 1i)) {
    expect_error(shift_damage_curve(curve, bad), "shift")
  }
  expect_error(shift_damage_curve(curve, 1e308), "strictly increasing")
})

test_that("scaling and clipping reproduce the formula between original knots", {
  curve <- damage_curve(c(0, 1, 3), c(0.1, 0.5, 0.9), peril = "flood", unit = "m",
                        extrapolation = "constant")
  original <- curve
  x <- seq(-1, 4, length.out = 1001)
  y <- predict_damage_ratio(curve, x)
  scaled <- scale_damage_curve(curve, 1.5, cap = 0.6)
  expect_equal(scaled$intensity, c(0, 0.75, 1, 3))
  expect_equal(predict_damage_ratio(scaled, x), pmin(0.6, 1.5 * y), tolerance = 1e-13)
  expect_equal(predict_damage_ratio(scale_damage_curve(curve, 0.8), x), 0.8 * y)
  expect_equal(predict_damage_ratio(scale_damage_curve(curve, 0), x), rep(0, length(x)))
  expect_equal(predict_damage_ratio(scale_damage_curve(curve, 2, cap = 0), x), rep(0, length(x)))
  restricted <- restrict_damage_curve(curve, 0.2, 0.7)
  expect_equal(restricted$intensity, c(0, 0.25, 1, 2, 3))
  expect_equal(predict_damage_ratio(restricted, x), pmax(0.2, pmin(0.7, y)), tolerance = 1e-13)
  expect_equal(predict_damage_ratio(restrict_damage_curve(curve, 0.4, 0.4), x), rep(0.4, length(x)))
  expect_identical(restrict_damage_curve(curve), curve)
  expect_identical(restrict_damage_curve(curve, 0.1, 0.5)$intensity, curve$intensity)
  expect_equal(restrict_damage_curve(damage_curve(c(0, 2), c(0, 1)), 0.25, 0.75)$intensity,
               c(0, 0.5, 1.5, 2))
  wide <- restrict_damage_curve(damage_curve(c(-1.5e308, 1.5e308), 0:1), 0.25, 0.75)
  expect_equal(predict_damage_ratio(wide, c(-1.25e308, 0, 1.25e308)), c(0.25, 0.5, 0.75))
  for (out in list(scaled, restricted)) {
    expect_s3_class(out, "damage_curve")
    expect_equal(range(out$intensity), range(curve$intensity))
    expect_true(all(diff(out$damage_ratio) >= 0))
    expect_identical(summary(out)[1:6], summary(curve)[1:6])
  }
  chain <- curve |> shift_damage_curve(0.3) |> scale_damage_curve(0.8) |>
    restrict_damage_curve(0.15, 0.6)
  expect_equal(predict_damage_ratio(chain, x + 0.3), pmax(0.15, pmin(0.6, 0.8 * y)))
  expect_identical(curve, original)
  for (bad in list(-1, Inf, NA, c(1, 2), "2")) {
    expect_error(scale_damage_curve(curve, bad), "factor")
  }
  for (bad in c(-0.1, 1.1, Inf)) expect_error(scale_damage_curve(curve, 2, bad), "cap")
  expect_error(restrict_damage_curve(curve, 0.5, 0.4), "Bounds")
  expect_error(restrict_damage_curve(curve, -1), "Bounds")
  expect_error(restrict_damage_curve(curve, max_ratio = Inf), "max_ratio")
})

test_that("damage curves plot and overlay with a consistent default ratio axis", {
  file <- tempfile(fileext = ".pdf")
  grDevices::pdf(file)
  on.exit({ grDevices::dev.off(); unlink(file) }, add = TRUE)
  curve <- damage_curve(0:2, c(0.1, 0.3, 0.7), intensity_measure = "Depth", unit = "m")
  expect_no_error(plot(curve, xlim = c(0, 3)))
  expect_equal(graphics::par("usr")[3:4], c(0, 1))
  expect_no_error(lines(shift_damage_curve(curve, 0.3), col = "blue", lwd = 2))
  expect_no_error(plot(curve, yaxt = "n", ylim = c(0, 0.8), type = "p", yaxs = "r"))
})
