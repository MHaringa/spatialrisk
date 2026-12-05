bounded_fixture <- function() data.frame(x = c(0, 2, 10), y = 0, w = c(8, 9, 7))

bounded_fit <- function(p = bounded_fixture(), ...) {
  concentration_hotspot(p, "w", radius = 1, cell_size = 1,
    lon = "x", lat = "y", crs = 3035, progress = FALSE, ...)
}

test_that("a verified interval can close without the continuous sweep", {
  old <- options(spatialrisk.verified.trace = TRUE)
  on.exit(options(old))
  f <- bounded_fit(max_relative_gap = .01)
  expect_s3_class(f, "hotspot")
  expect_named(f, c("hotspots", "contributing_points"))
  expect_equal(f$hotspots$w_sum, 17)
  expect_equal(f$contributing_points$data_row, 1:2)
  expect_equal(attr(f, "optimization"), list(upper_bound = 17,
    relative_gap = 0, termination = "exact"))
  h <- attr(f, "profile")
  expect_false("legacy" %in% h$stage)
  expect_true(all(diff(h$lower) >= 0 & diff(h$upper) <= 0))
  expect_output(print(f), "Exact objective value")
  expect_equal(bounded_fit(method = "grid", max_relative_gap = .01)$hotspots$w_sum, 17)
})

test_that("time-limited results retain valid values and report unmet accuracy", {
  f <- bounded_fit(max_relative_gap = .01, time_limit = 0)
  opt <- attr(f, "optimization")
  expect_equal(f$hotspots$w_sum, 9)
  expect_equal(f$contributing_points$data_row, 2L)
  expect_equal(opt$upper_bound, 24)
  expect_true(opt$relative_gap >= (17 - 9) / 17)
  expect_equal(opt$termination, "time")
  expect_output(print(f), "Time limit reached")
  expect_null(attr(f, "profile"))
  expect_equal(attr(bounded_fit(transform(bounded_fixture(), w = 0), time_limit = 0),
                    "optimization")$relative_gap, 0)
  expect_error(bounded_fit(bounded_fixture()[FALSE, ], time_limit = 0), "at least one")
  expect_error(bounded_fit(transform(bounded_fixture(), w = -w), time_limit = 0),
               "non-negative")
  expect_error(bounded_fit(max_relative_gap = 1.01), "max_relative_gap")
  expect_error(bounded_fit(time_limit = -1), "time_limit")
  expect_error(bounded_fit(n_hotspots = 2, time_limit = 0), "one hotspot")
})

test_that("control defaults preserve the existing output and projected sf survives", {
  # Terra rasters carry different external pointers on separate runs.
  expect_equal(bounded_fit(), bounded_fit(max_relative_gap = 0, time_limit = Inf))
  p <- sf::st_as_sf(bounded_fixture(), coords = c("x", "y"), crs = 3035)
  f <- bounded_fit(p, object_radius = c(0, 0, 40), time_limit = 1)
  expect_s3_class(f$hotspots, "sf")
  expect_s3_class(f$contributing_points, "sf")
  expect_identical(sf::st_crs(f$hotspots), sf::st_crs(p))
  expect_equal(f$hotspots$w_sum, 24)
  expect_equal(f$contributing_points$data_row, 1:3)
})

test_that("only verified membership can increase the achievable value", {
  x <- c(2^30, 2^30 + 400 + 1e-6)
  y <- c(0, 0)
  w <- c(1e6, 6e6)
  domain <- hotspot_verified_domain_cpp(x, y, c(0, 0), w, 200)
  z <- hotspot_verified_trials_cpp(mean(x), 0, x, y, domain$rlo, w)
  expect_equal(z$lower, 0)
  expect_length(z$rows, 0)
  f <- concentration_hotspot(data.frame(x, y, w), "w", radius = 200,
     lon = "x", lat = "y", crs = 3035, max_relative_gap = .01, progress = FALSE)
  expect_equal(f$hotspots$w_sum, 6e6)
  expect_gte(attr(f, "optimization")$upper_bound, 6e6)
  expect_true(is.na(hotspot_verified_gap_cpp(7, 6)))
  expect_true(is.na(hotspot_verified_gap_cpp(7, Inf)))
  expect_warning(upper <- hotspot_verified_bound_update(6, lower = 7, previous = 9),
                 "below")
  expect_equal(upper, 9)
})

test_that("large-radius and interrupted bounds keep whole-domain coverage", {
  x <- c(0, 2, 1e8)
  y <- c(0, 0, 0)
  w <- c(2, 5, 1)
  z <- hotspot_verified_domain_cpp(x, y, c(0, 0, 1e8), w, 1)
  expect_null(hotspot_verified_edges(z, 1))
  f <- bounded_fit(data.frame(x, y, w), object_radius = c(0, 0, 1e8),
                   time_limit = 0)
  expect_equal(attr(f, "optimization")$upper_bound, 8)
  expect_length(hotspot_verified_focal_cpp(c(-10, 10), c(-10, 10),
    x[1:2], y[1:2], c(1, 1), w[1:2], c(1L, 1L), 0), 0)
  expect_true(all(is.na(hotspot_verified_cells_cpp(1L, c(-10, 10),
    c(-10, 10), x[1:2], y[1:2], c(1, 1), w[1:2], 0))))
})

test_that("sums and reported gaps are rounded in conservative directions", {
  x <- rep(0, 3)
  w <- c(2^53, 1, 1)
  d <- hotspot_verified_domain_cpp(x, x, x, w, 1)
  f <- hotspot_verified_trials_cpp(0, 0, x, x, d$rlo, w)
  expect_true(f$lower <= 2^53 + 2 && d$total >= 2^53 + 2)
  expect_true(hotspot_verified_gap_cpp(99, 100) >= .01)
  p <- data.frame(x = c(0, 2), y = 0, w = rep(.Machine$double.xmax, 2))
  f <- bounded_fit(p, time_limit = 0)
  expect_true(is.na(attr(f, "optimization")$upper_bound))
  expect_output(print(f), "Unavailable")
})
