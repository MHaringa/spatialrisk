test_that("a sub-metre radius cannot cover four diagonally separated records", {
  for (r in c(1e-5, .02, 1, 200)) {
    p <- data.frame(x = r * c(0, -.8, .8, -.8, .8),
                    y = r * c(0, -.8, -.8, .8, .8),
                    w = c(0, rep(1e6, 4)))
    # Opposite corners are farther apart than 2r; adjacent corners fit.
    # The origin cannot cover any of the four positive weights.
    z <- indexed_points_in_radius_cpp(0, 0, p$x, p$y, p$w, 1:5, r, r)
    expect_equal(z$ix, 1L)
    fit <- concentration_hotspot(p, "w", radius = r, cell_size = r / 2,
                 grid_spacing = r / 4, lon = "x", lat = "y", crs = 3035,
                 progress = FALSE)
    expect_equal(attr(fit, "refinement_methods"), "pair_intersections")
    expect_equal(fit$hotspots$w_sum, 2e6)
  }
})
