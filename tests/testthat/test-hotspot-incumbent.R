test_that("point fallback retains the best scored continuous trial", {
  p <- data.frame(
    x = c(7.389, 5.824, 7.046, 4.977, 4.767, 7.104),
    y = c(.210, 4.295, 6.591, 6.235, 4.299, 7.751),
    w = c(8, 9, 7, 6, 2, 3)
  )
  prepared <- prepare_spatialrisk(p, "w", radius = 2, cell_size = 2,
                                  lon = "x", lat = "y", crs = 3035)
  screened <- select_candidates(prepared, grid_spacing = 2,
                                 max_refinement_points = 1, progress = FALSE)
  expect_equal(screened$candidates$threshold, 25)
  result <- optimize_hotspot(screened, progress = FALSE)
  expect_equal(attr(result, "refinement_methods"), "grid")
  expect_equal(result$hotspots$w_sum, 25)
  centre <- result$hotspots
  inside <- (centre$x - p$x)^2 + (centre$y - p$y)^2 <= 4
  expect_equal(sort(result$contributing_points$data_row), which(inside),
               ignore_attr = TRUE)
  expect_equal(sum(p$w[inside]), centre$w_sum)
})

test_that("disk fallback retains its trial without certifying the maximum", {
  p <- data.frame(x = c(.48, .52, 2), y = c(.5, .5, 2), w = c(5, 7, 1))
  sizes <- c(.10, .11, .10)
  result <- concentration_hotspot(p, "w", radius = .2, object_radius = sizes,
                                cell_size = 1, lon = "x", lat = "y", crs = 3035,
                                grid_spacing = 1, max_refinement_points = 1,
                                progress = FALSE)
  expect_equal(attr(result, "refinement_methods"), "grid")
  expect_equal(result$hotspots$w_sum, 12)
  centre <- result$hotspots
  inside <- (centre$x - p$x)^2 + (centre$y - p$y)^2 <= (.2 + sizes)^2
  expect_equal(sort(result$contributing_points$data_row), which(inside),
               ignore_attr = TRUE)
  expect_equal(sum(p$w[inside]), centre$w_sum)
})

test_that("retained centre cells can have generators in other cells", {
  p <- data.frame(x = c(0, 1.8), y = c(0, 0), w = c(5, 6), ix = 1:2)
  state <- initialise_terra_hotspot_state(p, "w", 1, .25, "x", "y", 3035,
                                          3035, rectangle = TRUE)
  y <- sqrt(1 - .9^2)
  optimum <- terra::cellFromXY(state$raster, cbind(.9, y))
  expect_false(optimum %in% state$point_cells$cell)
  xy <- terra::xyFromCell(state$raster, optimum)
  fit <- pair_refine_candidate_cells(data.frame(cell = optimum, x = xy[1],
    y = xy[2]), p, "w", 1, .25, 2, state = state, filter_centres = TRUE,
    global_only = TRUE)
  expect_false(fit$use_grid)
  expect_equal(fit$concentration, 11)
  expect_equal(fit$selected$ix, 1:2)
  expect_equal(fit$y, y)
})
