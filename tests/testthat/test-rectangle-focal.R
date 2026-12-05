rectangle_extent_gap <- function(a, b) {
  sqrt(sum(c(max(a[1] - b[2], b[1] - a[2], 0),
             max(a[3] - b[4], b[3] - a[4], 0))^2))
}

rectangle_test_mask <- function(win, offsets) {
  delta <- sweep(offsets, 2, (dim(win) + 1L) / 2, "+")
  hit <- delta[, 1L] > 0 & delta[, 1L] <= nrow(win) &
    delta[, 2L] > 0 & delta[, 2L] <= ncol(win)
  hit[hit] <- !is.na(win[delta[hit, , drop = FALSE]])
  hit
}

test_that("cropped rectangle support is symmetric, closed and never wider", {
  square <- terra::rast(nrow = 20, ncol = 20, xmin = 0, xmax = 20, ymin = 0, ymax = 20)
  offsets <- as.matrix(expand.grid(y = -10:10, x = -10:10))
  for (r in c(0.75, 1, 2, 2.7, sqrt(5), 4.12)) {
    win <- rectangle_focal_window(square, r)
    old <- mw_create(square, r)
    expect_identical(win, win[nrow(win):1L, , drop = FALSE])
    expect_identical(win, win[, ncol(win):1L, drop = FALSE])
    a <- rectangle_test_mask(win, offsets)
    b <- rectangle_test_mask(old, offsets)
    expect_true(all(!a | b))
    if (r == 2) expect_identical(a, b)
    if (r == 2.7) {
      expect_true(rectangle_test_mask(old, rbind(c(0, 4))))
      expect_false(rectangle_test_mask(win, rbind(c(0, 4))))
    }
  }
  axis <- rbind(c(0, 3), c(3, 0), c(2, 2), c(1, 1))
  expect_identical(rectangle_test_mask(rectangle_focal_window(square, 2), axis),
                   rep(TRUE, 4))
  expect_identical(rectangle_test_mask(rectangle_focal_window(square, 2 - 1e-8), axis),
                   c(FALSE, FALSE, TRUE, TRUE))
  expect_true(rectangle_test_mask(rectangle_focal_window(square, sqrt(2)),
                                  rbind(c(2, 2))))
})

test_that("focal sums match direct closed-extent calculations at raster edges", {
  for (shift in c(0, 4.3e6)) {
    grid <- terra::rast(nrow = 6, ncol = 8, xmin = shift, xmax = shift + 10,
                       ymin = shift, ymax = shift + 9)
    cells <- seq_len(terra::ncell(grid))
    boxes <- lapply(cells, function(cell) as.vector(terra::ext(grid, cell)))
    g <- outer(cells, cells, Vectorize(function(i, j) rectangle_extent_gap(boxes[[i]], boxes[[j]])))
    weight <- rep(c(0, NA, 1, 85, 1e7, 0, 2, NA), length.out = length(cells))
    terra::values(grid) <- weight
    for (r in c(0.15, 1.25, 1.5, 1.5 - 1e-6, 1.5 + 1e-6, 3.41)) {
      result <- terra::values(hotspot_focal_sum(grid, rectangle_focal_window(grid, r)),
                              mat = FALSE)
      want <- rowSums((g <= r) * rep(weight, each = length(cells)), na.rm = TRUE)
      result[is.na(result)] <- 0
      expect_equal(result, want)
    }
  }
})

test_that("first-stage rectangle and second-stage point bounds retain exact hits", {
  xy <- data.frame(x = 4300000 + c(0, 199.875, 111.5, 490.3, 900),
                   y = 3200000 + c(0, 0, 80, 410.4, 800),
                   w = c(3.125, 1e8 + 0.125, 11.99, 1.5, 0), ix = 1:5)
  r <- 99.9375
  state <- initialise_terra_hotspot_state(xy, "w", r, 55.25, "x", "y",
                                           3035, 3035, rectangle = TRUE)
  g <- state$raster_geometry
  cells <- seq_len(terra::ncell(state$raster))
  p <- terra::xyFromCell(state$raster, cells)
  b <- cell_point_upper_bounds_cpp(cells, p[, 1L], p[, 2L],
                                   as.integer(state$point_cells$cell),
                                   xy$x, xy$y, xy$w, r,
                                   g$xres, g$yres, g$nrow, g$ncol)
  u <- terra::values(state$focal, mat = FALSE)
  u[is.na(u)] <- 0
  expect_true(all(b <= u + 2e-10 * pmax(1, u)))
  exact <- pair_intersection_best_cpp(xy$x, xy$y, xy$x, xy$y, xy$w, r, r)
  at <- terra::cellFromXY(state$raster, cbind(exact$x, exact$y))
  expect_true(at %in% hotspot_focal_candidates(state, exact$concentration)$cell)
  fit <- concentration_hotspot(xy, "w", radius = r, cell_size = 55.25,
                                lon = "x", lat = "y", crs = 3035,
                                progress = FALSE)
  expect_equal(fit$hotspots$w_sum, exact$concentration)
  expect_identical(attr(fit, "refinement_methods"), "pair_intersections")
})

test_that("classwise rectangle focal values agree with independent cell extents", {
  x <- 125000 + c(0, 2, 9.5, 75.15, 260)
  y <- 450000 + c(0, 4.5, 14, 58.2, 260)
  radius <- c(5, 7, 6, 20, 120)
  w <- c(0, 75, 3, 11, 900001)
  h <- 10
  group <- disk_radius_classes(radius, h)
  ptr <- disk_index_cpp(x, y, radius, w, group)
  rect <- disk_focal_screen(x, y, radius, w, group, h, ptr)
  old <- disk_focal_screen(x, y, radius, w, group, h, ptr, rectangle = FALSE)
  cells <- seq_len(terra::ncell(rect$raster))
  b <- terra::cellFromXY(rect$raster, cbind(x, y))
  reach <- ave(radius, group, FUN = max)
  point_boxes <- lapply(b, function(i) as.vector(terra::ext(rect$raster, i)))
  want <- vapply(cells, function(cell) {
    c <- as.vector(terra::ext(rect$raster, cell))
    sum(w[vapply(point_boxes, rectangle_extent_gap, numeric(1L), b = c) <= reach])
  }, numeric(1L))
  p <- terra::xyFromCell(rect$raster, cells)
  second <- disk_cell_bounds_cpp(ptr, p[, 1L], p[, 2L], h / 2, FALSE)$bounds
  expect_equal(rect$upper, want, tolerance = 1e-9)
  expect_true(all(rect$upper <= old$upper))
  expect_true(all(second <= rect$upper))
  unscreened <- disk_search(x, y, radius, w, h, screening = "none")
  improved <- disk_search(x, y, radius, w, h)
  expect_equal(improved$value, unscreened$value)
})

test_that("a focal screen of one cell retains its own exposure", {
  raster <- terra::rast(nrow = 1, ncol = 1, xmin = 0, xmax = 2,
                        ymin = 0, ymax = 1)
  terra::values(raster) <- 12
  win <- rectangle_focal_window(raster, radius = 5)
  expect_identical(win, matrix(1))
  expect_equal(terra::values(hotspot_focal_sum(raster, win), mat = FALSE), 12)
})

test_that("incremental rectangular focal updates match a complete refresh", {
  r <- terra::rast(nrow = 11, ncol = 15, xmin = 0, xmax = 18, ymin = 0, ymax = 8.25)
  terra::values(r) <- seq_len(terra::ncell(r))
  win <- rectangle_focal_window(r, 2.4)
  was <- hotspot_focal_sum(r, win)
  cell <- 111L
  r[cell] <- 0
  updated <- update_focal(was, r, terra::ext(r, cell), win)
  expect_equal(terra::values(updated), terra::values(hotspot_focal_sum(r, win)))
})
