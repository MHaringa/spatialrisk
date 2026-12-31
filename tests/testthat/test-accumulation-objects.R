enumerate_object_disks <- function(x, y, radii, weights) {
  p <- cbind(x - x[1L], y - y[1L])
  candidates <- p
  for (i in seq_along(x)[-length(x)]) for (j in seq.int(i + 1L, length(x))) {
    delta <- p[j, ] - p[i, ]
    d <- sqrt(sum(delta^2))
    a <- radii[i]
    b <- radii[j]
    if (d == 0 || d > a + b || d < abs(a - b)) next
    along <- (a^2 - b^2 + d^2) / (2 * d)
    large <- sqrt(max(0, a^2 - along^2))
    mid <- p[i, ] + along * delta / d
    perpendicular <- large * c(-delta[2L], delta[1L]) / d
    candidates <- rbind(candidates, mid + perpendicular, mid - perpendicular)
  }
  max(apply(candidates, 1, function(at) {
    distance <- sqrt(rowSums(sweep(p, 2L, at)^2))
    sum(weights[distance <= radii + 1e-8])
  }))
}

object_points <- function(x, y, weight, crs = 28992) {
  sf::st_as_sf(data.frame(x, y, weight, record = seq_along(x)),
               coords = c("x", "y"), crs = crs)
}

object_polygons <- function(wkt, weight = seq_along(wkt)) {
  sf::st_sf(weight = weight, record = seq_along(wkt), geometry = sf::st_as_sfc(wkt, crs = 28992))
}

test_that("zero radii preserve boundary convention and existing results", {
  p <- object_points(c(125000, 125009, 125030), rep(450000, 3), c(5, 6, 2))
  at <- p[1, ]
  a <- radius_sum(at, p, "weight", radius = 9, progress = FALSE)
  expect_equal(a$radius_sum, 5)
  expect_identical(a, radius_sum(at, p, "weight", radius = 9, object_radius = NULL,
                                  progress = FALSE))
  expect_identical(a, radius_sum(at, p, "weight", radius = 9, object_radius = c(0, 0, 0),
                                  progress = FALSE))
  a <- concentration_hotspot(p, "weight", radius = 9, cell_size = 5, progress = FALSE)
  for (s in list(NULL, 0, rep(0, 3))) {
    b <- concentration_hotspot(p, "weight", radius = 9, cell_size = 5, object_radius = s,
                               progress = FALSE)
    expect_equal(b, a)
  }
  disk <- concentration_hotspot(p, "weight", radius = 7, object_radius = 2,
                                progress = FALSE)
  expect_equal(disk$hotspots$weight_sum, a$hotspots$weight_sum)
  expect_equal(attr(disk, "radius"), 7)
  expect_equal(sf::st_crs(disk$hotspots), sf::st_crs(p))
  expect_equal(disk$contributing_points$object_radius, c(2, 2))
  expect_equal(radius_sum(at, p, "weight", radius = 7, object_radius = 2,
                          progress = FALSE)$radius_sum, 11)
})

test_that("analytic configurations include closed tangencies and nested disks", {
  cases <- list(
    list(x = 0, y = 0, r = 9, w = 3, best = 3),
    list(x = c(0, 20), y = c(0, 0), r = c(8, 11), w = c(2, 3), best = 3),
    list(x = c(0, 19), y = c(0, 0), r = c(8, 11), w = c(2, 3), best = 5),
    list(x = c(0, 3), y = c(0, 0), r = c(8, 11), w = c(2, 3), best = 5),
    list(x = c(0, 0, 0), y = c(0, 0, 0), r = c(8, 8, 11),
         w = c(9, 2, 1), best = 12),
    list(x = c(0, 200, 202), y = c(0, 0, 0), r = c(210, 8, 7),
         w = c(1e9, 0, 1), best = 1e9 + 1),
    list(x = c(0, 10, 4), y = c(0, 0, 4), r = c(8, 5, 7),
         w = rep(0, 3), best = 0))
  for (a in cases) {
    for (mode in c("none", "maximum", "classes", "both")) {
      hit <- disk_search(a$x + 125000, a$y + 450000, a$r, a$w, 8,
                         screening = mode)
      expect_equal(hit$value, a$best)
    }
  }
  p <- object_points(c(125000, 125019), rep(450000, 2), c(2, 3))
  fit <- concentration_hotspot(p, "weight", object_radius = c(3, 6),
                                radius = 5, cell_size = 5, progress = FALSE)
  expect_equal(fit$hotspots$weight_sum, 5)
  expect_true(all(fit$contributing_points$distance_m > attr(fit, "radius")))
  expect_equal(radius_sum(fit$hotspots, p, "weight", object_radius = c(3, 6),
                          radius = 5, progress = FALSE)$radius_sum, 5)
})

test_that("four variable-radius searches match independent full enumeration", {
  for (seed in seq_len(24)) {
    set.seed(seed)
    x <- runif(22, 125000, 125175)
    y <- runif(22, 450000, 450220)
    r <- sample(c(2, 8, 15, 44), length(x), TRUE)
    w <- sample(c(0:50, 100000), length(x), TRUE)
    expected <- enumerate_object_disks(x, y, r, w)
    for (mode in c("none", "maximum", "classes", "both")) {
      result <- disk_search(x, y, r, w, size = 12, screening = mode)
      expect_equal(result$value, expected, info = paste(seed, mode))
    }
    for (method in c("observed", "grid"))
      expect_lte(disk_search(x, y, r, w, size = 12, method = method, spacing = 5)$value,
                 expected)
  }
})

test_that("both cell bounds include possible contributors outside the centre cell", {
  x <- c(0, 8, 34, 88)
  y <- c(0, 9, 0, 0)
  r <- c(4, 5, 39, 3)
  w <- c(4, 7, 100, 1)
  group <- disk_radius_classes(r, 10)
  idx <- disk_index_cpp(x, y, r, w, group)
  f <- disk_focal_screen(x, y, r, w, group, 10, idx)
  xy <- terra::xyFromCell(f$raster, seq_len(terra::ncell(f$raster)))
  exact <- disk_cell_bounds_cpp(idx, xy[, 1], xy[, 2], 5, TRUE)
  local <- function(cx, cy) {
    delta_x <- pmax(abs(cx - x) - 5, 0)
    delta_y <- pmax(abs(cy - y) - 5, 0)
    sum(w[delta_x^2 + delta_y^2 <= r^2])
  }
  v <- mapply(local, xy[, 1], xy[, 2])
  expect_equal(exact$bounds, v, tolerance = 1e-9)
  expect_true(all(f$upper >= v))
  expect_gte(v[terra::cellFromXY(f$raster, matrix(c(1, 1), nrow = 1L))], 104)
  expect_equal(sort(exact$anchors), seq_along(x))
})

test_that("planar disk inputs preserve attributes, units and method flags", {
  p <- object_points(c(1000000, 1000015, 1000100), rep(200000, 3), c(2, 3, 5), 2263)
  p$s <- c(1, 2, 0)
  fit <- concentration_hotspot(p, "weight", radius = 3, object_radius = "s",
                              cell_size = 3, progress = FALSE)
  expect_equal(sf::st_crs(p), sf::st_crs(fit$hotspots))
  expect_equal(fit$hotspots$weight_sum, 5)
  expect_equal(fit$contributing_points$s, p$s[fit$contributing_points$data_row])
  expect_equal(radius_sum(fit$hotspots, p, "weight", radius = 3, object_radius = "s",
                          progress = FALSE)$radius_sum, fit$hotspots$weight_sum)
  grid <- concentration_hotspot(p, "weight", radius = 3, object_radius = "s",
                               cell_size = 3, max_refinement_points = 1, progress = FALSE)
  expect_equal(attr(grid, "refinement_methods"), "grid")
  expect_lte(grid$hotspots$weight_sum, fit$hotspots$weight_sum)
  geographic <- sf::st_transform(p, 4326)
  expect_error(concentration_hotspot(geographic, "weight", object_radius = "s"),
               "projected")
  result <- concentration_hotspot(geographic, "weight", radius = 3, object_radius = "s",
                                  crs_metric = 2263, progress = FALSE)
  expect_equal(result$hotspots$weight_sum, fit$hotspots$weight_sum)
  expect_equal(sf::st_crs(result$hotspots)$epsg, 4326)
  for (r in list(NA_real_, Inf, -1, c(0, 4), "absent"))
    expect_error(concentration_hotspot(p, "weight", object_radius = r), "object_radius")
  expect_error(radius_sum(p, sf::st_set_crs(p, NA), "weight", object_radius = "s"),
               "CRS")
  expect_error(radius_sum(geographic, geographic, "weight", object_radius = "s"),
               "planar CRS")
  line <- sf::st_sf(weight = 1, geometry = sf::st_as_sfc("LINESTRING (0 0, 1 1)", crs = 28992))
  expect_error(radius_sum(p, line, "weight"), "POLYGON")
})

test_that("polygon_to_disk encloses every vertex, preserving CRS and attributes", {
  skip_if(utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") < 0)
  p <- object_polygons(c(
    "POLYGON ((0 0, 4 0, 4 2, 0 2, 0 0))",
    "POLYGON ((10 0, 14 0, 10 3, 10 0))",
    "POLYGON ((20 0, 24 0, 24 1, 21 1, 21 4, 20 4, 20 0))",
    "POLYGON ((30 0, 36 0, 36 6, 30 6, 30 0), (31 1, 35 1, 35 5, 31 5, 31 1))",
    "MULTIPOLYGON (((40 0, 41 0, 41 1, 40 1, 40 0)), ((50 0, 51 0, 51 1, 50 1, 50 0)))",
    "POLYGON ((100000 400000, 100000.01 400000, 100000.01 400000.04, 100000 400000))",
    "POLYGON ((200000 400000, 202000 400000, 202000 402000, 200000 402000, 200000 400000))"
  ))
  d <- spatialrisk::polygon_to_disk(p, output = "sf", progress = FALSE)
  expect_true(all(sf::st_geometry_type(d) == "POINT"))
  expect_equal(nrow(d), nrow(p))
  expect_equal(sf::st_crs(d), sf::st_crs(p))
  expect_equal(d$record, p$record)
  expect_equal(d$weight, p$weight)
  expect_equal(d$object_radius[1:2], c(sqrt(5), 2.5), tolerance = 1e-9)
  expect_equal(d$object_radius[7], sqrt(2) * 1000, tolerance = 1e-8)
  for (i in seq_len(nrow(p))) {
    v <- sf::st_coordinates(sf::st_geometry(p)[i])[, 1:2]
    centre <- sf::st_coordinates(d)[i, ]
    expect_lte(max(sqrt(rowSums(sweep(v, 2L, centre)^2))), d$object_radius[i])
  }
  expect_length(sf::st_covered_by(d[4, ], p[4, ])[[1]], 0)
  expect_error(polygon_to_disk(object_polygons("POLYGON EMPTY")), "non-empty")
  expect_error(polygon_to_disk(object_polygons(
    "POLYGON ((0 0, 4 4, 4 0, 0 4, 0 0))")), "valid")
  expect_error(polygon_to_disk(sf::st_set_crs(p, NA)), "CRS")
  expect_error(polygon_to_disk(sf::st_set_crs(sf::st_set_crs(p, NA), 4326)),
               "projected")
})

test_that("polygon distance is exact and multipart objects contribute once", {
  polygons <- object_polygons(c(
    "POLYGON ((-1 -1, 1 -1, 1 1, -1 1, -1 -1))",
    "POLYGON ((2 -1, 11 -1, 11 1, 2 1, 2 -1))",
    "POLYGON ((20 20, 21 20, 21 21, 20 21, 20 20))",
    "POLYGON ((-9 -9, 9 -9, 9 9, -9 9, -9 -9), (-4 -4, 4 -4, 4 4, -4 4, -4 -4))",
    "MULTIPOLYGON (((1 0, 2 0, 2 1, 1 1, 1 0)), ((-2 0, -1 0, -1 1, -2 1, -2 0)))"
  ), c(1, 2, 4, 8, 16))
  at <- object_points(c(0, 7, 21), c(0, 0, 21), c(1, 1, 1))
  actual <- radius_sum(at, polygons, "weight", radius = 2, progress = FALSE)
  distances <- units::drop_units(sf::st_distance(at, polygons))
  expect_equal(actual$radius_sum, as.vector((distances <= 2) %*% polygons$weight))
  expect_equal(actual$radius_sum, c(19, 10, 4))
  expect_equal(sf::st_geometry(actual), sf::st_geometry(at))
  expect_error(radius_sum(at, polygons, "weight", object_radius = 0), "polygon")
  expect_error(concentration_hotspot(polygons, "weight"), "polygon_to_disk")
})

test_that("polygon bounds can coincide or leave a genuine gap", {
  skip_if(utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") < 0)
  p <- object_polygons(c("POLYGON ((-10 -1, 10 -1, 10 1, -10 1, -10 -1))",
                         "POLYGON ((-10 5, 10 5, 10 7, -10 7, -10 5))"), c(5, 11))
  pts <- suppressWarnings(sf::st_point_on_surface(p))
  disks <- polygon_to_disk(p, output = "sf", progress = FALSE)
  for (r in c(1, 4)) {
    a <- concentration_hotspot(pts, "weight", radius = r, cell_size = r / 2,
                               grid_spacing = r / 2, progress = FALSE)
    b <- concentration_hotspot(disks, "weight", radius = r, object_radius = "object_radius",
                               progress = FALSE)
    feasible <- radius_sum(rbind(a$hotspots, b$hotspots), p, "weight", radius = r,
                           progress = FALSE)$radius_sum
    expected <- if (r == 1) 11 else 16
    expect_equal(max(feasible), expected)
    expect_equal(b$hotspots$weight_sum, 16)
    expect_lte(a$hotspots$weight_sum, expected)
  }
})
