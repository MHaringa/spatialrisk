sf_crs_example <- function(crs = 28992) {
  sf::st_as_sf(data.frame(
    x = c(230000, 230003, 230006, 231000),
    y = c(580000, 580004, 580008, 581000),
    amount = c(4, 3, 2, 1), record = letters[1:4]
  ), coords = c("x", "y"), crs = crs)
}

test_that("projected distances are directly Euclidean with the legacy open boundary", {
  points <- sf_crs_example()
  df <- sf::st_drop_geometry(points)
  xy <- sf::st_coordinates(points)
  df$x <- xy[, 1]
  df$y <- xy[, 2]
  expected <- c(0, 5)
  actual <- points_within_radius(df, 230000, 580000, lon = "x", lat = "y",
    crs = 28992, radius = 10)
  expect_identical(actual$distance_m, expected)
  expect_identical(actual$record, c("a", "b"))
  selected <- points_within_radius(points, 230000, 580000, radius = 10)
  expect_s3_class(selected, "sf")
  expect_identical(sf::st_crs(selected), sf::st_crs(points))
  expect_identical(sf::st_geometry(selected), sf::st_geometry(points)[1:2])
  expect_identical(selected$record, c("a", "b"))
  expect_identical(selected$distance_m, expected)
  sums <- radius_sum(points, points, "amount", radius = 10, progress = FALSE)
  expect_identical(sums$radius_sum, c(7, 9, 5, 1))
  expect_identical(sf::st_geometry(sums), sf::st_geometry(points))
  expect_identical(sums$record, points$record)
  expect_identical(sf::st_crs(sums), sf::st_crs(points))
  multiple <- points_within_radius(points, c(230000, 231000),
    c(580000, 581000), radius = 10, sort = FALSE)
  expect_identical(multiple$center_index, c(1L, 1L, 2L))
  expect_identical(multiple$distance_m, c(0, 5, 0))
})

test_that("sf geographic queries retain the existing Haversine results", {
  df <- data.frame(lon = c(6.54, 6.5405, 6.56), lat = c(53.23, 53.2305, 53.24),
    amount = c(1, 2, 3), record = letters[1:3])
  points <- sf::st_as_sf(df, coords = c("lon", "lat"), crs = 4326)
  expected <- points_within_radius(df, 6.54, 53.23)
  actual <- points_within_radius(points, 6.54, 53.23)
  expect_identical(actual$distance_m, expected$distance_m)
  expect_identical(actual$record, expected$record)
  expect_identical(sf::st_crs(actual), sf::st_crs(points))
  expect_identical(radius_sum(points, points, "amount", progress = FALSE)$radius_sum,
    radius_sum(df, df, "amount", progress = FALSE)$radius_sum)
  projected <- sf::st_transform(points, 28992)
  centre <- sf::st_coordinates(projected)[1, ]
  euclidean <- points_within_radius(projected, centre[1], centre[2])
  expect_identical(euclidean$record, actual$record)
  expect_lt(max(abs(euclidean$distance_m - actual$distance_m)), 0.5)
})

test_that("sf hotspot methods preserve spatial output and non-geometry attributes", {
  for (crs in c(28992, 4326)) {
    points <- sf::st_transform(sf_crs_example(), crs)
    xy <- sf::st_coordinates(points)
    df <- sf::st_drop_geometry(points)
    df$x <- xy[, 1]
    df$y <- xy[, 2]
    for (method in c("continuous", "observed", "grid")) {
      spatial <- concentration_hotspot(points, "amount", radius = 15,
        cell_size = 10, grid_spacing = 5, method = method, progress = FALSE)
      expected <- concentration_hotspot(df, "amount", lon = "x", lat = "y",
        crs = crs, radius = 15, cell_size = 10, grid_spacing = 5,
        method = method, progress = FALSE)
      expect_s3_class(spatial$hotspots, "sf")
      expect_s3_class(spatial$contributing_points, "sf")
      expect_identical(sf::st_crs(spatial$hotspots), sf::st_crs(points))
      expect_identical(sf::st_crs(spatial$contributing_points), sf::st_crs(points))
      expect_identical(spatial$hotspots$amount_sum, expected$hotspots$amount_sum)
      expect_identical(spatial$contributing_points$data_row,
                       expected$contributing_points$data_row)
      rows <- spatial$contributing_points$data_row
      expect_identical(spatial$contributing_points$record, points$record[rows])
      expect_identical(sf::st_geometry(spatial$contributing_points),
                       sf::st_geometry(points)[rows])
      expect_equal(unname(sf::st_coordinates(spatial$hotspots)),
        unname(as.matrix(expected$hotspots[, c("x", "y")])))
    }
    prepared <- prepare_spatialrisk(points, "amount", radius = 15, cell_size = 10)
    full <- optimize_hotspot(prepared, progress = FALSE)
    expect_s3_class(full$hotspots, "sf")
    expect_identical(sf::st_crs(full$hotspots), sf::st_crs(points))
    selected <- select_candidates(prepared, progress = FALSE)
    expect_identical(sf::st_crs(optimize_hotspot(selected,
      progress = FALSE)$hotspots), sf::st_crs(points))
  }
})

test_that("projected hotspot preparation neither round-trips nor changes source coordinates", {
  points <- sf_crs_example()
  prepared <- prepare_spatialrisk(points, "amount")
  expect_identical(prepared$metric$x, sf::st_coordinates(points)[, 1])
  expect_identical(prepared$metric$y, sf::st_coordinates(points)[, 2])
  expect_equal(prepared$params$crs_metric, 28992)
  expect_null(prepared$geographic_data)
  geographic <- sf::st_transform(points, 4326)
  a <- concentration_hotspot(points, "amount", radius = 15, cell_size = 10,
    progress = FALSE)
  b <- concentration_hotspot(geographic, "amount", radius = 15, cell_size = 10,
    crs_metric = 28992, progress = FALSE)
  expect_identical(a$hotspots$amount_sum, b$hotspots$amount_sum)
  expect_identical(a$contributing_points$data_row, b$contributing_points$data_row)
})

test_that("linear units are converted explicitly rather than assumed to be metres", {
  points <- sf::st_as_sf(data.frame(
    x = c(1000000, 1000003, 1000100), y = c(200000, 200004, 200100),
    amount = c(4, 3, 2)), coords = c("x", "y"), crs = 2263)
  factor <- 1200 / 3937
  selected <- points_within_radius(points, 1000000, 200000, radius = 2)
  expect_equal(selected$distance_m, c(0, 5 * factor), tolerance = 1e-9)
  expect_identical(sf::st_crs(selected), sf::st_crs(points))
  expect_identical(radius_sum(points, points, "amount", radius = 2,
    progress = FALSE)$radius_sum, c(7, 7, 2))
  expect_error(concentration_hotspot(points, "amount", radius = 2,
    progress = FALSE), "metre-based.*crs_metric")
  hotspot <- concentration_hotspot(points, "amount", radius = 2,
    cell_size = 1, crs_metric = 32118, progress = FALSE)
  expect_identical(sf::st_crs(hotspot$hotspots), sf::st_crs(points))
  expect_equal(hotspot$hotspots$amount_sum, 7)
})

test_that("missing, conflicting and unsuitable CRS or geometry fail clearly", {
  points <- sf_crs_example()
  unknown <- sf::st_set_crs(points, NA)
  expect_error(points_within_radius(unknown, 0, 0), "no CRS")
  expect_error(radius_sum(unknown, points, "amount"), "no CRS")
  expect_error(prepare_spatialrisk(unknown, "amount"), "no CRS")
  expect_error(points_within_radius(points, 0, 0, crs = 4326), "conflicts")
  expect_error(concentration_hotspot(points, "amount", crs = 4326), "conflicts")
  expect_error(radius_sum(points, points, "amount", crs = 4326), "conflicts")
  expect_error(points_within_radius(data.frame(lon = 1, lat = 2), 1, 2,
    crs = 4978), "geographic or projected")
  lines <- sf::st_sf(amount = 1, geometry = sf::st_sfc(
    sf::st_linestring(matrix(c(1, 2, 3, 4), ncol = 2)), crs = 28992))
  expect_error(prepare_spatialrisk(lines, "amount"), "POINT")
  empty <- sf::st_sf(amount = 1,
    geometry = sf::st_sfc(sf::st_point(), crs = 28992))
  expect_error(points_within_radius(empty, 0, 0), "non-empty")
})

test_that("sf coordinate-like attributes are preserved and output-name conflicts are explicit", {
  points <- sf_crs_example()
  points$lon <- rep("attribute, not geometry", nrow(points))
  points$x <- seq_len(nrow(points))
  actual <- concentration_hotspot(points, "amount", progress = FALSE)
  rows <- actual$contributing_points$data_row
  expect_identical(actual$contributing_points$lon, points$lon[rows])
  expect_identical(actual$contributing_points$x, points$x[rows])
  points$id <- seq_len(nrow(points))
  expect_error(prepare_spatialrisk(points, "amount"), "conflict")
  points$distance_m <- 1
  expect_error(points_within_radius(points, 230000, 580000), "conflict")
})

test_that("sf maps and polygon summaries retain the intended geometry and CRS", {
  points <- sf_crs_example()
  polygon <- sf::st_sf(area = "a", geometry = sf::st_buffer(
    sf::st_geometry(points)[1], 100))
  geographic <- sf::st_transform(points, 4326)
  summary <- summarise_points_by_polygon(polygon, geographic, "amount",
    outside = "ignore")
  expect_identical(sf::st_crs(summary), sf::st_crs(polygon))
  expect_identical(sf::st_geometry(summary), sf::st_geometry(polygon))
  expect_equal(summary$amount_sum, 9)
  skip_if_not_installed("mapview")
  expect_s4_class(map_points(points, "amount"), "mapview")
  hotspot <- concentration_hotspot(points, "amount", radius = 15,
    cell_size = 10, progress = FALSE)
  expect_s4_class(plot(hotspot), "mapview")
  expect_error(map_points(sf::st_set_crs(points, NA)), "no CRS")
})

test_that("radius sums align mixed inputs in a projected CRS without spherical distances", {
  projected <- sf_crs_example()
  geographic <- sf::st_transform(projected, 4326)
  actual <- radius_sum(projected, geographic, "amount", radius = 11, progress = FALSE)
  expect_equal(actual$radius_sum, c(9, 9, 9, 1))
  df <- sf::st_drop_geometry(projected)
  xy <- sf::st_coordinates(projected)
  df$x <- xy[, 1]
  df$y <- xy[, 2]
  common <- radius_sum(df, df, "amount", lon_targets = "x", lat_targets = "y",
    lon_reference = "x", lat_reference = "y", crs = 28992, radius = 11,
    progress = FALSE)
  expect_identical(common$radius_sum, actual$radius_sum)
})

test_that("zero-row sf inputs retain their spatial schema", {
  points <- sf_crs_example()
  empty <- points[FALSE, ]
  selected <- points_within_radius(empty, 230000, 580000)
  expect_s3_class(selected, "sf")
  expect_equal(nrow(selected), 0)
  expect_identical(sf::st_crs(selected), sf::st_crs(points))
  sums <- radius_sum(empty, points, "amount", progress = FALSE)
  expect_equal(nrow(sums), 0)
  expect_identical(sums$radius_sum, numeric())
  expect_identical(sf::st_crs(sums), sf::st_crs(points))
})

test_that("projected CRS definitions without an EPSG identifier are supported", {
  crs <- sf::st_crs(paste("+proj=tmerc +lat_0=0 +lon_0=5 +k=0.9999",
                         "+x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs"))
  points <- sf_crs_example(crs)
  prepared <- prepare_spatialrisk(points, "amount", radius = 15, cell_size = 10)
  expect_true(sf::st_crs(prepared$params$crs_metric) == crs)
  expect_identical(prepared$metric$x, sf::st_coordinates(points)[, 1])
  hotspot <- optimize_hotspot(select_candidates(prepared,
    progress = FALSE), progress = FALSE)
  expect_true(sf::st_crs(hotspot$hotspots) == crs)
  expect_equal(hotspot$hotspots$amount_sum, 9)
})
