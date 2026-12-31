input_crs_portfolio <- function() {
  data.frame(
    lon = c(6.5400, 6.5403, 6.5410, 6.5600, 6.5603, 6.5610),
    lat = c(53.2300, 53.2302, 53.2300, 53.2400, 53.2402, 53.2400),
    amount = c(30, 20, 10, 9, 8, 7),
    record = letters[1:6]
  )
}

input_crs_project <- function(data, crs = 28992) {
  convert_crs_df(data, 4326, crs, "lon", "lat", "x", "y")
}

test_that("coordinate selectors keep their positions and legacy aliases come last", {
  expect_identical(names(formals(points_within_radius)),
    c("data", "x_center", "y_center", "x", "y", "radius", "sort", "crs",
      "lon_center", "lat_center", "lon", "lat"))
  expect_identical(names(formals(radius_sum)),
    c("targets", "reference", "value", "x_targets", "y_targets",
      "x_reference", "y_reference", "radius", "progress", "result_col",
      "crs_targets", "crs_reference", "crs", "object_radius",
      "lon_targets", "lat_targets", "lon_reference", "lat_reference"))
  expect_identical(tail(names(formals(concentration_hotspot)), 7),
    c("grid_precision", "crs", "object_radius", "max_relative_gap", "time_limit",
      "lon", "lat"))
  expect_identical(tail(names(formals(prepare_spatialrisk)), 6),
    c("x", "y", "crs_metric", "crs", "lon", "lat"))
})

test_that("explicit EPSG:4326 retains the original distance-call results", {
  data <- input_crs_portfolio()
  before <- points_within_radius(data, 6.54, 53.23)
  sums <- radius_sum(data, data, "amount", progress = FALSE)
  for (crs in list(4326, "EPSG:4326", sf::st_crs(4326))) {
    expect_identical(points_within_radius(data, 6.54, 53.23, crs = crs), before)
    expect_identical(radius_sum(data, data, "amount", progress = FALSE,
      crs_targets = crs, crs_reference = crs), sums)
  }
})

test_that("projected radius queries preserve coordinates and use Euclidean distances", {
  projected <- input_crs_project(input_crs_portfolio())
  geographic <- convert_crs_df(projected, 28992, 4326,
    "x", "y", "lon", "lat")
  for (centres in list(1L, c(1L, 4L))) {
    expected <- points_within_radius(geographic,
      geographic$lon[centres], geographic$lat[centres])
    for (crs in list(28992, "EPSG:28992", sf::st_crs(28992))) {
      actual <- points_within_radius(projected,
        projected$x[centres], projected$y[centres], x = "x", y = "y", crs = crs)
      expect_identical(actual$record, expected$record)
      indices <- if (length(centres) > 1L) centres[actual$center_index] else centres
      rows <- match(actual$record, projected$record)
      distances <- sqrt((projected$x[rows] - projected$x[indices])^2 +
                        (projected$y[rows] - projected$y[indices])^2)
      expect_equal(actual$distance_m, distances, tolerance = 1e-12)
      expect_lt(max(abs(actual$distance_m - expected$distance_m)), 0.5)
      expect_identical(actual$center_index, expected$center_index)
      rows <- match(actual$record, projected$record)
      expect_identical(actual$x, projected$x[rows])
      expect_identical(actual$y, projected$y[rows])
      expect_identical(names(actual), c(names(projected),
        "distance_m", if (length(centres) > 1L) "center_index"))
    }
  }
  empty <- projected[FALSE, ]
  result <- points_within_radius(empty, projected$x[1], projected$y[1],
    x = "x", y = "y", crs = 28992)
  expect_equal(nrow(result), 0)
  expect_identical(names(result), c(names(projected), "distance_m"))
})

test_that("radius sums accept independent target and reference CRS definitions", {
  source <- input_crs_portfolio()
  targets <- input_crs_project(source, 28992)
  reference <- input_crs_project(source, 3857)
  target_ll <- convert_crs_df(targets, 28992, 4326)
  reference_ll <- convert_crs_df(reference, 3857, 4326)
  expected <- radius_sum(target_ll, reference_ll, "amount", progress = FALSE)
  actual <- radius_sum(targets, reference, "amount",
    x_targets = "x", y_targets = "y", x_reference = "x", y_reference = "y",
    crs_targets = 28992, crs_reference = "EPSG:3857", progress = FALSE)
  expect_identical(actual$radius_sum, expected$radius_sum)
  expect_identical(actual[, names(targets)], targets)
  mixed <- radius_sum(targets, source, "amount", x_targets = "x",
    y_targets = "y", crs_targets = sf::st_crs(28992), progress = FALSE)
  expect_identical(mixed$radius_sum,
    radius_sum(target_ll, source, "amount", progress = FALSE)$radius_sum)
  reverse <- radius_sum(source, reference, "amount", x_reference = "x",
    y_reference = "y", crs_reference = 3857, progress = FALSE)
  expect_identical(reverse$radius_sum,
    radius_sum(source, reference_ll, "amount", progress = FALSE)$radius_sum)
  expect_identical(reverse[, names(source)], source)
})

check_input_crs_hotspot <- function(actual, expected, source, crs = 28992) {
  expect_identical(actual$hotspots$amount_sum, expected$hotspots$amount_sum)
  expect_identical(actual$contributing_points$data_row,
                   expected$contributing_points$data_row)
  expect_equal(actual$contributing_points$distance_m,
               expected$contributing_points$distance_m, tolerance = 1e-6)
  rows <- actual$contributing_points$data_row
  expect_identical(actual$contributing_points$x, source$x[rows])
  expect_identical(actual$contributing_points$y, source$y[rows])
  expect_identical(actual$contributing_points$record, source$record[rows])
  expected_centres <- convert_crs_df(expected$hotspots, 4326, crs,
    "x", "y", "x", "y")
  expect_equal(actual$hotspots$x, expected_centres$x, tolerance = 1e-7)
  expect_equal(actual$hotspots$y, expected_centres$y, tolerance = 1e-7)
  expect_true(attr(actual, "crs") == sf::st_crs(crs))
  expect_identical(attr(actual, "crs_metric"), attr(expected, "crs_metric"))
  expect_identical(attr(actual, "refinement_methods"),
                   attr(expected, "refinement_methods"))
}

test_that("all hotspot methods return the input CRS without changing the scorer", {
  projected <- input_crs_project(input_crs_portfolio())
  geographic <- transform_input_coordinates(projected, "x", "y", 28992)
  for (method in c("continuous", "observed", "grid")) {
    expected <- concentration_hotspot(geographic, "amount", x = "x", y = "y",
      n_hotspots = 2, method = method, grid_spacing = 50, crs_metric = 28992,
      progress = FALSE)
    actual <- concentration_hotspot(projected, "amount", x = "x", y = "y",
      crs = 28992, n_hotspots = 2, method = method, grid_spacing = 50,
      progress = FALSE)
    check_input_crs_hotspot(actual, expected, projected)
  }
  expected <- concentration_hotspot(geographic, "amount", x = "x", y = "y",
    max_refinement_points = 2, grid_spacing = 50, crs_metric = 28992,
    progress = FALSE)
  actual <- concentration_hotspot(projected, "amount", x = "x", y = "y",
    crs = "EPSG:28992", max_refinement_points = 2, grid_spacing = 50,
    progress = FALSE)
  check_input_crs_hotspot(actual, expected, projected)
  expect_identical(attr(actual, "refinement_methods"), "grid")
})

test_that("prepared workflows preserve source data through selection and full search", {
  projected <- input_crs_project(input_crs_portfolio())
  geographic <- transform_input_coordinates(projected, "x", "y", 28992)
  prepared <- prepare_spatialrisk(projected, "amount", x = "x", y = "y",
    crs = sf::st_crs(28992))
  expected <- prepare_spatialrisk(geographic, "amount", x = "x", y = "y",
                                  crs_metric = 28992)
  expect_identical(prepared$data[, names(projected)], projected)
  expect_null(prepared$geographic_data)
  expect_identical(prepared$metric$x, projected$x)
  expect_identical(prepared$metric$y, projected$y)
  expect_equal(prepared$metric, expected$metric, tolerance = 1e-7)
  check_input_crs_hotspot(optimize_hotspot(prepared, progress = FALSE),
    optimize_hotspot(expected, progress = FALSE), projected)
  for (method in c("continuous", "observed", "grid")) {
    selected <- select_candidates(prepared, method = method, grid_spacing = 50,
      progress = FALSE)
    selected_expected <- select_candidates(expected, method = method,
      grid_spacing = 50, progress = FALSE)
    expect_identical(selected$data, prepared$data)
    expect_equal(selected$candidates, selected_expected$candidates, tolerance = 1e-7)
    check_input_crs_hotspot(optimize_hotspot(selected, progress = FALSE),
      optimize_hotspot(selected_expected, progress = FALSE), projected)
    reselected <- select_candidates(selected, method = "continuous", progress = FALSE)
    expect_identical(reselected$data, prepared$data)
  }
})

test_that("default hotspot objects and explicit EPSG:4326 stay identical", {
  data <- input_crs_portfolio()
  default <- concentration_hotspot(data, "amount", progress = FALSE)
  for (crs in list(4326, "EPSG:4326", sf::st_crs(4326))) {
    explicit <- concentration_hotspot(data, "amount", crs = crs, progress = FALSE)
    expect_identical(explicit$hotspots, default$hotspots)
    expect_identical(explicit$contributing_points, default$contributing_points)
    expect_identical(attr(explicit, "crs"), attr(default, "crs"))
    expect_identical(attr(explicit, "threshold"), attr(default, "threshold"))
    prepared <- prepare_spatialrisk(data, "amount", crs = crs)
    expect_null(prepared$geographic_data)
    expect_true(prepared$params[["crs"]] == sf::st_crs(4326))
  }
})

test_that("invalid input CRS values fail clearly", {
  data <- input_crs_portfolio()
  for (crs in list(NULL, NA, 0, 28992.5, c(4326, 28992), "not-a-crs")) {
    expect_error(points_within_radius(data, 6.54, 53.23, crs = crs), "`crs`")
    expect_error(prepare_spatialrisk(data, "amount", crs = crs), "`crs`")
    expect_error(radius_sum(data, data, "amount", crs_targets = crs,
      progress = FALSE), "`crs_targets`")
    expect_error(radius_sum(data, data, "amount", crs_reference = crs,
      progress = FALSE), "`crs_reference`")
  }
})

test_that("hotspot maps place contributing records and the circle in the input CRS", {
  skip_if_not_installed("mapview")
  data <- input_crs_portfolio()
  projected <- input_crs_project(data)
  points <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
  geographic_hotspot <- concentration_hotspot(data, "amount", progress = FALSE)
  expect_null(attr(geographic_hotspot, "crs", exact = TRUE))
  expect_equal(attr(geographic_hotspot, "crs_metric"), 3035)
  hotspots <- list(
    geographic_hotspot,
    concentration_hotspot(projected, "amount", x = "x", y = "y",
      crs = 28992, progress = FALSE),
    concentration_hotspot(points, "amount", progress = FALSE)
  )
  for (hotspot in hotspots) {
    map <- plot(hotspot, size_by = "constant")
    expect_s4_class(map, "mapview")
    widget <- map@map$x
    markers <- Filter(function(call) identical(call$method, "addCircleMarkers"), widget$calls)
    expect_length(markers, 1L)
    expected <- data[hotspot$contributing_points$data_row, ]
    expect_equal(markers[[1L]]$args[[1L]], expected$lat, tolerance = 1e-9)
    expect_equal(markers[[1L]]$args[[2L]], expected$lon, tolerance = 1e-9)
    polygons <- Filter(function(call) identical(call$method, "addPolygons"), widget$calls)
    expect_length(polygons, 1L)
    expect_length(widget$limits$lat, 2L)
    expect_length(widget$limits$lng, 2L)
    expect_true(all(widget$limits$lat > 53 & widget$limits$lat < 54))
    expect_true(all(widget$limits$lng > 6 & widget$limits$lng < 7))
  }
})

test_that("input CRS does not select a different metric calculation CRS", {
  projected <- input_crs_project(input_crs_portfolio())
  geographic <- transform_input_coordinates(projected, "x", "y", 28992)
  actual <- concentration_hotspot(projected, "amount", x = "x", y = "y",
    crs = 28992, crs_metric = 28992, progress = FALSE)
  expected <- concentration_hotspot(geographic, "amount", x = "x", y = "y",
    crs_metric = 28992, progress = FALSE)
  check_input_crs_hotspot(actual, expected, projected)
})
