test_that("coordinate selectors and centres preserve positional calls in both CRSs", {
  for (crs in c(4326, 28992)) {
    d <- data.frame(lon = c(6.54, 6.5401), lat = c(53.23, 53.2301), w = c(2, 5))
    if (crs == 28992) d <- convert_crs_df(d, 4326, crs, "lon", "lat", "lon", "lat")
    expected <- points_within_radius(d, d$lon[1], d$lat[1], crs = crs)
    names(d)[match(c("lon", "lat"), names(d))] <- c("east", "north")
    a <- d$east[1]
    b <- d$north[1]
    current <- points_within_radius(d, x_center = a, y_center = b,
                                    x = "east", y = "north", crs = crs)
    expect_identical(current$distance_m, expected$distance_m)
    expect_identical(points_within_radius(d, a, b, "east", "north", 200, TRUE, crs),
                     current)
    old <- suppressWarnings(points_within_radius(d, lon_center = a, lat_center = b,
                                                lon = "east", lat = "north", crs = crs))
    expect_identical(old, current)
    expect_warning(points_within_radius(d, lon_center = a, y_center = b,
                                        x = "east", y = "north", crs = crs), "x_center")
    expect_error(points_within_radius(d, a, b, lat_center = b + 1), "Conflicting")

    sums <- radius_sum(d, d, "w", x_targets = "east", y_targets = "north",
                       x_reference = "east", y_reference = "north",
                       progress = FALSE, crs = crs)
    expect_identical(sums, radius_sum(d, d, "w", "east", "north", "east", "north",
                                      200, FALSE, crs = crs))
    expect_identical(sums, suppressWarnings(radius_sum(
      d, d, "w", lon_targets = "east", lat_targets = "north",
      lon_reference = "east", lat_reference = "north", progress = FALSE, crs = crs
    )))
    expect_identical(names(sums), c(names(d), "radius_sum"))
    expect_warning(radius_sum(d, d, "w", x_targets = "east", lat_targets = "north",
                              x_reference = "east", y_reference = "north",
                              crs = crs, progress = FALSE), "y_targets")
    expect_error(radius_sum(d, d, "w", x_reference = "a", lon_reference = "b"),
                 "Conflicting")
  }
})

test_that("hotspot results and stored workflows remain usable with legacy coordinates", {
  d <- data.frame(east = c(120000, 120010), north = c(450000, 450020), w = 1:2)
  current <- concentration_hotspot(d, "w", x = "east", y = "north", crs = 28992,
                                   progress = FALSE)
  old <- suppressWarnings(concentration_hotspot(d, "w", lon = "east", lat = "north",
                                               crs = 28992, progress = FALSE))
  positional <- concentration_hotspot(d, "w", 1, 200, 100, 1, 1500,
                                      "east", "north", 28992, FALSE, crs = 28992)
  expect_identical(current$hotspots, old$hotspots)
  expect_identical(current$hotspots, positional$hotspots)
  expect_identical(current$contributing_points, old$contributing_points)
  expect_identical(names(current$hotspots), c("id", "east", "north", "w_sum"))
  expect_identical(attr(current, "lon"), "east")
  expect_error(concentration_hotspot(d, "w", x = "east", lon = "bad"), "Conflicting")
  expect_warning(concentration_hotspot(d, "w", lon = "east", y = "north",
                                       crs = 28992, progress = FALSE), "deprecated")
  prepared <- prepare_spatialrisk(d, "w", x = "east", y = "north", crs = 28992)
  expect_identical(prepared$params$x, "east")
  prepared$params$x <- prepared$params$y <- NULL
  fit <- optimize_hotspot(prepared, progress = FALSE)
  expect_equal(fit$hotspots$w_sum, current$hotspots$w_sum)
  expect_warning(prepare_spatialrisk(d, "w", lon = "east", y = "north", crs = 28992),
                 "deprecated")
})

test_that("exposure and polygon selectors accept aliases but reject conflicts", {
  d <- data.frame(a = 125000, b = 450000, w = 12)
  p <- prepare_exposure(d, x = "a", y = "b", crs = 28992)
  expect_identical(p, prepare_exposure(d, "a", "b", 28992))
  expect_warning(legacy <- prepare_exposure(d, x = "a", lat = "b", crs = 28992), "deprecated")
  expect_identical(p, legacy)
  expect_warning(check_exposure(d, x = "a", lon = "a", y = "b", crs = 28992), "deprecated")
  expect_error(check_exposure(d, y = "b", lat = "a"), "Conflicting")
  area <- sf::st_sf(zone = "z", geometry = sf::st_buffer(sf::st_geometry(p), 50))
  current <- summarise_points_by_polygon(area, d, "w", x = "a", y = "b", crs = 28992)
  expect_warning(legacy <- summarise_points_by_polygon(area, d, "w", x = "a",
                                                      lat = "b", crs = 28992), "deprecated")
  expect_identical(legacy, current)
  expect_error(map_points(d, x = "a", lon = "b"), "Conflicting")
  skip_if_not_installed("mapview")
  expect_warning(map_points(d, lon = "a", y = "b", crs = 28992), "deprecated")
})
