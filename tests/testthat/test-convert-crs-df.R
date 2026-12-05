crs_test_points <- function() {
  data.frame(id = factor(c("north", "south")), lon = c(6.55, 6.57),
               lat = c(53.23, 53.24), amount = c(100, 200),
               row.names = c("policy-a", "policy-b"))
}

test_that("coordinate transformation matches sf and preserves non-coordinate data", {
  points <- crs_test_points()
  original <- points
  out <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  reference <- sf::st_coordinates(sf::st_transform(
    sf::st_as_sf(points, coords = c("lon", "lat"), crs = 4326), 3035))
  expect_identical(names(out), c("id", "amount", "x", "y"))
  expect_identical(out[c("id", "amount")], points[c("id", "amount")])
  expect_equal(unname(as.matrix(out[c("x", "y")])), unname(reference))
  expect_identical(rownames(out), rownames(points))
  expect_identical(points, original)
  back <- convert_crs_df(out)
  expect_equal(back[c("lon", "lat")], points[c("lon", "lat")], tolerance = 1e-7)
  expect_identical(back[c("id", "amount")], points[c("id", "amount")])
})

test_that("generic x/y arguments transform projected and geographic coordinates", {
  old <- options(lifecycle_verbosity = "error")
  on.exit(options(old), add = TRUE)
  points <- crs_test_points()
  expect_silent(projected <- convert_crs_df(
    points, crs_from = 4326, crs_to = 3035,
    x_from = "lon", y_from = "lat", x_to = "easting", y_to = "northing"
  ))
  reference <- sf::st_coordinates(sf::st_transform(
    sf::st_as_sf(points, coords = c("lon", "lat"), crs = 4326), 3035))
  expect_equal(unname(as.matrix(projected[c("easting", "northing")])),
               unname(reference))
  back <- convert_crs_df(
    projected, crs_from = 3035, crs_to = 4326,
    x_from = "easting", y_from = "northing", x_to = "lon", y_to = "lat"
  )
  expect_equal(back[c("lon", "lat")], points[c("lon", "lat")], tolerance = 1e-7)
  expect_identical(back[c("id", "amount")], points[c("id", "amount")])
  expect_identical(rownames(back), rownames(points))
  expect_identical(projected,
    convert_crs_df(points, 4326, 3035, "lon", "lat", "easting", "northing"))
})

test_that("legacy coordinate arguments remain equivalent and softly deprecated", {
  old <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old), add = TRUE)
  points <- crs_test_points()
  expected <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  legacy <- convert_crs_df(
    points, crs_from = 4326, crs_to = 3035,
    lon_from = "lon", lat_from = "lat", lon_to = "x", lat_to = "y"
  )
  expect_identical(legacy, expected)
  expect_identical(convert_crs_df(
    legacy, lon_from = "x", lat_from = "y", lon_to = "lon", lat_to = "lat"
  ), convert_crs_df(expected))
  expect_identical(convert_crs_df(
    points, 4326, 3035, lon_from = "lon", y_from = "lat", x_to = "x", lat_to = "y"
  ), expected)

  options(lifecycle_verbosity = "warning")
  aliases <- c(lon_from = "x_from", lat_from = "y_from",
               lon_to = "x_to", lat_to = "y_to")
  canonical <- list(x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
  for (alias in names(aliases)) {
    args <- c(list(df = points, crs_from = 4326, crs_to = 3035), canonical)
    new <- aliases[[alias]]
    names(args)[names(args) == new] <- alias
    expect_warning(out <- do.call(convert_crs_df, args),
                   paste0("`", alias, "`"), class = "lifecycle_warning_deprecated")
    expect_identical(out, expected)
  }
})

test_that("duplicate coordinate aliases must agree even at explicit defaults", {
  old <- options(lifecycle_verbosity = "quiet")
  on.exit(options(old), add = TRUE)
  points <- crs_test_points()
  expected <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  expect_identical(convert_crs_df(
    points, 4326, 3035, x_from = "lon", y_from = "lat", x_to = "x", y_to = "y",
    lon_from = "lon", lat_from = "lat", lon_to = "x", lat_to = "y"
  ), expected)
  aliases <- c(lon_from = "x_from", lat_from = "y_from",
               lon_to = "x_to", lat_to = "y_to")
  canonical <- list(x_from = "x", y_from = "y", x_to = "lon", y_to = "lat")
  for (alias in names(aliases)) {
    args <- c(list(df = points), canonical, stats::setNames(list("other"), alias))
    expect_error(do.call(convert_crs_df, args), "Conflicting coordinate arguments")
  }
})

test_that("coordinate names may be reused in place and accept nonsyntactic names", {
  points <- crs_test_points()
  expected <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  inplace <- convert_crs_df(points, 4326, 3035, "lon", "lat", "lon", "lat")
  expect_equal(inplace$lon, expected$x)
  expect_equal(inplace$lat, expected$y)
  swapped <- convert_crs_df(points, 4326, 3035, "lon", "lat", "lat", "lon")
  expect_equal(swapped$lat, expected$x)
  expect_equal(swapped$lon, expected$y)
  names(points)[2:3] <- c("source x", "source y")
  out <- convert_crs_df(points, 4326, 3035, "source x", "source y", "target x", "target y")
  expect_equal(out[["target x"]], expected$x)
  expect_equal(out[["target y"]], expected$y)
  coordinates_only <- convert_crs_df(points[c("source x", "source y")],
    4326, 3035, "source x", "source y", "x", "y")
  expect_identical(names(coordinates_only), c("x", "y"))
  expect_identical(rownames(coordinates_only), rownames(points))
})

test_that("empty data frames keep their schema and NULL stays backwards compatible", {
  points <- crs_test_points()[FALSE, ]
  out <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  expect_s3_class(out, "data.frame")
  expect_equal(nrow(out), 0L)
  expect_identical(names(out), c("id", "amount", "x", "y"))
  expect_identical(out$id, points$id)
  expect_identical(out$amount, points$amount)
  expect_identical(out$x, numeric())
  expect_identical(out$y, numeric())
  expect_null(convert_crs_df(NULL))
})

test_that("invalid input types and sf geometries are rejected explicitly", {
  for (input in list(1:2, list(x = 1, y = 2), matrix(1:4, ncol = 2))) {
    expect_error(convert_crs_df(input), "data.frame")
  }
  spatial <- sf::st_as_sf(crs_test_points(), coords = c("lon", "lat"),
                           crs = 4326, remove = FALSE)
  spatial$lon <- 0
  spatial$lat <- 0
  expect_error(convert_crs_df(spatial, 4326, 3035, "lon", "lat", "x", "y"),
                 "sf::st_transform", fixed = TRUE)
})

test_that("output columns cannot silently shadow existing data", {
  points <- crs_test_points()
  points$x <- c(99, 98)
  points$y <- c(88, 87)
  original <- points
  expect_error(convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y"),
                 "already exist")
  expect_identical(points, original)
  out <- convert_crs_df(points, 4326, 3035, "lon", "lat", "east", "north")
  expect_identical(out[c("x", "y")], points[c("x", "y")])
  expect_false(anyDuplicated(names(out)) > 0)
  expect_error(convert_crs_df(points, 4326, 3035, "lon", "lat", "coord", "coord"),
                 "distinct")
  expect_error(convert_crs_df(points, 4326, 3035, "lon", "lon", "east", "north"),
                 "distinct")
})

test_that("column names and coordinate types are validated", {
  points <- crs_test_points()
  for (argument in c("x_from", "y_from", "x_to", "y_to")) {
    for (invalid in list("", NA_character_, c("a", "b"), 1, NULL)) {
      args <- list(df = points, crs_from = 4326, crs_to = 3035,
        x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
      args[argument] <- list(invalid)
      expect_error(do.call(convert_crs_df, args), "single non-empty column name")
    }
  }
  expect_error(convert_crs_df(points, 4326, 3035, "missing", "lat", "x", "y"),
                 "must contain")
  for (invalid in list(rep("6.55", 2), factor(c("6.55", "6.57")),
                        c(NA_real_, 6.57), c(NaN, 6.57), c(Inf, 6.57), c(-Inf, 6.57),
                        c(6.55 + 1i, 6.57 + 0i),
                        I(matrix(1:4, nrow = 2)))) {
    bad <- points
    bad$lon <- invalid
    expect_error(convert_crs_df(bad, 4326, 3035, "lon", "lat", "x", "y"),
                   "finite numeric")
  }
  for (invalid in list(c("id", "lon", "lon", "amount"),
                        c("id", "", "lat", "amount"),
                        c("id", NA_character_, "lat", "amount"))) {
    bad <- points
    names(bad) <- invalid
    expect_error(convert_crs_df(bad), "unique, non-empty")
  }
})

test_that("CRS definitions are resolved without silently truncating EPSG codes", {
  points <- crs_test_points()
  reference <- convert_crs_df(points, 4326, 3035, "lon", "lat", "x", "y")
  for (source in list(4326L, "EPSG:4326", sf::st_crs(4326), sf::st_crs(4326)$wkt)) {
    out <- convert_crs_df(points, source, sf::st_crs(3035), "lon", "lat", "x", "y")
    expect_equal(out, reference)
  }
  for (argument in c("crs_from", "crs_to")) {
    for (invalid in list(NULL, NA_real_, NA_character_, Inf, 0, -1, 1e20, 4326.5, 4326 + 1i,
                          c(4326, 3035), "", "invalid CRS", sf::st_crs(NA))) {
      args <- list(df = points, crs_from = 4326, crs_to = 3035,
        x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
      args[argument] <- list(invalid)
      expect_error(do.call(convert_crs_df, args), paste0(argument, ".*valid"))
    }
  }
  invalid_domain <- data.frame(lon = 0, lat = 100)
  expect_error(convert_crs_df(invalid_domain, 4326, 3857, "lon", "lat", "x", "y"),
                 "finite two-dimensional")
})

test_that("cached-only candidate refinement does not score an empty coordinate table", {
  candidates <- data.frame(cell = 1L, x = 4000000, y = 3000000)
  data <- data.frame(lon = 6.55, lat = 53.23, amount = 100)
  expect_null(concentration_per_candidate_cell(candidates, data, value = "amount",
    size = 100, points = 2, cache = data.frame(cell = 1L), radius = 200,
    crs_metric = 3035, lon = "lon", lat = "lat"))
})
