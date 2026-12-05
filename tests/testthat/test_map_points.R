library(spatialrisk)
context("map_points")

point_map_markers <- function(map) {
  calls <- Filter(function(x) identical(x$method, "addCircleMarkers"),
                  map@map$x$calls)
  expect_length(calls, 1L)
  calls[[1]]
}

test_that("map_points maps points with and without value", {
  testthat::skip_if_not_installed("mapview")

  df <- Groningen[1:5, ]

  with_value <- map_points(df, value = "amount")
  without_value <- map_points(df)

  expect_s4_class(with_value, "mapview")
  expect_s4_class(without_value, "mapview")
})

test_that("map_points accepts custom coordinate columns and extra arguments", {
  testthat::skip_if_not_installed("mapview")

  df <- data.frame(x = Groningen$lon[1:5],
                   y = Groningen$lat[1:5],
                   amount = Groningen$amount[1:5])

  out <- map_points(df, value = "amount", lon = "x", lat = "y",
                    layer_name = "insured amount", legend = FALSE)

  expect_s4_class(out, "mapview")
})

test_that("point maps use smaller translucent points without outlines", {
  skip_if_not_installed("mapview")
  before <- mapview::mapviewGetOption("vector.palette")(5)

  for (value in list("amount", NULL)) {
    out <- map_points(Groningen[1:5, ], value = value, canvas = FALSE)
    markers <- point_map_markers(out)
    expect_equal(markers$args[[3]], 3.5)
    expect_true(all(markers$args[[6]]$fillOpacity == 0.65))
    expect_equal(markers$args[[6]]$weight, 0)
  }
  expect_identical(mapview::mapviewGetOption("vector.palette")(5), before)
})

test_that("point size and fill opacity can be set explicitly", {
  skip_if_not_installed("mapview")

  for (alpha in c(0, 0.4, 1)) {
    out <- map_points(Groningen[1:5, ], value = "amount", canvas = FALSE,
                      point_size = 4.5, point_alpha = alpha)
    markers <- point_map_markers(out)
    expect_equal(markers$args[[3]], 4.5)
    expect_true(all(markers$args[[6]]$fillOpacity == alpha))
    expect_equal(markers$args[[6]]$weight, 0)
  }
})

test_that("point palettes accept HCL names, color vectors and functions", {
  skip_if_not_installed("mapview")
  df <- Groningen[1:5, ]
  named <- map_points(df, value = "amount", palette = "cividis", canvas = FALSE)
  reference <- map_points(df, value = "amount", canvas = FALSE,
    col.regions = function(n) grDevices::hcl.colors(n, "cividis"))
  expect_identical(point_map_markers(named)$args[[6]]$fillColor,
                   point_map_markers(reference)$args[[6]]$fillColor)

  colors <- c("#001122", "#DDEEFF")
  custom <- map_points(df, value = "amount", palette = colors, canvas = FALSE)
  reference <- map_points(df, value = "amount", canvas = FALSE,
                          col.regions = grDevices::colorRampPalette(colors))
  expect_identical(point_map_markers(custom)$args[[6]]$fillColor,
                   point_map_markers(reference)$args[[6]]$fillColor)

  palette <- function(n) rep("#123456", n)
  custom <- map_points(df, value = "amount", palette = palette, canvas = FALSE)
  expect_true(all(point_map_markers(custom)$args[[6]]$fillColor == "#123456"))
})

test_that("existing low-level mapview styling overrides remain supported", {
  skip_if_not_installed("mapview")

  out <- map_points(Groningen[1:5, ], value = "amount", canvas = FALSE,
    point_size = 4, point_alpha = 0.4, palette = "cividis",
    cex = 5, alpha.regions = 0.9, lwd = 1,
    col.regions = function(n) rep("#654321", n))
  markers <- point_map_markers(out)
  expect_equal(markers$args[[3]], 5)
  expect_true(all(markers$args[[6]]$fillOpacity == 0.9))
  expect_equal(markers$args[[6]]$weight, 1)
  expect_true(all(markers$args[[6]]$fillColor == "#654321"))
  expect_identical(names(formals(map_points))[1:8],
                   c("data", "value", "lon", "lat", "crs", "at", "layer_name", "..."))
})

test_that("point maps validate the explicit styling arguments", {
  skip_if_not_installed("mapview")
  df <- Groningen[1:5, ]

  for (size in list(0, -1, NA_real_, NaN, Inf, "3", numeric(), c(2, 3))) {
    expect_error(map_points(df, point_size = size), "point_size")
  }
  for (alpha in list(-0.1, 1.1, NA_real_, NaN, Inf, "0.5", numeric(), c(0, 1))) {
    expect_error(map_points(df, point_alpha = alpha), "point_alpha")
  }
  for (palette in list(NULL, character(), NA_character_, c("red", NA),
                        "no-such-palette", 42, list("red"))) {
    expect_error(map_points(df, palette = palette), "palette")
  }
})

test_that("map_points validates inputs", {
  df <- Groningen[1:5, ]

  expect_error(map_points(df, value = "missing"), "not found")
  expect_error(map_points(df, lon = "missing"), "not found")
  expect_error(map_points(transform(df, lon = as.character(lon))), "numeric")
  expect_error(map_points(df, crs = NA_real_), "EPSG")
  expect_error(map_points(df, at = "high"), "numeric")
  expect_error(map_points(df, value = c("amount", "amount")), "single")
})

test_that("plot_points remains a deprecated wrapper", {
  testthat::skip_if_not_installed("mapview")

  out <- expect_warning(
    plot_points(Groningen[1:5, ], value = "amount"),
    "deprecated"
  )

  expect_s4_class(out, "mapview")
})
