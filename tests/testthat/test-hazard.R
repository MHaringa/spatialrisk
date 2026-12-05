hazard_test_raster <- function() {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
                    ymin = 53, ymax = 54, crs = "EPSG:4326")
  terra::values(r) <- c(0, 0.5, 1, 2)
  names(r) <- "depth"
  r
}

hazard_test_exposure <- function() {
  prepare_exposure(data.frame(exposure_id = 1:4,
    lon = c(6.25, 6.75, 6.25, 6.75), lat = c(53.75, 53.75, 53.25, 53.25),
    sum_insured = rep(100000, 4), currency = "EUR"))
}

test_that("hazard construction retains raster and metadata without loading values", {
  r <- hazard_test_raster()
  hazard <- hazard_layer(r, "flood", "depth", "m", scenario_id = "rp200",
    return_period = 200, source = "Synthetic", date = "2026-01-01")
  expect_s3_class(hazard, "spatialrisk_hazard")
  expect_identical(hazard$data, r)
  expect_identical(hazard$metadata$peril, "flood")
  expect_identical(hazard$metadata$date, as.Date("2026-01-01"))
  expect_identical(hazard$metadata$return_period, 200)
  printed <- capture.output(returned <- print(hazard))
  expect_identical(returned, hazard)
  expect_true(any(grepl("dimensions: 2 rows x 2 columns x 1 layers", printed)))
  expect_true(any(grepl("EPSG:4326", printed)))
  expect_true(any(grepl("return_period: 200", printed)))
  expect_s3_class(hazard_layer(r, "custom peril", "custom intensity", "custom unit"),
                  "spatialrisk_hazard")
})

test_that("hazard metadata require appropriate scalar values", {
  r <- hazard_test_raster()
  base <- list(data = r, peril = "flood", intensity_measure = "depth", unit = "m")
  for (name in c("peril", "intensity_measure", "unit", "scenario_id", "source")) {
    for (invalid in list("", " ", NA_character_, character(), c("a", "b"), 1, TRUE)) {
      args <- base
      args[name] <- list(invalid)
      expect_error(do.call(hazard_layer, args), name)
    }
  }
  for (invalid in list(0, -1, Inf, NaN, NA_real_, numeric(), c(1, 2), "200", 2 + 1i)) {
    expect_error(hazard_layer(r, "flood", "depth", "m", return_period = invalid), "return_period")
  }
  for (invalid in list("bad", "2026-02-30", "2026-1-01", NA, NA_character_,
                       as.Date(NA), as.Date(Inf, origin = "1970-01-01"),
                       as.Date(c("2026-01-01", "2026-01-02")))) {
    expect_error(hazard_layer(r, "flood", "depth", "m", date = invalid), "date")
  }
  for (invalid in list(NULL, "unknown", NA_character_, c("continuous", "categorical"), 1)) {
    expect_error(hazard_layer(r, "flood", "depth", "m", data_type = invalid), "data_type")
  }
  expect_error(hazard_layer(data.frame(x = 1), "flood", "depth", "m"), "SpatRaster")
  terra::crs(r) <- ""
  expect_error(hazard_layer(r, "flood", "depth", "m"), "CRS")
})

test_that("file-backed hazards retain backing and support layer selection", {
  r <- c(hazard_test_raster(), hazard_test_raster() * 10)
  names(r) <- c("depth", "alternative")
  file <- tempfile(fileext = ".tif")
  on.exit(unlink(file), add = TRUE)
  terra::writeRaster(r, file)
  hazard <- read_hazard(file, "flood", "depth", "m", return_period = 200)
  expect_false(terra::inMemory(hazard$data))
  expect_equal(terra::nlyr(hazard$data), 2)
  expect_equal(normalizePath(terra::sources(hazard$data)), normalizePath(file))
  points <- hazard_test_exposure()
  expect_error(add_hazard_intensity(points, hazard), "multiple layers")
  expect_equal(as.numeric(add_hazard_intensity(points, hazard, layer = "alternative")$hazard_intensity),
                 c(0, 5, 10, 20))
  selected <- read_hazard(file, "flood", "depth", "m", layer = 2)
  expect_equal(terra::nlyr(selected$data), 1)
  expect_false(terra::inMemory(selected$data))
  expect_equal(as.numeric(add_hazard_intensity(points, selected)$hazard_intensity), c(0, 5, 10, 20))
  for (invalid in list(NULL, NA_character_, character(), c("a", "b"), 1)) {
    expect_error(read_hazard(invalid, "flood", "depth", "m"), "file")
  }
})

test_that("synthetic end-to-end extraction preserves zero, attributes, CRS and insured totals", {
  exposure <- hazard_test_exposure()
  original <- exposure
  r <- hazard_test_raster()
  flood <- hazard_layer(r, "flood", "depth", "m", return_period = 200)
  for (hazard in list(flood, r)) {
    for (crs in c(4326, 28992)) {
      points <- sf::st_transform(exposure, crs)
      result <- add_hazard_intensity(points, hazard, output_col = "flood_depth")
      expect_equal(as.numeric(result$flood_depth), c(0, 0.5, 1, 2))
      expect_identical(attr(result$flood_depth, "spatialrisk_hazard_metadata"),
                       if (inherits(hazard, "spatialrisk_hazard")) flood$metadata else NULL)
      expect_identical(result[names(points)], points)
      expect_identical(sf::st_geometry(result), sf::st_geometry(points))
      expect_identical(sf::st_crs(result), sf::st_crs(points))
      expect_equal(sum(result$sum_insured), 400000)
      expect_identical(nrow(result), nrow(points))
    }
  }
  expect_identical(exposure, original)
  repeated <- exposure[c(3, 1, 1, 4), ]
  result <- add_hazard_intensity(repeated, flood)
  expect_equal(as.numeric(result$hazard_intensity), c(1, 0, 0, 2))
  expect_identical(result[names(repeated)], repeated)
  empty <- add_hazard_intensity(exposure[FALSE, ], flood)
  expect_identical(nrow(empty), 0L)
  expect_identical(sf::st_crs(empty), sf::st_crs(exposure))
})

test_that("missing raster data and outside points remain NA, not zero", {
  r <- hazard_test_raster()
  terra::values(r) <- c(0, NA, 1, 2)
  exposure <- hazard_test_exposure()
  exposure <- rbind(exposure, prepare_exposure(
    data.frame(exposure_id = 5, lon = 8, lat = 53.75, sum_insured = 100000, currency = "EUR")))
  result <- add_hazard_intensity(exposure, r)
  expect_equal(result$hazard_intensity, c(0, NA, 1, 2, NA))
  expect_identical(result[names(exposure)], exposure)
})

test_that("bilinear extraction matches terra and handles continuous linear surfaces", {
  r <- terra::rast(nrows = 3, ncols = 3, xmin = 0, xmax = 30,
                    ymin = 0, ymax = 30, crs = "EPSG:28992")
  xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  terra::values(r) <- xy[, 1] + 2 * xy[, 2]
  exposure <- prepare_exposure(data.frame(x = c(10, 15, 20), y = c(10, 15, 20)),
                                lon = "x", lat = "y", crs = 28992)
  actual <- add_hazard_intensity(exposure, r, method = "bilinear")
  expect_equal(actual$hazard_intensity, c(30, 45, 60))
  expected <- terra::extract(r, sf::st_coordinates(exposure), method = "bilinear")[[1]]
  expect_equal(actual$hazard_intensity, expected)
  expect_error(add_hazard_intensity(exposure, r, method = "nearest"), "method")
})

test_that("categorical extraction preserves labels and never uses bilinear interpolation", {
  r <- hazard_test_raster()
  terra::values(r) <- c(1, 2, 1, 2)
  levels(r) <- data.frame(ID = 1:2, category = c("low", "high"))
  expect_error(hazard_layer(r, "flood", "class", "code"), "categorical")
  hazard <- hazard_layer(r, "flood", "class", "code", data_type = "categorical")
  exposure <- hazard_test_exposure()
  for (input in list(hazard, r)) {
    result <- add_hazard_intensity(exposure, input)
    expect_equal(as.character(result$hazard_intensity), c("low", "high", "low", "high"))
    expect_error(add_hazard_intensity(exposure, input, method = "bilinear"), "categorical")
    empty <- add_hazard_intensity(exposure[FALSE, ], input)
    expect_equal(nrow(empty), 0)
  }
  numeric_codes <- hazard_layer(hazard_test_raster(), "custom", "class", "code",
                                 data_type = "categorical")
  expect_error(add_hazard_intensity(exposure, numeric_codes, method = "bilinear"), "categorical")
})

test_that("ambiguous or invalid layer choices cannot silently select the first layer", {
  exposure <- hazard_test_exposure()
  r <- c(hazard_test_raster(), hazard_test_raster() * 10)
  names(r) <- c("depth", "second")
  expect_error(add_hazard_intensity(exposure, r), "multiple layers")
  expect_equal(add_hazard_intensity(exposure, r, layer = 2)$hazard_intensity, c(0, 5, 10, 20))
  for (invalid in list(0, -1, 1.5, 3, NA, Inf, c(1, 2), "missing", character(), TRUE)) {
    expect_error(add_hazard_intensity(exposure, r, layer = invalid), "layer")
  }
  names(r) <- c("same", "same")
  expect_error(add_hazard_intensity(exposure, r, layer = "same"), "exactly one")
  expect_equal(add_hazard_intensity(exposure, r, layer = 1)$hazard_intensity, c(0, 0.5, 1, 2))
})

test_that("hazard extraction validates input and never overwrites attributes", {
  exposure <- hazard_test_exposure()
  r <- hazard_test_raster()
  expect_error(add_hazard_intensity(sf::st_drop_geometry(exposure), r), "sf POINT")
  expect_error(add_hazard_intensity(sf::st_set_crs(exposure, NA), r), "CRS")
  expect_error(add_hazard_intensity(exposure, list(data = r)), "SpatRaster")
  expect_error(add_hazard_intensity(exposure, r, output_col = "sum_insured"), "already exists")
  expect_error(add_hazard_intensity(exposure, r, output_col = "geometry"), "already exists")
  for (invalid in list(NA, "", character(), c("a", "b"), 1)) {
    expect_error(add_hazard_intensity(exposure, r, output_col = invalid), "output_col")
  }
  terra::crs(r) <- ""
  expect_error(add_hazard_intensity(exposure, r), "CRS")
  r <- hazard_test_raster()
  r <- terra::rast(r)
  expect_error(add_hazard_intensity(exposure, r), "no values")
})

test_that("multiple hazards compose with existing spatialrisk functions", {
  flood <- hazard_layer(hazard_test_raster(), "flood", "depth", "m")
  hail <- hazard_layer(hazard_test_raster() * 10, "hail", "diameter", "mm")
  wind <- hazard_layer(hazard_test_raster() * 20, "windstorm", "gust", "m/s")
  original <- hazard_test_exposure()
  result <- original |>
    add_hazard_intensity(flood, "flood_depth") |>
    add_hazard_intensity(hail, "hail_diameter") |>
    add_hazard_intensity(wind, "wind_speed")
  expect_equal(as.numeric(result$flood_depth), c(0, 0.5, 1, 2))
  expect_equal(as.numeric(result$hail_diameter), c(0, 5, 10, 20))
  expect_equal(as.numeric(result$wind_speed), c(0, 10, 20, 40))
  expect_identical(result[names(original)], original)
  selected <- points_within_radius(result, 6.25, 53.75, radius = 200)
  expect_equal(selected$exposure_id, 1)
  expect_equal(selected$flood_depth, 0)
})
