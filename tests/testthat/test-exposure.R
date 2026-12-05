exposure_test_data <- function() {
  data.frame(exposure_id = c("b", "a", "c"), location_id = c("same", "same", "other"),
    lon = c(6.25, 6.25, 6.75), lat = c(53.75, 53.75, 53.25),
    sum_insured = c(100, 200, 300), currency = "EUR",
    occupancy = factor(c("office", "retail", "office")),
    row.names = c("row-b", "row-a", "row-c"))
}

exposure_report_row <- function(report, check) report[report$check == check, ]

exposure_test_zone <- function(xmin, xmax, ymin = 53, ymax = 54, crs = 4326) {
  sf::st_as_sfc(sf::st_bbox(c(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                            crs = sf::st_crs(crs)))
}

test_that("preparation preserves tabular attributes and supports repeated locations", {
  data <- exposure_test_data()
  original <- data
  exposure <- prepare_exposure(data)
  expect_s3_class(exposure, "sf")
  expect_identical(sf::st_drop_geometry(exposure), data)
  expect_identical(rownames(exposure), rownames(data))
  expect_equal(unname(sf::st_coordinates(exposure)), unname(as.matrix(data[c("lon", "lat")])))
  expect_equal(sf::st_crs(exposure)$epsg, 4326)
  expect_identical(data, original)
  expect_identical(exposure$occupancy, data$occupancy)
  report <- check_exposure(exposure)
  expect_true(all(report$passed))
  expect_identical(names(report), c("check", "severity", "n_affected", "passed", "message"))
  expect_type(report$n_affected, "integer")
  expect_true(all(report$severity %in% c("error", "warning", "info")))
})

test_that("minimal, projected and sf input preserve their source CRS", {
  data <- exposure_test_data()[c("lon", "lat")]
  exposure <- prepare_exposure(data)
  expect_identical(exposure$exposure_id, 1:3)
  expect_false(any(!check_exposure(data)$passed & check_exposure(data)$severity == "error"))
  for (crs in c(4326, 28992, 3035)) {
    spatial <- sf::st_transform(exposure, crs)
    expect_identical(prepare_exposure(spatial), spatial)
    expect_identical(prepare_exposure(spatial, crs = crs), spatial)
    df <- sf::st_drop_geometry(spatial)["exposure_id"]
    xy <- sf::st_coordinates(spatial)
    df$east <- xy[, 1]
    df$north <- xy[, 2]
    out <- prepare_exposure(df, lon = "east", lat = "north", crs = crs)
    expect_equal(unname(sf::st_coordinates(out)), unname(xy))
    expect_identical(sf::st_drop_geometry(out), df)
    expect_equal(sf::st_crs(out), sf::st_crs(spatial))
  }
  expect_error(prepare_exposure(sf::st_transform(exposure, 28992), crs = 4326), "CRS")
  collision <- data
  collision$geometry <- c("original", "attribute", "retained")
  out <- prepare_exposure(collision)
  expect_identical(out$geometry, collision$geometry)
  expect_identical(sf::st_drop_geometry(out)[names(collision)], collision)
})

test_that("coordinate errors are reported and never silently dropped", {
  data <- exposure_test_data()
  expect_error(prepare_exposure(list(lon = 1, lat = 2)), "data.frame")
  for (invalid in list(NA_real_, Inf, NaN, 181)) {
    bad <- data
    bad$lon[1] <- invalid
    report <- check_exposure(bad)
    expect_true(any(!report$passed & report$severity == "error"))
    expect_error(prepare_exposure(bad), "Coordinates|coordinates")
  }
  bad <- data
  bad$lat[1] <- 91
  expect_error(prepare_exposure(bad), "ranges")
  bad <- data
  bad$lon <- as.character(bad$lon)
  expect_error(prepare_exposure(bad), "numeric")
  expect_error(prepare_exposure(data, lon = "missing"), "coordinate column")
  expect_error(prepare_exposure(data, lon = "lat"), "distinct")
  expect_error(prepare_exposure(data, crs = NA), "CRS")
  expect_error(prepare_exposure(data, crs = "no CRS"), "CRS")
  bad <- data
  names(bad)[1] <- "lon"
  expect_error(prepare_exposure(bad), "unique")
  empty <- data[FALSE, ]
  out <- prepare_exposure(empty)
  expect_equal(nrow(out), 0)
  expect_equal(sf::st_crs(out)$epsg, 4326)
})

test_that("sf geometry validation reports empty, unsupported and non-XY geometries", {
  exposure <- prepare_exposure(exposure_test_data())
  expect_error(prepare_exposure(sf::st_set_crs(exposure, NA)), "CRS")
  invalid <- list(
    sf::st_linestring(matrix(c(6, 53, 7, 54), ncol = 2, byrow = TRUE)),
    sf::st_point(), sf::st_point(c(6, 53, 2)), sf::st_point(c(Inf, 53)))
  for (geometry in invalid) {
    input <- sf::st_sf(geometry = sf::st_sfc(geometry, crs = 4326))
    report <- check_exposure(input)
    expect_true(any(!report$passed & report$severity == "error"))
    expect_error(prepare_exposure(input), "POINT|empty|finite|coordinates")
  }
})

test_that("identifier issues are independent of repeated physical locations", {
  data <- exposure_test_data()
  bad <- data
  bad$exposure_id[2] <- bad$exposure_id[1]
  report <- check_exposure(bad)
  expect_equal(exposure_report_row(report, "exposure_id_duplicate")$n_affected, 2L)
  expect_error(prepare_exposure(bad), "unique")
  for (missing in c(NA_character_, "", " ")) {
    bad <- data
    bad$exposure_id[1] <- missing
    expect_error(prepare_exposure(bad), "identifiers")
  }
  bad <- data
  bad$exposure_id <- list(1, 2, 3)
  expect_error(prepare_exposure(bad), "identifiers")
  expect_equal(nrow(prepare_exposure(data)), nrow(data))
})

test_that("monetary omissions are warnings but invalid supplied amounts are errors", {
  data <- exposure_test_data()
  for (name in c("sum_insured", "asset_value", "deductible", "limit")) {
    for (invalid in c(-1, Inf, NaN)) {
      bad <- data
      bad[[name]] <- c(invalid, 1, 2)
      expect_error(prepare_exposure(bad), name)
    }
    bad <- data
    bad[[name]] <- c(NA, 0, 2)
    report <- check_exposure(bad)
    issue <- exposure_report_row(report, paste0(name, "_missing"))
    expect_identical(issue$severity, "warning")
    expect_identical(issue$n_affected, 1L)
    expect_identical(prepare_exposure(bad)[[name]], bad[[name]])
    bad[[name]] <- c("1", "2", "3")
    expect_error(prepare_exposure(bad), "numeric")
  }
  data$currency <- c("EUR", NA, " ")
  expect_equal(exposure_report_row(check_exposure(data), "currency_missing")$n_affected, 2L)
  data$currency <- NULL
  expect_equal(exposure_report_row(check_exposure(data), "currency_missing")$n_affected, 3L)
})

test_that("validity dates are checked without changing their representations", {
  data <- exposure_test_data()
  data$valid_from <- c("2026-01-01", NA, "2026-03-01")
  data$valid_to <- as.Date(c("2026-12-31", "2026-12-31", NA))
  expect_identical(prepare_exposure(data)$valid_from, data$valid_from)
  expect_identical(prepare_exposure(data)$valid_to, data$valid_to)
  data$valid_to[1] <- as.Date("2025-12-31")
  expect_error(prepare_exposure(data), "later")
  data$valid_to[1] <- as.Date("2026-12-31")
  for (invalid in c("2026-02-30", "2026-1-01", "tomorrow")) {
    data$valid_from[1] <- invalid
    expect_error(prepare_exposure(data), "valid dates")
  }
  data$valid_from <- 1:3
  expect_error(prepare_exposure(data), "valid dates")
})

test_that("zone assignments preserve records, leading zeros, CRS and exposure totals", {
  exposure <- prepare_exposure(exposure_test_data())
  zones <- sf::st_sf(code = c("001", "002"), geometry = c(
    exposure_test_zone(6, 6.5), exposure_test_zone(6.5, 7)))
  expected <- c("001", "001", "002")
  original <- exposure
  for (crs in c(4326, 28992)) {
    actual <- add_risk_zone(exposure, sf::st_transform(zones, crs), "code")
    expect_identical(actual$risk_zone, expected)
    expect_identical(actual[names(exposure)], exposure)
    expect_identical(sf::st_geometry(actual), sf::st_geometry(exposure))
    expect_identical(sf::st_crs(actual), sf::st_crs(exposure))
    expect_equal(sum(actual$sum_insured), sum(exposure$sum_insured))
  }
  expect_identical(exposure, original)
  multi <- sf::st_cast(zones, "MULTIPOLYGON")
  expect_identical(add_risk_zone(exposure, multi, "code")$risk_zone, expected)
  unmatched <- add_risk_zone(exposure, zones[1, ], "code")
  expect_true(is.na(unmatched$risk_zone[3]))
  expect_true(all(is.na(add_risk_zone(exposure, zones[FALSE, ], "code")$risk_zone)))
  expect_equal(nrow(add_risk_zone(exposure[FALSE, ], zones, "code")), 0)
})

test_that("overlap and shared boundary ambiguity are explicit in both CRS strategies", {
  geographic_zones <- sf::st_sf(code = c("01", "02"), geometry = c(
    exposure_test_zone(6, 6.5), exposure_test_zone(6.5, 7)))
  midpoint <- prepare_exposure(data.frame(lon = 6.5, lat = 53.5))
  expect_error(add_risk_zone(midpoint, geographic_zones, "code"), "multiple risk zone")
  projected_zones <- sf::st_sf(code = c("01", "02"), geometry = c(
    exposure_test_zone(230000, 230050, 580000, 580100, crs = 28992),
    exposure_test_zone(230050, 230100, 580000, 580100, crs = 28992)))
  midpoint <- prepare_exposure(data.frame(x = 230050, y = 580050),
                                lon = "x", lat = "y", crs = 28992)
  expect_error(add_risk_zone(midpoint, projected_zones, "code"), "multiple risk zone")
  expect_error(add_risk_zone(midpoint, projected_zones, "code", boundary_tolerance = 0),
                 "multiple risk zone")
  for (invalid in list(-1, Inf, NA_real_, numeric(), "1", c(0, 1))) {
    expect_error(add_risk_zone(midpoint, projected_zones, "code",
                               boundary_tolerance = invalid), "boundary_tolerance")
  }
  for (crs in c(4326, 28992)) {
    zones <- sf::st_sf(code = c("01", "02"), geometry = c(
      exposure_test_zone(6, 6.5), exposure_test_zone(6.5, 7)))
    points <- prepare_exposure(data.frame(lon = 6.5, lat = 53))
    zones <- sf::st_transform(zones, crs)
    points <- sf::st_transform(points, crs)
    expect_error(add_risk_zone(points, zones, "code"), "multiple risk zone")
  }
  zones <- sf::st_sf(code = c("01", "02"), geometry = c(
    exposure_test_zone(6, 7), exposure_test_zone(6, 7)))
  points <- prepare_exposure(data.frame(lon = 6.25, lat = 53.75))
  expect_error(add_risk_zone(points, zones, "code"), "multiple risk zone")
  zones$code <- "01"
  expect_identical(add_risk_zone(points, zones, "code")$risk_zone, "01")
  expect_error(add_risk_zone(points, zones, "code", output_col = "exposure_id"), "already exists")
  expect_error(add_risk_zone(points, zones, "missing"), "zone_id")
  zones$code[1] <- NA
  expect_error(add_risk_zone(points, zones, "code"), "identifiers")
  expect_error(add_risk_zone(points, sf::st_set_crs(zones, NA), "code"), "CRS")
  expect_error(add_risk_zone(points, points, "exposure_id"), "POLYGON")
})
