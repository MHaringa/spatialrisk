skip_if(utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") < 0)

disk_buildings <- function() {
  shapes <- sf::st_as_sfc(c(
    "POLYGON ((0 0, 6 0, 6 8, 0 8, 0 0), (1 1, 1 4, 3 4, 3 1, 1 1))",
    "MULTIPOLYGON (((20 1, 20 4, 22 4, 20 1)), ((27 8, 28 8, 28 9, 27 8)))",
    "POLYGON ((151032 402001, 151044 402001, 151032 402010, 151032 402001))"
  ), crs = 28992)
  sf::st_sf(record = c("b", "a", "c"), amount = c(30, 10, 20),
            "owner name" = c("J", NA, "M"), shape = shapes)
}

disk_file <- function() tempfile(fileext = ".gpkg")

test_that("batching preserves sf attributes, order, CRS and the original enclosure", {
  p <- disk_buildings()
  row.names(p) <- c("west", "east", "north")
  p$day <- as.Date("2026-01-01") + 0:2
  p$group <- factor(c("red", "red", "blue"))
  expected <- polygon_to_disk(p, progress = FALSE)
  expect_identical(class(expected), "data.frame")
  expect_identical(names(expected), c(names(sf::st_drop_geometry(p)), "x", "y", "object_radius"))
  expect_equal(attr(expected, "crs"), sf::st_crs(p))
  expect_equal(expected$object_radius[c(1, 3)], c(5, 7.5), tolerance = 1e-8)
  for (size in 1:4) {
    flat <- polygon_to_disk(p, batch_size = size, progress = FALSE)
    pts <- polygon_to_disk(p, output = "sf", batch_size = size, progress = FALSE)
    expect_equal(flat, expected)
    expect_equal(sf::st_crs(pts), sf::st_crs(p))
    expect_equal(sf::st_drop_geometry(pts)[names(sf::st_drop_geometry(p))], sf::st_drop_geometry(p))
    expect_equal(row.names(flat), row.names(p))
    expect_equal(pts$object_radius, flat$object_radius)
    expect_equal(unname(sf::st_coordinates(pts)), unname(as.matrix(flat[c("x", "y")])))
    expect_true(all(sf::st_geometry_type(pts) == "POINT"))
  }
  for (i in seq_len(nrow(p))) {
    v <- sf::st_coordinates(sf::st_geometry(p)[[i]])[, 1:2]
    d <- sqrt(rowSums(sweep(v, 2L, c(expected$x[i], expected$y[i]))^2))
    old <- max(d) + 32 * .Machine$double.eps * max(1, abs(v), d)
    expect_equal(expected$object_radius[i], old, tolerance = 1e-14)
    expect_lte(max(d), expected$object_radius[i])
  }
  feet <- sf::st_set_crs(sf::st_set_crs(p[1, ], NA), 2263)
  result <- polygon_to_disk(feet, progress = FALSE)
  expect_equal(c(result$x, result$y), c(3, 4))
  expect_equal(result$object_radius, 5 * 1200 / 3937)
  expect_equal(attr(result, "crs"), sf::st_crs(feet))
})

test_that("tabular centres and radii feed the projected hotspot and footprint workflow", {
  p <- disk_buildings()[1:2, ]
  d <- polygon_to_disk(p, batch_size = 1, progress = FALSE)
  fit <- concentration_hotspot(
    d, "amount", x = "x", y = "y", crs = attr(d, "crs"),
    radius = 20, object_radius = "object_radius", progress = FALSE
  )
  lower <- radius_sum(fit$hotspots, p, "amount", radius = 20,
                      x_targets = "x", y_targets = "y",
                      crs_targets = attr(d, "crs"), progress = FALSE)
  expect_equal(fit$hotspots$amount_sum, sum(p$amount))
  expect_lte(lower$radius_sum, fit$hotspots$amount_sum)
})

test_that("GeoPackage reads seek past sparse 64-bit keys and preserve attribute names", {
  p <- disk_buildings()
  f <- disk_file()
  p$key <- c("0", "19", "9007199254740993")
  layer <- "owner's buildings"
  sf::st_write(p, f, layer = layer, layer_options = "FID=place",
               fid_column_name = "key", quiet = TRUE)
  p$key <- NULL
  expected <- polygon_to_disk(p, progress = FALSE)
  points <- polygon_to_disk(p, output = "sf", progress = FALSE)
  sf::st_write(points, f, layer = "centres", quiet = TRUE)
  ids <- c("0", "19", "9007199254740993")
  for (size in c(1L, 2L, 5L)) {
    flat <- polygon_to_disk(f, batch_size = size, progress = FALSE)
    expect_identical(flat$place, ids)
    expect_true(attr(flat, "crs") == sf::st_crs(p))
    for (col in names(expected)) expect_equal(flat[[col]], expected[[col]])
    pts <- polygon_to_disk(f, layer, "sf", batch_size = size, progress = FALSE)
    expect_equal(pts$place, ids)
    expect_equal(pts$object_radius, expected$object_radius)
    expect_equal(sf::st_coordinates(pts), sf::st_coordinates(points))
    expect_true(sf::st_crs(pts) == sf::st_crs(points))
  }
  for (input in list(p, f)) {
    out <- disk_file()
    written <- withVisible(polygon_to_disk(input, output = "gpkg", filename = out,
                                            batch_size = 1, progress = FALSE))
    expect_false(written$visible)
    expect_identical(written$value, out)
    pts <- sf::st_read(out, layer = "disks", fid_column_name = "ids",
                       optional = TRUE, quiet = TRUE)
    if (is.character(input)) expect_identical(pts$ids, ids)
    expect_true(sf::st_crs(pts) == sf::st_crs(points))
    expect_equal(sf::st_coordinates(pts), sf::st_coordinates(points))
    expect_type(pts$object_radius, "double")
    expect_equal(pts$object_radius, points$object_radius, tolerance = 1e-14)
    expect_equal(pts$record, p$record)
    expect_equal(pts$amount, p$amount)
    expect_equal(pts[["owner name"]], p[["owner name"]])
  }
  sf::st_write(p[1, ], f, layer = "other", quiet = TRUE)
  expect_error(polygon_to_disk(f), "specify.*layer")
  expect_error(polygon_to_disk(f, "centres"), "POLYGON")
  expect_error(polygon_to_disk(f, "missing"), "layer")
  expect_equal(polygon_to_disk(f, "other", progress = FALSE)$fid, "1")
})

test_that("only a suitable projected layer is selected automatically", {
  p <- disk_buildings()[1, ]
  f <- disk_file()
  sf::st_write(sf::st_transform(p, 4326), f, layer = "degrees", quiet = TRUE)
  expect_error(polygon_to_disk(f, progress = FALSE), "projected")
  sf::st_write(p, f, layer = "metres", quiet = TRUE)
  d <- polygon_to_disk(f, progress = FALSE)
  expect_true(attr(d, "crs") == sf::st_crs(p))
  expect_equal(d$object_radius, 5)
  expect_error(polygon_to_disk(f, layer = "degrees"), "projected")
})

test_that("ordinary attributes named like GeoPackage driver fields are retained", {
  p <- disk_buildings()
  p$fid <- c("a", "c", "b")
  p$geom <- 7:9
  out <- disk_file()
  polygon_to_disk(p, output = "gpkg", filename = out, batch_size = 2, progress = FALSE)
  d <- sf::st_read(out, quiet = TRUE)
  expect_equal(d$fid, p$fid)
  expect_equal(d$geom, p$geom)
  expect_equal(d$object_radius, polygon_to_disk(p, progress = FALSE)$object_radius)
})

test_that("zero rows preserve the schema, unlike an empty feature", {
  p <- disk_buildings()[1, ]
  p$shape <- sf::st_cast(p$shape, "POLYGON")
  p <- p[0, ]
  f <- disk_file()
  sf::st_write(p, f, layer = "empty", quiet = TRUE)
  for (input in list(p, f)) {
    flat <- polygon_to_disk(input, progress = FALSE)
    expect_equal(nrow(flat), 0L)
    expect_true(attr(flat, "crs") == sf::st_crs(p))
    expect_type(flat$x, "double")
    pts <- polygon_to_disk(input, output = "sf", progress = FALSE)
    expect_s3_class(sf::st_geometry(pts), "sfc_POINT")
    expect_type(pts$object_radius, "double")
    out <- disk_file()
    polygon_to_disk(input, output = "gpkg", filename = out, progress = FALSE)
    expect_equal(sf::st_layers(out)$geomtype[[1]], "Point")
    expect_equal(nrow(sf::st_read(out, quiet = TRUE)), 0L)
  }
})

test_that("missing geometry stops at the original row, but missing attributes are kept", {
  p <- disk_buildings()
  p$amount[2] <- NA_real_
  expect_identical(polygon_to_disk(p, progress = FALSE)$amount, p$amount)
  p <- p[c(1, 2, NA_integer_), ]
  out <- disk_file()
  expect_error(polygon_to_disk(p, batch_size = 2, progress = FALSE,
                               output = "gpkg", filename = out), "row 3")
  expect_false(file.exists(out))
})

test_that("invalid later batches never publish partial GeoPackages", {
  p <- disk_buildings()
  p$shape[3] <- sf::st_as_sfc("POLYGON ((0 0, 4 4, 4 0, 0 4, 0 0))", crs = 28992)
  f <- disk_file()
  sf::st_write(p, f, layer = "bad", quiet = TRUE)
  for (input in list(p, f)) {
    out <- disk_file()
    expect_error(polygon_to_disk(input, output = "gpkg", filename = out,
                                 batch_size = 2L, progress = FALSE), "valid")
    expect_false(file.exists(out))
  }
  expect_error(polygon_to_disk(f, output = "gpkg", filename = f), "already exists")
  expect_equal(nrow(sf::st_read(f, quiet = TRUE)), 3)
})

test_that("reserved fields and invalid arguments are not silently accepted", {
  p <- disk_buildings()
  for (size in list(0, -1, 2.5, Inf, NA, NULL, 1:2, "2", TRUE))
    expect_error(polygon_to_disk(p, batch_size = size), "batch_size")
  expect_error(polygon_to_disk(p, progress = 1), "progress")
  expect_error(polygon_to_disk(p, layer = "buildings"), "layer")
  expect_error(polygon_to_disk(p, output = "gpkg"), "filename")
  expect_error(polygon_to_disk(p, filename = disk_file()), "filename")
  expect_error(polygon_to_disk(disk_file()), "does not exist")
  expect_error(polygon_to_disk(data.frame()), "GeoPackage")
  points <- sf::st_sf(geometry = sf::st_centroid(sf::st_geometry(p)[1]))
  expect_error(polygon_to_disk(points), "POLYGON")
  expect_error(polygon_to_disk(points[0, ]), "POLYGON")
  xyz <- sf::st_as_sfc("POLYGON Z ((0 0 0, 0 1 1, 1 1 2, 0 0 0))", crs = 28992)
  expect_error(polygon_to_disk(sf::st_sf(geometry = xyz)), "two-dimensional")
  p$x <- 1:3
  p$y <- 4:6
  expect_error(polygon_to_disk(p), "x, y")
  expect_equal(polygon_to_disk(p, output = "sf", progress = FALSE)$x, 1:3)
  p$object_radius <- 0
  expect_error(polygon_to_disk(p, output = "sf"), "object_radius")
})

test_that("progress is optional and updates only at batch boundaries", {
  p <- disk_buildings()
  expect_silent(polygon_to_disk(p, batch_size = 1, progress = FALSE))
  lines <- capture.output(invisible(polygon_to_disk(p, batch_size = 2)))
  expect_length(lines, 2)
  expect_match(lines[1], "2/3.*66.7%.*elapsed.*remaining")
  expect_match(lines[2], "3/3.*100.0%")
})
