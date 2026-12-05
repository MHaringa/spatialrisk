test_that("damage and loss append numeric columns to ordinary and spatial exposure data", {
  df <- data.frame(lon = c(6.25, 6.75, 6.25, 6.75), lat = c(53.75, 53.75, 53.25, 53.25),
    hazard_intensity = c(1, 0.5, NaN, 0), sum_insured = c(100, 200, 300, NA_real_),
    row.names = c("d", "a", "c", "b"))
  curve <- damage_curve(0:2, c(0, 0.25, 0.5), unit = "m")
  for (exposure in list(df, dplyr::as_tibble(df), sf::st_transform(prepare_exposure(df), 28992))) {
    out <- exposure |> add_damage_ratio(curve, unit = "m") |> add_scenario_loss()
    expect_identical(class(out), class(exposure))
    expect_identical(out[names(exposure)], exposure)
    expect_identical(rownames(out), rownames(exposure))
    expect_identical(out$damage_ratio, c(0.25, 0.125, NA, 0))
    expect_identical(out$scenario_loss, c(25, 25, NA, NA))
    expect_identical(nrow(out), nrow(exposure))
    if (inherits(exposure, "sf")) {
      expect_identical(sf::st_geometry(out), sf::st_geometry(exposure))
      expect_identical(sf::st_crs(out), sf::st_crs(exposure))
    }
  }
  expect_error(add_damage_ratio(df, curve, intensity = "other"), "intensity.*missing")
  expect_error(add_damage_ratio(df, curve, output_col = "sum_insured"), "already exists")
  expect_error(add_damage_ratio(transform(df, hazard_intensity = "1"), curve), "numeric")
  expect_error(add_damage_ratio(transform(df, hazard_intensity = Inf), curve), "infinite")
  expect_error(add_damage_ratio(df, list(curve)), "damage_curve")
  expect_identical(add_damage_ratio(df[FALSE, ], curve)$damage_ratio, numeric())
})

test_that("named vulnerability curves batch predictions without rearranging records", {
  data <- data.frame(depth = c(1, 0.5, NA, 1, 0.5),
                     occupancy = factor(c("commercial", "residential", "commercial", "residential", "commercial")))
  residential <- damage_curve(0:1, c(0, 0.25), "flood", "m", "depth",
                              vulnerability_class = "Residential buildings")
  commercial <- damage_curve(0:1, c(0, 0.15), "flood", "m", "depth")
  curves <- list(residential = residential, commercial = commercial)
  actual <- add_damage_ratio(data, curves, intensity = "depth", by = "occupancy")
  expect_equal(actual$damage_ratio, c(0.15, 0.125, NA, 0.25, 0.075))
  expect_identical(actual[names(data)], data)
  expect_identical(add_damage_ratio(data[FALSE, ], curves, "depth", by = "occupancy")$damage_ratio, numeric())
  for (label in c(NA_character_, "", " ")) {
    data$occupancy <- c("commercial", "residential", label, "residential", "commercial")
    expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "Missing vulnerability")
  }
  data$occupancy[3] <- "warehouse"
  expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "No damage curve.*warehouse")
  data$occupancy[3] <- "commercial"
  for (bad in list(list(), unname(curves), setNames(curves, c("one", "one")),
                   setNames(curves, c("one", " ")), residential)) {
    expect_error(add_damage_ratio(data, bad, "depth", by = "occupancy"), "unique, non-blank names")
  }
  curves$unused <- 0
  expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "damage_curve")
  curves$unused <- damage_curve(0:1, 0:1, unit = "mm")
  expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "agree on unit")
  curves$unused <- damage_curve(0:1, 0:1, peril = "hail")
  expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "agree on peril")
  curves$unused <- damage_curve(0:1, 0:1, intensity_measure = "velocity")
  expect_error(add_damage_ratio(data, curves, "depth", by = "occupancy"), "agree on intensity_measure")
})

test_that("conditional expected amounts respect the chosen valuation and missing inputs", {
  exposure <- data.frame(sum_insured = c(100, 100, 100, 100, 100),
                         value = c(20, 0, 100, NA, 0), ratio = c(0.4, 1, 0, 0, NA))
  out <- add_scenario_loss(exposure, "value", "ratio", "loss_eur")
  expect_identical(out$loss_eur, c(8, 0, 0, NA, NA))
  expect_identical(out[names(exposure)], exposure)
  expect_error(add_scenario_loss(exposure, "unavailable", "ratio"), "value.*missing")
  expect_error(add_scenario_loss(exposure), "damage_ratio.*missing")
  expect_error(add_scenario_loss(exposure, "value", "ratio", "value"), "already exists")
  for (bad in c(-1, Inf, -Inf, NaN)) {
    expect_error(add_scenario_loss(transform(exposure, value = bad), "value", "ratio"), "non-negative")
  }
  for (bad in c(-0.1, 1.01, Inf, -Inf, NaN)) {
    expect_error(add_scenario_loss(transform(exposure, ratio = bad), "value", "ratio"), "between zero and one")
  }
  expect_error(add_scenario_loss(transform(exposure, ratio = "0.4"), "value", "ratio"), "numeric")
  expect_error(add_scenario_loss(transform(exposure, value = "20"), "value", "ratio"), "numeric")
})

test_that("hazard metadata support a checked raster-to-scenario workflow", {
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
                    ymin = 53, ymax = 54, crs = "EPSG:4326")
  terra::values(r) <- c(0, 0.5, 1, 2)
  portfolio <- data.frame(exposure_id = 1:4, lon = c(6.25, 6.75, 6.25, 6.75),
                           lat = c(53.75, 53.75, 53.25, 53.25), sum_insured = rep(100000, 4),
                           currency = "EUR", occupancy = rep("residential", 4))
  flood <- hazard_layer(r, "flood", "depth", "m")
  curve <- damage_curve(0:2, c(0, 0.25, 0.5), "flood", "m", "depth")
  points <- sf::st_transform(prepare_exposure(portfolio), 28992)
  extracted <- points |> add_hazard_intensity(flood, output_col = "flood_depth")
  result <- extracted |> add_damage_ratio(curve, intensity = "flood_depth") |>
    add_scenario_loss()
  expect_identical(result$damage_ratio, c(0, 0.125, 0.25, 0.5))
  expect_identical(result$scenario_loss, c(0, 12500, 25000, 50000))
  expect_equal(sum(result$scenario_loss), 87500)
  expect_equal(sum(result$sum_insured), 400000)
  expect_identical(result[names(extracted)], extracted)
  expect_identical(sf::st_crs(result), sf::st_crs(points))
  grouped <- add_damage_ratio(result, list(residential = curve), intensity = "flood_depth",
                              by = "occupancy", output_col = "grouped")
  expect_equal(grouped$grouped, result$damage_ratio)

  for (field in c("peril", "unit", "intensity_measure")) {
    args <- unclass(curve)
    args[[field]] <- "incompatible"
    wrong <- do.call(damage_curve, args)
    expect_error(add_damage_ratio(extracted, wrong, "flood_depth"), field)
    expect_error(add_damage_ratio(extracted, list(residential = wrong), "flood_depth", by = "occupancy"), field)
  }
  expect_error(add_damage_ratio(extracted, curve, "flood_depth", unit = "mm"), "extracted hazard unit")
  bare <- points |> add_hazard_intensity(r, "flood_depth")
  expect_equal(add_damage_ratio(bare, curve, "flood_depth", unit = "m")$damage_ratio, result$damage_ratio)
  unknown <- data.frame(flood_depth = c(0, 1))
  expect_equal(add_damage_ratio(unknown, damage_curve(0:1, 0:1, "hail", "mm"),
                                "flood_depth")$damage_ratio, c(0, 1))
  categorical <- hazard_layer(r, "flood", "class", "code", data_type = "categorical")
  expect_error(points |> add_hazard_intensity(categorical) |> add_damage_ratio(curve), "categorical")
})
