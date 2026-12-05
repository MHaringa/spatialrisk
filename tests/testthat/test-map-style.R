map_style_hotspot <- function() {
  portfolio <- data.frame(lon = c(6.54, 6.5401, 6.56, 6.5601),
    lat = rep(53.23, 4), amount = c(4000, 1000, 500, 50),
    address = c("<script>alert('x')</script>", "A&B", "C", "D"))
  concentration_hotspot(portfolio, value = "amount", method = "observed",
                          radius = 100, n_hotspots = 2, progress = FALSE)
}

test_that("point maps retain circular markers and the selected initial basemap", {
  skip_if_not_installed("mapview")
  before <- mapview::mapviewGetOption("basemaps")
  map <- map_points(Groningen[1:5, ], value = "amount",
                      basemaps = c("Esri.WorldImagery", "OpenStreetMap"))
  hook <- tail(map@map$jsHooks$render, 1)[[1]]
  expect_identical(hook$data$initialBasemap, "Esri.WorldImagery")
  expect_identical(hook$data$groups, list("amount"))
  expect_match(hook$code, "baselayerchange", fixed = TRUE)
  expect_match(hook$code, "#ffffff", fixed = TRUE)
  expect_identical(mapview::mapviewGetOption("basemaps"), before)
})

test_that("house icons are no longer part of the plotting API", {
  skip_if_not_installed("mapview")
  hotspot <- map_style_hotspot()
  expect_false("house_icons" %in% names(formals(map_points)))
  expect_false("house_icons" %in% names(formals(plot.hotspot)))
  for (old_value in list(TRUE, FALSE, NA)) {
    expect_error(map_points(Groningen[1:2, ], house_icons = old_value),
                   "house_icons.*no longer supported")
    expect_error(plot(hotspot, house_icons = old_value),
                   "house_icons.*no longer supported")
    expect_error(plot(hotspot, type = "focal", house_icons = old_value),
                   "house_icons.*no longer supported")
  }
  map <- plot(hotspot)
  hook <- tail(map@map$jsHooks$render, 1)[[1]]
  expect_false(any(c("houses", "houseSize") %in% names(hook$data)))
  expect_false(grepl("houseIcon|spatialrisk-house|divIcon", hook$code))
})

test_that("point maps and hotspot maps pass the initial contrast basemap to styling", {
  skip_if_not_installed("mapview")
  hotspot <- map_style_hotspot()
  original <- hotspot
  expect_equal(formals(map_points)$point_size, 3.5)
  expect_equal(formals(plot.hotspot)$point_size, 3.5)
  for (provider in c("OpenStreetMap", "Esri.WorldImagery", "Esri.WorldGrayCanvas")) {
    maps <- list(map_points(Groningen[1:5, ], basemaps = provider),
                 plot(hotspot, basemaps = provider))
    for (map in maps) {
      hook <- tail(map@map$jsHooks$render, 1)[[1]]
      expect_identical(hook$data$initialBasemap, provider)
    }
  }
  expect_identical(hotspot, original)
})

test_that("hotspot points render independently of mapview backend settings", {
  skip_if_not_installed("mapview")
  previous <- options("mapviewPlatform", "mapviewFgb")
  on.exit(options(previous), add = TRUE)
  hotspot <- map_style_hotspot()
  original <- hotspot
  for (platform in c("leaflet", "leafgl", "mapdeck")) {
    for (fgb in c(FALSE, TRUE)) {
      options(mapviewPlatform = platform, mapviewFgb = fgb)
      before <- options("mapviewPlatform", "mapviewFgb")
      map <- plot(hotspot)
      expect_identical(options("mapviewPlatform", "mapviewFgb"), before)
      methods <- vapply(map@map$x$calls, function(x) x$method, character(1))
      expect_false(any(grepl("FlatGeoBuf|GlPoints", methods)))
      calls <- Filter(function(x) x$method == "addCircleMarkers", map@map$x$calls)
      expect_length(calls, 1L)
      expect_length(calls[[1]]$args[[1]], nrow(hotspot$contributing_points))
      expect_true(all(is.finite(calls[[1]]$args[[3]])))
      expect_true(all(grepl("Record value", calls[[1]]$args[[9]], fixed = TRUE)))
    }
  }
  expect_identical(hotspot, original)
})

test_that("point maps use a styleable canvas backend without changing global options", {
  skip_if_not_installed("mapview")
  previous <- options("mapviewPlatform", "mapviewFgb")
  on.exit(options(previous), add = TRUE)
  for (platform in c("leaflet", "leafgl", "mapdeck")) {
    for (fgb in c(FALSE, TRUE)) {
      options(mapviewPlatform = platform, mapviewFgb = fgb)
      before <- options("mapviewPlatform", "mapviewFgb")
      map <- map_points(Groningen[1:3, ], value = "amount")
      methods <- vapply(map@map$x$calls, function(x) x$method, character(1))
      expect_true("addCircleMarkers" %in% methods)
      expect_false(any(grepl("FlatGeoBuf|GlPoints", methods)))
      expect_true(map@map$x$options$preferCanvas)
      expect_length(tail(map@map$jsHooks$render, 1)[[1]]$data$groups, 1L)
      expect_identical(options("mapviewPlatform", "mapviewFgb"), before)
    }
  }
  svg <- map_points(Groningen[1:3, ], value = "amount", canvas = FALSE)
  expect_false(svg@map$x$options$preferCanvas)
})

test_that("hotspot map rendering restores options after errors and preserves unset options", {
  skip_if_not_installed("mapview")
  previous <- options("mapviewPlatform", "mapviewFgb")
  on.exit(options(previous), add = TRUE)
  for (fgb in list(NULL, TRUE)) {
    options(mapviewPlatform = NULL, mapviewFgb = fgb)
    before <- options("mapviewPlatform", "mapviewFgb")
    expect_error(spatialrisk_leaflet_map(list(x = sf::st_as_sf(
      data.frame(lon = 6.5, lat = 53.2), coords = c("lon", "lat"), crs = 4326),
      zcol = "nonexistent_column"), list()))
    expect_identical(options("mapviewPlatform", "mapviewFgb"), before)
    expect_error(map_points(Groningen[1:3, ], zcol = "nonexistent_column"))
    expect_identical(options("mapviewPlatform", "mapviewFgb"), before)
    plot(map_style_hotspot())
    expect_identical(options("mapviewPlatform", "mapviewFgb"), before)
  }
})

test_that("hotspot popups distinguish totals from values and escape original attributes", {
  skip_if_not_installed("htmltools")
  hotspot <- map_style_hotspot()
  original <- hotspot
  circles <- hotspot_circle_popups(hotspot$hotspots, hotspot$contributing_points,
                                     "amount", 100)
  expect_length(circles, 2L)
  expect_match(circles[1], "5,000", fixed = TRUE)
  expect_match(circles[1], "Contributing records", fixed = TRUE)
  expect_match(circles[1], "100 m", fixed = TRUE)
  expect_match(circles[1], "Underlying data", fixed = TRUE)
  points <- hotspot$contributing_points
  ranks <- hotspot_plot_size(points$amount, points$id, 3, "rank")$rank
  popups <- hotspot_point_popups(points, hotspot$hotspots, "amount", ranks)
  expect_length(popups, nrow(points))
  attacked <- popups[points$address == "<script>alert('x')</script>"]
  expect_length(attacked, 1L)
  expect_match(attacked, "&lt;script&gt;", fixed = TRUE)
  expect_false(grepl("<script>", attacked, fixed = TRUE))
  expect_match(attacked, "4,000", fixed = TRUE)
  expect_match(attacked, "5,000", fixed = TRUE)
  expect_match(attacked, "1 of 2", fixed = TRUE)
  expect_true(all(grepl("Record value", popups, fixed = TRUE)))
  expect_identical(hotspot, original)
})

test_that("hotspot styling preserves custom popups, ranks and the result", {
  skip_if_not_installed("mapview")
  hotspot <- map_style_hotspot()
  original <- hotspot
  map <- plot(hotspot)
  hook <- tail(map@map$jsHooks$render, 1)[[1]]
  expect_identical(hook$data$groups, list("Contributing points"))
  calls <- Filter(function(x) x$method == "addCircleMarkers", map@map$x$calls)
  expect_true(all(grepl("Record value", calls[[1]]$args[[9]], fixed = TRUE)))
  expect_match(hook$code, "keepInView: true", fixed = TRUE)
  expect_equal(calls[[1]]$args[[3]], c(1.75, 1.75, 3.5, 3.5))
  custom <- plot(hotspot, popup = "Custom popup")
  calls <- Filter(function(x) x$method == "addCircleMarkers", custom@map$x$calls)
  expect_identical(calls[[1]]$args[[9]], "Custom popup")
  off <- plot(hotspot, popup = FALSE)
  calls <- Filter(function(x) x$method %in% c("addCircleMarkers", "addPolygons"),
                    off@map$x$calls)
  expect_null(calls[[1]]$args[[9]])
  expect_false(any(grepl("spatialrisk-popup", unlist(calls[[2]]$args), fixed = TRUE)))
  expect_identical(hotspot, original)
})

test_that("top-value highlighting includes ties and respects each hotspot", {
  skip_if_not_installed("mapview")
  portfolio <- data.frame(lon = rep(c(6.54, 6.56), each = 5), lat = 53.23,
                           amount = c(100, 100, 90, 90, 80, 10, 8, 7, 6, 5))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
                                    method = "observed", n_hotspots = 2,
                                    progress = FALSE)
  original <- hotspot
  points <- hotspot$contributing_points
  for (sizing in c("rank", "constant", "value")) {
    for (top in c(0, 1, 3, 50)) {
      map <- plot(hotspot, size_by = sizing, highlight_top = top)
      hook <- tail(map@map$jsHooks$render, 1)[[1]]
      style <- hotspot_plot_size(points$amount, points$id, 3.5, sizing)
      order <- order(style$radius)
      highlighted <- unlist(hook$data$highlighted)
      expect_identical(highlighted, style$rank[order] <= top)
      expect_equal(sum(highlighted), switch(as.character(top),
                                             "0" = 0, "1" = 3, "3" = 7, "50" = 10))
      labels <- Filter(function(x) x$method == "addCircleMarkers", map@map$x$calls)[[1]]$args[[11]]
      expect_true(all(grepl("Rank ", unlist(labels), fixed = TRUE)))
      expect_true(all(grepl("amount:", unlist(labels), fixed = TRUE)))
    }
  }
  for (invalid in list(-1, NA_real_, Inf, 1.5, c(1, 3), NULL, "3", TRUE)) {
    expect_error(plot(hotspot, highlight_top = invalid), "highlight_top")
  }
  expect_identical(hotspot, original)
})

test_that("point hover labels show individual rank and value", {
  skip_if_not_installed("mapview")
  labels <- hotspot_point_labels(data.frame(id = c(1, 1), amount = c(700, 50)),
                                  "amount", c(1, 2))
  expect_identical(labels, c("Rank 1 of 2 \u00b7 amount: 700",
                             "Rank 2 of 2 \u00b7 amount: 50"))
  points <- map_points(Groningen[1:5, ], value = "amount")
  hook <- tail(points@map$jsHooks$render, 1)[[1]]
  expect_length(hook$data$highlighted, 0L)
})

test_that("automatic highlighting adapts to one or several clearly larger contributors", {
  cases <- list(
    one = c(rep(10, 100), 1000),
    five = c(rep(10, 100), rep(1000, 5)),
    balanced = c(rep(10, 5), rep(100, 5)),
    varied = c(seq_len(100), seq(200, 280, by = 20)),
    zeros = c(0, 0, 50),
    two = c(1, 100)
  )
  counts <- c(one = 1, five = 5, balanced = 5, varied = 5, zeros = 1, two = 1)
  for (name in names(cases)) {
    value <- cases[[name]]
    selected <- hotspot_auto_highlights(value)
    expect_equal(sum(selected), unname(counts[name]), info = name)
    expect_true(min(value[selected]) > max(value[!selected]), info = name)
    expect_identical(hotspot_auto_highlights(value * 1e-250), selected)
    expect_identical(hotspot_auto_highlights(value * 1e250), selected)
    order <- rev(seq_along(value))
    expect_identical(hotspot_auto_highlights(value[order]), selected[order])
  }
})

test_that("automatic highlighting selects nothing when no upper group qualifies", {
  cases <- list(rep(10, 20), rep(0, 20), 100, numeric(),
                 seq_len(100), seq(100, 120, length.out = 50),
                 c(rep(100, 20), rep(101, 5)), c(rep(1, 1000), 2),
                 c(-10, 1, 100))
  for (value in cases) {
    expect_identical(hotspot_auto_highlights(value), rep(FALSE, length(value)))
  }
  large <- c(seq_len(100000), rep(1e9, 5))
  expect_identical(hotspot_auto_highlights(large),
                     c(rep(FALSE, 100000), rep(TRUE, 5)))
})

test_that("auto does not force a maximum and manual highlights remain available", {
  skip_if_not_installed("mapview")
  portfolio <- data.frame(lon = rep(c(6.54, 6.56, 6.58), each = 3), lat = 53.23,
                          amount = c(10, 11, 12, 20, 21, 22, 5, 5, 5))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
    method = "observed", n_hotspots = 3, progress = FALSE)
  original <- hotspot
  points <- hotspot$contributing_points
  expected <- points$amount == ave(points$amount, points$id, FUN = max)
  for (sizing in c("rank", "constant", "value")) {
    map <- plot(hotspot, size_by = sizing, highlight_top = "auto")
    hook <- tail(map@map$jsHooks$render, 1)[[1]]
    style <- hotspot_plot_size(points$amount, points$id, 3.5, sizing)
    order <- order(style$radius)
    selected <- unlist(hook$data$highlighted)
    expect_false(any(selected))
    off <- plot(hotspot, size_by = sizing, highlight_top = 0)
    expect_false(any(unlist(tail(off@map$jsHooks$render, 1)[[1]]$data$highlighted)))
    manual <- plot(hotspot, size_by = sizing, highlight_top = 1)
    expect_identical(unlist(tail(manual@map$jsHooks$render, 1)[[1]]$data$highlighted),
                     expected[order])
  }
  expect_identical(hotspot, original)
})

test_that("the two-class split minimises squared deviations without separating ties", {
  cases <- list(c(0, 0, 0.1, 0.2, 0.9, 1), seq(0, 1, length.out = 20),
                 c(rep(0.01, 10), 1), c(0.1, 0.2, 0.4, 0.7, 0.8, 1))
  wss <- function(sorted, cut) {
    left <- sorted[seq_len(cut)]
    right <- sorted[seq.int(cut + 1L, length(sorted))]
    sum((left - mean(left))^2) + sum((right - mean(right))^2)
  }
  for (sorted in cases) {
    cut <- hotspot_two_class_split(sorted)
    valid <- which(diff(sorted) > 0)
    reference <- vapply(valid, function(i) wss(sorted, i), numeric(1))
    expect_true(cut %in% valid)
    expect_equal(wss(sorted, cut), min(reference), tolerance = 1e-12)
  }
})

test_that("highlighting is off by default and auto remains opt-in", {
  skip_if_not_installed("mapview")
  expect_identical(formals(plot.hotspot)$highlight_top, 0)
  portfolio <- data.frame(lon = c(rep(6.54, 21), rep(6.56, 25)), lat = 53.23,
    amount = c(rep(10, 20), 1000, rep(50, 20), rep(500, 5)))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
    method = "observed", n_hotspots = 2, progress = FALSE)
  original <- hotspot
  points <- hotspot$contributing_points
  for (sizing in c("rank", "constant", "value")) {
    default <- plot(hotspot, size_by = sizing)
    expect_false(any(unlist(tail(default@map$jsHooks$render, 1)[[1]]$data$highlighted)))
    map <- plot(hotspot, size_by = sizing, highlight_top = "auto")
    hook <- tail(map@map$jsHooks$render, 1)[[1]]
    style <- hotspot_plot_size(points$amount, points$id, 3.5, sizing)
    selected <- unlist(hook$data$highlighted)
    expect_identical(selected, (points$amount %in% c(1000, 500))[order(style$radius)])
    expect_equal(sum(selected), 6)
  }
  for (invalid in c("AUTO", "jenks", "3", "")) {
    expect_error(plot(hotspot, highlight_top = invalid), "highlight_top")
  }
  expect_identical(hotspot, original)
})
