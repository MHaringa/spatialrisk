map_basemap_calls <- function(map, method) {
  if (inherits(map, "mapview")) map <- map@map
  Filter(function(x) identical(x$method, method), map$x$calls)
}

map_basemap_providers <- function(map) {
  calls <- map_basemap_calls(map, "addProviderTiles")
  unique(vapply(calls, function(x) x$args[[1]], character(1)))
}

map_basemap_controls <- function(map) {
  calls <- map_basemap_calls(map, "addLayersControl")
  lapply(calls, function(x) as.character(x$args[[1]]))
}

map_layer_colors <- function(map, method, aesthetic = "fillColor") {
  calls <- map_basemap_calls(map, method)
  expect_length(calls, 1L)
  options <- Filter(function(x) is.list(x) && !is.null(x[[aesthetic]]),
                     calls[[1]]$args)
  expect_length(options, 1L)
  toupper(options[[1]][[aesthetic]])
}

test_that("point maps expose the requested basemaps without changing global options", {
  skip_if_not_installed("mapview")
  providers <- c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery")
  before <- mapview::mapviewGetOption("basemaps")
  df <- Groningen[1:5, ]

  default <- map_points(df, value = "amount")
  expect_identical(map_basemap_providers(default), providers)
  expect_identical(map_basemap_controls(default)[[1]], providers)
  for (provider in providers) {
    custom <- map_points(df, basemaps = provider)
    expect_identical(map_basemap_providers(custom), provider)
  }
  expect_identical(mapview::mapviewGetOption("basemaps"), before)
})

test_that("hotspot maps apply basemaps to every overlay and diagnostic plot", {
  skip_if_not_installed("mapview")
  providers <- c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery")
  portfolio <- Groningen[1:20, c("lon", "lat", "amount")]
  hotspot <- concentration_hotspot(portfolio, value = "amount", method = "grid",
                                    grid_spacing = 50, progress = FALSE)

  for (type in c("concentration", "focal", "rasterized", "updated_focal")) {
    default <- plot(hotspot, type = type)
    expect_identical(map_basemap_providers(default), providers)
    expect_true(all(vapply(map_basemap_controls(default),
                           function(x) identical(x, providers), logical(1))))
    custom <- plot(hotspot, type = type, basemaps = "Esri.WorldImagery")
    expect_identical(map_basemap_providers(custom), "Esri.WorldImagery")
  }
})

test_that("the hotspot legend is labelled by rank rather than radius", {
  skip_if_not_installed("mapview")
  portfolio <- data.frame(lon = c(6.54, 6.5401, 6.56, 6.5601),
                           lat = rep(53.23, 4), amount = c(4, 3, 2, 1))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 200,
                                    method = "observed", n_hotspots = 2,
                                    progress = FALSE)
  expect_equal(nrow(hotspot$hotspots), 2L)
  map <- plot(hotspot)
  legends <- map_basemap_calls(map, "addLegend")
  expect_length(legends, 1L)
  expect_identical(legends[[1]]$args[[1]]$title, "Hotspot rank")
})

test_that("hotspot rank colours omit the yellow end of viridis", {
  full <- grDevices::hcl.colors(1001, palette = "viridis")
  for (n in c(1L, 2L, 6L, 12L, 30L)) {
    colors <- hotspot_plot_colors(n)
    expect_length(colors, n)
    expect_identical(colors, full[round(seq(1, 901, length.out = n))])
    expect_identical(colors[1], full[1])
    if (n > 1L) expect_identical(tail(colors, 1), full[901])
    expect_false(full[1001] %in% colors)
  }
})

test_that("hotspot points, buffers and legends share the viridis rank colours", {
  skip_if_not_installed("mapview")
  for (n in c(1L, 2L, 12L)) {
    portfolio <- data.frame(lon = 6.4 + seq_len(n) * 0.01,
                             lat = rep(53.23, n), amount = rev(seq_len(n)))
    hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
                                      method = "observed", n_hotspots = n,
                                      progress = FALSE)
    expect_equal(nrow(hotspot$hotspots), n)
    hotspot$contributing_points <- hotspot$contributing_points[n:1, ]
    map <- plot(hotspot)
    colors <- hotspot_plot_colors(n)
    expect_identical(map_layer_colors(map, "addCircleMarkers"),
                       colors[hotspot$contributing_points$id])
    expect_identical(map_layer_colors(map, "addPolygons"), colors)
    expect_identical(map_layer_colors(map, "addPolygons", "color"), colors)
    polygons <- map_basemap_calls(map, "addPolygons")[[1]]
    expect_identical(as.character(polygons$args[[7]]),
                       paste0("Hotspot rank: ", hotspot$hotspots$id))
    legends <- map_basemap_calls(map, "addLegend")
    expect_length(legends, if (n > 1L) 1L else 0L)
    if (n > 1L) {
      expect_identical(as.character(toupper(legends[[1]]$args[[1]]$colors)), colors)
      expect_identical(as.character(legends[[1]]$args[[1]]$labels),
                         as.character(seq_len(n)))
    }
  }
})

test_that("point sizes reflect within-hotspot rank without oversized bubbles", {
  values <- c(1000, 100, 10, 10, 500000, 50000, 5000)
  id <- c(1, 1, 1, 1, 2, 2, 2)
  ranks <- c(1, 2, 3, 3, 1, 2, 3)
  style <- hotspot_plot_size(values, id, point_size = 3, size_by = "rank")
  expect_equal(style$rank, ranks)
  expect_equal(style$radius, c(3, 2.25, 1.5, 1.5, 3, 2.25, 1.5))
  expect_equal(hotspot_plot_size(c(10, 10), c(1, 1), 3, "rank")$radius, c(3, 3))
  expect_equal(hotspot_plot_size(c(10, 20), c(1, 2), 3, "rank")$radius, c(3, 3))
  expect_equal(hotspot_plot_size(c(0, 0), c(1, 1), 3, "value")$radius, c(3, 3))
  fixed <- hotspot_plot_size(values, id, 3, "constant")
  expect_equal(fixed$radius, rep(3, length(values)))
  expect_equal(fixed$rank, ranks)
  amounts <- hotspot_plot_size(values, id, 3, "value")
  expect_gt(amounts$radius[5], amounts$radius[1])
  expect_true(all(amounts$radius >= 1.5 & amounts$radius <= 3))
})

test_that("hotspot marker controls preserve geometry and expose value ranks", {
  skip_if_not_installed("mapview")
  portfolio <- data.frame(lon = rep(c(6.54, 6.56), each = 3) + rep(0:2, 2) * 0.0001,
                           lat = rep(53.23, 6), amount = c(100, 10, 1, 500, 50, 5))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
                                    method = "observed", n_hotspots = 2,
                                    progress = FALSE)
  original <- hotspot
  map <- plot(hotspot)
  markers <- map_basemap_calls(map, "addCircleMarkers")[[1]]
  expect_equal(markers$args[[3]], c(1.75, 1.75, 2.625, 2.625, 3.5, 3.5))
  expect_equal(markers$args[[6]]$weight, 0)
  expect_true(all(markers$args[[6]]$fillOpacity == 0.65))
  expect_true(all(grepl("Value rank", markers$args[[9]], fixed = TRUE)))
  polygons <- map_basemap_calls(map, "addPolygons")[[1]]
  options <- Filter(function(x) is.list(x) && !is.null(x$fillOpacity), polygons$args)[[1]]
  expect_equal(options$weight, 1)
  expect_true(all(options$fillOpacity == 0.05))
  expect_identical(hotspot, original)

  fixed <- map_basemap_calls(plot(hotspot, size_by = "constant", point_size = 4,
                                  point_alpha = 0.8), "addCircleMarkers")[[1]]
  expect_true(all(fixed$args[[3]] == 4))
  expect_true(all(fixed$args[[6]]$fillOpacity == 0.8))
  legacy <- map_basemap_calls(plot(hotspot, max.rad = 6), "addCircleMarkers")[[1]]
  expect_equal(max(legacy$args[[3]]), 6)
  overridden <- map_basemap_calls(plot(hotspot, cex = 4, lwd = 1,
                                        alpha.regions = 0.9), "addCircleMarkers")[[1]]
  expect_equal(overridden$args[[3]], 4)
  expect_equal(overridden$args[[6]]$weight, 1)
  expect_true(all(overridden$args[[6]]$fillOpacity == 0.9))

  for (size in list(0, -1, NA_real_, Inf, c(2, 3))) {
    expect_error(plot(hotspot, point_size = size), "point_size")
  }
  for (alpha in list(-0.1, 1.1, NA_real_, Inf, c(0, 1))) {
    expect_error(plot(hotspot, point_alpha = alpha), "point_alpha")
  }
  expect_error(plot(hotspot, size_by = "unsupported"), "rank")
  expect_error(plot(hotspot, point_size = 3, max.rad = 6), "Supply only one")
})

test_that("custom hotspot colours apply to multiple hotspots", {
  skip_if_not_installed("mapview")
  portfolio <- data.frame(lon = c(6.54, 6.56), lat = c(53.23, 53.23),
                           amount = c(2, 1))
  hotspot <- concentration_hotspot(portfolio, value = "amount", radius = 100,
                                    method = "observed", n_hotspots = 2,
                                    progress = FALSE)
  for (colors in list("#0072B2", c("#123456", "#ABCDEF"))) {
    map <- plot(hotspot, color1 = colors)
    expected <- rep(colors, length.out = 2)
    expect_identical(rep(map_layer_colors(map, "addCircleMarkers"), length.out = 2),
                       expected)
    expect_identical(rep(map_layer_colors(map, "addPolygons"), length.out = 2),
                       expected)
    expect_identical(rep(map_layer_colors(map, "addPolygons", "color"),
                          length.out = 2), expected)
  }
  map <- plot(hotspot, col.regions = c("#112233", "#445566"))
  expect_identical(map_layer_colors(map, "addCircleMarkers"),
                     c("#112233", "#445566"))
})

test_that("prepared and selected workflow maps share the same basemap choices", {
  skip_if_not_installed("mapview")
  providers <- c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery")
  model <- prepare_spatialrisk(Groningen[1:20, ], value = "amount")
  states <- list(model,
                 select_candidates(model, progress = FALSE),
                 select_candidates(model, method = "observed", progress = FALSE))

  for (state in states) {
    expect_identical(map_basemap_providers(plot(state)), providers)
    expect_identical(map_basemap_providers(plot(state, basemaps = "OpenStreetMap")),
                     "OpenStreetMap")
  }
})

test_that("interactive choropleths expose the same basemaps and allow overrides", {
  skip_if_not_installed("tmap")
  providers <- c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery")
  before <- tmap::tmap_mode()
  on.exit(suppressMessages(tmap::tmap_mode(before)), add = TRUE)
  data <- nl_provincie[1:3, ]
  data$output <- 1:3

  map <- tmap::tmap_leaflet(choropleth(data, mode = "view"))
  expect_identical(map_basemap_controls(map)[[1]], providers)
  custom <- tmap::tmap_leaflet(choropleth(data, mode = "view",
                                        basemaps = c("Esri.WorldImagery", "OpenStreetMap")))
  expect_identical(map_basemap_controls(custom)[[1]],
                   c("Esri.WorldImagery", "OpenStreetMap"))
})

test_that("legacy Leaflet plots use the first provider initially", {
  skip_if_not_installed("leaflet")
  providers <- c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery")
  for (method in c("plot.conc", "plot.neighborhood")) {
    defaults <- eval(formals(get(method))$providers)
    expect_identical(defaults, providers)
    map <- add_providers_to_map(leaflet::leaflet(), defaults)
    expect_identical(map_basemap_providers(map$map), providers)
    expect_identical(map$used_providers, providers)
    hidden <- map_basemap_calls(map$map, "hideGroup")[[1]]$args[[1]]
    expect_identical(hidden, providers[-1])
  }
  fallback <- add_providers_to_map(leaflet::leaflet(), NULL)
  expect_identical(fallback$used_providers, "OpenStreetMap")
})
